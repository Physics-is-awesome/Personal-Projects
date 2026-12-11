!> Tests of the time integrators (isospectral midpoint and RK4 reference).
program test_integrator
  use precision
  use constants
  use lie_algebra
  use matrix_operations
  use zeitlin_basis
  use zeitlin_model
  use hamiltonian
  use casimirs
  use integrator_types
  use isospectral_integrator
  use rk4_reference
  use test_utils
  implicit none

  call test_header('IsoMP Cayley form == Modin-Viviani Theorem-4 stage equations')
  call t_cayley_identity(10)
  call test_header('one step: structure, isospectrality, reversibility')
  call t_one_step(16)
  call test_header('nonlinear-solver failure is reported, never silent')
  call t_failure(16)
  call test_header('temporal convergence vs exact Rossby-Haurwitz solution')
  call t_rh_order(14)
  call test_header('temporal convergence on a generic smooth flow (vs fine RK4 reference)')
  call t_generic_order(16)
  call test_header('long-time conservation')
  call t_longrun(16)
  call test_summary('test_integrator')

contains

  !> Smooth deterministic initial matrix (no RNG): l=1..6 modes with decaying amplitudes.
  subroutine smooth_ic(model, w)
    type(zeitlin_model_t), intent(in) :: model
    complex(wp), intent(out) :: w(:,:)
    complex(wp), allocatable :: wlm(:,:), om(:,:)
    integer :: l, m
    real(wp) :: sg, s
    allocate(wlm(0:model%lmax, -model%lmax:model%lmax), om(model%n, model%n))
    wlm = czero
    do l = 1, min(6, model%lmax)
       do m = 0, l
          s = 1.0_wp/real(l*l, wp)
          wlm(l,m) = s*cmplx(cos(1.7_wp*real(l*7+m,wp)), sin(2.3_wp*real(l+3*m,wp)), wp)
          if (m == 0) wlm(l,0) = cmplx(real(wlm(l,0),wp), 0.0_wp, wp)
          sg = 1.0_wp; if (mod(m,2) == 1) sg = -1.0_wp
          if (m > 0) wlm(l,-m) = sg*conjg(wlm(l,m))
       end do
    end do
    call basis_coeffs_to_matrix(model%basis, wlm, om)
    call skew_from_hermitian(om, w)
    ! scale so that the Frobenius-norm-based RMS vorticity = 1:  (1/4pi) int omega^2 = Tr(Om^2)/N
    w = w/sqrt(frobenius_norm(w)**2/real(model%n,wp))
  end subroutine smooth_ic

  !> Exact solution of the matrix model: omega = a Y_10 + b Y_{l1,m1} + c.c.  (docs/CONVENTIONS.md s.7)
  subroutine rh_exact(model, a, l1, m1, bb, t, w)
    type(zeitlin_model_t), intent(in) :: model
    real(wp), intent(in) :: a, t
    integer, intent(in) :: l1, m1
    complex(wp), intent(in) :: bb
    complex(wp), intent(out) :: w(:,:)
    complex(wp), allocatable :: wlm(:,:), om(:,:)
    real(wp) :: alpha, freq, sg
    complex(wp) :: bt
    allocate(wlm(0:model%lmax, -model%lmax:model%lmax), om(model%n, model%n))
    alpha = a*sqrt(3.0_wp/four_pi)
    freq = real(m1,wp)*alpha*(0.5_wp - 1.0_wp/real(l1*(l1+1),wp))
    bt = bb*exp(-ci*freq*t)
    wlm = czero
    wlm(1,0) = cmplx(a, 0.0_wp, wp)
    wlm(l1,m1) = bt
    sg = 1.0_wp; if (mod(m1,2)==1) sg = -1.0_wp
    wlm(l1,-m1) = sg*conjg(bt)
    call basis_coeffs_to_matrix(model%basis, wlm, om)
    call skew_from_hermitian(om, w)
  end subroutine rh_exact

  function inverse(a) result(ai)
    complex(wp), intent(in) :: a(:,:)
    complex(wp) :: ai(size(a,1), size(a,1)), lu(size(a,1), size(a,1))
    integer :: i, piv(size(a,1))
    ai = czero
    do i = 1, size(a,1); ai(i,i) = cone; end do
    lu = a
    call lu_factor(lu, piv)
    call lu_solve(lu, piv, ai, 'N')
  end function inverse

  subroutine t_cayley_identity(n)
    integer, intent(in) :: n
    complex(wp), allocatable :: m(:,:), bh(:,:), id(:,:), x(:,:), y(:,:), k(:,:), wt(:,:), a(:,:), wp1(:,:), ai(:,:)
    real(wp), allocatable :: re(:,:), im(:,:)
    integer :: i
    allocate(m(n,n), bh(n,n), id(n,n), x(n,n), y(n,n), k(n,n), wt(n,n), a(n,n), wp1(n,n), ai(n,n), re(n,n), im(n,n))
    call random_number(re); call random_number(im); m = cmplx(re-0.5_wp, im-0.5_wp, wp); call su_project(m)
    call random_number(re); call random_number(im); bh = cmplx(re-0.5_wp, im-0.5_wp, wp); call su_project(bh)
    id = czero
    do i = 1, n; id(i,i) = cone; end do
    ! Paper's stage equations (s=1, a=1/2, b=1), solved as linear systems for given Bh = h B(W~):
    !  X = -(M + X/2) Bh  =>  X (I + Bh/2) = -M Bh
    !  Y = Bh (M + Y/2)   =>  (I - Bh/2) Y = Bh M
    !  K = Bh (X/2 + K/2) =>  (I - Bh/2) K = Bh X / 2
    x = -matmul(matmul(m, bh), inverse(id + 0.5_wp*bh))
    y = matmul(inverse(id - 0.5_wp*bh), matmul(bh, m))
    k = matmul(inverse(id - 0.5_wp*bh), matmul(bh, x))*0.5_wp
    wt = m + 0.5_wp*(x + y + k)
    wp1 = m + (matmul(bh, wt) - matmul(wt, bh))                  ! W_{n+1} = W_n + [Bh, W~]
    a = id - 0.5_wp*bh
    ai = inverse(a)
    call check_small('W~(paper) = A^-1 W_n A^-dagger', frobenius_norm(wt - matmul(ai, matmul(m, conjg(transpose(ai))))), 1.0e-12_wp)
    call check_small('W_{n+1}(paper) = A^dagger W~ A', frobenius_norm(wp1 - matmul(conjg(transpose(a)), matmul(wt, a))), 1.0e-12_wp)
    call check_small('W_{n+1} = Q W_n Q^dagger, Q = A^dag A^-1', &
         frobenius_norm(wp1 - matmul(matmul(conjg(transpose(a)), ai), matmul(m, conjg(transpose(matmul(conjg(transpose(a)), ai)))))), 1.0e-12_wp)
  end subroutine t_cayley_identity

  subroutine t_one_step(n)
    integer, intent(in) :: n
    type(zeitlin_model_t) :: model
    type(isomp_t) :: integ
    complex(wp), allocatable :: w0(:,:), w(:,:), om(:,:), om1(:,:)
    real(wp), allocatable :: l0(:), l1(:)
    type(step_stats_t) :: st
    real(wp) :: e
    allocate(w0(n,n), w(n,n), om(n,n), om1(n,n), l0(n), l1(n))
    call model_init(model, n)
    call smooth_ic(model, w0)
    ! ---- tight tolerance
    call isomp_init(integ, n, 1.0e-14_wp, 1.0e-14_wp, 100, .true.)
    w = w0
    call integ%step(model, w, 0.05_wp, st)
    call check_true('nonlinear solve converged', st%nl_converged)
    call hermitian_from_skew(w0, om); call hermitian_from_skew(w, om1)
    call hermitian_eigenvalues(om, l0); call hermitian_eigenvalues(om1, l1)
    e = maxval(abs(l1-l0))/maxval(abs(l0))
    call check_small('eigenvalues preserved (relative), tight tol', e, 1.0e-13_wp)
    call check_small('skew-Hermitian after step', skew_hermitian_error(w), 1.0e-13_wp)
    call check_small('traceless after step', trace_error(w), 1.0e-13_wp)
    call check_true('state actually changed', frobenius_norm(w-w0) > 1.0e-3_wp)
    ! ---- time reversibility (symmetric method): step(h) then step(-h)
    call integ%step(model, w, -0.05_wp, st)
    call check_small('reversibility: |step(-h)step(h)W - W|/|W|', frobenius_norm(w-w0)/frobenius_norm(w0), 1.0e-12_wp)
    ! ---- very loose tolerance: spectrum STILL preserved (unitary similarity), residual is not
    call isomp_init(integ, n, 1.0e-2_wp, 1.0e-2_wp, 2, .false.)
    w = w0
    call integ%step(model, w, 0.05_wp, st)
    call hermitian_from_skew(w, om1); call hermitian_eigenvalues(om1, l1)
    e = maxval(abs(l1-l0))/maxval(abs(l0))
    call check_small('eigenvalues preserved even with loose solver tolerance', e, 1.0e-13_wp)
    write(*,'(2x,a,es10.3,a,i0,a,l1)') '[info] loose-tolerance residual =', st%nl_residual, '  iterations=', st%nl_iterations, '  converged=', st%nl_converged
  end subroutine t_one_step

  subroutine t_failure(n)
    integer, intent(in) :: n
    type(zeitlin_model_t) :: model
    type(isomp_t) :: integ
    complex(wp), allocatable :: w(:,:)
    type(step_stats_t) :: st
    allocate(w(n,n))
    call model_init(model, n)
    call smooth_ic(model, w)
    call isomp_init(integ, n, 1.0e-14_wp, 1.0e-14_wp, 2, .false.)     ! 2 iterations cannot reach 1e-14
    call integ%step(model, w, 0.05_wp, st)
    call check_true('unconverged solve flagged (nl_converged = .false.)', .not. st%nl_converged)
    call check_true('iteration count equals the cap', st%nl_iterations == 2)
    call check_true('residual reported (> tolerance)', st%nl_residual > 1.0e-14_wp)
  end subroutine t_failure

  subroutine t_rh_order(n)
    integer, intent(in) :: n
    type(zeitlin_model_t) :: model
    type(isomp_t) :: iso
    type(rk4_t) :: rk
    complex(wp), allocatable :: w(:,:), wex(:,:), w0(:,:)
    type(step_stats_t) :: st
    real(wp) :: tfin, dt, e(4), er(4), p
    integer :: i, j, nsteps
    complex(wp) :: bb
    character(len=64) :: nm
    allocate(w(n,n), wex(n,n), w0(n,n))
    call model_init(model, n)
    call isomp_init(iso, n, 1.0e-14_wp, 1.0e-14_wp, 200, .true.)
    call rk4_init(rk, n)
    bb = cmplx(0.8_wp, 0.3_wp, wp)
    call rh_exact(model, 1.5_wp, 3, 2, bb, 0.0_wp, w0)
    tfin = 2.0_wp
    call rh_exact(model, 1.5_wp, 3, 2, bb, tfin, wex)
    do i = 1, 4
       nsteps = 20*2**(i-1)
       dt = tfin/real(nsteps, wp)
       w = w0
       do j = 1, nsteps
          call iso%step(model, w, dt, st)
          if (.not. st%nl_converged) error stop 'IsoMP did not converge in RH test'
       end do
       e(i) = frobenius_norm(w-wex)/frobenius_norm(wex)
       w = w0
       do j = 1, nsteps/2
          call rk%step(model, w, 2.0_wp*dt, st)
       end do
       er(i) = frobenius_norm(w-wex)/frobenius_norm(wex)
    end do
    do i = 2, 4
       p = log(e(i-1)/e(i))/log(2.0_wp)
       write(nm,'(a,i0)') 'IsoMP observed order vs exact RH solution, level ', i
       call check_close(trim(nm), p, 2.0_wp, 0.08_wp)
    end do
    write(*,'(2x,a,4es11.3)') '[info] IsoMP errors (dt halving):', e
    do i = 2, 3
       p = log(er(i-1)/er(i))/log(2.0_wp)
       write(nm,'(a,i0)') 'RK4 observed order vs exact RH solution, level ', i
       call check_close(trim(nm), p, 4.0_wp, 0.25_wp)
    end do
    write(*,'(2x,a,4es11.3)') '[info] RK4 errors (dt halving; step 2dt):', er
  end subroutine t_rh_order

  subroutine t_generic_order(n)
    integer, intent(in) :: n
    type(zeitlin_model_t) :: model
    type(isomp_t) :: iso
    type(rk4_t) :: rk
    complex(wp), allocatable :: w(:,:), wref(:,:), w0(:,:)
    type(step_stats_t) :: st
    real(wp) :: tfin, e(4), p
    integer :: i, j, nsteps
    character(len=64) :: nm
    allocate(w(n,n), wref(n,n), w0(n,n))
    call model_init(model, n)
    call isomp_init(iso, n, 1.0e-14_wp, 1.0e-14_wp, 200, .true.)
    call rk4_init(rk, n)
    call smooth_ic(model, w0)
    tfin = 1.0_wp
    wref = w0                                       ! reference: RK4 with 2560 steps
    do j = 1, 2560
       call rk%step(model, wref, tfin/2560.0_wp, st)
    end do
    do i = 1, 4
       nsteps = 10*2**(i-1)
       w = w0
       do j = 1, nsteps
          call iso%step(model, w, tfin/real(nsteps,wp), st)
          if (.not. st%nl_converged) error stop 'IsoMP did not converge'
       end do
       e(i) = frobenius_norm(w-wref)/frobenius_norm(wref)
    end do
    write(*,'(2x,a,4es11.3)') '[info] IsoMP errors vs RK4 reference (10,20,40,80 steps):', e
    ! The coarsest level (dt = 0.1, error ~5e-2) is pre-asymptotic: orders approach 2 from below.
    p = log(e(1)/e(2))/log(2.0_wp)
    call check_true('coarsest level is still converging (order > 1.5)', p > 1.5_wp)
    do i = 3, 4
       p = log(e(i-1)/e(i))/log(2.0_wp)
       write(nm,'(a,i0)') 'IsoMP observed order (generic smooth IC), level ', i
       call check_close(trim(nm), p, 2.0_wp, 0.1_wp)
    end do
    call check_true('orders increase toward 2 as dt decreases', &
         log(e(3)/e(4)) > log(e(2)/e(3)) .and. log(e(2)/e(3)) > log(e(1)/e(2)))
  end subroutine t_generic_order

  subroutine t_longrun(n)
    integer, intent(in) :: n
    type(zeitlin_model_t) :: model
    type(isomp_t) :: iso
    type(rk4_t) :: rk
    complex(wp), allocatable :: w(:,:), w0(:,:), wr(:,:), om(:,:), b(:,:)
    real(wp), allocatable :: l0(:), l1(:)
    type(step_stats_t) :: st
    real(wp) :: h0, hmax, hmaxr, c0(3), c1(3), e, ecas, ecasr, hh
    integer :: j, powers(3), nit_max
    allocate(w(n,n), w0(n,n), wr(n,n), om(n,n), b(n,n), l0(n), l1(n))
    call model_init(model, n)
    call isomp_init(iso, n, 1.0e-13_wp, 1.0e-13_wp, 100, .true.)
    call rk4_init(rk, n)
    call smooth_ic(model, w0)
    powers = [3, 4, 6]
    call hermitian_from_skew(w0, om); call casimir_traces(om, powers, c0)
    call model_streamfunction(model, w0, b); h0 = hamiltonian_from_psi(b, w0)
    w = w0; wr = w0
    hmax = 0.0_wp; hmaxr = 0.0_wp; nit_max = 0
    do j = 1, 400
       call iso%step(model, w, 0.05_wp, st)
       if (.not. st%nl_converged) error stop 'IsoMP did not converge (long run)'
       nit_max = max(nit_max, st%nl_iterations)
       call model_streamfunction(model, w, b); hh = hamiltonian_from_psi(b, w)
       hmax = max(hmax, abs(hh-h0)/h0)
       call rk%step(model, wr, 0.05_wp, st)
       call model_streamfunction(model, wr, b); hh = hamiltonian_from_psi(b, wr)
       hmaxr = max(hmaxr, abs(hh-h0)/h0)
    end do
    call hermitian_from_skew(w, om); call casimir_traces(om, powers, c1)
    ecas = maxval(abs(c1-c0)/max(1.0_wp,abs(c0)))
    call hermitian_from_skew(w0, om); call hermitian_eigenvalues(om, l0)
    call hermitian_from_skew(w, om); call hermitian_eigenvalues(om, l1)
    e = maxval(abs(l1-l0))/maxval(abs(l0))
    call hermitian_from_skew(wr, om); call casimir_traces(om, powers, c1)
    ecasr = maxval(abs(c1-c0)/max(1.0_wp,abs(c0)))
    write(*,'(2x,a,i0,a)') '[info] max Picard iterations per step: ', nit_max, ' (400 steps, dt=0.05, T=20)'
    write(*,'(2x,a,es10.3,a,es10.3)') '[info] max rel. H error: IsoMP', hmax, '  RK4', hmaxr
    write(*,'(2x,a,es10.3,a,es10.3)') '[info] max rel. Casimir error: IsoMP', ecas, '  RK4', ecasr
    call check_small('IsoMP: eigenvalue error after 400 steps (relative)', e, 1.0e-12_wp)
    call check_small('IsoMP: Casimirs C3,C4,C6 error after 400 steps', ecas, 1.0e-11_wp)
    call check_small('IsoMP: Hamiltonian relative error stays small (O(h^2), not exact)', hmax, 2.0e-3_wp)
    call check_true('RK4 (non-geometric) does not preserve Casimirs to round-off', ecasr > 1.0e-13_wp)
  end subroutine t_longrun
end program test_integrator
