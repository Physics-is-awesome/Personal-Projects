!> Tests of the Hamiltonian, Casimirs and the full right-hand side.
program test_invariants
  use precision
  use constants
  use lie_algebra
  use matrix_operations
  use zeitlin_basis
  use zeitlin_model
  use hamiltonian
  use casimirs
  use test_utils
  implicit none

  call test_header('Hamiltonian = (1/2) sum |w_lm|^2 / (l(l+1))')
  call t_hamiltonian(12); call t_hamiltonian(33)
  call test_header('Casimirs vs eigenvalue sums, Parseval, unitary invariance')
  call t_casimirs(14)
  call test_header('right-hand side: structure and conservation (exact flow)')
  call t_rhs_structure(16)
  call test_header('RHS: exact steady states')
  call t_steady(15)
  call test_header('RHS vs analytic Rossby-Haurwitz wave (continuous Euler)')
  call t_rossby(12); call t_rossby(31)
  call test_summary('test_invariants')

contains

  subroutine random_su(n, w)
    integer, intent(in) :: n
    complex(wp), intent(out) :: w(n,n)
    real(wp) :: re(n,n), im(n,n)
    call random_number(re); call random_number(im)
    w = cmplx(re-0.5_wp, im-0.5_wp, wp)
    call su_project(w)
  end subroutine random_su

  subroutine t_hamiltonian(n)
    integer, intent(in) :: n
    type(zeitlin_model_t) :: model
    complex(wp), allocatable :: w(:,:), om(:,:), b(:,:), wlm(:,:)
    real(wp) :: h, href
    integer :: l, m
    character(len=40) :: nm
    allocate(w(n,n), om(n,n), b(n,n))
    call model_init(model, n)
    allocate(wlm(0:model%lmax, -model%lmax:model%lmax))
    call random_su(n, w)
    call model_streamfunction(model, w, b)
    h = hamiltonian_from_psi(b, w)
    call hermitian_from_skew(w, om)
    call basis_matrix_to_coeffs(model%basis, om, wlm)
    href = 0.0_wp
    do l = 1, model%lmax
       do m = -l, l
          href = href + 0.5_wp*abs(wlm(l,m))**2/real(l*(l+1),wp)
       end do
    end do
    write(nm,'(a,i0)') 'H_N spectral identity, N=', n
    call check_close(trim(nm), h, href, 1.0e-12_wp)
    call check_true('H_N > 0', h > 0.0_wp)
  end subroutine t_hamiltonian

  subroutine t_casimirs(n)
    integer, intent(in) :: n
    complex(wp), allocatable :: w(:,:), om(:,:), a(:,:), u(:,:), rhs(:,:), wlm(:,:), om2(:,:)
    real(wp), allocatable :: lam(:), c(:), c2(:), re(:,:), im(:,:)
    integer :: powers(8), k, i
    type(zeitlin_basis_t) :: b
    real(wp) :: e, c2par
    allocate(w(n,n), om(n,n), a(n,n), u(n,n), rhs(n,n), lam(n), c(8), c2(8), re(n,n), im(n,n), om2(n,n))
    powers = [(k, k=1,8)]
    call random_su(n, w)
    call hermitian_from_skew(w, om)
    call casimir_traces(om, powers, c)
    call hermitian_eigenvalues(om, lam)
    e = 0.0_wp
    do k = 1, 8
       e = max(e, abs(c(k) - sum(lam**k))/max(1.0_wp, abs(sum(lam**k))))
    end do
    call check_small('Tr(Omega^k) = sum lambda^k, k=1..8', e, 1.0e-11_wp)
    call check_small('C_1 = Tr(Omega) = 0', c(1), 1.0e-13_wp)
    ! C_2 = (N/4pi) sum |w_lm|^2
    call basis_init(b, n)
    allocate(wlm(0:b%lmax, -b%lmax:b%lmax))
    call basis_matrix_to_coeffs(b, om, wlm)
    c2par = real(n,wp)/four_pi*sum(abs(wlm)**2)
    call check_close('C_2 = (N/4pi) sum|w_lm|^2', c(2), c2par, 1.0e-12_wp)
    ! odd Casimir sign: Tr(W^3) = i^3 Tr(Omega^3) for W = i Omega
    ! unitary invariance: U Omega U^dagger via Cayley transform U = (I+iA)(I-iA)^{-1}, A Hermitian
    call random_number(re); call random_number(im)
    a = cmplx(re-0.5_wp, im-0.5_wp, wp); a = 0.5_wp*(a + conjg(transpose(a)))
    rhs = czero; u = czero
    do i = 1, n; rhs(i,i) = cone; end do
    u = rhs - ci*a                                     ! (I - iA)
    block
      complex(wp) :: lu(n,n), x(n,n)
      integer :: piv(n)
      lu = u
      call lu_factor(lu, piv)
      x = rhs + ci*a                                    ! (I + iA)
      ! U = (I+iA)(I-iA)^{-1}  =>  U^T = (I-iA)^{-T} (I+iA)^T ; solve (I-iA)^T Y = (I+iA)^T
      x = transpose(x)
      call lu_solve(lu, piv, x, 'T')
      u = transpose(x)
    end block
    call check_small('Cayley U unitary', frobenius_norm(matmul(u, conjg(transpose(u))) - rhs), 1.0e-12_wp)
    om2 = matmul(u, matmul(om, conjg(transpose(u))))
    call casimir_traces(om2, powers, c2)
    e = 0.0_wp
    do k = 2, 8
       e = max(e, abs(c2(k)-c(k))/max(1.0_wp, abs(c(k))))
    end do
    call check_small('Casimirs invariant under unitary conjugation', e, 1.0e-11_wp)
    call check_true('conjugation actually changes the matrix', frobenius_norm(om2-om) > 1.0e-2_wp)
  end subroutine t_casimirs

  subroutine t_rhs_structure(n)
    integer, intent(in) :: n
    type(zeitlin_model_t) :: model
    complex(wp), allocatable :: w(:,:), f(:,:), b(:,:), om(:,:), fo(:,:), p(:,:)
    real(wp) :: dh, scale, dc
    integer :: k, i
    allocate(w(n,n), f(n,n), b(n,n), om(n,n), fo(n,n), p(n,n))
    call model_init(model, n)
    call random_su(n, w)
    call model_rhs(model, w, f)
    call check_small('RHS skew-Hermitian', skew_hermitian_error(f), 1.0e-13_wp*frobenius_norm(f))
    call check_small('RHS traceless', trace_error(f), 1.0e-13_wp*frobenius_norm(f))
    ! dH/dt = -(4pi/N) Re Tr(B^dag F) must vanish identically for the exact flow
    call model_streamfunction(model, w, b)
    dh = -(four_pi/real(n,wp))*sum(real(b)*real(f) + aimag(b)*aimag(f))
    scale = four_pi/real(n,wp)*frobenius_norm(b)*frobenius_norm(f)
    call check_small('dH/dt = 0 for exact RHS (relative to |B||F|)', dh/scale, 1.0e-13_wp)
    ! d/dt Tr(Omega^k) = k Tr(Omega^{k-1} dOmega/dt) = 0,  dOmega/dt = -i F
    call hermitian_from_skew(w, om); call hermitian_from_skew(f, fo)
    p = om
    do k = 2, 6
       ! p = Omega^{k-1}
       dc = 0.0_wp
       do i = 1, n
          dc = dc + real(sum(p(i,:)*fo(:,i)), wp)
       end do
       call check_small('d/dt Tr(Omega^k) = 0, k=', real(k,wp)*dc/(real(k,wp)*maxval(abs(om))**(k-1)*frobenius_norm(fo)*real(n,wp)), 1.0e-12_wp)
       p = matmul(p, om)
    end do
  end subroutine t_rhs_structure

  subroutine t_steady(n)
    integer, intent(in) :: n
    type(zeitlin_model_t) :: model
    complex(wp), allocatable :: wlm(:,:), om(:,:), w(:,:), f(:,:)
    integer :: l, m
    real(wp) :: re, im, sg
    allocate(om(n,n), w(n,n), f(n,n))
    call model_init(model, n)
    allocate(wlm(0:model%lmax, -model%lmax:model%lmax))
    ! (a) single-degree mode: Delta^{-1} W = -W/(l(l+1)) => [B,W] = 0
    l = 5; wlm = czero
    do m = 0, l
       call random_number(re); call random_number(im)
       wlm(l,m) = cmplx(re-0.5_wp, im-0.5_wp, wp)
       if (m == 0) wlm(l,0) = cmplx(real(wlm(l,0)), 0.0_wp, wp)
       sg = 1.0_wp; if (mod(m,2)==1) sg = -1.0_wp
       if (m > 0) wlm(l,-m) = sg*conjg(wlm(l,m))
    end do
    call basis_coeffs_to_matrix(model%basis, wlm, om)
    call skew_from_hermitian(om, w)
    call model_rhs(model, w, f)
    call check_small('steady: single-l (Y_5m combination), |F|/|W|', frobenius_norm(f)/frobenius_norm(w), 1.0e-13_wp)
    ! (b) zonal flow omega = sum_l c_l Y_l0 (all diagonal matrices commute)
    wlm = czero
    do l = 1, model%lmax
       call random_number(re)
       wlm(l,0) = cmplx(re-0.5_wp, 0.0_wp, wp)
    end do
    call basis_coeffs_to_matrix(model%basis, wlm, om)
    call skew_from_hermitian(om, w)
    call model_rhs(model, w, f)
    call check_small('steady: zonal flow, |F|/|W|', frobenius_norm(f)/frobenius_norm(w), 1.0e-13_wp)
  end subroutine t_steady

  !> omega = a Y_10 + b Y_lm + conj  (solid-body rotation + one Rossby wave).  Continuous Euler:
  !>   d_t w_lm = -i m alpha (1/2 - 1/(l(l+1))) w_lm,   alpha = a sqrt(3/4pi)  (coefficient of cos theta)
  !> (derivation: docs/CONVENTIONS.md, section 7).  Everything else has zero tendency.
  subroutine t_rossby(n)
    integer, intent(in) :: n
    type(zeitlin_model_t) :: model
    complex(wp), allocatable :: wlm(:,:), dwlm(:,:), om(:,:), w(:,:), f(:,:), dom(:,:)
    real(wp) :: a, alpha, e, sg
    complex(wp) :: bb, expct
    integer :: l, m, l1, m1
    character(len=64) :: nm
    allocate(om(n,n), w(n,n), f(n,n), dom(n,n))
    call model_init(model, n)
    allocate(wlm(0:model%lmax, -model%lmax:model%lmax), dwlm(0:model%lmax, -model%lmax:model%lmax))
    a = 1.3_wp; bb = cmplx(0.7_wp, 0.4_wp, wp); l1 = 3; m1 = 2
    wlm = czero
    wlm(1,0) = cmplx(a, 0.0_wp, wp)
    wlm(l1, m1) = bb
    sg = 1.0_wp; if (mod(m1,2)==1) sg = -1.0_wp
    wlm(l1,-m1) = sg*conjg(bb)
    call basis_coeffs_to_matrix(model%basis, wlm, om)
    call skew_from_hermitian(om, w)
    call model_rhs(model, w, f)
    call hermitian_from_skew(f, dom)                       ! d Omega / dt = -i F
    call basis_matrix_to_coeffs(model%basis, dom, dwlm)
    alpha = a*sqrt(3.0_wp/four_pi)
    e = 0.0_wp
    do l = 0, model%lmax
       do m = -l, l
          expct = czero
          if (l == l1 .and. m == m1)  expct = -ci*real(m,wp)*alpha*(0.5_wp - 1.0_wp/real(l*(l+1),wp))*bb
          if (l == l1 .and. m == -m1) expct = -ci*real(m,wp)*alpha*(0.5_wp - 1.0_wp/real(l*(l+1),wp))*wlm(l1,-m1)
          e = max(e, abs(dwlm(l,m) - expct))
       end do
    end do
    write(nm,'(a,i0)') 'Rossby-Haurwitz tendency vs continuous Euler, N=', n
    call check_small(trim(nm), e, 1.0e-12_wp)
    call check_true('  tendency is non-trivial', abs(dwlm(l1,m1)) > 0.1_wp)
  end subroutine t_rossby
end program test_invariants
