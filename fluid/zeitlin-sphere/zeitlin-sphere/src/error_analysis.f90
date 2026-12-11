!> Verification and error-analysis tools (separate from the production driver).
!>
!> * temporal_study  : errors of an integrator at h, h/2, h/4, ... against a documented reference,
!>                     observed order p_obs = log2(E(h)/E(h/2)).
!> * spatial_study   : errors of the vorticity field and low-l spectrum vs truncation, compared at common
!>                     physical points / common coefficients with a higher-resolution reference run.
!> * rossby_exact_matrix / rh_study : exact solution of the matrix equations (Rossby-Haurwitz wave).
!> * conservation_check : pass/fail of exact invariants with configurable tolerances.
!>
!> ERROR NORM (temporal): E = ||W_h(T) - W_ref(T)||_F / ||W_ref(T)||_F  (relative Frobenius norm of
!> the matrix at final time; unitarily invariant, equals the L2 error of the vorticity coefficients
!> up to the factor sqrt(N/4pi)).  The largest entry-wise deviation is reported as well.
!>
!> TEMPORAL REFERENCE: a classical RK4 run with step h_ref = h_fine / reference_refine (h_fine = smallest
!> step of the study).  Its own error is estimated by repeating with 2*h_ref and is reported;
!> it should be << E(h_fine) for the observed orders to be trustworthy.
module error_analysis
  use precision
  use constants
  use lie_algebra
  use configuration
  use zeitlin_model
  use zeitlin_basis
  use initial_conditions
  use integrator_types
  use isospectral_integrator
  use rk4_reference
  use step_controller
  use matrix_operations, only: hermitian_eigenvalues
  use diagnostics
  use field_reconstruction
  use simulation
  implicit none
  private
  public :: temporal_row_t, spatial_row_t, rh_row_t, adaptive_row_t
  public :: adaptive_study
  public :: advance_fixed, reference_solution, temporal_study, spatial_study, rh_study
  public :: rossby_exact_matrix, observed_order

  type :: temporal_row_t
     character(len=32) :: method = ''
     real(wp) :: dt = 0.0_wp
     integer :: n_steps = 0
     real(wp) :: err_rel = 0.0_wp, err_max = 0.0_wp, p_obs = 0.0_wp
     real(wp) :: h_rel_final = 0.0_wp, eig_rel_final = 0.0_wp, cas_rel_final = 0.0_wp
     integer(i8) :: nl_iters = 0_i8
     integer :: nl_failures = 0
     real(wp) :: wall = 0.0_wp
  end type temporal_row_t

  type :: spatial_row_t
     integer :: lmax = 0, n = 0
     real(wp) :: dt = 0.0_wp
     real(wp) :: err_l2 = 0.0_wp, err_max = 0.0_wp, err_coeff = 0.0_wp, p_obs = 0.0_wp
     integer :: lcmp = 0
  end type spatial_row_t

  !> One row of the adaptive (error-control) tolerance sweep.
  type :: adaptive_row_t
     character(len=32) :: problem = ''
     real(wp) :: tol = 0.0_wp
     integer :: n_accepted = 0, n_rej_err = 0, n_rej_sol = 0
     integer(i8) :: nl_iters = 0_i8
     real(wp) :: dt_min = 0.0_wp, dt_max = 0.0_wp      !< chosen (not clipped) steps
     real(wp) :: err_rel = 0.0_wp, slope = 0.0_wp      !< slope = dlog(err)/dlog(tol) w.r.t. the previous row
     real(wp) :: eig_rel = 0.0_wp, wall = 0.0_wp
  end type adaptive_row_t

  type :: rh_row_t
     character(len=32) :: method = ''
     real(wp) :: dt = 0.0_wp
     integer :: n_steps = 0
     real(wp) :: err_rel = 0.0_wp, p_obs = 0.0_wp
  end type rh_row_t

contains

  !> p_obs = log2(e_coarse / e_fine) for step ratio 2.
  pure function observed_order(e_coarse, e_fine) result(p)
    real(wp), intent(in) :: e_coarse, e_fine
    real(wp) :: p
    if (e_coarse > 0.0_wp .and. e_fine > 0.0_wp) then
       p = log(e_coarse/e_fine)/log(2.0_wp)
    else
       p = huge(1.0_wp)
    end if
  end function observed_order

  !> Take n_steps fixed steps; returns counters (no file output).
  subroutine advance_fixed(model, integ, w, dt, n_steps, nl_iters, nl_failures, wall)
    type(zeitlin_model_t), intent(inout) :: model
    class(time_integrator_t), intent(inout) :: integ
    complex(wp), intent(inout) :: w(:,:)
    real(wp), intent(in) :: dt
    integer, intent(in) :: n_steps
    integer(i8), intent(out) :: nl_iters
    integer, intent(out) :: nl_failures
    real(wp), intent(out) :: wall
    type(step_stats_t) :: st
    integer :: k
    nl_iters = 0_i8; nl_failures = 0; wall = 0.0_wp
    do k = 1, n_steps
       call integ%step(model, w, dt, st)
       nl_iters = nl_iters + st%nl_iterations
       wall = wall + st%wall_time
       if (.not. st%nl_converged) nl_failures = nl_failures + 1
    end do
  end subroutine advance_fixed

  !> Reference W(T) from RK4 with step dt_ref; also returns the RK4 self-error estimate
  !> ||W(dt_ref) - W(2 dt_ref)||_F / ||W(dt_ref)||_F (an upper-ish bound on the reference error).
  subroutine reference_solution(model, w0, t_final, dt_ref, wref, self_err)
    type(zeitlin_model_t), intent(inout) :: model
    complex(wp), intent(in) :: w0(:,:)
    real(wp), intent(in) :: t_final, dt_ref
    complex(wp), intent(out) :: wref(:,:)
    real(wp), intent(out) :: self_err
    type(rk4_t) :: rk
    complex(wp), allocatable :: w2(:,:)
    integer :: nst
    integer(i8) :: it
    integer :: nf
    real(wp) :: wl
    allocate(w2(model%n, model%n))
    call rk4_init(rk, model%n)
    nst = nint(t_final/dt_ref)
    if (abs(real(nst,wp)*dt_ref - t_final) > 1.0e-9_wp*t_final .or. mod(nst,2) /= 0) &
         call cfg_fail('reference step must divide t_final into an even number of steps')
    wref = w0
    call advance_fixed(model, rk, wref, dt_ref, nst, it, nf, wl)
    w2 = w0
    call advance_fixed(model, rk, w2, 2.0_wp*dt_ref, nst/2, it, nf, wl)
    self_err = frobenius_norm(wref - w2)/frobenius_norm(wref)
  end subroutine reference_solution

  !> Temporal study of ONE method at dt_k = h0/2^k, k = 0..levels-1, against wref(T = t_final).
  subroutine temporal_study(cfg, model, w0, method, h0, levels, wref, rows)
    type(sim_config_t), intent(in) :: cfg
    type(zeitlin_model_t), intent(inout) :: model
    complex(wp), intent(in) :: w0(:,:), wref(:,:)
    character(len=*), intent(in) :: method
    real(wp), intent(in) :: h0
    integer, intent(in) :: levels
    type(temporal_row_t), allocatable, intent(out) :: rows(:)
    type(sim_config_t) :: c
    class(time_integrator_t), allocatable :: integ
    type(diagnostics_t) :: dg
    type(diag_record_t) :: rec
    type(step_stats_t) :: st0
    complex(wp), allocatable :: w(:,:)
    integer :: k, nst
    real(wp) :: dt
    allocate(rows(levels), w(model%n, model%n))
    c = cfg
    c%method = method
    call make_integrator(c, integ)
    call diag_init(dg, model, w0, cfg%casimir_powers, cfg%rel_floor)
    do k = 1, levels
       dt = h0/2.0_wp**(k-1)
       nst = nint(cfg%t_final/dt)
       if (abs(real(nst,wp)*dt - cfg%t_final) > 1.0e-9_wp*cfg%t_final) &
            call cfg_fail('t_final must be an integer multiple of every step size in the temporal study')
       w = w0
       rows(k)%method = method
       rows(k)%dt = dt; rows(k)%n_steps = nst
       call advance_fixed(model, integ, w, dt, nst, rows(k)%nl_iters, rows(k)%nl_failures, rows(k)%wall)
       rows(k)%err_rel = frobenius_norm(w - wref)/frobenius_norm(wref)
       rows(k)%err_max = maxval(abs(w - wref))
       if (k > 1) rows(k)%p_obs = observed_order(rows(k-1)%err_rel, rows(k)%err_rel)
       call diag_evaluate(dg, model, w, nst, cfg%t_final, st0, 0.0_wp, rec)
       rows(k)%h_rel_final = rec%h_rel_err
       rows(k)%eig_rel_final = rec%eig_rel_err
       rows(k)%cas_rel_final = maxval(rec%cas_rel_err)
    end do
  end subroutine temporal_study

  !> Spatial convergence.  For each truncation lmax_k the configured (reference-resolution)
  !> initial vorticity is truncated, evolved with the SAME integrator and dt, and compared with the
  !> lmax_ref run (evolved identically) (a) on a common physical grid and (b) through the common
  !> low-l spectrum l <= lcmp = min(lmax_k)/2.  Running every pair at dt and dt/2 shows how little
  !> the (identical) temporal error contaminates the difference.
  subroutine spatial_study(cfg, lmax_list, dt_list, rows)
    type(sim_config_t), intent(in) :: cfg                   !< cfg%lmax = reference resolution
    integer, intent(in) :: lmax_list(:)
    real(wp), intent(in) :: dt_list(:)
    type(spatial_row_t), allocatable, intent(out) :: rows(:)
    type(zeitlin_model_t) :: mref, mk
    class(time_integrator_t), allocatable :: iref, ik
    type(sim_config_t) :: c
    complex(wp), allocatable :: wr(:,:), wk(:,:), wlm_r(:,:), wlm_k(:,:)
    real(wp), allocatable :: th(:), ph(:), om_r(:,:), om_k(:,:), psi(:,:), area(:,:)
    integer :: id, ik_, nst, lcmp, nt, np, l, m, irow
    integer(i8) :: it
    integer :: nf
    real(wp) :: wl, num, den, nc, dc
    nt = cfg%ntheta; np = cfg%nphi
    allocate(th(nt), ph(np), om_r(nt,np), om_k(nt,np), psi(nt,np), area(nt,np))
    call grid_coordinates(nt, np, th, ph)
    do m = 1, np
       area(:,m) = sin(th)*(pi/real(nt,wp))*(two_pi/real(np,wp))
    end do
    lcmp = minval(lmax_list)/2
    allocate(rows(size(dt_list)*size(lmax_list)))
    c = cfg
    call model_init(mref, cfg%n)
    call make_integrator(c, iref)
    allocate(wr(cfg%n,cfg%n), wlm_r(0:cfg%lmax,-cfg%lmax:cfg%lmax))
    irow = 0
    do id = 1, size(dt_list)
       nst = nint(cfg%t_final/dt_list(id))
       call ic_build_matrix(cfg, mref, wr)
       call advance_fixed(mref, iref, wr, dt_list(id), nst, it, nf, wl)
       if (nf > 0) call cfg_fail('spatial study: reference run had unconverged nonlinear solves')
       call reconstruct_grid(mref, wr, nt, np, th, ph, om_r, psi)
       call matrix_to_coeffs(mref, wr, wlm_r)
       do ik_ = 1, size(lmax_list)
          irow = irow + 1
          c = cfg
          c%lmax = lmax_list(ik_); c%n = c%lmax + 1
          call model_init(mk, c%n)
          call make_integrator(c, ik)
          if (allocated(wk)) deallocate(wk)
          if (allocated(wlm_k)) deallocate(wlm_k)
          allocate(wk(c%n,c%n), wlm_k(0:c%lmax,-c%lmax:c%lmax))
          call ic_build_matrix_truncated(cfg, mk, wk)
          call advance_fixed(mk, ik, wk, dt_list(id), nst, it, nf, wl)
          if (nf > 0) call cfg_fail('spatial study: coarse run had unconverged nonlinear solves')
          call reconstruct_grid(mk, wk, nt, np, th, ph, om_k, psi)
          call matrix_to_coeffs(mk, wk, wlm_k)
          rows(irow)%lmax = c%lmax; rows(irow)%n = c%n; rows(irow)%dt = dt_list(id); rows(irow)%lcmp = lcmp
          num = sum((om_k - om_r)**2*area); den = sum(om_r**2*area)
          rows(irow)%err_l2 = sqrt(num/den)
          rows(irow)%err_max = maxval(abs(om_k - om_r))
          nc = 0.0_wp; dc = 0.0_wp
          do l = 1, lcmp
             do m = -l, l
                nc = nc + abs(wlm_k(l,m) - wlm_r(l,m))**2
                dc = dc + abs(wlm_r(l,m))**2
             end do
          end do
          rows(irow)%err_coeff = sqrt(nc/dc)
          if (ik_ > 1) rows(irow)%p_obs = log(rows(irow-1)%err_l2/rows(irow)%err_l2)/ &
               log(real(rows(irow)%n,wp)/real(rows(irow-1)%n,wp))
       end do
    end do
  end subroutine spatial_study

  !> Exact solution of dW/dt = (1/hbar)[Delta^{-1}W, W] for omega = a Y_10 + b Y_{l,m} + c.c.
  !> (Rossby-Haurwitz wave in solid-body rotation); derivation in docs/CONVENTIONS.md section 7:
  !>   b(t) = b exp(-i m alpha (1/2 - 1/(l(l+1))) t),  alpha = a sqrt(3/4pi).
  subroutine rossby_exact_matrix(model, a, l1, m1, b0, t, w)
    type(zeitlin_model_t), intent(in) :: model
    real(wp), intent(in) :: a, t
    integer, intent(in) :: l1, m1
    complex(wp), intent(in) :: b0
    complex(wp), intent(out) :: w(:,:)
    complex(wp), allocatable :: wlm(:,:), om(:,:)
    real(wp) :: alpha, freq, sg
    complex(wp) :: bt
    allocate(wlm(0:model%lmax,-model%lmax:model%lmax), om(model%n,model%n))
    alpha = a*sqrt(3.0_wp/four_pi)
    freq = real(m1,wp)*alpha*(0.5_wp - 1.0_wp/real(l1*(l1+1),wp))
    bt = b0*exp(-ci*freq*t)
    wlm = czero
    wlm(1,0) = cmplx(a, 0.0_wp, wp)
    wlm(l1,m1) = bt
    sg = 1.0_wp; if (mod(m1,2) == 1) sg = -1.0_wp
    wlm(l1,-m1) = sg*conjg(bt)
    call basis_coeffs_to_matrix(model%basis, wlm, om)
    call skew_from_hermitian(om, w)
  end subroutine rossby_exact_matrix

  !> Temporal convergence of both integrators against the exact Rossby-Haurwitz solution.
  subroutine rh_study(cfg, vc, rows)
    type(sim_config_t), intent(in) :: cfg
    type(verify_config_t), intent(in) :: vc
    type(rh_row_t), allocatable, intent(out) :: rows(:)
    type(zeitlin_model_t) :: model
    class(time_integrator_t), allocatable :: integ
    type(sim_config_t) :: c
    complex(wp), allocatable :: w0(:,:), w(:,:), wex(:,:)
    integer :: im, k, nst, irow
    integer(i8) :: it
    integer :: nf
    real(wp) :: wl, dt
    character(len=32) :: meths(2)
    meths = [character(len=32) :: 'isospectral_midpoint', 'rk4']
    call model_init(model, cfg%n)
    allocate(w0(cfg%n,cfg%n), w(cfg%n,cfg%n), wex(cfg%n,cfg%n))
    call rossby_exact_matrix(model, vc%rh_a, vc%rh_l, vc%rh_m, cmplx(vc%rh_b_re, vc%rh_b_im, wp), 0.0_wp, w0)
    call rossby_exact_matrix(model, vc%rh_a, vc%rh_l, vc%rh_m, cmplx(vc%rh_b_re, vc%rh_b_im, wp), cfg%t_final, wex)
    allocate(rows(2*vc%levels))
    irow = 0
    do im = 1, 2
       c = cfg; c%method = meths(im)
       call make_integrator(c, integ)
       do k = 1, vc%levels
          irow = irow + 1
          dt = vc%rh_h0/2.0_wp**(k-1)
          nst = nint(cfg%t_final/dt)
          if (abs(real(nst,wp)*dt - cfg%t_final) > 1.0e-9_wp*cfg%t_final) call cfg_fail('rh_h0 must divide t_final')
          w = w0
          call advance_fixed(model, integ, w, dt, nst, it, nf, wl)
          if (nf > 0) call cfg_fail('Rossby-Haurwitz study: unconverged nonlinear solve')
          rows(irow)%method = meths(im); rows(irow)%dt = dt; rows(irow)%n_steps = nst
          rows(irow)%err_rel = frobenius_norm(w - wex)/frobenius_norm(wex)
          if (k > 1) rows(irow)%p_obs = observed_order(rows(irow-1)%err_rel, rows(irow)%err_rel)
       end do
    end do
  end subroutine rh_study

  !> Error-controlled integration of w0 over [0, t_final] for each relative tolerance in tols (atol = 0, so the
  !> criterion is scale-invariant).  cfg_ad carries all other [adaptive] settings (mode = 'error_control').
  !> err_rel = ||W(T) - wref||_F / ||wref||_F.  Any controller failure or unconverged solve is a fatal error:
  !> a failed run must not appear as a data point.
  subroutine adaptive_study(cfg_ad, model, w0, wref, t_final, tols, label, rows)
    type(sim_config_t), intent(in) :: cfg_ad
    type(zeitlin_model_t), intent(inout) :: model
    complex(wp), intent(in) :: w0(:,:), wref(:,:)
    real(wp), intent(in) :: t_final, tols(:)
    character(len=*), intent(in) :: label
    type(adaptive_row_t), allocatable, intent(out) :: rows(:)
    type(sim_config_t) :: c
    class(time_integrator_t), allocatable :: integ
    type(controller_t) :: ctl
    type(step_stats_t) :: st
    complex(wp), allocatable :: w(:,:)
    real(wp), allocatable :: e0(:), e1(:)
    real(wp) :: t, target, hmin, hmax, wall
    integer :: k, nacc
    integer(i8) :: iters
    logical :: clipped, ok
    character(len=256) :: msg
    allocate(rows(size(tols)), w(size(w0,1), size(w0,2)), e0(size(w0,1)), e1(size(w0,1)))
    call hermitian_eigenvalues(-ci*w0, e0)
    do k = 1, size(tols)
       c = cfg_ad
       c%ad_mode = 'error_control'; c%ad_tol_abs = 0.0_wp; c%ad_tol_rel = tols(k)
       call make_integrator(c, integ)
       call controller_init(ctl, c)
       w = w0; t = 0.0_wp; nacc = 0; iters = 0_i8; hmin = huge(1.0_wp); hmax = 0.0_wp; wall = 0.0_wp
       do while (t < t_final)
          if (nacc >= c%ad_max_steps) call cfg_fail('adaptive_study('//trim(label)//'): max_steps reached')
          target = t_final
          call controller_advance(ctl, integ, model, w, target - t, st, clipped, ok, msg)
          if (.not. ok) call cfg_fail('adaptive_study('//trim(label)//'): controller failed: '//trim(msg))
          nacc = nacc + 1; iters = iters + st%nl_iterations; wall = wall + st%wall_time
          if (clipped) then
             t = target
          else
             t = t + st%dt; hmin = min(hmin, st%dt); hmax = max(hmax, st%dt)
          end if
       end do
       call hermitian_eigenvalues(-ci*w, e1)
       rows(k)%problem = label; rows(k)%tol = tols(k)
       rows(k)%n_accepted = nacc; rows(k)%n_rej_err = ctl%n_error_reject; rows(k)%n_rej_sol = ctl%n_solver_reject
       rows(k)%nl_iters = iters; rows(k)%dt_min = hmin; rows(k)%dt_max = hmax; rows(k)%wall = wall
       rows(k)%err_rel = frobenius_norm(w - wref)/frobenius_norm(wref)
       rows(k)%eig_rel = maxval(abs(e1 - e0))/maxval(abs(e0))
    end do
    do k = 2, size(tols)
       rows(k)%slope = log(rows(k)%err_rel/rows(k-1)%err_rel)/log(tols(k)/tols(k-1))
    end do
  end subroutine adaptive_study
end module error_analysis
