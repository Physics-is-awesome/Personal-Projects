!> Tests of the adaptive time-stepping layer (step_controller + adaptive loop in simulation).
!> Properties checked are exact structural ones, not "the step looked reasonable":
!>   * scale covariance:  W -> lambda W, t -> t/lambda maps solutions of the Zeitlin equations to solutions
!>     (the right-hand side is quadratic), and a relative tolerance is invariant under it, so the controllers
!>     must produce the SAME step sequence scaled by 1/lambda;
!>   * reversibility of the augmented step-density scheme (Hairer-Soderlind):  forward n steps, apply the
!>     reversing involution W -> -W (with rho kept, G -> -G), n more steps: initial state and rho = 1 recovered;
!>   * isospectrality for arbitrary step sequences, exact landing on t_final / output times;
!>   * the rejection, solver-failure and abort paths are exercised and reported (never silent).
program test_adaptive
  use precision
  use configuration
  use zeitlin_model
  use initial_conditions
  use integrator_types
  use step_controller
  use simulation
  use test_utils
  implicit none

  call test_header('error control: scale covariance (amplitude 2, half the time == amplitude 1)')
  call t_scale_error()
  call test_header('reversible density control: scale covariance')
  call t_scale_reversible('stream_norm')
  call t_scale_reversible('rate')
  call test_header('reversible density control: reversibility of the augmented scheme')
  call t_reversibility('stream_norm')
  call t_reversibility('rate')
  call test_header('error control: rejections, isospectrality, landing on t_final')
  call t_rejections()
  call test_header('error control: time-based output lands exactly on output times')
  call t_output_times()
  call test_header('error control: solver failure -> shrink (reported) or abort')
  call t_solver_failure()
  call test_header('controllers fail loudly: dt_min, max_steps')
  call t_abort_paths()
  call test_summary('test_adaptive')

contains

  subroutine test_fail_now(msg)
    character(len=*), intent(in) :: msg
    write(*,'(a,a)') 'FATAL in test setup: ', msg
    error stop 1
  end subroutine test_fail_now

  subroutine base(c, n)
    type(sim_config_t), intent(out) :: c
    integer, intent(in) :: n
    call config_load(c, 'config/sample.toml')
    c%lmax = n - 1; c%n = n
    c%ic_type = 'vortices'; c%amplitude = 1.0_wp
    c%dt = 0.05_wp; c%t_final = 1.0_wp; c%n_steps = 100000
    c%diag_every = 1; c%snapshot_every = 0; c%fields_every = 0; c%fields_format = 'none'
    c%nl_tol_abs = 1.0e-14_wp; c%nl_tol_rel = 1.0e-14_wp; c%nl_max_iter = 80; c%nl_on_failure = 'abort'
    c%ad_mode = 'error_control'; c%ad_norm = 'frobenius'; c%ad_on_solver_failure = 'shrink'
    c%ad_tol_abs = 0.0_wp; c%ad_tol_rel = 1.0e-6_wp
    c%ad_safety = 0.9_wp; c%ad_fac_min = 0.2_wp; c%ad_fac_max = 3.0_wp
    c%ad_dt_min = 1.0e-6_wp; c%ad_dt_max = 0.5_wp; c%ad_max_steps = 100000; c%ad_max_reject = 20
    c%ad_gain = 1.0_wp; c%ad_monitor = 'stream_norm'; c%ad_output_dt = 0.0_wp
  end subroutine base

  subroutine t_scale_error()
    type(sim_config_t) :: c1, c2
    type(sim_result_t) :: r1, r2
    real(wp) :: lam
    lam = 2.0_wp
    call base(c1, 16)
    c2 = c1
    c2%amplitude = lam; c2%t_final = c1%t_final/lam; c2%dt = c1%dt/lam
    c2%ad_dt_min = c1%ad_dt_min/lam; c2%ad_dt_max = c1%ad_dt_max/lam
    call run_simulation(c1, r1, .false., .false.)
    call run_simulation(c2, r2, .false., .false.)
    call check_true('both runs completed', .not. r1%aborted .and. .not. r2%aborted)
    call check_true('identical number of accepted steps', r1%steps_done == r2%steps_done)
    call check_true('identical number of rejected steps', r1%n_error_rejects == r2%n_error_rejects)
    call check_true('more than 5 steps were taken (test is not vacuous)', r1%steps_done > 5)
    call check_small('|lambda W_1(T) - W_2(T/lambda)|_F / |lambda W_1|_F', &
         sqrt(sum(abs(lam*r1%w - r2%w)**2))/(lam*sqrt(sum(abs(r1%w)**2))), 1.0e-9_wp)
    call check_small('|t_end - t_final| (exact landing)', abs(r1%t_end - c1%t_final), 1.0e-15_wp)
    call check_close('smallest chosen step scales as 1/lambda', r2%dt_min_used*lam, r1%dt_min_used, 1.0e-6_wp*r1%dt_min_used)
  end subroutine t_scale_error

  subroutine t_scale_reversible(mon)
    character(len=*), intent(in) :: mon
    type(sim_config_t) :: c1, c2
    type(sim_result_t) :: r1, r2
    real(wp) :: lam
    lam = 2.0_wp
    call base(c1, 16)
    c1%ad_mode = 'reversible_density'; c1%ad_monitor = mon; c1%t_final = 2.0_wp; c1%dt = 0.04_wp
    c1%ad_dt_min = 1.0e-4_wp; c1%ad_dt_max = 0.5_wp
    c2 = c1
    c2%amplitude = lam; c2%t_final = c1%t_final/lam; c2%dt = c1%dt/lam       ! eps scales like the time unit
    c2%ad_dt_min = c1%ad_dt_min/lam; c2%ad_dt_max = c1%ad_dt_max/lam
    call run_simulation(c1, r1, .false., .false.)
    call run_simulation(c2, r2, .false., .false.)
    call check_true('['//mon//'] both runs completed', .not. r1%aborted .and. .not. r2%aborted)
    call check_true('['//mon//'] identical number of steps', r1%steps_done == r2%steps_done)
    call check_small('['//mon//'] |lambda W_1(T) - W_2(T/lambda)| / |lambda W_1|', &
         sqrt(sum(abs(lam*r1%w - r2%w)**2))/(lam*sqrt(sum(abs(r1%w)**2))), 1.0e-9_wp)
    ! only the 'rate' monitor produces appreciable step variation in this flow (measured: 'stream_norm' changes dt by ~0.1%)
    if (mon == 'rate') call check_true('[rate] step size varies: max/min dt > 1.005', r1%dt_max_used > 1.005_wp*r1%dt_min_used)
  end subroutine t_scale_reversible

  !> (S o Phi)^2 = id for the augmented map (W, rho):  S(W, rho) = (-W, rho), G(-W) = -G(W).
  subroutine t_reversibility(mon)
    character(len=*), intent(in) :: mon
    type(sim_config_t) :: c
    type(zeitlin_model_t) :: model
    class(time_integrator_t), allocatable :: integ
    type(controller_t) :: ctl
    type(step_stats_t) :: st
    complex(wp), allocatable :: w(:,:), w0(:,:)
    logical :: clipped, ok
    character(len=200) :: msg
    integer :: k, nstep
    real(wp) :: rho_n, g_n
    nstep = 40
    call base(c, 16)
    c%ad_mode = 'reversible_density'; c%ad_monitor = mon; c%dt = 0.03_wp; c%ad_dt_min = 1.0e-4_wp; c%ad_dt_max = 0.5_wp
    call model_init(model, c%n)
    allocate(w(c%n,c%n), w0(c%n,c%n))
    call ic_build_matrix(c, model, w0)
    w = w0
    call make_integrator(c, integ)
    call controller_init(ctl, c)
    do k = 1, nstep
       call controller_advance(ctl, integ, model, w, huge(1.0_wp), st, clipped, ok, msg)
       if (.not. ok) call test_fail_now('forward step failed: '//trim(msg))
    end do
    rho_n = ctl%rho; g_n = ctl%g_cur
    call check_true('['//mon//'] rho moved away from 1 by more than round-off (the test is not vacuous)', abs(rho_n - 1.0_wp) > 1.0e-6_wp)
    w = -w                                    ! reversing involution
    ctl%rho = rho_n; ctl%g_cur = -g_n; ctl%g_valid = .true.
    do k = 1, nstep
       call controller_advance(ctl, integ, model, w, huge(1.0_wp), st, clipped, ok, msg)
       if (.not. ok) call test_fail_now('backward step failed: '//trim(msg))
    end do
    call check_small('['//mon//'] |W_back + W_0|_F / |W_0|_F', sqrt(sum(abs(w + w0)**2))/sqrt(sum(abs(w0)**2)), 1.0e-11_wp)
    call check_small('['//mon//'] |rho_back - 1|', abs(ctl%rho - 1.0_wp), 1.0e-11_wp)
  end subroutine t_reversibility

  subroutine t_rejections()
    type(sim_config_t) :: c
    type(sim_result_t) :: r
    call base(c, 16)
    c%dt = 0.4_wp; c%ad_dt_max = 0.5_wp; c%ad_tol_rel = 1.0e-7_wp          ! deliberately far too large initial step
    call run_simulation(c, r, .false., .false.)
    call check_true('completed', .not. r%aborted)
    call check_true('the rejection path was exercised (>= 1 error rejection)', r%n_error_rejects >= 1)
    call check_small('|t_end - t_final|', abs(r%t_end - c%t_final), 1.0e-15_wp)
    call check_small('eigenvalue rel. error with variable steps (exact invariant)', r%max_eig_rel_err, 1.0e-12_wp)
    call check_small('Casimir rel. errors with variable steps (exact invariants)', maxval(r%max_cas_rel_err), 1.0e-11_wp)
    call check_small('skew-Hermitian error', r%max_skew_err, 1.0e-12_wp)
    call check_true('the rejected initial step was reduced (first accepted dt < proposed dt)', r%hist_dt(2) < c%dt)
  end subroutine t_rejections

  subroutine t_output_times()
    type(sim_config_t) :: c
    type(sim_result_t) :: r
    integer :: k
    real(wp) :: worst
    call base(c, 16)
    c%t_final = 1.0_wp; c%ad_output_dt = 0.25_wp; c%diag_every = 1
    call run_simulation(c, r, .false., .false.)
    call check_true('completed', .not. r%aborted)
    call check_true('5 diagnostic records (t = 0, .25, .5, .75, 1)', size(r%hist_t) == 5)
    worst = 0.0_wp
    do k = 1, min(5, size(r%hist_t))
       worst = max(worst, abs(r%hist_t(k) - 0.25_wp*real(k - 1, wp)))
    end do
    call check_small('output times exact', worst, 1.0e-15_wp)
  end subroutine t_output_times

  subroutine t_solver_failure()
    type(sim_config_t) :: c
    type(sim_result_t) :: r
    call base(c, 16)
    c%nl_max_iter = 3; c%nl_tol_abs = 1.0e-14_wp; c%nl_tol_rel = 1.0e-14_wp
    c%dt = 0.2_wp; c%ad_dt_max = 0.3_wp; c%ad_tol_rel = 1.0e-2_wp; c%ad_on_solver_failure = 'shrink'
    call run_simulation(c, r, .false., .false.)
    call check_true('shrink: completed', .not. r%aborted)
    call check_true('shrink: solver rejections were counted', r%n_solver_rejects >= 1)
    call check_true('shrink: no unconverged solve was accepted', r%nl_failures == 0)
    c%ad_on_solver_failure = 'abort'
    call run_simulation(c, r, .false., .false.)
    call check_true('abort: run stopped', r%aborted)
    call check_true('abort: message names the solver', index(r%message, 'nonlinear solver') > 0)
  end subroutine t_solver_failure

  subroutine t_abort_paths()
    type(sim_config_t) :: c
    type(sim_result_t) :: r
    call base(c, 16)
    c%ad_tol_rel = 1.0e-14_wp; c%ad_dt_min = 0.01_wp; c%dt = 0.05_wp         ! tolerance needs h << dt_min
    call run_simulation(c, r, .false., .false.)
    call check_true('dt_min violation aborts', r%aborted .and. (index(r%message, 'dt_min') > 0))
    call base(c, 16)
    c%ad_max_steps = 5; c%n_steps = 5
    call run_simulation(c, r, .false., .false.)
    call check_true('max_steps aborts', r%aborted .and. (index(r%message, 'max_steps') > 0))
  end subroutine t_abort_paths
end program test_adaptive
