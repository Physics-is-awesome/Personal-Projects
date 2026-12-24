!> Time-step controllers wrapped AROUND an existing fixed-step integrator.
!>
!> The integrator (isospectral_integrator.f90) is not modified: every controller only calls
!> `integ%step(model, w, dt, stats)` with a step size of its choosing.  Because each step of the
!> isospectral midpoint method is a unitary similarity W -> Q W Q^dagger (CONVENTIONS section 8),
!> spectrum and Casimirs are preserved to round-off for ANY sequence of step sizes.  What the
!> step-size sequence does influence is accuracy and the long-time behaviour of the Hamiltonian.
!>
!> Two controllers (selected by [adaptive].mode):
!>
!>  'error_control'      Local-error control by STEP DOUBLING.  One step of size h is compared with two
!>                       steps of size h/2.  With p the order of the method the local error of the
!>                       (more accurate) two-half-step result is estimated by
!>                           err = || W_{h/2,h/2} - W_h || / (2^p - 1)
!>                       measured in a scaled norm: err_scaled = err / (atol + rtol ||W_n||).  The step is
!>                       accepted if err_scaled <= 1 and the PROPAGATED state is the two-half-step result
!>                       (no local extrapolation: extrapolation would destroy isospectrality).
!>                       New step: h * clamp(safety * err_scaled^(-1/(p+1)), fac_min, fac_max).
!>                       NOT time-reversible.  Costs three nonlinear solves per attempt.
!>
!>  'reversible_density' Explicit time-reversible step-size control of Hairer & Soderlind, SIAM J. Sci.
!>                       Comput. (2005), doi:10.1137/040606995, eq. (3.1): with a step density rho,
!>                           rho_{n+1/2} = rho_n + eps*alpha*G(W_n)/2,   h_n = eps / rho_{n+1/2},
!>                           W_{n+1} = Phi_{h_n}(W_n),                   rho_{n+1} = rho_{n+1/2} + eps*alpha*G(W_{n+1})/2,
!>                       where G = grad Q . F / Q = d ln Q / dt for a monitor function Q.  Then rho ~ (Q/Q(W_0))^alpha
!>                       and h ~ eps * (Q(W_0)/Q(W))^alpha: the step is inversely proportional to the monitor.
!>                       The scheme is symmetric if Phi_h is symmetric (the isospectral midpoint method is) and
!>                       reversible if Q(-W) = Q(W) (the Euler flow is reversible under W -> -W, t -> -t because its
!>                       right-hand side is quadratic in W).  Monitors (config [adaptive].monitor), both even in W:
!>                       'stream_norm' Q = ||Delta_N^{-1}W||_F (dominated by the large scales: nearly constant in
!>                       many flows, so the step hardly adapts) and 'rate' Q = ||dW/dt||_F (grows when small
!>                       scales form).  The choice of monitor is a modelling decision, not a derived one.
!>                       This controller does NOT estimate or bound the local error; accuracy is set by the
!>                       setpoint eps (= the initial step) and is verified a posteriori.  Solver failures cannot be
!>                       repaired by shrinking the step (that would break the symmetry) and are therefore always
!>                       reported to the driver like in fixed-step runs.  Only the last step is shortened (to land
!>                       on t_final), which breaks the symmetry of that single step.
module step_controller
  use precision
  use lie_algebra, only: frobenius_norm
  use zeitlin_model
  use discrete_laplacian, only: lap_solve
  use matrix_operations, only: commutator
  use integrator_types
  use configuration, only: sim_config_t
  implicit none
  private
  public :: controller_t, controller_init, controller_advance, monitor_rate

  type :: controller_t
     character(len=24) :: mode = 'fixed'
     character(len=16) :: norm = 'frobenius'            !< 'frobenius' | 'streamfunction'
     character(len=8)  :: on_solver_failure = 'abort'   !< 'shrink' | 'abort'
     character(len=16) :: monitor = 'stream_norm'       !< reversible_density: 'stream_norm' | 'rate'
     character(len=24) :: controller = 'integral'       !< error_control: integral|pi|pid|gustafsson|fixed_safety
     character(len=24) :: estimator = 'double_step'      !< error_control: double_step|embedded_euler|richardson
     real(wp) :: atol = 0.0_wp, rtol = 0.0_wp
     real(wp) :: safety = 0.0_wp, fac_min = 0.0_wp, fac_max = 0.0_wp
     real(wp) :: dt_min = 0.0_wp, dt_max = 0.0_wp
     integer  :: max_reject = 0
     real(wp) :: dt_next = 0.0_wp                       !< proposed size of the next step
     ! controller history (error control)
     real(wp) :: err_prev = 1.0_wp, err_prev2 = 1.0_wp  !< previous scaled error estimates (1 = "no history")
     real(wp) :: dt_prev_step = 0.0_wp                  !< previous accepted step size
     logical  :: have_prev = .false.
     ! reversible density controller
     real(wp) :: eps = 0.0_wp, gain = 0.0_wp, rho = 1.0_wp, g_cur = 0.0_wp
     logical  :: g_valid = .false.
     ! counters
     integer  :: n_error_reject = 0, n_solver_reject = 0
     complex(wp), allocatable :: wsave(:,:), w1(:,:), d(:,:), b(:,:), f(:,:), df(:,:), t2(:,:), t3(:,:)
  end type controller_t

contains

  subroutine controller_init(c, cfg)
    type(controller_t), intent(out) :: c
    type(sim_config_t), intent(in) :: cfg
    integer :: n
    n = cfg%n
    allocate(c%wsave(n,n), c%w1(n,n), c%d(n,n), c%b(n,n), c%f(n,n), c%df(n,n), c%t2(n,n), c%t3(n,n))
    c%mode = cfg%ad_mode
    c%norm = cfg%ad_norm
    c%on_solver_failure = cfg%ad_on_solver_failure
    c%monitor = cfg%ad_monitor
    c%controller = cfg%ad_controller
    c%estimator = cfg%ad_estimator
    c%atol = cfg%ad_tol_abs; c%rtol = cfg%ad_tol_rel
    c%safety = cfg%ad_safety; c%fac_min = cfg%ad_fac_min; c%fac_max = cfg%ad_fac_max
    c%dt_min = cfg%ad_dt_min; c%dt_max = cfg%ad_dt_max
    c%max_reject = cfg%ad_max_reject
    c%dt_next = cfg%dt
    c%err_prev = 1.0_wp; c%err_prev2 = 1.0_wp; c%dt_prev_step = cfg%dt; c%have_prev = .false.
    c%eps = cfg%dt; c%gain = cfg%ad_gain; c%rho = 1.0_wp
    c%g_valid = .false.
  end subroutine controller_init

  !> Advance w by ONE accepted step.  dt_limit = largest step allowed (distance to the next time at
  !> which the driver needs the state: next output time or t_final).  clipped = .true. if the step
  !> was shortened to dt_limit.  ok = .false. (with msg) if the controller cannot continue: this must be
  !> treated as a fatal error by the caller, never ignored.
  subroutine controller_advance(c, integ, model, w, dt_limit, stats, clipped, ok, msg)
    type(controller_t), intent(inout) :: c
    class(time_integrator_t), intent(inout) :: integ
    type(zeitlin_model_t), intent(inout) :: model
    complex(wp), intent(inout) :: w(:,:)
    real(wp), intent(in) :: dt_limit
    type(step_stats_t), intent(out) :: stats
    logical, intent(out) :: clipped, ok
    character(len=*), intent(out) :: msg
    ok = .true.; msg = ''; clipped = .false.
    select case (trim(c%mode))
    case ('error_control')
       call advance_error_control(c, integ, model, w, dt_limit, stats, clipped, ok, msg)
    case ('reversible_density')
       call advance_reversible(c, integ, model, w, dt_limit, stats, clipped, ok, msg)
    case default
       write(msg,'(a)') 'controller_advance called with mode "'//trim(c%mode)//'"'
       ok = .false.
    end select
  end subroutine controller_advance

  ! ------------------------------------------------------------------ error control
  subroutine advance_error_control(c, integ, model, w, dt_limit, stats, clipped, ok, msg)
    type(controller_t), intent(inout) :: c
    class(time_integrator_t), intent(inout) :: integ
    type(zeitlin_model_t), intent(inout) :: model
    complex(wp), intent(inout) :: w(:,:)
    real(wp), intent(in) :: dt_limit
    type(step_stats_t), intent(out) :: stats
    logical, intent(out) :: clipped, ok
    character(len=*), intent(out) :: msg
    type(step_stats_t) :: s1, s2, s3
    integer :: p, nrej, iters
    real(wp) :: h, dt_prev, err, fac, cand, wall, resid, den
    logical :: conv
    p = integ%order
    if (p < 1) then
       ok = .false.; msg = 'error control needs an integrator with a known order'; return
    end if
    ok = .true.; msg = ''
    stats = step_stats_t()
    dt_prev = c%dt_next
    h = c%dt_next
    clipped = .false.
    if (h >= dt_limit*(1.0_wp - 1.0e-12_wp)) then
       h = dt_limit; clipped = .true.
    end if
    nrej = 0; iters = 0; wall = 0.0_wp; err = 0.0_wp; fac = 1.0_wp; resid = 0.0_wp
    c%wsave = w
    do
       select case (trim(c%estimator))
       case ('double_step', 'richardson')
          c%w1 = c%wsave
          call integ%step(model, c%w1, h, s1)
          w = c%wsave
          call integ%step(model, w, 0.5_wp*h, s2)
          call integ%step(model, w, 0.5_wp*h, s3)
          iters = iters + s1%nl_iterations + s2%nl_iterations + s3%nl_iterations
          wall = wall + s1%wall_time + s2%wall_time + s3%wall_time
          resid = max(s1%nl_residual, s2%nl_residual, s3%nl_residual)
          conv = s1%nl_converged .and. s2%nl_converged .and. s3%nl_converged
          if (conv) then
             c%d = w - c%w1
             den = c%atol + c%rtol*err_norm(c, model, c%wsave)
             err = err_norm(c, model, c%d)/real(2**p - 1, wp)/den
          end if
       case ('embedded_euler')
          ! Embedded lower-order estimate: compare order-2 midpoint (propagated) with explicit Euler (order 1).
          ! Difference is O(h^2) => local error estimate for the Euler solution; exponent uses k = p_low+1 = 2.
          call model_rhs(model, c%wsave, c%f)
          c%w1 = c%wsave + h*c%f           ! Euler (lower order)
          w = c%wsave
          call integ%step(model, w, h, s1) ! midpoint (propagated)
          iters = iters + s1%nl_iterations
          wall = wall + s1%wall_time
          resid = s1%nl_residual
          conv = s1%nl_converged
          if (conv) then
             c%d = w - c%w1
             den = c%atol + c%rtol*err_norm(c, model, c%wsave)
             err = err_norm(c, model, c%d)/den
          end if
       case ('defect')
          ! Defect-based estimate (trapezoidal defect): one midpoint step, then
          ! d = (W1-W0) - h/2*(F(W0)+F(W1)), which is O(h^3) for smooth solutions.
          ! Propagates the isospectral midpoint result.
          w = c%wsave
          call integ%step(model, w, h, s1)
          iters = iters + s1%nl_iterations
          wall = wall + s1%wall_time
          resid = s1%nl_residual
          conv = s1%nl_converged
          if (conv) then
             call model_rhs(model, c%wsave, c%f)
             call model_rhs(model, w, c%df)
             c%d = (w - c%wsave) - 0.5_wp*h*(c%f + c%df)
             den = c%atol + c%rtol*err_norm(c, model, c%wsave)
             err = err_norm(c, model, c%d)/den
          end if
       case ('spectral')
          ! Spectral error estimate: double-step difference measured in the streamfunction (spectrally weighted)
          ! norm, emphasizing large-scale / modal error content. Propagates the two-half-step result.
          c%w1 = c%wsave
          call integ%step(model, c%w1, h, s1)
          w = c%wsave
          call integ%step(model, w, 0.5_wp*h, s2)
          call integ%step(model, w, 0.5_wp*h, s3)
          iters = iters + s1%nl_iterations + s2%nl_iterations + s3%nl_iterations
          wall = wall + s1%wall_time + s2%wall_time + s3%wall_time
          resid = max(s1%nl_residual, s2%nl_residual, s3%nl_residual)
          conv = s1%nl_converged .and. s2%nl_converged .and. s3%nl_converged
          if (conv) then
             c%d = w - c%w1
             call lap_solve(model%lap, c%d, c%b)
             call lap_solve(model%lap, c%wsave, c%t2)
             den = c%atol + c%rtol*frobenius_norm(c%t2)
             err = frobenius_norm(c%b)/real(2**p - 1, wp)/den
          end if
       case default
          w = c%wsave
          ok = .false.
          msg = 'unsupported error estimator "'//trim(c%estimator)//'"'
          call fill_stats(.false.); return
       end select

       if (.not. conv) then
          if (trim(c%on_solver_failure) == 'abort') then
             w = c%wsave
             ok = .false.
             write(msg,'(a,es10.3,a,es10.3,a)') 'nonlinear solver did not converge for h = ', h, &
                  ' (residual ', resid, '); adaptive.on_solver_failure = "abort"'
             call fill_stats(.false.)
             return
          end if
          c%n_solver_reject = c%n_solver_reject + 1
          fac = 0.5_wp
          err = huge(1.0_wp)
       else
          if (.not. (err <= huge(1.0_wp))) then
             w = c%wsave; ok = .false.; msg = 'non-finite error estimate'; call fill_stats(.false.); return
          end if
          fac = controller_factor(c, err, p)
          if (err <= 1.0_wp) exit                              ! accepted
          c%n_error_reject = c%n_error_reject + 1
       end if
       ! rejected
       w = c%wsave
       nrej = nrej + 1
       if (nrej > c%max_reject) then
          ok = .false.
          write(msg,'(a,i0,a,es10.3)') 'more than ', c%max_reject, ' consecutive rejections; last h = ', h
          call fill_stats(.false.); return
       end if
       h = h*min(fac, 1.0_wp)
       clipped = .false.
       if (h < c%dt_min) then
          ok = .false.
          write(msg,'(a,es10.3,a,es10.3)') 'step size fell below dt_min: h = ', h, ' < ', c%dt_min
          call fill_stats(.false.); return
       end if
    end do
    ! accepted
    if (nrej > 0) fac = min(fac, 1.0_wp)
    cand = h*fac
    if (clipped .and. fac >= 1.0_wp) cand = max(cand, dt_prev)   ! a step shortened only to hit a target is no evidence to shrink
    c%dt_next = min(c%dt_max, max(c%dt_min, cand))
    c%err_prev2 = c%err_prev
    c%err_prev = max(err, 1.0e-16_wp)
    c%dt_prev_step = h
    c%have_prev = .true.
    call fill_stats(.true.)
  contains
    subroutine fill_stats(accepted)
      logical, intent(in) :: accepted
      stats%dt = h; stats%accepted = accepted; stats%n_rejected = nrej
      stats%nl_iterations = iters; stats%nl_residual = resid
      stats%nl_converged = accepted; stats%error_estimate = merge(err, 0.0_wp, err < huge(1.0_wp))
      stats%wall_time = wall
    end subroutine fill_stats
  end subroutine advance_error_control

  !> Step-size factor from the selected controller. err is the scaled error (<=1 means accept).
  !> p is the integrator order (used to set the base exponent k = p+1 for double-step, or 2 for embedded Euler).
  real(wp) function controller_factor(c, err, p) result(fac)
    type(controller_t), intent(in) :: c
    real(wp), intent(in) :: err
    integer, intent(in) :: p
    real(wp) :: k, e, e1, e2, kI, kP, kD
    select case (trim(c%estimator))
    case ('embedded_euler')
       k = 2.0_wp                 ! error is O(h^2) (lower-order estimate)
    case ('defect')
       k = 3.0_wp                 ! trapezoidal defect is O(h^3)
    case default
       k = real(p + 1, wp)        ! double-step/Richardson/spectral: error is O(h^(p+1))
    end select
    e = max(err, 1.0e-16_wp)
    e1 = max(c%err_prev, 1.0e-16_wp)
    e2 = max(c%err_prev2, 1.0e-16_wp)
    select case (trim(c%controller))
    case ('integral', 'fixed_safety')
       fac = c%safety * e**(-1.0_wp/k)
    case ('pi')
       kI = 0.8_wp/k; kP = 0.31_wp/k
       if (c%have_prev) then
          fac = c%safety * e**(-kI) * e1**(kP)
       else
          fac = c%safety * e**(-1.0_wp/k)
       end if
    case ('pid')
       kI = 0.58_wp/k; kP = 0.21_wp/k; kD = 0.10_wp/k
       if (c%have_prev) then
          fac = c%safety * e**(-kI) * e1**(kP) * e2**(-kD)
       else
          fac = c%safety * e**(-1.0_wp/k)
       end if
    case ('gustafsson')
       ! Gustafsson (1991) predictive controller: I on first step / after reject-like history, else PI with shift.
       if (c%have_prev) then
          kI = 0.4_wp/k; kP = 0.2_wp/k
          fac = c%safety * e**(-kI) * (e/e1)**(-kP)
       else
          fac = c%safety * e**(-1.0_wp/k)
       end if
    case default
       fac = c%safety * e**(-1.0_wp/k)
    end select
    fac = min(c%fac_max, max(c%fac_min, fac))
  end function controller_factor

  !> Norm used for the error estimate: Frobenius norm of the matrix, or of its stream matrix Delta^{-1} X
  !> (weights the large scales: 1/(l(l+1)) per harmonic).  X must be traceless (differences of su(N) elements are).
  function err_norm(c, model, x) result(r)
    type(controller_t), intent(inout) :: c
    type(zeitlin_model_t), intent(in) :: model
    complex(wp), intent(in) :: x(:,:)
    real(wp) :: r
    if (trim(c%norm) == 'streamfunction') then
       call lap_solve(model%lap, x, c%b)
       r = frobenius_norm(c%b)
    else
       r = frobenius_norm(x)
    end if
  end function err_norm

  ! ------------------------------------------------------------------ reversible step-density control
  !> G(W) = d ln Q/dt along the flow for the selected monitor Q (both are even in W, as reversibility requires):
  !>   'stream_norm':  Q = ||B||_F, B = Delta^{-1} W         G = Re<B, Delta^{-1}F> / ||B||^2
  !>   'rate':         Q = ||F(W)||_F = ||dW/dt||_F          G = Re<F, DF(W)[F]> / ||F||^2,
  !>                   DF(W)[V] = (1/hbar) ( [Delta^{-1}V, W] + [B, V] )   (Jacobian-vector product).
  !> ('rate' is the relative rate of change since ||W||_F is a Casimir; it grows when small scales form.)
  subroutine monitor_rate(c, model, w, g, ok)
    type(controller_t), intent(inout) :: c
    type(zeitlin_model_t), intent(inout) :: model
    complex(wp), intent(in) :: w(:,:)
    real(wp), intent(out) :: g
    logical, intent(out) :: ok
    real(wp) :: q2
    call model_rhs(model, w, c%f)                  ! also leaves B(W) in model%bwork
    c%b = model%bwork
    if (trim(c%monitor) == 'rate') then
       call lap_solve(model%lap, c%f, c%df)        ! Delta^{-1} F
       call commutator(c%df, w, c%t2)              ! [Delta^{-1}F, W]
       call commutator(c%b, c%f, c%t3)             ! [B, F]
       c%t2 = model%inv_hbar*(c%t2 + c%t3)         ! DF(W)[F]
       q2 = sum(abs(c%f)**2)
       ok = q2 > 0.0_wp
       if (ok) then
          g = sum(real(conjg(c%f)*c%t2, wp))/q2
       else
          g = 0.0_wp
       end if
    else
       call lap_solve(model%lap, c%f, c%df)
       q2 = sum(abs(c%b)**2)
       ok = q2 > 0.0_wp
       if (ok) then
          g = sum(real(conjg(c%b)*c%df, wp))/q2
       else
          g = 0.0_wp
       end if
    end if
  end subroutine monitor_rate

  subroutine advance_reversible(c, integ, model, w, dt_limit, stats, clipped, ok, msg)
    type(controller_t), intent(inout) :: c
    class(time_integrator_t), intent(inout) :: integ
    type(zeitlin_model_t), intent(inout) :: model
    complex(wp), intent(inout) :: w(:,:)
    real(wp), intent(in) :: dt_limit
    type(step_stats_t), intent(out) :: stats
    logical, intent(out) :: clipped, ok
    character(len=*), intent(out) :: msg
    real(wp) :: rho_half, h, hused, gnew
    logical :: gok
    ok = .true.; msg = ''; clipped = .false.
    if (.not. c%g_valid) then
       call monitor_rate(c, model, w, c%g_cur, gok)
       if (.not. gok) then
          ok = .false.; msg = 'monitor function Q(W) vanishes (steady state?): step density undefined'; return
       end if
       c%rho = 1.0_wp
       c%g_valid = .true.
    end if
    rho_half = c%rho + 0.5_wp*c%eps*c%gain*c%g_cur
    if (.not. (rho_half > 0.0_wp)) then
       ok = .false.; write(msg,'(a,es10.3)') 'step density became non-positive: rho = ', rho_half; return
    end if
    h = c%eps/rho_half
    if (h < c%dt_min .or. h > c%dt_max) then
       ok = .false.
       write(msg,'(a,es10.3,a,es10.3,a,es10.3,a)') 'reversible controller requested h = ', h, ' outside [dt_min, dt_max] = [', &
            c%dt_min, ', ', c%dt_max, '] (the step cannot be clipped without breaking reversibility)'
       return
    end if
    hused = h
    if (hused >= dt_limit*(1.0_wp - 1.0e-12_wp)) then
       hused = dt_limit; clipped = .true.
    end if
    call integ%step(model, w, hused, stats)
    stats%dt = hused
    c%dt_next = h
    if (.not. stats%nl_converged) return              ! reported by the driver exactly as in fixed-step runs
    call monitor_rate(c, model, w, gnew, gok)
    if (.not. gok) then
       ok = .false.; msg = 'monitor function Q(W) vanishes (steady state?): step density undefined'; return
    end if
    c%rho = rho_half + 0.5_wp*c%eps*c%gain*gnew
    c%g_cur = gnew
    stats%error_estimate = 0.0_wp                        ! no local error estimate in this mode
  end subroutine advance_reversible
end module step_controller
