!> Time-integrator interface and step statistics.
!>
!> Every integrator extends `time_integrator_t` and implements `step`.  The driver
!> (simulation.f90) only sees the abstract type, so an integrator can be replaced or
!> extended (e.g. by an adaptive scheme) without touching the spatial discretisation.
!> `step_stats_t` already carries fields for step rejection and error estimates so that
!> adaptive information can be logged later without changing the diagnostics interface.
module integrator_types
  use precision
  use zeitlin_model
  implicit none
  private
  public :: step_stats_t, time_integrator_t, step_iface

  type :: step_stats_t
     real(wp) :: dt = 0.0_wp               !< step size used
     logical  :: accepted = .true.         !< fixed-step: always true (future: error control)
     integer  :: n_rejected = 0            !< rejected attempts in this step (future use)
     integer  :: nl_iterations = 0         !< nonlinear iterations (0 for explicit methods)
     real(wp) :: nl_residual = 0.0_wp      !< final ||W~_{k+1}-W~_k||_F / ||W_n||_F
     logical  :: nl_converged = .true.     !< .false. => tolerance NOT met (never silently accepted)
     real(wp) :: error_estimate = 0.0_wp   !< placeholder for a future local error estimator
     real(wp) :: wall_time = 0.0_wp        !< wall-clock seconds spent in this step
  end type step_stats_t

  type, abstract :: time_integrator_t
     character(len=32) :: name = 'unnamed'
     integer :: order = 0                  !< classical order of accuracy
     logical :: geometric = .false.        !< .true. if the update preserves the coadjoint orbit
   contains
     procedure(step_iface), deferred :: step
  end type time_integrator_t

  abstract interface
     !> Advance w by one step of size dt.
     subroutine step_iface(self, model, w, dt, stats)
       import :: time_integrator_t, zeitlin_model_t, step_stats_t, wp
       class(time_integrator_t), intent(inout) :: self
       type(zeitlin_model_t), intent(inout) :: model
       complex(wp), intent(inout) :: w(:,:)
       real(wp), intent(in) :: dt
       type(step_stats_t), intent(out) :: stats
     end subroutine step_iface
  end interface
end module integrator_types
