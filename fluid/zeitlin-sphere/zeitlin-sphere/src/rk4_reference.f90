!> Classical fourth-order Runge-Kutta, provided ONLY as a non-geometric reference for
!> debugging and for generating accurate reference solutions in the convergence study.
!>
!> It is an ordinary explicit method applied to dW/dt = F(W): it does NOT preserve the
!> spectrum of W (Casimirs drift at O(h^4) per unit time) and is not a Lie-Poisson map.
!> It preserves the linear structure (skew-Hermitian, traceless) up to round-off, which we
!> re-impose with su_project after every step.
module rk4_reference
  use precision
  use constants
  use lie_algebra
  use zeitlin_model
  use integrator_types
  use timing
  implicit none
  private
  public :: rk4_t, rk4_init

  type, extends(time_integrator_t) :: rk4_t
     complex(wp), allocatable :: k1(:,:), k2(:,:), k3(:,:), k4(:,:), tmp(:,:)
   contains
     procedure :: step => rk4_step
  end type rk4_t

contains
  subroutine rk4_init(self, n)
    type(rk4_t), intent(out) :: self
    integer, intent(in) :: n
    self%name = 'rk4_nongeometric'
    self%order = 4
    self%geometric = .false.
    allocate(self%k1(n,n), self%k2(n,n), self%k3(n,n), self%k4(n,n), self%tmp(n,n))
  end subroutine rk4_init

  subroutine rk4_step(self, model, w, dt, stats)
    class(rk4_t), intent(inout) :: self
    type(zeitlin_model_t), intent(inout) :: model
    complex(wp), intent(inout) :: w(:,:)
    real(wp), intent(in) :: dt
    type(step_stats_t), intent(out) :: stats
    real(wp) :: t0
    t0 = wall_time()
    call timer_start(T_INTEGRATOR)
    stats%dt = dt; stats%accepted = .true.; stats%nl_iterations = 0; stats%nl_converged = .true.
    call model_rhs(model, w, self%k1)
    self%tmp = w + 0.5_wp*dt*self%k1
    call model_rhs(model, self%tmp, self%k2)
    self%tmp = w + 0.5_wp*dt*self%k2
    call model_rhs(model, self%tmp, self%k3)
    self%tmp = w + dt*self%k3
    call model_rhs(model, self%tmp, self%k4)
    w = w + (dt/6.0_wp)*(self%k1 + 2.0_wp*self%k2 + 2.0_wp*self%k3 + self%k4)
    call su_project(w)
    call timer_stop(T_INTEGRATOR)
    stats%wall_time = wall_time() - t0
  end subroutine rk4_step
end module rk4_reference
