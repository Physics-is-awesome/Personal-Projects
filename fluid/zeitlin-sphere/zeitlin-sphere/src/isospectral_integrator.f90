!> Fixed-step isospectral Lie-Poisson integrator: the ISOSPECTRAL MIDPOINT METHOD.
!>
!> Reference: Modin & Viviani, "Lie-Poisson methods for isospectral flows",
!> Found. Comput. Math. 20 (2020) 889-921, arXiv:1808.02827, Theorem 4 with the
!> one-stage symplectic Runge-Kutta tableau a_11 = 1/2, b_1 = 1 (Gauss midpoint).
!> For dW/dt = [B(W), W] it reads
!>     X = -h (W_n + X/2) B(W~),   Y = h B(W~)(W_n + Y/2),   K = h B(W~)(X/2 + K/2),
!>     W~ = W_n + (X + Y + K)/2,   W_{n+1} = W_n + h [B(W~), W~].
!>
!> SIMPLIFICATION USED HERE (derived in docs/CONVENTIONS.md section 8 and verified
!> numerically in tests/test_integrator.f90).  Put  Bh = h B(W~)  and  A = I - Bh/2.  Eliminating
!> X, Y, K gives  W~ = A^{-1} W_n A^{-dagger}  (an implicit equation, since Bh depends on W~) and
!>     W_{n+1} = A^dagger W~ A = Q W_n Q^dagger,   Q = A^dagger A^{-1}  (Cayley transform).
!> For the Zeitlin model B(W) = (1/hbar) Delta_N^{-1} W is skew-Hermitian, so Q is UNITARY.
!> Consequences:
!>   * W_{n+1} is unitarily similar to W_n for ANY W~: the spectrum (hence every Casimir
!>     Tr W^k) and the skew-Hermitian/traceless structure are preserved to round-off,
!>     independently of the nonlinear-solver tolerance.
!>   * Second order (order of the underlying Gauss method), time-reversible.
!>   * The scheme is a Lie-Poisson (Poisson) map only when the implicit equation is solved
!>     exactly; the Hamiltonian is then conserved only up to a bounded O(h^2) oscillation,
!>     whose size depends on the solver tolerance.  (Not exact conservation!)
!>
!> NONLINEAR SOLVE.  Modin & Viviani use Newton iterations.  We use plain fixed-point
!> (Picard) iteration  W~_{k+1} = G(W~_k) = A_k^{-1} W_n A_k^{-dagger}, which is a contraction
!> for  h * ||B||  small enough (a CFL-like restriction, ~ h N max|omega| / 4); each
!> iteration costs one LU factorisation and two triangular solves.  Non-convergence is reported
!> in step_stats_t and never silently accepted.  A Newton-Krylov solver can be substituted
!> inside `isomp_step` without changing the interface.
module isospectral_integrator
  use precision
  use constants
  use lie_algebra
  use matrix_operations
  use zeitlin_model
  use integrator_types
  use timing
  implicit none
  private
  public :: isomp_t, isomp_init

  type, extends(time_integrator_t) :: isomp_t
     real(wp) :: tol_abs = 1.0e-13_wp      !< absolute tolerance on ||dW~||_F
     real(wp) :: tol_rel = 1.0e-13_wp      !< relative tolerance (times ||W_n||_F)
     integer  :: max_iter = 50
     logical  :: euler_predictor = .true.  !< initial guess W~_0 = W_n + (h/2) F(W_n)
     complex(wp), allocatable :: m(:,:)    !< W_n (copy)
     complex(wp), allocatable :: wt(:,:)   !< current iterate W~
     complex(wp), allocatable :: wnew(:,:)
     complex(wp), allocatable :: a(:,:)    !< A = I - Bh/2 (kept unfactored for the final update)
     complex(wp), allocatable :: alu(:,:)  !< LU factors of A
     complex(wp), allocatable :: x(:,:), tmp(:,:), bh(:,:), f(:,:)
     integer, allocatable :: ipiv(:)
   contains
     procedure :: step => isomp_step
  end type isomp_t

contains

  subroutine isomp_init(self, n, tol_abs, tol_rel, max_iter, euler_predictor)
    type(isomp_t), intent(out) :: self
    integer, intent(in) :: n, max_iter
    real(wp), intent(in) :: tol_abs, tol_rel
    logical, intent(in) :: euler_predictor
    if (max_iter < 1 .or. tol_abs < 0.0_wp .or. tol_rel < 0.0_wp .or. tol_abs + tol_rel <= 0.0_wp) then
       write(*,'(a)') 'FATAL: isomp_init: need max_iter>=1 and positive nonlinear tolerances.'
       error stop 2
    end if
    self%name = 'isospectral_midpoint'
    self%order = 2
    self%geometric = .true.
    self%tol_abs = tol_abs; self%tol_rel = tol_rel; self%max_iter = max_iter
    self%euler_predictor = euler_predictor
    allocate(self%m(n,n), self%wt(n,n), self%wnew(n,n), self%a(n,n), self%alu(n,n), &
             self%x(n,n), self%tmp(n,n), self%bh(n,n), self%f(n,n), self%ipiv(n))
  end subroutine isomp_init

  subroutine isomp_step(self, model, w, dt, stats)
    class(isomp_t), intent(inout) :: self
    type(zeitlin_model_t), intent(inout) :: model
    complex(wp), intent(inout) :: w(:,:)
    real(wp), intent(in) :: dt
    type(step_stats_t), intent(out) :: stats
    integer :: it, i, n
    real(wp) :: t0, normm, dnorm, tol
    n = model%n
    t0 = wall_time()
    call timer_start(T_INTEGRATOR)
    stats%dt = dt
    stats%accepted = .true.
    self%m = w
    normm = frobenius_norm(self%m)
    if (normm <= tiny(1.0_wp)) then                       ! W = 0 is a fixed point
       stats%nl_converged = .true.; stats%nl_residual = 0.0_wp
       call timer_stop(T_INTEGRATOR); stats%wall_time = wall_time() - t0
       return
    end if
    tol = self%tol_abs + self%tol_rel*normm

    ! ---- initial guess for the midpoint matrix W~
    self%wt = self%m
    if (self%euler_predictor) then
       call model_rhs(model, self%m, self%f)
       self%wt = self%m + 0.5_wp*dt*self%f
    end if

    ! ---- fixed-point iteration  W~_{k+1} = A_k^{-1} W_n A_k^{-dagger},  A_k = I - Bh(W~_k)/2
    call timer_start(T_NONLINEAR)
    stats%nl_converged = .false.
    do it = 1, self%max_iter
       call model_streamfunction(model, self%wt, self%bh)
       self%bh = (dt*model%inv_hbar)*self%bh                  ! Bh = h * (1/hbar) Delta_N^{-1} W~
       self%a = -0.5_wp*self%bh
       do i = 1, n
          self%a(i,i) = self%a(i,i) + cone
       end do
       call timer_start(T_LINALG)
       self%alu = self%a
       call lu_factor(self%alu, self%ipiv)
       self%x = self%m
       call lu_solve(self%alu, self%ipiv, self%x, 'N')        ! X = A^{-1} W_n
       self%x = conjg(transpose(self%x))                      ! X^dagger
       call lu_solve(self%alu, self%ipiv, self%x, 'N')        ! Z = A^{-1} X^dagger
       call timer_stop(T_LINALG)
       self%wnew = conjg(transpose(self%x))                   ! Z^dagger = X A^{-dagger} = A^{-1} W_n A^{-dagger}
       call skew_project(self%wnew)                           ! W~ is skew-Hermitian but NOT traceless: do not remove the trace
       dnorm = frobenius_norm(self%wnew - self%wt)
       self%wt = self%wnew
       stats%nl_iterations = it
       stats%nl_residual = dnorm/normm
       if (dnorm <= tol) then
          stats%nl_converged = .true.
          exit
       end if
    end do
    call timer_stop(T_NONLINEAR)

    ! ---- update  W_{n+1} = A^dagger W~ A  with the SAME A that produced W~ (= Q W_n Q^dagger,
    !      Q = A^dagger A^{-1} unitary), hence isospectral whether or not the iteration converged.
    call gemm(self%wt, self%a, self%tmp, 'N', 'N', cone, czero)       ! W~ A
    call gemm(self%a, self%tmp, w, 'C', 'N', cone, czero)             ! A^dagger (W~ A)
    call su_project(w)
    call timer_stop(T_INTEGRATOR)
    stats%wall_time = wall_time() - t0
  end subroutine isomp_step
end module isospectral_integrator
