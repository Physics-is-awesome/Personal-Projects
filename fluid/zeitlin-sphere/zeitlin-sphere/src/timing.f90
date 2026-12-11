!> Named wall-clock accumulators for the performance report.
!>
!> Timers are INCLUSIVE: the integrator timer contains the nonlinear-solve,
!> commutator and Laplacian-solve time spent inside it.  Do not add the
!> categories up; see the performance report for the exact meaning.
module timing
  use precision, only: wp, i8
  implicit none
  private

  integer, parameter, public :: T_TOTAL      = 1  !< whole run
  integer, parameter, public :: T_COMMUTATOR = 2  !< matrix commutators [A,B]
  integer, parameter, public :: T_LAPLACIAN  = 3  !< Delta_N and Delta_N^{-1}
  integer, parameter, public :: T_INTEGRATOR = 4  !< time stepping (inclusive)
  integer, parameter, public :: T_NONLINEAR  = 5  !< implicit-stage solve (inclusive)
  integer, parameter, public :: T_OUTPUT     = 6  !< file output
  integer, parameter, public :: T_DIAGNOSTIC = 7  !< diagnostics (incl. eigensolves)
  integer, parameter, public :: T_LINALG     = 8  !< LU factor/solve in implicit stage
  integer, parameter, public :: N_TIMERS     = 8

  character(len=24), parameter, public :: timer_names(N_TIMERS) = [ character(len=24) :: &
       'total', 'commutator', 'laplacian', 'integrator', 'nonlinear_solve', &
       'output', 'diagnostics', 'linear_algebra' ]

  real(wp), save :: accum(N_TIMERS) = 0.0_wp
  real(wp), save :: tstart(N_TIMERS) = 0.0_wp
  integer(i8), save :: ncalls(N_TIMERS) = 0_i8
  logical, save :: running(N_TIMERS) = .false.

  public :: wall_time, timer_reset, timer_start, timer_stop, timer_elapsed, timer_calls
contains
  !> Wall-clock seconds from an arbitrary origin (monotonic system clock).
  function wall_time() result(t)
    real(wp) :: t
    integer(i8) :: c, r
    call system_clock(c, r)
    t = real(c, wp)/real(r, wp)
  end function wall_time

  subroutine timer_reset()
    accum = 0.0_wp; tstart = 0.0_wp; ncalls = 0_i8; running = .false.
  end subroutine timer_reset

  subroutine timer_start(id)
    integer, intent(in) :: id
    if (running(id)) return          ! tolerate re-entrant use (outermost call wins)
    running(id) = .true.
    tstart(id) = wall_time()
  end subroutine timer_start

  subroutine timer_stop(id)
    integer, intent(in) :: id
    if (.not. running(id)) return
    accum(id) = accum(id) + (wall_time() - tstart(id))
    ncalls(id) = ncalls(id) + 1_i8
    running(id) = .false.
  end subroutine timer_stop

  !> Seconds accumulated so far (includes a currently running interval).
  function timer_elapsed(id) result(t)
    integer, intent(in) :: id
    real(wp) :: t
    t = accum(id)
    if (running(id)) t = t + (wall_time() - tstart(id))
  end function timer_elapsed

  function timer_calls(id) result(n)
    integer, intent(in) :: id
    integer(i8) :: n
    n = ncalls(id)
  end function timer_calls
end module timing
