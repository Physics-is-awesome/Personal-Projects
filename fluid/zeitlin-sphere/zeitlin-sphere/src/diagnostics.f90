!> Diagnostics: Hamiltonian, Casimirs, isospectrality, matrix structure, solver and timing data.
!>
!> EXACT invariants of the continuous-time Zeitlin flow: eigenvalues of W (=> all Casimirs),
!> H_N.  What the INTEGRATOR guarantees: eigenvalues/Casimirs/structure to round-off (isospectral
!> midpoint); H_N only to the O(h^2) accuracy of the method.  The diagnostics here simply measure;
!> they never assume a property holds.
module diagnostics
  use precision
  use constants
  use lie_algebra
  use matrix_operations
  use zeitlin_model
  use hamiltonian
  use casimirs
  use integrator_types
  use timing
  implicit none
  private
  public :: diagnostics_t, diag_record_t, diag_init, diag_evaluate, diag_header, diag_row

  type :: diag_record_t
     integer :: step = 0
     real(wp) :: time = 0.0_wp
     real(wp) :: h = 0.0_wp, h_rel_err = 0.0_wp
     real(wp), allocatable :: cas(:), cas_rel_err(:)
     real(wp) :: eig_max_err = 0.0_wp, eig_rel_err = 0.0_wp
     real(wp) :: trace_err = 0.0_wp, skew_err = 0.0_wp, frob = 0.0_wp
     type(step_stats_t) :: stats                 !< stats of the most recent step
     integer :: accepted_steps = 0, rejected_steps = 0
     integer(i8) :: nl_iters_total = 0_i8
     integer :: nl_failures = 0
     real(wp) :: wall_cum = 0.0_wp
  end type diag_record_t

  type :: diagnostics_t
     integer :: n = 0
     integer, allocatable :: powers(:)
     real(wp) :: h0 = 0.0_wp
     real(wp), allocatable :: c0(:), eig0(:)
     real(wp) :: rel_floor = 0.0_wp
     integer :: accepted = 0, rejected = 0, nl_failures = 0
     integer(i8) :: nl_iters_total = 0_i8
     complex(wp), allocatable :: om(:,:), b(:,:)
  end type diagnostics_t

contains

  subroutine diag_init(d, model, w0, powers, rel_floor)
    type(diagnostics_t), intent(out) :: d
    type(zeitlin_model_t), intent(in) :: model
    complex(wp), intent(in) :: w0(:,:)
    integer, intent(in) :: powers(:)
    real(wp), intent(in) :: rel_floor
    d%n = model%n
    d%powers = powers
    d%rel_floor = rel_floor
    allocate(d%c0(size(powers)), d%eig0(model%n), d%om(model%n,model%n), d%b(model%n,model%n))
    call timer_start(T_DIAGNOSTIC)
    call model_streamfunction(model, w0, d%b)
    d%h0 = hamiltonian_from_psi(d%b, w0)
    call hermitian_from_skew(w0, d%om)
    call casimir_traces(d%om, powers, d%c0)
    call hermitian_eigenvalues(d%om, d%eig0)
    call timer_stop(T_DIAGNOSTIC)
  end subroutine diag_init

  !> Fill a record for the state w at (step, time), given the stats of the last step.
  subroutine diag_evaluate(d, model, w, step, time, stats, wall_cum, rec)
    type(diagnostics_t), intent(inout) :: d
    type(zeitlin_model_t), intent(in) :: model
    complex(wp), intent(in) :: w(:,:)
    integer, intent(in) :: step
    real(wp), intent(in) :: time, wall_cum
    type(step_stats_t), intent(in) :: stats
    type(diag_record_t), intent(out) :: rec
    real(wp), allocatable :: lam(:)
    integer :: k
    call timer_start(T_DIAGNOSTIC)
    allocate(lam(d%n), rec%cas(size(d%powers)), rec%cas_rel_err(size(d%powers)))
    rec%step = step; rec%time = time; rec%stats = stats; rec%wall_cum = wall_cum
    call model_streamfunction(model, w, d%b)
    rec%h = hamiltonian_from_psi(d%b, w)
    rec%h_rel_err = abs(rec%h - d%h0)/max(abs(d%h0), d%rel_floor)
    call hermitian_from_skew(w, d%om)
    call casimir_traces(d%om, d%powers, rec%cas)
    do k = 1, size(d%powers)
       rec%cas_rel_err(k) = abs(rec%cas(k) - d%c0(k))/max(abs(d%c0(k)), d%rel_floor)
    end do
    call hermitian_eigenvalues(d%om, lam)          ! ascending; compared index by index with eig0
    rec%eig_max_err = maxval(abs(lam - d%eig0))
    rec%eig_rel_err = rec%eig_max_err/max(maxval(abs(d%eig0)), d%rel_floor)
    rec%trace_err = trace_error(w)
    rec%skew_err = skew_hermitian_error(w)
    rec%frob = frobenius_norm(w)
    rec%accepted_steps = d%accepted; rec%rejected_steps = d%rejected
    rec%nl_iters_total = d%nl_iters_total; rec%nl_failures = d%nl_failures
    call timer_stop(T_DIAGNOSTIC)
  end subroutine diag_evaluate

  function diag_header(d) result(s)
    type(diagnostics_t), intent(in) :: d
    character(len=2048) :: s
    integer :: k
    character(len=16) :: tag
    s = 'step,time,dt,hamiltonian,hamiltonian_rel_err'
    do k = 1, size(d%powers)
       write(tag,'(i0)') d%powers(k)
       s = trim(s)//',casimir_'//trim(tag)//',casimir_'//trim(tag)//'_rel_err'
    end do
    s = trim(s)//',eig_max_abs_err,eig_rel_err,trace_err,skew_hermitian_err,frobenius_norm'
    s = trim(s)//',nl_iterations,nl_residual,nl_converged,nl_iterations_total,nl_failures'
    s = trim(s)//',accepted_steps,rejected_steps,wall_per_step,wall_cumulative,error_estimate'
  end function diag_header

  function diag_row(rec) result(s)
    type(diag_record_t), intent(in) :: rec
    character(len=4096) :: s
    character(len=40) :: tmp
    integer :: k
    write(s,'(i0)') rec%step
    s = trim(s)//','//f(rec%time)//','//f(rec%stats%dt)//','//f(rec%h)//','//f(rec%h_rel_err)
    do k = 1, size(rec%cas)
       s = trim(s)//','//f(rec%cas(k))//','//f(rec%cas_rel_err(k))
    end do
    s = trim(s)//','//f(rec%eig_max_err)//','//f(rec%eig_rel_err)//','//f(rec%trace_err)//','//f(rec%skew_err)//','//f(rec%frob)
    write(tmp,'(i0)') rec%stats%nl_iterations
    s = trim(s)//','//trim(tmp)//','//f(rec%stats%nl_residual)
    if (rec%stats%nl_converged) then
       s = trim(s)//',1'
    else
       s = trim(s)//',0'
    end if
    write(tmp,'(i0)') rec%nl_iters_total
    s = trim(s)//','//trim(tmp)
    write(tmp,'(i0)') rec%nl_failures
    s = trim(s)//','//trim(tmp)
    write(tmp,'(i0)') rec%accepted_steps
    s = trim(s)//','//trim(tmp)
    write(tmp,'(i0)') rec%rejected_steps
    s = trim(s)//','//trim(tmp)//','//f(rec%stats%wall_time)//','//f(rec%wall_cum)//','//f(rec%stats%error_estimate)
  contains
    function f(x) result(r)
      real(wp), intent(in) :: x
      character(len=:), allocatable :: r
      character(len=24) :: buf
      write(buf,'(es23.15e3)') x
      r = trim(adjustl(buf))
    end function f
  end function diag_row
end module diagnostics
