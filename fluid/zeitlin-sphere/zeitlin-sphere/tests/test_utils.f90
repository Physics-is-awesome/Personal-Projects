!> Minimal test harness: counters, tolerance checks, exit status.
module test_utils
  use precision
  implicit none
  private
  integer, save :: n_pass = 0, n_fail = 0
  public :: check_true, check_small, check_close, check_less, test_summary, test_header

contains
  subroutine test_header(name)
    character(len=*), intent(in) :: name
    write(*,'(/,a,a)') '=== ', name
  end subroutine test_header

  subroutine report(ok, name, detail)
    logical, intent(in) :: ok
    character(len=*), intent(in) :: name, detail
    if (ok) then
       n_pass = n_pass + 1
       write(*,'(2x,a,1x,a,2x,a)') '[PASS]', name, detail
    else
       n_fail = n_fail + 1
       write(*,'(2x,a,1x,a,2x,a)') '[FAIL]', name, detail
    end if
  end subroutine report

  subroutine check_true(name, cond)
    character(len=*), intent(in) :: name
    logical, intent(in) :: cond
    call report(cond, name, '')
  end subroutine check_true

  !> |val| <= tol
  subroutine check_small(name, val, tol)
    character(len=*), intent(in) :: name
    real(wp), intent(in) :: val, tol
    character(len=80) :: s
    write(s,'(a,es10.3,a,es9.2)') 'value=', val, '  tol=', tol
    call report(abs(val) <= tol, name, trim(s))
  end subroutine check_small

  !> |val-ref| <= tol*max(1,|ref|)
  subroutine check_close(name, val, ref, tol)
    character(len=*), intent(in) :: name
    real(wp), intent(in) :: val, ref, tol
    character(len=100) :: s
    write(s,'(a,es12.5,a,es12.5,a,es9.2)') 'value=', val, '  ref=', ref, '  tol=', tol
    call report(abs(val-ref) <= tol*max(1.0_wp,abs(ref)), name, trim(s))
  end subroutine check_close

  !> val < bound
  subroutine check_less(name, val, bound)
    character(len=*), intent(in) :: name
    real(wp), intent(in) :: val, bound
    character(len=80) :: s
    write(s,'(a,es10.3,a,es10.3)') 'value=', val, '  bound=', bound
    call report(val < bound, name, trim(s))
  end subroutine check_less

  subroutine test_summary(suite)
    character(len=*), intent(in) :: suite
    write(*,'(/,a,a,a,i0,a,i0,a)') 'SUMMARY ', suite, ': ', n_pass, ' passed, ', n_fail, ' failed'
    if (n_fail > 0) error stop 1
  end subroutine test_summary
end module test_utils
