!> Thin, checked wrappers around BLAS/LAPACK (double complex).
module matrix_operations
  use precision
  use constants
  use timing
  implicit none
  private
  public :: commutator, gemm, hermitian_eigenvalues, lu_factor, lu_solve, la_fail

contains
  subroutine la_fail(routine, info)
    character(len=*), intent(in) :: routine
    integer, intent(in) :: info
    write(*,'(a,a,a,i0)') 'FATAL: LAPACK/BLAS routine ', routine, ' failed, info = ', info
    error stop 2
  end subroutine la_fail

  !> C = alpha*op(A)*op(B) + beta*C   (zgemm).
  subroutine gemm(a, b, c, transa, transb, alpha, beta)
    complex(wp), intent(in) :: a(:,:), b(:,:)
    complex(wp), intent(inout) :: c(:,:)
    character(len=1), intent(in) :: transa, transb
    complex(wp), intent(in) :: alpha, beta
    integer :: m, n, k
    m = size(c,1); n = size(c,2)
    if (transa == 'N') then
       k = size(a,2)
    else
       k = size(a,1)
    end if
    call zgemm(transa, transb, m, n, k, alpha, a, size(a,1), b, size(b,1), beta, c, size(c,1))
  end subroutine gemm

  !> C = [A,B] = AB - BA.  Two ZGEMMs; C must not alias A or B.
  subroutine commutator(a, b, c)
    complex(wp), intent(in) :: a(:,:), b(:,:)
    complex(wp), intent(out) :: c(:,:)
    call timer_start(T_COMMUTATOR)
    call gemm(a, b, c, 'N', 'N', cone, czero)
    call gemm(b, a, c, 'N', 'N', -cone, cone)
    call timer_stop(T_COMMUTATOR)
  end subroutine commutator

  !> Eigenvalues (ascending) of a Hermitian matrix; the input is not modified.
  subroutine hermitian_eigenvalues(h, lam)
    complex(wp), intent(in) :: h(:,:)
    real(wp), intent(out) :: lam(:)
    complex(wp), allocatable :: work(:), a(:,:)
    real(wp), allocatable :: rwork(:)
    complex(wp) :: wq(1)
    integer :: n, info, lwork
    n = size(h,1)
    allocate(a(n,n), rwork(max(1,3*n-2)))
    a = h
    call zheev('N', 'U', n, a, n, lam, wq, -1, rwork, info)
    lwork = max(1, int(real(wq(1))))
    allocate(work(lwork))
    call zheev('N', 'U', n, a, n, lam, work, lwork, rwork, info)
    if (info /= 0) call la_fail('zheev', info)
  end subroutine hermitian_eigenvalues

  !> In-place LU factorisation with partial pivoting (zgetrf).
  subroutine lu_factor(a, ipiv)
    complex(wp), intent(inout) :: a(:,:)
    integer, intent(out) :: ipiv(:)
    integer :: info, n
    n = size(a,1)
    call zgetrf(n, n, a, n, ipiv, info)
    if (info /= 0) call la_fail('zgetrf', info)
  end subroutine lu_factor

  !> Solve op(A) X = B in place in B using the factors from lu_factor.
  subroutine lu_solve(a, ipiv, b, trans)
    complex(wp), intent(in) :: a(:,:)
    integer, intent(in) :: ipiv(:)
    complex(wp), intent(inout) :: b(:,:)
    character(len=1), intent(in) :: trans
    integer :: info, n
    n = size(a,1)
    call zgetrs(trans, n, size(b,2), a, n, ipiv, b, n, info)
    if (info /= 0) call la_fail('zgetrs', info)
  end subroutine lu_solve
end module matrix_operations
