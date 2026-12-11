!> Discrete (Hoppe-Yau) Laplacian on su(N) and its inverse.
!>
!> DEFINITION
!>     Delta_N W := - sum_{a=1..3} [L_a, [L_a, W]]
!> L_a are the spin-j generators (N = 2j+1).  Because the su(2) Casimir acts on the
!> rank-l tensor operators T_lm as l(l+1), Delta_N T_lm = -l(l+1) T_lm: the spectrum
!> is exactly that of the Laplace-Beltrami operator on the unit sphere, truncated
!> at l <= N-1.
!>
!> FAST EVALUATION.  Delta_N preserves each matrix diagonal m (it commutes with
!> ad Lz) and acts on diagonal m as the real symmetric TRIDIAGONAL matrix
!>   (-Delta w)_k = [ m^2 + (a_{k+m-1}^2 + a_k^2 + a_{k+m}^2 + a_{k-1}^2)/2 ] w_k
!>                  - a_{k-1} a_{k+m-1} w_{k-1} - a_k a_{k+m} w_{k+1},
!> (derivation in docs/CONVENTIONS.md; verified against the dense double commutator
!> and against the eigenvalue l(l+1) of every T_lm in tests/test_laplacian.f90).
!> Hence Delta_N^{-1} costs O(N^2) via tridiagonal Cholesky factorisations.
!>
!> The l = 0 mode (identity) lies in the kernel; the model lives on traceless W,
!> and lap_solve discards any identity component of its argument.
module discrete_laplacian
  use precision
  use constants
  use lie_algebra, only: laplacian_tridiag
  use timing
  use matrix_operations, only: la_fail
  implicit none
  private
  public :: laplacian_t, lap_init, lap_apply, lap_solve

  type :: tridiag_t
     real(wp), allocatable :: d(:)   !< diagonal of -Delta on diagonal m (factored by dpttrf)
     real(wp), allocatable :: e(:)   !< off-diagonal
     real(wp), allocatable :: d0(:)  !< unfactored copies (for apply)
     real(wp), allocatable :: e0(:)
  end type tridiag_t

  type :: laplacian_t
     integer :: n = 0
     type(tridiag_t), allocatable :: t(:)      !< t(-(N-1):(N-1)); m=0 unused for solve
     real(wp), allocatable :: chol0(:,:)       !< Cholesky of (-Delta_0 + 11^T/N)
  end type laplacian_t

contains

  subroutine lap_init(lap, n)
    type(laplacian_t), intent(out) :: lap
    integer, intent(in) :: n
    integer :: m, len, p, info
    lap%n = n
    allocate(lap%t(-(n-1):(n-1)))
    do m = -(n-1), n-1
       len = n - abs(m)
       allocate(lap%t(m)%d0(len), lap%t(m)%e0(max(len-1,0)))
       call laplacian_tridiag(n, m, lap%t(m)%d0, lap%t(m)%e0)
       if (m /= 0) then
          lap%t(m)%d = lap%t(m)%d0
          lap%t(m)%e = lap%t(m)%e0
          call dpttrf(len, lap%t(m)%d, lap%t(m)%e, info)
          if (info /= 0) call la_fail('dpttrf', info)
       end if
    end do
    ! m = 0: kernel = identity.  Regularise with the rank-one term u u^T, u = 1/sqrt(N):
    ! for b orthogonal to u the solution of (A + u u^T) x = b equals A^+ b.
    allocate(lap%chol0(n,n))
    lap%chol0 = 1.0_wp/real(n, wp)
    do p = 1, n
       lap%chol0(p,p) = lap%chol0(p,p) + lap%t(0)%d0(p)
       if (p < n) then
          lap%chol0(p,p+1) = lap%chol0(p,p+1) + lap%t(0)%e0(p)
          lap%chol0(p+1,p) = lap%chol0(p+1,p) + lap%t(0)%e0(p)
       end if
    end do
    call dpotrf('L', n, lap%chol0, n, info)
    if (info /= 0) call la_fail('dpotrf', info)
  end subroutine lap_init

  !> LW = Delta_N W   (any complex N x N matrix).
  subroutine lap_apply(lap, w, lw)
    type(laplacian_t), intent(in) :: lap
    complex(wp), intent(in) :: w(:,:)
    complex(wp), intent(out) :: lw(:,:)
    integer :: m, p, k, len, k0, n
    complex(wp) :: s
    call timer_start(T_LAPLACIAN)
    n = lap%n
    lw = czero
    do m = -(n-1), n-1
       len = n - abs(m); k0 = max(0, -m)
       do p = 1, len
          k = k0 + p - 1
          s = lap%t(m)%d0(p)*w(k+m+1, k+1)
          if (p > 1)   s = s + lap%t(m)%e0(p-1)*w(k+m,   k)
          if (p < len) s = s + lap%t(m)%e0(p)  *w(k+m+2, k+2)
          lw(k+m+1, k+1) = -s
       end do
    end do
    call timer_stop(T_LAPLACIAN)
  end subroutine lap_apply

  !> B = Delta_N^{-1} W, with the identity component of W discarded (B traceless).
  subroutine lap_solve(lap, w, b)
    type(laplacian_t), intent(in) :: lap
    complex(wp), intent(in) :: w(:,:)
    complex(wp), intent(out) :: b(:,:)
    integer :: m, p, k, len, k0, n, info
    real(wp), allocatable :: rhs(:,:)
    real(wp) :: mean_re, mean_im
    call timer_start(T_LAPLACIAN)
    n = lap%n
    allocate(rhs(n,2))
    do m = -(n-1), n-1
       len = n - abs(m); k0 = max(0, -m)
       do p = 1, len
          k = k0 + p - 1
          rhs(p,1) = real(w(k+m+1,k+1), wp)
          rhs(p,2) = aimag(w(k+m+1,k+1))
       end do
       if (m == 0) then
          mean_re = sum(rhs(1:len,1))/real(len, wp)
          mean_im = sum(rhs(1:len,2))/real(len, wp)
          rhs(1:len,1) = rhs(1:len,1) - mean_re
          rhs(1:len,2) = rhs(1:len,2) - mean_im
          call dpotrs('L', n, 2, lap%chol0, n, rhs, n, info)
          if (info /= 0) call la_fail('dpotrs', info)
          ! exact solution is orthogonal to the identity: remove the round-off residue along u
          mean_re = sum(rhs(1:len,1))/real(len, wp)
          mean_im = sum(rhs(1:len,2))/real(len, wp)
          rhs(1:len,1) = rhs(1:len,1) - mean_re
          rhs(1:len,2) = rhs(1:len,2) - mean_im
       else
          call dpttrs(len, 2, lap%t(m)%d, lap%t(m)%e, rhs, n, info)
          if (info /= 0) call la_fail('dpttrs', info)
       end if
       do p = 1, len
          k = k0 + p - 1
          b(k+m+1, k+1) = -cmplx(rhs(p,1), rhs(p,2), wp)     ! Delta^{-1} = -(-Delta)^{-1}
       end do
    end do
    ! entries off the stored diagonals do not exist (every (i,j) lies on diagonal i-j)
    call timer_stop(T_LAPLACIAN)
  end subroutine lap_solve
end module discrete_laplacian
