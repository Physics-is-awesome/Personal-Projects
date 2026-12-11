!> Elementary su(N) utilities: spin matrices, projection onto su(N),
!> norms and structure-error measures.
!>
!> CONVENTIONS (see docs/CONVENTIONS.md)
!>  * N = 2j+1 is the matrix dimension; basis index i = 1..N has spin projection
!>    s_i = -j + (i-1)  (ascending).  Lz = diag(s_i).
!>  * L+ has entries (L+)_{i+1,i} = a_{i-1}, a_k = sqrt((k+1)(N-1-k)), L- = L+^dagger,
!>    so [L_a,L_b] = i eps_abc L_c  (hbar_spin = 1).
!>  * The vorticity matrix W lives in su(N): skew-Hermitian and traceless.
!>    Its Hermitian partner is Omega = -i W (so W = i Omega).
module lie_algebra
  use precision
  use constants
  implicit none
  private
  public :: ladder_coeff, spin_generators, su_project, skew_project, frobenius_norm
  public :: skew_hermitian_error, trace_error, hermitian_from_skew, skew_from_hermitian
  public :: spin_j, laplacian_tridiag

contains

  !> a_k = sqrt((k+1)(N-1-k)) for 0<=k<=N-2, and 0 otherwise (so that
  !> a_{-1} = a_{N-1} = 0 and no explicit boundary logic is needed elsewhere).
  pure function ladder_coeff(k, n) result(a)
    integer, intent(in) :: k, n
    real(wp) :: a
    if (k < 0 .or. k > n-2) then
       a = 0.0_wp
    else
       a = sqrt(real(k+1, wp)*real(n-1-k, wp))
    end if
  end function ladder_coeff

  pure function spin_j(n) result(j)
    integer, intent(in) :: n
    real(wp) :: j
    j = 0.5_wp*real(n-1, wp)
  end function spin_j

  !> Dense Hermitian spin generators in the irreducible spin-j representation.
  subroutine spin_generators(n, lx, ly, lz)
    integer, intent(in) :: n
    complex(wp), intent(out) :: lx(n,n), ly(n,n), lz(n,n)
    complex(wp) :: lp(n,n), lm(n,n)
    integer :: i
    lp = czero; lz = czero
    do i = 1, n
       lz(i,i) = cmplx(-spin_j(n) + real(i-1, wp), 0.0_wp, wp)
    end do
    do i = 1, n-1
       lp(i+1,i) = cmplx(ladder_coeff(i-1, n), 0.0_wp, wp)
    end do
    lm = conjg(transpose(lp))
    lx = 0.5_wp*(lp + lm)
    ly = (lp - lm)/(2.0_wp*ci)
  end subroutine spin_generators

  !> Project onto su(N) in place: W <- (W - W^dagger)/2 - tr(.)/N * I.
  subroutine su_project(w)
    complex(wp), intent(inout) :: w(:,:)
    integer :: n, i, j
    complex(wp) :: a, tr
    n = size(w,1)
    do j = 1, n
       do i = 1, j-1
          a = 0.5_wp*(w(i,j) - conjg(w(j,i)))
          w(i,j) = a
          w(j,i) = -conjg(a)
       end do
       w(j,j) = cmplx(0.0_wp, aimag(w(j,j)), wp)      ! (z - conj z)/2 = i Im z
    end do
    tr = czero
    do i = 1, n
       tr = tr + w(i,i)
    end do
    tr = tr/real(n, wp)
    do i = 1, n
       w(i,i) = w(i,i) - tr
    end do
  end subroutine su_project

  !> Project onto u(N) (skew-Hermitian) only, WITHOUT removing the trace.  Used for the
  !> intermediate midpoint matrix W~ of the isospectral midpoint method, which is
  !> skew-Hermitian but NOT traceless (only W_{n+1} = A^dagger W~ A is).
  subroutine skew_project(w)
    complex(wp), intent(inout) :: w(:,:)
    integer :: n, i, j
    complex(wp) :: a
    n = size(w,1)
    do j = 1, n
       do i = 1, j-1
          a = 0.5_wp*(w(i,j) - conjg(w(j,i)))
          w(i,j) = a
          w(j,i) = -conjg(a)
       end do
       w(j,j) = cmplx(0.0_wp, aimag(w(j,j)), wp)
    end do
  end subroutine skew_project

  pure function frobenius_norm(a) result(r)
    complex(wp), intent(in) :: a(:,:)
    real(wp) :: r
    r = sqrt(sum(real(a)**2 + aimag(a)**2))
  end function frobenius_norm

  !> || W + W^dagger ||_F  (absolute skew-Hermitian defect; zero iff W in u(N)).
  pure function skew_hermitian_error(w) result(r)
    complex(wp), intent(in) :: w(:,:)
    real(wp) :: r
    integer :: i, j, n
    n = size(w,1)
    r = 0.0_wp
    do j = 1, n
       do i = 1, n
          r = r + abs(w(i,j) + conjg(w(j,i)))**2
       end do
    end do
    r = sqrt(r)
  end function skew_hermitian_error

  !> |Tr W|  (absolute tracelessness defect).
  pure function trace_error(w) result(r)
    complex(wp), intent(in) :: w(:,:)
    real(wp) :: r
    complex(wp) :: tr
    integer :: i
    tr = czero
    do i = 1, size(w,1)
       tr = tr + w(i,i)
    end do
    r = abs(tr)
  end function trace_error

  !> Omega = -i W   (Hermitian vorticity matrix from skew-Hermitian W).
  subroutine hermitian_from_skew(w, om)
    complex(wp), intent(in) :: w(:,:)
    complex(wp), intent(out) :: om(:,:)
    om = -ci*w
  end subroutine hermitian_from_skew

  !> W = i Omega.
  subroutine skew_from_hermitian(om, w)
    complex(wp), intent(in) :: om(:,:)
    complex(wp), intent(out) :: w(:,:)
    w = ci*om
  end subroutine skew_from_hermitian

  !> Tridiagonal matrix of  -Delta_N  restricted to matrix diagonal m (row-col = m).
  !> Entries are indexed by position p = 1..N-|m| along the diagonal; column
  !> k = k0 + p - 1 with k0 = max(0,-m) (0-based).  d = diagonal, e = off-diagonal
  !> (e(p) couples p and p+1).  Derivation: docs/CONVENTIONS.md, section 5.
  subroutine laplacian_tridiag(n, m, d, e)
    integer, intent(in) :: n, m
    real(wp), intent(out) :: d(:), e(:)
    integer :: len, k0, p, k
    len = n - abs(m)
    k0 = max(0, -m)
    do p = 1, len
       k = k0 + p - 1
       d(p) = real(m*m, wp) + 0.5_wp*( ladder_coeff(k+m-1,n)**2 + ladder_coeff(k,n)**2 &
                                      + ladder_coeff(k+m,n)**2 + ladder_coeff(k-1,n)**2 )
       if (p < len) e(p) = -ladder_coeff(k,n)*ladder_coeff(k+m,n)
    end do
  end subroutine laplacian_tridiag
end module lie_algebra
