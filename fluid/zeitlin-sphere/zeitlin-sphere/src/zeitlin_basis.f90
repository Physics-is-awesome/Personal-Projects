!> Matrix spherical harmonics T_lm in su(N) (Hoppe 1982; Zeitlin 1991;
!> Hoppe & Yau 1998), l = 0..N-1, |m| <= l.
!>
!> DEFINITION (all conventions in docs/CONVENTIONS.md)
!>   * N = 2j+1 = lmax+1.  The truncation parameter is lmax = N-1.
!>   * T_lm is the unique tensor operator of rank l, component m, fixed by
!>         T_ll  ~  (-1)^l (L+)^l                       (highest weight, positive scale)
!>         [L-, T_lm] = sqrt(l(l+1)-m(m-1)) T_{l,m-1}    (Condon-Shortley ladder)
!>     which mirrors L- Y_lm = sqrt(l(l+1)-m(m-1)) Y_{l,m-1} for spherical harmonics.
!>     NUMERICALLY the rows are computed as eigenvectors of the tridiagonal Laplacian
!>     (stable) and only their SIGNS are fixed by the ladder relation (see basis_init).
!>   * Normalisation:  (4 pi / N) Tr(T_lm^dagger T_l'm') = delta_ll' delta_mm'
!>     so that the trace pairing reproduces the L2(S^2) pairing (Tr 1 = N <-> 4 pi).
!>   * Consequences: [Lz,T_lm] = m T_lm, so T_lm is supported on the m-th
!>     diagonal (row - col = m); T_lm are REAL matrices; T_lm^dagger = (-1)^m T_{l,-m}.
!>
!> STORAGE: diagonal m is stored as an orthogonal matrix Q^(m)(r,p), with
!> r = l-|m|+1 and p the position along the diagonal; T_lm(p) = sqrt(N/4pi) Q(r,p).
module zeitlin_basis
  use precision
  use constants
  use lie_algebra
  use matrix_operations, only: la_fail
  implicit none
  private
  public :: diag_basis_t, zeitlin_basis_t
  public :: basis_init, basis_matrix_to_coeffs, basis_coeffs_to_matrix, basis_dense_T
  public :: coeff_index_ok

  type :: diag_basis_t
     integer :: m = 0
     integer :: len = 0       !< N - |m|
     integer :: k0 = 0        !< first valid (0-based) column: max(0,-m)
     real(wp), allocatable :: q(:,:)   !< q(l-|m|+1, p), orthogonal (len x len)
  end type diag_basis_t

  type :: zeitlin_basis_t
     integer :: n = 0
     integer :: lmax = 0
     real(wp) :: spin_j = 0.0_wp
     real(wp) :: hbar = 0.0_wp          !< 1/sqrt(j(j+1)) = 2/sqrt(N^2-1)
     type(diag_basis_t), allocatable :: d(:)   !< d(-(N-1):(N-1))
  end type zeitlin_basis_t

contains

  logical function coeff_index_ok(b, l, m)
    type(zeitlin_basis_t), intent(in) :: b
    integer, intent(in) :: l, m
    coeff_index_ok = (l >= 0 .and. l <= b%lmax .and. abs(m) <= l)
  end function coeff_index_ok

  subroutine basis_init(b, n)
    type(zeitlin_basis_t), intent(out) :: b
    integer, intent(in) :: n
    integer :: m, l, k, mm, len_m, r, info
    real(wp), allocatable :: w(:), u(:), dd(:), ee(:), z(:,:), work(:)
    real(wp) :: c, sgn, ov
    if (n < 2) then
       write(*,'(a,i0)') 'FATAL: matrix dimension N must be >= 2, got ', n
       error stop 2
    end if
    b%n = n
    b%lmax = n-1
    b%spin_j = spin_j(n)
    b%hbar = 1.0_wp/sqrt(b%spin_j*(b%spin_j+1.0_wp))
    allocate(b%d(-(n-1):(n-1)))
    do m = -(n-1), n-1
       b%d(m)%m = m
       b%d(m)%len = n - abs(m)
       b%d(m)%k0 = max(0, -m)
       allocate(b%d(m)%q(b%d(m)%len, b%d(m)%len))
       b%d(m)%q = 0.0_wp
    end do

    ! ---- Rows of Q^(m): orthonormal eigenvectors of the tridiagonal -Delta_N on
    ! diagonal m.  Eigenvalues ascend as l(l+1), l=|m|..N-1, so row r <-> l=|m|+r-1.
    ! (Building T_lm by repeated ad-lowering from the highest weight is
    !  numerically UNSTABLE: contamination from higher l is amplified at every step.)
    do m = -(n-1), n-1
       len_m = n - abs(m)
       allocate(dd(len_m), ee(max(len_m-1,1)), z(len_m,len_m), work(max(1,2*len_m-2)))
       call laplacian_tridiag(n, m, dd, ee)
       call dstev('V', len_m, dd, ee, z, len_m, work, info)
       if (info /= 0) call la_fail('dstev', info)
       do r = 1, len_m
          l = abs(m) + r - 1
          ! consistency of the tridiagonal formula with the su(2) Casimir: eigenvalue = l(l+1)
          if (abs(dd(r) - real(l*(l+1),wp)) > 1.0e-9_wp*max(1.0_wp,real(l*(l+1),wp))) then
             write(*,'(a,2i5,2es15.7)') 'FATAL: Laplacian eigenvalue /= l(l+1) at (m,l)=', m, l, dd(r), real(l*(l+1),wp)
             error stop 2
          end if
          b%d(m)%q(r,:) = z(:,r)
       end do
       deallocate(dd, ee, z, work)
    end do

    ! ---- Condon-Shortley phases.  l = 0: positive.  For l >= 1 fix the sign of the
    ! highest-weight row so that (-1)^l * (sum of entries) > 0, then propagate
    ! downwards:  sign of row (l,m-1) chosen so that it has positive overlap with
    ! [L-, T_lm] / sqrt(l(l+1)-m(m-1))  (one exact lowering step from an accurate vector).
    allocate(w(0:n-1), u(0:n-1))
    b%d(0)%q(1,:) = abs(b%d(0)%q(1,:))
    do l = 1, n-1
       r = 1
       sgn = sum(b%d(l)%q(r,:))
       if (mod(l,2) == 1) sgn = -sgn
       if (sgn < 0.0_wp) b%d(l)%q(r,:) = -b%d(l)%q(r,:)
       do mm = l, -l+1, -1
          call get_full(b, l, mm, w)
          c = 1.0_wp/sqrt(real(l*(l+1) - mm*(mm-1), wp))
          do k = 0, n-1
             u(k) = w(k)*ladder_coeff(k+mm-1, n)
             if (k >= 1) u(k) = u(k) - w(k-1)*ladder_coeff(k-1, n)
             u(k) = u(k)*c
          end do
          call get_full(b, l, mm-1, w)
          ov = sum(u*w)
          if (abs(ov) < 0.5_wp) then
             write(*,'(a,2i5,es12.4)') 'FATAL: ladder overlap too small at (l,m)=', l, mm-1, ov
             error stop 2
          end if
          if (ov < 0.0_wp) then
             r = l - abs(mm-1) + 1
             b%d(mm-1)%q(r,:) = -b%d(mm-1)%q(r,:)
          end if
       end do
    end do
  contains
    !> Row (l,mm) of Q placed on the full column index range 0..N-1 (zero elsewhere).
    subroutine get_full(bb, ll, mmm, vec)
      type(zeitlin_basis_t), intent(in) :: bb
      integer, intent(in) :: ll, mmm
      real(wp), intent(out) :: vec(0:)
      integer :: pp, rr
      rr = ll - abs(mmm) + 1
      vec = 0.0_wp
      do pp = 1, bb%d(mmm)%len
         vec(bb%d(mmm)%k0 + pp - 1) = bb%d(mmm)%q(rr, pp)
      end do
    end subroutine get_full
  end subroutine basis_init

  !> Spherical-harmonic coefficients of the Hermitian matrix Omega:
  !>   w(l,m) = (4 pi/N) Tr(T_lm^dagger Omega).   w must be (0:lmax, -lmax:lmax).
  subroutine basis_matrix_to_coeffs(b, om, wlm)
    type(zeitlin_basis_t), intent(in) :: b
    complex(wp), intent(in) :: om(:,:)
    complex(wp), intent(out) :: wlm(0:,-b%lmax:)
    integer :: m, l, p, r, k, n
    complex(wp) :: s
    real(wp) :: sc
    n = b%n
    sc = sqrt(four_pi/real(n, wp))
    wlm = czero
    do m = -(n-1), n-1
       do l = abs(m), n-1
          r = l - abs(m) + 1
          s = czero
          do p = 1, b%d(m)%len
             k = b%d(m)%k0 + p - 1
             s = s + b%d(m)%q(r,p)*om(k+m+1, k+1)
          end do
          wlm(l,m) = sc*s
       end do
    end do
  end subroutine basis_matrix_to_coeffs

  !> Omega = sum_lm w(l,m) T_lm.
  subroutine basis_coeffs_to_matrix(b, wlm, om)
    type(zeitlin_basis_t), intent(in) :: b
    complex(wp), intent(in) :: wlm(0:,-b%lmax:)
    complex(wp), intent(out) :: om(:,:)
    integer :: m, l, p, r, k, n
    complex(wp) :: s
    real(wp) :: sc
    n = b%n
    sc = sqrt(real(n, wp)/four_pi)
    om = czero
    do m = -(n-1), n-1
       do p = 1, b%d(m)%len
          k = b%d(m)%k0 + p - 1
          s = czero
          do l = abs(m), n-1
             r = l - abs(m) + 1
             s = s + wlm(l,m)*b%d(m)%q(r,p)
          end do
          om(k+m+1, k+1) = sc*s
       end do
    end do
  end subroutine basis_coeffs_to_matrix

  !> Dense N x N matrix T_lm (for tests and diagnostics only).
  subroutine basis_dense_T(b, l, m, t)
    type(zeitlin_basis_t), intent(in) :: b
    integer, intent(in) :: l, m
    complex(wp), intent(out) :: t(:,:)
    integer :: p, k, r
    real(wp) :: sc
    sc = sqrt(real(b%n, wp)/four_pi)
    t = czero
    r = l - abs(m) + 1
    do p = 1, b%d(m)%len
       k = b%d(m)%k0 + p - 1
       t(k+m+1, k+1) = sc*b%d(m)%q(r,p)
    end do
  end subroutine basis_dense_T
end module zeitlin_basis
