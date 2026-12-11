!> Casimir invariants  C_k = Tr(W^k)  (isospectral invariants of the coadjoint orbit).
!>
!> For skew-Hermitian W, Omega = -iW is Hermitian and Tr(W^k) = i^k Tr(Omega^k).
!> We report the REAL quantities  C_k := Tr(Omega^k) = sum_i lambda_i^k  (same information,
!> real-valued for every k).  Exact flow: all C_k constant.  C_2 = (N/4pi) * int omega^2 dA
!> (enstrophy: (2pi/N) C_2 = (1/2) int omega^2 dA); C_1 = 0 (tracelessness).
!> Integrator: preserved to round-off by construction (unitary similarity), see integrator.
module casimirs
  use precision
  use matrix_operations
  use constants
  implicit none
  private
  public :: casimir_traces
contains
  !> c(i) = Tr(Omega^powers(i)),  Omega Hermitian.  Cost: ceil(kmax/2)-1 ZGEMMs,
  !> using Tr(Omega^k) = Tr(Omega^a Omega^b), a = ceil(k/2), b = floor(k/2).
  subroutine casimir_traces(om, powers, c)
    complex(wp), intent(in) :: om(:,:)
    integer, intent(in) :: powers(:)
    real(wp), intent(out) :: c(:)
    complex(wp), allocatable :: pw(:,:,:)
    integer :: n, kmax, h, i, k, a, b, ii, jj
    real(wp) :: s
    n = size(om,1)
    kmax = maxval(powers)
    h = (kmax+1)/2
    allocate(pw(n,n,max(h,1)))
    pw(:,:,1) = om
    do i = 2, h
       call gemm(pw(:,:,i-1), om, pw(:,:,i), 'N', 'N', cone, czero)
    end do
    do i = 1, size(powers)
       k = powers(i)
       a = (k+1)/2; b = k/2
       s = 0.0_wp
       if (b == 0) then
          do ii = 1, n; s = s + real(pw(ii,ii,a), wp); end do     ! k = 1
       else
          do jj = 1, n
             do ii = 1, n
                s = s + real(pw(ii,jj,a)*pw(jj,ii,b), wp)
             end do
          end do
       end if
       c(i) = s
    end do
  end subroutine casimir_traces
end module casimirs
