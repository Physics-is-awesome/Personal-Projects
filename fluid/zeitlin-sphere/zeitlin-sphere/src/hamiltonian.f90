!> Discrete Zeitlin Hamiltonian (kinetic energy of the matrix flow).
!>
!>   Continuous:  H = (1/2) int |grad psi|^2 dA = -(1/2) int psi omega dA
!>   Discrete  :  H_N(W) = -(2 pi / N) Tr( B(W)^dagger W ),   B = Delta_N^{-1} W
!>                      = (1/2) sum_{l>=1,m} |w_lm|^2 / (l(l+1))        (exact identity)
!> The factor 4 pi / N converts the trace pairing into the L2(S^2) pairing
!> (Tr 1 = N <-> area 4 pi).  H_N >= 0; it is a first integral of the exact flow
!> dW/dt = (1/hbar)[B,W] but is NOT preserved exactly by the integrators
!> (isospectral midpoint: bounded O(h^2) oscillation, no secular drift).
!> Note: Modin & Viviani write H = (1/2) Tr((Delta^-1 W)^dagger W) (no 4pi/N, opposite sign).
module hamiltonian
  use precision
  use constants
  implicit none
  private
  public :: hamiltonian_from_psi
contains
  !> H_N given W and B = Delta_N^{-1} W (so no extra Laplacian solve is needed).
  function hamiltonian_from_psi(b, w) result(h)
    complex(wp), intent(in) :: b(:,:), w(:,:)
    real(wp) :: h, s
    integer :: n
    n = size(w,1)
    s = sum(real(b)*real(w) + aimag(b)*aimag(w))     ! Re Tr(B^dag W) = sum conj(B_ij) W_ij
    h = -two_pi/real(n,wp)*s
  end function hamiltonian_from_psi
end module hamiltonian
