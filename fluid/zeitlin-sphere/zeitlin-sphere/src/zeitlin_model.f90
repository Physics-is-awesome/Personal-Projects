!> The Zeitlin model: spatial discretisation of 2D Euler on the unit sphere.
!>
!>   continuous:  d(omega)/dt + {psi, omega} = 0,   Delta psi = omega
!>   Zeitlin   :  dW/dt = (1/hbar) [ B(W), W ],     B(W) = Delta_N^{-1} W,
!>                W in su(N) (skew-Hermitian, traceless),  hbar = 1/sqrt(j(j+1)), N = 2j+1.
!> See docs/CONVENTIONS.md for the derivation, signs and the correspondence
!>   Omega = -i W (Hermitian) <-> omega = sum w_lm Y_lm,  Omega = sum w_lm T_lm.
!>
!> This module knows nothing about time integration.
module zeitlin_model
  use precision
  use constants
  use lie_algebra
  use matrix_operations
  use zeitlin_basis
  use discrete_laplacian
  implicit none
  private
  public :: zeitlin_model_t, model_init, model_streamfunction, model_rhs

  type :: zeitlin_model_t
     integer :: n = 0                 !< matrix dimension N
     integer :: lmax = 0              !< resolved harmonics l <= lmax = N-1
     real(wp) :: hbar = 0.0_wp        !< 1/sqrt(j(j+1)) = 2/sqrt(N^2-1)
     real(wp) :: inv_hbar = 0.0_wp    !< sqrt(j(j+1)) = sqrt(N^2-1)/2  (time-scale factor)
     type(zeitlin_basis_t) :: basis
     type(laplacian_t) :: lap
     complex(wp), allocatable :: bwork(:,:)   !< scratch (NOT thread-safe)
  end type zeitlin_model_t

contains

  subroutine model_init(model, n)
    type(zeitlin_model_t), intent(out) :: model
    integer, intent(in) :: n
    call basis_init(model%basis, n)
    call lap_init(model%lap, n)
    model%n = n
    model%lmax = n - 1
    model%hbar = model%basis%hbar
    model%inv_hbar = 1.0_wp/model%hbar
    allocate(model%bwork(n,n))
  end subroutine model_init

  !> B = Delta_N^{-1} W   (matrix streamfunction).
  subroutine model_streamfunction(model, w, b)
    type(zeitlin_model_t), intent(in) :: model
    complex(wp), intent(in) :: w(:,:)
    complex(wp), intent(out) :: b(:,:)
    call lap_solve(model%lap, w, b)
  end subroutine model_streamfunction

  !> dW = (1/hbar) [Delta_N^{-1} W, W], projected onto su(N) to remove round-off drift
  !> (the exact commutator of two skew-Hermitian matrices is skew-Hermitian and traceless).
  subroutine model_rhs(model, w, dw)
    type(zeitlin_model_t), intent(inout) :: model
    complex(wp), intent(in) :: w(:,:)
    complex(wp), intent(out) :: dw(:,:)
    call lap_solve(model%lap, w, model%bwork)
    call commutator(model%bwork, w, dw)
    dw = model%inv_hbar*dw
    call su_project(dw)
  end subroutine model_rhs
end module zeitlin_model
