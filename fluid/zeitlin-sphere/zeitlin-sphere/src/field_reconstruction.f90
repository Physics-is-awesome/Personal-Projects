!> Reconstruction of physical fields (vorticity, streamfunction) from the matrix W.
!>
!> Uses exactly the conventions of the discretisation:
!>   Omega = -i W = sum_lm omega_lm T_lm   =>   omega(theta,phi) = sum_{l<=lmax} sum_m omega_lm Y_lm(theta,phi),
!>   psi = Delta^{-1} omega:  psi_lm = -omega_lm / (l(l+1)).
!> (the matrix model itself only ever "sees" harmonics l <= lmax = N-1).
!> Grid: colatitude theta_i = (i-1/2) pi/ntheta (cell centred, never at a pole), longitude
!> phi_j = 2 pi (j-1)/nphi.  Real fields are assembled as  A_l0 c_l0 + 2 Re sum_{m>0} c_lm A_lm e^{i m phi}.
module field_reconstruction
  use precision
  use constants
  use lie_algebra
  use spherical_harmonics
  use zeitlin_basis
  use zeitlin_model
  implicit none
  private
  public :: reconstruct_grid, evaluate_points, grid_coordinates, matrix_to_coeffs

contains

  subroutine grid_coordinates(ntheta, nphi, theta, phi)
    integer, intent(in) :: ntheta, nphi
    real(wp), intent(out) :: theta(ntheta), phi(nphi)
    integer :: i
    do i = 1, ntheta
       theta(i) = (real(i,wp) - 0.5_wp)*pi/real(ntheta,wp)
    end do
    do i = 1, nphi
       phi(i) = two_pi*real(i-1,wp)/real(nphi,wp)
    end do
  end subroutine grid_coordinates

  !> omega_lm of the Hermitian matrix Omega = -iW.
  subroutine matrix_to_coeffs(model, w, wlm)
    type(zeitlin_model_t), intent(in) :: model
    complex(wp), intent(in) :: w(:,:)
    complex(wp), intent(out) :: wlm(0:,-model%lmax:)
    complex(wp), allocatable :: om(:,:)
    allocate(om(model%n, model%n))
    call hermitian_from_skew(w, om)
    call basis_matrix_to_coeffs(model%basis, om, wlm)
  end subroutine matrix_to_coeffs

  !> omega and psi on the tensor grid;  omega(i,j), i: colatitude, j: longitude.
  subroutine reconstruct_grid(model, w, ntheta, nphi, theta, phi, omega, psi)
    type(zeitlin_model_t), intent(in) :: model
    complex(wp), intent(in) :: w(:,:)
    integer, intent(in) :: ntheta, nphi
    real(wp), intent(out) :: theta(ntheta), phi(nphi), omega(ntheta,nphi), psi(ntheta,nphi)
    complex(wp), allocatable :: wlm(:,:), cm(:,:), cp(:,:)
    real(wp) :: p(0:model%lmax,0:model%lmax), dp(0:model%lmax,0:model%lmax)
    complex(wp) :: so, sp, eph
    integer :: i, j, l, m, lmax
    lmax = model%lmax
    allocate(wlm(0:lmax,-lmax:lmax), cm(0:lmax,0:lmax), cp(0:lmax,0:lmax))
    call matrix_to_coeffs(model, w, wlm)
    call grid_coordinates(ntheta, nphi, theta, phi)
    do l = 0, lmax
       do m = 0, l
          cm(l,m) = wlm(l,m)
          cp(l,m) = czero
          if (l >= 1) cp(l,m) = -wlm(l,m)/real(l*(l+1), wp)
       end do
    end do
    do i = 1, ntheta
       call legendre_normalized(lmax, theta(i), p, dp)
       do j = 1, nphi
          so = czero; sp = czero
          do m = 0, lmax
             eph = exp(ci*real(m,wp)*phi(j))
             do l = max(m,1), lmax
                if (m == 0) then
                   so = so + 0.5_wp*cm(l,0)*p(l,0)
                   sp = sp + 0.5_wp*cp(l,0)*p(l,0)
                else
                   so = so + cm(l,m)*p(l,m)*eph
                   sp = sp + cp(l,m)*p(l,m)*eph
                end if
             end do
          end do
          omega(i,j) = 2.0_wp*real(so, wp)       ! m=0 term was halved: 2 Re(0.5 c) = c
          psi(i,j)   = 2.0_wp*real(sp, wp)
       end do
    end do
  end subroutine reconstruct_grid

  !> omega at arbitrary points (theta_k, phi_k), k = 1..np.
  subroutine evaluate_points(lmax, wlm, np, theta, phi, omega)
    integer, intent(in) :: lmax, np
    complex(wp), intent(in) :: wlm(0:,-lmax:)
    real(wp), intent(in) :: theta(np), phi(np)
    real(wp), intent(out) :: omega(np)
    real(wp) :: p(0:lmax,0:lmax), dp(0:lmax,0:lmax)
    complex(wp) :: s
    integer :: k, l, m
    do k = 1, np
       call legendre_normalized(lmax, theta(k), p, dp)
       s = czero
       do m = 0, lmax
          do l = max(m,1), lmax
             if (m == 0) then
                s = s + 0.5_wp*wlm(l,0)*p(l,0)
             else
                s = s + wlm(l,m)*p(l,m)*exp(ci*real(m,wp)*phi(k))
             end if
          end do
       end do
       omega(k) = 2.0_wp*real(s, wp)
    end do
  end subroutine evaluate_points
end module field_reconstruction
