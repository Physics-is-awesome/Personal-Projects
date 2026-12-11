!> Continuous spherical harmonics on the unit sphere (reference definitions used for
!> reconstruction, initial conditions and for verifying the matrix model).
!>
!>   Y_lm(theta,phi) = A_lm(theta) exp(i m phi),   int |Y_lm|^2 dA = 1,
!>   Condon-Shortley phase:  Y_l,-m = (-1)^m conj(Y_lm),  Y_11 = -sqrt(3/8pi) sin(theta) e^{i phi}.
!> theta is the colatitude (0 at the north pole), phi the longitude.
!>
!> Poisson bracket (problem statement):  {f,g} = (1/sin th)(f_th g_ph - f_ph g_th),
!> for which {x_a,x_b} = eps_abc x_c on the unit sphere (x = (sin th cos ph, ...)).
module spherical_harmonics
  use precision
  use constants
  implicit none
  private
  public :: legendre_normalized, ylm_amp, gauss_legendre

contains

  !> p(l,m) = A_lm(theta) and dp(l,m) = dA_lm/dtheta for 0 <= m <= l <= lmax.
  !> Recurrences: Holmes & Featherstone (2002) fully-normalised form; derivative from
  !> L+ Y_lm = sqrt((l-m)(l+m+1)) Y_{l,m+1}, L+ = e^{i phi}(d_th + i cot th d_ph).
  !> Values are valid for 0 <= theta <= pi; the derivative dp requires theta strictly inside (0,pi).
  subroutine legendre_normalized(lmax, theta, p, dp)
    integer, intent(in) :: lmax
    real(wp), intent(in) :: theta
    real(wp), intent(out) :: p(0:lmax,0:lmax), dp(0:lmax,0:lmax)
    real(wp) :: x, s, a, b, cp
    integer :: l, m
    x = cos(theta); s = sin(theta)
    p = 0.0_wp; dp = 0.0_wp
    p(0,0) = 1.0_wp/sqrt(four_pi)
    do m = 1, lmax
       p(m,m) = -sqrt(real(2*m+1,wp)/real(2*m,wp))*s*p(m-1,m-1)
    end do
    do m = 0, lmax
       if (m+1 <= lmax) p(m+1,m) = sqrt(real(2*m+3,wp))*x*p(m,m)
       do l = m+2, lmax
          a = sqrt(real(4*l*l-1,wp)/real(l*l-m*m,wp))
          b = sqrt(real((l-1)*(l-1)-m*m,wp)/real(4*(l-1)*(l-1)-1,wp))
          p(l,m) = a*(x*p(l-1,m) - b*p(l-2,m))
       end do
    end do
    if (s < 1.0e-12_wp) return            ! poles: values are valid, dA/dtheta is left at 0 (not used there)
    do m = 0, lmax
       do l = m, lmax
          cp = 0.0_wp
          if (m+1 <= l) cp = sqrt(real((l-m)*(l+m+1),wp))*p(l,m+1)
          dp(l,m) = real(m,wp)*(x/s)*p(l,m) + cp
       end do
    end do
  end subroutine legendre_normalized

  !> A_lm and dA_lm/dtheta for any integer m (negative m via (-1)^m symmetry).
  subroutine ylm_amp(lmax, theta, l, m, amp, damp)
    integer, intent(in) :: lmax, l, m
    real(wp), intent(in) :: theta
    real(wp), intent(out) :: amp, damp
    real(wp) :: p(0:lmax,0:lmax), dp(0:lmax,0:lmax), sg
    call legendre_normalized(lmax, theta, p, dp)
    sg = 1.0_wp
    if (m < 0 .and. mod(abs(m),2) == 1) sg = -1.0_wp
    amp  = sg*p(l,abs(m))
    damp = sg*dp(l,abs(m))
  end subroutine ylm_amp

  !> Gauss-Legendre nodes x(1:n) in (-1,1) (ascending) and weights w(1:n).
  subroutine gauss_legendre(n, x, w)
    integer, intent(in) :: n
    real(wp), intent(out) :: x(n), w(n)
    integer :: i, it, j
    real(wp) :: z, z1, p1, p2, p3, pp
    do i = 1, (n+1)/2
       z = cos(pi*(real(i,wp)-0.25_wp)/(real(n,wp)+0.5_wp))
       do it = 1, 100
          p1 = 1.0_wp; p2 = 0.0_wp
          do j = 1, n
             p3 = p2; p2 = p1
             p1 = ((2.0_wp*real(j,wp)-1.0_wp)*z*p2 - (real(j,wp)-1.0_wp)*p3)/real(j,wp)
          end do
          pp = real(n,wp)*(z*p1 - p2)/(z*z - 1.0_wp)
          z1 = z
          z = z1 - p1/pp
          if (abs(z-z1) < 1.0e-15_wp) exit
       end do
       ! final derivative at converged root
       p1 = 1.0_wp; p2 = 0.0_wp
       do j = 1, n
          p3 = p2; p2 = p1
          p1 = ((2.0_wp*real(j,wp)-1.0_wp)*z*p2 - (real(j,wp)-1.0_wp)*p3)/real(j,wp)
       end do
       pp = real(n,wp)*(z*p1 - p2)/(z*z - 1.0_wp)
       x(i) = -z; x(n+1-i) = z
       w(i) = 2.0_wp/((1.0_wp - z*z)*pp*pp); w(n+1-i) = w(i)
    end do
  end subroutine gauss_legendre
end module spherical_harmonics
