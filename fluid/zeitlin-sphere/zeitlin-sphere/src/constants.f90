!> Mathematical constants.
module constants
  use precision, only: wp
  implicit none
  private
  real(wp), parameter, public :: pi      = 3.14159265358979323846264338327950288_wp
  real(wp), parameter, public :: two_pi  = 2.0_wp*pi
  real(wp), parameter, public :: four_pi = 4.0_wp*pi
  complex(wp), parameter, public :: czero = (0.0_wp, 0.0_wp)
  complex(wp), parameter, public :: cone  = (1.0_wp, 0.0_wp)
  complex(wp), parameter, public :: ci    = (0.0_wp, 1.0_wp)
end module constants
