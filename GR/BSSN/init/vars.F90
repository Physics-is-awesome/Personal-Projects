! VERSION v3 (2026-10-01): vars tables ICONFMET/IATILDE + horizon_adm_from_state(u,...) adapter
module vars_mod
  use kinds_mod, only: dp
  implicit none
  private
  public :: NVARS
  public :: IW, IPHI, IGXX, IGXY, IGXZ, IGYY, IGYZ, IGZZ
  public :: IK, IAXX, IAXY, IAXZ, IAYY, IAYZ, IAZZ
  public :: IGTX, IGTY, IGTZ
  public :: IALPHA, IBETAX, IBETAY, IBETAZ
  public :: IBX, IBY, IBZ
  public :: alloc_state, is_tensor_var, is_vector_var
  public :: ICONFMET, IATILDE

  integer, parameter :: NVARS = 24

  integer, parameter :: IW     = 1  ! conformal factor W = exp(-2*phi)
  integer, parameter :: IPHI   = IW ! backward-compatible alias
  integer, parameter :: IGXX   = 2  ! conformal metric compoenent xx
  integer, parameter :: IGXY   = 3  ! xy
  integer, parameter :: IGXZ   = 4  ! xz
  integer, parameter :: IGYY   = 5  !yy
  integer, parameter :: IGYZ   = 6  ! yz
  integer, parameter :: IGZZ   = 7  ! zz
  integer, parameter :: IK     = 8  ! trace of extrinsic curvature
  integer, parameter :: IAXX   = 9  ! dynamic part of extrinsic curvature
  integer, parameter :: IAXY   = 10
  integer, parameter :: IAXZ   = 11
  integer, parameter :: IAYY   = 12
  integer, parameter :: IAYZ   = 13
  integer, parameter :: IAZZ   = 14
  integer, parameter :: IGTX   = 15 ! Curvature
  integer, parameter :: IGTY   = 16
  integer, parameter :: IGTZ   = 17
  integer, parameter :: IALPHA = 18 ! lapse A
  integer, parameter :: IBETAX = 19 ! shift B x
  integer, parameter :: IBETAY = 20 ! t
  integer, parameter :: IBETAZ = 21 ! z
  integer, parameter :: IBX    = 22 !auxiliary variable
  integer, parameter :: IBY    = 23
  integer, parameter :: IBZ    = 24

  ! Component tables for code that wants to loop over a symmetric tensor
  ! (used by horizon_mod).  Packed order: xx, xy, xz, yy, yz, zz.
  ! These are just aliases of the indices above -- no new state variables.
  integer, parameter :: ICONFMET(6) = [IGXX, IGXY, IGXZ, IGYY, IGYZ, IGZZ]  ! conformal metric
  integer, parameter :: IATILDE(6)  = [IAXX, IAXY, IAXZ, IAYY, IAYZ, IAZZ]  ! traceless A-tilde

contains

  subroutine alloc_state(u, Nx, Nz)
    real(dp), allocatable, intent(inout) :: u(:,:,:)
    integer, intent(in) :: Nx, Nz
    allocate(u(Nx, Nz, NVARS))
    u = 0.0_dp
  end subroutine alloc_state


  ! Used by cartoon_mod to know how to rotate each field under the
  ! z-axis rotation: tensor fields (rank-2 symmetric, xx/xy/xz/yy/yz/zz),
  ! vector fields (x/y/z components), or scalars (unchanged).
  logical function is_tensor_var(ivar) result(r)
    integer, intent(in) :: ivar
    r = (ivar == IGXX) .or. (ivar == IAXX)
  end function is_tensor_var

  logical function is_vector_var(ivar) result(r)
    integer, intent(in) :: ivar
    r = (ivar == IGTX) .or. (ivar == IBETAX) .or. (ivar == IBX)
  end function is_vector_var





end module vars_mod
