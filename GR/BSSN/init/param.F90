module params_mod
  use kinds_mod, only: dp
  implicit none
  private
  public :: Nx, Nz, xmax, zmax, dx, dz, dy
  public :: bh_mass, bh_spin, bh_center_x, bh_center_z
  public :: star_center_x, star_center_z
  public :: gauge_eta, gauge_eta_r0
  public :: puncture_sign
  public :: slicing_mode
  public :: gamma_driver_mode
  public :: puncture_lapse_mode
  public :: conformal_factor_mode
  public :: initial_data_mode
  public :: cfl, nsteps, out_every, hz_every_par
  public :: ko_eps
  public :: outer_sponge_width, outer_sponge_strength
  public :: r_excise
  public :: excision_order
  public :: excision_sat
  public :: init_params

  ! --- Grid ---
  integer  :: Nx = 48          ! points in x in [0, xmax], x(1) = 0
  integer  :: Nz = 96          ! points in z in [-zmax, zmax]
  real(dp) :: xmax = 12.0_dp   ! in units of M
  real(dp) :: zmax = 12.0_dp
  real(dp) :: dx, dz
  real(dp) :: dy               ! Cartoon "thin direction" spacing (= dx by default)

  ! --- Black hole (Kerr-Schild) ---
  real(dp) :: bh_mass = 1.0_dp
  real(dp) :: bh_spin = 0.0_dp  ! a, with 0 <= |a| < bh_mass
  real(dp) :: bh_center_x = 0.0_dp, bh_center_z = 0.0_dp
  real(dp) :: star_center_x = 0.0_dp, star_center_z = 0.0_dp

  ! Gauge
  real(dp) :: gauge_eta = 2.0_dp
  real(dp) :: gauge_eta_r0 = 0.0_dp
  real(dp) :: puncture_sign = -1.0_dp
  integer  :: slicing_mode = 0
  integer  :: gamma_driver_mode = 4
  integer  :: puncture_lapse_mode = 1
  integer  :: conformal_factor_mode = 0
  integer  :: initial_data_mode = 2

  ! --- Time evolution ---
  real(dp) :: cfl = 0.005_dp
  integer  :: nsteps = 60
  integer  :: out_every = 10
  integer  :: hz_every_par = 10
  real(dp) :: ko_eps = 0.2_dp   ! Kreiss-Oliger dissipation strength, typical 0.1-0.5
  real(dp) :: outer_sponge_width = 0.0_dp
  real(dp) :: outer_sponge_strength = 0.0_dp
  real(dp) :: r_excise = 1.0_dp ! keep the excision boundary well inside the Kerr horizon
  logical  :: excision_sat = .false. ! requires a complete BSSN characteristic map
  integer  :: excision_order = 2     ! bounded ghost extrapolation near the inner boundary

contains

  ! Load defaults, then .par file, then GR_* environment overrides.
  subroutine init_params(par_file)
    character(len=*), intent(in), optional :: par_file
    real(dp) :: r_horizon

    if (present(par_file)) then
      call read_params(par_file)
    else
      call read_params('params.par')
    end if

    call override_int("GR_NX", Nx)
    call override_int("GR_NZ", Nz)
    call override_real("GR_XMAX", xmax)
    call override_real("GR_ZMAX", zmax)
    call override_real("GR_BH_MASS", bh_mass)
    call override_real("GR_SPIN", bh_spin)
    call override_real("GR_BH_X", bh_center_x)
    call override_real("GR_BH_Z", bh_center_z)
    call override_real("GR_STAR_X", star_center_x)
    call override_real("GR_STAR_Z", star_center_z)
    call override_real("GR_GAUGE_ETA", gauge_eta)
    call override_real("GR_GAUGE_ETA_R0", gauge_eta_r0)
    call override_real("GR_PUNCTURE_SIGN", puncture_sign)
    call override_int("GR_GAMMA_DRIVER_MODE", gamma_driver_mode)
    call override_int("GR_SLICING_MODE", slicing_mode)
    call override_int("GR_PUNCTURE_LAPSE_MODE", puncture_lapse_mode)
    call override_int("GR_CONFORMAL_FACTOR_MODE", conformal_factor_mode)
    call override_int("GR_INITIAL_DATA_MODE", initial_data_mode)
    call override_int("GR_NSTEPS", nsteps)
    call override_int("GR_OUT_EVERY", out_every)
    call override_int("GR_HORIZON_EVERY", hz_every_par)
    call override_real("GR_CFL", cfl)
    call override_real("GR_KO_EPS", ko_eps)
    call override_real("GR_OUTER_SPONGE_WIDTH", outer_sponge_width)
    call override_real("GR_OUTER_SPONGE_STRENGTH", outer_sponge_strength)
    call override_real("GR_REXCISE", r_excise)
    call override_logical("GR_EXCISION_SAT", excision_sat)
    call override_int("GR_EXCISION_ORDER", excision_order)

    if (bh_mass <= 0.0_dp) error stop 'Parameter error: bh_mass must be positive'
    if (abs(bh_spin) >= bh_mass) error stop 'Parameter error: |bh_spin| must be smaller than bh_mass'
    if (cfl <= 0.0_dp) error stop 'Parameter error: cfl must be positive'
    if (nsteps < 0) error stop 'Parameter error: nsteps must be non-negative'
    if (out_every <= 0) error stop 'Parameter error: out_every must be positive'
    if (hz_every_par < 0) error stop 'Parameter error: hz_every must be non-negative'
    if (r_excise <= 0.0_dp) error stop 'Parameter error: r_excise must be positive'
    if (outer_sponge_width < 0.0_dp) error stop 'Parameter error: outer_sponge_width must be non-negative'
    if (outer_sponge_strength < 0.0_dp) error stop 'Parameter error: outer_sponge_strength must be non-negative'
    if (excision_order < 1 .or. excision_order > 4) then
      error stop 'Parameter error: excision_order must be in [1,4]'
    end if
    r_horizon = bh_mass + sqrt(bh_mass**2 - bh_spin**2)
    if (initial_data_mode == 2) r_horizon = 0.5_dp * bh_mass
    if (initial_data_mode /= 2) then
      if (r_excise >= r_horizon) error stop 'Parameter error: r_excise must lie inside the black-hole horizon'
    end if

    dx = xmax / real(Nx - 1, dp)
    dz = 2.0_dp * zmax / real(Nz - 1, dp)
    dy = dx
  end subroutine init_params

  ! Read key = value pairs from a .par file.
  subroutine read_params(par_file)
    character(len=*), intent(in) :: par_file
    integer :: unit, ios, eq_pos, hash_pos, bang_pos
    character(len=256) :: line
    character(len=64)  :: key
    character(len=192) :: value
    integer :: val_ios

    open(newunit=unit, file=trim(par_file), status='old', &
         action='read', iostat=ios)
    if (ios /= 0) then
      print *, 'Note: parameter file "', trim(par_file), &
               '" not found; using existing defaults.'
      return
    end if

    do
      read(unit, '(A)', iostat=ios) line
      if (ios /= 0) exit

      line = adjustl(line)
      if (len_trim(line) == 0) cycle
      if (line(1:1) == '#' .or. line(1:1) == '!') cycle

      ! Strip inline comments
      hash_pos = index(line, '#')
      if (hash_pos > 0) line = line(1:hash_pos-1)
      bang_pos = index(line, '!')
      if (bang_pos > 0) line = line(1:bang_pos-1)

      eq_pos = index(line, '=')
      if (eq_pos == 0) cycle

      key   = adjustl(line(1:eq_pos-1))
      value = adjustl(line(eq_pos+1:))
      call to_lower(key)

      val_ios = 0
      select case (trim(key))
        case ('nx');            read(value, *, iostat=val_ios) Nx
        case ('nz');             read(value, *, iostat=val_ios) Nz
        case ('xmax');           read(value, *, iostat=val_ios) xmax
        case ('zmax');           read(value, *, iostat=val_ios) zmax
        case ('bh_mass');        read(value, *, iostat=val_ios) bh_mass
        case ('bh_spin');        read(value, *, iostat=val_ios) bh_spin
        case ('bh_center_x');    read(value, *, iostat=val_ios) bh_center_x
        case ('bh_center_z');    read(value, *, iostat=val_ios) bh_center_z
        case ('star_center_x');  read(value, *, iostat=val_ios) star_center_x
        case ('star_center_z');  read(value, *, iostat=val_ios) star_center_z
        case ('gauge_eta');      read(value, *, iostat=val_ios) gauge_eta
        case ('gauge_eta_r0');   read(value, *, iostat=val_ios) gauge_eta_r0
        case ('puncture_sign');  read(value, *, iostat=val_ios) puncture_sign
        case ('gamma_driver_mode'); read(value, *, iostat=val_ios) gamma_driver_mode
        case ('slicing_mode'); read(value, *, iostat=val_ios) slicing_mode
        case ('puncture_lapse_mode'); read(value, *, iostat=val_ios) puncture_lapse_mode
        case ('conformal_factor_mode'); read(value, *, iostat=val_ios) conformal_factor_mode
        case ('initial_data_mode'); read(value, *, iostat=val_ios) initial_data_mode
        case ('cfl');            read(value, *, iostat=val_ios) cfl
        case ('nsteps');         read(value, *, iostat=val_ios) nsteps
        case ('out_every');      read(value, *, iostat=val_ios) out_every
        case ('ko_eps');         read(value, *, iostat=val_ios) ko_eps
        case ('outer_sponge_width'); read(value, *, iostat=val_ios) outer_sponge_width
        case ('outer_sponge_strength'); read(value, *, iostat=val_ios) outer_sponge_strength
        case ('r_excise');       read(value, *, iostat=val_ios) r_excise
        case ('excision_order'); read(value, *, iostat=val_ios) excision_order
        case ('excision_sat');    read(value, *, iostat=val_ios) excision_sat
        ! Both spellings accepted: parameter_files/vacuum_kerr.par says
        ! 'hz_every', the compiled-in variable is hz_every_par.
        case ('hz_every');       read(value, *, iostat=val_ios) hz_every_par
        case ('hz_every_par');   read(value, *, iostat=val_ios) hz_every_par
        case default
          print *, 'Warning: unknown parameter "', trim(key), &
                   '" in ', trim(par_file), ' (ignored)'
      end select

      if (val_ios /= 0) then
        print *, 'Warning: could not parse "', trim(key), ' = ', &
                 trim(value), '" in ', trim(par_file)
      end if
    end do

    close(unit)
  end subroutine read_params

!==============================================================
! Lowercase a string in place (for case-insensitive key matching)
!==============================================================
  subroutine to_lower(str)
    character(len=*), intent(inout) :: str
    integer :: i, c
    do i = 1, len_trim(str)
      c = iachar(str(i:i))
      if (c >= iachar('A') .and. c <= iachar('Z')) then
        str(i:i) = achar(c + 32)
      end if
    end do
  end subroutine to_lower

!==============================================================
! Helpers: override a value with an environment variable,
! if that variable is set and the read succeeds.
!==============================================================
  subroutine override_int(env_name, var)
    character(len=*), intent(in) :: env_name
    integer, intent(inout) :: var
    character(len=64) :: val_str
    integer :: length, ios

    call get_environment_variable(env_name, val_str, length)
    if (length > 0) then
      read(val_str, *, iostat=ios) var
      if (ios /= 0) then
        print *, 'Warning: could not parse ', trim(env_name), ' = ', trim(val_str)
      end if
    end if
  end subroutine override_int

  subroutine override_real(env_name, var)
    character(len=*), intent(in) :: env_name
    real(dp), intent(inout) :: var
    character(len=64) :: val_str
    integer :: length, ios

    call get_environment_variable(env_name, val_str, length)
    if (length > 0) then
      read(val_str, *, iostat=ios) var
      if (ios /= 0) then
        print *, 'Warning: could not parse ', trim(env_name), ' = ', trim(val_str)
      end if
    end if
  end subroutine override_real

  subroutine override_logical(env_name, var)
    character(len=*), intent(in) :: env_name
    logical, intent(inout) :: var
    character(len=64) :: val_str
    integer :: length, ios

    call get_environment_variable(env_name, val_str, length)
    if (length > 0) then
      read(val_str, *, iostat=ios) var
      if (ios /= 0) then
        print *, 'Warning: could not parse ', trim(env_name), ' = ', trim(val_str)
      end if
    end if
  end subroutine override_logical

end module params_mod
