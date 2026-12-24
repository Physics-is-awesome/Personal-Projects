!> Run configuration: a minimal TOML-subset reader plus the typed simulation configuration.
!>
!> Supported TOML subset: [section] headers, `key = value` with value an integer, real,
!> "string", true/false, or a one-line array of numbers; `#` comments.  The reader is
!> deliberately strict (scientific reproducibility):
!>   * every physical/numerical parameter must be present (no hidden defaults in code;
!>     see config/sample.toml for the recommended values),
!>   * unknown keys are an error (typos would otherwise silently change the experiment),
!>   * out-of-range values are rejected with an explanatory message.
module configuration
  use, intrinsic :: iso_fortran_env, only: error_unit, compiler_version, compiler_options
  use precision
  implicit none
  private
  public :: toml_t, sim_config_t, verify_config_t, config_from_toml, verify_load
  public :: toml_load, config_load, config_write_toml, cfg_fail, config_validate
  public :: toml_get_str, toml_get_int, toml_get_real, toml_get_bool, toml_get_real_array
  public :: toml_get_int_array, toml_has, toml_check_unused, toml_mark_section_used

  integer, parameter :: LKEY = 48, LVAL = 1024

  type :: toml_t
     integer :: n = 0
     character(len=LKEY), allocatable :: sec(:), key(:)
     character(len=LVAL), allocatable :: val(:)
     logical, allocatable :: used(:)
     character(len=256) :: path = ''
  end type toml_t

  type :: sim_config_t
     character(len=256) :: config_path = ''
     ! [model]
     integer :: lmax = 0, n = 0
     ! [initial_condition]
     character(len=32) :: ic_type = ''
     real(wp) :: amplitude = 0.0_wp          !< RMS vorticity (built-in initial conditions)
     integer :: ic_l = 0, ic_m = 0           !< single_mode
     integer :: lcut = 0                     !< smooth_modes / random_spectrum cutoff
     real(wp) :: sigma = 0.0_wp              !< smooth_modes envelope width
     integer :: seed = 0                     !< random_spectrum
     real(wp) :: slope = 0.0_wp              !< random_spectrum: shell enstrophy ~ l^-slope
     integer :: lmin = 0                     !< random_spectrum
     real(wp), allocatable :: vlon(:), vlat(:), vgam(:), vkap(:)   !< vortices (deg, deg, circulation, kappa)
     character(len=256) :: coeff_file = ''   !< coefficients
     ! [time]
     real(wp) :: dt = 0.0_wp, t_final = 0.0_wp
     integer :: n_steps = 0
     ! [integrator]
     character(len=32) :: method = ''
     ! [nonlinear_solver]
     real(wp) :: nl_tol_abs = 0.0_wp, nl_tol_rel = 0.0_wp
     integer :: nl_max_iter = 0
     character(len=16) :: nl_on_failure = ''   !< 'abort' | 'continue'
     logical :: nl_predictor = .true.
     ! [adaptive]  (optional section; absent => mode = 'fixed', the original fixed-step behaviour)
     character(len=24) :: ad_mode = 'fixed'           !< 'fixed' | 'error_control' | 'reversible_density'
     character(len=16) :: ad_norm = ''               !< error_control: 'frobenius' | 'streamfunction'
     character(len=8)  :: ad_on_solver_failure = ''  !< error_control: 'shrink' | 'abort'
     character(len=24) :: ad_controller = 'integral' !< error_control: integral|pi|pid|gustafsson|fixed_safety
     character(len=24) :: ad_estimator = 'double_step' !< error_control: double_step|embedded_euler|richardson|defect|spectral
     real(wp) :: ad_tol_abs = 0.0_wp, ad_tol_rel = 0.0_wp
     real(wp) :: ad_safety = 0.0_wp, ad_fac_min = 0.0_wp, ad_fac_max = 0.0_wp
     real(wp) :: ad_dt_min = 0.0_wp, ad_dt_max = 0.0_wp
     real(wp) :: ad_gain = 0.0_wp                    !< reversible_density: exponent alpha of the step density
     character(len=16) :: ad_monitor = ''            !< reversible_density: 'stream_norm' | 'rate'
     real(wp) :: ad_output_dt = 0.0_wp               !< error_control: output every ad_output_dt of time (0 = every k steps)
     integer  :: ad_max_steps = 0, ad_max_reject = 0
     ! [output]
     character(len=256) :: out_dir = ''
     integer :: diag_every = 0, snapshot_every = 0, fields_every = 0, ntheta = 0, nphi = 0
     character(len=16) :: fields_format = ''  !< 'hdf5' | 'csv' | 'both'
     ! [diagnostics]
     integer, allocatable :: casimir_powers(:)
     real(wp) :: rel_floor = 0.0_wp
  end type sim_config_t

  !> Settings of the verification driver (zeitlin_verify); section [verification].
  type :: verify_config_t
     character(len=256) :: out_dir = ''
     ! temporal convergence: levels h0, h0/2, ..., h0/2^(levels-1)
     real(wp) :: h0 = 0.0_wp
     integer :: levels = 0
     integer :: ref_refine = 0         !< reference RK4 step = h0/(2^(levels-1) * ref_refine)
     real(wp) :: order_tol = 0.0_wp     !< |p_obs - p_theory| allowed on the two finest levels
     ! spatial convergence
     integer, allocatable :: spatial_lmax(:)
     integer :: spatial_lmax_ref = 0
     real(wp) :: spatial_dt = 0.0_wp
     real(wp) :: spatial_min_order = 0.0_wp  !< required observed order (in N) between the two finest resolutions
     real(wp) :: tol_spatial_dt = 0.0_wp  !< max relative change of the spatial error when spatial_dt is halved
     ! conservation tolerances (apply to the isospectral integrator only)
     real(wp) :: tol_eig_rel = 0.0_wp, tol_casimir_rel = 0.0_wp, tol_trace = 0.0_wp, tol_skew = 0.0_wp
     real(wp) :: tol_h_rel = 0.0_wp      !< Hamiltonian is NOT exactly conserved: bound on the O(h^2) error
     ! exact-solution (Rossby-Haurwitz) test
     real(wp) :: rh_a = 0.0_wp, rh_b_re = 0.0_wp, rh_b_im = 0.0_wp, rh_h0 = 0.0_wp
     integer :: rh_l = 0, rh_m = 0
     ! adaptive-stepping studies ([verification_adaptive], optional; enabled = .false. when absent)
     logical :: ad_enabled = .false.
     real(wp), allocatable :: ad_tols(:)         !< relative tolerances of the sweep
     real(wp) :: ad_slope_expected = 0.0_wp, ad_slope_tol = 0.0_wp   !< asymptotic d log err / d log tol and allowed deviation
     real(wp) :: ad_long_t = 0.0_wp, ad_long_dt = 0.0_wp, ad_long_tol = 0.0_wp   !< long run: final time, fixed step = reversible eps, error-control tol
     real(wp) :: ad_long_h_tol = 0.0_wp          !< bound on the Hamiltonian relative error in the long runs
     real(wp) :: ad_gain = 0.0_wp
     character(len=16) :: ad_monitor = ''
     character(len=16) :: ad_norm = ''
     real(wp) :: ad_safety = 0.0_wp, ad_fac_min = 0.0_wp, ad_fac_max = 0.0_wp, ad_dt_min = 0.0_wp, ad_dt_max = 0.0_wp
     integer :: ad_max_reject = 0
  end type verify_config_t

contains

  subroutine cfg_fail(msg)
    character(len=*), intent(in) :: msg
    write(error_unit,'(a,a)') 'CONFIGURATION ERROR: ', trim(msg)
    error stop 2
  end subroutine cfg_fail

  ! ------------------------------------------------------------------ TOML subset
  subroutine toml_load(t, filename)
    type(toml_t), intent(out) :: t
    character(len=*), intent(in) :: filename
    integer :: u, ios, nlines, i, eq, nent
    character(len=2048) :: line
    character(len=LKEY) :: cursec
    character(len=2048), allocatable :: lines(:)
    t%path = filename
    open(newunit=u, file=filename, status='old', action='read', iostat=ios)
    if (ios /= 0) call cfg_fail('cannot open configuration file: '//trim(filename))
    nlines = 0
    do
       read(u,'(a)',iostat=ios) line
       if (ios /= 0) exit
       nlines = nlines + 1
    end do
    rewind(u)
    allocate(lines(nlines))
    do i = 1, nlines
       read(u,'(a)') lines(i)
    end do
    close(u)
    allocate(t%sec(nlines), t%key(nlines), t%val(nlines), t%used(nlines))
    nent = 0
    cursec = ''
    do i = 1, nlines
       line = strip_comment(lines(i))
       line = adjustl(line)
       if (len_trim(line) == 0) cycle
       if (line(1:1) == '[') then
          eq = index(line, ']')
          if (eq == 0) call cfg_fail('malformed section header in '//trim(filename)//': '//trim(line))
          cursec = adjustl(line(2:eq-1))
          cycle
       end if
       eq = index(line, '=')
       if (eq == 0) call cfg_fail('expected key = value in '//trim(filename)//': '//trim(line))
       nent = nent + 1
       t%sec(nent) = cursec
       t%key(nent) = adjustl(line(1:eq-1))
       t%val(nent) = adjustl(line(eq+1:))
       t%used(nent) = .false.
    end do
    t%n = nent
  end subroutine toml_load

  function strip_comment(s) result(r)
    character(len=*), intent(in) :: s
    character(len=len(s)) :: r
    integer :: i
    logical :: inq
    r = s
    inq = .false.
    do i = 1, len_trim(s)
       if (s(i:i) == '"') inq = .not. inq
       if (s(i:i) == '#' .and. .not. inq) then
          r(i:) = ' '
          exit
       end if
    end do
  end function strip_comment

  integer function find_entry(t, sec, key) result(idx)
    type(toml_t), intent(in) :: t
    character(len=*), intent(in) :: sec, key
    integer :: i
    idx = 0
    do i = 1, t%n
       if (trim(t%sec(i)) == trim(sec) .and. trim(t%key(i)) == trim(key)) then
          idx = i; return
       end if
    end do
  end function find_entry

  logical function toml_has(t, sec, key)
    type(toml_t), intent(in) :: t
    character(len=*), intent(in) :: sec, key
    toml_has = find_entry(t, sec, key) > 0
  end function toml_has

  subroutine missing(t, sec, key)
    type(toml_t), intent(in) :: t
    character(len=*), intent(in) :: sec, key
    call cfg_fail('missing required key "'//trim(key)//'" in section ['//trim(sec)//'] of '//trim(t%path))
  end subroutine missing

  subroutine toml_get_str(t, sec, key, val)
    type(toml_t), intent(inout) :: t
    character(len=*), intent(in) :: sec, key
    character(len=*), intent(out) :: val
    integer :: i, n
    character(len=LVAL) :: s
    i = find_entry(t, sec, key)
    if (i == 0) call missing(t, sec, key)
    t%used(i) = .true.
    s = trim(adjustl(t%val(i)))
    n = len_trim(s)
    if (n >= 2 .and. s(1:1) == '"' .and. s(n:n) == '"') then
       val = s(2:n-1)
    else
       call cfg_fail('key "'//trim(key)//'" in ['//trim(sec)//'] must be a quoted string, got: '//trim(s))
    end if
  end subroutine toml_get_str

  subroutine toml_get_int(t, sec, key, val)
    type(toml_t), intent(inout) :: t
    character(len=*), intent(in) :: sec, key
    integer, intent(out) :: val
    integer :: i, ios
    i = find_entry(t, sec, key)
    if (i == 0) call missing(t, sec, key)
    t%used(i) = .true.
    read(t%val(i), *, iostat=ios) val
    if (ios /= 0) call cfg_fail('key "'//trim(key)//'" in ['//trim(sec)//'] is not an integer: '//trim(t%val(i)))
  end subroutine toml_get_int

  subroutine toml_get_real(t, sec, key, val)
    type(toml_t), intent(inout) :: t
    character(len=*), intent(in) :: sec, key
    real(wp), intent(out) :: val
    integer :: i, ios
    i = find_entry(t, sec, key)
    if (i == 0) call missing(t, sec, key)
    t%used(i) = .true.
    read(t%val(i), *, iostat=ios) val
    if (ios /= 0) call cfg_fail('key "'//trim(key)//'" in ['//trim(sec)//'] is not a real number: '//trim(t%val(i)))
  end subroutine toml_get_real

  subroutine toml_get_bool(t, sec, key, val)
    type(toml_t), intent(inout) :: t
    character(len=*), intent(in) :: sec, key
    logical, intent(out) :: val
    integer :: i
    i = find_entry(t, sec, key)
    if (i == 0) call missing(t, sec, key)
    t%used(i) = .true.
    select case (trim(adjustl(t%val(i))))
    case ('true');  val = .true.
    case ('false'); val = .false.
    case default
       call cfg_fail('key "'//trim(key)//'" in ['//trim(sec)//'] must be true or false, got: '//trim(t%val(i)))
    end select
  end subroutine toml_get_bool

  !> Parse "[a, b, c]" into tokens separated by spaces; returns count.
  subroutine array_tokens(raw, key, buf, ntok)
    character(len=*), intent(in) :: raw, key
    character(len=LVAL), intent(out) :: buf
    integer, intent(out) :: ntok
    integer :: i, n
    logical :: intok
    buf = adjustl(raw)
    n = len_trim(buf)
    if (n < 2 .or. buf(1:1) /= '[' .or. buf(n:n) /= ']') call cfg_fail('key "'//trim(key)//'" must be a one-line array [..]')
    buf = buf(2:n-1)
    do i = 1, len_trim(buf)
       if (buf(i:i) == ',') buf(i:i) = ' '
    end do
    ntok = 0; intok = .false.
    do i = 1, len_trim(buf)
       if (buf(i:i) /= ' ' .and. .not. intok) then
          ntok = ntok + 1; intok = .true.
       else if (buf(i:i) == ' ') then
          intok = .false.
       end if
    end do
  end subroutine array_tokens

  subroutine toml_get_real_array(t, sec, key, val)
    type(toml_t), intent(inout) :: t
    character(len=*), intent(in) :: sec, key
    real(wp), allocatable, intent(out) :: val(:)
    integer :: i, ntok, ios
    character(len=LVAL) :: buf
    i = find_entry(t, sec, key)
    if (i == 0) call missing(t, sec, key)
    t%used(i) = .true.
    call array_tokens(t%val(i), key, buf, ntok)
    allocate(val(ntok))
    if (ntok > 0) read(buf, *, iostat=ios) val
    if (ntok > 0 .and. ios /= 0) call cfg_fail('array "'//trim(key)//'" contains a non-numeric entry')
  end subroutine toml_get_real_array

  subroutine toml_get_int_array(t, sec, key, val)
    type(toml_t), intent(inout) :: t
    character(len=*), intent(in) :: sec, key
    integer, allocatable, intent(out) :: val(:)
    integer :: i, ntok, ios
    character(len=LVAL) :: buf
    i = find_entry(t, sec, key)
    if (i == 0) call missing(t, sec, key)
    t%used(i) = .true.
    call array_tokens(t%val(i), key, buf, ntok)
    allocate(val(ntok))
    if (ntok > 0) read(buf, *, iostat=ios) val
    if (ntok > 0 .and. ios /= 0) call cfg_fail('array "'//trim(key)//'" contains a non-integer entry')
  end subroutine toml_get_int_array

  subroutine toml_mark_section_used(t, sec)
    type(toml_t), intent(inout) :: t
    character(len=*), intent(in) :: sec
    integer :: i
    do i = 1, t%n
       if (trim(t%sec(i)) == trim(sec)) t%used(i) = .true.
    end do
  end subroutine toml_mark_section_used

  subroutine toml_check_unused(t)
    type(toml_t), intent(in) :: t
    integer :: i
    logical :: bad
    bad = .false.
    do i = 1, t%n
       if (.not. t%used(i)) then
          write(error_unit,'(a)') 'CONFIGURATION ERROR: unknown or unused key "'//trim(t%key(i))// &
               '" in section ['//trim(t%sec(i))//'] of '//trim(t%path)
          bad = .true.
       end if
    end do
    if (bad) error stop 2
  end subroutine toml_check_unused

  ! ------------------------------------------------------------------ typed configuration
  subroutine config_load(cfg, filename)
    type(sim_config_t), intent(out) :: cfg
    character(len=*), intent(in) :: filename
    type(toml_t) :: t
    call toml_load(t, filename)
    call config_from_toml(cfg, t, filename)
    call toml_check_unused(t)
    call config_validate(cfg)
  end subroutine config_load

  !> Read the simulation sections of an already-parsed TOML file (no unused-key check).
  subroutine config_from_toml(cfg, t, filename)
    type(sim_config_t), intent(out) :: cfg
    type(toml_t), intent(inout) :: t
    character(len=*), intent(in) :: filename
    cfg%config_path = filename
    call toml_get_int(t, 'model', 'lmax', cfg%lmax)
    cfg%n = cfg%lmax + 1

    call toml_get_str(t, 'initial_condition', 'type', cfg%ic_type)
    select case (trim(cfg%ic_type))
    case ('single_mode')
       call toml_get_real(t, 'initial_condition', 'amplitude', cfg%amplitude)
       call toml_get_int(t, 'initial_condition', 'l', cfg%ic_l)
       call toml_get_int(t, 'initial_condition', 'm', cfg%ic_m)
    case ('smooth_modes')
       call toml_get_real(t, 'initial_condition', 'amplitude', cfg%amplitude)
       call toml_get_int(t, 'initial_condition', 'lcut', cfg%lcut)
       call toml_get_real(t, 'initial_condition', 'sigma', cfg%sigma)
    case ('vortices')
       call toml_get_real(t, 'initial_condition', 'amplitude', cfg%amplitude)
       call toml_get_real_array(t, 'initial_condition', 'vortex_lon_deg', cfg%vlon)
       call toml_get_real_array(t, 'initial_condition', 'vortex_lat_deg', cfg%vlat)
       call toml_get_real_array(t, 'initial_condition', 'vortex_circulation', cfg%vgam)
       call toml_get_real_array(t, 'initial_condition', 'vortex_kappa', cfg%vkap)
    case ('random_spectrum')
       call toml_get_real(t, 'initial_condition', 'amplitude', cfg%amplitude)
       call toml_get_int(t, 'initial_condition', 'seed', cfg%seed)
       call toml_get_real(t, 'initial_condition', 'slope', cfg%slope)
       call toml_get_int(t, 'initial_condition', 'lmin', cfg%lmin)
       call toml_get_int(t, 'initial_condition', 'lcut', cfg%lcut)
    case ('coefficients')
       call toml_get_str(t, 'initial_condition', 'file', cfg%coeff_file)
    case default
       call cfg_fail('unknown initial_condition.type "'//trim(cfg%ic_type)// &
            '" (single_mode, smooth_modes, vortices, random_spectrum, coefficients)')
    end select

    call toml_get_real(t, 'time', 'dt', cfg%dt)
    call toml_get_real(t, 'time', 't_final', cfg%t_final)
    call toml_get_str(t, 'integrator', 'method', cfg%method)
    call toml_get_real(t, 'nonlinear_solver', 'tol_abs', cfg%nl_tol_abs)
    call toml_get_real(t, 'nonlinear_solver', 'tol_rel', cfg%nl_tol_rel)
    call toml_get_int(t, 'nonlinear_solver', 'max_iter', cfg%nl_max_iter)
    call toml_get_str(t, 'nonlinear_solver', 'on_failure', cfg%nl_on_failure)
    call toml_get_bool(t, 'nonlinear_solver', 'euler_predictor', cfg%nl_predictor)

    ! optional [adaptive] section: absent => fixed step (recorded in config_used.toml as mode = "fixed")
    if (toml_has(t, 'adaptive', 'mode')) then
       call toml_get_str(t, 'adaptive', 'mode', cfg%ad_mode)
       select case (trim(cfg%ad_mode))
       case ('fixed')
       case ('error_control')
          call toml_get_real(t, 'adaptive', 'tol_abs', cfg%ad_tol_abs)
          call toml_get_real(t, 'adaptive', 'tol_rel', cfg%ad_tol_rel)
          call toml_get_str(t, 'adaptive', 'error_norm', cfg%ad_norm)
          call toml_get_real(t, 'adaptive', 'safety', cfg%ad_safety)
          call toml_get_real(t, 'adaptive', 'factor_min', cfg%ad_fac_min)
          call toml_get_real(t, 'adaptive', 'factor_max', cfg%ad_fac_max)
          call toml_get_real(t, 'adaptive', 'dt_min', cfg%ad_dt_min)
          call toml_get_real(t, 'adaptive', 'dt_max', cfg%ad_dt_max)
          call toml_get_int(t, 'adaptive', 'max_steps', cfg%ad_max_steps)
          call toml_get_int(t, 'adaptive', 'max_rejections', cfg%ad_max_reject)
          call toml_get_str(t, 'adaptive', 'on_solver_failure', cfg%ad_on_solver_failure)
          call toml_get_real(t, 'adaptive', 'output_dt', cfg%ad_output_dt)
          if (toml_has(t, 'adaptive', 'controller')) call toml_get_str(t, 'adaptive', 'controller', cfg%ad_controller)
          if (toml_has(t, 'adaptive', 'error_estimator')) call toml_get_str(t, 'adaptive', 'error_estimator', cfg%ad_estimator)
       case ('reversible_density')
          call toml_get_real(t, 'adaptive', 'gain', cfg%ad_gain)
          call toml_get_str(t, 'adaptive', 'monitor', cfg%ad_monitor)
          call toml_get_real(t, 'adaptive', 'dt_min', cfg%ad_dt_min)
          call toml_get_real(t, 'adaptive', 'dt_max', cfg%ad_dt_max)
          call toml_get_int(t, 'adaptive', 'max_steps', cfg%ad_max_steps)
       case default
          call cfg_fail('adaptive.mode must be "fixed", "error_control" or "reversible_density"')
       end select
    end if

    call toml_get_str(t, 'output', 'directory', cfg%out_dir)
    call toml_get_int(t, 'output', 'diagnostics_every', cfg%diag_every)
    call toml_get_int(t, 'output', 'snapshot_every', cfg%snapshot_every)
    call toml_get_int(t, 'output', 'fields_every', cfg%fields_every)
    call toml_get_int(t, 'output', 'ntheta', cfg%ntheta)
    call toml_get_int(t, 'output', 'nphi', cfg%nphi)
    call toml_get_str(t, 'output', 'fields_format', cfg%fields_format)

    call toml_get_int_array(t, 'diagnostics', 'casimir_powers', cfg%casimir_powers)
    call toml_get_real(t, 'diagnostics', 'relative_floor', cfg%rel_floor)
  end subroutine config_from_toml


  subroutine verify_load(cfg, vc, filename)
    type(sim_config_t), intent(out) :: cfg
    type(verify_config_t), intent(out) :: vc
    character(len=*), intent(in) :: filename
    type(toml_t) :: t
    call toml_load(t, filename)
    call config_from_toml(cfg, t, filename)
    call toml_get_str(t, 'verification', 'output_directory', vc%out_dir)
    call toml_get_real(t, 'verification', 'temporal_h0', vc%h0)
    call toml_get_int(t, 'verification', 'temporal_levels', vc%levels)
    call toml_get_int(t, 'verification', 'reference_refine', vc%ref_refine)
    call toml_get_real(t, 'verification', 'order_tolerance', vc%order_tol)
    call toml_get_int_array(t, 'verification', 'spatial_lmax', vc%spatial_lmax)
    call toml_get_int(t, 'verification', 'spatial_lmax_reference', vc%spatial_lmax_ref)
    call toml_get_real(t, 'verification', 'spatial_dt', vc%spatial_dt)
    call toml_get_real(t, 'verification', 'tol_spatial_dt_consistency', vc%tol_spatial_dt)
    call toml_get_real(t, 'verification', 'spatial_min_order', vc%spatial_min_order)
    call toml_get_real(t, 'verification', 'tol_eigenvalue_rel', vc%tol_eig_rel)
    call toml_get_real(t, 'verification', 'tol_casimir_rel', vc%tol_casimir_rel)
    call toml_get_real(t, 'verification', 'tol_trace', vc%tol_trace)
    call toml_get_real(t, 'verification', 'tol_skew_hermitian', vc%tol_skew)
    call toml_get_real(t, 'verification', 'tol_hamiltonian_rel', vc%tol_h_rel)
    call toml_get_real(t, 'verification', 'rh_a', vc%rh_a)
    call toml_get_int(t, 'verification', 'rh_l', vc%rh_l)
    call toml_get_int(t, 'verification', 'rh_m', vc%rh_m)
    call toml_get_real(t, 'verification', 'rh_b_re', vc%rh_b_re)
    call toml_get_real(t, 'verification', 'rh_b_im', vc%rh_b_im)
    call toml_get_real(t, 'verification', 'rh_h0', vc%rh_h0)
    if (toml_has(t, 'verification_adaptive', 'tolerances')) then
       vc%ad_enabled = .true.
       call toml_get_real_array(t, 'verification_adaptive', 'tolerances', vc%ad_tols)
       call toml_get_real(t, 'verification_adaptive', 'expected_slope', vc%ad_slope_expected)
       call toml_get_real(t, 'verification_adaptive', 'slope_tolerance', vc%ad_slope_tol)
       call toml_get_real(t, 'verification_adaptive', 'long_t_final', vc%ad_long_t)
       call toml_get_real(t, 'verification_adaptive', 'long_dt', vc%ad_long_dt)
       call toml_get_real(t, 'verification_adaptive', 'long_tolerance', vc%ad_long_tol)
       call toml_get_real(t, 'verification_adaptive', 'tol_hamiltonian_rel', vc%ad_long_h_tol)
       call toml_get_real(t, 'verification_adaptive', 'reversible_gain', vc%ad_gain)
       call toml_get_str(t, 'verification_adaptive', 'reversible_monitor', vc%ad_monitor)
       call toml_get_str(t, 'verification_adaptive', 'error_norm', vc%ad_norm)
       call toml_get_real(t, 'verification_adaptive', 'safety', vc%ad_safety)
       call toml_get_real(t, 'verification_adaptive', 'factor_min', vc%ad_fac_min)
       call toml_get_real(t, 'verification_adaptive', 'factor_max', vc%ad_fac_max)
       call toml_get_real(t, 'verification_adaptive', 'dt_min', vc%ad_dt_min)
       call toml_get_real(t, 'verification_adaptive', 'dt_max', vc%ad_dt_max)
       call toml_get_int(t, 'verification_adaptive', 'max_rejections', vc%ad_max_reject)
       if (size(vc%ad_tols) < 3) call cfg_fail('verification_adaptive.tolerances needs >= 3 entries (a slope is fitted)')
       if (any(vc%ad_tols <= 0.0_wp)) call cfg_fail('verification_adaptive.tolerances must be > 0')
       if (vc%ad_long_t <= 0.0_wp .or. vc%ad_long_dt <= 0.0_wp .or. vc%ad_long_tol <= 0.0_wp) &
            call cfg_fail('verification_adaptive: long_t_final, long_dt, long_tolerance must be > 0')
    end if
    call toml_check_unused(t)
    call config_validate(cfg)
    if (vc%levels < 3 .or. vc%levels > 8) call cfg_fail('verification.temporal_levels must be in 3..8')
    if (vc%h0 <= 0.0_wp .or. vc%rh_h0 <= 0.0_wp .or. vc%spatial_dt <= 0.0_wp) call cfg_fail('verification step sizes must be > 0')
    if (vc%ref_refine < 1) call cfg_fail('verification.reference_refine must be >= 1')
    if (size(vc%spatial_lmax) < 2) call cfg_fail('verification.spatial_lmax needs at least two resolutions')
    if (any(vc%spatial_lmax >= vc%spatial_lmax_ref)) call cfg_fail('verification.spatial_lmax entries must be < spatial_lmax_reference')
    if (vc%rh_l < 2 .or. vc%rh_m < 1 .or. vc%rh_m > vc%rh_l) call cfg_fail('verification: need rh_l >= 2 and 1 <= rh_m <= rh_l')
  end subroutine verify_load

  subroutine config_validate(cfg)
    type(sim_config_t), intent(inout) :: cfg
    integer :: k
    real(wp) :: r
    if (cfg%lmax < 1) call cfg_fail('model.lmax must be >= 1 (matrix dimension N = lmax+1 >= 2)')
    cfg%n = cfg%lmax + 1
    if (cfg%dt <= 0.0_wp) call cfg_fail('time.dt must be > 0')
    if (cfg%t_final <= 0.0_wp) call cfg_fail('time.t_final must be > 0')
    if (trim(cfg%ad_mode) == 'fixed') then
       r = cfg%t_final/cfg%dt
       cfg%n_steps = nint(r)
       if (cfg%n_steps < 1 .or. abs(r - real(cfg%n_steps, wp)) > 1.0e-8_wp*max(1.0_wp, r)) &
            call cfg_fail('time.t_final must be an integer multiple of time.dt (fixed-step integration)')
    else
       ! adaptive: time.dt is the INITIAL step; the number of steps is not known in advance (max_steps is a cap)
       cfg%n_steps = cfg%ad_max_steps
       if (cfg%ad_max_steps < 1) call cfg_fail('adaptive.max_steps must be >= 1')
       if (cfg%ad_dt_min <= 0.0_wp .or. cfg%ad_dt_max < cfg%ad_dt_min) call cfg_fail('adaptive: need 0 < dt_min <= dt_max')
       if (cfg%dt < cfg%ad_dt_min .or. cfg%dt > cfg%ad_dt_max) call cfg_fail('time.dt (initial step) must lie in [adaptive.dt_min, adaptive.dt_max]')
       if (trim(cfg%ad_mode) == 'error_control') then
          if (cfg%ad_tol_abs < 0.0_wp .or. cfg%ad_tol_rel < 0.0_wp .or. cfg%ad_tol_abs + cfg%ad_tol_rel <= 0.0_wp) &
               call cfg_fail('adaptive tolerances must be non-negative and not both zero')
          if (cfg%ad_safety <= 0.0_wp .or. cfg%ad_safety > 1.0_wp) call cfg_fail('adaptive.safety must be in (0,1]')
          if (cfg%ad_fac_min <= 0.0_wp .or. cfg%ad_fac_min >= 1.0_wp) call cfg_fail('adaptive.factor_min must be in (0,1)')
          if (cfg%ad_fac_max < 1.0_wp) call cfg_fail('adaptive.factor_max must be >= 1')
          if (cfg%ad_max_reject < 1) call cfg_fail('adaptive.max_rejections must be >= 1')
          if (cfg%ad_output_dt < 0.0_wp) call cfg_fail('adaptive.output_dt must be >= 0 (0 = output every k steps)')
          select case (trim(cfg%ad_norm))
          case ('frobenius', 'streamfunction')
          case default
             call cfg_fail('adaptive.error_norm must be "frobenius" or "streamfunction"')
          end select
          select case (trim(cfg%ad_on_solver_failure))
          case ('shrink', 'abort')
          case default
             call cfg_fail('adaptive.on_solver_failure must be "shrink" or "abort"')
          end select
          select case (trim(cfg%ad_controller))
          case ('integral', 'pi', 'pid', 'gustafsson', 'fixed_safety')
          case default
             call cfg_fail('adaptive.controller must be "integral", "pi", "pid", "gustafsson" or "fixed_safety"')
          end select
          select case (trim(cfg%ad_estimator))
          case ('double_step', 'embedded_euler', 'richardson', 'defect', 'spectral')
          case default
             call cfg_fail('adaptive.error_estimator must be "double_step", "embedded_euler", "richardson", "defect" or "spectral"')
          end select
       else   ! reversible_density
          if (cfg%ad_gain <= 0.0_wp) call cfg_fail('adaptive.gain must be > 0')
          select case (trim(cfg%ad_monitor))
          case ('stream_norm', 'rate')
          case default
             call cfg_fail('adaptive.monitor must be "stream_norm" or "rate"')
          end select
          if (trim(cfg%method) /= 'isospectral_midpoint') &
               call cfg_fail('adaptive.mode = "reversible_density" requires the symmetric integrator "isospectral_midpoint"')
       end if
    end if
    select case (trim(cfg%method))
    case ('isospectral_midpoint', 'rk4')
    case default
       call cfg_fail('integrator.method must be "isospectral_midpoint" or "rk4" (non-geometric reference)')
    end select
    if (cfg%nl_tol_abs < 0.0_wp .or. cfg%nl_tol_rel < 0.0_wp .or. cfg%nl_tol_abs + cfg%nl_tol_rel <= 0.0_wp) &
         call cfg_fail('nonlinear_solver tolerances must be non-negative and not both zero')
    if (cfg%nl_max_iter < 1) call cfg_fail('nonlinear_solver.max_iter must be >= 1')
    select case (trim(cfg%nl_on_failure))
    case ('abort', 'continue')
    case default
       call cfg_fail('nonlinear_solver.on_failure must be "abort" or "continue"')
    end select
    if (cfg%diag_every < 1) call cfg_fail('output.diagnostics_every must be >= 1')
    if (cfg%snapshot_every < 0 .or. cfg%fields_every < 0) call cfg_fail('output frequencies must be >= 0 (0 = only initial and final)')
    if (cfg%ntheta < 2 .or. cfg%nphi < 2) call cfg_fail('output.ntheta and output.nphi must be >= 2')
    select case (trim(cfg%fields_format))
    case ('hdf5', 'csv', 'both', 'none')
    case default
       call cfg_fail('output.fields_format must be "hdf5", "csv", "both" or "none"')
    end select
    if (size(cfg%casimir_powers) < 1) call cfg_fail('diagnostics.casimir_powers must not be empty')
    do k = 1, size(cfg%casimir_powers)
       if (cfg%casimir_powers(k) < 2) call cfg_fail('diagnostics.casimir_powers entries must be >= 2')
    end do
    if (cfg%rel_floor <= 0.0_wp) call cfg_fail('diagnostics.relative_floor must be > 0')
    select case (trim(cfg%ic_type))
    case ('single_mode')
       if (cfg%ic_l < 1 .or. cfg%ic_l > cfg%lmax .or. abs(cfg%ic_m) > cfg%ic_l) &
            call cfg_fail('single_mode needs 1 <= l <= lmax and |m| <= l')
    case ('smooth_modes')
       if (cfg%lcut < 1 .or. cfg%lcut > cfg%lmax) call cfg_fail('smooth_modes: need 1 <= lcut <= lmax')
       if (cfg%sigma <= 0.0_wp) call cfg_fail('smooth_modes: sigma must be > 0')
    case ('vortices')
       if (size(cfg%vlon) < 1 .or. size(cfg%vlat) /= size(cfg%vlon) .or. size(cfg%vgam) /= size(cfg%vlon) &
            .or. size(cfg%vkap) /= size(cfg%vlon)) call cfg_fail('vortices: the four vortex_* arrays must have equal, nonzero length')
       if (any(cfg%vkap <= 0.0_wp)) call cfg_fail('vortices: vortex_kappa must be > 0')
       if (any(abs(cfg%vlat) > 90.0_wp)) call cfg_fail('vortices: latitudes must lie in [-90,90] degrees')
    case ('random_spectrum')
       if (cfg%seed < 1) call cfg_fail('random_spectrum: seed must be >= 1')
       if (cfg%lmin < 1 .or. cfg%lcut < cfg%lmin .or. cfg%lcut > cfg%lmax) &
            call cfg_fail('random_spectrum: need 1 <= lmin <= lcut <= lmax')
    end select
    select case (trim(cfg%ic_type))
    case ('coefficients')
    case default
       if (cfg%amplitude <= 0.0_wp) call cfg_fail('initial_condition.amplitude (RMS vorticity) must be > 0')
    end select
  end subroutine config_validate

  !> Write the fully resolved configuration (plus provenance) as a TOML file.
  subroutine config_write_toml(cfg, filename, hdf5_enabled)
    type(sim_config_t), intent(in) :: cfg
    character(len=*), intent(in) :: filename
    logical, intent(in) :: hdf5_enabled
    integer :: u, k
    character(len=64) :: datestr
    integer :: v(8)
    open(newunit=u, file=filename, status='replace', action='write')
    call date_and_time(values=v)
    write(datestr,'(i4.4,a,i2.2,a,i2.2,a,i2.2,a,i2.2,a,i2.2)') v(1),'-',v(2),'-',v(3),' ',v(5),':',v(6),':',v(7)
    write(u,'(a)') '# Fully resolved configuration of this run (generated by zeitlin).'
    write(u,'(a)') '# It can be fed back to the code to reproduce the run.'
    write(u,'(a)') ''
    write(u,'(a)') '[model]'
    write(u,'(a,i0,a)') 'lmax = ', cfg%lmax, '              # truncation: resolved harmonics l <= lmax'
    write(u,'(a,i0,a)') '# matrix_dimension_N = ', cfg%n, '   (N = lmax + 1 = 2j + 1, spin j = lmax/2)'
    write(u,'(a)') ''
    write(u,'(a)') '[initial_condition]'
    write(u,'(a)') 'type = "'//trim(cfg%ic_type)//'"'
    select case (trim(cfg%ic_type))
    case ('single_mode')
       write(u,'(a,es24.16)') 'amplitude = ', cfg%amplitude
       write(u,'(a,i0)') 'l = ', cfg%ic_l
       write(u,'(a,i0)') 'm = ', cfg%ic_m
    case ('smooth_modes')
       write(u,'(a,es24.16)') 'amplitude = ', cfg%amplitude
       write(u,'(a,i0)') 'lcut = ', cfg%lcut
       write(u,'(a,es24.16)') 'sigma = ', cfg%sigma
    case ('vortices')
       write(u,'(a,es24.16)') 'amplitude = ', cfg%amplitude
       write(u,'(a)') 'vortex_lon_deg = '//arr(cfg%vlon)
       write(u,'(a)') 'vortex_lat_deg = '//arr(cfg%vlat)
       write(u,'(a)') 'vortex_circulation = '//arr(cfg%vgam)
       write(u,'(a)') 'vortex_kappa = '//arr(cfg%vkap)
    case ('random_spectrum')
       write(u,'(a,es24.16)') 'amplitude = ', cfg%amplitude
       write(u,'(a,i0)') 'seed = ', cfg%seed
       write(u,'(a,es24.16)') 'slope = ', cfg%slope
       write(u,'(a,i0)') 'lmin = ', cfg%lmin
       write(u,'(a,i0)') 'lcut = ', cfg%lcut
    case ('coefficients')
       write(u,'(a)') 'file = "'//trim(cfg%coeff_file)//'"'
    end select
    write(u,'(a)') ''
    write(u,'(a)') '[time]'
    write(u,'(a,es24.16)') 'dt = ', cfg%dt
    write(u,'(a,es24.16)') 't_final = ', cfg%t_final
    if (trim(cfg%ad_mode) == 'fixed') then
       write(u,'(a,i0,a)') '# n_steps = ', cfg%n_steps, '   (fixed step)'
    else
       write(u,'(a)') '# dt above is the INITIAL step (adaptive run)'
    end if
    write(u,'(a)') ''
    write(u,'(a)') '[adaptive]'
    write(u,'(a)') 'mode = "'//trim(cfg%ad_mode)//'"'
    select case (trim(cfg%ad_mode))
    case ('error_control')
       write(u,'(a,es24.16)') 'tol_abs = ', cfg%ad_tol_abs
       write(u,'(a,es24.16)') 'tol_rel = ', cfg%ad_tol_rel
       write(u,'(a)') 'error_norm = "'//trim(cfg%ad_norm)//'"'
       write(u,'(a,es24.16)') 'safety = ', cfg%ad_safety
       write(u,'(a,es24.16)') 'factor_min = ', cfg%ad_fac_min
       write(u,'(a,es24.16)') 'factor_max = ', cfg%ad_fac_max
       write(u,'(a,es24.16)') 'dt_min = ', cfg%ad_dt_min
       write(u,'(a,es24.16)') 'dt_max = ', cfg%ad_dt_max
       write(u,'(a,i0)') 'max_steps = ', cfg%ad_max_steps
       write(u,'(a,i0)') 'max_rejections = ', cfg%ad_max_reject
       write(u,'(a)') 'on_solver_failure = "'//trim(cfg%ad_on_solver_failure)//'"'
       write(u,'(a,es24.16)') 'output_dt = ', cfg%ad_output_dt
       write(u,'(a)') 'controller = "'//trim(cfg%ad_controller)//'"'
       write(u,'(a)') 'error_estimator = "'//trim(cfg%ad_estimator)//'"'
    case ('reversible_density')
       write(u,'(a,es24.16)') 'gain = ', cfg%ad_gain
       write(u,'(a)') 'monitor = "'//trim(cfg%ad_monitor)//'"'
       write(u,'(a,es24.16)') 'dt_min = ', cfg%ad_dt_min
       write(u,'(a,es24.16)') 'dt_max = ', cfg%ad_dt_max
       write(u,'(a,i0)') 'max_steps = ', cfg%ad_max_steps
    end select
    write(u,'(a)') ''
    write(u,'(a)') '[integrator]'
    write(u,'(a)') 'method = "'//trim(cfg%method)//'"'
    write(u,'(a)') ''
    write(u,'(a)') '[nonlinear_solver]'
    write(u,'(a,es24.16)') 'tol_abs = ', cfg%nl_tol_abs
    write(u,'(a,es24.16)') 'tol_rel = ', cfg%nl_tol_rel
    write(u,'(a,i0)') 'max_iter = ', cfg%nl_max_iter
    write(u,'(a)') 'on_failure = "'//trim(cfg%nl_on_failure)//'"'
    write(u,'(a,a)') 'euler_predictor = ', merge('true ', 'false', cfg%nl_predictor)
    write(u,'(a)') ''
    write(u,'(a)') '[output]'
    write(u,'(a)') 'directory = "'//trim(cfg%out_dir)//'"'
    write(u,'(a,i0)') 'diagnostics_every = ', cfg%diag_every
    write(u,'(a,i0)') 'snapshot_every = ', cfg%snapshot_every
    write(u,'(a,i0)') 'fields_every = ', cfg%fields_every
    write(u,'(a,i0)') 'ntheta = ', cfg%ntheta
    write(u,'(a,i0)') 'nphi = ', cfg%nphi
    write(u,'(a)') 'fields_format = "'//trim(cfg%fields_format)//'"'
    write(u,'(a)') ''
    write(u,'(a)') '[diagnostics]'
    write(u,'(a)',advance='no') 'casimir_powers = ['
    do k = 1, size(cfg%casimir_powers)
       if (k > 1) write(u,'(a)',advance='no') ', '
       write(u,'(i0)',advance='no') cfg%casimir_powers(k)
    end do
    write(u,'(a)') ']'
    write(u,'(a,es24.16)') 'relative_floor = ', cfg%rel_floor
    write(u,'(a)') ''
    write(u,'(a)') '# ---- provenance (informational; ignored on input) ----'
    write(u,'(a)') '# generated        = '//trim(datestr)
    write(u,'(a)') '# source_config    = '//trim(cfg%config_path)
    write(u,'(a,i0,a,i0,a)') '# real kind        = ', wp, ' (IEEE binary, ', digits(1.0_wp), ' significant bits)'
    write(u,'(a)') '# compiler         = '//trim(compiler_version())
    write(u,'(a)') '# compiler options = '//trim(compiler_options())
    write(u,'(a,a)') '# hdf5 output      = ', merge('true ', 'false', hdf5_enabled)
    write(u,'(a)') '# basis convention : T_lm Condon-Shortley, (4pi/N)Tr(T_lm^dag T_l''m'') = delta; see docs/CONVENTIONS.md'
    close(u)
  contains
    function arr(x) result(s)
      real(wp), intent(in) :: x(:)
      character(len=LVAL) :: s
      integer :: i
      character(len=32) :: tmp
      s = '['
      do i = 1, size(x)
         write(tmp,'(es23.15)') x(i)
         if (i > 1) s = trim(s)//', '
         s = trim(s)//trim(adjustl(tmp))
      end do
      s = trim(s)//']'
    end function arr
  end subroutine config_write_toml
end module configuration
