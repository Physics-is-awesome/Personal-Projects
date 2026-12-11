!> Initial conditions.  Every initial condition is first defined as a set of spherical-
!> harmonic coefficients  omega_lm  of the vorticity  omega = sum_{l>=1} sum_m omega_lm Y_lm
!> (real field: omega_{l,-m} = (-1)^m conj(omega_lm); the l = 0 mean is zero), truncated at
!> l <= lmax.  The matrix is then  Omega = sum omega_lm T_lm,  W = i Omega.
!>
!> NORMALISATION.  For the built-in conditions the coefficients are rescaled so that the
!> RMS vorticity  sqrt( (1/4pi) int omega^2 dA ) = sqrt( sum_lm |omega_lm|^2 / 4pi )  equals the
!> configured `amplitude` (units 1/time).  With amplitude ~ 1 the eddy-turnover time is O(1).
!> For `coefficients` the file values are used verbatim (no rescaling).
!>
!> DEFINITIONS
!>  single_mode     : omega ~ Y_lm (m=0) or sqrt(2) Re Y_lm (m>0; m<0 uses |m|), then RMS-normalised.
!>  smooth_modes    : omega_lm = exp(-l^2/(2 sigma^2)) * exp(i phi_lm), l = 1..lcut, m = 0..l,
!>                    deterministic phases phi_lm = 2 pi frac(g * (l(l+1)/2 + m)), g = (sqrt5-1)/2
!>                    (m = 0 uses cos(phi) to keep omega_l0 real).  RMS-normalised.
!>  vortices        : sum_k Gamma_k K_kappa_k(angle to x_k), the von-Mises-Fisher-type kernel
!>                    K_kappa(gamma) = kappa exp(kappa (cos gamma - 1)) / (2 pi (1 - exp(-2 kappa)))
!>                    (unit integral over the sphere), mean removed (l = 0 dropped), truncated at
!>                    lmax, RMS-normalised.  Gaussian-like of angular width ~ 1/sqrt(kappa).
!>                    Spherical-harmonic coefficients from the addition theorem:
!>                    omega_lm = Gamma f_l (4pi/(2l+1)) conj(Y_lm(x_k)),  f_l = (2l+1)/2 int K P_l du.
!>  random_spectrum : Gaussian random coefficients with shell enstrophy sum_m |omega_lm|^2 ~ l^-slope,
!>                    lmin <= l <= lcut; deterministic generator (Park-Miller, seed in config).
!>  coefficients    : text file, one line per mode "l m Re Im" with m >= 0 ('#' comments); m<0 follows
!>                    from reality; the line l = 0 is rejected.
module initial_conditions
  use precision
  use constants
  use lie_algebra
  use configuration
  use spherical_harmonics
  use zeitlin_basis
  use zeitlin_model
  implicit none
  private
  public :: ic_build_matrix, ic_build_matrix_truncated, ic_coefficients, rng_t, rng_init, rng_uniform, rng_gauss, coeffs_rms

  !> Minimal portable generator (Park-Miller "minimal standard", integer arithmetic only),
  !> so that the same seed gives the same sequence with any compiler.
  type :: rng_t
     integer(i8) :: state = 1_i8
  end type rng_t

contains

  subroutine rng_init(r, seed)
    type(rng_t), intent(out) :: r
    integer, intent(in) :: seed
    r%state = mod(int(seed, i8), 2147483646_i8) + 1_i8
    ! warm up
    block
      real(wp) :: dummy
      integer :: k
      do k = 1, 10
         dummy = rng_uniform(r)
      end do
    end block
  end subroutine rng_init

  !> Uniform deviate in (0,1).
  function rng_uniform(r) result(u)
    type(rng_t), intent(inout) :: r
    real(wp) :: u
    r%state = mod(48271_i8*r%state, 2147483647_i8)
    u = real(r%state, wp)/2147483647.0_wp
  end function rng_uniform

  function rng_gauss(r) result(g)
    type(rng_t), intent(inout) :: r
    real(wp) :: g, u1, u2
    u1 = rng_uniform(r); u2 = rng_uniform(r)
    g = sqrt(-2.0_wp*log(u1))*cos(two_pi*u2)
  end function rng_gauss

  pure function coeffs_rms(wlm) result(r)
    complex(wp), intent(in) :: wlm(:,:)
    real(wp) :: r
    r = sqrt(sum(abs(wlm)**2)/four_pi)
  end function coeffs_rms

  !> Enforce reality omega_{l,-m} = (-1)^m conj(omega_lm) from the m >= 0 half.
  subroutine impose_reality(wlm, lmax)
    integer, intent(in) :: lmax
    complex(wp), intent(inout) :: wlm(0:,-lmax:)
    integer :: l, m
    real(wp) :: sg
    do l = 0, lmax
       wlm(l,0) = cmplx(real(wlm(l,0), wp), 0.0_wp, wp)
       do m = 1, l
          sg = 1.0_wp; if (mod(m,2) == 1) sg = -1.0_wp
          wlm(l,-m) = sg*conjg(wlm(l,m))
       end do
    end do
  end subroutine impose_reality

  subroutine rescale_rms(wlm, lmax, target)
    integer, intent(in) :: lmax
    complex(wp), intent(inout) :: wlm(0:,-lmax:)
    real(wp), intent(in) :: target
    real(wp) :: r
    r = coeffs_rms(wlm)
    if (r <= tiny(1.0_wp)) call cfg_fail('initial condition has zero vorticity after truncation; cannot normalise')
    wlm = wlm*(target/r)
  end subroutine rescale_rms

  !> Spherical-harmonic coefficients (0:lmax, -lmax:lmax) of the configured initial vorticity.
  subroutine ic_coefficients(cfg, wlm)
    type(sim_config_t), intent(in) :: cfg
    complex(wp), intent(out) :: wlm(0:,-cfg%lmax:)
    integer :: l, m
    wlm = czero
    select case (trim(cfg%ic_type))
    case ('single_mode')
       m = abs(cfg%ic_m)
       l = cfg%ic_l
       if (m == 0) then
          wlm(l,0) = cone
       else
          wlm(l,m) = cmplx(1.0_wp/sqrt(2.0_wp), 0.0_wp, wp)       ! with reality => omega ~ sqrt(2) Re Y_lm
          call impose_reality(wlm, cfg%lmax)
       end if
       call rescale_rms(wlm, cfg%lmax, cfg%amplitude)
    case ('smooth_modes')
       call smooth_modes(cfg, wlm)
       call impose_reality(wlm, cfg%lmax)
       call rescale_rms(wlm, cfg%lmax, cfg%amplitude)
    case ('vortices')
       call vortices(cfg, wlm)
       call impose_reality(wlm, cfg%lmax)
       call rescale_rms(wlm, cfg%lmax, cfg%amplitude)
    case ('random_spectrum')
       call random_spectrum(cfg, wlm)
       call impose_reality(wlm, cfg%lmax)
       call rescale_rms(wlm, cfg%lmax, cfg%amplitude)
    case ('coefficients')
       call read_coefficients(cfg, wlm)
       call impose_reality(wlm, cfg%lmax)
    case default
       call cfg_fail('unknown initial condition: '//trim(cfg%ic_type))
    end select
    if (abs(wlm(0,0)) > 0.0_wp) call cfg_fail('internal error: l=0 coefficient must vanish')
  end subroutine ic_coefficients

  subroutine smooth_modes(cfg, wlm)
    type(sim_config_t), intent(in) :: cfg
    complex(wp), intent(inout) :: wlm(0:,-cfg%lmax:)
    real(wp), parameter :: g = 0.6180339887498949_wp
    integer :: l, m
    real(wp) :: amp, phi
    do l = 1, cfg%lcut
       amp = exp(-real(l,wp)**2/(2.0_wp*cfg%sigma**2))
       do m = 0, l
          phi = two_pi*(g*real(l*(l+1)/2 + m, wp) - floor(g*real(l*(l+1)/2 + m, wp)))
          if (m == 0) then
             wlm(l,0) = cmplx(amp*cos(phi), 0.0_wp, wp)
          else
             wlm(l,m) = amp*cmplx(cos(phi), sin(phi), wp)
          end if
       end do
    end do
  end subroutine smooth_modes

  subroutine vortices(cfg, wlm)
    type(sim_config_t), intent(in) :: cfg
    complex(wp), intent(inout) :: wlm(0:,-cfg%lmax:)
    integer :: nq, q, k, l, m
    real(wp), allocatable :: x(:), w(:), fl(:)
    real(wp) :: kap, th, lam, norm, p(0:cfg%lmax,0:cfg%lmax), dp(0:cfg%lmax,0:cfg%lmax)
    real(wp), allocatable :: pl(:)
    nq = max(400, 4*cfg%lmax)
    allocate(x(nq), w(nq), fl(0:cfg%lmax), pl(0:cfg%lmax))
    call gauss_legendre(nq, x, w)
    do k = 1, size(cfg%vlon)
       kap = cfg%vkap(k)
       ! f_l = (2l+1)/2 * int_{-1}^{1} K(u) P_l(u) du with unit-integral kernel K
       fl = 0.0_wp
       norm = 0.0_wp
       do q = 1, nq
          call legendre_poly(cfg%lmax, x(q), pl)
          fl = fl + w(q)*kap*exp(kap*(x(q)-1.0_wp))/(two_pi*(1.0_wp-exp(-2.0_wp*kap)))*pl
          norm = norm + w(q)*kap*exp(kap*(x(q)-1.0_wp))/(two_pi*(1.0_wp-exp(-2.0_wp*kap)))
       end do
       if (abs(norm*two_pi - 1.0_wp) > 1.0e-9_wp) &
            call cfg_fail('vortex kernel is not resolved by the quadrature (kappa too large?)')
       do l = 0, cfg%lmax
          fl(l) = 0.5_wp*real(2*l+1, wp)*fl(l)
       end do
       th = (90.0_wp - cfg%vlat(k))*pi/180.0_wp
       lam = cfg%vlon(k)*pi/180.0_wp
       call legendre_normalized(cfg%lmax, th, p, dp)
       do l = 1, cfg%lmax
          do m = 0, l
             wlm(l,m) = wlm(l,m) + cfg%vgam(k)*fl(l)*four_pi/real(2*l+1,wp)*p(l,m)*exp(-ci*real(m,wp)*lam)
          end do
       end do
    end do
  end subroutine vortices

  !> P_l(x), l = 0..lmax by the three-term recurrence.
  subroutine legendre_poly(lmax, x, pl)
    integer, intent(in) :: lmax
    real(wp), intent(in) :: x
    real(wp), intent(out) :: pl(0:lmax)
    integer :: l
    pl(0) = 1.0_wp
    if (lmax >= 1) pl(1) = x
    do l = 2, lmax
       pl(l) = ((2.0_wp*real(l,wp)-1.0_wp)*x*pl(l-1) - (real(l,wp)-1.0_wp)*pl(l-2))/real(l,wp)
    end do
  end subroutine legendre_poly

  subroutine random_spectrum(cfg, wlm)
    type(sim_config_t), intent(in) :: cfg
    complex(wp), intent(inout) :: wlm(0:,-cfg%lmax:)
    type(rng_t) :: r
    integer :: l, m
    real(wp) :: sig
    call rng_init(r, cfg%seed)
    do l = cfg%lmin, cfg%lcut
       ! shell enstrophy sum_m |w_lm|^2 = l^-slope  (in expectation): per-real-dof variance
       sig = sqrt(real(l,wp)**(-cfg%slope)/real(2*l+1,wp))
       wlm(l,0) = cmplx(sig*rng_gauss(r), 0.0_wp, wp)
       do m = 1, l
          wlm(l,m) = sig*cmplx(rng_gauss(r), rng_gauss(r), wp)/sqrt(2.0_wp)
       end do
    end do
  end subroutine random_spectrum

  subroutine read_coefficients(cfg, wlm)
    type(sim_config_t), intent(in) :: cfg
    complex(wp), intent(inout) :: wlm(0:,-cfg%lmax:)
    integer :: u, ios, l, m, nread
    real(wp) :: re, im
    character(len=512) :: line
    open(newunit=u, file=trim(cfg%coeff_file), status='old', action='read', iostat=ios)
    if (ios /= 0) call cfg_fail('cannot open coefficient file: '//trim(cfg%coeff_file))
    nread = 0
    do
       read(u,'(a)',iostat=ios) line
       if (ios /= 0) exit
       line = adjustl(line)
       if (len_trim(line) == 0 .or. line(1:1) == '#') cycle
       read(line,*,iostat=ios) l, m, re, im
       if (ios /= 0) call cfg_fail('malformed line in coefficient file (need: l m Re Im): '//trim(line))
       if (l < 1 .or. l > cfg%lmax .or. m < 0 .or. m > l) &
            call cfg_fail('coefficient file: (l,m) out of range 1<=l<=lmax, 0<=m<=l: '//trim(line))
       if (m == 0 .and. abs(im) > 0.0_wp) call cfg_fail('coefficient file: m = 0 coefficients must be real: '//trim(line))
       wlm(l,m) = cmplx(re, im, wp)
       nread = nread + 1
    end do
    close(u)
    if (nread == 0) call cfg_fail('coefficient file contains no modes: '//trim(cfg%coeff_file))
  end subroutine read_coefficients

  !> W = i * sum omega_lm T_lm   for the configured initial condition.
  subroutine ic_build_matrix(cfg, model, w)
    type(sim_config_t), intent(in) :: cfg
    type(zeitlin_model_t), intent(in) :: model
    complex(wp), intent(out) :: w(:,:)
    complex(wp), allocatable :: wlm(:,:), om(:,:)
    allocate(wlm(0:cfg%lmax, -cfg%lmax:cfg%lmax), om(model%n, model%n))
    call ic_coefficients(cfg, wlm)
    call basis_coeffs_to_matrix(model%basis, wlm, om)
    om = 0.5_wp*(om + conjg(transpose(om)))                   ! remove round-off asymmetry
    call skew_from_hermitian(om, w)
    call su_project(w)
  end subroutine ic_build_matrix

  !> Build the initial matrix for a model with SMALLER truncation than cfg%lmax by truncating the
  !> coefficients of the configured (reference-resolution) initial condition.  Used by the spatial
  !> convergence study so that all resolutions share the identical continuous initial vorticity
  !> (re-normalising at every truncation would change the amplitude and fake a spatial error).
  subroutine ic_build_matrix_truncated(cfg, model, w)
    type(sim_config_t), intent(in) :: cfg
    type(zeitlin_model_t), intent(in) :: model
    complex(wp), intent(out) :: w(:,:)
    complex(wp), allocatable :: wref(:,:), wlm(:,:), om(:,:)
    integer :: l, m
    if (model%lmax > cfg%lmax) call cfg_fail('ic_build_matrix_truncated: model resolution exceeds the reference configuration')
    allocate(wref(0:cfg%lmax, -cfg%lmax:cfg%lmax), wlm(0:model%lmax, -model%lmax:model%lmax), om(model%n, model%n))
    call ic_coefficients(cfg, wref)
    wlm = czero
    do l = 0, model%lmax
       do m = -l, l
          wlm(l,m) = wref(l,m)
       end do
    end do
    call basis_coeffs_to_matrix(model%basis, wlm, om)
    om = 0.5_wp*(om + conjg(transpose(om)))
    call skew_from_hermitian(om, w)
    call su_project(w)
  end subroutine ic_build_matrix_truncated
end module initial_conditions
