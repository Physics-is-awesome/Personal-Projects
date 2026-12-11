!> Regression tests: configuration parsing, the five initial conditions, and a full simulation.
!> The full-simulation values are SELF-GENERATED baselines (recorded from a verified build of this code;
!> they detect unintended changes, they are not independent validation -- see test_integrator and
!> zeitlin_verify for validation against exact solutions and the continuum).
!> Run from the project root (uses config/sample.toml).
program test_regression
  use precision
  use constants
  use lie_algebra
  use matrix_operations
  use zeitlin_model
  use configuration
  use initial_conditions
  use field_reconstruction
  use hamiltonian
  use casimirs
  use simulation
  use test_utils
  implicit none
  logical, parameter :: print_baseline = .false.     ! set .true. to regenerate the baseline numbers

  call test_header('configuration: parse config/sample.toml')
  call t_config()
  call test_header('configuration: write -> read round trip')
  call t_roundtrip()
  call test_header('initial conditions: RMS normalisation, reality, tracelessness, determinism')
  call t_initial_conditions(24)
  call test_header('initial condition from coefficient file is used verbatim')
  call t_coefficients(16)
  call test_header('full simulation baseline (self-generated regression values)')
  call t_full_simulation()
  call test_summary('test_regression')

contains

  subroutine t_config()
    type(sim_config_t) :: c
    call config_load(c, 'config/sample.toml')
    call check_true('lmax = 31, N = 32', c%lmax == 31 .and. c%n == 32)
    call check_true('IC type vortices with 4 vortices', trim(c%ic_type) == 'vortices' .and. size(c%vlon) == 4)
    call check_close('dt', c%dt, 0.01_wp, 1.0e-15_wp)
    call check_true('n_steps = t_final/dt = 500', c%n_steps == 500)
    call check_true('method', trim(c%method) == 'isospectral_midpoint')
    call check_true('Casimir powers 2,3,4,6', size(c%casimir_powers) == 4 .and. all(c%casimir_powers == [2,3,4,6]))
    call check_close('nonlinear tolerance', c%nl_tol_abs, 1.0e-13_wp, 1.0e-25_wp)
  end subroutine t_config

  subroutine t_roundtrip()
    type(sim_config_t) :: a, b
    call config_load(a, 'config/sample.toml')
    call config_write_toml(a, 'build/roundtrip.toml', .false.)
    call config_load(b, 'build/roundtrip.toml')
    call check_true('integers/strings preserved', a%lmax == b%lmax .and. a%n_steps == b%n_steps .and. &
         trim(a%ic_type) == trim(b%ic_type) .and. trim(a%method) == trim(b%method) .and. a%nl_max_iter == b%nl_max_iter)
    call check_small('reals preserved bit-for-bit (|a-b|)', abs(a%dt-b%dt) + abs(a%t_final-b%t_final) + abs(a%amplitude-b%amplitude) &
         + maxval(abs(a%vlon-b%vlon)) + maxval(abs(a%vkap-b%vkap)) + abs(a%nl_tol_abs-b%nl_tol_abs), 1.0e-14_wp)
  end subroutine t_roundtrip

  subroutine base_cfg(c, n)
    type(sim_config_t), intent(out) :: c
    integer, intent(in) :: n
    call config_load(c, 'config/sample.toml')
    c%lmax = n - 1; c%n = n
  end subroutine base_cfg

  subroutine t_initial_conditions(n)
    integer, intent(in) :: n
    type(sim_config_t) :: c, c2
    type(zeitlin_model_t) :: model
    complex(wp), allocatable :: w(:,:), w2(:,:), om(:,:)
    real(wp) :: c2val
    integer :: k
    character(len=32) :: names(4)
    names = [character(len=32) :: 'single_mode', 'smooth_modes', 'vortices', 'random_spectrum']
    allocate(w(n,n), w2(n,n), om(n,n))
    do k = 1, 4
       call base_cfg(c, n)
       c%ic_type = names(k); c%amplitude = 1.7_wp
       c%ic_l = 3; c%ic_m = 2; c%lcut = 6; c%sigma = 2.0_wp
       c%seed = 12345; c%slope = 3.0_wp; c%lmin = 1
       call model_init(model, n)
       call ic_build_matrix(c, model, w)
       call hermitian_from_skew(w, om)
       ! C_2 = Tr(Omega^2) = N * omega_rms^2  (docs/CONVENTIONS.md, section 4)
       c2val = sum(abs(om)**2)                 ! Tr(Omega^2) = Tr(Omega Omega^dagger) = sum |Omega_ij|^2
       call check_close(trim(names(k))//': RMS vorticity = amplitude', sqrt(c2val/real(n,wp)), 1.7_wp, 1.0e-12_wp)
       call check_small(trim(names(k))//': |Tr W|', trace_error(w), 1.0e-13_wp)
       call check_small(trim(names(k))//': skew-Hermitian error', skew_hermitian_error(w), 1.0e-13_wp)
    end do
    ! determinism of the random IC
    call base_cfg(c, n); c%ic_type = 'random_spectrum'; c%amplitude = 1.0_wp
    c%seed = 7; c%slope = 3.0_wp; c%lmin = 1; c%lcut = n - 1
    call model_init(model, n)
    c2 = c
    call ic_build_matrix(c, model, w); call ic_build_matrix(c2, model, w2)
    call check_small('random IC: same seed -> identical matrix (bitwise)', maxval(abs(w - w2)), 0.0_wp)
    c2%seed = 8
    call ic_build_matrix(c2, model, w2)
    call check_true('random IC: different seed -> different matrix', maxval(abs(w - w2)) > 1.0e-3_wp)
  end subroutine t_initial_conditions

  subroutine t_coefficients(n)
    integer, intent(in) :: n
    type(sim_config_t) :: c
    type(zeitlin_model_t) :: model
    complex(wp), allocatable :: w(:,:), wlm(:,:)
    integer :: u
    open(newunit=u, file='build/tmp_coeffs.txt', status='replace', action='write')
    write(u,'(a)') '# l m Re Im'
    write(u,'(a)') '2 1 0.30 -0.20'
    write(u,'(a)') '4 0 0.55 0.0'
    write(u,'(a)') '3 3 -0.10 0.25'
    close(u)
    call base_cfg(c, n)
    c%ic_type = 'coefficients'; c%coeff_file = 'build/tmp_coeffs.txt'
    call model_init(model, n)
    allocate(w(n,n), wlm(0:n-1,-(n-1):n-1))
    call ic_build_matrix(c, model, w)
    call matrix_to_coeffs(model, w, wlm)
    call check_small('(2,1) recovered', abs(wlm(2,1) - cmplx(0.30_wp,-0.20_wp,wp)), 1.0e-13_wp)
    call check_small('(4,0) recovered', abs(wlm(4,0) - cmplx(0.55_wp,0.0_wp,wp)), 1.0e-13_wp)
    call check_small('(3,3) recovered', abs(wlm(3,3) - cmplx(-0.10_wp,0.25_wp,wp)), 1.0e-13_wp)
    call check_small('(2,-1) = -conj(2,1)  (reality)', abs(wlm(2,-1) + conjg(wlm(2,1))), 1.0e-13_wp)
    call check_small('unset mode (5,2) stays zero', abs(wlm(5,2)), 1.0e-13_wp)
  end subroutine t_coefficients

  subroutine t_full_simulation()
    type(sim_config_t) :: c
    type(sim_result_t) :: res
    ! Baseline numbers from a verified build (gfortran, -O2, reference BLAS/LAPACK).
    ! Tolerances allow for different BLAS/LAPACK summation order, not for algorithmic changes.
    real(wp), parameter :: h_base = 1.4135394690233820_wp, chk_base = 486.24664767774260_wp
    real(wp) :: chk
    integer :: i, j
    call config_load(c, 'config/sample.toml')
    c%lmax = 15; c%n = 16
    c%dt = 0.02_wp; c%t_final = 1.0_wp; c%n_steps = 50
    c%diag_every = 5
    call run_simulation(c, res, .false., .false.)
    chk = 0.0_wp
    call check_true('simulation completed, no aborts', .not. res%aborted)
    call check_true('50 steps done, nonlinear solver always converged', res%steps_done == 50 .and. res%nl_failures == 0)
    call check_small('eigenvalue error (exact invariant)', res%max_eig_rel_err, 1.0e-12_wp)
    call check_small('Casimir errors (exact invariants)', maxval(res%max_cas_rel_err), 1.0e-11_wp)
    call check_small('Hamiltonian error (bounded, not exact)', res%max_h_rel_err, 1.0e-3_wp)
    ! position-weighted checksum: sensitive to the dynamics (C_2 and ||W||_F are conserved, hence uninformative)
    do j = 1, size(res%w, 2)
       do i = 1, size(res%w, 1)
          chk = chk + real(i + 3*j, wp)*abs(res%w(i,j))**2
       end do
    end do
    if (print_baseline) then
       write(*,'(a,2(es24.16))') 'BASELINE h, chk = ', res%final%h, chk
    else
       call check_close('final Hamiltonian vs baseline', res%final%h, h_base, 1.0e-9_wp*abs(h_base))
       call check_close('final weighted checksum vs baseline', chk, chk_base, 1.0e-9_wp*abs(chk_base))
    end if
  end subroutine t_full_simulation
end program test_regression
