! Smoke test: moving-puncture horizon finder reports invariants for spin 0/0.5/0.7.
program test_puncture_horizon
  use kinds_mod, only: dp
  use params_mod
  use grid_mod, only: xg, zg, setup_grid
  use vars_mod, only: alloc_state, IALPHA, IPHI, IK, ICONFMET, IATILDE
  use initial_data_mod, only: set_puncture_id, compute_conformal_connections, &
                              fill_conformal_connection_boundary
  use excision_mod, only: extrapolate_excised, set_excision_background, &
                          excision_reset_geometry
  use deriv_stencils_mod, only: init_deriv_stencils
  use timestep_mod, only: rk4_step
  use horizon_mod, only: horizon_t, horizon_init_grid, horizon_init, &
                         horizon_adm_from_state, find_horizon, &
                         horizon_set_excision
  implicit none

  call run_case(0.0_dp, 96, 192, 0.99_dp, 1.01_dp, -0.01_dp, 0.01_dp)
  call run_case(0.5_dp, 96, 192, 0.90_dp, 1.15_dp, 0.35_dp, 0.65_dp)
  ! a=0.7 needs finer grid so the horizon (r~0.5M isotropic) is well resolved.
  call run_case(0.7_dp, 128, 256, 0.95_dp, 1.25_dp, 0.50_dp, 0.85_dp)
  print '(A)', 'PASS: test_puncture_horizon'

contains

  subroutine run_case(spin, nx_in, nz_in, mirr_lo, mirr_hi, j_lo, j_hi)
    real(dp), intent(in) :: spin, mirr_lo, mirr_hi, j_lo, j_hi
    integer, intent(in) :: nx_in, nz_in
    real(dp), allocatable :: u(:,:,:)
    type(horizon_t) :: hz
    real(dp) :: dt, t, r_h
    integer :: n, ierr

    call init_params('parameter_files/vacuum_kerr.par')
    initial_data_mode = 2
    bh_mass = 1.0_dp
    bh_spin = spin
    slicing_mode = 0
    gamma_driver_mode = 4
    puncture_lapse_mode = 0
    Nx = nx_in; Nz = nz_in
    xmax = 12.0_dp; zmax = 12.0_dp
    dx = xmax / real(Nx - 1, dp)
    dz = 2.0_dp * zmax / real(Nz - 1, dp)
    dy = dx
    ko_eps = 0.2_dp
    gauge_eta = 2.0_dp
    cfl = 0.005_dp

    if (allocated(xg)) deallocate(xg)
    if (allocated(zg)) deallocate(zg)
    call excision_reset_geometry()
    call setup_grid()
    call alloc_state(u, Nx, Nz)

    call set_puncture_id(u)
    call compute_conformal_connections(u)
    call fill_conformal_connection_boundary(u)
    call set_excision_background(u)
    call init_deriv_stencils()
    call extrapolate_excised(u)

    r_h = 0.5_dp * bh_mass
    call horizon_init_grid(xg(1), zg(1), dx, dz, Nx, Nz, .false.)
    call horizon_set_excision(0.0_dp, bh_spin)
    call horizon_init(hz, 8, 0.0_dp, .true.)

    dt = cfl * min(dx, dz) / sqrt(2.0_dp)
    t = 0.0_dp
    do n = 1, 10
      call rk4_step(u, dt, n)
      call extrapolate_excised(u)
      t = t + dt
    end do

    call horizon_adm_from_state(u, IPHI, IK, ICONFMET, IATILDE, 1, 1)
    call find_horizon(hz, r_h, ierr)
    if (ierr /= 0) then
      print '(A,F5.2,A,I0)', 'spin=', spin, ' horizon ierr=', ierr
      error stop 'test_puncture_horizon: horizon not found'
    end if
    print '(A,F5.2,A,F9.6,A,F9.6,A,F9.6)', 'puncture horizon spin=', spin, &
      ' M_irr=', hz%m_irr, ' J=', hz%j_spin, ' M_H=', hz%m_h
    if (hz%m_irr < mirr_lo .or. hz%m_irr > mirr_hi) &
      error stop 'test_puncture_horizon: M_irr out of range'
    if (hz%j_spin < j_lo .or. hz%j_spin > j_hi) &
      error stop 'test_puncture_horizon: J out of range'
    if (any(u(:,:,IALPHA) /= u(:,:,IALPHA))) &
      error stop 'test_puncture_horizon: NaN in alpha'

    deallocate(u)
  end subroutine run_case

end program test_puncture_horizon
