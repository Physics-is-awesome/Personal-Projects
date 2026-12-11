! Smoke/stability test for moving-puncture Schwarzschild/Bowen-York data.
! Runs a short evolution and fails on NaN or non-finite constraints.
program test_puncture_stability
  use kinds_mod, only: dp
  use params_mod
  use grid_mod, only: xg, zg, setup_grid
  use vars_mod, only: NVARS, alloc_state, IALPHA
  use initial_data_mod, only: set_puncture_id, compute_conformal_connections, &
                              fill_conformal_connection_boundary
  use excision_mod, only: extrapolate_excised, set_excision_background
  use deriv_stencils_mod, only: init_deriv_stencils
  use constraints_mod, only: hamiltonian_constraint, momentum_constraint
  use timestep_mod, only: rk4_step
  implicit none

  real(dp), allocatable :: u(:,:,:), H(:,:), M(:,:,:)
  real(dp) :: dt, t, Hmax, Hrms, Mmax, r
  integer :: i, k, n, nsteps_run, imin, imax, kmin, kmax, npts
  logical :: bad

  call init_params('parameter_files/vacuum_kerr.par')
  initial_data_mode = 2
  bh_spin = 0.5_dp
  slicing_mode = 0
  gamma_driver_mode = 4
  puncture_lapse_mode = 0
  Nx = 48; Nz = 96
  xmax = 12.0_dp; zmax = 12.0_dp
  dx = xmax / real(Nx - 1, dp)
  dz = 2.0_dp * zmax / real(Nz - 1, dp)
  dy = dx
  ko_eps = 0.2_dp
  gauge_eta = 2.0_dp
  cfl = 0.005_dp

  call setup_grid()
  call alloc_state(u, Nx, Nz)
  allocate(H(Nx, Nz), M(Nx, Nz, 3))

  call set_puncture_id(u)
  call compute_conformal_connections(u)
  call fill_conformal_connection_boundary(u)
  call set_excision_background(u)
  call init_deriv_stencils()
  call extrapolate_excised(u)

  dt = cfl * min(dx, dz) / sqrt(2.0_dp)
  t = 0.0_dp
  nsteps_run = 120

  do n = 1, nsteps_run
    call rk4_step(u, dt, n)
    call extrapolate_excised(u)
    t = t + dt
  end do

  bad = .false.
  do k = 1, Nz
    do i = 1, Nx
      if (u(i,k,IALPHA) /= u(i,k,IALPHA)) bad = .true.
    end do
  end do
  if (bad) error stop 'test_puncture_stability: NaN in alpha'

  call hamiltonian_constraint(u, H, imin, imax, kmin, kmax)
  call momentum_constraint(u, M)

  Hmax = 0.0_dp; Hrms = 0.0_dp; Mmax = 0.0_dp; npts = 0
  do k = kmin, kmax
    do i = imin, imax
      r = sqrt(xg(i)**2 + zg(k)**2)
      if (r <= 1.0_dp) cycle
      Hmax = max(Hmax, abs(H(i,k)))
      Hrms = Hrms + H(i,k)**2
      Mmax = max(Mmax, sqrt(M(i,k,1)**2 + M(i,k,2)**2 + M(i,k,3)**2))
      npts = npts + 1
    end do
  end do
  if (npts > 0) Hrms = sqrt(Hrms / real(npts, dp))

  print '(A,ES12.4)', 'puncture stability max|H|(r>1)=', Hmax
  print '(A,ES12.4)', 'puncture stability rms|H|(r>1)=', Hrms
  print '(A,ES12.4)', 'puncture stability max|M|(r>1)=', Mmax

  if (Hmax /= Hmax .or. Hrms /= Hrms .or. Mmax /= Mmax) &
    error stop 'test_puncture_stability: non-finite constraints'
  if (Hmax > 1.0e3_dp) &
    error stop 'test_puncture_stability: H constraint blow-up'

  print '(A)', 'PASS: test_puncture_stability'
end program test_puncture_stability
