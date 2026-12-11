program diagnose_puncture_shells
  use kinds_mod, only: dp
  use params_mod
  use grid_mod, only: xg, zg, setup_grid
  use vars_mod, only: NVARS, alloc_state
  use initial_data_mod, only: set_puncture_id, compute_conformal_connections, &
                              fill_conformal_connection_boundary
  use excision_mod, only: extrapolate_excised, set_excision_background
  use deriv_stencils_mod, only: init_deriv_stencils
  use constraints_mod, only: hamiltonian_constraint
  use timestep_mod, only: rk4_step
  implicit none

  real(dp), allocatable :: u(:,:,:), H(:,:)
  real(dp) :: dt, t
  integer :: n, nsteps_run, out_every_run
  integer :: imin, imax, kmin, kmax

  character(len=32) :: env
  integer :: ios

  call init_params('parameter_files/vacuum_kerr.par')
  initial_data_mode = 2
  bh_spin = 0.0_dp
  slicing_mode = 0
  gamma_driver_mode = 4
  puncture_lapse_mode = 0
  Nx = 48; Nz = 96
  xmax = 12.0_dp; zmax = 12.0_dp
  ko_eps = 0.1_dp
  gauge_eta = 2.0_dp
  cfl = 0.005_dp
  call get_environment_variable('GR_NX', env)
  if (len_trim(env) > 0) read(env, *, iostat=ios) Nx
  call get_environment_variable('GR_NZ', env)
  if (len_trim(env) > 0) read(env, *, iostat=ios) Nz
  call get_environment_variable('GR_KO_EPS', env)
  if (len_trim(env) > 0) read(env, *, iostat=ios) ko_eps
  call get_environment_variable('GR_GAUGE_ETA', env)
  if (len_trim(env) > 0) read(env, *, iostat=ios) gauge_eta
  call get_environment_variable('GR_GAUGE_ETA_R0', env)
  if (len_trim(env) > 0) read(env, *, iostat=ios) gauge_eta_r0
  call get_environment_variable('GR_PUNCTURE_LAPSE_MODE', env)
  if (len_trim(env) > 0) read(env, *, iostat=ios) puncture_lapse_mode
  dx = xmax / real(Nx - 1, dp)
  dz = 2.0_dp * zmax / real(Nz - 1, dp)
  dy = dx

  call setup_grid()
  call alloc_state(u, Nx, Nz)
  allocate(H(Nx, Nz))

  call set_puncture_id(u)
  call compute_conformal_connections(u)
  call fill_conformal_connection_boundary(u)
  call set_excision_background(u)
  call init_deriv_stencils()
  call extrapolate_excised(u)

  dt = cfl * min(dx, dz) / sqrt(2.0_dp)
  t = 0.0_dp
  nsteps_run = 2000
  out_every_run = 500
  call get_environment_variable('GR_NSTEPS', env)
  if (len_trim(env) > 0) read(env, *, iostat=ios) nsteps_run
  call get_environment_variable('GR_OUT_EVERY', env)
  if (len_trim(env) > 0) read(env, *, iostat=ios) out_every_run

  call report_shells(u, H, 0, t, imin, imax, kmin, kmax)
  do n = 1, nsteps_run
    call rk4_step(u, dt, n)
    call extrapolate_excised(u)
    t = t + dt
    if (any(u /= u)) then
      print *, "NaN detected at step", n, "t=", t
      call report_shells(u, H, n, t, imin, imax, kmin, kmax)
      stop 1
    end if
    if (mod(n, out_every_run) == 0) call report_shells(u, H, n, t, imin, imax, kmin, kmax)
  end do

contains

  subroutine report_shells(u, H, step, t, imin, imax, kmin, kmax)
    real(dp), intent(inout) :: u(:,:,:), H(:,:)
    integer, intent(in) :: step
    real(dp), intent(in) :: t
    integer, intent(out) :: imin, imax, kmin, kmax
    real(dp) :: rms(5), r, hval
    integer :: cnt(5), i, k, b
    real(dp), parameter :: lo(5) = [0.0_dp, 0.5_dp, 1.0_dp, 2.0_dp, 4.0_dp]
    real(dp), parameter :: hi(5) = [0.5_dp, 1.0_dp, 2.0_dp, 4.0_dp, 1.0e30_dp]

    call hamiltonian_constraint(u, H, imin, imax, kmin, kmax)
    rms = 0.0_dp; cnt = 0
    do k = kmin, kmax
      do i = imin, imax
        r = sqrt(xg(i)**2 + zg(k)**2)
        hval = H(i,k)
        if (hval /= hval) cycle
        do b = 1, 5
          if (r >= lo(b) .and. r < hi(b)) then
            rms(b) = rms(b) + hval*hval
            cnt(b) = cnt(b) + 1
          end if
        end do
      end do
    end do
    do b = 1, 5
      if (cnt(b) > 0) rms(b) = sqrt(rms(b) / real(cnt(b), dp))
    end do
    block
      real(dp) :: wmin, wmax, amin
      integer :: i2,k2
      wmin = 1.0e30_dp; wmax = -1.0e30_dp; amin = 1.0e30_dp
      do k2 = kmin, kmax
        do i2 = imin, imax
          wmin = min(wmin, u(i2,k2,1))
          wmax = max(wmax, u(i2,k2,1)); amin = min(amin, u(i2,k2,18))
        end do
      end do
      print '(A,I5,A,F8.4,5(A,ES10.3,A,I4),A,ES10.3,A,ES10.3)', ' step', step, ' t=', t, &
        '  [0,.5)=', rms(1), '(', cnt(1), ')  [.5,1)=', rms(2), '(', cnt(2), &
        ')  [1,2)=', rms(3), '(', cnt(3), ')  [2,4)=', rms(4), '(', cnt(4), &
        ')  [4,inf)=', rms(5), '(', cnt(5), ')  Wmin=', wmin, ' amin=', amin
    end block
  end subroutine report_shells

end program diagnose_puncture_shells
