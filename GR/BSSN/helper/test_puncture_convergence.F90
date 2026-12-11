! Convergence test for spinning Bowen-York puncture initial data.
! Checks that rms Hamiltonian constraint in the smooth exterior (r>1) decreases
! at approximately 2nd order under 2x refinement.
program test_puncture_convergence
  use kinds_mod, only: dp
  use params_mod
  use grid_mod, only: xg, zg, setup_grid
  use vars_mod, only: alloc_state
  use initial_data_mod, only: set_puncture_id, compute_conformal_connections, &
                              fill_conformal_connection_boundary
  use excision_mod, only: extrapolate_excised, excision_reset_geometry
  use deriv_stencils_mod, only: init_deriv_stencils
  use constraints_mod, only: hamiltonian_constraint
  implicit none

  real(dp) :: rms1, rms2, ratio

  rms1 = compute_rms_h(48, 96)
  rms2 = compute_rms_h(96, 192)
  ratio = rms1 / max(rms2, 1.0e-30_dp)

  print '(A,ES12.4)', 'puncture convergence rms|H|(48x96, r>1)=', rms1
  print '(A,ES12.4)', 'puncture convergence rms|H|(96x192,r>1)=', rms2
  print '(A,F8.4)',   'puncture convergence ratio=', ratio

  if (rms2 /= rms2 .or. rms1 /= rms1) &
    error stop 'test_puncture_convergence: non-finite constraint'
  if (ratio < 2.0_dp) &
    error stop 'test_puncture_convergence: expected ~2nd order rms convergence'

  print '(A)', 'PASS: test_puncture_convergence'

contains

  real(dp) function compute_rms_h(nx_in, nz_in) result(rms)
    integer, intent(in) :: nx_in, nz_in
    real(dp), allocatable :: u(:,:,:), H(:,:)
    integer :: i, k, imin, imax, kmin, kmax, npts
    real(dp) :: r

    call init_params('parameter_files/vacuum_kerr.par')
    initial_data_mode = 2
    bh_spin = 0.5_dp
    slicing_mode = 0
    gamma_driver_mode = 4
    puncture_lapse_mode = 0
    Nx = nx_in; Nz = nz_in
    xmax = 12.0_dp; zmax = 12.0_dp
    dx = xmax / real(Nx - 1, dp)
    dz = 2.0_dp * zmax / real(Nz - 1, dp)
    dy = dx

    if (allocated(xg)) deallocate(xg)
    if (allocated(zg)) deallocate(zg)
    call excision_reset_geometry()
    call setup_grid()
    call alloc_state(u, Nx, Nz)
    allocate(H(Nx, Nz))

    call set_puncture_id(u)
    call compute_conformal_connections(u)
    call fill_conformal_connection_boundary(u)
    call init_deriv_stencils()
    call extrapolate_excised(u)

    call hamiltonian_constraint(u, H, imin, imax, kmin, kmax)
    rms = 0.0_dp; npts = 0
    do k = kmin, kmax
      do i = imin, imax
        r = sqrt(xg(i)**2 + zg(k)**2)
        if (r <= 1.0_dp) cycle
        rms = rms + H(i,k)**2
        npts = npts + 1
      end do
    end do
    if (npts > 0) rms = sqrt(rms / real(npts, dp))

    deallocate(H, u)
  end function compute_rms_h

end program test_puncture_convergence
