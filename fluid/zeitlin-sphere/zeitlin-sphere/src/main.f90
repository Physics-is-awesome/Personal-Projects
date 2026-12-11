!> zeitlin: fixed-step isospectral simulation of the Zeitlin model of 2D Euler flow on the sphere.
!>   usage:  zeitlin <config.toml> [output_directory]
program zeitlin_main
  use, intrinsic :: iso_fortran_env, only: error_unit
  use configuration
  use simulation
  use data_output, only: hdf5_enabled
  implicit none
  type(sim_config_t) :: cfg
  type(sim_result_t) :: res
  character(len=512) :: path, outdir

  if (command_argument_count() < 1) then
     write(error_unit,'(a)') 'usage: zeitlin <config.toml> [output_directory]'
     error stop 1
  end if
  call get_command_argument(1, path)
  call config_load(cfg, trim(path))
  if (command_argument_count() >= 2) then
     call get_command_argument(2, outdir)
     cfg%out_dir = trim(outdir)
  end if
  write(*,'(a,a)') 'configuration   : ', trim(path)
  write(*,'(a,a)') 'output directory: ', trim(cfg%out_dir)
  write(*,'(a,l1)') 'HDF5 output     : ', hdf5_enabled()
  call run_simulation(cfg, res, .true., .true.)
  if (res%aborted) then
     write(error_unit,'(a,a)') 'FATAL: ', trim(res%message)
     error stop 3
  end if
  if (res%nl_failures > 0) then
     write(error_unit,'(a,i0,a)') 'WARNING: ', res%nl_failures, &
          ' step(s) were accepted with an UNCONVERGED nonlinear solve (on_failure = "continue"); results are suspect.'
  end if
end program zeitlin_main
