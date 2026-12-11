!> Simulation driver: ties model, initial condition, integrator, diagnostics and output together.
!> The time integrator is used ONLY through the abstract interface `time_integrator_t`.
module simulation
  use, intrinsic :: iso_fortran_env, only: error_unit
  use precision
  use constants
  use lie_algebra
  use configuration
  use zeitlin_model
  use initial_conditions
  use integrator_types
  use isospectral_integrator
  use rk4_reference
  use step_controller
  use diagnostics
  use field_reconstruction
  use data_output
  use matrix_operations, only: hermitian_eigenvalues
  use timing
  implicit none
  private
  public :: sim_result_t, run_simulation, make_integrator

  type :: sim_result_t
     complex(wp), allocatable :: w(:,:)         !< final state
     integer :: steps_done = 0
     logical :: aborted = .false.               !< .true. if the run stopped early (see message)
     character(len=256) :: message = ''
     integer :: nl_failures = 0                 !< steps whose nonlinear solve did NOT converge
     integer(i8) :: nl_iters_total = 0_i8
     ! worst values over all diagnostic outputs (including t = 0)
     real(wp) :: max_h_rel_err = 0.0_wp, max_eig_err = 0.0_wp, max_eig_rel_err = 0.0_wp
     real(wp) :: max_trace_err = 0.0_wp, max_skew_err = 0.0_wp
     real(wp), allocatable :: max_cas_rel_err(:)
     type(diag_record_t) :: final
     ! adaptive runs (all zero / unallocated for fixed-step runs)
     real(wp) :: t_end = 0.0_wp                  !< time actually reached
     integer :: n_error_rejects = 0, n_solver_rejects = 0
     real(wp) :: dt_min_used = 0.0_wp, dt_max_used = 0.0_wp   !< over accepted steps (dt of the last step of a run may be clipped)
     real(wp), allocatable :: hist_t(:), hist_h_rel(:), hist_dt(:)   !< at every diagnostic evaluation (hist_dt = size of the last step, may be clipped)
     real(wp), allocatable :: hist_dt_prop(:)   !< controller's proposal for the next step (unaffected by clipping); = dt in fixed mode
  end type sim_result_t

contains

  !> Construct the integrator selected in the configuration.
  subroutine make_integrator(cfg, integ)
    type(sim_config_t), intent(in) :: cfg
    class(time_integrator_t), allocatable, intent(out) :: integ
    select case (trim(cfg%method))
    case ('isospectral_midpoint')
       block
         type(isomp_t), allocatable :: im
         allocate(im)
         call isomp_init(im, cfg%n, cfg%nl_tol_abs, cfg%nl_tol_rel, cfg%nl_max_iter, cfg%nl_predictor)
         call move_alloc(im, integ)
       end block
    case ('rk4')
       block
         type(rk4_t), allocatable :: rk
         allocate(rk)
         call rk4_init(rk, cfg%n)
         call move_alloc(rk, integ)
       end block
    case default
       call cfg_fail('unknown integrator '//trim(cfg%method))
    end select
  end subroutine make_integrator

  !> Run a full simulation.  write_files = .false. suppresses all file output (used by the
  !> verification drivers); diagnostics are still evaluated on the same schedule.
  subroutine run_simulation(cfg, res, write_files, verbose)
    type(sim_config_t), intent(in) :: cfg
    type(sim_result_t), intent(out) :: res
    logical, intent(in) :: write_files, verbose
    type(zeitlin_model_t) :: model
    class(time_integrator_t), allocatable :: integ
    type(diagnostics_t) :: diag
    type(diag_record_t) :: rec
    type(step_stats_t) :: stats
    complex(wp), allocatable :: w(:,:)
    real(wp), allocatable :: theta(:), phi(:), omega(:,:), psi(:,:), eig(:)
    type(controller_t) :: ctrl
    integer :: step, nwarn, n_out, nhist
    real(wp) :: dprop
    real(wp) :: t, t_start, target, dt_limit, next_out
    logical :: do_diag, do_snap, do_field, first_snap, first_field, stop_run, clipped, ok, timebased, hit_out
    character(len=256) :: cmsg
    character(len=300) :: odir

    odir = trim(cfg%out_dir)
    call timer_reset()
    call timer_start(T_TOTAL)
    t_start = wall_time()

    call model_init(model, cfg%n)
    allocate(w(cfg%n,cfg%n), eig(cfg%n))
    call ic_build_matrix(cfg, model, w)
    call make_integrator(cfg, integ)
    call diag_init(diag, model, w, cfg%casimir_powers, cfg%rel_floor)
    allocate(res%max_cas_rel_err(size(cfg%casimir_powers)))
    res%max_cas_rel_err = 0.0_wp

    if (write_files) then
       call make_directory(odir)
       call config_write_toml(cfg, trim(odir)//'/config_used.toml', hdf5_enabled())
       call csv_open(trim(odir)//'/diagnostics.csv', trim(diag_header(diag)))
       call write_text_index_header(trim(odir)//'/outputs_index.csv')
    end if
    first_snap = .true.; first_field = .true.
    nwarn = 0
    t = 0.0_wp
    if (verbose) then
       write(*,'(a,a)') 'integrator      : ', trim(integ%name)
       write(*,'(a,i0,a,i0,a)') 'resolution      : lmax = ', cfg%lmax, '  (N = ', cfg%n, ')'
       if (trim(cfg%ad_mode) == 'fixed') then
          write(*,'(a,es10.3,a,i0,a,es10.3)') 'time stepping    : dt = ', cfg%dt, '  steps = ', cfg%n_steps, '  t_final = ', cfg%t_final
       else
          write(*,'(a,a,a,es10.3,a,i0,a,es10.3)') 'time stepping    : ADAPTIVE (', trim(cfg%ad_mode), '), initial dt = ', cfg%dt, &
               '  max_steps = ', cfg%n_steps, '  t_final = ', cfg%t_final
       end if
    end if

    stats = step_stats_t(); stats%dt = 0.0_wp
    nhist = 0; stop_run = .false.; clipped = .false.
    res%dt_min_used = huge(1.0_wp); res%dt_max_used = 0.0_wp
    call process_outputs(0, t, .true., 0)

    if (trim(cfg%ad_mode) == 'fixed') then
       do step = 1, cfg%n_steps
          call integ%step(model, w, cfg%dt, stats)
          t = real(step, wp)*cfg%dt
          call post_step(step, t, step == cfg%n_steps, .true., step, stop_run)
          if (stop_run) exit
       end do
    else
       call controller_init(ctrl, cfg)
       timebased = (trim(cfg%ad_mode) == 'error_control' .and. cfg%ad_output_dt > 0.0_wp)
       n_out = 0
       next_out = merge(cfg%ad_output_dt, huge(1.0_wp), timebased)
       step = 0
       do while (t < cfg%t_final)
          if (step >= cfg%n_steps) then
             res%aborted = .true.
             write(res%message,'(a,i0,a,es10.3,a,es10.3)') 'adaptive.max_steps = ', cfg%n_steps, ' reached at t = ', t, &
                  ' < t_final = ', cfg%t_final
             call process_outputs(step, t, .true., n_out)
             exit
          end if
          target = cfg%t_final
          hit_out = .false.
          if (timebased .and. next_out < cfg%t_final*(1.0_wp - 1.0e-12_wp)) then
             target = next_out; hit_out = .true.
          end if
          dt_limit = target - t
          call controller_advance(ctrl, integ, model, w, dt_limit, stats, clipped, ok, cmsg)
          if (.not. ok) then
             res%aborted = .true.
             write(res%message,'(a,i0,a,es10.3,a,a)') 'adaptive controller stopped at step ', step + 1, ', t = ', t, ': ', trim(cmsg)
             diag%rejected = diag%rejected + stats%n_rejected
             diag%nl_iters_total = diag%nl_iters_total + stats%nl_iterations
             call process_outputs(step, t, .true., n_out)
             exit
          end if
          step = step + 1
          if (clipped) then
             t = target
          else
             t = t + stats%dt
          end if
          if (hit_out .and. clipped) then
             n_out = n_out + 1; next_out = next_out + cfg%ad_output_dt
             call post_step(step, t, t >= cfg%t_final, .true., n_out, stop_run)
          else if (timebased) then
             call post_step(step, t, t >= cfg%t_final, t >= cfg%t_final, n_out, stop_run)
          else
             call post_step(step, t, t >= cfg%t_final, .true., step, stop_run)
          end if
          if (stop_run) exit
       end do
       res%n_error_rejects = ctrl%n_error_reject
       res%n_solver_rejects = ctrl%n_solver_reject
    end if
    res%t_end = t
    if (nhist > 0) then
       res%hist_t = res%hist_t(1:nhist); res%hist_h_rel = res%hist_h_rel(1:nhist); res%hist_dt = res%hist_dt(1:nhist)
       res%hist_dt_prop = res%hist_dt_prop(1:nhist)
    end if

    res%w = w
    res%nl_failures = diag%nl_failures
    res%nl_iters_total = diag%nl_iters_total
    call timer_stop(T_TOTAL)
    if (write_files) then
       call csv_close()
       call write_performance(trim(odir)//'/performance.toml', res%steps_done, cfg%n)
    end if
    if (verbose) then
       if (res%aborted) then
          write(*,'(a,a)') 'RUN ABORTED: ', trim(res%message)
       else
          write(*,'(a,i0,a,f9.3,a)') 'completed ', res%steps_done, ' steps in ', timer_elapsed(T_TOTAL), ' s'
          if (trim(cfg%ad_mode) /= 'fixed') write(*,'(a,i0,a,i0,a,es10.3,a,es10.3)') 'adaptive: rejected (error) = ', res%n_error_rejects, &
               ', rejected (solver) = ', res%n_solver_rejects, ', dt range = ', res%dt_min_used, ' ..', res%dt_max_used
          write(*,'(a,es10.3,a,es10.3)') 'max rel. Hamiltonian error = ', res%max_h_rel_err, '   max eigenvalue error (abs) = ', res%max_eig_err
          write(*,'(a,i0)') 'unconverged nonlinear solves: ', res%nl_failures
       end if
    end if

  contains

    !> Everything that follows one accepted step (identical for fixed and adaptive runs).
    subroutine post_step(stp, tt, is_last, output_now, cnt, stop_now)
      integer, intent(in) :: stp, cnt
      real(wp), intent(in) :: tt
      logical, intent(in) :: is_last, output_now
      logical, intent(out) :: stop_now
      stop_now = .false.
      res%steps_done = stp
      diag%accepted = diag%accepted + merge(1, 0, stats%accepted)
      diag%rejected = diag%rejected + stats%n_rejected
      diag%nl_iters_total = diag%nl_iters_total + stats%nl_iterations
      if (stats%dt > 0.0_wp .and. .not. clipped) then      ! steps shortened to land on an output/final time are not 'chosen' steps
         res%dt_min_used = min(res%dt_min_used, stats%dt)
         res%dt_max_used = max(res%dt_max_used, stats%dt)
      end if
      if (.not. (frobenius_norm(w) <= huge(1.0_wp))) then
         res%aborted = .true.
         write(res%message,'(a,i0,a,es10.3)') 'non-finite state at step ', stp, ', t = ', tt
         stop_now = .true.; return
      end if
      if (.not. stats%nl_converged) then
         diag%nl_failures = diag%nl_failures + 1
         if (trim(cfg%nl_on_failure) == 'abort') then
            res%aborted = .true.
            write(res%message,'(a,i0,a,es10.3,a,es10.3,a,i0,a)') 'nonlinear solver did not converge at step ', stp, &
                 ', t = ', tt, ', residual = ', stats%nl_residual, ' after ', stats%nl_iterations, &
                 ' iterations (reduce dt or raise nonlinear_solver.max_iter/tolerances)'
            call process_outputs(stp, tt, .true., cnt)
            stop_now = .true.; return
         else
            nwarn = nwarn + 1
            if (nwarn <= 5) write(error_unit,'(a,i0,a,es10.3,a,es10.3)') 'WARNING: unconverged nonlinear solve at step ', &
                 stp, ', t = ', tt, ', residual = ', stats%nl_residual
            if (nwarn == 5) write(error_unit,'(a)') 'WARNING: further unconverged-solve warnings suppressed (see nl_failures column)'
         end if
      end if
      if (output_now) call process_outputs(stp, tt, is_last, cnt)
    end subroutine post_step

    !> cnt = counter used for the "every k" tests (step number, or output-event number for time-based output).
    subroutine process_outputs(stp, tt, force, cnt)
      integer, intent(in) :: stp, cnt
      real(wp), intent(in) :: tt
      logical, intent(in) :: force
      do_diag  = (mod(cnt, cfg%diag_every) == 0) .or. force
      do_snap  = force .or. (cfg%snapshot_every > 0 .and. mod(cnt, cfg%snapshot_every) == 0)
      do_field = (force .or. (cfg%fields_every > 0 .and. mod(cnt, cfg%fields_every) == 0)) .and. trim(cfg%fields_format) /= 'none'
      if (do_diag .or. do_snap) then
         call diag_evaluate(diag, model, w, stp, tt, stats, wall_time() - t_start, rec)
         res%max_h_rel_err = max(res%max_h_rel_err, rec%h_rel_err)
         res%max_eig_err = max(res%max_eig_err, rec%eig_max_err)
         res%max_eig_rel_err = max(res%max_eig_rel_err, rec%eig_rel_err)
         res%max_trace_err = max(res%max_trace_err, rec%trace_err)
         res%max_skew_err = max(res%max_skew_err, rec%skew_err)
         res%max_cas_rel_err = max(res%max_cas_rel_err, rec%cas_rel_err)
         res%final = rec
         dprop = merge(ctrl%dt_next, cfg%dt, trim(cfg%ad_mode) /= 'fixed' .and. ctrl%dt_next > 0.0_wp)
         call hist_push(tt, rec%h_rel_err, rec%stats%dt, dprop)
         if (write_files .and. do_diag) then
            call timer_start(T_OUTPUT); call csv_write_row(diag_row(rec)); call timer_stop(T_OUTPUT)
         end if
      end if
      if (write_files .and. do_snap) then
         call hermitian_eigenvalues(-ci*w, eig)
         call write_snapshot(odir, stp, tt, w, eig, model%hbar, model%lmax, first_snap)
         call append_text_index(trim(odir)//'/outputs_index.csv', stp, tt, 'snapshot')
         first_snap = .false.
      end if
      if (write_files .and. do_field) then
         if (.not. allocated(theta)) allocate(theta(cfg%ntheta), phi(cfg%nphi), omega(cfg%ntheta,cfg%nphi), psi(cfg%ntheta,cfg%nphi))
         call reconstruct_grid(model, w, cfg%ntheta, cfg%nphi, theta, phi, omega, psi)
         call write_fields(odir, trim(cfg%fields_format), stp, tt, theta, phi, omega, psi, first_field)
         call append_text_index(trim(odir)//'/outputs_index.csv', stp, tt, 'fields')
         first_field = .false.
      end if
    end subroutine process_outputs

    subroutine hist_push(tt, hrel, dtt, dprop_)
      real(wp), intent(in) :: tt, hrel, dtt, dprop_
      if (.not. allocated(res%hist_t)) then
         allocate(res%hist_t(256), res%hist_h_rel(256), res%hist_dt(256), res%hist_dt_prop(256))
      else if (nhist == size(res%hist_t)) then
         call grow(res%hist_t); call grow(res%hist_h_rel); call grow(res%hist_dt); call grow(res%hist_dt_prop)
      end if
      nhist = nhist + 1
      res%hist_t(nhist) = tt; res%hist_h_rel(nhist) = hrel; res%hist_dt(nhist) = dtt; res%hist_dt_prop(nhist) = dprop_
    end subroutine hist_push

    subroutine grow(a)
      real(wp), allocatable, intent(inout) :: a(:)
      real(wp), allocatable :: tmp(:)
      allocate(tmp(2*size(a))); tmp(1:size(a)) = a
      call move_alloc(tmp, a)
    end subroutine grow
  end subroutine run_simulation
end module simulation
