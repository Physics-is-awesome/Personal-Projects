!> zeitlin_verify: verification driver (conservation, temporal/spatial convergence, exact solution).
!>   usage: zeitlin_verify <verify.toml>
!> Writes CSV tables and verification_summary.txt to [verification].output_directory and returns a
!> non-zero exit status if any PASS/FAIL criterion fails.  PASS/FAIL criteria and tolerances come
!> from the configuration file (no hard-coded thresholds).
program zeitlin_verify
  use, intrinsic :: iso_fortran_env, only: error_unit
  use precision
  use configuration
  use zeitlin_model
  use initial_conditions
  use simulation
  use error_analysis
  use data_output, only: make_directory
  use timing, only: timer_elapsed, T_TOTAL
  implicit none
  type(sim_config_t) :: cfg, cref
  type(verify_config_t) :: vc
  type(sim_result_t) :: res
  type(zeitlin_model_t) :: model
  type(temporal_row_t), allocatable :: tr_iso(:), tr_rk(:)
  type(spatial_row_t), allocatable :: sr(:)
  type(rh_row_t), allocatable :: rr(:)
  type(adaptive_row_t), allocatable :: ar_rh(:), ar_v(:)
  complex(wp), allocatable :: w0(:,:), wref(:,:)
  character(len=512) :: path
  integer :: usum, u, k, nfail
  real(wp) :: self_err, dt_ref, worst
  integer :: ns
  logical :: ok

  if (command_argument_count() < 1) then
     write(error_unit,'(a)') 'usage: zeitlin_verify <verify.toml>'
     error stop 1
  end if
  call get_command_argument(1, path)
  call verify_load(cfg, vc, trim(path))
  call make_directory(trim(vc%out_dir))
  open(newunit=usum, file=trim(vc%out_dir)//'/verification_summary.txt', status='replace', action='write')
  nfail = 0
  write(usum,'(a,a)') 'configuration: ', trim(path)

  call model_init(model, cfg%n)
  allocate(w0(cfg%n,cfg%n), wref(cfg%n,cfg%n))
  call ic_build_matrix(cfg, model, w0)

  ! ------------------------------------------------------------------ 1. conservation
  call banner('1. Conservation tests (isospectral midpoint integrator)')
  cfg%method = 'isospectral_midpoint'
  call run_simulation(cfg, res, .false., .false.)
  if (res%aborted) then
     call report('simulation completed', .false., trim(res%message))
  else
     call report('simulation completed without unconverged nonlinear solves', res%nl_failures == 0, '')
     call report_val('eigenvalue relative error (EXACT invariant; round-off)', res%max_eig_rel_err, vc%tol_eig_rel)
     do k = 1, size(cfg%casimir_powers)
        write(path,'(a,i0,a)') 'Casimir C_', cfg%casimir_powers(k), ' relative error (EXACT invariant; round-off)'
        call report_val(trim(path), res%max_cas_rel_err(k), vc%tol_casimir_rel)
     end do
     call report_val('tracelessness error |Tr W|', res%max_trace_err, vc%tol_trace)
     call report_val('skew-Hermitian error ||W+W^dag||_F', res%max_skew_err, vc%tol_skew)
     call report_val('Hamiltonian relative error (NOT exact: O(h^2) bounded oscillation)', res%max_h_rel_err, vc%tol_h_rel)
  end if

  ! ------------------------------------------------------------------ 2. temporal convergence
  call banner('2. Temporal convergence (reference: RK4 at fine step)')
  dt_ref = vc%h0/2.0_wp**(vc%levels-1)/real(vc%ref_refine, wp)
  call reference_solution(model, w0, cfg%t_final, dt_ref, wref, self_err)
  write(*,'(a,es10.3,a,es10.3)') '  reference RK4 step = ', dt_ref, '   estimated reference error (|W(h)-W(2h)|/|W|) = ', self_err
  write(usum,'(a,es10.3,a,es10.3)') 'temporal reference: RK4 dt_ref = ', dt_ref, '  self-error estimate = ', self_err
  call temporal_study(cfg, model, w0, 'isospectral_midpoint', vc%h0, vc%levels, wref, tr_iso)
  call temporal_study(cfg, model, w0, 'rk4', vc%h0, vc%levels, wref, tr_rk)
  call write_temporal(trim(vc%out_dir)//'/temporal_convergence.csv', [tr_iso, tr_rk], dt_ref, self_err)
  call print_temporal(tr_iso); call print_temporal(tr_rk)
  call report('IsoMP: no unconverged nonlinear solves', all(tr_iso%nl_failures == 0), '')
  call report('reference error << finest IsoMP error (self_err < 0.01 E)', self_err < 0.01_wp*tr_iso(vc%levels)%err_rel, '')
  do k = vc%levels-1, vc%levels
     write(path,'(a,i0,a)') 'IsoMP observed order (level ', k, ') = 2'
     call report_order(trim(path), tr_iso(k)%p_obs, 2.0_wp, vc%order_tol)
  end do
  if (tr_rk(vc%levels)%err_rel > 10.0_wp*self_err) then
     call report_order('RK4 observed order (finest) = 4', tr_rk(vc%levels)%p_obs, 4.0_wp, vc%order_tol)
  else
     write(*,'(a)') '  [SKIP] RK4 finest level is limited by the RK4 reference itself; order not assessed'
     write(usum,'(a)') '[SKIP] RK4 finest level limited by reference'
  end if
  call report('RK4 does NOT preserve Casimirs to round-off (non-geometric)', tr_rk(vc%levels-1)%cas_rel_final > &
       100.0_wp*tr_iso(vc%levels-1)%cas_rel_final, '')

  ! ------------------------------------------------------------------ 3. spatial convergence
  call banner('3. Spatial convergence (vs truncation lmax_ref; identical truncated initial vorticity)')
  cref = cfg
  cref%lmax = vc%spatial_lmax_ref; cref%n = cref%lmax + 1
  ! The spatial error must not be contaminated by time error, whose size depends on N for the
  ! midpoint scheme (h*N*omega).  Both reference and coarse runs therefore use RK4 with a small step.
  cref%method = 'rk4'
  write(*,'(a)') '  (all runs of this study use RK4 with small dt so that time error is negligible)'
  call spatial_study(cref, vc%spatial_lmax, [vc%spatial_dt, 0.5_wp*vc%spatial_dt], sr)
  call write_spatial(trim(vc%out_dir)//'/spatial_convergence.csv', sr)
  ns = size(vc%spatial_lmax)
  do k = 1, size(sr)
     write(*,'(a,i4,a,es10.3,a,es10.3,a,es10.3,a,es10.3,a,f7.2)') '  lmax=', sr(k)%lmax, '  dt=', sr(k)%dt, &
          '  err_L2=', sr(k)%err_l2, '  err_max=', sr(k)%err_max, '  err_coeff=', sr(k)%err_coeff, '  p_obs(N)=', sr(k)%p_obs
  end do
  ok = .true.
  do k = 2, ns
     if (.not. (sr(k)%err_l2 < sr(k-1)%err_l2)) ok = .false.
  end do
  call report('vorticity L2 error decreases monotonically with lmax', ok, '')
  write(path,'(a,f6.2,a,f5.2)') 'p_obs=', sr(ns)%p_obs, '  required >= ', vc%spatial_min_order
  call report('observed spatial order between two finest resolutions (algebraic, in N)', sr(ns)%p_obs >= vc%spatial_min_order, trim(path))
  ! time-error independence: halving dt must not change the spatial error by more than the tolerance
  worst = 0.0_wp
  do k = 1, ns
     worst = max(worst, abs(sr(ns+k)%err_l2 - sr(k)%err_l2)/sr(k)%err_l2)
  end do
  call report_val('max relative change of spatial error when dt is halved', worst, vc%tol_spatial_dt)

  ! ------------------------------------------------------------------ 4. exact solution
  call banner('4. Exact solution: Rossby-Haurwitz wave (matrix model solved analytically)')
  call rh_study(cfg, vc, rr)
  call write_rh(trim(vc%out_dir)//'/reference_rossby_haurwitz.csv', rr)
  do k = 1, size(rr)
     write(*,'(2x,a,a,es10.3,a,es11.4,a,f7.3)') trim(rr(k)%method), ' dt=', rr(k)%dt, '  err=', rr(k)%err_rel, '  p_obs=', rr(k)%p_obs
  end do
  call report_order('RH: IsoMP observed order = 2', rr(vc%levels)%p_obs, 2.0_wp, vc%order_tol)
  if (rr(2*vc%levels)%err_rel > 1.0e-12_wp) then
     call report_order('RH: RK4 observed order = 4', rr(2*vc%levels)%p_obs, 4.0_wp, 4.0_wp*vc%order_tol)
  else
     write(*,'(a)') '  [SKIP] RH RK4 error at round-off level'
  end if

  ! ------------------------------------------------------------------ 5. adaptive time stepping
  if (vc%ad_enabled) then
     call adaptive_section()
  else
     write(*,'(/,a)') '=== 5. Adaptive time stepping: SKIPPED ([verification_adaptive] not present in the configuration)'
     write(usum,'(/,a)') '=== 5. Adaptive time stepping: SKIPPED (no [verification_adaptive] section)'
  end if

  write(usum,'(a,i0)') 'TOTAL FAILURES: ', nfail
  close(usum)
  write(*,'(/,a,i0,a)') 'verification finished: ', nfail, ' failure(s).  Tables and summary in '//trim(vc%out_dir)
  if (nfail > 0) error stop 1
  u = 0

contains

  !> Section 5: error control (tolerance sweeps, work-precision) and long-time comparison of the three modes.
  subroutine adaptive_section()
    type(sim_config_t) :: cad, cf, ce, crv
    complex(wp), allocatable :: wrh0(:,:), wrhex(:,:)
    integer :: i, uu, nfix
    character(len=24) :: names(3)
    real(wp) :: wall(3), slope(3)
    type(sim_result_t) :: rs(3)
    call banner('5. Adaptive time stepping (the integrator is unchanged; controllers wrap it)')
    cad = cfg
    cad%method = 'isospectral_midpoint'; cad%ad_mode = 'error_control'
    cad%ad_norm = vc%ad_norm; cad%ad_safety = vc%ad_safety; cad%ad_fac_min = vc%ad_fac_min; cad%ad_fac_max = vc%ad_fac_max
    cad%ad_dt_min = vc%ad_dt_min; cad%ad_dt_max = vc%ad_dt_max; cad%ad_max_reject = vc%ad_max_reject
    cad%ad_max_steps = 1000000; cad%n_steps = 1000000; cad%ad_on_solver_failure = 'shrink'
    cad%ad_output_dt = 0.0_wp; cad%dt = min(max(vc%ad_long_dt, vc%ad_dt_min), vc%ad_dt_max)

    ! -- 5a. tolerance sweeps against (i) the exact Rossby-Haurwitz solution, (ii) the fine RK4 reference
    allocate(wrh0(cfg%n,cfg%n), wrhex(cfg%n,cfg%n))
    call rossby_exact_matrix(model, vc%rh_a, vc%rh_l, vc%rh_m, cmplx(vc%rh_b_re, vc%rh_b_im, wp), 0.0_wp, wrh0)
    call rossby_exact_matrix(model, vc%rh_a, vc%rh_l, vc%rh_m, cmplx(vc%rh_b_re, vc%rh_b_im, wp), cfg%t_final, wrhex)
    call adaptive_study(cad, model, wrh0, wrhex, cfg%t_final, vc%ad_tols, 'rossby_haurwitz_exact', ar_rh)
    call adaptive_study(cad, model, w0, wref, cfg%t_final, vc%ad_tols, 'vortices_vs_RK4_reference', ar_v)
    call write_adaptive(trim(vc%out_dir)//'/adaptive_tolerance_sweep.csv', [ar_rh, ar_v])
    call print_adaptive(ar_rh); call print_adaptive(ar_v)
    call report('all sweeps: eigenvalue error stays at round-off for variable step sequences', &
         max(maxval(ar_rh%eig_rel), maxval(ar_v%eig_rel)) <= vc%tol_eig_rel, '')
    ok = .true.
    do i = 2, size(vc%ad_tols)
       if (.not. (ar_rh(i)%err_rel < ar_rh(i-1)%err_rel)) ok = .false.
    end do
    call report('exact-solution error decreases monotonically with the tolerance', ok, '')
    write(path,'(a,f6.3,a,f6.3,a,f5.2)') 'slope=', ar_rh(size(ar_rh))%slope, '  expected=', vc%ad_slope_expected, '  tol=', vc%ad_slope_tol
    call report('exact solution: finest d log(err)/d log(tol) = p/(p+1)  (p = 2)', &
         abs(ar_rh(size(ar_rh))%slope - vc%ad_slope_expected) <= vc%ad_slope_tol, trim(path))
    if (ar_v(size(ar_v))%err_rel > 10.0_wp*self_err) then
       write(path,'(a,f6.3,a,f6.3,a,f5.2)') 'slope=', ar_v(size(ar_v))%slope, '  expected=', vc%ad_slope_expected, '  tol=', vc%ad_slope_tol
       call report('vortices vs RK4 reference: finest d log(err)/d log(tol) = p/(p+1)', &
            abs(ar_v(size(ar_v))%slope - vc%ad_slope_expected) <= vc%ad_slope_tol, trim(path))
    else
       write(*,'(a)') '  [SKIP] vortex sweep: finest error is limited by the RK4 reference itself'
       write(usum,'(a)') '[SKIP] vortex sweep limited by reference'
    end if

    ! -- 5b. work-precision (vortices): fixed-step IsoMP vs error control
    open(newunit=uu, file=trim(vc%out_dir)//'/work_precision.csv', status='replace', action='write')
    write(uu,'(a)') '# Work-precision, vortex problem, error vs the fine RK4 reference at T. work = total Picard iterations (each: one LU + two zgemm).'
    write(uu,'(a)') 'method,parameter,err_rel,steps,nl_iterations,wall_seconds'
    do i = 1, size(tr_iso)
       write(uu,'(a,a,es12.4e3,a,es14.6e3,a,i0,a,i0,a,es12.4e3)') 'fixed', ',dt=', tr_iso(i)%dt, ',', tr_iso(i)%err_rel, ',', &
            tr_iso(i)%n_steps, ',', tr_iso(i)%nl_iters, ',', tr_iso(i)%wall
    end do
    do i = 1, size(ar_v)
       write(uu,'(a,a,es12.4e3,a,es14.6e3,a,i0,a,i0,a,es12.4e3)') 'error_control', ',tol=', ar_v(i)%tol, ',', ar_v(i)%err_rel, ',', &
            ar_v(i)%n_accepted, ',', ar_v(i)%nl_iters, ',', ar_v(i)%wall
    end do
    close(uu)
    write(*,'(a)') '  work-precision (vortices): err | Picard iterations'
    do i = 1, size(tr_iso)
       write(*,'(4x,a,es10.3,a,es10.3,a,i0)') 'fixed         dt=', tr_iso(i)%dt, '  err=', tr_iso(i)%err_rel, '  iters=', tr_iso(i)%nl_iters
    end do
    do i = 1, size(ar_v)
       write(*,'(4x,a,es10.3,a,es10.3,a,i0)') 'error_control tol=', ar_v(i)%tol, '  err=', ar_v(i)%err_rel, '  iters=', ar_v(i)%nl_iters
    end do

    ! -- 5c. long-time comparison of the three modes on the same problem
    nfix = nint(vc%ad_long_t/vc%ad_long_dt)
    if (abs(real(nfix,wp)*vc%ad_long_dt - vc%ad_long_t) > 1.0e-9_wp*vc%ad_long_t) call cfg_fail('verification_adaptive.long_dt must divide long_t_final')
    cf = cfg; cf%t_final = vc%ad_long_t; cf%dt = vc%ad_long_dt; cf%n_steps = nfix; cf%ad_mode = 'fixed'; cf%method = 'isospectral_midpoint'
    cf%diag_every = max(1, nfix/200)
    ce = cad; ce%t_final = vc%ad_long_t; ce%ad_tol_rel = vc%ad_long_tol; ce%ad_tol_abs = 0.0_wp
    ce%ad_output_dt = vc%ad_long_t/200.0_wp; ce%diag_every = 1
    crv = cfg; crv%t_final = vc%ad_long_t; crv%dt = vc%ad_long_dt; crv%method = 'isospectral_midpoint'
    crv%ad_mode = 'reversible_density'; crv%ad_gain = vc%ad_gain; crv%ad_monitor = vc%ad_monitor
    crv%ad_dt_min = vc%ad_dt_min; crv%ad_dt_max = vc%ad_dt_max; crv%ad_max_steps = 1000000; crv%n_steps = 1000000
    crv%diag_every = max(1, nfix/200)
    names = [character(len=24) :: 'fixed', 'error_control', 'reversible_density']
    call run_simulation(cf, rs(1), .false., .false.);  wall(1) = timer_elapsed(T_TOTAL)
    call run_simulation(ce, rs(2), .false., .false.);  wall(2) = timer_elapsed(T_TOTAL)
    call run_simulation(crv, rs(3), .false., .false.); wall(3) = timer_elapsed(T_TOTAL)
    open(newunit=uu, file=trim(vc%out_dir)//'/adaptive_long_run.csv', status='replace', action='write')
    write(uu,'(a)') '# Long run on the base problem. h_rel_err = |H-H0|/|H0|. drift = least-squares slope of h_rel_err(t) over t >= T/2 (informational, NOT asserted).'
    write(uu,'(a)') 'mode,t_final,steps,rej_error,rej_solver,dt_min_chosen,dt_max_chosen,nl_iterations,wall_seconds,max_h_rel_err,h_drift_slope,max_eig_rel_err,max_casimir_rel_err'
    write(*,'(a,es9.2,a)') '  long runs, T = ', vc%ad_long_t, '  (drift = d(h_rel_err)/dt over the second half; informational)'
    do i = 1, 3
       slope(i) = drift_slope(rs(i)%hist_t, rs(i)%hist_h_rel, 0.5_wp*vc%ad_long_t)
       write(uu,'(a,a,es12.4e3,a,i0,a,i0,a,i0,a,es14.6e3,a,es14.6e3,a,i0,5(a,es14.6e3))') trim(names(i)), ',', vc%ad_long_t, ',', &
            rs(i)%steps_done, ',', rs(i)%n_error_rejects, ',', rs(i)%n_solver_rejects, ',', rs(i)%dt_min_used, ',', rs(i)%dt_max_used, &
            ',', rs(i)%nl_iters_total, ',', wall(i), ',', rs(i)%max_h_rel_err, ',', slope(i), ',', rs(i)%max_eig_rel_err, &
            ',', maxval(rs(i)%max_cas_rel_err)
       write(*,'(4x,a18,a,i7,a,es9.2,a,es9.2,a,es9.2,a,es10.2,a)') names(i), ' steps=', rs(i)%steps_done, '  dt=[', rs(i)%dt_min_used, &
            ',', rs(i)%dt_max_used, ']  max|dH/H|=', rs(i)%max_h_rel_err, '  drift=', slope(i), ' /time'
       call report(trim(names(i))//': run completed, no unconverged solve accepted', (.not. rs(i)%aborted) .and. rs(i)%nl_failures == 0, trim(rs(i)%message))
       if (rs(i)%aborted) cycle
       call report_val(trim(names(i))//': eigenvalue relative error (exact invariant)', rs(i)%max_eig_rel_err, vc%tol_eig_rel)
       call report_val(trim(names(i))//': Casimir relative errors (exact invariants)', maxval(rs(i)%max_cas_rel_err), vc%tol_casimir_rel)
       call report_val(trim(names(i))//': Hamiltonian relative error (bound, not exact)', rs(i)%max_h_rel_err, vc%ad_long_h_tol)
       call write_history(trim(vc%out_dir)//'/adaptive_history_'//trim(names(i))//'.csv', rs(i))
    end do
    close(uu)
  end subroutine adaptive_section

  !> Least-squares slope of y(t) over the points with t >= t0.
  function drift_slope(t, y, t0) result(sl)
    real(wp), intent(in) :: t(:), y(:), t0
    real(wp) :: sl, tm, ym, num, den
    integer :: n
    logical, allocatable :: m(:)
    sl = 0.0_wp
    m = t >= t0
    n = count(m)
    if (n < 3) return
    tm = sum(t, m)/real(n, wp); ym = sum(y, m)/real(n, wp)
    num = sum((t - tm)*(y - ym), m); den = sum((t - tm)**2, m)
    if (den > 0.0_wp) sl = num/den
  end function drift_slope

  subroutine write_history(fn, r)
    character(len=*), intent(in) :: fn
    type(sim_result_t), intent(in) :: r
    integer :: i, uu
    open(newunit=uu, file=fn, status='replace', action='write')
    write(uu,'(a)') 'time,dt_last_step,dt_proposed,hamiltonian_rel_err'
    do i = 1, size(r%hist_t)
       write(uu,'(es23.15e3,3(a,es23.15e3))') r%hist_t(i), ',', r%hist_dt(i), ',', r%hist_dt_prop(i), ',', r%hist_h_rel(i)
    end do
    close(uu)
  end subroutine write_history

  subroutine print_adaptive(rows)
    type(adaptive_row_t), intent(in) :: rows(:)
    integer :: i
    write(*,'(2x,a)') trim(rows(1)%problem)
    do i = 1, size(rows)
       write(*,'(4x,a,es9.2,a,i5,a,i3,a,i3,a,es10.3)',advance='no') 'tol=', rows(i)%tol, ' steps=', rows(i)%n_accepted, ' rej(err)=', &
            rows(i)%n_rej_err, ' rej(sol)=', rows(i)%n_rej_sol, '  err=', rows(i)%err_rel
       if (i > 1) then
          write(*,'(a,f7.3,a,es9.2)') '  slope=', rows(i)%slope, '  eig=', rows(i)%eig_rel
       else
          write(*,'(a,es9.2)') '  slope=    n/a  eig=', rows(i)%eig_rel
       end if
    end do
  end subroutine print_adaptive

  subroutine write_adaptive(fn, rows)
    character(len=*), intent(in) :: fn
    type(adaptive_row_t), intent(in) :: rows(:)
    integer :: i, uu
    logical :: is_first(size(rows))
    character(len=24) :: sl
    is_first = .true.
    if (size(rows) > 1) is_first(2:) = rows(2:)%problem /= rows(:size(rows)-1)%problem
    open(newunit=uu, file=fn, status='replace', action='write')
    write(uu,'(a)') '# Error-controlled isospectral midpoint (step doubling), atol = 0: tol = relative local error per step.'
    write(uu,'(a)') '# slope = dlog(err)/dlog(tol) relative to the previous row; asymptotically p/(p+1) = 2/3 for p = 2.'
    write(uu,'(a)') 'problem,tol,steps,rejected_error,rejected_solver,dt_min_chosen,dt_max_chosen,nl_iterations,err_rel_frobenius,slope,eig_rel_err,wall_seconds'
    do i = 1, size(rows)
       if (is_first(i)) then
          write(sl,'(a)') ''
       else
          write(sl,'(es14.6e3)') rows(i)%slope
       end if
       write(uu,'(a,a,es12.4e3,a,i0,a,i0,a,i0,2(a,es12.4e3),a,i0,a,es14.6e3,a,a,2(a,es14.6e3),a,es12.4e3)') trim(rows(i)%problem), ',', rows(i)%tol, ',', &
            rows(i)%n_accepted, ',', rows(i)%n_rej_err, ',', rows(i)%n_rej_sol, ',', rows(i)%dt_min, ',', rows(i)%dt_max, ',', &
            rows(i)%nl_iters, ',', rows(i)%err_rel, ',', trim(adjustl(sl)), ',', rows(i)%eig_rel, ',', rows(i)%wall
    end do
    close(uu)
  end subroutine write_adaptive

  subroutine banner(s)
    character(len=*), intent(in) :: s
    write(*,'(/,a)') '=== '//trim(s)
    write(usum,'(/,a)') '=== '//trim(s)
  end subroutine banner

  subroutine report(name, pass, extra)
    character(len=*), intent(in) :: name, extra
    logical, intent(in) :: pass
    character(len=6) :: tag
    tag = merge('[PASS]', '[FAIL]', pass)
    write(*,'(2x,a,1x,a,1x,a)') tag, trim(name), trim(extra)
    write(usum,'(a,1x,a,1x,a)') tag, trim(name), trim(extra)
    if (.not. pass) nfail = nfail + 1
  end subroutine report

  subroutine report_val(name, val, tol)
    character(len=*), intent(in) :: name
    real(wp), intent(in) :: val, tol
    character(len=60) :: s
    write(s,'(a,es10.3,a,es9.2)') 'value=', val, '  tol=', tol
    call report(name, val <= tol, trim(s))
  end subroutine report_val

  subroutine report_order(name, p, ptheory, tol)
    character(len=*), intent(in) :: name
    real(wp), intent(in) :: p, ptheory, tol
    character(len=60) :: s
    write(s,'(a,f8.4,a,f5.2,a,f5.2)') 'p_obs=', p, '  expected=', ptheory, '  tol=', tol
    call report(name, abs(p - ptheory) <= tol, trim(s))
  end subroutine report_order

  subroutine print_temporal(rows)
    type(temporal_row_t), intent(in) :: rows(:)
    integer :: i
    write(*,'(2x,a)') trim(rows(1)%method)
    do i = 1, size(rows)
       write(*,'(4x,a,es10.3,a,i6,a,es10.3,a,f7.3,a,es9.2,a,es9.2)') 'dt=', rows(i)%dt, ' steps=', rows(i)%n_steps, &
            '  E=', rows(i)%err_rel, '  p_obs=', rows(i)%p_obs, '  dH/H=', rows(i)%h_rel_final, '  eig=', rows(i)%eig_rel_final
    end do
  end subroutine print_temporal

  subroutine write_temporal(fn, rows, dtr, serr)
    character(len=*), intent(in) :: fn
    type(temporal_row_t), intent(in) :: rows(:)
    real(wp), intent(in) :: dtr, serr
    integer :: i, uu
    open(newunit=uu, file=fn, status='replace', action='write')
    write(uu,'(a)') '# Temporal convergence at final time T. Error E = ||W_h - W_ref||_F / ||W_ref||_F; p_obs = log2(E(2h)/E(h)).'
    write(uu,'(a,es12.4,a,es12.4)') '# reference: classical RK4, dt_ref = ', dtr, ', self-error estimate = ', serr
    write(uu,'(a)') 'method,dt,n_steps,err_rel_frobenius,err_max_entry,p_obs,hamiltonian_rel_err_final,eig_rel_err_final,casimir_rel_err_max_final,nl_iterations_total,nl_failures,wall_seconds'
    do i = 1, size(rows)
       write(uu,'(a,a,es14.6e3,a,i0,6(a,es14.6e3),a,i0,a,i0,a,es12.4e3)') trim(rows(i)%method), ',', rows(i)%dt, ',', rows(i)%n_steps, &
            ',', rows(i)%err_rel, ',', rows(i)%err_max, ',', rows(i)%p_obs, ',', rows(i)%h_rel_final, ',', rows(i)%eig_rel_final, &
            ',', rows(i)%cas_rel_final, ',', rows(i)%nl_iters, ',', rows(i)%nl_failures, ',', rows(i)%wall
    end do
    close(uu)
  end subroutine write_temporal

  subroutine write_spatial(fn, rows)
    character(len=*), intent(in) :: fn
    type(spatial_row_t), intent(in) :: rows(:)
    integer :: i, uu
    open(newunit=uu, file=fn, status='replace', action='write')
    write(uu,'(a)') '# Spatial convergence: truncated initial vorticity evolved with identical integrator and dt; reference = lmax_ref run.'
    write(uu,'(a)') '# err_l2/err_max: vorticity on the common output grid; err_coeff: relative coefficient error for l <= lcmp.'
    write(uu,'(a)') 'lmax,N,dt,err_l2_rel,err_max_abs,err_coeff_rel,lcmp,p_obs_in_N'
    do i = 1, size(rows)
       write(uu,'(i0,a,i0,3(a,es14.6e3),a,es14.6e3,a,i0,a,es14.6e3)') rows(i)%lmax, ',', rows(i)%n, ',', rows(i)%dt, ',', &
            rows(i)%err_l2, ',', rows(i)%err_max, ',', rows(i)%err_coeff, ',', rows(i)%lcmp, ',', rows(i)%p_obs
    end do
    close(uu)
  end subroutine write_spatial

  subroutine write_rh(fn, rows)
    character(len=*), intent(in) :: fn
    type(rh_row_t), intent(in) :: rows(:)
    integer :: i, uu
    open(newunit=uu, file=fn, status='replace', action='write')
    write(uu,'(a)') '# Exact Rossby-Haurwitz solution of the Zeitlin equations; error = ||W_h - W_exact||_F/||W_exact||_F'
    write(uu,'(a)') 'method,dt,n_steps,err_rel_frobenius,p_obs'
    do i = 1, size(rows)
       write(uu,'(a,a,es14.6e3,a,i0,2(a,es14.6e3))') trim(rows(i)%method), ',', rows(i)%dt, ',', rows(i)%n_steps, ',', rows(i)%err_rel, ',', rows(i)%p_obs
    end do
    close(uu)
  end subroutine write_rh
end program zeitlin_verify
