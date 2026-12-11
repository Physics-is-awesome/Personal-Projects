module timestep_mod
  use kinds_mod, only: dp
  use vars_mod, only: NVARS, IGXX, IGXY, IGXZ, IGYY, IGYZ, IGZZ, &
                      IAXX, IAXY, IAXZ, IAYY, IAYZ, IAZZ, IALPHA, IW
  use params_mod, only: Nx, Nz, dx, r_excise
  use grid_mod, only: xg, zg
  use excision_mod, only: is_excised, extrapolate_excised, kerr_radius_squared
  use bssn_rhs_mod, only: compute_rhs_interior
  use dissipation_mod, only: add_ko_dissipation
  use sommerfeld_mod, only: add_sommerfeld_bc, sommerfeld_read_env
  use excision_sat_mod, only: apply_legacy_excision_sat
  use params_mod, only: excision_sat
  implicit none
  private
  public :: rk4_step
  real(dp), parameter :: lapse_floor = 1.0e-6_dp

  !---------------------------------------------------------------------------
  ! DIAGNOSTIC: projection correction magnitude.
  !
  ! project_bssn_constraints rescales gtilde to det=1 and removes tr(Atilde)
  ! at every RK stage (four times per step).  If the interior RHS drives
  ! det(gtilde) away from 1 near the mask, the projector makes a large
  ! correction which then feeds the next stage -- a candidate mechanism for
  ! a self-sustaining constraint violation.
  !
  ! Setting GR_PROJ_DIAG=k>0 reports, on call 1 and then every k-th call:
  !   - max |det(gtilde) - 1| and its location (before the rescale)
  !   - max |scale - 1| actually applied
  !   - max |tr(Atilde)| removed
  ! each binned by Kerr-Schild radius relative to r_excise.  Unset (default)
  ! the accumulator is skipped entirely and behaviour is unchanged.
  !---------------------------------------------------------------------------
  integer, save :: proj_call = 0
  integer, save :: proj_every = -1
  logical, save :: proj_init = .false.

contains

  subroutine proj_read_env()
    character(len=64) :: buf
    integer :: ios, iv
    if (proj_init) return
    proj_init = .true.
    call get_environment_variable("GR_PROJ_DIAG", buf, status=ios)
    if (ios == 0) then
      read(buf,*) iv
      proj_every = iv
    end if
  end subroutine proj_read_env

  subroutine rk4_step(u, dt, stepnum)
    real(dp), intent(inout) :: u(:,:,:)
    real(dp), intent(in)    :: dt
    integer,  intent(in), optional :: stepnum
    real(dp), allocatable :: k1(:,:,:), k2(:,:,:), k3(:,:,:), k4(:,:,:), utmp(:,:,:)
    integer :: n1, n2, n3

    call sommerfeld_read_env()

    n1 = size(u,1); n2 = size(u,2); n3 = size(u,3)
    allocate(k1(n1,n2,n3), k2(n1,n2,n3), k3(n1,n2,n3), k4(n1,n2,n3), utmp(n1,n2,n3))

    ! Refresh the current state before the first RK stage.  The final state
    ! from the previous step has new exterior values, so its ghost layer
    ! cannot be reused for k1.
    call extrapolate_excised(u)
    k1 = 0.0_dp
    call compute_rhs_interior(u, k1);      call report_bad("k1 after interior", k1, stepnum)
    call apply_legacy_excision_sat(u, k1, dx, excision_sat)
    call add_ko_dissipation(u, k1);        call report_bad("k1 after KO",       k1, stepnum)
    call add_sommerfeld_bc(u, k1);         call report_bad("k1 after Sommerfeld", k1, stepnum)

    utmp = u + 0.5_dp*dt*k1
    call extrapolate_excised(utmp)
    call project_bssn_constraints(utmp, stepnum)
    k2 = 0.0_dp
    call compute_rhs_interior(utmp, k2);   call report_bad("k2 after interior", k2, stepnum)
    call apply_legacy_excision_sat(utmp, k2, dx, excision_sat)
    call add_ko_dissipation(utmp, k2);     call report_bad("k2 after KO",       k2, stepnum)
    call add_sommerfeld_bc(utmp, k2);      call report_bad("k2 after Sommerfeld", k2, stepnum)

    utmp = u + 0.5_dp*dt*k2
    call extrapolate_excised(utmp)
    call project_bssn_constraints(utmp, stepnum)
    k3 = 0.0_dp
    call compute_rhs_interior(utmp, k3);   call report_bad("k3 after interior", k3, stepnum)
    call apply_legacy_excision_sat(utmp, k3, dx, excision_sat)
    call add_ko_dissipation(utmp, k3);     call report_bad("k3 after KO",       k3, stepnum)
    call add_sommerfeld_bc(utmp, k3);      call report_bad("k3 after Sommerfeld", k3, stepnum)

    utmp = u + dt*k3
    call extrapolate_excised(utmp)
    call project_bssn_constraints(utmp, stepnum)
    k4 = 0.0_dp
    call compute_rhs_interior(utmp, k4);   call report_bad("k4 after interior", k4, stepnum)
    call apply_legacy_excision_sat(utmp, k4, dx, excision_sat)
    call add_ko_dissipation(utmp, k4);     call report_bad("k4 after KO",       k4, stepnum)
    call add_sommerfeld_bc(utmp, k4);      call report_bad("k4 after Sommerfeld", k4, stepnum)

    u = u + (dt/6.0_dp)*(k1 + 2.0_dp*k2 + 2.0_dp*k3 + k4)
    call project_bssn_constraints(u, stepnum)

    deallocate(k1, k2, k3, k4, utmp)
  end subroutine rk4_step

  subroutine project_bssn_constraints(u, stepnum)
    real(dp), intent(inout) :: u(:,:,:)
    integer, intent(in), optional :: stepnum
    integer :: i, k
    real(dp) :: gxx, gxy, gxz, gyy, gyz, gzz, det, scale
    real(dp) :: ginv(3,3), A(3,3), trace_A

    ! projection-diagnostic accumulators
    integer, parameter :: NBIN = 5
    real(dp) :: blo(NBIN), bhi(NBIN), bdet(NBIN), bsc(NBIN), btr(NBIN)
    integer :: bcnt(NBIN), nb, bi, cbin, wi, wk
    real(dp) :: rr, gdet, wi_r
    character(len=16) :: his
    logical :: report

    call proj_read_env()
    proj_call = proj_call + 1
    report = (proj_every > 0)
    if (report) report = (proj_call == 1 .or. mod(proj_call - 1, proj_every) == 0)
    blo = [ r_excise,        r_excise + 0.5_dp, r_excise + 1.0_dp, &
            r_excise + 2.0_dp, r_excise + 4.0_dp ]
    bhi = [ r_excise + 0.5_dp, r_excise + 1.0_dp, r_excise + 2.0_dp, &
            r_excise + 4.0_dp, 1.0e30_dp ]
    bdet = 0.0_dp; bsc = 0.0_dp; btr = 0.0_dp; bcnt = 0
    gdet = -1.0_dp; wi = 0; wk = 0; wi_r = -1.0_dp

    if (report) then
      do k = 1, Nz
        do i = 1, Nx
          if (is_excised(i,k)) cycle
          if (u(i,k,IALPHA) /= u(i,k,IALPHA) .or. u(i,k,IALPHA) > 1.0e10_dp) then
            u(i,k,IALPHA) = lapse_floor
          else if (u(i,k,IALPHA) < lapse_floor) then
            u(i,k,IALPHA) = lapse_floor
          end if
          if (u(i,k,IW) /= u(i,k,IW) .or. u(i,k,IW) < 0.0_dp) then
            u(i,k,IW) = 0.0_dp
          else if (u(i,k,IW) > 1.0_dp) then
            u(i,k,IW) = 1.0_dp
          end if
          ! Sanitize catastrophic NaN/Inf to prevent hard stops; this is a last-resort
          ! local repair (the run is already unhealthy if triggered).
          if (any(u(i,k,:) /= u(i,k,:)) .or. any(abs(u(i,k,:)) > 1.0e30_dp)) then
            write(*,'(A,I0,A,I0,A,I0,A,F10.5,A,F10.5)') &
              '  non-finite state repair at step ', merge(stepnum, -1, present(stepnum)), &
              ' i=', i, ' k=', k, ' x=', xg(i), ' z=', zg(k)
            u(i,k,:) = 0.0_dp
            u(i,k,IALPHA) = 1.0_dp
            u(i,k,IW) = 1.0_dp
            u(i,k,IGXX) = 1.0_dp; u(i,k,IGYY) = 1.0_dp; u(i,k,IGZZ) = 1.0_dp
          end if

          gxx = u(i,k,IGXX); gxy = u(i,k,IGXY); gxz = u(i,k,IGXZ)
          gyy = u(i,k,IGYY); gyz = u(i,k,IGYZ); gzz = u(i,k,IGZZ)
          det = gxx*(gyy*gzz-gyz*gyz) - gxy*(gxy*gzz-gyz*gxz) &
              + gxz*(gxy*gyz-gyy*gxz)
          if (det /= det .or. det <= 0.0_dp) then
            write(*,'(A,ES14.6,A,6(1X,ES14.6))') &
              'Conformal metric repair det=', det, ' components=', &
              gxx, gxy, gxz, gyy, gyz, gzz
            if (present(stepnum)) then
              write(*,'(A,I0,A,I0,A,I0,A,F10.5,A,F10.5)') &
                '  repaired at step ', stepnum, ' i=', i, ' k=', k, &
                ' x=', xg(i), ' z=', zg(k)
            end if
            ! Diagonal shift to restore SPD, then renormalize det to 1.
            block
              real(dp) :: delta, det2
              integer :: iter
              delta = 1.0e-6_dp
              det2 = det
              do iter = 1, 60
                gxx = gxx + delta; gyy = gyy + delta; gzz = gzz + delta
                det2 = gxx*(gyy*gzz-gyz*gyz) - gxy*(gxy*gzz-gyz*gxz) &
                     + gxz*(gxy*gyz-gyy*gxz)
                if (det2 == det2 .and. det2 > 0.0_dp) exit
                delta = delta * 10.0_dp
              end do
              if (.not. (det2 == det2 .and. det2 > 0.0_dp)) then
                gxx = 1.0_dp; gxy = 0.0_dp; gxz = 0.0_dp
                gyy = 1.0_dp; gyz = 0.0_dp; gzz = 1.0_dp
                det2 = 1.0_dp
                u(i,k,IAXX) = 0.0_dp; u(i,k,IAXY) = 0.0_dp; u(i,k,IAXZ) = 0.0_dp
                u(i,k,IAYY) = 0.0_dp; u(i,k,IAYZ) = 0.0_dp; u(i,k,IAZZ) = 0.0_dp
              end if
              det = det2
            end block
          end if

          scale = det**(-1.0_dp/3.0_dp)
          rr = sqrt(kerr_radius_squared(xg(i), zg(k)))
          bi = 0
          do nb = 1, NBIN
            if (rr >= blo(nb) .and. rr < bhi(nb)) bi = nb
          end do
          cbin = 0
          if (bi > 0) then
            cbin = bi
            bcnt(bi) = bcnt(bi) + 1
            bdet(bi) = max(bdet(bi), abs(det - 1.0_dp))
            bsc(bi)  = max(bsc(bi),  abs(scale - 1.0_dp))
          end if
          if (abs(det - 1.0_dp) > gdet) then
            gdet = abs(det - 1.0_dp); wi = i; wk = k; wi_r = rr
          end if
          u(i,k,IGXX) = scale*gxx; u(i,k,IGXY) = scale*gxy
          u(i,k,IGXZ) = scale*gxz; u(i,k,IGYY) = scale*gyy
          u(i,k,IGYZ) = scale*gyz; u(i,k,IGZZ) = scale*gzz

          ginv(1,1) = u(i,k,IGYY)*u(i,k,IGZZ)-u(i,k,IGYZ)**2
          ginv(1,2) = u(i,k,IGXZ)*u(i,k,IGYZ)-u(i,k,IGXY)*u(i,k,IGZZ)
          ginv(1,3) = u(i,k,IGXY)*u(i,k,IGYZ)-u(i,k,IGXZ)*u(i,k,IGYY)
          ginv(2,2) = u(i,k,IGXX)*u(i,k,IGZZ)-u(i,k,IGXZ)**2
          ginv(2,3) = u(i,k,IGXY)*u(i,k,IGXZ)-u(i,k,IGXX)*u(i,k,IGYZ)
          ginv(3,3) = u(i,k,IGXX)*u(i,k,IGYY)-u(i,k,IGXY)**2
          ginv(2,1) = ginv(1,2); ginv(3,1) = ginv(1,3); ginv(3,2) = ginv(2,3)

          A = 0.0_dp
          A(1,1) = u(i,k,IAXX); A(1,2) = u(i,k,IAXY); A(1,3) = u(i,k,IAXZ)
          A(2,1) = A(1,2); A(2,2) = u(i,k,IAYY); A(2,3) = u(i,k,IAYZ)
          A(3,1) = A(1,3); A(3,2) = A(2,3); A(3,3) = u(i,k,IAZZ)
          trace_A = sum(ginv*A)
          if (cbin > 0) btr(cbin) = max(btr(cbin), abs(trace_A))
          A = A - (trace_A/3.0_dp) * reshape([ &
            u(i,k,IGXX), u(i,k,IGXY), u(i,k,IGXZ), &
            u(i,k,IGXY), u(i,k,IGYY), u(i,k,IGYZ), &
            u(i,k,IGXZ), u(i,k,IGYZ), u(i,k,IGZZ) ], [3,3])
          u(i,k,IAXX) = A(1,1); u(i,k,IAXY) = A(1,2); u(i,k,IAXZ) = A(1,3)
          u(i,k,IAYY) = A(2,2); u(i,k,IAYZ) = A(2,3); u(i,k,IAZZ) = A(3,3)
        end do
      end do
    else
      !$omp parallel do collapse(2) default(shared) &
      !$omp& private(i,k,gxx,gxy,gxz,gyy,gyz,gzz,det,scale,ginv,A,trace_A) &
      !$omp& schedule(static)
      do k = 1, Nz
        do i = 1, Nx
          if (is_excised(i,k)) cycle
          if (u(i,k,IALPHA) /= u(i,k,IALPHA) .or. u(i,k,IALPHA) > 1.0e10_dp) then
            u(i,k,IALPHA) = lapse_floor
          else if (u(i,k,IALPHA) < lapse_floor) then
            u(i,k,IALPHA) = lapse_floor
          end if
          if (u(i,k,IW) /= u(i,k,IW) .or. u(i,k,IW) < 0.0_dp) then
            u(i,k,IW) = 0.0_dp
          else if (u(i,k,IW) > 1.0_dp) then
            u(i,k,IW) = 1.0_dp
          end if
          ! Sanitize catastrophic NaN/Inf to prevent hard stops; this is a last-resort
          ! local repair (the run is already unhealthy if triggered).
          if (any(u(i,k,:) /= u(i,k,:)) .or. any(abs(u(i,k,:)) > 1.0e30_dp)) then
            !$omp critical(proj_repair)
            write(*,'(A,I0,A,I0,A,I0,A,F10.5,A,F10.5)') &
              '  non-finite state repair at step ', merge(stepnum, -1, present(stepnum)), &
              ' i=', i, ' k=', k, ' x=', xg(i), ' z=', zg(k)
            !$omp end critical(proj_repair)
            u(i,k,:) = 0.0_dp
            u(i,k,IALPHA) = 1.0_dp
            u(i,k,IW) = 1.0_dp
            u(i,k,IGXX) = 1.0_dp; u(i,k,IGYY) = 1.0_dp; u(i,k,IGZZ) = 1.0_dp
          end if

          gxx = u(i,k,IGXX); gxy = u(i,k,IGXY); gxz = u(i,k,IGXZ)
          gyy = u(i,k,IGYY); gyz = u(i,k,IGYZ); gzz = u(i,k,IGZZ)
          det = gxx*(gyy*gzz-gyz*gyz) - gxy*(gxy*gzz-gyz*gxz) &
              + gxz*(gxy*gyz-gyy*gxz)
          if (det /= det .or. det <= 0.0_dp) then
            !$omp critical(proj_repair)
            write(*,'(A,ES14.6,A,6(1X,ES14.6))') &
              'Conformal metric repair det=', det, ' components=', &
              gxx, gxy, gxz, gyy, gyz, gzz
            if (present(stepnum)) then
              write(*,'(A,I0,A,I0,A,I0,A,F10.5,A,F10.5)') &
                '  repaired at step ', stepnum, ' i=', i, ' k=', k, &
                ' x=', xg(i), ' z=', zg(k)
            end if
            !$omp end critical(proj_repair)
            ! Diagonal shift to restore SPD, then renormalize det to 1.
            block
              real(dp) :: delta, det2
              integer :: iter
              delta = 1.0e-6_dp
              det2 = det
              do iter = 1, 60
                gxx = gxx + delta; gyy = gyy + delta; gzz = gzz + delta
                det2 = gxx*(gyy*gzz-gyz*gyz) - gxy*(gxy*gzz-gyz*gxz) &
                     + gxz*(gxy*gyz-gyy*gxz)
                if (det2 == det2 .and. det2 > 0.0_dp) exit
                delta = delta * 10.0_dp
              end do
              if (.not. (det2 == det2 .and. det2 > 0.0_dp)) then
                gxx = 1.0_dp; gxy = 0.0_dp; gxz = 0.0_dp
                gyy = 1.0_dp; gyz = 0.0_dp; gzz = 1.0_dp
                det2 = 1.0_dp
                u(i,k,IAXX) = 0.0_dp; u(i,k,IAXY) = 0.0_dp; u(i,k,IAXZ) = 0.0_dp
                u(i,k,IAYY) = 0.0_dp; u(i,k,IAYZ) = 0.0_dp; u(i,k,IAZZ) = 0.0_dp
              end if
              det = det2
            end block
          end if

          scale = det**(-1.0_dp/3.0_dp)
          u(i,k,IGXX) = scale*gxx; u(i,k,IGXY) = scale*gxy
          u(i,k,IGXZ) = scale*gxz; u(i,k,IGYY) = scale*gyy
          u(i,k,IGYZ) = scale*gyz; u(i,k,IGZZ) = scale*gzz

          ginv(1,1) = u(i,k,IGYY)*u(i,k,IGZZ)-u(i,k,IGYZ)**2
          ginv(1,2) = u(i,k,IGXZ)*u(i,k,IGYZ)-u(i,k,IGXY)*u(i,k,IGZZ)
          ginv(1,3) = u(i,k,IGXY)*u(i,k,IGYZ)-u(i,k,IGXZ)*u(i,k,IGYY)
          ginv(2,2) = u(i,k,IGXX)*u(i,k,IGZZ)-u(i,k,IGXZ)**2
          ginv(2,3) = u(i,k,IGXY)*u(i,k,IGXZ)-u(i,k,IGXX)*u(i,k,IGYZ)
          ginv(3,3) = u(i,k,IGXX)*u(i,k,IGYY)-u(i,k,IGXY)**2
          ginv(2,1) = ginv(1,2); ginv(3,1) = ginv(1,3); ginv(3,2) = ginv(2,3)

          A = 0.0_dp
          A(1,1) = u(i,k,IAXX); A(1,2) = u(i,k,IAXY); A(1,3) = u(i,k,IAXZ)
          A(2,1) = A(1,2); A(2,2) = u(i,k,IAYY); A(2,3) = u(i,k,IAYZ)
          A(3,1) = A(1,3); A(3,2) = A(2,3); A(3,3) = u(i,k,IAZZ)
          trace_A = sum(ginv*A)
          A = A - (trace_A/3.0_dp) * reshape([ &
            u(i,k,IGXX), u(i,k,IGXY), u(i,k,IGXZ), &
            u(i,k,IGXY), u(i,k,IGYY), u(i,k,IGYZ), &
            u(i,k,IGXZ), u(i,k,IGYZ), u(i,k,IGZZ) ], [3,3])
          u(i,k,IAXX) = A(1,1); u(i,k,IAXY) = A(1,2); u(i,k,IAXZ) = A(1,3)
          u(i,k,IAYY) = A(2,2); u(i,k,IAYZ) = A(2,3); u(i,k,IAZZ) = A(3,3)
        end do
      end do
      !$omp end parallel do
    end if

    if (report) then
      write(*,'(A,I0,A,ES12.4,A,I0,A,I0,A,F8.4)') &
        'PROJ call ', proj_call, '  worst |det-1| = ', gdet, &
        '  at i= ', wi, ' k= ', wk, ' r_KS = ', wi_r
      do nb = 1, NBIN
        if (bcnt(nb) == 0) cycle
        if (bhi(nb) > 1.0e29_dp) then
          write(his,'(A)') '      infinity'
        else
          write(his,'(F6.2)') bhi(nb)
        end if
        write(*,'(A,F6.2,A,A,A,I5,A,ES11.3,A,ES11.3,A,ES11.3)') &
          'PROJ   r_KS in [', blo(nb), ',', his, ')  n=', bcnt(nb), &
          '  |det-1|=', bdet(nb), '  |scale-1|=', bsc(nb), '  |trA|=', btr(nb)
      end do
    end if
  end subroutine project_bssn_constraints

  subroutine invalid_state(reason, i, k, stepnum)
    character(len=*), intent(in) :: reason
    integer, intent(in) :: i, k
    integer, intent(in), optional :: stepnum
    if (present(stepnum)) then
      write(*,'(A,I0,A,I0,A,I0,A,F10.5,A,F10.5)') &
        'Invalid state at step ', stepnum, ' i=', i, ' k=', k, &
        ' x=', xg(i), ' z=', zg(k)
    else
      write(*,'(A,I0,A,I0,A,F10.5,A,F10.5)') &
        'Invalid state at i=', i, ' k=', k, ' x=', xg(i), ' z=', zg(k)
    end if
    error stop reason
  end subroutine invalid_state

  subroutine report_bad(label, arr, stepnum)
    character(len=*), intent(in) :: label
    real(dp), intent(in) :: arr(:,:,:)
    integer, intent(in), optional :: stepnum
    integer :: i, k, v, n1, n2, n3
    logical :: bad

    n1 = size(arr,1); n2 = size(arr,2); n3 = size(arr,3)
    do k = 1, n2
      do i = 1, n1
        do v = 1, n3
          bad = (arr(i,k,v) /= arr(i,k,v))                 ! NaN
          if (.not. bad) bad = (abs(arr(i,k,v)) > 1.0e30_dp)  ! blown-up/Inf-ish
          if (bad) then
            if (present(stepnum)) then
              print '(A,I0,A,A,A,I0,A,I0,A,I0)', " [step ", stepnum, "] first bad value at ", &
                label, ": i=", i, " k=", k, " field=", v
            else
              print '(A,A,A,I0,A,I0,A,I0)', " first bad value at ", label, ": i=", i, " k=", k, &
                " field=", v
            end if
            return
          end if
        end do
      end do
    end do
  end subroutine report_bad

end module timestep_mod
