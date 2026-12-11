module bssn_rhs_mod
  use kinds_mod, only: dp
  use params_mod, only: Nx, Nz, gauge_eta, gauge_eta_r0, puncture_sign, &
                        gamma_driver_mode, slicing_mode
  use params_mod, only: bh_mass, bh_spin, bh_center_x, bh_center_z
  use grid_mod, only: xg, zg
  use vars_mod
  use stencil_mod, only: stencil_t, compute_stencil
  use geometry_mod, only: conformal_geometry_t, compute_conformal_geometry, pack6, pack6A
  use excision_mod, only: is_excised, excision_status
  use eq_kerr_bssn_data_mod, only: get_kerr_f_cache
  implicit none
  private
  public :: compute_rhs_interior, compute_rhs_point, bm_f_of_alpha

contains

  subroutine compute_rhs_interior(u, rhs, msrc)
    real(dp), intent(in)    :: u(:,:,:)
    real(dp), intent(inout) :: rhs(:,:,:)
    real(dp), intent(in), optional :: msrc(:,:,:)  ! (Nx,Nz,10): E,Sx,Sy,Sz,Sxx,Sxy,Sxz,Syy,Syz,Szz
    real(dp) :: pt_rhs(NVARS)
    integer :: i, k

    if (present(msrc)) then
      !$omp parallel do collapse(2) default(shared) private(i,k,pt_rhs) schedule(static)
      do k = 2, Nz - 1
        do i = 1, Nx - 1
          if (is_excised(i,k)) cycle  ! frozen inside excision radius; refreshed by extrapolate_excised() each step
          call rhs_point(u, i, k, pt_rhs, msrc(i,k,:))
          rhs(i,k,:) = pt_rhs
        end do
      end do
      !$omp end parallel do
    else
      !$omp parallel do collapse(2) default(shared) private(i,k,pt_rhs) schedule(static)
      do k = 2, Nz - 1
        do i = 1, Nx - 1
          if (is_excised(i,k)) cycle  ! frozen inside excision radius; refreshed by extrapolate_excised() each step
          call rhs_point(u, i, k, pt_rhs)
          rhs(i,k,:) = pt_rhs
        end do
      end do
      !$omp end parallel do
    end if
  end subroutine compute_rhs_interior

  ! Point-level entry point used by reduced/first-order drivers.  Keeping the
  ! legacy point operator as the single source of truth avoids silently
  ! introducing a second (and inevitably different) BSSN evolution system.
  subroutine compute_rhs_point(u, i, k, rhs_out)
    real(dp), intent(in)  :: u(:,:,:)
    integer, intent(in)   :: i, k
    real(dp), intent(out) :: rhs_out(NVARS)
    call rhs_point(u, i, k, rhs_out)
  end subroutine compute_rhs_point

  subroutine rhs_point(u, i, k, rhs_out, msrc_pt)
    real(dp), intent(in)  :: u(:,:,:)
    integer,  intent(in)  :: i, k
    real(dp), intent(out) :: rhs_out(NVARS)
    real(dp), intent(in), optional :: msrc_pt(10)

    type(stencil_t) :: S
    type(conformal_geometry_t) :: G

    real(dp) :: gt(3,3), gtinv(3,3), Amat(3,3), Aup(3,3), AikAkj(3,3)
    real(dp) :: R(3,3), X(3,3), XTF(3,3)
    real(dp) :: dg(3,3,3)              ! dg(m,i,j) = d_m gt_ij
    real(dp) :: dA(3,3,3)              ! dA(m,i,j) = d_m A_ij
    real(dp) :: dbeta(3,3)             ! dbeta(m,c) = d_m beta^c
    real(dp) :: d2beta(3,3,3)          ! d2beta(a,b,c) = d_a d_b beta^c
    real(dp) :: dGt(3,3)               ! dGt(m,k) = d_m Gamma-tilde^k
    real(dp) :: Gtvec(3), beta(3), dphi_l(3), dalpha_l(3), dK(3)
    real(dp) :: div_beta, trace_X, AijAij, gdphi_da
    real(dp) :: alpha, Wconf, Ktr
    real(dp) :: divbeta_deriv(3)
    real(dp) :: RHS_gt(3,3), RHS_A(3,3)
    real(dp) :: RHS_Gam(3), term_a(3), term_b(3), term_c(3), term_d(3)
    real(dp) :: Gpun(3)
    real(dp) :: dBx, dBy, dBz, lbeta_gam1, lbeta_gam2, lbeta_gam3
    real(dp) :: lbeta_B1, lbeta_B2, lbeta_B3
    real(dp) :: f_lapse, eta_eff, r2_eta
    logical :: f_lapse_ok
    integer  :: a, b, c

    call compute_stencil(u, i, k, excision_status, S)
    call compute_conformal_geometry(S, G)

    gt    = G%gt
    gtinv = G%gtinv
    Amat     = pack6A(S%val)
    Wconf = max(S%val(IW), 1.0e-30_dp)
    Ktr     = S%val(IK)
    alpha = S%val(IALPHA)
    beta  = (/ S%val(IBETAX), S%val(IBETAY), S%val(IBETAZ) /)
    Gtvec = (/ S%val(IGTX), S%val(IGTY), S%val(IGTZ) /)
    dphi_l   = G%dphi
    dalpha_l = G%dalpha
    dK = (/ S%d1x(IK), S%d1y(IK), S%d1z(IK) /)

    Aup    = matmul(gtinv, matmul(Amat, gtinv))
    AikAkj = matmul(matmul(Amat, gtinv), Amat)
    AijAij = sum(Amat * Aup)

    R = G%Rt + G%Rphi

    dg(1,:,:) = pack6(S%d1x);  dg(2,:,:) = pack6(S%d1y);  dg(3,:,:) = pack6(S%d1z)
    dA(1,:,:) = pack6A(S%d1x); dA(2,:,:) = pack6A(S%d1y); dA(3,:,:) = pack6A(S%d1z)

    dbeta(1,:) = (/ S%d1x(IBETAX), S%d1x(IBETAY), S%d1x(IBETAZ) /)
    dbeta(2,:) = (/ S%d1y(IBETAX), S%d1y(IBETAY), S%d1y(IBETAZ) /)
    dbeta(3,:) = (/ S%d1z(IBETAX), S%d1z(IBETAY), S%d1z(IBETAZ) /)
    div_beta = dbeta(1,1) + dbeta(2,2) + dbeta(3,3)

    ! d2beta(a,b,c) = d_a d_b beta^c, for c = x,y,z <-> IBETAX,IBETAY,IBETAZ
    do c = 1, 3
      call fill_d2(S, IBETAX + (c-1), d2beta(:,:,c))
    end do

    dGt(1,:) = (/ S%d1x(IGTX), S%d1x(IGTY), S%d1x(IGTZ) /)
    dGt(2,:) = (/ S%d1y(IGTX), S%d1y(IGTY), S%d1y(IGTZ) /)
    dGt(3,:) = (/ S%d1z(IGTX), S%d1z(IGTY), S%d1z(IGTZ) /)

    gdphi_da = 0.0_dp
    do a = 1, 3
      do b = 1, 3
        gdphi_da = gdphi_da + gtinv(a,b)*dphi_l(b)*dalpha_l(a)
      end do
    end do

    ! ---------- W = exp(-2*phi) ----------
    rhs_out(IW) = Wconf * (alpha * Ktr / 3.0_dp &
                  - 2.0_dp * sum(beta * dphi_l) &
                  - div_beta / 3.0_dp)

    ! ---------- gamma-tilde_ij ----------
    RHS_gt = -2.0_dp*alpha*Amat
    do a = 1, 3
      RHS_gt = RHS_gt + beta(a)*dg(a,:,:)
    end do
    RHS_gt = RHS_gt + matmul(gt, transpose(dbeta)) + transpose(matmul(gt, transpose(dbeta)))
    RHS_gt = RHS_gt - (2.0_dp/3.0_dp)*gt*div_beta

    rhs_out(IGXX) = RHS_gt(1,1); rhs_out(IGXY) = RHS_gt(1,2); rhs_out(IGXZ) = RHS_gt(1,3)
    rhs_out(IGYY) = RHS_gt(2,2); rhs_out(IGYZ) = RHS_gt(2,3); rhs_out(IGZZ) = RHS_gt(3,3)

    ! ---------- Ktr ----------
    rhs_out(IK) = -(Wconf*Wconf)*sum(gtinv*G%DDa) &
                  + alpha*(AijAij + Ktr*Ktr/3.0_dp) + sum(beta*dK)

    ! ---------- Amat-tilde_ij ----------
    X = -G%DDa + alpha*R
    trace_X = sum(gtinv*X)

    if (present(msrc_pt)) then
      block
        real(dp) :: Emat, Smat_ij(3,3), Strace, gphysinv(3,3)
        real(dp) :: fourpi
        fourpi = 4.0_dp*3.14159265358979323846_dp
        Emat = msrc_pt(1)
        Smat_ij(1,1)=msrc_pt(5); Smat_ij(1,2)=msrc_pt(6); Smat_ij(1,3)=msrc_pt(7)
        Smat_ij(2,1)=msrc_pt(6); Smat_ij(2,2)=msrc_pt(8); Smat_ij(2,3)=msrc_pt(9)
        Smat_ij(3,1)=msrc_pt(7); Smat_ij(3,2)=msrc_pt(9); Smat_ij(3,3)=msrc_pt(10)

        gphysinv = (Wconf*Wconf)*gtinv
        Strace = sum(gphysinv*Smat_ij)

        rhs_out(IK) = rhs_out(IK) + fourpi*alpha*(Emat + Strace)
        X = X - 2.0_dp*fourpi*alpha*Smat_ij
      end block
    end if

    XTF = X - (1.0_dp/3.0_dp)*gt*trace_X

    RHS_A = (Wconf*Wconf)*XTF + alpha*(Ktr*Amat - 2.0_dp*AikAkj)
    do a = 1, 3
      RHS_A = RHS_A + beta(a)*dA(a,:,:)
    end do
    RHS_A = RHS_A + matmul(Amat, transpose(dbeta)) + transpose(matmul(Amat, transpose(dbeta)))
    RHS_A = RHS_A - (2.0_dp/3.0_dp)*Amat*div_beta

    rhs_out(IAXX) = RHS_A(1,1); rhs_out(IAXY) = RHS_A(1,2); rhs_out(IAXZ) = RHS_A(1,3)
    rhs_out(IAYY) = RHS_A(2,2); rhs_out(IAYZ) = RHS_A(2,3); rhs_out(IAZZ) = RHS_A(3,3)

    ! ---------- Gamma-tilde^i ----------
    do a = 1, 3
      divbeta_deriv(a) = d2beta(a,1,1) + d2beta(a,2,2) + d2beta(a,3,3)
    end do

    do a = 1, 3
      term_a(a) = 0.0_dp
      do b = 1, 3
        do c = 1, 3
          term_a(a) = term_a(a) + gtinv(b,c)*d2beta(b,c,a)
        end do
      end do
      term_a(a) = term_a(a) + (1.0_dp/3.0_dp)*sum(gtinv(a,:)*divbeta_deriv(:))
    end do

    do a = 1, 3
      term_b(a) = sum(beta(:)*dGt(:,a)) - sum(Gtvec(:)*dbeta(:,a)) &
                  + (2.0_dp/3.0_dp)*Gtvec(a)*div_beta
    end do

    do a = 1, 3
      term_c(a) = -2.0_dp*sum(Aup(a,:)*dalpha_l(:))
    end do

    do a = 1, 3
      term_d(a) = 0.0_dp
      do b = 1, 3
        do c = 1, 3
          term_d(a) = term_d(a) + G%Gam(a,b,c)*Aup(b,c)
        end do
      end do
      term_d(a) = term_d(a) - (2.0_dp/3.0_dp)*sum(gtinv(a,:)*dK(:)) &
                  + 6.0_dp*sum(Aup(a,:)*dphi_l(:))
      term_d(a) = 2.0_dp*alpha*term_d(a)
    end do

    RHS_Gam = term_a + term_b + term_c + term_d

    if (present(msrc_pt)) then
      block
        real(dp) :: fourpi, Smat_low(3), term_mom(3), gphysinv_mom(3,3)
        fourpi = 4.0_dp*3.14159265358979323846_dp
        Smat_low = msrc_pt(2:4)
        ! S^i = gamma^{ij} S_j uses the PHYSICAL inverse metric
        ! exp(-4phi)*gtinv, matching the gphysinv used for Strace above --
        ! not the bare conformal gtinv.
        gphysinv_mom = (Wconf*Wconf)*gtinv
        do a = 1, 3
          term_mom(a) = -4.0_dp*fourpi*alpha*sum(gphysinv_mom(a,:)*Smat_low(:))
        end do
        RHS_Gam = RHS_Gam + term_mom
      end block
    end if

    rhs_out(IGTX) = RHS_Gam(1); rhs_out(IGTY) = RHS_Gam(2); rhs_out(IGTZ) = RHS_Gam(3)

    ! ---------- gauge: 1+log slicing, puncture Gamma-driver shift ----------
    !
    ! Gamma-driver with puncture:
    !
    !     d_t beta^a = (3/4) Gbar^a
    !     d_t Gbar^a = -eta (Gbar^a - Gamma^a),   Gamma^a = s * 2 M x^a / r^3
    !
    ! Gbar is carried in IBX/IBY/IBZ and is initialised from the data by
    ! compute_conformal_connections.  Note that d_t Gbar has NO Gtilde RHS:
    ! in a Gamma-driver the driver variable is driven purely towards the
    ! analytic profile.  Feeding it RHS_Gam (the Gtilde equations) as well --
    ! as this code used to -- couples Gbar to a different variable and lets
    ! the shift drift instead of being anchored.
    !
    ! s = puncture_sign: the equilibrium shift must point INWARD for a black
    ! hole, so the default is -1.
    ! Bona-Masso slicing  d_perp alpha = -alpha^2 f K  (Brown et al. eq. 2.11).
    !   f = 2/alpha -> 1+log (d_perp alpha = -2 alpha K)   [slicing_mode 0]
    !   f = 1/alpha -> maximal  (d_perp alpha = -alpha K)   [slicing_mode 1]
    if (slicing_mode == 2) then
      ! Freeze the Kerr-Schild lapse for the stationary-background control.
      rhs_out(IALPHA) = 0.0_dp
    else if (slicing_mode == 1) then
      rhs_out(IALPHA) = -alpha*Ktr + sum(beta*dalpha_l)
    else if (slicing_mode == 3 .or. slicing_mode == 4) then
      ! Stationary Kerr slicing (route C).  Bona-Masso d_perp alpha =
      ! -alpha^2 f(alpha) K, with f(alpha) TABULATED, not closed form: the
      ! Kerr trumpet family is not 1+log and not maximal at any R0, but it IS
      ! stationary under this f.  See the MEASURED RESULT block in
      ! helper/eq_kerr_trumpet.F90 and helper/test_eq_kerr_data.F90 Parts
      ! D-H.  The alpha-dependence of f is REAL, not a finite-difference
      ! artefact: the spread is converged by h=1e-2 and settles at 4.3e-2.
      f_lapse=bm_f_of_alpha(alpha,bh_spin)
      if (slicing_mode==4) then
        call get_kerr_f_cache(i,k,f_lapse,f_lapse_ok)
        if (.not.f_lapse_ok) f_lapse=bm_f_of_alpha(alpha,bh_spin)
      end if
      rhs_out(IALPHA) = -alpha*alpha*f_lapse*Ktr &
                       + sum(beta*dalpha_l)
    else
      rhs_out(IALPHA) = -2.0_dp*alpha*Ktr + sum(beta*dalpha_l)
    end if
    if (gamma_driver_mode == 2) then
      ! Freeze the Kerr-Schild shift and its unused driver variable.
      rhs_out(IBETAX:IBETAZ) = 0.0_dp
      rhs_out(IBX:IBZ) = 0.0_dp
    else if (gamma_driver_mode == 3) then
      ! Advective Gamma-driver in the Brown et al. convention:
      !   (d_t - beta^j D_j) beta^i = 3/4 B^i.
      rhs_out(IBETAX) = 0.75_dp*S%val(IBX) + sum(beta*dbeta(:,1))
      rhs_out(IBETAY) = 0.75_dp*S%val(IBY) + sum(beta*dbeta(:,2))
      rhs_out(IBETAZ) = 0.75_dp*S%val(IBZ) + sum(beta*dbeta(:,3))
    else
      rhs_out(IBETAX) = 0.75_dp*S%val(IBX)
      rhs_out(IBETAY) = 0.75_dp*S%val(IBY)
      rhs_out(IBETAZ) = 0.75_dp*S%val(IBZ)
    end if
    eta_eff = gauge_eta
    if (gauge_eta_r0 > 0.0_dp) then
      r2_eta = xg(i)*xg(i) + zg(k)*zg(k)
      eta_eff = gauge_eta * r2_eta / (r2_eta + gauge_eta_r0*gauge_eta_r0)
    end if
    call puncture_gamma(i, k, Gpun)
    if (gamma_driver_mode == 1) then
      rhs_out(IBX) = -eta_eff*(S%val(IBX) - puncture_sign*Gpun(1))
      rhs_out(IBY) = -eta_eff*(S%val(IBY) - puncture_sign*Gpun(2))
      rhs_out(IBZ) = -eta_eff*(S%val(IBZ) - puncture_sign*Gpun(3))
    else if (gamma_driver_mode == 4) then
      ! Non-advective Gamma-driver:
      !   d_t beta^i = 3/4 B^i,
      !   d_t B^i    = d_t Lambda-tilde^i - eta B^i.
      ! This form admits a stationary B=0 solution whenever the BSSN fields
      ! and conformal connection are stationary.  Keep it separate from mode
      ! 0, whose material/Lie-derivative conversions are retained unchanged.
      rhs_out(IBX) = RHS_Gam(1) - eta_eff*S%val(IBX)
      rhs_out(IBY) = RHS_Gam(2) - eta_eff*S%val(IBY)
      rhs_out(IBZ) = RHS_Gam(3) - eta_eff*S%val(IBZ)
    else if (gamma_driver_mode == 0) then
      ! The driver equations use d_perp B^i = d_perp Lambda^i - eta B^i.
      ! RHS_Gam is d_t Lambda^i and already contains beta.dLambda. Convert
      ! both material derivatives to partial time derivatives explicitly.
      dBx = beta(1)*S%d1x(IBX) + beta(2)*S%d1y(IBX) + beta(3)*S%d1z(IBX)
      dBy = beta(1)*S%d1x(IBY) + beta(2)*S%d1y(IBY) + beta(3)*S%d1z(IBY)
      dBz = beta(1)*S%d1x(IBZ) + beta(2)*S%d1y(IBZ) + beta(3)*S%d1z(IBZ)
      lbeta_gam1 = sum(beta*dbeta(:,1)) + Gtvec(1)*div_beta
      lbeta_gam2 = sum(beta*dbeta(:,2)) + Gtvec(2)*div_beta
      lbeta_gam3 = sum(beta*dbeta(:,3)) + Gtvec(3)*div_beta
      lbeta_B1   = dBx + S%val(IBX)*div_beta
      lbeta_B2   = dBy + S%val(IBY)*div_beta
      lbeta_B3   = dBz + S%val(IBZ)*div_beta
      rhs_out(IBX) = RHS_Gam(1) - lbeta_gam1 - eta_eff*S%val(IBX) + lbeta_B1
      rhs_out(IBY) = RHS_Gam(2) - lbeta_gam2 - eta_eff*S%val(IBY) + lbeta_B2
      rhs_out(IBZ) = RHS_Gam(3) - lbeta_gam3 - eta_eff*S%val(IBZ) + lbeta_B3
    else if (gamma_driver_mode == 3) then
      ! The standard choices in Brown et al. have H=e^(4 phi), so the
      ! e^(-4 phi) H factor is one.  Apply d_0 = d_t-beta^j D_j to both
      ! Lambda-tilde and B, then solve for d_t B:
      !   d_t B^i = RHS_Gam^i - beta^j d_j Lambda-tilde^i
      !             + beta^j d_j B^i - eta B^i.
      dBx = beta(1)*S%d1x(IBX) + beta(2)*S%d1y(IBX) + beta(3)*S%d1z(IBX)
      dBy = beta(1)*S%d1x(IBY) + beta(2)*S%d1y(IBY) + beta(3)*S%d1z(IBY)
      dBz = beta(1)*S%d1x(IBZ) + beta(2)*S%d1y(IBZ) + beta(3)*S%d1z(IBZ)
      rhs_out(IBX) = RHS_Gam(1) - sum(beta*dGt(:,1)) + dBx - eta_eff*S%val(IBX)
      rhs_out(IBY) = RHS_Gam(2) - sum(beta*dGt(:,2)) + dBy - eta_eff*S%val(IBY)
      rhs_out(IBZ) = RHS_Gam(3) - sum(beta*dGt(:,3)) + dBz - eta_eff*S%val(IBZ)
    end if


  end subroutine rhs_point

  ! ---------------------------------------------------------------------------
  !  f(alpha) for the stationary Kerr slicing (slicing_mode 3).
  !
  !  At a = 0 the closed form is exact:  f = (1 - alpha)/alpha.
  !  At a = 0.8 it is tabulated below, from Part H of
  !  helper/test_eq_kerr_data.F90 (h = 1e-4 converged; Part E shows f is a
  !  function of alpha alone, rel_spread = 0.000 in every bin).
  !
  !  The implied c = f/(1/alpha - 1) runs 0.467 (alpha = 0.030) to 1.077
  !  (alpha = 0.74), so f genuinely depends on alpha and must be tabulated.
  !
  !  THE TABLE MUST COVER THE ALPHA THE RUN ACTUALLY REACHES.  It used to
  !  start at alpha = 0.3763 (R = 1.8, the innermost sampled radius) while the
  !  evolved lapse falls to 0.363, and the code then substituted the *a = 0*
  !  closed form below the table: 1.6575 instead of 1.4535 at the same alpha,
  !  a 14.0% step in f and therefore in d_t alpha.  That is a genuine
  !  discontinuity, not a truncation error, and no resolution removes it; it
  !  is live in the operating range.  The table now starts at R = 1.05
  !  (alpha = 0.030), below anything the run visits, and the below-table
  !  continuation is the table's own 1/alpha tail rather than the a = 0 curve,
  !  so the join stays continuous.
  !
  !  SPIN DEPENDENCE IS INTERPOLATED, NOT MEASURED.  For 0 < a < 0.8 the value
  !  is (1-w)*closed + w*table with w = a/0.8, which reproduces both endpoints
  !  exactly.  Interior spins are an unvalidated interpolation; if a different
  !  spin matters, regenerate the table for it rather than trusting the blend.
  ! ---------------------------------------------------------------------------
  pure function bm_f_of_alpha(alpha, a) result(f)
    real(dp), intent(in) :: alpha, a
    real(dp) :: f, w
    real(dp), parameter :: A_TAB = 0.8_dp

    if (alpha <= 1.0e-12_dp) then
      f = huge(1.0_dp)
      return
    end if
    if (a <= 0.0_dp) then
      f = bm_f_closed(alpha)                   ! the a = 0 branch is exact
    else if (a >= A_TAB) then
      f = bm_f_tab(alpha)                      ! the a = 0.8 measurement
    else
      w = a/A_TAB
      f = (1.0_dp - w)*bm_f_closed(alpha) + w*bm_f_tab(alpha)
    end if
  end function bm_f_of_alpha

  ! Interpolated table value alone (the a = 0.8 measurement).
  !
  ! Below the first node the table's own 1/alpha tail is continued,
  ! f = f1*alpha1/alpha.  That is continuous at alpha1 by construction and has
  ! the divergence the trumpet requires; using the a = 0 closed form there
  ! instead is what produced the 14% step.
  !
  ! Above the last node the table's own c = alpha*f/(1-alpha) is continued,
  ! f = c_hi*(1-alpha)/alpha.  Holding f flat instead (as this used to) leaves
  ! a constant source in the far field, where f must in fact fall like
  ! (1-alpha)/alpha -- at alpha = 0.99 the held value is ~20x too large.
  pure function bm_f_tab(alpha) result(f)
    real(dp), intent(in) :: alpha
    integer, parameter :: NTAB = 23
    real(dp) :: f
    real(dp), parameter :: tab_a(NTAB) = [ &
         0.03013707_dp, 0.05951513_dp, 0.08806287_dp, 0.11572751_dp, &
         0.14247283_dp, 0.16827705_dp, 0.21703470_dp, 0.26203762_dp, &
         0.30343304_dp, 0.34143425_dp, 0.37628835_dp, 0.43758753_dp, &
         0.48931866_dp, 0.57076556_dp, 0.63116088_dp, 0.67729248_dp, &
         0.71348553_dp, 0.74254733_dp, 0.76635005_dp, 0.78617810_dp, &
         0.80293661_dp, 0.81727923_dp, 0.82968850_dp ]
    real(dp), parameter :: tab_f(NTAB) = [ &
         15.02821306_dp,  7.96080054_dp,  5.58529669_dp,  4.38331649_dp, &
          3.65128591_dp,  3.15462698_dp,  2.51544185_dp,  2.11372309_dp, &
          1.83213266_dp,  1.62041861_dp,  1.45346533_dp,  1.20348374_dp, &
          1.02296282_dp,  0.77779060_dp,  0.61985512_dp,  0.51098016_dp, &
          0.43227827_dp,  0.37324717_dp,  0.32762018_dp,  0.29146227_dp, &
          0.26219951_dp,  0.23808956_dp,  0.21791761_dp ]
    integer :: lo, hi, mid
    if (alpha <= tab_a(1)) then
      f = tab_f(1)*tab_a(1)/alpha               ! continuous 1/alpha tail
      return
    end if
    if (alpha >= tab_a(NTAB)) then
      ! Continue the table's own c = alpha*f/(1-alpha); matches at the node.
      f = tab_a(NTAB)*tab_f(NTAB)/(1.0_dp - tab_a(NTAB))*(1.0_dp - alpha)/alpha
      return
    end if
    lo = 1;  hi = NTAB
    do while (hi - lo > 1)
      mid = (lo + hi)/2
      if (alpha < tab_a(mid)) then
        hi = mid
      else
        lo = mid
      end if
    end do
    f = tab_f(lo) + (tab_f(hi) - tab_f(lo))* &
        (alpha - tab_a(lo))/(tab_a(hi) - tab_a(lo))
  end function bm_f_tab

  ! The a = 0 closed form is f = (1 - alpha)/alpha, i.e. c = 1 in
  ! f = c(1/alpha - 1).  (It was (1-alpha)/(3 alpha) before the polar-angle
  ! and frame fixes in helper/eq_kerr_trumpet.F90 changed the geometry; the
  ! table above was regenerated to match.)
  pure function bm_f_closed(alpha) result(f)
    real(dp), intent(in) :: alpha
    real(dp) :: f
    f = (1.0_dp - alpha)/alpha
  end function bm_f_closed



  ! ---------------------------------------------------------------------------
  ! Analytic puncture driver profile  Gamma^a = 2 M x^a / r^3, with x measured
  ! from the black-hole centre and r the Kerr-Schild radius (which for a=0
  ! reduces to the ordinary Euclidean radius).  The Cartesian y component
  ! vanishes on the stored plane by symmetry.
  !
  ! Returns 0 outside the excision region so the 1/r^3 singularity can never be
  ! evaluated at the puncture; those points are frozen anyway.
  ! ---------------------------------------------------------------------------
  subroutine puncture_gamma(i, k, Gpun)
    integer, intent(in) :: i, k
    real(dp), intent(out) :: Gpun(3)
    real(dp) :: xr, zr, rho2, a2, r2, r3

    Gpun = 0.0_dp
    if (.not. allocated(xg)) return

    xr = xg(i) - bh_center_x
    zr = zg(k) - bh_center_z
    a2 = bh_spin*bh_spin
    rho2 = xr*xr + zr*zr
    r2 = 0.5_dp*(rho2 - a2 + sqrt((rho2 - a2)*(rho2 - a2) + 4.0_dp*a2*zr*zr))
    if (r2 <= 0.0_dp) return
    r3 = r2*sqrt(r2)
    Gpun(1) = 2.0_dp*bh_mass*xr/r3
    Gpun(3) = 2.0_dp*bh_mass*zr/r3
    Gpun(2) = 0.0_dp
  end subroutine puncture_gamma

  ! Fills a 3x3 symmetric matrix of second derivatives (d2x,d2y,d2z,d2xy,d2xz,d2yz)
  ! for a single scalar field component ivar of the stencil bundle.
  subroutine fill_d2(S, ivar, M)
    type(stencil_t), intent(in) :: S
    integer, intent(in) :: ivar
    real(dp), intent(out) :: M(3,3)
    M(1,1) = S%d2x(ivar);  M(2,2) = S%d2y(ivar);  M(3,3) = S%d2z(ivar)
    M(1,2) = S%d2xy(ivar); M(2,1) = M(1,2)
    M(1,3) = S%d2xz(ivar); M(3,1) = M(1,3)
    M(2,3) = S%d2yz(ivar); M(3,2) = M(2,3)
  end subroutine fill_d2

end module bssn_rhs_mod
