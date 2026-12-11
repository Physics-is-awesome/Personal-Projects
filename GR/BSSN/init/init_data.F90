module initial_data_mod
  use kinds_mod, only: dp
  use params_mod, only: Nx, Nz, dx, dy, dz, bh_mass, bh_spin, &
                         bh_center_x, bh_center_z, r_excise, &
                         gamma_driver_mode, puncture_lapse_mode, conformal_factor_mode
  use grid_mod, only: xg, zg
  use vars_mod
  use geometry_mod, only: sym3_inverse
  use cartoon_mod, only: get_neighbor
  implicit none
  private
  public :: set_kerr_schild_id, set_puncture_id, compute_conformal_connections
  public :: fill_conformal_connection_boundary
  public :: kerr_schild_point, kerr_schild_adm

contains
  subroutine kerr_schild_point(x, y, z, gij, alpha, beta_lower)
    real(dp), intent(in)  :: x, y, z
    real(dp), intent(out) :: gij(3,3), alpha, beta_lower(3)
    real(dp) :: M, a2, rho2, r2, r, denom, H
    real(dp) :: l(3)
    real(dp), parameter :: floor_ = 1.0e-8_dp

    M = bh_mass
    a2 = bh_spin*bh_spin
    rho2 = x*x + y*y + z*z
    r2 = 0.5_dp*( (rho2 - a2) + sqrt((rho2 - a2)**2 + 4.0_dp*a2*z*z) )
    if (r2 < floor_) r2 = floor_
    r = sqrt(r2)

    denom = r2*r2 + a2*z*z
    if (denom < floor_) denom = floor_
    H = M*r2*r / denom

    l(1) = (r*x + bh_spin*y) / (r2 + a2)
    l(2) = (r*y - bh_spin*x) / (r2 + a2)
    l(3) = z / r

    gij = 0.0_dp
    gij(1,1) = 1.0_dp; gij(2,2) = 1.0_dp; gij(3,3) = 1.0_dp
    gij = gij + 2.0_dp*H*outer(l, l)

    alpha = 1.0_dp / sqrt(1.0_dp + 2.0_dp*H)
    beta_lower = 2.0_dp*H*l
  end subroutine kerr_schild_point
  ! turn metrics into BSSN variables
  subroutine set_kerr_schild_id(u)
    real(dp), intent(inout) :: u(:,:,:)
    integer :: i, k
    real(dp) :: gij(3,3), gijinv(3,3), alpha, beta_upper(3), Kij(3,3)
    real(dp) :: phi, Ktrace, detg, twoH
    real(dp) :: gtij(3,3), Aij(3,3)

    do k = 1, Nz
      do i = 1, Nx
        call kerr_schild_adm(xg(i), 0.0_dp, zg(k), gij, gijinv, alpha, beta_upper, Kij)

        ! --- Conformal factor -------------------------------------------
        ! mode 0 (legacy): phi = (1/12) ln det gamma, so det gamma-tilde = 1.
        !   This is a legal BSSN gauge but it is NOT the conventional choice:
        !   gamma-tilde stays far from flat, and the standard 1+log puncture
        !   construction (in which gamma-tilde -> delta in the punctured
        !   coordinates) cannot be expressed in it.
        !
        ! mode 1 (standard): psi^4 = 1 + 2H, i.e. phi = (1/4) ln(1+2H), the
        !   conventional Kerr-Schild conformal factor used by puncture codes.
        !   gamma-tilde = gamma / psi^4.
        ! -----------------------------------------------------------------
        detg = gij(1,1)*(gij(2,2)*gij(3,3)-gij(2,3)*gij(2,3)) &
             - gij(1,2)*(gij(1,2)*gij(3,3)-gij(2,3)*gij(1,3)) &
             + gij(1,3)*(gij(1,2)*gij(2,3)-gij(2,2)*gij(1,3))
        if (conformal_factor_mode == 1) then
          twoH = detg - 1.0_dp
          if (twoH <= 0.0_dp) twoH = 0.0_dp
          phi = 0.25_dp*log(1.0_dp + twoH)
        else
          phi = log(max(detg, 1.0e-300_dp)) / 12.0_dp
        end if

        gtij = exp(-4.0_dp*phi) * gij
        Ktrace = sum(gijinv * Kij)
        Aij = exp(-4.0_dp*phi) * (Kij - (gij*Ktrace)/3.0_dp)

        u(i,k,IW) = exp(-2.0_dp*phi)
        u(i,k,IGXX) = gtij(1,1); u(i,k,IGXY) = gtij(1,2); u(i,k,IGXZ) = gtij(1,3)
        u(i,k,IGYY) = gtij(2,2); u(i,k,IGYZ) = gtij(2,3); u(i,k,IGZZ) = gtij(3,3)
        u(i,k,IK)   = Ktrace
        u(i,k,IAXX) = Aij(1,1); u(i,k,IAXY) = Aij(1,2); u(i,k,IAXZ) = Aij(1,3)
        u(i,k,IAYY) = Aij(2,2); u(i,k,IAYZ) = Aij(2,3); u(i,k,IAZZ) = Aij(3,3)
        u(i,k,IALPHA) = alpha
        if (puncture_lapse_mode == 1) then
          u(i,k,IALPHA) = puncture_lapse_shape(xg(i), zg(k)) * alpha
        end if
        u(i,k,IBETAX) = beta_upper(1); u(i,k,IBETAY) = beta_upper(2); u(i,k,IBETAZ) = beta_upper(3)
        u(i,k,IGTX) = 0.0_dp; u(i,k,IGTY) = 0.0_dp; u(i,k,IGTZ) = 0.0_dp
        u(i,k,IBX) = 0.0_dp;  u(i,k,IBY) = 0.0_dp;  u(i,k,IBZ) = 0.0_dp
      end do
    end do
  end subroutine set_kerr_schild_id

  ! ---------------------------------------------------------------------------
  ! Puncture shaping factor for the initial lapse.
  !
  !   f(r) = (r^2 - r_excise^2) / (r^2 + r_excise^2)
  !
  ! f = 0 at r = r_excise (so the 1+log lapse reaches zero on the excision
  ! boundary), f -> 1 as r -> infinity, and f' = 0 at r = r_excise, so the lapse
  ! is smooth across the puncture to second order.  It uses the plain grid
  ! radius because the puncture is a property of the Cartesian grid, not of the
  ! Kerr-Schild radial coordinate.
  !
  ! NOTE: this CHANGES the solution.  It is a diagnostic for the gauge-drift
  ! hypothesis, not constraint-satisfying initial data -- expect an O(1)
  ! Hamiltonian-constraint violation at t=0 wherever f differs appreciably
  ! from 1.
  ! ---------------------------------------------------------------------------
  function puncture_lapse_shape(x, z) result(f)
    real(dp), intent(in) :: x, z
    real(dp) :: f, r2
    r2 = (x - bh_center_x)**2 + (z - bh_center_z)**2
    if (r2 <= r_excise*r_excise) then
      f = 0.0_dp
    else
      f = (r2 - r_excise*r_excise) / (r2 + r_excise*r_excise)
    end if
  end function puncture_lapse_shape

  !---------------------------------------------------------------------------
  ! Puncture initial data (conformally flat, Bowen-York).
  !
  ! Conformal factor is regularized as
  !     psi = psi_s + chi,    psi_s = 1 + M/(2r)
  ! so that finite differences are taken of the smooth field chi.  For spin=0,
  ! chi = 0 exactly.  For spin!=0, chi solves the flat-space Hamiltonian
  ! constraint
  !     Delta chi + (1/8) (psi_s + chi)^(-7) Abar^2 = 0,    chi -> 0 at infinity,
  ! with Bowen-York conformal extrinsic curvature (spin S = bh_spin along +z):
  !     Abar_ij = (6/r^3) n_(i eps_j)kl S^k n^l,   Abar^2 = 18 S^2 x^2 / r^8.
  ! At y=0 (Cartoon plane) the only nonzero components are
  !     Abar_xy = 3 S x^2 / r^5,   Abar_yz = 3 S x z / r^5.
  ! The BSSN conformal traceless extrinsic curvature is Atilde_ij = psi^(-6) Abar_ij.
  !---------------------------------------------------------------------------
  subroutine set_puncture_id(u)
    real(dp), intent(inout) :: u(:,:,:)
    integer :: i, k
    real(dp) :: r, psi, psi_s, chi_ik, phi, alpha
    real(dp) :: x, z, Abar_xy, Abar_yz, psi6
    real(dp), parameter :: rfloor = 1.0e-12_dp
    real(dp), allocatable :: chi(:,:)

    allocate(chi(Nx, Nz))
    chi = 0.0_dp

    if (abs(bh_spin) > 0.0_dp) then
      call solve_puncture_chi(chi)
    end if

    do k = 1, Nz
      do i = 1, Nx
        x = xg(i) - bh_center_x
        z = zg(k) - bh_center_z
        r = sqrt(x*x + z*z)

        psi_s = 1.0_dp + bh_mass / (2.0_dp * max(r, rfloor))
        chi_ik = chi(i,k)
        psi = psi_s + chi_ik
        if (psi <= 0.0_dp) psi = max(psi_s, rfloor)

        phi = log(psi)
        alpha = 1.0_dp / (psi*psi)
        if (puncture_lapse_mode == 0) alpha = 1.0_dp

        if (r <= rfloor) then
          u(i,k,IW) = 0.0_dp
        else
          u(i,k,IW) = 1.0_dp / (psi*psi)
        end if
        u(i,k,IGXX) = 1.0_dp; u(i,k,IGXY) = 0.0_dp; u(i,k,IGXZ) = 0.0_dp
        u(i,k,IGYY) = 1.0_dp; u(i,k,IGYZ) = 0.0_dp; u(i,k,IGZZ) = 1.0_dp
        u(i,k,IK)   = 0.0_dp

        ! Bowen-York Atilde_ij = psi^(-6) Abar_ij (flat, conformal).
        Abar_xy = 0.0_dp; Abar_yz = 0.0_dp
        if (abs(bh_spin) > 0.0_dp .and. r > rfloor) then
          Abar_xy = 3.0_dp * bh_spin * x * x / (r**5)
          Abar_yz = 3.0_dp * bh_spin * x * z / (r**5)
        end if
        psi6 = psi**6
        u(i,k,IAXX) = 0.0_dp
        u(i,k,IAXY) = Abar_xy / psi6
        u(i,k,IAXZ) = 0.0_dp
        u(i,k,IAYY) = 0.0_dp
        u(i,k,IAYZ) = Abar_yz / psi6
        u(i,k,IAZZ) = 0.0_dp

        u(i,k,IALPHA) = alpha
        u(i,k,IBETAX) = 0.0_dp; u(i,k,IBETAY) = 0.0_dp; u(i,k,IBETAZ) = 0.0_dp
        u(i,k,IGTX) = 0.0_dp; u(i,k,IGTY) = 0.0_dp; u(i,k,IGTZ) = 0.0_dp
        u(i,k,IBX) = 0.0_dp; u(i,k,IBY) = 0.0_dp; u(i,k,IBZ) = 0.0_dp
      end do
    end do

    deallocate(chi)
  end subroutine set_puncture_id

  !---------------------------------------------------------------------------
  ! Iterative solve for chi = psi - 1 - M/(2r) on the axisymmetric (x,z) grid.
  !
  ! Equation:  Delta chi = S(chi),  S = -(1/8)(psi_s+chi)^(-7) Abar^2
  ! with Abar^2 = 18*S^2*x^2/r^8 (zero at x=0 and at puncture).  Boundary chi=0
  ! on outer domain boundaries; axis regularity at x=0 (i=1); chi=0 at puncture.
  ! Simple damped Jacobi/GS sweep with under-relaxation.
  !---------------------------------------------------------------------------
  subroutine solve_puncture_chi(chi)
    real(dp), intent(inout) :: chi(:,:)
    integer :: i, k, it, ip, kp
    integer, parameter :: max_it = 200000
    real(dp), parameter :: omega = 0.8_dp
    real(dp), parameter :: tol = 1.0e-10_dp
    real(dp) :: x, z, r, psi_s, psi, A2, src
    real(dp) :: chi_xx, chi_zz, chi_x_over_x, lap, chi_new, dchi, max_dchi
    real(dp) :: rfloor

    rfloor = 1.0e-12_dp
    chi = 0.0_dp

    ! Locate puncture grid index (nearest to bh_center).
    ip = 1; kp = 1
    do i = 1, Nx
      if (abs(xg(i) - bh_center_x) < abs(xg(ip) - bh_center_x)) ip = i
    end do
    do k = 1, Nz
      if (abs(zg(k) - bh_center_z) < abs(zg(kp) - bh_center_z)) kp = k
    end do

    do it = 1, max_it
      max_dchi = 0.0_dp
      do k = 2, Nz-1
        do i = 1, Nx-1
          x = xg(i) - bh_center_x
          z = zg(k) - bh_center_z
          r = sqrt(x*x + z*z)

          ! Hold puncture and outer boundaries fixed.
          if (i == ip .and. k == kp) cycle
          if (i == Nx-1+1) cycle  ! never reached; Nx-1 boundary handled below
          if (i == Nx) cycle

          psi_s = 1.0_dp + bh_mass / (2.0_dp * max(r, rfloor))
          psi = psi_s + chi(i,k)
          if (psi <= 0.1_dp * psi_s) psi = 0.1_dp * psi_s

          if (r < rfloor) then
            A2 = 0.0_dp
          else
            A2 = 18.0_dp * bh_spin * bh_spin * x * x / (r**8)
          end if
          src = -0.125_dp * (psi**(-7)) * A2  ! = Delta chi

          ! Axisymmetric flat Laplacian: d2rho + (1/rho)d1rho + d2z, rho=xg.
          if (i == 1) then
            ! Axis rho=0: (1/rho)d/d_rho chi -> d2/d_rho2 chi, so Delta = 2*d2rho + d2z.
            lap = 4.0_dp * chi(2,k) / (dx*dx) + (chi(1,k+1) + chi(1,k-1)) / (dz*dz)
            chi_new = (lap - src) / (4.0_dp/(dx*dx) + 2.0_dp/(dz*dz))
          else
            ! Delta = (chi_ip-2chi+chi_im)/dx^2 + (chi_ip-chi_im)/(2dx*rho)
            !       + (chi_kp-2chi+chi_km)/dz^2 = src
            lap = (chi(i+1,k) + chi(i-1,k)) / (dx*dx) &
                + (chi(i+1,k) - chi(i-1,k)) / (2.0_dp*dx * xg(i)) &
                + (chi(i,k+1) + chi(i,k-1)) / (dz*dz)
            chi_new = (lap - src) / (2.0_dp/(dx*dx) + 2.0_dp/(dz*dz))
          end if

          chi_new = (1.0_dp - omega) * chi(i,k) + omega * chi_new
          dchi = abs(chi_new - chi(i,k))
          if (dchi > max_dchi) max_dchi = dchi
          chi(i,k) = chi_new
        end do
      end do

      ! Enforce boundaries: chi=0 at outer boundaries and at puncture.
      chi(:,1) = 0.0_dp; chi(:,Nz) = 0.0_dp
      chi(Nx,:) = 0.0_dp
      chi(ip,kp) = 0.0_dp

      if (max_dchi < tol) exit
    end do
    if (max_dchi >= tol) then
      print '(A,I0,A,ES12.4)', 'WARNING: solve_puncture_chi did not converge in ', &
        max_it, ' iterations, max_dchi=', max_dchi
    end if
  end subroutine solve_puncture_chi



  ! compute conformal connections via contracting the derivatives of the inverse metric
  subroutine compute_conformal_connections(u)
    real(dp), intent(inout) :: u(:,:,:)
    integer :: i, k
    real(dp) :: gxp(3,3), gxm(3,3), gyp(3,3), gym(3,3), gzp(3,3), gzm(3,3)
    real(dp) :: ginvxp(3,3), ginvxm(3,3), ginvyp(3,3), ginvym(3,3), ginvzp(3,3), ginvzm(3,3)
    real(dp) :: dginv(3,3,3), Gt(3)
    real(dp) :: det, ginv0(3,3), dphix, dphiz, gbar(3)
    real(dp) :: vp(NVARS), vm(NVARS)

    do k = 2, Nz - 1
      do i = 1, Nx - 1
        vp = get_neighbor(u, i, k,  1, 0, 0.0_dp); gxp = pack_g(vp)
        vm = get_neighbor(u, i, k, -1, 0, 0.0_dp); gxm = pack_g(vm)
        vp = get_neighbor(u, i, k,  0, 1, 0.0_dp); gzp = pack_g(vp)
        vm = get_neighbor(u, i, k,  0,-1, 0.0_dp); gzm = pack_g(vm)
        vp = get_neighbor(u, i, k,  0, 0, dy);     gyp = pack_g(vp)
        vm = get_neighbor(u, i, k,  0, 0,-dy);     gym = pack_g(vm)

        call sym3_inverse(gxp, ginvxp, det); call sym3_inverse(gxm, ginvxm, det)
        call sym3_inverse(gyp, ginvyp, det); call sym3_inverse(gym, ginvym, det)
        call sym3_inverse(gzp, ginvzp, det); call sym3_inverse(gzm, ginvzm, det)

        dginv(1,:,:) = (ginvxp - ginvxm) / (2.0_dp*dx)
        dginv(2,:,:) = (ginvyp - ginvym) / (2.0_dp*dy)
        dginv(3,:,:) = (ginvzp - ginvzm) / (2.0_dp*dz)

        Gt(1) = -(dginv(1,1,1) + dginv(2,1,2) + dginv(3,1,3))
        Gt(2) = -(dginv(1,2,1) + dginv(2,2,2) + dginv(3,2,3))
        Gt(3) = -(dginv(1,3,1) + dginv(2,3,2) + dginv(3,3,3))

        u(i,k,IGTX) = Gt(1); u(i,k,IGTY) = Gt(2); u(i,k,IGTZ) = Gt(3)

        ! ---------------------------------------------------------------------
        ! Gamma-driver variable initialisation.
        !
        ! Legacy mode (gamma_driver_mode == 0): IBX/IBY/IBZ are left at zero,
        ! exactly as this code has always done.  That is inconsistent with
        ! d_t beta^a = (3/4) Gbar^a, but changing it on its own makes the run
        ! WORSE (inner-boundary failure at step 14055 instead of 18285):
        ! the legacy driver is d_t Gbar = RHS_Gam - eta*Gbar, so a correctly
        ! sized Gbar ~ 1.5 immediately gets damped at rate eta=2 and destroys
        ! the shift.  The two fixes have to go together.
        !
        ! Puncture mode (gamma_driver_mode == 1): initialise the BARRED
        ! connection
        !
        !     Gbar^a = Gtilde^a + gtilde^{ab} d_b phi
        !
        ! which is what the puncture driver actually acts on.  phi is even in
        ! the Cartesian y direction by construction, so d_y phi vanishes on the
        ! stored plane and only the x and z derivatives enter.
        ! ---------------------------------------------------------------------
        if (gamma_driver_mode == 1) then
          call sym3_inverse(pack_g(u(i,k,:)), ginv0, det)
          block
            real(dp) :: W_ik
            W_ik = max(u(i,k,IW), 1.0e-30_dp)
            vp = get_neighbor(u, i, k,  1, 0, 0.0_dp)
            vm = get_neighbor(u, i, k, -1, 0, 0.0_dp)
            dphix = - (vp(IW) - vm(IW)) / (4.0_dp*dx*W_ik)
            vp = get_neighbor(u, i, k,  0, 1, 0.0_dp)
            vm = get_neighbor(u, i, k,  0,-1, 0.0_dp)
            dphiz = - (vp(IW) - vm(IW)) / (4.0_dp*dz*W_ik)
          end block
          gbar(1) = Gt(1) + ginv0(1,1)*dphix + ginv0(1,3)*dphiz
          gbar(2) = Gt(2) + ginv0(2,1)*dphix + ginv0(2,3)*dphiz
          gbar(3) = Gt(3) + ginv0(3,1)*dphix + ginv0(3,3)*dphiz
          u(i,k,IBX) = gbar(1); u(i,k,IBY) = gbar(2); u(i,k,IBZ) = gbar(3)
        end if
      end do
    end do
  end subroutine compute_conformal_connections

  !---------------------------------------------------------------------------
  ! The main connection loop deliberately covers only i=1..Nx-1,
  ! k=2..Nz-1 (the RHS stencil's interior).  That leaves Gtilde exactly zero
  ! on the outer boundary rows, while the interior value is O(0.01).  The
  ! production RHS differentiates Gtilde across i=Nx-1/i=Nx and therefore
  ! sees an artificial jump of the full interior amplitude, producing a
  ! spurious RHS of order 0.1 in Atilde at the last interior column.  This is
  ! a boundary-value defect, not a bulk discretization error.
  !
  ! Fill only the three outer rows/columns by linear extrapolation from the
  ! two nearest interior points.  This is an interim boundary closure: it is
  ! NOT a characteristic condition and it is not applied during the evolution;
  ! it just makes the initial state consistent before the outgoing boundary
  ! RHS takes over.  A real outer-boundary condition remains Phase-2 work.
  subroutine fill_conformal_connection_boundary(u)
    real(dp), intent(inout) :: u(:,:,:)
    integer :: i, k

    do k = 2, Nz - 1
      u(Nx,k,IGTX:IGTZ) = 2.0_dp*u(Nx-1,k,IGTX:IGTZ) - u(Nx-2,k,IGTX:IGTZ)
    end do
    do i = 1, Nx
      u(i,1,IGTX:IGTZ)  = 2.0_dp*u(i,2,IGTX:IGTZ)  - u(i,3,IGTX:IGTZ)
      u(i,Nz,IGTX:IGTZ) = 2.0_dp*u(i,Nz-1,IGTX:IGTZ) - u(i,Nz-2,IGTX:IGTZ)
    end do
  end subroutine fill_conformal_connection_boundary

  ! outer product
  function outer(u, v) result(M)
    real(dp), intent(in) :: u(3), v(3)
    real(dp) :: M(3,3)
    integer :: p, q
    do p = 1, 3
      do q = 1, 3
        M(p,q) = u(p)*v(q)
      end do
    end do
  end function outer

  ! ADM formulation
  subroutine kerr_schild_adm(x, y, z, gij, gijinv, alpha, beta_upper, Kij)
    real(dp), intent(in)  :: x, y, z
    real(dp), intent(out) :: gij(3,3), gijinv(3,3), alpha, beta_upper(3), Kij(3,3)
    real(dp) :: g0(3,3), bl0(3), a0
    real(dp) :: gxp(3,3), gxm(3,3), gyp(3,3), gym(3,3), gzp(3,3), gzm(3,3)
    real(dp) :: blxp(3), blxm(3), blyp(3), blym(3), blzp(3), blzm(3)
    real(dp) :: dum_a
    real(dp) :: dg(3,3,3)      ! dg(m,a,b) = d_m g_ab
    real(dp) :: dbl(3,3)       ! dbl(m,a)  = d_m beta_lower_a
    real(dp) :: Chr_low(3,3,3), Gam(3,3,3)
    real(dp) :: Dbeta(3,3), det
    real(dp), parameter :: h = 1.0e-4_dp
    integer :: p, q, kk

    call kerr_schild_point(x, y, z, g0, a0, bl0)
    call kerr_schild_point(x+h, y, z, gxp, dum_a, blxp)
    call kerr_schild_point(x-h, y, z, gxm, dum_a, blxm)
    call kerr_schild_point(x, y+h, z, gyp, dum_a, blyp)
    call kerr_schild_point(x, y-h, z, gym, dum_a, blym)
    call kerr_schild_point(x, y, z+h, gzp, dum_a, blzp)
    call kerr_schild_point(x, y, z-h, gzm, dum_a, blzm)

    gij = g0; alpha = a0
    call sym3_inverse(gij, gijinv, det)

    dg(1,:,:) = (gxp - gxm) / (2.0_dp*h)
    dg(2,:,:) = (gyp - gym) / (2.0_dp*h)
    dg(3,:,:) = (gzp - gzm) / (2.0_dp*h)

    dbl(1,:) = (blxp - blxm) / (2.0_dp*h)
    dbl(2,:) = (blyp - blym) / (2.0_dp*h)
    dbl(3,:) = (blzp - blzm) / (2.0_dp*h)

    do kk = 1, 3
      do p = 1, 3
        do q = 1, 3
          Chr_low(kk,p,q) = 0.5_dp*(dg(p,q,kk) + dg(q,p,kk) - dg(kk,p,q))
        end do
      end do
    end do
    do kk = 1, 3
      do p = 1, 3
        do q = 1, 3
          Gam(kk,p,q) = sum(gijinv(kk,:) * Chr_low(:,p,q))
        end do
      end do
    end do

    do p = 1, 3
      do q = 1, 3
        Dbeta(p,q) = dbl(p,q) - sum(Gam(:,p,q) * bl0(:))
      end do
    end do

    Kij = (Dbeta + transpose(Dbeta)) / (2.0_dp*alpha)
    beta_upper = matmul(gijinv, bl0)
  end subroutine kerr_schild_adm


  function pack_g(arr) result(M)
    real(dp), intent(in) :: arr(:)
    real(dp) :: M(3,3)
    M(1,1) = arr(IGXX); M(1,2) = arr(IGXY); M(1,3) = arr(IGXZ)
    M(2,1) = arr(IGXY); M(2,2) = arr(IGYY); M(2,3) = arr(IGYZ)
    M(3,1) = arr(IGXZ); M(3,2) = arr(IGYZ); M(3,3) = arr(IGZZ)
  end function pack_g




end module initial_data_mod
