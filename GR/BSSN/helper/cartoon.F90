module cartoon_mod
  use kinds_mod, only: dp
  use params_mod, only: Nx, dx
  use grid_mod, only: xg
  use vars_mod, only: NVARS, IGXX, IGXY, IGXZ, IGYY, IGYZ, IGZZ, &
                       IAXX, IAXY, IAXZ, IAYY, IAYZ, IAZZ, &
                       IGTX, IGTY, IGTZ, IBETAX, IBETAY, IBETAZ, IBX, IBY, IBZ
  !! Axisymmetric "cartoon" reconstruction: synthesize the full 3-D field at
  !! (X, Y, z) from the stored y=0, x>=0 half-plane by (a) interpolating in
  !! varpi = sqrt(X^2+Y^2) with a 3-point Lagrange polynomial and (b) rotating
  !! the vector/tensor components from the principal frame.
  !!
  !! MEASURED ACCURACY -- read helper/test_stencil_derivs.F90 (decompose,
  !! recon_range) before changing anything here.  Two results, both with
  !! hand-checkable controls:
  !!
  !! (1) THIS MODULE IS NOT THE PROBLEM.  Putting the ANALYTIC off-plane values
  !!     into the same central difference the stencil uses reproduces the
  !!     stencil's y-derivative error to ~1%:
  !!        ghost_dy_err  1.77e-4 / 2.66e-4 / 3.17e-4 / 3.93e-4
  !!        analyticCD_err 1.80e-4 / 2.66e-4 / 3.17e-4 / 3.93e-4
  !!     so the error is the O(dy^2) truncation of the 2-point difference in
  !!     stencil.F90 (d1y = (yp-ym)/(2 dy)), NOT anything the reconstruction
  !!     does.  The per-ghost interpolation error is only ~1e-7 -- four orders
  !!     below the derivative error it feeds.
  !!
  !! (2) The reconstruction would support a HIGHER-ORDER y stencil.  Its error
  !!     grows as y^2 and stays tiny well past what a 4th-order stencil needs:
  !!        y/dx =  1   2   4
  !!        odd  (T_xy)  5e-9  3e-8  1e-7
  !!        even (T_xx) 4e-7  1e-6  3e-6
  !!     At y/dx = 2 the reconstruction contributes ~1e-5 to a y-derivative,
  !!     versus the 3e-4 the present 2nd-order difference contributes.  A 4th-
  !!     order y stencil is therefore available, worth roughly 30x, and would
  !!     then be reconstruction-limited rather than difference-limited.
  !!
  !! DO NOT read (2) as "the y path is why the momentum constraint does not
  !! converge".  A 2nd-order truncation error converges under refinement; it
  !! sets a floor, it cannot produce a plateau.  See the momentum-constraint
  !! note in the Makefile.
  !! At y=0, the rotation formulas give the following transverse principal
  !! identities for x>0.  For a scalar S and z-directed vector Vz,
  !!
  !!     d2_y S  = (d_x S)/x,       d2_y Vz = (d_x Vz)/x.
  !!
  !! For the x-directed vector component and the xy tensor block,
  !!
  !!     d2_y Vx  = (d_x Vx)/x - Vx/x^2,
  !!     d2_y Txx = (d_x Txx)/x + 2(Tyy-Txx)/x^2,
  !!     d2_y Tyy = (d_x Tyy)/x + 2(Txx-Tyy)/x^2.
  !!
  !! The corresponding odd components have zero pure d2_y at the axis plane,
  !! while their first y derivatives carry the rotation couplings, e.g.
  !! d_y Txy=(Txx-Tyy)/x and d_y Tyz=Txz/x.  Any Ricci principal-symbol
  !! derivation on the Cartoon plane must retain these identities; treating
  !! d2_y as an independent normal second derivative produces a false
  !! mismatch with the production geometry operator.
  implicit none
  private
  public :: get_neighbor, get_neighbor_into

contains

  ! Fills `v` with NVARS field values at the logical neighbor of grid point
  ! (i,k), offset by ix_off grid spacings in x, iz_off grid spacings in z
  ! (z is never rotated - it's the symmetry axis - so this is a plain index
  ! shift; caller is responsible for k+iz_off staying in [1,Nz]), and y_val
  ! in the (physical, not gridded) y direction. Interior x-neighbors with
  ! y_val=0 are read directly (exact); everything else (y-ghosts, and the
  ! axis x<0 ghost) goes through the Cartoon radial-interpolation + rotation
  ! machinery, evaluated on row ktarget = k + iz_off.
  subroutine get_neighbor_into(u, i, k, ix_off, iz_off, y_val, v)
    real(dp), intent(in)  :: u(:,:,:)
    integer,  intent(in)  :: i, k, ix_off, iz_off
    real(dp), intent(in)  :: y_val
    real(dp), intent(out) :: v(NVARS)
    real(dp) :: Xtarget
    integer  :: itarget, ktarget

    Xtarget = xg(i) + real(ix_off, dp) * dx
    itarget = i + ix_off
    ktarget = k + iz_off

    if (abs(y_val) < 1.0e-14_dp .and. itarget >= 1 .and. itarget <= Nx) then
      v = u(itarget, ktarget, :)
    else
      v = cartoon_ghost(u, ktarget, Xtarget, y_val)
    end if
  end subroutine get_neighbor_into

  ! Function wrapper kept for compatibility; hot paths should prefer
  ! get_neighbor_into to avoid function-result temporaries.
  function get_neighbor(u, i, k, ix_off, iz_off, y_val) result(v)
    real(dp), intent(in) :: u(:,:,:)
    integer,  intent(in) :: i, k, ix_off, iz_off
    real(dp), intent(in) :: y_val
    real(dp) :: v(NVARS)
    call get_neighbor_into(u, i, k, ix_off, iz_off, y_val, v)
  end function get_neighbor

  ! Synthesizes the field state at physical point (X, Y, z(k)) from the
  ! stored axisymmetric half-plane u(:,k,:) (which lives at y=0, x>=0).
  function cartoon_ghost(u, k, X, Y) result(vout)
    real(dp), intent(in) :: u(:,:,:)
    integer,  intent(in) :: k
    real(dp), intent(in) :: X, Y
    real(dp) :: vout(NVARS)
    real(dp) :: varpi, theta, c, s
    real(dp) :: f(NVARS)

    varpi = sqrt(X*X + Y*Y)
    theta = atan2(Y, X)
    c = cos(theta)
    s = sin(theta)

    f = interp_radial(u, k, varpi)

    ! Scalars: phi, K, alpha (indices not explicitly rotated) are copied as-is.
    vout = f

    ! Vectors (Gamma-tilde^i, beta^i, B^i): rotate (x,y) components.
    call rotate_vec(f(IGTX),   f(IGTY),   c, s, vout(IGTX),   vout(IGTY))
    call rotate_vec(f(IBETAX), f(IBETAY), c, s, vout(IBETAX), vout(IBETAY))
    call rotate_vec(f(IBX),    f(IBY),    c, s, vout(IBX),    vout(IBY))

    ! Tensors (gamma-tilde_ij, A-tilde_ij): full 2-index rotation.
    call rotate_tensor(f(IGXX), f(IGXY), f(IGXZ), f(IGYY), f(IGYZ), f(IGZZ), c, s, &
                        vout(IGXX), vout(IGXY), vout(IGXZ), vout(IGYY), vout(IGYZ), vout(IGZZ))
    call rotate_tensor(f(IAXX), f(IAXY), f(IAXZ), f(IAYY), f(IAYZ), f(IAZZ), c, s, &
                        vout(IAXX), vout(IAXY), vout(IAXZ), vout(IAYY), vout(IAYZ), vout(IAZZ))
  end function cartoon_ghost

  subroutine rotate_vec(Vx, Vy, c, s, Vxp, Vyp)
    real(dp), intent(in)  :: Vx, Vy, c, s
    real(dp), intent(out) :: Vxp, Vyp
    Vxp = c * Vx - s * Vy
    Vyp = s * Vx + c * Vy
  end subroutine rotate_vec

  subroutine rotate_tensor(Txx, Txy, Txz, Tyy, Tyz, Tzz, c, s, &
                            Txxp, Txyp, Txzp, Tyyp, Tyzp, Tzzp)
    real(dp), intent(in)  :: Txx, Txy, Txz, Tyy, Tyz, Tzz, c, s
    real(dp), intent(out) :: Txxp, Txyp, Txzp, Tyyp, Tyzp, Tzzp
    Txxp = c*c*Txx - 2.0_dp*c*s*Txy + s*s*Tyy
    Txyp = c*s*(Txx - Tyy) + (c*c - s*s)*Txy
    Txzp = c*Txz - s*Tyz
    Tyyp = s*s*Txx + 2.0_dp*c*s*Txy + c*c*Tyy
    Tyzp = s*Txz + c*Tyz
    Tzzp = Tzz
  end subroutine rotate_tensor

  ! Quadratic (3-point) Lagrange interpolation of all NVARS fields, at fixed
  ! row k, to target radius varpi along the stored x-grid.
  function interp_radial(u, k, varpi) result(fvals)
    real(dp), intent(in) :: u(:,:,:)
    integer,  intent(in) :: k
    real(dp), intent(in) :: varpi
    real(dp) :: fvals(NVARS)
    integer  :: j
    real(dp) :: x0, x1, x2, L0, L1, L2

    j = floor(varpi / dx) + 1
    if (j < 1) j = 1
    if (j > Nx - 2) j = Nx - 2

    x0 = xg(j); x1 = xg(j+1); x2 = xg(j+2)
    L0 = (varpi - x1) * (varpi - x2) / ((x0 - x1) * (x0 - x2))
    L1 = (varpi - x0) * (varpi - x2) / ((x1 - x0) * (x1 - x2))
    L2 = (varpi - x0) * (varpi - x1) / ((x2 - x0) * (x2 - x1))

    fvals = L0 * u(j, k, :) + L1 * u(j+1, k, :) + L2 * u(j+2, k, :)
  end function interp_radial

end module cartoon_mod
