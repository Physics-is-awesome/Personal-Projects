/*
 * PlanckForce.c
 *
 * Adds an external, non-gravitational 4-force of a specified total magnitude
 * (default: the Planck force, F_P = c^4/G) to a GRHydro fluid's momentum and
 * energy source terms, distributed proportional to local rest-mass density.
 *
 * PHYSICS (derived from the standard 3+1 / Valencia-formulation projection of
 * a general stress-energy non-conservation law):
 *
 *   Ordinary GRHydro solves d_t U + d_i F^i(U) = S_geom(U), U = (D, S_j, tau),
 *   assuming grad_mu T^munu = 0 (pure gravity, no external force).
 *
 *   If instead grad_mu T^munu = f^nu (an external 4-force density, satisfying
 *   the orthogonality condition u_mu f^mu = 0 so it does not create rest
 *   mass), the SAME projection procedure that derives S_geom picks up two
 *   extra terms:
 *       Delta S_j   = alpha * sqrt(gamma) * f_j       (f_j = gamma_jk f^k)
 *       Delta tau   = alpha^2 * sqrt(gamma) * f^t
 *   with f^t fixed by the orthogonality condition:
 *       f^t = -(u_i f^i) / u_t
 *   where u_i = W * v_i (v_i = gamma_ij v^j), u_t = W*(-alpha + beta^i v_i).
 *
 *   D (the continuity/rest-mass equation) is untouched: a non-gravitational
 *   force does not create or destroy baryons.
 *
 * VERIFY: this derivation is standard 3+1 textbook material (see e.g. Font,
 * "Numerical Hydrodynamics in General Relativity", Living Rev. Relativity,
 * or Rezzolla & Zanotti, "Relativistic Hydrodynamics", ch. on source terms),
 * but it has NOT been checked here against GRHydro's actual coded source
 * term routine line-by-line, and the overall alpha-power convention can
 * differ by formulation. Before trusting quantitative results:
 *   1) Compile with the force amplitude set to ~0 first and confirm you
 *      recover the unmodified static_tov.par behavior (sanity check the hook
 *      itself does nothing when it shouldn't).
 *   2) Turn the star's self-gravity down to a weak-field / small-mass test
 *      case and compare the resulting center-of-mass trajectory against the
 *      flat-spacetime analytic constant-proper-force (hyperbolic motion)
 *      solution: x(tau) = (c^2/a)(cosh(a*tau/c)-1), a = F/m -- this is the
 *      same solution independently validated in the companion Python script
 *      (planck_force_on_earth.py) using a direct ODE integration. Agreement
 *      there is good evidence the sign/prefactor conventions here are right.
 *
 * UNIT CONVENTION: Cactus/Einstein Toolkit runs in geometrized units with
 * G = c = 1 and (essentially always, by convention of the public par files
 * including static_tov.par) mass measured in solar masses. This routine
 * converts the SI-valued parameters (total_force_newtons, star_rest_mass_kg)
 * into code units internally assuming that convention. If your parameter
 * file uses a different mass unit, change M_SUN_KG below to match it.
 */

#include <math.h>

#include "cctk.h"
#include "cctk_Arguments.h"
#include "cctk_Parameters.h"

/* Physical constants (SI) used only for the unit conversion described above */
#define G_SI      6.674e-11
#define C_SI      2.99792458e8
#define M_SUN_KG  1.989e30

void PlanckForce_AddSource(CCTK_ARGUMENTS)
{
  DECLARE_CCTK_ARGUMENTS;
  DECLARE_CCTK_PARAMETERS;

  /* --- unit conversion: SI Newtons/kg -> code units --- */
  const CCTK_REAL L_unit   = G_SI * M_SUN_KG / (C_SI * C_SI); /* meters */
  const CCTK_REAL M_unit   = M_SUN_KG;                        /* kg     */
  const CCTK_REAL T_unit   = L_unit / C_SI;                   /* s      */
  const CCTK_REAL F_unit   = M_unit * L_unit / (T_unit * T_unit); /* Newtons */

  const CCTK_REAL F_code   = total_force_newtons / F_unit;
  const CCTK_REAL M_code   = star_rest_mass_kg / M_unit;
  const CCTK_REAL amplitude_code = F_code / M_code; /* code-unit force-per-unit-mass */

  const int nx = cctk_lsh[0], ny = cctk_lsh[1], nz = cctk_lsh[2];

  for (int k = 0; k < nz; k++) {
    for (int j = 0; j < ny; j++) {
      for (int i = 0; i < nx; i++) {

        const int ijk = CCTK_GFINDEX3D(cctkGH, i, j, k);

        const CCTK_REAL rho_here = rho[ijk];
        if (rho_here < rho_floor_for_force) continue;

        /* --- local metric --- */
        const CCTK_REAL gxx_ = gxx[ijk], gxy_ = gxy[ijk], gxz_ = gxz[ijk];
        const CCTK_REAL gyy_ = gyy[ijk], gyz_ = gyz[ijk], gzz_ = gzz[ijk];
        const CCTK_REAL alp_ = alp[ijk];
        const CCTK_REAL betax_ = betax[ijk], betay_ = betay[ijk], betaz_ = betaz[ijk];

        const CCTK_REAL detg = gxx_*(gyy_*gzz_-gyz_*gyz_)
                             - gxy_*(gxy_*gzz_-gyz_*gxz_)
                             + gxz_*(gxy_*gyz_-gyy_*gxz_);
        const CCTK_REAL sqrt_detg = sqrt(fmax(detg, 1.0e-300));

        /* --- fluid state --- */
        const CCTK_REAL vx = vel[CCTK_GFINDEX4D(cctkGH,i,j,k,0)];
        const CCTK_REAL vy = vel[CCTK_GFINDEX4D(cctkGH,i,j,k,1)];
        const CCTK_REAL vz = vel[CCTK_GFINDEX4D(cctkGH,i,j,k,2)];
        const CCTK_REAL W  = w_lorentz[ijk];

        /* lower velocity index: v_i = gamma_ij v^j */
        const CCTK_REAL v_x = gxx_*vx + gxy_*vy + gxz_*vz;
        const CCTK_REAL v_y = gxy_*vx + gyy_*vy + gyz_*vz;
        const CCTK_REAL v_z = gxz_*vx + gyz_*vy + gzz_*vz;

        const CCTK_REAL u_x = W*v_x, u_y = W*v_y, u_z = W*v_z;
        const CCTK_REAL beta_dot_v = betax_*v_x + betay_*v_y + betaz_*v_z;
        const CCTK_REAL u_t = W*(-alp_ + beta_dot_v);

        /* --- desired push direction, raw (unnormalized) contravariant --- */
        CCTK_REAL dx, dy, dz;
        if (CCTK_EQUALS(push_direction, "radial")) {
          dx = x[ijk] - star_center_x;
          dy = y[ijk] - star_center_y;
          dz = z[ijk] - star_center_z;
        } else if (CCTK_EQUALS(push_direction, "along_vel")) {
          const CCTK_REAL vmag2 = vx*vx+vy*vy+vz*vz;
          if (vmag2 > 1.0e-30) { dx = vx; dy = vy; dz = vz; }
          else                 { dx = 1.0; dy = 0.0; dz = 0.0; }
        } else { /* "x" default */
          dx = 1.0; dy = 0.0; dz = 0.0;
        }

        const CCTK_REAL dnorm2 = gxx_*dx*dx + gyy_*dy*dy + gzz_*dz*dz
                                + 2.0*gxy_*dx*dy + 2.0*gxz_*dx*dz + 2.0*gyz_*dy*dz;
        const CCTK_REAL dnorm = sqrt(fmax(dnorm2, 1.0e-300));

        /* unit (in the 3-metric) contravariant push direction */
        const CCTK_REAL ex = dx/dnorm, ey = dy/dnorm, ez = dz/dnorm;

        /* --- external force density, contravariant spatial part --- */
        const CCTK_REAL famp = amplitude_code * rho_here;
        const CCTK_REAL fx = famp*ex, fy = famp*ey, fz = famp*ez;

        /* lower spatial index with the 3-metric: f_j = gamma_jk f^k */
        const CCTK_REAL f_x = gxx_*fx + gxy_*fy + gxz_*fz;
        const CCTK_REAL f_y = gxy_*fx + gyy_*fy + gyz_*fz;
        const CCTK_REAL f_z = gxz_*fx + gyz_*fy + gzz_*fz;

        /* orthogonality condition u_mu f^mu = 0 => f^t = -(u_i f^i)/u_t */
        const CCTK_REAL u_dot_f_spatial = u_x*fx + u_y*fy + u_z*fz;
        const CCTK_REAL f_t = (fabs(u_t) > 1.0e-300) ? -u_dot_f_spatial/u_t : 0.0;

        /* --- add to GRHydro's already-computed RHS --- */
        srhs[CCTK_GFINDEX4D(cctkGH,i,j,k,0)] += alp_*sqrt_detg*f_x;
        srhs[CCTK_GFINDEX4D(cctkGH,i,j,k,1)] += alp_*sqrt_detg*f_y;
        srhs[CCTK_GFINDEX4D(cctkGH,i,j,k,2)] += alp_*sqrt_detg*f_z;
        taurhs[ijk] += alp_*alp_*sqrt_detg*f_t;
      }
    }
  }
}
