# PlanckForce: a custom Einstein Toolkit thorn

Adds an external, non-gravitational 4-force (default magnitude: the Planck
force, F_P = c^4/G ~ 1.2103e44 N) to a GRHydro fluid star, on top of full
dynamical-spacetime evolution (BSSN via McLachlan + GRHydro hydrodynamics).
This is the "full relativistic model" version: unlike a test-particle-in-
fixed-background calculation, the star's own gravity and the spacetime
metric are evolved self-consistently together with the force.

Everything below was checked against the Einstein Toolkit's public
documentation (docs.einsteintoolkit.org, einsteintoolkit.org/thornguide) at
the time this was written, but the thorn itself has NOT been compiled or run
against a real Einstein Toolkit checkout -- I don't have one installed in
this environment. Treat the .ccl files and source as a grounded starting
point, not a guaranteed drop-in; see "Before you trust it" below.

## 1. Install the Einstein Toolkit

```
git clone -b master https://bitbucket.org/simfactory/simfactory2.git simfactory
perl GetComponents --parallel https://bitbucket.org/einsteintoolkit/manifest/raw/ET_2025_05/einsteintoolkit.th
cd Cactus
./simfactory/bin/sim setup-silent
./simfactory/bin/sim build -j$(nproc) --thornlist manifest/einsteintoolkit.th
```

(Adjust the manifest tag to the current release; check einsteintoolkit.org
for the latest.)

## 2. Confirm the baseline works: run the stock TOV star

```
./simfactory/bin/sim create-submit static_tov --parfile=par/static_tov.par --procs=4 --walltime=1:0:0
```

This evolves a 1.4 solar-mass neutron star (BSSN + GRHydro) with no external
force. If this doesn't run cleanly, nothing below will either -- fix this
first.

## 3. Earth-calibrated TOVSolver parameters

TOVSolver takes a central density, a polytropic K and Gamma -- not M and R
directly. I solved (Newtonian Lane-Emden, n=1/Gamma=2 -- valid to
extraordinary precision here since Earth's compactness is ~7e-10, about a
billion times below where GR corrections to the star's *structure* would
matter) for the K, rho_central that reproduce Earth's actual mass and
radius:

| Quantity | SI value | Cactus code units (M_sun=1, G=c=1) |
|---|---|---|
| Gamma | 2.0 | 2.0 |
| rho_central | 1.814e4 kg/m^3 | 2.938e-17 |
| K | 1.725e3 (SI) | 1.185e7 |
| Resulting M | 5.972e24 kg | 3.003e-6 (= M_earth/M_sun, check) |
| Resulting R | 6371 km | -- |

Central pressure this implies, 5.67e11 Pa, lands within a factor of ~1.6 of
Earth's real core pressure (~3.6e11 Pa) -- a reasonable proxy given Earth
isn't really a single polytrope.

**Numerical red flag**: TOVSolver hardwires a regularization constant
`TOV_Tiny = 1e-20` at r=0 to avoid a divide-by-zero. Our target central
density in code units, 2.9e-17, is only about 1500x above that hardwired
floor. The stock TOV star example uses rho_c ~ 1.28e-3 -- fourteen orders
of magnitude above TOV_Tiny. Whether TOVSolver's ODE integrator retains
useful precision three-and-a-bit orders of magnitude above its regularization
scale is genuinely untested territory; watch for a noisy or wrong M/R on
output and consider patching TOV_Tiny smaller in the thorn source if so.

Put these in your parameter file as:
```
TOVSolver::TOV_Gamma       = 2.0
TOVSolver::TOV_K           = 1.185e7
TOVSolver::TOV_Rho_Central[0] = 2.938e-17
```

## 4. Add this thorn

Copy the `PlanckForce/` directory into `arrangements/CactusUsers/` (or your
own arrangement), add `CactusUsers/PlanckForce` to your thornlist, and
rebuild. Add to your parameter file:
```
ActiveThorns = "PlanckForce"
PlanckForce::total_force_newtons = 1.2103099659967772e44
PlanckForce::star_rest_mass_kg   = 5.972e24
PlanckForce::push_direction      = "radial"
```

## 5. Before you trust it

1. **Check the AFTER clause in schedule.ccl.** I named GRHydro's own RHS
   routine `GRHydro_Calc_Update` as a best-effort guess. Grep your local
   `arrangements/EinsteinEvolve/GRHydro/schedule.ccl` for whatever's actually
   scheduled `IN CCTK_MoL_CalcRHS` and fix the AFTER clause so this thorn
   truly runs after GRHydro's own source terms, not before or in an
   undefined order relative to them.
2. **Zero-force sanity check.** Set `total_force_newtons = 0` and confirm you
   get back the ordinary static_tov.par oscillation behavior.
3. **Weak-field validation against the analytic result.** The momentum/energy
   source-term derivation here (see comments in src/PlanckForce.c) is
   standard 3+1 textbook material, but I have not checked it line-by-line
   against GRHydro's actual coded source terms. Run a small test where
   self-gravity is negligible and compare the star's center-of-mass
   trajectory to the flat-spacetime analytic constant-proper-force solution,
   x(tau) = (c^2/a)(cosh(a*tau/c) - 1), a = F/m -- the same solution already
   validated independently in `planck_force_on_earth.py` (the test-particle
   script from earlier in this conversation) by direct numerical
   integration. Agreement is good evidence the sign and alpha-power
   conventions in the source term are right; disagreement tells you which
   term to re-derive.

## 6. The honest feasibility problem

F_P/M_earth ~ 2.0e19 m/s^2 -- Earth reaches beta ~ 0.9 in about 30
picoseconds and moves only millimeters to centimeters in that time (the
force's own relativistic length scale c^2/a is ~4mm). For a 3D AMR run to
*resolve* this rather than just detect gross instability, you'd need:

  - Finest-grid spacing down near that millimeter scale
  - A domain covering the full ~6371 km stellar radius (so refinement
    already needs to span ~9 orders of magnitude, before adding the usual
    buffer zone and outer boundary radii NR runs also need)
  - A Courant-limited timestep dt ~ dx/c ~ 3e-15 s at that finest resolution,
    integrated out to only tens of picoseconds -- i.e. a few thousand
    steps, which is *not* by itself unreasonable, but combined with the
    grid's dynamic range this is a genuinely enormous 3D AMR run, likely at
    or beyond the practical limits of a single-institution HPC allocation,
    and squarely outside the regime GRHydro/TOVSolver/McLachlan have been
    validated on (all built and tested for neutron-star-scale compactness,
    not Earth's).

Two honest ways forward:
  - **Run it anyway at coarse/illustrative resolution**, accepting that the
    millimeter-scale dynamics won't be properly resolved -- useful for
    confirming the code doesn't crash and the qualitative behavior (rapid
    ultra-relativistic runaway, star effectively unbound) shows up, not for
    quantitative trajectory data.
  - **Pick a smaller, still-enormous force** (say 1e-6 to 1e-9 of F_Planck)
    so the relevant length/time scales land somewhere an AMR run can
    actually resolve end to end, if what you want is a properly-resolved,
    trustworthy full-GR trajectory rather than a demonstration that the
    literal Planck force is intractable to resolve.

I'm glad to help set up either version of the parameter file, or to derive
the reduced-force scaling numbers, if you want to go further with this.
