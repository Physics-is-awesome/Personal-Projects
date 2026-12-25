# GR BSSNOK + GRHD TOV solver

## What this code does

`gr_bssnok_mhd` is a compact axisymmetric Cartoon-coordinate Fortran
prototype. It contains:

- a vacuum BSSNOK evolution with 1+log slicing and a Gamma-driver shift;
- GR hydrodynamics on a fixed Kerr-Schild background;
- a coupled BSSNOK + GRHD evolution;
- a spherical TOV initial-data generator and diagnostic tests.
- an explicitly approximate dynamical Kerr--TOV superposition initializer.

The TOV executable is `src/main_tov.f90`. It integrates the relativistic
Tolman-Oppenheimer-Volkoff equations in Schwarzschild radius, maps the result
to isotropic radius, initializes a conformally-flat BSSN state, and then
advances metric and matter together with classical RK4.

`src/main_kerr_tov.f90` is a separate opt-in driver. It evaluates Kerr-Schild
ADM data about the black-hole center and adds the TOV isotropic conformal
factor (about the star center) to the spatial metric in the same Cartesian
coordinates. The lapse is multiplied and the Kerr-Schild extrinsic curvature
and shift are retained; matter conservatives are rebuilt with this combined
metric. This is a controlled superposition, **not** an exact or
constraint-solved binary initial-data construction. The Kerr--TOV driver now
applies a small, damped Jacobi projection to the conformal factor, using the
finite-difference cylindrical Laplacian, and prints Hamiltonian max/RMS
diagnostics before and after it.

The code is a research prototype, not a production neutron-star code. It
uses finite differences, PLM reconstruction, HLLE fluxes, an atmosphere
fallback, and explicit RK4 time stepping. The TOV and Kerr--TOV drivers use
an evolving characteristic-based CFL timestep; the older vacuum and fixed
background drivers still use a grid-spacing-only timestep.

## Source map

- `src/tov_mod.f90`: TOV RK4 profile integration and isotropic-coordinate
  interpolation.
- `src/tov_id_mod.f90`: maps the profile into BSSN and GRHD variables.
- `src/eos_mod.f90`: ideal-gas EOS used by GRHD, configured from the TOV Γ.
- `src/primitive_recovery_mod.f90`: conservative-to-primitive inversion.
- `src/hydro_rhs_dynamic_mod.f90`: GRHD fluxes and geometric source terms
  using the live metric.
- `src/bssn_rhs_mod.f90`: BSSNOK right-hand side and matter sources.
- `src/coupled_timestep_mod.f90`: four-stage coupled RK4 update.
- `src/main_tov.f90`: coupled TOV run and NaN probe.
- `tests/test_tov.f90`: TOV profile and exterior interpolation sanity check.
- `tests/test_tov_hydro_only.f90`: isolates GRHD from BSSN evolution.
- `tests/test_tov_constraint.f90`: checks the initial Hamiltonian constraint.
- `src/initial_data_mod.f90`: analytic Kerr--Schild ADM data and conformal
  connection initialization.
- `src/kerr_tov_id_mod.f90`: approximate Kerr--TOV superposition initializer.
- `src/constraints_mod.f90`: Hamiltonian diagnostic and prototype conformal
  factor projection.
- `src/matter_source_mod.f90`: converts GRHD primitives into BSSN matter
  source terms.
- `src/matter_source_grid_mod.f90`: builds those sources on the whole grid.
- `src/reconstruction_mod.f90`: limited primitive reconstruction at faces.
- `src/riemann_mod.f90`: relativistic physical fluxes and HLLE flux.
- `src/cartoon_mod.f90` and `src/hydro_cartoon_mod.f90`: axisymmetric
  Cartoon-coordinate ghost values and tensor/vector rotations.
- `src/stencil_mod.f90` and `src/geometry_mod.f90`: finite-difference
  derivatives, conformal geometry, Ricci terms, and metric inverses.
- `src/dissipation_mod.f90`: Kreiss--Oliger dissipation for BSSN variables.
- `src/sommerfeld_mod.f90`: outer BSSN boundary contribution.
- `src/hydro_boundary_mod.f90`: transmissive hydro boundary copying.

## Runtime flow chart

The following is the actual control flow for the coupled TOV and approximate
Kerr--TOV executables. The vacuum and fixed-background programs use subsets of
the same pipeline.

```mermaid
flowchart TD
    A[Process starts] --> B[init_params]
    B --> C[Read GR_* environment overrides]
    C --> D[Compute dx dz dy]
    D --> E[setup_grid: xg zg]
    E --> F{Executable}
    F -->|main| G[set_kerr_schild_id]
    F -->|main_hydro| H[setup_background]
    F -->|main_tov| I[solve_tov]
    F -->|main_kerr_tov| I
    I --> J[set_eos_gamma]
    J --> K{Initial data}
    K -->|TOV| L[set_tov_id]
    K -->|Kerr + TOV| M[set_kerr_tov_id]
    M --> N[compute_conformal_connections]
    N --> O[Hamiltonian diagnostic]
    O --> P[Optional damped conformal-factor projection]
    P --> Q[Recompute conformal connections]
    Q --> R[Report before/after residuals]
    L --> S[Allocate BSSN and hydro arrays]
    R --> S
    G --> T[compute_conformal_connections]
    H --> U[set_atmosphere_id]
    S --> V[Recover primitives]
    U --> V
    T --> W[Time loop]
    V --> W
    W --> X[Compute characteristic CFL]
    X --> Y[Four coupled RK4 stages]
    Y --> Y1[Recover primitives]
    Y1 --> Y2[Build matter sources]
    Y2 --> Y3[Compute BSSN RHS]
    Y3 --> Y4[KO dissipation + Sommerfeld BC]
    Y4 --> Y5[Compute GRHD RHS]
    Y5 --> Y6[Apply hydro boundary to stage]
    Y6 --> Z[Combine RK4 stages]
    Z --> AA[Apply final hydro boundary]
    AA --> AB{More steps?}
    AB -->|yes| X
    AB -->|no| AC[Diagnostics and exit]
```

## State layout and data ownership

The metric/gauge array has shape `(Nx,Nz,NVARS)` with `NVARS=24`.
The indices are defined in `src/vars_mod.f90`:

```text
1       phi = log conformal factor
2..7    conformal metric: gxx gxy gxz gyy gyz gzz
8       K = trace of extrinsic curvature
9..14   trace-free conformal extrinsic curvature Aij
15..17  conformal connection functions Gamma-tilde^i
18      lapse alpha
19..21  shift beta^i
22..24  Gamma-driver shift auxiliaries B^i
```

The GRHD array has shape `(Nx,Nz,5)` and is conservative:

```text
ID       = rho W
ISX..ISZ = covariant momentum density S_i
ITAU     = tau = E - D
```

Primitive recovery produces `(rho, vx, vy, vz, eps)`. Flux routines convert
these primitives back to conservatives using the local spatial metric. The
metric is therefore not a passive array: changing `phi`, the conformal metric,
or the lapse changes primitive recovery, characteristic speeds, fluxes, and
matter sources.

## What happens inside one coupled RK4 stage

`coupled_stage_rhs` in `src/coupled_timestep_mod.f90` performs the following
operations:

1. Recover all hydro primitives from the stage conservative state and the
   stage BSSN metric.
2. Build the Eulerian matter sources \(E, S_i, S_{ij}\).
3. Evaluate the BSSNOK right-hand side, including matter coupling.
4. Add Kreiss--Oliger dissipation and Sommerfeld outer-boundary terms to the
   BSSN RHS.
5. Recompute the GRHD RHS using live metric values, reconstructed face
   primitives, HLLE fluxes, and geometric source terms.
6. Return both RHS arrays to the RK4 driver.

The RK4 temporary hydro states receive transmissive boundary copying between
stages. The metric stages are passed directly to the BSSN RHS, whose boundary
term is evaluated as part of the RHS. After the final RK4 combination, the
hydro boundary is copied again.

## Initial-data modes

### Vacuum Kerr (`main`)

`set_kerr_schild_id` evaluates analytic Kerr--Schild ADM quantities at every
grid point, decomposes them into BSSN variables, and computes the conformal
connection functions by finite differences. This mode has no matter and uses
excision. It is the cleanest test of the BSSN sector.

### Fixed Kerr background (`main_hydro`)

`setup_background` creates a Kerr--Schild background and
`set_atmosphere_id` converts a uniform atmosphere into conservatives using the
background spatial metric. The metric is not evolved. This isolates GRHD,
primitive recovery, reconstruction, fluxes, and hydro boundaries.

### Pure TOV (`main_tov`)

`solve_tov` integrates the TOV ODEs with RK4, stops at a pressure fraction
floor, matches the lapse to exterior Schwarzschild, and rescales the
isotropic radius. `set_tov_id` samples this profile and constructs a
conformally-flat, time-symmetric star. It then evolves both BSSN and GRHD.

### Approximate Kerr--TOV (`main_kerr_tov`)

`set_kerr_tov_id` evaluates Kerr--Schild data around the black-hole center,
samples the TOV profile around the star center, and forms the trial spatial
metric

\[
\gamma_{ij}^{trial} =
\gamma_{ij}^{KS} +
(\psi_\star^4-1)\delta_{ij}.
\]

The lapse is initialized as \(\alpha_{KS}\alpha_\star\), the Kerr shift and
extrinsic curvature are retained, and matter conservatives are rebuilt using
the trial metric. This is a superposition ansatz, not an exact solution of the
constraints.

## Units and defaults

The code uses geometrized units (`G=c=1`). The default TOV parameters in
`main_tov.f90` are:

```text
rho_c = 1.28e-3
K     = 100
Gamma = 2
```

Grid and evolution parameters are in `src/params_mod.f90`. They can be
overridden with environment variables:

```text
GR_NX GR_NZ GR_XMAX GR_ZMAX GR_SPIN GR_CFL GR_NSTEPS GR_OUT_EVERY
GR_REXCISE GR_RHOC
GR_BH_X GR_BH_Z GR_STAR_X GR_STAR_Z
GR_HAM_ITER GR_HAM_OMEGA
```

The default TOV run has `r_excise = 0`, so no stellar interior is frozen.

## Building and running

There is no Makefile in this directory. From the project directory, compile
the TOV driver with GNU Fortran:

```bash
cd /home/ajcason/Coding/Personal-Projects/Fortran/gr_bssnok_mhd
mkdir -p build
gfortran -O2 -Jbuild -Ibuild \
  src/kinds_mod.f90 src/params_mod.f90 src/vars_mod.f90 \
  src/hydro_vars_mod.f90 src/eos_mod.f90 src/grid_mod.f90 \
  src/cartoon_mod.f90 src/stencil_mod.f90 src/geometry_mod.f90 \
  src/riemann_mod.f90 src/primitive_recovery_mod.f90 \
  src/hydro_cartoon_mod.f90 src/reconstruction_mod.f90 \
  src/live_metric_mod.f90 src/tov_mod.f90 src/tov_id_mod.f90 \
  src/hydro_rhs_dynamic_mod.f90 src/matter_source_mod.f90 \
  src/matter_source_grid_mod.f90 src/bssn_rhs_mod.f90 \
  src/dissipation_mod.f90 src/sommerfeld_mod.f90 \
  src/hydro_boundary_mod.f90 src/coupled_timestep_mod.f90 \
  src/constraints_mod.f90 src/main_tov.f90 -o build/main_tov
./build/main_tov
```

Build the opt-in Kerr--TOV driver by adding
`src/kerr_tov_id_mod.f90 src/main_kerr_tov.f90` (after `src/initial_data_mod.f90`
and `src/tov_mod.f90`, respectively) and replacing `main_tov.f90` in the
command. A short run is:

```bash
GR_NX=24 GR_NZ=48 GR_NSTEPS=2 GR_OUT_EVERY=1 ./build/main_kerr_tov
```

The same module list can be used with `src/main.f90` for the vacuum Kerr
driver. The regression programs in `tests/` should be linked against the
modules they exercise:

```bash
gfortran -O2 -Jbuild -Ibuild <module sources> tests/test_tov.f90 \
  -o build/test_tov
./build/test_tov
```

Replace `test_tov.f90` with `test_tov_hydro_only.f90` or
`test_tov_constraint.f90` as needed. `<module sources>` means the module
source list from the TOV command above, excluding its `main_tov.f90`; add
`initial_data_mod.f90` when a test uses Kerr data.

`GR_HAM_ITER` (default 3) and `GR_HAM_OMEGA` (default 0.7) control the
prototype Hamiltonian projection. Set `GR_HAM_ITER=0` to recover the
unprojected superposition.

### Constraint-correction limitations

The correction is a linearized conformal-factor projection
(`Δ δφ = H/8`) with fixed conformal metric, extrinsic curvature, lapse, and
shift. It uses damped Jacobi iterations, holds boundary values fixed, and
clips updates for robustness. It is not a nonlinear Lichnerowicz/CTS solve
and should not be interpreted as converged binary initial data. In
particular, it does **not** solve the momentum constraints: the superposed
Kerr shift/extrinsic curvature and the star's zero velocity are unchanged.
Gauge, boundary, and matter-equilibrium errors therefore remain, and more
iterations cannot remove them. The reported Hamiltonian residual includes the
GRHD rest-energy source recovered from the conserved state; failed primitive
recovery is excluded at that cell.

For debugging, replace `-O2` with:

```bash
-O0 -g -fcheck=all -fbacktrace -ffpe-trap=invalid,zero,overflow
```

Run a short, cheap diagnostic pass with:

```bash
GR_NX=24 GR_NZ=48 GR_NSTEPS=2 GR_OUT_EVERY=1 ./build/main_tov
```

## Debugging workflow

1. Run `test_tov` first. Confirm positive pressure, monotone radius, and
   sensible `alpha`/`psi` outside the surface.
2. Run `test_tov_constraint`. A large matter-subtracted Hamiltonian residual
   means the initial metric/profile mapping is inconsistent before evolution.
3. Run `test_tov_hydro_only`. If this is unstable, BSSN is not the cause.
4. Run `main_tov` with only a few steps and `GR_OUT_EVERY=1`.
5. Track density, lapse, conformal factor, and primitive-recovery failures.
   A NaN in `alpha` usually indicates metric evolution failure; a density or
   pressure failure points to GRHD/EOS recovery.
6. Repeat with smaller `GR_NX`, `GR_NZ`, and `GR_CFL`. The TOV and
   Kerr--TOV drivers now estimate the maximum fluid, light, and gauge
   characteristic speed and use
   `dt = GR_CFL*min(dx,dz)/max_speed` before each coupled step.

## Why the TOV evolution becomes unstable

### Primary bug: inconsistent EOS

`main_tov.f90` calls `solve_tov` with `tov_Gamma = 2`. The TOV profile uses
`p = K rho^Gamma` and computes the specific internal energy consistently with
that Γ. `main_tov` now calls `set_eos_gamma(tov_Gamma)` before constructing
the hydro state, so the GRHD EOS uses the same adiabatic index.

If this configuration is omitted in a new driver, `set_tov_id` writes an
internal energy for one Γ while `prim_to_cons`, `con2prim`, fluxes, and sound
speeds use another. The initialized star is then not hydrostatic under the
evolution equations and can expand or collapse immediately.

### Secondary hazards

- The TOV driver now computes a characteristic CFL speed over the fluid and
  metric fields, including lapse, shift, sound speed, and the faster
  sqrt(2) 1+log gauge mode. The vacuum and fixed-background drivers still use
  the older grid-spacing-only timestep.
- `con2prim` silently replaces failed recovery with the atmosphere state.
  This prevents an immediate stop, but can hide the first unphysical cell and
  inject a large discontinuity. Log the coordinates and conserved state on
  every first recovery failure.
- The coupled RK4 stages apply hydro boundary conditions to temporary matter
  states but do not apply a corresponding explicit metric boundary operation
  between stages. The final metric boundary treatment is supplied through
  the BSSN RHS, so this should be checked when boundary-originating growth is
  observed.
- `tov_lookup` interpolates a profile whose surface is stopped at a pressure
  floor and then switches to vacuum. This creates a finite-resolution surface
  and can seed oscillations; increase `npts` and test surface smoothing after
  the EOS mismatch is fixed.
- The code evolves a nontrivial dynamical BSSN gauge from a conformally-flat,
  zero-shift TOV slice. Gauge transients are expected, but they should not be
  confused with physical stellar instability.

## Recommended validation sequence

1. Make Γ shared between TOV and GRHD.
2. Verify `test_tov_hydro_only` remains bounded for a short run.
3. Compare the initial matter-subtracted Hamiltonian constraint at increasing
   resolution.
4. Use the characteristic-based adaptive timestep and add explicit recovery
   diagnostics when extending a driver.
5. Only then assess physical radial oscillations or collapse by changing
   central density.

## Accuracy boundaries and known limitations

The code's evolution interfaces are reusable, but the initial-data builders
encode specific physical assumptions. A new initial condition must provide
consistent metric, extrinsic curvature, lapse, shift, matter, and boundary
data before it can be evolved meaningfully.

The current implementation does **not** provide:

- a general constraint-solver interface for arbitrary initial arrays;
- a nonlinear Lichnerowicz or conformal-thin-sandwich solve;
- a momentum-constraint solve for the Kerr--TOV superposition;
- orbital momentum or quasi-equilibrium black-hole--star data;
- a conservative atmosphere treatment with mass/energy tracking;
- adaptive mesh refinement;
- guaranteed positivity preservation for all reconstructed states;
- production-quality outer, excision, or stellar-surface boundary conditions;
- magnetic-field evolution despite the historical `mhd` directory name.

The prototype Hamiltonian projection only updates `phi`, while holding the
conformal metric, \(K\), \(A_{ij}\), lapse, shift, boundaries, and hydro
conservatives fixed. It is useful as a diagnostic experiment, but a reduced
Hamiltonian residual does not imply that the full initial data are physically
valid. In particular, the momentum constraints and matter hydrostatic balance
remain unsolved.

The reported Hamiltonian residual is evaluated over an interior stencil
region, not on every boundary point. It includes the matter term
\(16\pi E\) when hydro conservatives are supplied. The stencil excludes
points near the axis and outer boundaries because the direct Ricci calculation
needs multiple neighbor layers.
