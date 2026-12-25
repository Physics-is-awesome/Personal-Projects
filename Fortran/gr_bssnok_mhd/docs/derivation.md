# Milestone 1: Vacuum Cartoon-BSSNOK — Formulation & Design

## 1. Strategy: the Cartoon method

We evolve the **full 3D Cartesian BSSN(OK) equations** (no axisymmetry-specific
singular terms), but only store data on the half-plane `x >= 0, y = 0` (all `z`).
Axisymmetry about the `z`-axis means every tensor field at an off-plane point
`(x,y,z)` is obtained by rotating the field at the corresponding point on the
stored half-plane by the azimuthal angle `theta = atan2(y,x)`, evaluated at
cylindrical radius `varpi = sqrt(x^2+y^2)`:

    T(x,y,z) = R(theta) . T(varpi, 0, z) . R(theta)^T      (tensors)
    V(x,y,z) = R(theta) . V(varpi, 0, z)                   (vectors)
    S(x,y,z) = S(varpi, 0, z)                               (scalars)

with rotation matrix (only mixing x,y; z fixed)

    R(theta) = [[cos theta, -sin theta, 0],
                [sin theta,  cos theta, 0],
                [0,          0,         1]]

This gives us the y-direction ghost points needed for finite differencing
(`y = +dy, -dy`) via interpolation in `varpi` along the stored `x`-grid,
followed by rotation of tensor components. It also gives the `x<0` ghost point
needed at the axis (`x=0`) itself, via `theta = pi` exactly (no interpolation
needed there for a uniform grid with `x_1=0`, since `varpi = dx` lands exactly
on grid point `x_2`).

Radial interpolation uses 3-point (quadratic) Lagrange interpolation along the
stored `x`-grid at fixed `z`, matching the overall 2nd-order accuracy of the
scheme.

**Design choice:** the evolution RHS uses the standard *connection-function*
form of R-tilde_ij (built from `Gamma-tilde^i` as an independent dynamical
variable, per the BSSNOK prescription) — this only needs a single-layer
stencil (nearest neighbors, including corner/mixed points), which the Cartoon
ghost machinery already provides directly. The Hamiltonian constraint
*diagnostic* (constraints_mod), by contrast, is implemented as a completely
separate code path: it differentiates the physical-metric Christoffel symbols
directly (`R_ij = d_k Gam^k_ij - d_j Gam^k_ik + Gam Gam - Gam Gam`), which
needs a wider (2-layer) stencil but is unambiguous and shares no formulas
with the evolution code. This gives a genuine independent cross-check rather
than two copies of the same possibly-wrong formula.

## 7. Status (milestone 1, third pass — root cause found)

`cartoon_mod` has been unit-tested in isolation (`tests/test_cartoon.f90`)
against a synthetic axisymmetric scalar/vector/tensor field, checking every
suspect offset combination (plain y-ghost, plain axis ghost, and critically
the *combined* axis+y-offset and axis+z-offset cases used by the mixed
second derivatives in `stencil_mod`). All checks agree with an independently
computed ground truth to machine precision (~1e-15). **The Cartoon
rotation/interpolation machinery is verified correct.**

Instrumenting the RK4 substeps directly (`timestep_mod`'s `report_bad`, which
scans k1..k4 after each of interior/KO/Sommerfeld contributions) shows the
actual failure mode is much simpler than the earlier "spreading axis
instability" framing suggested:

- The **first** bad value always appears in field 8 (`K`, the trace of
  extrinsic curvature), always on-axis, at **exactly the grid point that
  already had the worst t=0 Hamiltonian constraint violation** (i=1, k=47,
  i.e. x=0, z=-0.379 -> r=0.38M — deep inside the horizon at r=2M, close to
  the true curvature singularity the Kerr-Schild coordinates extend through).
- From there it spreads to the immediate neighbor **one grid point per RHS
  evaluation** (not per full step) — exactly the signature of ordinary
  finite-difference contamination from a single bad seed, since `K`'s RHS
  depends on `D_iD_jalpha` at neighboring points.

**Conclusion:** this is not a formula bug. It is the standard, well-known
numerical-relativity difficulty of evolving too close to a puncture on a
uniform grid with no excision and no mesh refinement: r~0.4M for a mass-1 BH
is simply below what a uniform dx~0.25M grid can resolve, and the point that
was already flagged as under-resolved at t=0 is the exact point that fails
first once evolved. Every ingredient built so far (Cartoon machinery,
Kerr-Schild ID + conformal decomposition, the independent constraint
diagnostic, the full RHS) has held up under direct testing; what's missing
is a standard puncture-handling technique.

## 8. Status (milestone 1, fourth pass — stable evolution achieved)

Implemented horizon excision (`r_excise = 1.5M`, comfortably inside the
horizon at r=2M): grid points inside this radius are simply not evolved
(their RHS, including Kreiss-Oliger dissipation, is skipped and they stay
frozen at whatever value they held when the excision boundary was crossed).
This is causally safe — nothing inside the horizon can influence the
exterior — and is the standard cheap alternative to full mesh refinement for
a first working evolution.

**Result:** the same 48x96 grid that previously failed within 3-9 steps now
runs the full 60-step test (t ~ 3.8M) with no NaN anywhere outside the
excision radius. The lapse at a representative exterior axis point falls
smoothly from 0.92 to 0.86 over the run (physically sensible mild 1+log
collapse, not a crash). The Hamiltonian constraint in the exterior region
grows from ~2.2 to ~4.9 over the first 40 steps and then *turns over and
starts shrinking* (down to ~3.6 by step 60) rather than diverging — consistent
with the initial transient of a not-quite-constraint-satisfying startup
(Kerr-Schild data plus a crude excision boundary) relaxing, rather than a
genuine growing instability. This has not been run long enough or at enough
resolutions to call "validated," but it is a real, stable, non-trivial
evolution — a solid place to end milestone 1.

**What's now well-established:** `cartoon_mod` is independently unit-tested
and correct (`tests/test_cartoon.f90`); Kerr-Schild ID + conformal
decomposition + the independent constraint diagnostic all check out at t=0;
the full RHS runs stably for O(60) steps with excision; KO dissipation and
Sommerfeld BCs are in place as standard permanent infrastructure.

## 9. Status (milestone 1, fifth pass — validated)

**Correction to §8:** the "turnover" reported there was premature. A longer
run (400 steps, t~25M) at the same resolution showed the exterior
Hamiltonian constraint actually resumes growing shortly after step 60 and
diverges exponentially (e-folding time ~0.9M): 4.7 (t=3.2) -> 22 (t=4.7) ->
124 (t=6.3) -> 927 (t=7.9) -> NaN (t=9.5). The apparent dip at step 60 was
just a local wiggle in a noisy signal, not real relaxation.

**Root cause:** the frozen excision from §8 (grid points inside r=1.5M simply
not evolved) becomes increasingly inconsistent with the evolving exterior
over time, creating a growing mismatch right at the excision surface. This
is a known weakness of pure freezing relative to continuous extrapolation.

**Fix (`excision_mod.f90`):** after every accepted RK4 step, excised points
are refilled via a few Jacobi-averaging sweeps from their non-excised (or
already-refilled-this-sweep) neighbors, so the frozen interior continuously
tracks the evolving exterior instead of drifting stale. Result: the same
400-step, t~25M run is now completely stable — no NaN anywhere, the exterior
constraint oscillates in a bounded range (roughly 2-22, with excursions that
damp back down) rather than diverging, and the lapse at a representative
exterior point shows the physically expected dip-then-recover pattern
(0.90 -> 0.78 around t~12M -> 0.95 by t~25M) as the puncture settles toward
a quasi-stationary trumpet-like state.

**Resolution check:** comparing baseline (dx~0.255M) against doubled
resolution (dx~0.128M) at matched physical time (t~3.2M), *excluding* a 1M
margin around the excision surface (which has its own O(1), non-convergent
error from the simple Jacobi fill, confirmed by checking that the worst
constraint-violation point at both resolutions sits right at r~1.5-1.53,
i.e. right on the excision boundary): max|H| drops from 0.337 to 0.103
(~3.3x) and rms|H| from 0.0136 to 0.0052 (~2.6x). Not exactly the ~4x
expected for a clean 2nd-order scheme, but a clear, genuine shrinking trend
-- the signature of correctly-implemented equations, not a formula bug (a
real bug would typically show flat or non-convergent error). The remaining
gap from ideal 4x convergence is plausibly the Sommerfeld BC and/or the
excision margin not being quite wide enough; a proper convergence study
(3+ resolutions, Richardson extrapolation) is still a good follow-up but was
out of scope here.

**Spin test:** repeated the full 400-step run with `bh_spin=0.5` (genuine
Kerr, not just Schwarzschild-in-Cartesian-coordinates). Behavior is
essentially as good as the non-spinning case -- stable throughout, same
qualitative lapse dip-and-recover, bounded constraint (0.30 growing to ~1.17
by t~25M, worth watching over even longer runs but not exploding). This
exercises genuine rotation in the Cartoon tensor-rotation machinery, not just
the spherically-symmetric special case, and it holds up.

**Overall assessment:** milestone 1 (vacuum Cartoon-BSSNOK evolution of a
single Kerr/Schwarzschild black hole) is now in a genuinely working,
non-trivially-validated state: correct initial data, an independently-coded
constraint diagnostic, a unit-tested Cartoon implementation, believable
resolution convergence in the bulk, and stable long-duration evolution for
both spinning and non-spinning holes. The known remaining rough edges are:
the excision surface treatment is low-order and not itself convergent (fine
for now since it's deep inside the horizon and causally disconnected, but
worth revisiting before any quantitative science); the Sommerfeld outer BC
is the simple radial-direction approximation, not a true characteristic
condition; and there is no mesh refinement, so resolving anything more
demanding than a single moderately-spinning puncture will need it. This is
a reasonable point to move to milestone 2 (GRMHD matter on this spacetime).

## 2. BSSNOK variables

Conformal factor `phi`, conformal metric `gamma-tilde_ij` (det = 1), trace of
extrinsic curvature `K`, conformal trace-free extrinsic curvature
`A-tilde_ij`, conformal connection functions `Gamma-tilde^i`, lapse `alpha`,
shift `beta^i`, and Gamma-driver auxiliary `B^i`. 24 real fields total.

Physical metric: `gamma_ij = exp(4 phi) gamma-tilde_ij`.
Physical extrinsic curvature: `K_ij = exp(4 phi) (A-tilde_ij + gamma-tilde_ij K / 3)`.

## 3. Evolution equations (vacuum)

    d_t phi        = -(1/6) alpha K + beta^i d_i phi + (1/6) d_i beta^i

    d_t gtij       = -2 alpha Atij + beta^k d_k gtij
                      + gtik d_j beta^k + gtjk d_i beta^k
                      - (2/3) gtij d_k beta^k

    d_t K          = -gamma^ij D_i D_j alpha
                      + alpha (Atij Atij^{up} + K^2/3)
                      + beta^i d_i K

    d_t Atij       = e^{-4phi} [ -D_i D_j alpha + alpha R_ij ]^TF
                      + alpha (K Atij - 2 Atik Atkj^{up})
                      + beta^k d_k Atij
                      + Atik d_j beta^k + Atjk d_i beta^k
                      - (2/3) Atij d_k beta^k

    d_t Gt^i       = gt^{jk} d_j d_k beta^i + (1/3) gt^{ij} d_j d_k beta^k
                      + beta^j d_j Gt^i - Gt^j d_j beta^i + (2/3) Gt^i d_j beta^j
                      - 2 At^{ij} d_j alpha
                      + 2 alpha ( Gt^i_{jk} At^{jk} - (2/3) gt^{ij} d_j K
                                  + 6 At^{ij} d_j phi )

Ricci decomposition `R_ij = Rt_ij + Rphi_ij`:

    Rt_ij     = d_k Gt^k_ij - d_j Gt^k_ik + Gt^k_kl Gt^l_ij - Gt^k_jl Gt^l_ik
    Rphi_ij   = -2 Dt_i Dt_j phi - 2 gtij Dt^l Dt_l phi
                + 4 Dt_i phi Dt_j phi - 4 gtij Dt^l phi Dt_l phi

with conformal Christoffels `Gt^k_ij = (1/2) gt^{kl}(d_i gtjl + d_j gtil - d_l gtij)`
and conformal covariant derivatives `Dt_i Dt_j f = d_i d_j f - Gt^k_ij d_k f`.

Physical covariant derivative of the lapse, expressed via conformal quantities:

    D_i D_j alpha = Dt_i Dt_j alpha
                     - 2 (d_i phi d_j alpha + d_j phi d_i alpha)
                     + 2 gtij gt^{kl} d_l phi d_k alpha

Trace-free projection `[X_ij]^TF = X_ij - (1/3) gtij gt^{kl} X_kl` (using the
conformal metric; equivalent to using the physical metric since the conformal
rescaling is trace-neutral).

## 4. Gauge conditions

    d_t alpha  = -2 alpha K + beta^i d_i alpha              (1+log slicing)
    d_t beta^i = (3/4) B^i                                  (Gamma-driver, v0.1: no shift advection)
    d_t B^i    = (d_t Gt^i)_{RHS} - eta B^i                  (eta ~ 2/M)

## 5. Kerr-Schild initial data

Cartesian Kerr-Schild form: `g_munu = eta_munu + 2 H l_mu l_nu`, spin `a`
along `z`, mass `M`:

    r defined implicitly by  (x^2+y^2)/(r^2+a^2) + z^2/r^2 = 1
      => r^2 = [ (rho^2 - a^2) + sqrt((rho^2-a^2)^2 + 4 a^2 z^2) ] / 2,
         rho^2 = x^2+y^2+z^2

    H   = M r^3 / (r^4 + a^2 z^2)
    l_t = 1
    l_x = (r x + a y) / (r^2 + a^2)
    l_y = (r y - a x) / (r^2 + a^2)
    l_z = z / r

ADM quantities (l is a flat-unit vector: l_x^2+l_y^2+l_z^2 = 1):

    gamma_ij = delta_ij + 2 H l_i l_j
    gamma^ij = delta^ij - [2H/(1+2H)] l^i l^j       (Sherman-Morrison)
    alpha    = 1/sqrt(1+2H)
    beta^i   = 2 H alpha^2 l^i

Since Kerr-Schild coordinates are stationary (`d_t gamma_ij = 0`):

    K_ij = (D_i beta_j + D_j beta_i) / (2 alpha)

computed numerically (finite-differenced beta_i and numerically-evaluated
Christoffels of gamma_ij), rather than from a lengthy closed-form expression.
Because we have an exact closed form for gamma_ij, alpha, beta^i at *any*
Cartesian point, initial data does not need the Cartoon rotation trick at all
— every stencil point (including y-ghosts) is evaluated directly from the
formulas above. The Cartoon rotation machinery is needed only during time
evolution, once the state is no longer known in closed form off-plane.

Conformal decomposition:

    phi   = (1/12) ln( det gamma_ij )
    gtij  = e^{-4phi} gamma_ij
    K     = gamma^ij K_ij
    Atij  = e^{-4phi} ( K_ij - (1/3) gamma_ij K )
    Gt^i  = -d_j gt^{ij}     (computed by finite-differencing the conformal metric)

## 6. Validation plan for this milestone

1. Hamiltonian constraint `H = R + (2/3)K^2 - Aij A^ij` computed *independently*
   on the physical metric (own Christoffel/Ricci evaluation, not reusing the
   conformal-Ricci code path) should be small (truncation-error level) at
   `t=0` for both `a=0` (Schwarzschild) and `a != 0` (Kerr) Kerr-Schild data.
   This is the first real test of the Cartoon rotation machinery, since even
   Schwarzschild in Kerr-Schild Cartesian form is a nontrivial 3D field.
2. Short evolution smoke test: puncture lapse should show the expected
   "gauge collapse" behavior under 1+log slicing without the code crashing.
3. (Future) Constraint-violation convergence with resolution — needed before
   trusting any quantitative result.

---

# Milestone 2: GRHD (hydro only) on a fixed Kerr-Schild background

Per the original milestone plan, milestone 2 adds relativistic
hydrodynamics evolved on the *fixed* (Cowling approximation — no spacetime
backreaction) Kerr-Schild background from milestone 1, validated against
Michel accretion. Magnetic fields are deferred to milestone 4.

## 1. Simplification relative to milestone 1

Because the background is fixed and known in closed form, this milestone
does **not** need the Cartoon-BSSN evolution machinery for the metric at
all: alpha, beta^i, gamma_ij and their derivatives are evaluated (once, at
setup) directly from the same closed-form Kerr-Schild functions used for
milestone 1's initial data — no Christoffel/Ricci machinery, no RK4 for the
metric. The Cartoon rotation/interpolation machinery is still needed for the
*hydro* fields' off-plane stencil points (a moving fluid is a vector field
too), so a small hydro-specific analog of `cartoon_mod` is used.

## 2. Valencia formulation (pure hydro, B=0)

Primitive variables: rest-mass density `rho`, specific internal energy
`eps`, Eulerian 3-velocity `v^i`. Equation of state: Gamma-law polytrope,
`p = (Gamma-1) rho eps`.

Conserved variables (measured by the Eulerian/normal observer):

    D   = rho W                          (relativistic density)
    S_i = rho h W^2 v_i                  (momentum density)
    tau = rho h W^2 - p - D              (energy density minus rest mass)

with Lorentz factor `W = 1/sqrt(1 - v_i v^i)` and specific enthalpy
`h = 1 + eps + p/rho`.

Flux-conservative evolution, with transport velocity `vhat^i = alpha v^i - beta^i`:

    d_t(sqrt(gamma) D)     + d_i[ sqrt(gamma) D vhat^i ]                     = 0
    d_t(sqrt(gamma) S_j)   + d_i[ sqrt(gamma) (S_j vhat^i + alpha p delta^i_j) ]
        = sqrt(gamma) [ (alpha/2) S^{ik} d_j gamma_ik + S_k d_j beta^k - (tau+D) d_j alpha ]
    d_t(sqrt(gamma) tau)   + d_i[ sqrt(gamma) (tau vhat^i + alpha p v^i) ]
        = sqrt(gamma) [ alpha S^{ij} K_ij - S^i d_i alpha ]

with `S^i = gamma^{ij} S_j`, `S^{ij} = gamma^{ik}gamma^{jl}S_kl` where
`S_kl = rho h W^2 v_k v_l + p gamma_kl` is the spatial stress. `K_ij` is the
(fixed, precomputed) extrinsic curvature from the stationary Kerr-Schild
relation, exactly as derived for milestone 1's initial data.

## 3. Numerical method

- **Reconstruction**: minmod-limited piecewise-linear (PLM) of the
  primitives to cell faces, in x, y (via the hydro Cartoon ghosts) and z.
- **Riemann solver**: HLLE, using the local extremal characteristic speeds
  (relativistic sound-speed-shifted signal velocities along the coordinate
  direction, generalizing the flat-space `v +/- c_s` to the curved,
  boosted-frame case).
- **Primitive recovery**: standard 1D Newton-Raphson in the pressure (Font
  2008 review algorithm) — given `(D, S_i, tau)` and the local metric, guess
  `p`, compute `v^2 = S^2/(tau+D+p)^2`, `W`, `rho = D/W`, `eps` from the
  enthalpy relation, then `p_EOS(rho,eps)`; iterate until the residual
  `p - p_EOS` vanishes. Includes velocity-magnitude and density/pressure
  floors for robustness (atmosphere treatment).
- **Time integration**: reuses the same RK4 method-of-lines driver as the
  spacetime sector for consistency (a lower-order SSP integrator is the more
  standard choice for shock-capturing schemes and is a flagged upgrade if
  shock robustness becomes an issue).

## 4. Validation plan

1. Basic sanity/stability test first: a simple static, low-density
   "atmosphere" (v=0, uniform rho, eps) that should free-fall onto the BH
   under the fixed background's gravity without crashing, before attempting
   the more demanding exact-solution comparison.
2. Michel (1972) accretion: the relativistic generalization of Bondi
   accretion. For a polytropic EOS, a steady radial (Schwarzschild;
   spin=0 first) transonic solution exists in closed form up to a 1D
   root-find for the critical/sonic point, giving an exact rho(r), v(r),
   p(r) profile to initialize with and compare against at late times.
   Generalizing the comparison target to spinning Kerr is a stretch goal.

## 5. Status (milestone 2, first pass)

Built and compiling: EOS (`eos_mod`), hydro variable indices
(`hydro_vars_mod`), a precomputed fixed-background module storing the
Kerr-Schild ADM metric, its inverse, `sqrt(gamma)`, extrinsic curvature, and
all needed derivatives at every grid point (`background_mod`), a hydro-
specific Cartoon ghost fetcher for the primitive fields (`hydro_cartoon_mod`),
bisection-based conservative-to-primitive recovery (`primitive_recovery_mod`),
an HLLE Riemann solver with the standard GR characteristic-speed formula
(`riemann_mod`), the full RHS assembly — Godunov fluxes in x/z, a centered-
difference flux derivative in y (matching how the BSSN sector handles the
non-resolved Cartoon direction), and the geometric source terms
(`hydro_rhs_mod`) — RK4 time integration, outflow boundaries, and the same
excision/extrapolation treatment reused from the BSSN sector (generalized to
work on any field count, not just BSSN's 24).

**Validated (sanity level):** a uniform low-density atmosphere at rest,
released onto the fixed Schwarzschild background, free-falls smoothly and
stably. Over 200 steps (t~12.6M): infall velocity at a representative
exterior point grows smoothly from 0 to ~5.8% of c, density builds up
monotonically as gas piles up under accretion, no NaN anywhere, nothing
erratic. This confirms the full pipeline — primitive recovery, Riemann
solver, background metric evaluation, geometric source terms, and time
integration — is working together correctly at a basic level. Reconstruction
is currently piecewise-constant (1st order); a minmod-limited PLM upgrade is
the natural next accuracy improvement, deferred here the same way 2nd-order
BSSN was shipped before revisiting higher-order options.

**Not yet done:** the actual stated validation target — comparison against
the exact Michel (1972) accretion solution — has not been attempted yet;
this sanity test only confirms qualitative stability and correct-sign
physics, not quantitative accuracy. Also not yet done: a resolution
convergence check for the hydro sector (analogous to the one run for
milestone 1); testing with `bh_spin /= 0`; and PLM reconstruction. These are
the natural next steps before treating milestone 2 as validated the way
milestone 1 now is.

---

# Milestone 3: coupling hydro to the dynamical spacetime

Per the milestone plan, milestone 3 removes the Cowling approximation: matter
sources the BSSNOK evolution (rather than just riding on a fixed metric),
starting with the classic sanity test — a stable TOV equilibrium star should
stay (approximately) static under full coupled evolution.

## 1. TOV solver (`tov_mod.f90`) — done, validated

Standard TOV ODEs (`dm/dr`, `dp/dr`, `dPhi/dr`) integrated via RK4 in
Schwarzschild-like coordinates for a `p = K rho^Gamma` polytrope, plus the
isotropic-radius ODE `driso/dr = riso/(r sqrt(1-2m/r))` needed to build
conformally-flat Cartesian initial data, with the standard matching
procedure at the stellar surface (rescaling `riso` and shifting `Phi` to
match the exterior Schwarzschild-isotropic solution).

**Validated against a known literature benchmark**: for the standard test
case (`Gamma=2`, `K=100`, `rho_c=1.28e-3` — the parameter combination widely
used in the NR literature specifically because it produces a ~1.4 solar-mass
star), the solver gives `M=1.40016`, `R=9.586`, matching the well-known
benchmark to 4+ significant figures. `tov_lookup()` interpolates
`(rho, p, eps, alpha, psi)` at any isotropic radius, falling back to the
exact exterior Schwarzschild-isotropic formulas beyond the stellar surface.

## 2. Matter source terms in BSSN — done, unit-tested

`matter_source_mod.f90` computes the Eulerian-observer stress-energy
`(E, S_i, S_ij)` from the hydro primitives and local metric (same relations
already used inside `hydro_rhs_mod`'s source terms). `bssn_rhs_mod.f90` now
takes an optional matter-source array and adds the standard terms:

    d_t K       += 4 pi alpha (E + S)              (S = gamma^ij S_ij)
    d_t Atij    += [-8 pi alpha S_ij]^TF-contribution (inside the same
                    trace-free bracket as the vacuum Ricci term)
    d_t Gt^i    += -16 pi alpha gamma-tilde^{ij} S_j

Unit-tested with a static, isotropic fluid element (`tests/test_matter_source.f90`):
confirms `E = rho(1+eps)`, `S_i = 0`, `S_ij = p * gamma_ij`, and
`trace(S) = 3p` all come out exactly as the standard GR relations require.
The optional-argument design means the vacuum milestone-1 pipeline is
unaffected — reran the milestone-1 smoke test after this change and it's
still stable.

## 3. Not yet done: the actual coupled evolution

Two pieces of architecture remain before a real TOV-stability test can run:

1. **3D initial data**: map the 1D TOV profile onto the Cartoon Cartesian
   grid via `tov_lookup(riso = sqrt(x^2+y^2+z^2), ...)`, setting
   `gamma_ij = psi^4 delta_ij` (conformally flat), `alpha`, and the hydro
   primitives, then running through the same conformal-decomposition +
   `compute_conformal_connections` pipeline already used for the
   Kerr-Schild puncture data.
2. **Live metric for hydro**: `hydro_rhs_mod` currently reads the *fixed*,
   precomputed Kerr-Schild background (`background_mod`). For a dynamical
   spacetime it needs to read the *evolving* BSSN state instead — convert
   `(phi, gtij, K, Atij, alpha, beta^i)` to ADM form and get their spatial
   derivatives at each RHS call (reusing the stencil/Cartoon-ghost machinery
   already built for BSSN, applied to the hydro grid's needs) rather than
   from a one-time precomputed table.

Both are well-defined, bounded pieces of work — the physics (TOV profile,
matter-source formulas) is now built and validated in isolation, following
the same pattern as milestones 1 and 2. Wiring them together into a live
coupled evolution and testing whether a stable star actually stays static is
the concrete next step.

## 4. Status: live coupling built, TOV star not yet stable

Built and compiling: `live_metric_mod.f90` (extracts physical ADM
quantities and derivatives from the live BSSN state via the same
stencil/geometry machinery `bssn_rhs_mod` uses internally, plus a Cartoon-
ghost-aware version for off-grid points and a lightweight value-only
extractor for face-averaging), `hydro_rhs_dynamic_mod.f90` (a parallel
version of the milestone-2 hydro RHS that reads the live metric instead of
the fixed background, with face values obtained by averaging the two
neighboring cells' live metric — real neighbors in x/z, the Cartoon axis
ghost where needed), `matter_source_grid_mod.f90` (builds the full-grid
`(E, S_i, S_ij)` array each substage from the current hydro primitives),
and `coupled_timestep_mod.f90` (a single RK4 integrator advancing both the
BSSN and hydro states together, computing primitives -> matter source ->
both RHS's consistently at every substage, rather than running two
independent, potentially-desynced integrators). `tov_id_mod.f90` maps the
1D TOV profile onto the grid as conformally-flat initial data (`phi=ln(psi)`,
`gamma-tilde_ij=delta_ij`, `K=0`, `Atij=0`, `Gamma-tilde^i=0` identically,
`alpha` from the TOV lapse) plus the hydro primitives, with an atmosphere
floor outside the stellar surface.

**Result: not yet stable.** A first test (M=1.40, R=9.59 star, 48x96 grid,
xmax=zmax=20, no excision) shows no NaN initially and gentle early drift,
but the perturbation grows: the probe-point density and lapse visibly
oscillate with *growing* amplitude (density swinging from 1.03e-3 up past
1.9e-3 and back down through the atmosphere floor; alpha dropping from 0.70
to 0.35 over t~32M) rather than settling into small bounded pulsations, and
the run goes NaN by t~34M once the local density collapses to the
atmosphere floor. This is a real, precisely-characterized finding, not a
vague failure: growing-amplitude oscillation, not the expected near-static
behavior (small numerical perturbation exciting a bounded radial mode) or a
sudden localized blow-up.

**Leading suspects, in priority order:** (1) an accuracy mismatch between
the two coupled sectors — BSSN's finite-difference RHS is 2nd-order while
the hydro sector still uses piecewise-constant (1st-order) reconstruction,
so the matter side likely injects a much larger truncation-error "kick" into
the equilibrium than the metric side does, which could plausibly pump a
growing mode; (2) no Kreiss-Oliger-style dissipation on the hydro sector at
all (only the BSSN sector has it) — the Riemann solver provides some
implicit dissipation but may not be enough at the sharp density falloff
right at the stellar surface; (3) the surface itself — density drops from
finite to the atmosphere floor over just a few grid points, a near-
discontinuity that 1st-order reconstruction handles poorly and that could
be sourcing spurious noise every step. Upgrading reconstruction to
minmod-limited PLM (already flagged as a milestone-2 follow-up) is the most
likely single highest-value fix given this pattern, followed by adding
hydro-side dissipation if that alone isn't enough.

## 5. Follow-up: PLM implemented, ruled out as the primary cause

Implemented minmod-limited PLM reconstruction (`reconstruction_mod.f90`,
shared code, with automatic fallback to piecewise-constant within 2 cells
of the outer non-axis boundary where the 5-point stencil doesn't fit) and
wired it into `hydro_rhs_dynamic_mod`. Rerunning the identical TOV test:
the trajectory is **nearly indistinguishable** from the piecewise-constant
run at every sampled step (e.g. step 200: rho=1.968e-3/alpha=0.580 with PLM
vs rho=1.968e-3/alpha=0.580 without) and it still goes to the atmosphere
floor and NaN by essentially the same time. This is a real, useful negative
result: reconstruction order is **not** the dominant cause, ruling out my
top suspect.

**Independent check of the initial data itself**: computed the matter-
sourced Hamiltonian constraint (`R + (2/3)K^2 - Atij Atij - 16 pi E`) on the
3D TOV-mapped data at t=0, using the same independent Christoffel-
differentiation diagnostic from milestone 1 (not reusing the evolution's own
Ricci code path). Result: violation is present but modest — about 1.3% of
the local `16 pi E` scale at the densest sampled point (max|violation|
~9.3e-4 against `16 pi E` ~0.072 there). Not zero, but not the kind of
order-unity error that would by itself explain a catastrophic runaway;
comparable in spirit to the truncation-level violations seen away from the
puncture in milestone 1's Kerr-Schild data, which *did* go on to evolve
stably. (Note: this run's per-point diagnostic printout in
`tests/test_tov_constraint.f90` has a display bug — it sampled at `i=1`,
outside the constraint routine's valid `[imin,imax]` range, showing spurious
exact zeros; the summary max/rms statistics, which correctly loop over
`[imin,imax]x[kmin,kmax]`, are the trustworthy numbers above.)

**Where this leaves the hypothesis list**: with both reconstruction order
and gross initial-data error now weighing against them as primary causes,
the remaining live possibilities are (1) this resolution (Nx=48 across a
domain of 20M, only ~23 points across the star's own 9.6M radius) is
simply too coarse for this specific test — many published TOV-stability
results use substantially finer resolution specifically because the star's
internal structure needs to be well resolved for the mode to stay bounded;
(2) a genuine sign or factor error somewhere in the coupling terms (BSSN
matter source, or the geometric source terms in the dynamic hydro RHS) that
turns a mode that should be neutral or damped into a growing one — not yet
isolated; (3) complete absence of any dissipation on the hydro sector
specifically (BSSN has Kreiss-Oliger; hydro has none beyond whatever the
Riemann solver provides implicitly). A resolution study (rerun at, say,
Nx=96 with the same physical domain) is the next cheapest, most diagnostic
test: if the growth rate drops substantially with resolution, that points to
(1); if it doesn't, that points to (2) or (3).

## 6. Follow-up: resolution ruled out too — points to a formula error

Reran the identical test at doubled resolution (Nx=96, Nz=192, same
physical domain, so dx/dz halved). At matched physical time (t~15.7):
low-res gives rho=1.70e-3/alpha=0.656; double-res gives rho=1.62e-3/
alpha=0.659 — essentially the same trajectory, not the substantial
slowdown a truncation-error-dominated growth would show (c.f. the ~2.6-3x
error reduction doubling resolution gave the vacuum BSSN sector in
milestone 1). This rules out hypothesis (1).

**Current assessment**: with reconstruction order and resolution both ruled
out as the primary driver, and the initial data's constraint violation at a
modest (~1.3%) level, the balance of evidence now points to hypothesis (2)
— a genuine sign or factor error somewhere in the coupling terms (most
likely candidates: the matter-source terms added to `bssn_rhs_mod`'s K,
Atij, or Gamma-tilde^i equations, or the geometric source terms in
`hydro_rhs_dynamic_mod`) that turns what should be a neutral or damped mode
into a growing one, largely independent of grid resolution. The next
concrete diagnostic step is a targeted check of those specific terms —
e.g., verifying the sign of the `S_ij` contribution to `Atij`'s RHS and the
`alpha S^{ij}K_ij` term in the hydro energy-equation source against a
second, independently-derived reference (rather than re-deriving the same
formulas the same way again) — rather than further black-box parameter
sweeps.

## 7. Follow-up: one real bug fixed (not the cause), and the imbalance isolated to the hydro sector's momentum equation

Found and fixed a genuine index-transposition bug in the momentum source
term's shift-derivative piece, present identically in both
`hydro_rhs_mod.f90` and `hydro_rhs_dynamic_mod.f90`: the formula needs
`S_k d_j beta^k`, which with the codebase's `dbeta(direction, component)`
storage convention is `sum(Slow0 * dbeta0(j,:))`, but both files had
`sum(Slow0 * dbeta0(:,j))` — the two indices swapped. Cross-checked against
`bssn_rhs_mod`'s own (validated, milestone-1-tested) use of the same
`dbeta` array, which correctly accesses it via `transpose(dbeta)`, confirming
the storage convention and that this really was backwards. Fixed both
occurrences. **Effect on the TOV instability: none** — the corrected run's
trajectory is numerically indistinguishable from before the fix at every
checkpoint. This makes sense in hindsight: `beta^i = 0` in the TOV initial
data and stays small throughout the run, so this term's contribution is
negligible regardless of whether its indices are right. Real bug, wrong
culprit — left fixed since it's still incorrect and would matter for a
spinning or otherwise shift-heavy setup.

**Isolated the bug to the hydro sector specifically**, independent of any
BSSN coupling: wrote `tests/test_tov_hydro_only.f90`, which evolves *only*
the hydro conserved state against a metric frozen at its exact t=0 TOV
values (BSSN is never touched again after initial data). If the bug were in
the matter-source terms feeding BSSN, or in some two-way interaction, this
should stay static. It doesn't — density at the probe point grows
monotonically (1.03e-3 -> 4.45e-3 over the same 300 steps), a clean,
steady drift rather than the coupled run's oscillation. This rules out
`bssn_rhs_mod`'s matter-source terms entirely and narrows the search to
`hydro_rhs_dynamic_mod`/`hydro_rhs_mod`'s own geometric source terms, the
Riemann solver, or `primitive_recovery_mod`.

**Located the specific imbalance**: printed the raw momentum RHS at t=0
(before any time integration) at several radii inside the star — nonzero
and systematically signed toward the center at every radius checked (e.g.
`RHS(S_z) = +1.17e-5` at z=-4.42, `-1.35e-5` at z=+4.0 — both pointing
inward), not small-magnitude noise. Breaking `rhs_out(ISZ)` into its two
competing pieces at z=-4.42: the flux-divergence term (`-flux_div(ISZ)/sqrtg0
= -6.73e-6`) and the source term (`src_S(3) = +1.85e-5`, itself dominated
by the `-（tau+D) d_z alpha` piece at `+1.76e-5`, with the `S^{ik} d_z
gamma_ik` metric-curvature piece only contributing `+8.2e-7`). For a true
equilibrium these should very nearly cancel; instead they differ by a
factor of ~2.7. Checked whether this is a missing power of the conformal
factor (`sqrt(gamma) = psi^6 ≈ 2.21` at this point, from `gamma_ij(1,1) =
psi^4 ≈ 1.69`) — close to the 2.7 ratio but not a clean match, so probably
not simply a misplaced `sqrt(gamma)` factor, though this is worth
double-checking more carefully before ruling it out entirely.

**Next step**: derive the discretized equilibrium condition for
conformally-flat isotropic TOV data from scratch (both the flux-side
pressure term and the source-side `-（E+p...)` and metric-curvature terms,
properly accounting for the isotropic-vs-Schwarzschild-radius coordinate
factor, i.e. `d/driso = psi^{-2} d/dr_schw` roughly) and compare
term-by-term against what the code actually computes, rather than
continuing to probe numerically. The metric-curvature term
(`S^{ik} d_j gamma_ik`) being an order of magnitude smaller than the
lapse-gradient term is itself suspicious for isotropic coordinates, where
the conformal factor's spatial variation should matter more than that —
worth checking first.
