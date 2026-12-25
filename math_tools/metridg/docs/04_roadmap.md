# Implementation roadmap

Sizing is rough (S ≈ days, M ≈ 1–2 weeks, L ≈ 3–6 weeks of focused work) and meant for ordering, not scheduling. Every phase ends with acceptance tests of the same kind as the prototype's: **generated forms compared against independently hand-derived forms, plus analytical solutions or identities.**

## Where the prototype stands

| Phase | Item | State |
|---|---|---|
| I | architecture, conventions, comparison | **done** (docs 01–03) |
| II | typed fields/operators, Euler operator, IBP for div/grad/curl terms, tensor algebra (rank ≤ 2) | **done** for the listed rules; Laplacian-as-node/Jacobians, rank-3 contractions **open** |
| III | elementwise decomposition, traces/jumps/averages, face sum, flux templates | **done** for scalar advection/diffusion/mixed LDG; curl vector traces and phase-space (`x`/`v`) domains added |
| IV | bracket symmetry/degeneracy checks, energy/entropy analysis | **seed** (operator brackets, nonlocal Landau `MetricBracket`; interface energy production; matrix-level reports incl. discrete Landau matrix and 1D1V phase-space oracle) |
| V | LaTeX | **done**; Julia/Python/Fortran/C++ **open** |
| VI | four-bracket, structure-preserving DG, fluid, MHD | **open** |

## Phase II-b — complete the operator calculus (M)

* Nodes: `Curl`, `Cross`, `Laplacian` (as sugar for `div∘grad` with recorded expansion), `Jacobian` of a vector function, `Outer`, `Trace`/`Sym`/`Skew` of rank-2.
* Rank-3 contractions (needed for `Div` of rank-3, Hall/viscous tensors): replace the explicit rank≤2 cases in the IBP rule by index-notation contraction.
* Product-rule engine: `div(c Φ) = c div Φ + Φ·∇c` with explicit user choice when `c` is not constant (today: `NeedsUserInput`).
* Non-conservative products `a·∇u`: user selects *conservative rewrite + source* or *strong form with correction `(û−u⁻)a·n`*; both recorded.
* **Acceptance:** curl–curl (Maxwell-type) weak form for the `H(curl)`-free DG discretisation derived and matched to the textbook SIPG/LDG-curl form in `d=3` by component expansion; certificates for every new IBP rule.

## Phase III-b — DG generality (M)

* Ultra-weak (double-IBP) mode; BR2 lifting operators (`r_F([[u]])`) as first-class symbolic objects; HDG-style hybrid traces (design hook only).
* Systems: flux Jacobian `∂Φ/∂U` by symbolic differentiation (replaces the scalar linear-flux restriction), Roe/HLL/HLLC *templates* with eigen-structure supplied or computed symbolically; **eigenvalue bounds as explicit assumptions**.
* Variable and discontinuous coefficients: `Max`/`Min` nodes, trace-aware coefficient handling instead of `NeedsUserInput`.
* Boundary conditions beyond ghost-state: characteristic BCs, weak Neumann, LDG Dirichlet (`û = g`), periodic as *topological identification* instead of a flag.
* Quadrature specification as part of the form (exactness assumption becomes checkable for polynomial data; nodal/collocated variants and SBP operators as an alternative semantics for the volume terms).
* **Acceptance:** compressible Euler (1D) with LLF/HLL, entropy-conservative two-point flux as a `UserFlux`; compare with the Trixi.jl/Fisher–Carpenter-type forms; Burgers entropy production derived symbolically.

## Phase IV — metriplectic structure and discrete verification (L; the core scientific work)

This is where the project's central claim lives; the prototype only seeds it.

1. **Discrete brackets from generated forms.** For a linear problem, extract `A = A_J + A_L` from the generated terms *by provenance tag* (Hamiltonian-type vs dissipative-type interface terms) in the energy inner product. Test: `A_J` skew, `A_L` symmetric PSD, `A_L ∇H_h = 0`, `A_J ∇S_h = 0`.
2. **Discrete variational derivatives.** Do **not** reuse the continuous `δH/δu`. Implement `∂H_h/∂c` (modal coefficients) symbolically for polynomial `H`, exact quadrature assumed and recorded; for non-polynomial `H, S`, record that discrete gradients (Gonzalez/AVF/Itoh–Abe) are required.
3. **Discrete degeneracy** `{S_h,F_h}_h=0`, `[H_h,F_h]_h=0`: symbolic for the polynomial case; otherwise reported as *unestablished*.
4. **Thermodynamic checks:** `dH_h/dt = 0` (including interface contributions — the generator already isolates their face density `P_F` for L²-type functionals), `dS_h/dt ≥ 0` (sign certificates for the face densities, like the `κ[[u]]²` analysis, generalised to `η(u)` with entropy flux `ψ`).
5. **Repair suggestions** (only where mathematically justified): replace a flux by its entropy-conservative companion; add `ε`-term to restore symmetry; choose `η ≥ η_min` from a trace-inequality bound **stated as a literature condition**; modify a boundary closure to remove an energy source.
* **Acceptance (Tests 3–5 of the hierarchy):** canonical Hamiltonian PDE (1D wave/KdV-type) with central flux: discrete antisymmetry and `H_h` conservation proven; same with upwind flux: *symmetric dissipative part identified as the flux term*, verdict "not Hamiltonian". Metriplectic diffusion: `H_h = ∫u_h` conserved exactly, `S_h` non-decreasing, degeneracy verified, for SIPG (symmetric) and reported **not** structure-preserving for NIPG (non-symmetric). Metriplectic fluid (e.g. Navier–Stokes–Fourier in the GENERIC form): derive, then *report which discrete properties fail*.

## Phase V — code generation (M–L)

1. **IR:** lower `DGResult` to a backend-neutral integral-term IR (domain, integrand over named basis-function slots, coefficient/field references, quadrature requirement).
2. **Python/NumPy** (generalising the 1D oracle to d dims and unstructured meshes via a reference-element evaluator) — first, because it validates the IR.
3. **UFL exporter** → Firedrake / DOLFINx (convention map in doc 03, tested against the oracle on `d=1` and a structured `d=2` mesh).
4. **Julia** (Gridap.jl or hand-rolled) and **MFEM** (custom `BilinearFormIntegrator`/`NonlinearFormIntegrator`s; map to stock integrators only on proven exact matches).
5. **Fortran/C++** kernels for tensor-product elements.
* **Acceptance:** every exporter reproduces the oracle's convergence and conservation numbers (same asserts as the current tests) for scalar advection/diffusion; golden-file tests for generated text.

## Phase VI — advanced formulations (L, open research)

* **Four-bracket** `(F,K,L,N)` formulations (Morrison–Updike) as a first-class input: algebraic symmetries encoded as symbolic constraints and checked on the supplied tensor; semidefiniteness of the induced dissipative bracket.
* **Structure-preserving DG.** Candidate strategies, each an independent research problem: (a) discrete gradient (AVF) time/space couplings, (b) SBP-DG with flux differencing for the Poisson part and a symmetric (BR2/LDG-type) flux for the dissipative part, (c) mixed/HDG formulations where `δS_h/δu_h` is an additional discrete unknown. The generator's job is to *state exactly which property each candidate achieves* and where it fails.
* **Fluids and MHD.** Ideal part: `{F,G}` with the Lie–Poisson structure (non-constant coefficients, `Jacobi` needed); dissipative part: viscous/resistive/thermal brackets with tensor-valued constitutive laws. Specific hazards: `∇·B` handling (divergence-cleaning terms are *not* in the bracket and would spoil degeneracy), discontinuous `ρ,B` coefficients in the dissipative bracket (face sums need the discontinuous-coefficient machinery from III-b), Hall terms (rank-3 contractions).
* **Acceptance (Test 6):** MHD metriplectic derivation completes with an explicit table "property → proven / identity / numerical / violated", including at least one failing property if the chosen fluxes do not preserve it.

## Cross-cutting work

| Item | Notes |
|---|---|
| Canonical forms | A confluent simplifier for `Expr` (today equality is decided by component expansion, which is exact but not a normal form for display or CSE). |
| Provenance | Every generated code line should reference the `IntegralTerm` tag it came from, so a structural audit can map code back to derivation steps. |
| Performance | Component expansion is exponential in `d·rank`; fine for rank ≤ 2, `d ≤ 3`. Index-notation contraction for higher ranks (Phase II-b). |
| Interactive derivation | Notebook UI that steps through `Step`s with LaTeX, and asks the `OpenDecision` questions. |
| Documentation | Every flux family ships with a one-page "what it guarantees, what it does not" derived from its category list. |

## Principal mathematical risks (decide early)

1. **Discrete variational derivative vs. DG** — for non-polynomial `S` (e.g. `log` entropy) the discrete gradient is not the pointwise derivative of the integrand; structure preservation may require inexact-quadrature-aware definitions.
2. **Degeneracy vs. dissipation fluxes** — a stabilising flux added for robustness is a *symmetric* contribution to the Hamiltonian part; it will generally destroy `{S_h,F_h}_h = 0`. The generator must make that visible, not hide it (the upwind-vs-central analysis is the template).
3. **Face contributions in the symmetric bracket** — positive semi-definiteness of `[·,·]_h` may require specific penalty values; the minimum is a theorem for scalar SIPG but unknown for general tensor brackets.
4. **Jacobi identity** for Poisson brackets with non-constant structure (fluid, MHD): needed for the Lie–Poisson interpretation, not for energy conservation; separate it from antisymmetry in every report.
5. **Time integration** — semi-discrete structure is the target; fully discrete conservation of `S`-monotonicity needs separate treatment.

## Addendum: Vlasov-Maxwell-Landau structure test (Dec 2026)
`tests/test_vlasov_maxwell_landau.py` + `src/metridg/kinetic.py` check the Morrison (1986) /
Hirvijoki et al. (arXiv:1707.01801) metriplectic VML structure: Landau tensor properties,
degeneracy from functional derivatives, entropy gradient -> Landau operator (weak form),
Maxwellian null space, Casimir property of S, Vlasov Lie-Poisson antisymmetry/Jacobi,
and Monte-Carlo H-theorem/conservation observations.

Progress since the first structural audit (`tests/test_vlasov_dg.py`,
`tests/test_phase_space_oracle.py`):

* phase-space `domain` tags (`x`, `v`) on operators/traces/faces; per-domain
  periodicity (`System(..., periodic_domains=...)`), per-domain flux selection
  (e.g. `("hyperbolic","x")` vs `("hyperbolic","v")`) and `inflow`/`outflow`
  velocity-boundary closures via domain-keyed `boundary(..., domain="v")`;
* `Curl`/`Cross`/`Coord` nodes and weak-form `curl` IBP in d=3 with verified
  product-rule and face-sum certificates; `CurlCentral`/`CurlAlternating`
  vector traces are consistent and single-valued (central Maxwell-Gauss /
  Faraday–Ampère curl terms now derive as DG forms);
* regularized singular kernel (`eps`) plus nonlocal `metriplectic.MetricBracket`
  and quadrature-based `DiscreteLandauBracket`: symmetry, degeneracy and
  H-theorem sign checked symbolically, and a matrix-level discrete Landau
  operator (`DiscreteLandauBracket.matrix`) checked numerically for symmetry,
  PSD dissipation, and mass/momentum/energy steady-state degeneracy;
* entropy-gradient helpers for non-polynomial entropy (`-f ln f`, Fermi–Dirac)
  and an AVF scalar discrete gradient (the exact-quadrature chain rule and the
  discrete-gradient caveat are separated and documented);
* 1D1V periodic tensor-product modal DG oracle (`numerics1d1v.py`) that
  interprets the generated phase-space AST: conserved mass, central flux
  energy-conserving, upwind flux energy-dissipative, and p-convergence against
  the analytic free-streaming Vlasov solution (with and without acceleration).

Known gaps (still open): no characteristic Maxwell/kinetic curl upwind flux or
`div B` / Gauss-law constraint handling; `CurlUpwind` is not provided as a
single-valued flux (a true Maxwell upwind needs the characteristic
decomposition; `UserFlux` can supply it); the discrete Landau operator is a
symmetric quadrature bracket, not yet a production conservative/positive DG
collision operator; full VM Jacobi is cited, not verified; specular/reflecting
velocity boundaries and non-periodic phase-space oracle boundary terms are not
implemented; non-polynomial discrete metriplectic degeneracy is not proven for
inexact quadrature.
