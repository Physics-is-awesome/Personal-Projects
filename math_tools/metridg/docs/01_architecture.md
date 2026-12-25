# metridg — Technical Architecture

Status: prototype (roadmap Phases II–III for scalar advection/diffusion, seeds of Phase IV).
Everything in this document marked **[implemented]** is covered by `tests/`; everything marked **[planned]** is not in the prototype.

## 1. What the system is (and is not)

`metridg` is a *symbolic derivation engine*: it takes a continuous PDE/weak statement, performs the transformations that turn it into a discontinuous Galerkin (DG) semi-discrete system, **records every step with its assumptions**, and checks what it can symbolically. It is not a PDE solver and not (yet) a code generator.

Three design commitments follow directly from the project requirements:

1. **No silent mathematics.** Integration by parts does not determine a DG scheme: the numerical flux, the number of IBPs, and the boundary closure are *choices*. The engine never makes them for the user. Without a flux choice the derivation stops at single-valued flux placeholders and returns `open_decisions` listing the admissible families and what each guarantees.
2. **Independent ground truth.** Every expression can be expanded to explicit SymPy component expressions (`components(expr, dim)`). Equality of two forms is decided on those expansions, never by comparing ASTs. The tests compare generated forms against weak forms derived by hand in plain SymPy that do not use any `metridg` node.
3. **Honest verification status.** Every structural claim is a `Verdict` with one of: *proven (conditional on listed assumptions)*, *formally verified identity*, *numerical observation*, *literature theorem*, or *violated*. A continuous parent being metriplectic never upgrades a discrete claim.

## 2. Layering

```
 user input (System.evolve / define / boundary, fluxes=…)
        │
        ▼
 ┌──────────────┐  typed AST, ranks, broken vs continuous operators,
 │ SymbolicCore │  traces/jumps/averages, SymPy component expansion
 └──────┬───────┘
        │            ┌───────────────────┐
        ├───────────▶│ VariationalCalculus│ Euler operator, total-divergence test
        │            └─────────┬─────────┘
        │                      ▼
        │            ┌───────────────────┐
        │            │   Metriplectic     │ bracket (anti)symmetry, degeneracy
        │            └───────────────────┘
        ▼
 ┌────────────────┐   element partition, IBP, flux placeholders, stage snapshots,
 │ DGTransformation│  step history with certificates and assumptions
 └──┬──────────┬──┘
    │          │
    ▼          ▼
 ┌───────────────┐ ┌────────────────┐
 │InterfaceAnalysis│ │ NumericalFluxes │ face-sum rule, ghost-state closure;
 └───────────────┘ └────────────────┘ flux families with *classified* terms
    │          │
    ▼          ▼
 ┌─────────────────────┐   symbolic: flux consistency/conservation, interface
 │ StructureVerification│  energy production; numerical: discrete operator report
 └──────────┬──────────┘
            ▼
 ┌─────────────────────┐  (reference oracle) 1D periodic modal-Legendre evaluator
 │ numerics1d           │  interpreting the *generated* AST; not a production backend
 └─────────────────────┘
            ▼
 ┌─────────────────────┐
 │ Visualization (LaTeX)│  [implemented]      CodeGeneration  [planned]
 └─────────────────────┘
```

The symbolic layers (everything above `numerics1d`) have no dependence on any numerical implementation, as required.

## 3. Module map

| Spec module | File | Status |
|---|---|---|
| SymbolicCore | `symbolic_core.py` | implemented: scalar/vector/rank-2 fields and coefficients, `Grad/Div/Dot/Inner/Transpose/Dt/Abs`, `Trace/Jump/Avg`, rank checking, broken operators, component expansion |
| DifferentialOperators | `symbolic_core.py` (operators), `dg_transform.classify_term` | partial: grad, div, tensor div, contractions, Jacobian-via-grad. **Curl, Laplacian (as div∘grad is supported), cross products, tensor-product Jacobians: planned** |
| VariationalCalculus | `variational.py` | implemented: Euler operator (arbitrary derivative order), functional derivative, total-divergence test. Discrete variational derivatives: planned |
| Metriplectic | `metriplectic.py` | seed: operator-valued brackets, (anti)symmetry via total divergence, degeneracy, evolution from H, S. Four-bracket, Jacobi identity, tensor-valued constitutive brackets: planned |
| DGTransformation | `dg_transform.py` | implemented for linear terms `div(Φ)`, `grad(p)`, `C·grad(p)`, sources; weak and strong forms; mixed (auxiliary-variable) systems |
| InterfaceAnalysis | `interface.py` | implemented: face-sum rule (orientation-odd factor check), strong-form product identity, ghost-state boundary closure, certificates |
| NumericalFluxes | `fluxes.py` | implemented: central, upwind, local Lax–Friedrichs, Rusanov, alternating, interior penalty (SIPG/NIPG/IIPG), LDG/BR1, user-defined. BR2, nonlinear/system Riemann solvers: planned |
| StructureVerification | `verification.py`, `metriplectic.py` | seed (see §6) |
| CodeGeneration | — | planned (Phase V) |
| Visualization | `latex.py` | implemented: expressions, weak forms, full derivation (compiles with `pdflatex`) |

## 4. Data model

* `Expr` nodes are frozen dataclasses → structural equality/hashing; `==` is *not* overloaded (so forms are never compared "by accident" through a DSL).
* A `System` holds fields (`role`: state / aux / test; `space`: DG / CG), coefficients (`symmetric`, `continuous`, `constant`), equations, and boundary closures.
* `derive()` returns a `DGResult`:
  * `stages` – snapshots after *continuous / partition / ibp / faces / fluxes*,
  * `history` – `Step` objects (rule, description, assumptions, `Certificate`s),
  * `records` – one `FluxRecord` per integration-by-parts boundary term,
  * `fluxes`, `flux_properties` – chosen `NumericalFlux` objects and their symbolically checked consistency/conservation,
  * `open_decisions`, `assumptions`, `warnings`.
* A weak form is a list of `IntegralTerm(domain, integrand, tag)` with domains `K` (elements), `F` (interior faces), `dOmega` (physical boundary). Every term carries a provenance tag (`mass`, `ibp-volume[k]`, `ibp-boundary[k]:F`, `extra:adjoint-consistency`, …), so no term can disappear unnoticed; `tests/test_ibp_certificates.py` audits term counts stage by stage.

## 5. The transformation pipeline (what actually happens)

For each equation `Dt(u) = rhs` (or algebraic `σ = rhs`) the residual is `R(v) = ∫ Dt(u) v − ∫ rhs v`.

| Stage | Rule | Recorded |
|---|---|---|
| 0 continuous | multiply by test function | – |
| 1 partition | `∫_Ω = Σ_K ∫_K`; all `∇,∇·` marked *broken* | assumption: elementwise operators |
| 2 IBP | per term, product rule + divergence theorem on K; creates `FluxSym` placeholders; mode `weak` or `strong` | product-rule certificate; divergence-theorem assumption |
| 3 faces | `Σ_K ∫_{∂K} I(v_K,n_K) = −∫_F I([[v]],n) + ∫_{∂Ω} I(v⁻,n)` | face-sum certificate (verified for *this* integrand) |
| 4 fluxes | substitute user-selected `NumericalFlux`; add non-flux terms (e.g. SIPG symmetrisation); specialise to boundary via ghost state | per-term category + justification, flux assumptions |

Fluxes are *classified*, not just selected (`fluxes.py`): `required-by-IBP`, `stability`, `adjoint-consistency`, `conservation`, `degeneracy` (reserved), `user-defined`. For instance SIPG = {`required-by-IBP`: `{{M∇u}}·n`} + {`stability`: `η[[u]]`} + {`adjoint-consistency`: `ε[[u]]{{M∇v}}·n`}; dropping the last gives IIPG, which the generator reports as a different scheme, not a variant spelling.

## 6. Structure verification (current reach)

*Symbolic* (all dimensions 1–3 where applicable):
* flux **consistency** and **conservation** (single-valuedness under face swap `±`, `n→−n`) of any flux, including user-defined ones, with warnings when they fail;
* **interface energy production** for `u_t + ∇·(a u) = 0`: `P_F = [[u]](F̂·n − a·n{{u}}) = κ[[u]]²`; verdict *proven (conditional)* if `κ ≤ 0` can be shown (upwind: `κ = −½|a·n|`), energy-conserving if `κ = 0` (central), **explicitly not established** otherwise (e.g. alternating flux with indefinite `(a·n)(β·n)`);
* bracket symmetry/antisymmetry and degeneracy for operator brackets (`metriplectic.py`), exact up to boundary terms.

*Numerical* (per mesh, per `p`, per parameter set; always labelled as such): conservation (`1ᵀA = 0`), constants in the kernel, skew/symmetric decomposition of the discrete operator, `dE/dt = −uᵀ sym(A) u`. SIPG coercivity is deliberately **not** claimed analytically: an under-penalised scheme is reported `energy-NONDISSIPATIVE` (test `test_underpenalised_sipg_loses_dissipativity_and_is_reported`).

* (additions for Vlasov–Maxwell–Landau) rank-1 `curl` IBP with certificate
  `v·curl Φ − Φ·curl v = div(Φ×v)` in d=3, vector (tangential) `FluxSym` traces,
  `CurlCentral`/`CurlAlternating` single-valued fluxes; domain tags (`x`, `v`)
  carried through operators, traces and face sums; regularized nonlocal Landau
  bracket (`kinetic.py`) with discrete matrix-level conservation, PSD
  dissipation, Maxwellian/energy/momentum degeneracy observations, and
  non-polynomial entropy-gradient helpers (`-f ln f`, Fermi–Dirac, AVF scalar
  discrete gradient).

**Not yet covered** — the core of the long-term goal: discrete metriplectic brackets `{F_h,G_h}_h`, `[F_h,G_h]_h`, discrete degeneracy with *discrete variational derivatives*, entropy production for nonlinear `S_h`. See roadmap Phase IV. For Maxwell, characteristic (upwind) curl fluxes and `div B = 0` / Gauss-law constraints are not yet enforced; the Landau operator is a symmetric quadrature bracket, not a conservative DG collision operator; the phase-space oracle is periodic and 1D1V.

## 7. Where metriplectic input will enter (design decision)

There are two different things one can "DG-discretise", and they are **not** equivalent:

* **(A) the PDE** obtained from the bracket by taking functional derivatives (what the prototype does) — structure preservation then has to be *analysed afterwards*;
* **(B) the bracket and the functionals** (discretise `H`, `S`, and the bracket operators so that discrete (anti)symmetry and degeneracy hold by construction, with discrete variational derivatives `∂H_h/∂u_h`).

The architecture keeps both open: `Metriplectic` produces a `System` for route (A) by `evolution()`, and route (B) will need a `DiscreteBracket` object built from the `DGResult` forms (the matrices `A_J`, `A_L` induced by the generated J- and L-parts, in an energy inner product). The prototype's `discrete_structure_report` is the first, linear-case step toward (B). This is deliberately not hidden behind a single "derive structure-preserving DG" call.

## 8. Known limitations of the prototype

* linear fluxes for automatic wave-speed extraction; nonlinear scalar fluxes need `Central` or a `UserFlux`; velocity-dependent kinetic wave speeds (`|v·n|`) are representable only through the generic `Upwind`/`LLF` templates, not a kinetic Riemann solver;
* one IBP weak form or strong form per term; double IBP (ultra-weak) is not implemented (the LDG σ-equation is weak-form only);
* `curl` IBP is weak-form in d=3 with central/alternating tangential fluxes; no characteristic Maxwell curl upwind flux and no divergence constraints (needed for MHD/constrained transport);
* ghost-state boundary closure is exact for hyperbolic and interior-penalty fluxes; LDG + Dirichlet raises `NeedsUserInput` instead of producing a different scheme; phase-space per-domain periodicity and `inflow`/`outflow` closures are available, but specular/reflecting velocity closures need a velocity-reflection operator;
* spatially varying *discontinuous* coefficients multiplying test functions on faces raise `NeedsUserInput`;
* the 1D oracle supports constant coefficients and periodic meshes only; the 1D1V phase-space oracle supports periodic x and v, scalar states and first derivatives only (no boundary faces yet);
* the discrete Landau bracket is a symmetric double-quadrature prototype; it is not yet a production conservative/positive DG collision operator (no quadrature-exact discrete invariants theorem);
* time is continuous; fully discrete (temporal) structure preservation is out of scope.
