# Mathematical specification of the symbolic expression system

This document fixes conventions and states, with proofs, every rewrite rule the prototype applies. Items the prototype does not yet implement are marked **[planned]**.

## 1. Fields, ranks and spaces

Fix spatial dimension `d`. A *tensor field of rank r* has components indexed by `r` indices in `{1..d}`.

| Node | Meaning |
|---|---|
| `Field(name, rank, role, space)` | `role ∈ {state, aux, test}`; `space ∈ {DG, CG}`. DG = broken polynomials: one-sided traces exist and differ. CG = single-valued. |
| `Coeff(name, rank, symmetric, continuous, constant)` | known data. `continuous=False` means its traces differ across faces. |
| `Const(c)` | SymPy scalar. |
| `Normal('K')` / `Normal('F')` | outward normal of the current element / face normal `n = n⁻` (see §3). |
| `FluxSym(name, rank, kind)` | single-valued numerical trace (`kind=trace`) or element-relative numerical normal flux `Φ̂·n_K` (`kind=normal_flux`). |

**Typing rules** (violations raise `RankError` at construction):

* `Add`: operands have equal rank. `Mul(a,b)`: at least one scalar.
* `Grad(f)`: rank `r+1`, appends a trailing index, `(∇f)_{i…k} = ∂_k f_{i…}`.
* `Div(f)`: rank `r−1` for `r ≥ 1`, contracts the trailing index, `(∇·T)_{i…} = ∂_k T_{i…k}`.
* `Dot(a,b)`: contracts last index of `a` with first of `b`; rank `r_a+r_b−2`, both ≥ 1.
* `Inner(a,b)`: full contraction, equal ranks, scalar result. `pair(a,b)` = product for scalars, `Inner` otherwise.
* `Transpose` (rank 2). `Dt` (on fields). `Abs` (scalars).

**Continuous vs broken operators.** `Grad/Div` carry a flag `broken`. On a DG field `u_h`, the continuous `∇u_h` is a distribution with Dirac contributions `[[u_h]]δ_F` on faces. The DG transformation sets `broken=True` when it partitions `∫_Ω` into `Σ_K ∫_K` (stage 1); the operator then means `∇_h` (elementwise). `has_unbroken_derivative_of_dg` flags any remaining continuous operator acting on a DG field in a volume integrand (reported as a warning).

## 2. Component semantics (ground truth)

`components(e, d)` maps each expression to explicit SymPy objects: fields → `Function(name_{ij…})(x,y,z)`, symmetric coefficients share components (`M_xy = M_yx`), constants → `Symbol`, `n → (nx,ny,nz)`, one-sided traces → functions named `u^+`, `u^-` (smooth one-sided extensions, so `Grad(Trace(u))` is the trace of the gradient). Two expressions are *equal* iff the difference of their component expansions simplifies to 0 for `d ∈ {1,2,3}`.

## 3. Face conventions

An interior face `F` is shared by `K⁻`, `K⁺`. The face normal `n = n⁻` is outward from `K⁻`; `n⁺ = −n`.

```
[[u]]  = u⁺ − u⁻     (same rank as u)        {{u}} = (u⁺ + u⁻)/2
```

Relationship to Arnold's normal jumps: `[[u]]_A = u⁺n⁺ + u⁻n⁻ = −[[u]] n` for scalar `u`, and `[[σ]]_A = σ⁺·n⁺ + σ⁻·n⁻ = −[[σ]]·n` for vectors. The oriented convention makes the jump rank-preserving and gives the user's requested `[[u]] = u⁺ − u⁻` for scalars, vectors and tensors. Identity (**product rule for jumps**, certified in code for every strong-form derivation):

```
a⁺b⁺ − a⁻b⁻ = [[a]]{{b}} + {{a}}[[b]].
```
Proof: expand the right side: `½(a⁺−a⁻)(b⁺+b⁻) + ½(a⁺+a⁻)(b⁺−b⁻) = a⁺b⁺ − a⁻b⁻`. ∎

Traces of continuous data (`Coeff(continuous=True)`, CG fields) are unchanged by `trace`, so `{{a u}} = a{{u}}`; for `continuous=False` they are not (test `test_traces_of_continuous_data_are_unchanged`).

## 4. Transformation rules and their proofs

Residual convention: for `Dt(u) = Σ_k c_k T_k` the generated form is `R(v) = Σ_K∫_K Dt(u)v − Σ_k c_k Σ_K∫_K T_k v`.

### Rule IBP-div (weak form)
For `T = ∇·Φ`, `rank Φ = rank v + 1`:

```
∫_K (∇·Φ)·v = −∫_K Φ : ∇v + ∫_{∂K} (Φ·n_K)·v.
```
*Proof.* Pointwise product rule `(∇·Φ)·v + Φ:∇v = ∇·(v·Φ)` (`v·Φ`: scalar×vector for rank 0, `Dot(v,Φ)` for rank 1) — certified symbolically for `d=1,2,3`; then divergence theorem on `K` for `v·Φ ∈ W^{1,1}(K)`. ∎ The element-boundary quantity `Φ·n_K` is the trace of a discontinuous object, so it is **replaced by a `FluxSym` `Φ̂·n_K`**. This replacement is the point where the scheme is *defined*; nothing else is.

### Rule IBP-grad
For `T = ∇p`, test `w` of rank `rank p + 1`: `∫_K ∇p : w = −∫_K p·(∇·w) + ∫_{∂K} p̂ (w·n_K)` (product rule `p ∇·w + ∇p:w = ∇·(p·w)`). For `T = C∇p` with symmetric `C` the generator tests with `C w` (assumption recorded), else with `Cᵀ w`.

### Rule STRONG (div, rank-1 flux, scalar test)
`∫_K ∇·Φ v` is kept; the boundary correction is `∫_{∂K}(Φ̂·n_K − Φ·n_K) v`. After the face sum the interior integrand is
`−(F̂ − {{Φ}}·n)[[v]] + [[Φ]]·n {{v}}` (via the product rule for jumps). The generator certifies that this equals the explicit sum over both neighbours. Weak and strong forms are **algebraically the same operator** for exactly integrated polynomials (`test_strong_and_weak_forms_give_identical_discrete_operator`); they differ in how the derivative is distributed, which matters for inexact quadrature / collocation / flux differencing.

### Rule FACE-SUM
Let `I(v, n_K, Ψ)` be an element-boundary integrand that is linear in the test-function trace `v` and contains exactly one *orientation-odd* factor (the element normal `n_K`, or an element-relative normal flux `Ψ = Φ̂·n_K`), all other factors single-valued. Then

```
Σ_K ∫_{∂K} I = −∫_{F_int} I([[v]], n)  + ∫_{∂Ω} I(v⁻, n).
```
*Proof.* The two elements sharing `F` contribute `I(v⁻, n) + I(v⁺, −n)` (an odd factor changes sign, since `n⁺=−n` and `Φ̂·n⁺ = −Φ̂·n⁻` for a single-valued flux) `= I(v⁻−v⁺, n) = −I([[v]], n)` by linearity. ∎ The generator checks the hypotheses (`NeedsUserInput` for a discontinuous coefficient multiplying `v`, for derivatives of `v` on the face, or for ≠ 1 odd factors) and certifies the identity for the concrete integrand.

### Rule FLUX-SUBSTITUTION
`FluxSym` is replaced by an expression built from `Avg`, `Jump`, `Trace`, `n`. Every flux term has a category (below). Boundary faces are obtained from the same expression by the **ghost-state closure**: `u⁺ := g` (Dirichlet data) or `u⁻` (outflow), `(∇u)⁺ := (∇u)⁻`, `v⁺ := v⁻`. This is one admissible closure, not the only one; for LDG+Dirichlet (`û = g` required) the generator refuses.

## 5. Flux library: definition and classification

For `Φ = a u` (linear, verified), `λ = a·n`:

| Family | `F̂·n` | terms |
|---|---|---|
| central | `{{Φ}}·n` | IBP |
| upwind | `{{Φ}}·n − ½\|λ\|[[u]]` | IBP + stability |
| LLF | `{{Φ}}·n − ½ max(\|λ⁻\|,\|λ⁺\|)[[u]]` | IBP + stability (= upwind for single-valued `a`) |
| Rusanov | `{{Φ}}·n − ½ c_max [[u]]` | IBP + stability; `c_max ≥ \|λ\|` is a *user-supplied assumption* |
| alternating | `Φ(û)·n`, `û = {{u}} + (β·n)[[u]]` | IBP |
| interior penalty | `{{M∇u}}·n + η[[u]]`, plus face term `ε[[u]]{{M∇v}}·n` | IBP + stability + adjoint-consistency |
| LDG / BR1 | `û = {{u}} + (β·n)[[u]]`, `σ̂·n = {{σ}}·n − (β·n)[[σ]]·n + η[[u]]` (β=∅: BR1) | IBP (+ stability) |
| user | any `Expr` | `user-defined`; consistency and conservation *analysed*, stability *not assumed* |

**Properties checked symbolically for every flux** (`fluxes.check_*`):
* *consistent*: replacing `+` traces by `−` yields `Φ⁻·n` (resp. `u⁻` for traces);
* *conservative*: viewed from the neighbour (`±` swapped, `n→−n`) a normal flux changes sign and a trace is unchanged. Failing this loses telescoping and hence conservation of `∫u`.

**Why SIPG is a scheme and not a spelling.** With `Φ̂ = {{M∇u}}·n + η[[u]]` alone the form is IIPG (ε=0). The ε term is not required by IBP: it is consistent (vanishes for `u ∈ H¹`), and for `ε=1` equals the term obtained by integrating `∫M∇u·∇v` by parts a second time (equivalently, eliminating `σ` in the mixed method with `û={{u}}`; this correspondence is the Arnold–Brezzi–Cockburn–Marini unified analysis, cited and numerically cross-checked here, not re-derived by the generator). The generator tags it `adjoint-consistency` and records the self-adjointness assumption.

## 6. Metriplectic objects

Bracket on fields `u_a(x)` given by operators `J_ab`: `{F,G} = ∫ (δF/δu_a) J_ab[δG/δu_b] dx`. With `f_a, g_a` arbitrary smooth functions standing for functional derivatives:

* antisymmetric ⇔ `f·J[g] + g·J[f]` is a total divergence;
* symmetric ⇔ `f·J[g] − g·J[f]` is a total divergence;
* a density is a total divergence ⇔ its Euler operator vanishes identically (variational bicomplex). The Euler operator is computed exactly with SymPy for arbitrary derivative order.

All verdicts carry the assumption *boundary terms vanish (periodic or compactly supported data)*.

Degeneracy `{S,F} = 0 ∀F` ⇔ `J δS/δu = 0`; `[H,F] = 0 ∀F` ⇔ `L δH/δu = 0` (`MetriplecticSystem.check`). Thermodynamic consistency `dH/dt = [H,S] = ∫ δH·L[δS] = 0` by degeneracy (using symmetry), `dS/dt = [S,S] ≥ 0` by positive semi-definiteness of `L` (shown in `test_metriplectic_heat_conduction_test4` by exhibiting `[S,S] = ∫Λ(∂ₓδS)² + total divergence`, `Λ>0`).

**Not yet:** Jacobi identity; four-bracket `(F,K,L,N)` with its algebraic symmetries (Morrison–Updike); generalized/ GENERIC-type brackets with nonconstant tensor coefficients; tensor-valued constitutive laws inside brackets **[planned]**.

## 7. Verification vocabulary

| Status | Meaning in this code base |
|---|---|
| **proven (conditional)** | Derived by a chain in which every step is a checked identity and every non-identity input is a *listed assumption* (e.g. energy production of an interface flux: product-rule certificate + face-sum certificate + sign of `κ`). |
| **formally verified identity** | One symbolic identity checked by SymPy (e.g. bracket antisymmetry up to boundary terms, degeneracy). |
| **numerical observation** | True for the concrete mesh, `p`, and parameters tested (matrix-level checks on the 1D oracle). Never promoted. |
| **literature theorem** | Quoted (e.g. SIPG coercivity for `η` large enough). Not re-derived. |
| **violated** | A check ran and failed. Examples: non-conservative user flux, `κ` with no definite sign. |

The **energy identity used for "proven (conditional)"**. For `u_t + ∇·(au) = 0`, `∇·a = 0`, take `v = u_h`:
`d/dt ½‖u_h‖² = Σ_F ∫_F [[u]](F̂·n − a·n{{u}})` — each `K` gives `∫_K u a·∇u = ½∫_{∂K} a·n u²`, and the face sum of `½ a·n u² − F̂·n u` equals the stated integrand by `a⁺b⁺−a⁻b⁻` identity. For upwind `F̂·n = a·n{{u}} − ½|a·n|[[u]]` it is `−½|a·n|[[u]]² ≤ 0`; in general sign-definiteness is decided by SymPy on the symbolic coefficient (test: an alternating flux with indefinite `(a·n)(β·n)` yields `violated`, "NO definite sign").

## 8. Assumption registry (recorded automatically in `DGResult.assumptions`)

Examples: test/trial functions are broken polynomials; each element is Lipschitz and fields are `H¹(K)`; face orientation convention; `{{·}}` factorises only for single-valued coefficients; `M` symmetric where used; flux linear-homogeneous in `u` for wave-speed extraction; `c_max` bound is user-supplied; exact integration; continuous time; vanishing boundary terms (periodic) for bracket identities.
