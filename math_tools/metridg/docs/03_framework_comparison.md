# Comparison of existing symbolic and finite-element frameworks

Purpose: decide what to **reuse**, what to **target as an output**, and what has to be **built**. Facts marked † were checked against current documentation during this session (links at the end); the rest is from general knowledge and should be re-checked before a hard dependency is taken.

## 1. The common pattern — and the gap

Every framework below takes **the discrete weak form as input**, written by the user: the user chooses the numerical flux, writes the jump/average terms, and the framework compiles or assembles it. None starts from a continuous bracket or PDE and *derives* the interface terms while tracking which are forced by integration by parts and which are stabilisation. That derivation, its bookkeeping and its structure analysis are the novel part of `metridg`; everything downstream (assembly, quadrature, solvers) should be reused.

## 2. Frameworks

| Framework | What it is | DG-relevant facts | Symbolic derivation? | Role for metridg |
|---|---|---|---|---|
| **UFL** (FEniCS / Firedrake) | Embedded Python DSL for variational forms | † `jump(f)`, `avg(f)`, restrictions `f('+')`, `f('-')`; measures `dx, ds, dS`; † `jump(f,n)` is the *normal* jump `f⁺n⁺+f⁻n⁻` (scalar) / `f⁺·n⁺+f⁻·n⁻` (rank ≥ 1); † its only primitive beyond the usual algebra is restriction (jump/avg are conveniences) | Algebraic derivatives of forms (`derivative`, `adjoint`, `lhs/rhs`) but no IBP, no flux generation | **Primary export target** (emit UFL source); convention map below |
| **Firedrake** (TSFC form compiler, PETSc) | FE framework on UFL | † TSFC compiles UFL incl. interior-facet integrals to kernels | No | Export target for 2D/3D; PETSc solvers for free |
| **FEniCSx** (UFL, FFCx, Basix, DOLFINx) | Same UFL, C kernels | † facet-integral demos with `jump`, `avg`, `dS` | No | Export target |
| **MFEM** | C++ library, *integrator* based | † `DGDiffusionIntegrator(sigma, kappa)`, `DGTraceIntegrator(velocity, a, b)`; forms are assembled from fixed integrator classes | No — fixed hand-coded schemes | Export target via a mapping "our generated terms ↔ existing integrators" **where an exact match exists**, otherwise custom integrator codegen; check SIPG/NIPG parameter correspondence explicitly, never by name |
| **Gridap.jl** | Julia FE, weak form in code | † interior-facet `jump`/`mean` on the skeleton; † normal on skeleton is oriented outward from the cell with smaller id | No | Julia export target (our `n=n⁻` must be mapped to its orientation) |
| **Trixi.jl** (DGSEM) | Julia, nodal DG for conservation laws | † weak form + summation-by-parts + flux differencing, entropy-stable variants, built for hyperbolic systems | No — numerical-method library | Reference implementation for *entropy-stable* structure (Phase VI); different philosophy (discrete SBP algebra instead of continuous weak forms) |
| **deal.II**, **Dune/Dune-FEM**, **Nektar++**, **FreeFEM** | C++/DSL FE libraries | Face integrals / DG supported by hand-written assembly or DSL forms | No | Possible later C++ targets; not needed for the prototype |
| **SymPy** | CAS | `sympy.vector`, `euler_equations` (variational calculus), tensors module | General CAS, no weak-form semantics | **Used as component-level ground truth**, not as the AST (no rank-typed operators, no trace/jump semantics) |
| **Symbolics.jl** | Julia CAS | Fast, differential operators, code generation | Same gap as SymPy | Candidate Julia-side backend for codegen (Phase V) |
| **Cadabra** | CAS for tensor field theory | Strong index canonicalisation | Not FE-aware | Candidate for tensor canonicalisation if rank ≥ 3 expressions need normal forms |
| **Dedalus** | Spectral PDE framework with symbolic equations | Equations as text, symbolic operators | Spectral, not DG | Reference for a readable input syntax |

## 3. Reuse / build decisions

1. **Reuse SymPy for scalar algebra and the Euler operator only.** The expression language is custom because rank checking, `broken` operators, trace/jump/average semantics, and flux placeholders must be first-class nodes for the transformation rules to be *checkable*.
2. **Do not reuse UFL as the internal representation.** UFL is designed to be compiled, not rewritten: it has no hook that says "this boundary term is a numerical-flux placeholder" and its `jump(f,n)` is a normal jump while the generator needs both oriented and normal jumps to make tensors of any rank uniform. UFL is, however, the best **output** language: a derived form is a short UFL script.
3. **Reuse assembly, quadrature, mesh, solver stacks** (Firedrake/PETSc, MFEM, DOLFINx, Gridap). The 1D oracle in this repo exists to test the generator, not to replace them.
4. **Build**: IBP engine with certificates, the flux library with classified terms, interface analysis (face sums, ghost closure), the structure-verification layer, bracket/variational machinery.

## 4. Convention map for export (to be asserted by tests when the exporters exist)

| Quantity | metridg | UFL | MFEM | Gridap |
|---|---|---|---|---|
| `[[u]]` scalar/tensor | `u⁺−u⁻` | `jump(u)` | integrator-internal | `jump` (check) |
| normal jump of a scalar | `−[[u]] n` | `jump(u, n)` = `u('+')n('+') + u('-')n('-')` | – | `jump(u*n)` (notation of the DG tutorial; check) |
| `n` | `n⁻` (outward from `−`) | `n('-')` | face normal of element 1 | outward from smaller cell id |
| `{{u}}` | `(u⁺+u⁻)/2` | `avg(u)` | – | `mean(u)` |
| sign of penalty | `+η[[u]][[v]]` in the residual `R` | check sign convention of `lhs/rhs` | `kappa` scaling is per-integrator | – |

Every row is a place where a silent convention mismatch would produce a *different scheme with the right-looking formula*; the exporters must be tested against the oracle, not assumed.

## 5. Sources

* UFL paper: Alnæs et al., *Unified Form Language*, [arXiv:1211.4047](https://arxiv.org/pdf/1211.4047) (jump/avg/restriction definitions).
* UFL manual: [docs.fenicsproject.org/ufl/main/manual/form_language.html](https://docs.fenicsproject.org/ufl/main/manual/form_language.html) (measures `dx, ds, dS`).
* FFCx facet-integral demo: [FacetIntegrals.py](https://sources.debian.org/data/main/f/fenics-ffcx/1%3A0.9.0-3/demo/FacetIntegrals.py).
* TSFC: Homolya et al., [arXiv:1705.03667](https://arxiv.org/pdf/1705.03667) (restriction as the only additional primitive; interior facet integrals).
* MFEM paper: [arXiv:1911.09220](https://arxiv.org/pdf/1911.09220); integrators: [DGDiffusionIntegrator](https://docs.mfem.org/4.9/classmfem_1_1DGDiffusionIntegrator.html), [DGTraceIntegrator](https://docs.mfem.org/4.9/classmfem_1_1DGTraceIntegrator.html).
* Gridap DG tutorial: [gridap.github.io/Tutorials/dev/pages/t006_dg_discretization](https://gridap.github.io/Tutorials/dev/pages/t006_dg_discretization); user guide [arXiv:1910.01412](https://arxiv.org/pdf/1910.01412) (normal orientation on the skeleton).
* Trixi.jl DGSEM / flux differencing: [tutorial](https://trixi-framework.github.io/Trixi.jl/dev/tutorials/DGSEM_FluxDiff); Ranocha et al., [arXiv:2112.10517](https://arxiv.org/abs/2112.10517).
* Unified DG analysis (source of the IP/LDG/BR families and the flux-pair language): Arnold, Brezzi, Cockburn, Marini, *SIAM J. Numer. Anal.* 39 (2002) — cited from general knowledge, not fetched in this session.
