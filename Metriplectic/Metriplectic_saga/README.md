# MetriplecticDG

`MetriplecticDG` is a modular Julia research library for structure-preserving
discretizations of metriplectic dynamical systems.

The repository implements a discontinuous Galerkin (DG) foundation, product
phase-space operators, and bracket-first metriplectic prototypes. The current
validated scope includes periodic 1D1V advection, a spatially homogeneous 2V
Landau metric flow, and a spatially resolved 1D2V model with a skew Poisson
operator, an `x`-local 2V Landau metric, a three-direction Vlasov advection
operator, and short-run diagnostics. These are small research/verification
models, not a production plasma solver. Production Landau fluxes and
time-integration, physical velocity-boundary conditions, Maxwell fields, and
full Vlasov--Maxwell--Landau coupling remain future work.

## Implemented

### Phase I numerical infrastructure

- 1D Legendre polynomial basis on the reference element `[-1, 1]`
- Gauss–Legendre quadrature on `[-1, 1]` and mapped intervals
- Affine 1D geometry mappings (`LineElement`) and 1D meshes (`Mesh1D`)
- Local DG mass-matrix assembly, application, and Cholesky solves
- Local L2 projection onto Legendre modal coefficients
- Reference/physical differentiation (basis derivatives and coefficient-space)

### 1D DG layer

- `DGSpace` and `DGField` (modal coefficients as an `Np × Ne` matrix)
- Interior, boundary, and periodic face connectivity and boundary-condition tags
- Endpoint and interface traces
- Normal-signed jumps and averages (default 1D orientation `u⁻ - u⁺`)
- Scalar numerical fluxes (`CentralFlux`, `UpwindFlux`, `RusanovFlux`)
- A scalar 1D weak derivative with prescribed traces

### Global 1D assembly and lifting

- Element-major global coefficient layout:
  `global_dof(space, e, a) = (e - 1) * Np + a`
- Global block-diagonal DG mass matrix and `O(N)` diagonal apply/solve on the
  affine Legendre path, without forming an explicit inverse matrix
- Global broken-gradient volume matrix `G^vol`
- Face lifting matrix `R^face` and lifting operator `M^{-1} R^face`
- Global discrete gradient `D_h = M^{-1}(G^vol + R^face)`, stored sparse on
  the Legendre path

### Local 2D tensor-product substrate

- 2D tensor-product Gauss–Legendre quadrature
- Tensor-product Legendre basis with mode ordering `i` fastest
- Tensor-product mass matrices (`kron(M2, M1)`) and matrix-free application
- `TensorDGSpace` on the local reference square

### 1D1V product phase-space layer

- `ProductMesh1D1V` built from independent affine 1D `x` and `v` meshes with
  cells linearized `x` fastest:
  `cell_index(mesh, ex, ev) = (ev - 1) * Nx + ex`
- Separate `x`-face and `v`-face families (`xinterior`, `xperiodic`,
  `xboundary`, and the `v` analogues) in `ProductConnectivity`; periodic wrap
  faces are explicit, never inferred from flux values
- `ProductDGSpace` on tensor Legendre bases with quadrature order checked
  against the selected polynomial degrees; tensor mode ordering is `x` fastest:
  `m(j, i) = j * (px + 1) + i + 1`
- Global vector layout is element-major, local modes fastest:
  `global_dof(space, e, m) = (e - 1) * Np + m`
- Product mass, tensor L2 projection (fast diagonal and dense paths), tensor
  Vandermonde/trace matrices, directional volume gradients, face lifting, and
  `D_h` for `:x` and `:v` axes with tangential face measures
- Domain tags `DOMAIN_TAGS = (:K, :Fx, :Fv, :dOmegaX, :dOmegaV)`, tagged
  `IntegralTerm`s, strict `FluxSelection` lookup with no hidden defaults
  (Vlasov requires both `(:hyperbolic, :Fx)` and `(:hyperbolic, :Fv)`), and
  explicit `BoundaryClosure`/`BoundaryClosureSet` validation (`:reflect`
  is rejected as open)

### Vlasov advection model and periodic oracle

- `VlasovAdvection1D1V` assembles the weak-form semidiscrete residual
  `R(u,t)` for `∂_t f + ∂_x(v f) + ∂_v(a(x,v,t) f) = 0` with `Central` or
  `Upwind` flux policies selected by domain, and builds the corresponding
  sparse operator for small verification problems
- `mass_functional`, `vlasov_rhs!`, `vlasov_advection_matrix`, and
  `validate_vlasov_closures` cover the semidiscrete advection slice while
  rejecting nonperiodic boundary assembly explicitly
- `vlasov_periodic_oracle` (private fixed-step classical RK4 diagnostic loop,
  not a production integrator) rejects nonperiodic models, and
  `run_vlasov_oracle` returns a `StructureReport` of numerical verdicts for
  mass, central energy neutrality, upwind dissipation, constant kernel,
  nonperiodic rejection, free-streaming and constant-acceleration
  characteristic convergence, mass drift, and RK4 temporal refinement
- Every oracle verdict records assumptions and tolerances; no structure or
  convergence claim is made outside those recorded conditions

### Bracket-first metriplectic layer

- Entropy families `BoltzmannEntropy`, `QuadraticEntropy`, and
  `FermiDiracEntropy` with explicit admissible-domain checks, `entropy_density`,
  `entropy_prime`, `entropy_second`, `compatible_mobility`, and
  `morrison_residual` (`M(f) s''(f) = -1`)
- `EntropyFunctional`, `KineticEnergyFunctional`,
  `IsotropicKineticEnergyFunctional`, and `FreeEnergyFunctional`
  (`F = H - S`) with `functional_value`, `functional_gradient`, and
  `functional_variational_derivative` (`δ_h F = M^{-1} ∇_u F`)
- `PoissonStructure1D1V` on a periodic product space: discrete bracket
  `{A,B}_h = ∇Aᵀ J(u) ∇B` with skew-symmetric `J(u)` built from directional
  product `D_h` gradients and ghost-consistent face lifting
- `LandauKernel(dim, eps)` and `landau_tensor` implementing
  `U_eps(g) = (|g|^2 I - g gᵀ)/(|g|^2 + eps^2)^(3/2)` with explicit same-node
  omission (`g = 0, eps = 0` rejected)
- `NodalLandauBracket` and `assemble_landau_psd_matrix` for arbitrary velocity
  dimension `d`: symmetric PSD nodal matrix `L_PSD`, symmetric negative
  semidefinite bracket `(A,B)_h = -1/2 G_Aᵀ L_PSD G_B`, and mass/momentum/energy
  nullspace checks in `d >= 2`
- `LandauMetricStructure` on the 1D1V product space: because `d = 1` velocity
  dimension makes `U_eps == 0` identically, its metric operator is exactly zero
  and no physical Landau dissipation is claimed in 1D1V
- `MetriplecticBracketModel` and `metriplectic_rhs!` evaluating
  `du/dt = J(u) ∇F + G(u) ∇F`, `F = H - S`, with explicit entropy-family
  matching, periodic-boundary validation, and documented assumptions
- `bracket_structure_report` / `run_bracket_oracle` returning a 23-verdict
  `StructureReport`: functional-gradient and Morrison checks, Poisson
  antisymmetry, 1D1V zero-metric identity, `d = 2` Landau kernel/bracket matrix
  checks, and explicit `:open` verdicts for the unproved discrete Poisson
  Jacobi identity and local-entropy Casimir property

### Metric-bracket discretization and derived semi-discrete EoM

The dissipative slice follows the bracket-first route of Barham, Morrison, and
Zaidni: discretize the metric bracket on the chosen DG space, then derive the
already-discretized equations of motion from that discrete bracket. The
collision PDE is not discretized separately.

1. **Discrete functionals and variational derivatives.** A discrete functional
   `A_h(u)` has coefficient gradient `∇_u A_h` and discrete variational
   derivative coefficients `δ_h A_h = M⁻¹ ∇_u A_h`. This is the discrete
   replacement for `δA/δf` in the continuous metric bracket.
2. **Discretize the metric bracket.** The continuous Landau bracket is
   `(A,B)_M[f] = -κ/2 ∫∫ Γ(A;v,v′)ᵀ M(f(v)) U_eps(v-v′) M(f(v′)) Γ(B;v,v′) dv dv′`,
   with `Γ(A;v,v′) = ∇_v(δA/δf)(v) - ∇_{v′}(δA/δf)(v′)`.
   Replacing the velocity integrals by quadrature nodes and omitting same-node
   pairs gives `NodalLandauBracket` /
   `assemble_landau_psd_matrix`:
   `(A_h,B_h)_h = -1/2 G_Aᵀ L_PSD(u) G_B`, with symmetric PSD `L_PSD(u)`.
3. **Coefficient-space bracket matrix.** On the two-axis product DG space the
   stacked nodal velocity-gradient vector is
   `G_A = D M⁻¹ ∇_u A_h`, where `D = [D_v1; D_v2]` maps coefficients to nodal
   directional velocity gradients. Therefore
   `(A_h,B_h)_h = ∇_u A_hᵀ G(u) ∇_u B_h` with
   `G(u) = -1/2 M⁻¹ Dᵀ L_PSD(u) D M⁻¹`.
   `homogeneous_landau_2v_bracket` evaluates the bracket directly and
   `homogeneous_landau_2v_metric_matrix` returns its coefficient-space matrix
   `G(u)`.
4. **Derive the semi-discrete EoM from the bracket.** Requiring the discrete
   variation identity for every coefficient gradient `g_A`,
   `g_Aᵀ du/dt = dA_h/dt = (A_h,F_h)_h = g_Aᵀ G(u) ∇_u F_h`,
   yields the already-discretized equation
   `du/dt = G(u) ∇_u F_h`, `F_h = H_h - S_h`.
   `homogeneous_landau_2v_rhs` / `homogeneous_landau_2v_rhs!` evaluate this
   derived EoM, and the prototype report numerically checks
   `∇_u Sᵀ (du/dt) = (S_h,F_h)_h` to tolerance.

### Homogeneous 2V Landau minimal prototype built from the derived EoM

- `HomogeneousLandau2VModel` is a deliberately small, extensible prototype built
  from the derived EoM above. It reuses the two-axis `ProductDGSpace` substrate
  on a finite velocity box with both axes interpreted as velocity components
  `(v1, v2)` and nonperiodic connectivity (boundary lifting at the velocity-box
  faces omitted; physical velocity-space boundary physics remains open)
- `IsotropicKineticEnergyFunctional` implements `H = (mass/2) ∫ (v1² + v2²) f_h`
  on this two-velocity interpretation; existing entropy and `F = H - S`
  functionals supply the discrete variational derivatives entering the metric
  bracket
- `homogeneous_landau_2v_bracket` evaluates the discretized metric bracket for
  arbitrary coefficient-space functional gradients, while
  `homogeneous_landau_2v_metric_apply` and
  `homogeneous_landau_2v_metric_matrix` expose its coefficient-space matrix
  `G(u) = -1/2 M⁻¹ Dᵀ L_PSD(u) D M⁻¹`. Unlike the 1D1V physical slice, this
  `d = 2` bracket is nonzero and dissipative
- `homogeneous_landau_2v_rhs!` / `homogeneous_landau_2v_rhs` evaluate the EoM
  derived from the discrete metric bracket; there is no independently
  discretized collision PDE, Poisson/Vlasov `x`-advection, or Maxwell coupling
  in this prototype
- `homogeneous_landau_2v_invariants` and
  `homogeneous_landau_2v_entropy_production` report mass, both momentum
  components, isotropic energy, entropy, free energy, and `∇Sᵀ G ∇F`
- `homogeneous_landau_2v_rk4_step`, `evolve_homogeneous_landau_2v`, and
  `run_homogeneous_landau_2v_prototype` provide a private fixed-step classical
  RK4 diagnostic driver (not a production or structure-preserving time
  integrator), domain checking after each step, and stored trajectory data
- `homogeneous_landau_2v_report` returns a 9-verdict `StructureReport` for a
  stored trajectory: metric-bracket symmetry, negative semidefiniteness,
  mass/momentum/energy nullspace, consistency of the derived EoM with the
  discretized bracket, invariant drift, stepwise entropy nondecrease, stepwise
  free-energy nonincrease, admissible nodal-domain positivity, and strict
  entropy increase
- On the default 2-cell-by-2-cell `p=2` prototype (`N = 36`, `Nq = 64`,
  `eps = 0.1`, `kappa = 1`, `T = 0.02`, `dt = 1e-4`), the prototype script
  observes mass `16.0`, momenta near `(0, 0.814867)`, energy `21.33333333333`,
  entropy increasing from `-0.1482187001` to `-0.0697127141`, free energy
  decreasing from `21.4815520334` to `21.4030460475`, a derived-EoM/bracket
  identity residual around roundoff, and report violations `false`

### Spatial 1D2V bracket model

- `ProductMesh1D2V` and `ProductDGSpace1D2V` keep distinct `x`, `v1`, and `v2`
  axes; cell order is `x`-fastest, then `v1`, then `v2`, and local Legendre
  modes are ordered `x`-fastest
- `ProductQuadratureData1D2V` stores the three physical coordinates and groups
  velocity nodes by spatial cell and spatial quadrature point
- `PoissonStructure1D2V` builds a skew coefficient-space free-streaming
  bracket; `VlasovAdvection1D2V` assembles all three weak-form directions and
  requires distinct `Fx`, `Fv1`, and `Fv2` flux selections
- `LandauMetricStructure1D2V` applies the 2V Landau bracket independently at
  each spatial quadrature point. It never couples velocity nodes at different
  `x`; its matrix-free apply is the primary operation and the dense matrix is
  only for small diagnostics
- `MetriplecticBracketModel1D2V` evaluates the derived semidiscrete RHS
  `du/dt = J(u) grad(H-S) + G(u) grad(H-S)`. The report checks skewness,
  metric symmetry/negative semidefiniteness, spatial locality, invariants,
  bracket/RHS duality, and a short RK4 trajectory. The Poisson Jacobi identity
  and exact entropy Casimir remain `:open`
- The current 1D2V diagnostic uses periodic Poisson connectivity on all axes
  and a truncated, nonperiodic velocity box for the metric, with velocity-face
  lifting omitted. This is an explicit prototype boundary contract, not a
  validated physical finite-box boundary model

### Verification vocabulary

- `Verdict` with statuses `:identity`, `:conditional`, `:numerical`,
  `:literature`, `:violated`, and `:open`
- `numerical_verdict`, `report_symmetry`, `report_psd`, and `report_nullspace`
- `StructureReport` for collecting verdicts with assumptions, tolerances, and
  measured values

## Next development steps

The periodic 1D2V free-streaming baseline is implemented. Run
`julia --project=. scripts/vlasov_1d2v_transport_check.jl`: for `p=2` it
reports spatial orders 3.19 and 2.98 over `Nx=2,4,8`, RK4 temporal order 4.00
under step halving, and mass drift below `1.5e-14`. This confirms the periodic
zero-acceleration transport slice only.

**Decision needed next: choose the velocity-edge model.** The current Poisson
and pure-transport operators use periodic edges on all axes, while the Landau
metric uses periodic `x` and a finite, nonperiodic velocity box without
boundary lifting. Do not mix these contracts in the combined model. Choose one:

- Periodic velocity torus: wrap `v1` and `v2` in Poisson, Vlasov, and Landau.
- Finite velocity box with zero-normal-flux closure: derive compatible edge
  terms for all three structures and verify mass, both momenta, and energy.
- Finite velocity box with prescribed inflow/outflow or reflection: specify
  the boundary data/law and its effect on the metriplectic degeneracies.

After that choice, implement consistent edge handling and continue in order:

1. Establish or explicitly leave open the discrete Poisson Jacobi/Casimir
   property; skew symmetry alone is not enough.
2. Scale the Landau apply while preserving the dense small-problem reference;
   compare memory, runtime, locality, sign, and nullspaces.
3. Add an AVF/discrete-gradient integrator after defining admissibility,
   nonlinear residuals, and fully discrete acceptance checks.
4. Add Maxwell and end-to-end Vlasov--Maxwell--Landau coupling only after the
   boundary, bracket, metric, and integrator gates pass.

The expanded task-by-task criteria and equations are in
[`docs/usage.tex`](docs/usage.tex) and
[`../../LaTeX/Axiom/text/part_3/metri-gyro.tex`](../../LaTeX/Axiom/text/part_3/metri-gyro.tex).

## Not yet implemented

Reserved for later work: production DG Landau collision operators and flux
matrices, pressure/density positivity limiters, physical velocity-space boundary
conditions, discrete Jacobi/Casimir-preserving Poisson formulations,
AVF/discrete-gradient time integrators, production time integration and
nonlinear solvers, Maxwell curl operators, reflecting and general nonperiodic
Vlasov boundary physics, general diagnostics/IO, and a driver. The directories
`Integrators`, `Solvers`, `IO`, and the file `src/Driver.jl` remain
reserved/empty. Physical Landau dissipation is trivial on any `d = 1` velocity
slice by the identity `U_eps = 0`; the homogeneous 2V prototype is the minimal
working path to nontrivial `d = 2` dissipation, but it is spatially homogeneous,
uses a truncated finite velocity box with omitted boundary lifting, and its RK4
driver is diagnostic only. The spatial 1D2V extension also has a short RK4
diagnostic path; neither driver is a production integrator.

## Mathematical conventions

- Reference interval: `[-1, 1]`.
- Legendre normalization: `P_n(1) = 1`.
- Orthogonality: `\int_{-1}^{1} P_m(ξ) P_n(ξ) dξ = 2/(2n+1) δ_{mn}`.
- Affine mapping for a physical element `[a,b]`:
  `x(ξ) = (a+b)/2 + (b-a)/2 * ξ`, with Jacobian `J = dx/dξ = (b-a)/2`.
- Physical derivative scaling: `d/dx = (2/(b-a)) d/dξ`.
- Global DOF ordering is element-major, so the coefficient matrix `coeffs` of
  a `DGField` maps to the global vector via `vec(coeffs)`.
- For an interior/periodic face with left element trace `u⁻` and right element
  trace `u⁺`, `jump(u⁻, u⁺) = u⁻ - u⁺` and
  `average(u⁻, u⁺) = (u⁻ + u⁺)/2`.
- 1D1V tensor-product ordering keeps `x` fastest in both cells and local modal
  degrees: `m = j * (px + 1) + i + 1` for tensor degrees `(i, j)`, and
  `e = (ev - 1) * Nx + ex` for axis cells `(ex, ev)`.
- Directional face measures include the tangential Jacobian:
  an `x`-face carries `J_v w_v(η)` and a `v`-face carries `J_x w_x(ξ)`.
- `x` and `v` boundary conditions are independent; each axis is periodic on
  both ends or nonperiodic on both ends. Periodic wrap faces are explicit
  entities, and the periodic Vlasov oracle rejects nonperiodic models.

### Coefficient-space gradient vs. variational derivative

For a discrete functional `F(u_h)` represented by coefficients `u`, distinguish

- coefficient-space gradient: `∇_u F`
- L2/variational-derivative coefficients `δ` with `δF/δu ↔ δ`:

`M δ = ∇_u F`, i.e. `δ = M^{-1} ∇_u F`.

The functional layer implements this conversion together with exact
quadrature-functional gradients for entropy, kinetic energy, and generalized
free energy. AVF/difference-quotient discrete gradients remain future work.

## Package layout

```text
src/
├── MetriplecticDG.jl
├── Core/
│   ├── Interfaces.jl
│   ├── domains.jl
│   └── Verdict.jl
├── Diagnostics/
│   ├── StructureReport.jl
│   ├── oracle_1d1v.jl
│   ├── bracket_report.jl
│   ├── metriplectic_1d2v.jl
│   └── vlasov_oracle_1d2v.jl
├── Discretization/
│   ├── GlobalMassMatrix.jl
│   ├── Lifting.jl
│   ├── ProductFaces.jl
│   ├── ProductDGSpace.jl
│   ├── ProductOperators.jl
│   ├── ProductDGSpace1D2V.jl
│   ├── ProductOperators1D2V.jl
│   ├── domain_fluxes.jl
│   └── ... (Phase I, 1D DG, and tensor files)
├── Functionals/
│   ├── entropy.jl
│   ├── energy.jl
│   └── derivatives.jl
├── Geometry/
│   ├── ProductMesh1D1V.jl
│   └── ProductMesh1D2V.jl (+ 1D mesh/element/BC/connectivity files)
├── Models/
│   ├── Landau/
│   │   ├── kernel.jl
│   │   └── homogeneous_2v.jl
│   ├── Metriplectic/
│   │   └── bracket_model.jl
│   └── Vlasov/
│       ├── advection.jl
│       └── boundary.jl
├── Structures/
│   ├── poisson.jl
│   ├── metric.jl
│   ├── poisson1d2v.jl
│   └── metric1d2v.jl
├── Driver.jl
├── Integrators/
├── IO/
└── Solvers/
```

The reserved directories `Integrators`, `Solvers`, `IO`, and `src/Driver.jl`
are kept for later phases.

## Quick start

From the package root:

```julia
using MetriplecticDG

elem  = LineElement(0.0, 1.0)
basis = LegendreBasis(4)
rule  = gauss_legendre(5)   # enough for degree-4 projection

f(x) = exp(x)
coeffs = project_l2(f, basis, rule, elem)

x = 0.5
fh = evaluate_polynomial(coeffs, basis, elem, x)
@show fh f(x)
```

Global 1D DG operators:

```julia
using MetriplecticDG

mesh  = uniform_mesh(0.0, 1.0, 4)
space = DGSpace(LegendreBasis(3), gauss_legendre(5), mesh)
conn  = build_connectivity(mesh)

M  = assemble_global_mass(space)          # sparse, diagonal for Legendre
Dh = dg_gradient_matrix(space, conn)      # sparse D_h

w = to_global_vector(project_field(x -> x^2, space))
dw = Dh * w                                # coefficients of 2x
```

Periodic 1D1V Vlasov advection and oracle:

```julia
using MetriplecticDG

mesh = uniform_product_mesh(-pi, pi, 3, -pi, pi, 3)
space = ProductDGSpace(2, 2, 4, 4, mesh)

fluxes = FluxSelection((:hyperbolic, :Fx) => Central(),
                       (:hyperbolic, :Fv) => Central())
model = VlasovAdvection1D1V(space, fluxes, (x, v, t) -> 0.5)

u0 = to_global_vector(project_field(vlasov_test_initial_data, space))
report = run_vlasov_oracle()              # all numerical verdicts
@show has_violation(report)               # false
```

`VlasovAdvection1D1V` requires both `(:hyperbolic, :Fx)` and
`(:hyperbolic, :Fv)` selections; `select_flux` throws instead of falling back
to a default. The RK4 loop inside `vlasov_periodic_oracle` is a private
fixed-step diagnostic only, rejects nonperiodic models, and is not a
production time integrator. The accelerated convergence check uses
`vlasov_accelerated_test_initial_data`, whose exact characteristic remains
periodic on the velocity torus under constant acceleration.

Bracket-first periodic 1D1V model and report:

```julia
using MetriplecticDG

mesh = uniform_product_mesh(-pi, pi, 2, -pi, pi, 2)
space = ProductDGSpace(2, 2, 4, 4, mesh)
bc = ProductBoundaryConditions(xperiodic=true, vperiodic=true)
conn = build_connectivity(space.mesh, bc)

poisson = PoissonStructure1D1V(space, conn)
family = BoltzmannEntropy()
metric = LandauMetricStructure(space, family; kappa=1.0, eps=0.0)  # zero in d=1
model = MetriplecticBracketModel(space, poisson, metric, family; mass=1.0)

u0 = to_global_vector(project_field(bracket_test_initial_data, space))
rhs = metriplectic_rhs(model, u0)          # J gradF + G gradF, F = H - S
report = run_bracket_oracle()              # no violations; Jacobi/Casimir open
@show has_violation(report)                # false
```

On the 1D1V mesh the physical Landau tensor vanishes identically (`d = 1`
velocity dimension), so the metric part of `metriplectic_rhs` is zero. The
nodal `NodalLandauBracket` supports nontrivial `d >= 2` velocity node sets; its
matrix, sign, and mass/momentum/energy nullspaces are checked in the report.
The discrete Poisson Jacobi identity and exact local-entropy Casimir are not
claimed analytically and are reported as `:open`; on the coarse report mesh the
coordinate-function Jacobi diagnostic is nonzero, so the Poisson discretization
is not a structure-preserving Jacobi bracket.

Metric-bracket discretization and the derived minimal 2V prototype:

```julia
using MetriplecticDG
using LinearAlgebra: dot

model = HomogeneousLandau2VModel(
    Nv1=2, Nv2=2, px=2, pv=2, nq1=4, nq2=4,
    v1bounds=(-2.0, 2.0), v2bounds=(-2.0, 2.0),
    eps=0.1, kappa=1.0, mass=1.0,
    family=BoltzmannEntropy())

u0 = to_global_vector(project_field(
    homogeneous_landau_2v_test_initial_data, model.space))
data = model.nodal.quadrature
gS = functional_gradient(model.entropy, model.space, u0, data)
gF = functional_gradient(model.free_energy, model.space, u0, data)

# Discretized metric bracket and its coefficient-space matrix G(u)
bracket_SF = homogeneous_landau_2v_bracket(model, u0, gS, gF)
G = homogeneous_landau_2v_metric_matrix(model, u0)

# EoM derived by duality from the discrete bracket
rhs = homogeneous_landau_2v_rhs(model, u0)       # G * gF
@show dot(gS, rhs) ≈ bracket_SF                  # derived EoM = bracket action

result = run_homogeneous_landau_2v_prototype(model, u0; T=0.02, dt=1e-4)
@show result.trajectory.invariants[end]
@show has_violation(result.report)               # false
```

This builds only the homogeneous 2V metric collision block derived from the
discretized metric bracket, not the coupled Vlasov--Maxwell--Landau system.
The velocity box is truncated and nonperiodic, and the RK4 loop is a private
diagnostic prototype rather than a production time integrator.

Spatially resolved 1D2V uses a separate three-axis API:

```julia
using MetriplecticDG

mesh = uniform_product_mesh_1d2v(
    -pi, pi, 2, -2.0, 2.0, 2, -2.0, 2.0, 2)
space = ProductDGSpace1D2V(2, 2, 2, 3, 3, 3, mesh)
family = BoltzmannEntropy()

# The Poisson structure currently requires periodicity on all axes.
poisson = PoissonStructure1D2V(
    space, ProductBoundaryConditions1D2V(
        xperiodic=true, v1periodic=true, v2periodic=true))

# The Landau block uses a truncated finite velocity box; velocity-face
# lifting/physical boundary conditions are not implemented.
metric_conn = build_connectivity(
    mesh, ProductBoundaryConditions1D2V(xperiodic=true))
metric = LandauMetricStructure1D2V(
    space, metric_conn, family; eps=0.1, kappa=1.0)
model = MetriplecticBracketModel1D2V(
    space, poisson, metric, EntropyFunctional(family); mass=1.0)

u0 = to_global_vector(project_field(metriplectic_1d2v_test_initial_data, space))
rhs = metriplectic_rhs(model, u0)  # J(u) grad(H-S) + G(u) grad(H-S)

result = run_metriplectic_1d2v_oracle(T=2e-7, dt=1e-7)
@show has_violation(result.report)
```

The report deliberately leaves the discrete Poisson Jacobi identity and exact
entropy-Casimir property open. It includes dense matrix checks and is intended
for small meshes. Reproduce the full diagnostic with
`julia --project=. scripts/metriplectic_1d2v_check.jl`.

## Example scripts

Run the Phase I projection demo:

```bash
julia --project=. scripts/polynomial_projection.jl
```

Run the spatial 1D2V bracket, locality, invariant, and short-trajectory checks:

```bash
julia --project=. scripts/metriplectic_1d2v_check.jl
```

Run the periodic pure-transport convergence study. It prints independent
spatial and RK4 time-step refinement tables, observed rates, mass drift, and a
small `StructureReport`:

```bash
julia --project=. scripts/vlasov_1d2v_transport_check.jl
```

Run the global 1D assembly/lifting verification demo, which prints a
`StructureReport` of numerical verdicts:

```bash
julia --project=. scripts/dg_structure_check.jl
```

Run the periodic 1D1V Vlasov oracle check. It prints the discretization
configuration (degrees, quadrature, mesh, `dt`, `T`, acceleration, policies),
the full verdict report, and `violations: false/true`, exiting with status 1 if
any verdict is violated:

```bash
julia --project=. scripts/vlasov_oracle_check.jl
```

Run the bracket-first verification check. It prints the configuration and full
23-verdict `StructureReport`, including explicit `:open` verdicts for the
unproved discrete Poisson Jacobi/Casimir properties:

```bash
julia --project=. scripts/bracket_oracle_check.jl
```

Run the minimal homogeneous 2V Landau prototype. It prints the configuration,
trajectory checkpoints, invariant/entropy and derived-EoM/bracket diagnostics,
and a 9-verdict
`StructureReport`, and exits with status 1 if any verdict is violated:

```bash
julia --project=. scripts/minimal_prototype.jl
```

## Tests

```bash
julia --project=. -e 'using Pkg; Pkg.test()'
```

Run the suite with Julia 1.10 or later; the checked development environment is
Julia 1.12.5.

## Quadrature algorithm

`gauss_legendre(n)` computes Gauss–Legendre nodes and weights using the
Golub–Welsch algorithm: eigen-decomposition of the symmetric tridiagonal Jacobi
matrix for Legendre polynomials (`LinearAlgebra.SymTridiagonal`/`eigen`). This
uses only Julia stdlib (`LinearAlgebra`, `SparseArrays`) and is numerically
reliable for the moderate quadrature orders used so far.

## Development status

The current code implements the 1D DG foundation, global assembly/lifting
operators, the 1D1V product phase-space flux/closure contracts, the legacy
semidiscrete periodic Vlasov advection operator with its private-RK4 oracle,
a bracket-first metriplectic layer (entropy/energy/free-energy functionals,
variational derivatives, discrete Poisson bracket, Landau kernel, nodal
`d >= 2` metric bracket, 1D1V bracket RHS, and bracket verification report),
and a homogeneous 2V Landau minimal working prototype with genuine metric
dissipation and fixed-step RK4 diagnostic trajectory reporting. Later work
adds Maxwell/curl, a production Landau collision operator, physical
velocity-space boundary conditions, Jacobi/Casimir-preserving bracket
discretizations, production time integration, and full Vlasov–Maxwell coupling.
The test suite covers the legacy 1D layer plus the 1D1V mesh, operator,
domain/flux, Vlasov-oracle, functional, Landau, bracket, and homogeneous 2V
prototype layers.
