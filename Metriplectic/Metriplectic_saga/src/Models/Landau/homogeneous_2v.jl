"""
    HomogeneousLandau2VModel

Minimal working prototype for a spatially homogeneous two-velocity (2V)
Landau collision metric flow. It reuses the two-axis [`ProductDGSpace`](@ref)
substrate on a finite velocity box with both product axes interpreted as
velocity components `(v_1, v_2)`.

The state is evolved only by the metric bracket,

    du/dt = G(u) ∇_u F,    F = H - S,

where `H` is [`IsotropicKineticEnergyFunctional`](@ref), `S` is
[`EntropyFunctional`](@ref), and `G(u) = -1/2 M^{-1} D^T L_PSD(u) D M^{-1}` is
assembled from [`NodalLandauBracket`](@ref) evaluated at the product
quadrature nodes. This is not the 1D1V spatial+velocity model: it has no
`x`-advection, Poisson bracket, Maxwell field, or boundary physics. The
prototype assumes a truncated finite velocity box with nonperiodic
connectivity and uses explicit fixed-step RK4 only as a diagnostic driver,
not as a production structure-preserving time integrator.
"""
struct HomogeneousLandau2VModel{S<:ProductDGSpace,C<:ProductConnectivity,
                                N<:ProductNodalData,B<:NodalLandauBracket,
                                E<:IsotropicKineticEnergyFunctional,
                                EN<:EntropyFunctional,
                                FE<:FreeEnergyFunctional}
    space::S
    connectivity::C
    nodal::N
    bracket::B
    energy::E
    entropy::EN
    free_energy::FE
end

"""
    HomogeneousLandau2VModel(space, connectivity, family, kernel; kappa=1.0, mass=1.0)

Construct the homogeneous 2V metric-flow prototype on an existing product DG
space and nonperiodic finite-box connectivity. `kernel` must have velocity
dimension `2`; periodic connectivity is rejected explicitly so the prototype
keeps the documented finite-box conservation assumptions.
"""
function HomogeneousLandau2VModel(space::ProductDGSpace,
                                  connectivity::ProductConnectivity,
                                  family::AbstractEntropyFamily,
                                  kernel::LandauKernel;
                                  kappa::Real=1.0, mass::Real=1.0)
    kernel.dim == 2 ||
        throw(ArgumentError("HomogeneousLandau2VModel requires LandauKernel dimension 2; got $(kernel.dim). The 1D1V product metric is identically zero."))
    isempty(connectivity.xperiodic) && isempty(connectivity.vperiodic) ||
        throw(ArgumentError("HomogeneousLandau2VModel requires nonperiodic finite-box connectivity; periodic velocity wrap is not supported by this prototype"))

    energy = IsotropicKineticEnergyFunctional(mass)
    entropy = EntropyFunctional(family)
    free_energy = FreeEnergyFunctional(energy, entropy)
    nodal = product_nodal_data(space, connectivity)
    data = nodal.quadrature
    T = eltype(data.weights)
    nodes = Vector{Vector{T}}(undef, length(data.weights))
    @inbounds for q in eachindex(nodes)
        nodes[q] = T[data.xs[q], data.vs[q]]
    end
    bracket = NodalLandauBracket(nodes, data.weights, kappa, kernel, family)
    return HomogeneousLandau2VModel{typeof(space),typeof(connectivity),
                                    typeof(nodal),typeof(bracket),
                                    typeof(energy),typeof(entropy),
                                    typeof(free_energy)}(
        space, connectivity, nodal, bracket, energy, entropy, free_energy)
end

"""
    HomogeneousLandau2VModel(; Nv1=2, Nv2=2, px=2, pv=2, nq1=px+2, nq2=pv+2,
                             v1bounds=(-2.0,2.0), v2bounds=(-2.0,2.0),
                             eps, kappa=1.0, mass=1.0,
                             family=BoltzmannEntropy())

Convenience builder for the minimal homogeneous 2V prototype. The
regularization `eps` is a required keyword so the Landau-kernel assumption is
always explicit; `kernel = LandauKernel(2, eps)`.
"""
function HomogeneousLandau2VModel(; Nv1::Integer=2, Nv2::Integer=2,
                                   px::Integer=2, pv::Integer=2,
                                   nq1::Integer=px + 2, nq2::Integer=pv + 2,
                                   v1bounds::Tuple{<:Real,<:Real}=(-2.0, 2.0),
                                   v2bounds::Tuple{<:Real,<:Real}=(-2.0, 2.0),
                                   eps::Real,
                                   kappa::Real=1.0, mass::Real=1.0,
                                   family::AbstractEntropyFamily=BoltzmannEntropy())
    mesh = uniform_product_mesh(v1bounds[1], v1bounds[2], Nv1,
                                v2bounds[1], v2bounds[2], Nv2)
    space = ProductDGSpace(px, pv, nq1, nq2, mesh)
    conn = build_connectivity(space.mesh,
                              ProductBoundaryConditions(xperiodic=false,
                                                        vperiodic=false))
    kernel = LandauKernel(2, eps)
    return HomogeneousLandau2VModel(space, conn, family, kernel;
                                    kappa=kappa, mass=mass)
end

"""
    homogeneous_landau_2v_test_initial_data(v1, v2)

Smooth globally positive initial distribution used by the minimal prototype:
`1 + 0.25 cos(pi v1/2) cos(pi v2/2) + 0.08 sin(pi v2/2)`.
"""
homogeneous_landau_2v_test_initial_data(v1, v2) =
    1.0 + 0.25 * cos(pi * v1 / 2) * cos(pi * v2 / 2) +
    0.08 * sin(pi * v2 / 2)

function _check_homogeneous_landau_state(model::HomogeneousLandau2VModel,
                                         u::AbstractVector,
                                         name::AbstractString="state")
    N = ndofs_total(model.space)
    length(u) == N ||
        throw(DimensionMismatch("$name has length $(length(u)); expected $N"))
    return nothing
end

function _check_homogeneous_landau_admissible(model::HomogeneousLandau2VModel,
                                              u::AbstractVector)
    data = model.nodal.quadrature
    fvals = data.E * u
    @inbounds for q in eachindex(fvals)
        # Domain check via the entropy family; invalid values throw ArgumentError.
        entropy_density(model.entropy.family, fvals[q])
    end
    return nothing
end

function _homogeneous_stack_velocity_gradient(nodal::ProductNodalData,
                                              coeff::AbstractVector)
    g1 = nodal.Dx_nodal * coeff
    g2 = nodal.Dv_nodal * coeff
    nq = length(g1)
    T = promote_type(eltype(g1), eltype(g2))
    G = Vector{T}(undef, 2 * nq)
    @inbounds for q in 1:nq
        G[2q - 1] = convert(T, g1[q])
        G[2q] = convert(T, g2[q])
    end
    return G
end

function _homogeneous_coefficient_gradient_to_node_gradient(
        model::HomogeneousLandau2VModel, grad::AbstractVector)
    _check_homogeneous_landau_state(model, grad, "gradient")
    delta = global_mass_solve(model.space, grad)
    return _homogeneous_stack_velocity_gradient(model.nodal, delta)
end

function _homogeneous_apply_with_L(model::HomogeneousLandau2VModel,
                                   L::AbstractMatrix,
                                   grad::AbstractVector)
    _check_homogeneous_landau_state(model, grad, "gradient")
    nodal = model.nodal
    nq = length(nodal.quadrature.weights)
    size(L) == (2 * nq, 2 * nq) ||
        throw(DimensionMismatch("Landau matrix has size $(size(L)); expected $((2 * nq, 2 * nq))"))

    G = _homogeneous_coefficient_gradient_to_node_gradient(model, grad)
    r = -0.5 .* (L * G)

    q1 = Vector{eltype(r)}(undef, nq)
    q2 = Vector{eltype(r)}(undef, nq)
    @inbounds for q in 1:nq
        q1[q] = r[2q - 1]
        q2[q] = r[2q]
    end
    w = transpose(nodal.Dx_nodal) * q1 + transpose(nodal.Dv_nodal) * q2
    return global_mass_solve(model.space, w)
end

"""
    homogeneous_landau_2v_bracket(model, u, gradA, gradB)

Evaluate the discretized Landau metric bracket on two coefficient-space
functional gradients,

    (A_h, B_h)_h = -1/2 G_A^T L_PSD(u) G_B,

where `G_A = D M^{-1} gradA` is the stacked two-component nodal velocity
gradient of the discrete variational derivative of `A_h`. The coefficient-space
bracket representation satisfies

    (A_h, B_h)_h = gradA^T G(u) gradB,

with `G(u)` returned by [`homogeneous_landau_2v_metric_matrix`](@ref). This is
the bracket that is discretized first; the semi-discrete EoM
`du/dt = G(u) gradF` is derived from it by duality.
"""
function homogeneous_landau_2v_bracket(model::HomogeneousLandau2VModel,
                                       u::AbstractVector,
                                       gradA::AbstractVector,
                                       gradB::AbstractVector)
    _check_homogeneous_landau_state(model, u)
    _check_homogeneous_landau_state(model, gradA, "gradA")
    _check_homogeneous_landau_state(model, gradB, "gradB")
    data = model.nodal.quadrature
    fvals = data.E * u
    L = assemble_landau_psd_matrix(model.bracket, fvals)
    GA = _homogeneous_coefficient_gradient_to_node_gradient(model, gradA)
    GB = _homogeneous_coefficient_gradient_to_node_gradient(model, gradB)
    return -0.5 * dot(GA, L * GB)
end

"""
    homogeneous_landau_2v_metric_apply(model, u, grad)

Apply the derived coefficient-space metric operator
`G(u) grad = -1/2 M^{-1} D^T L_PSD(u) D M^{-1} grad`, which is the matrix
representation of the discretized metric bracket on `grad`.
"""
function homogeneous_landau_2v_metric_apply(model::HomogeneousLandau2VModel,
                                            u::AbstractVector,
                                            grad::AbstractVector)
    _check_homogeneous_landau_state(model, u)
    _check_homogeneous_landau_state(model, grad, "gradient")
    data = model.nodal.quadrature
    fvals = data.E * u
    L = assemble_landau_psd_matrix(model.bracket, fvals)
    return _homogeneous_apply_with_L(model, L, grad)
end

"""
    homogeneous_landau_2v_metric_matrix(model, u)

Assemble the dense coefficient-space representation `G(u)` of the discretized
metric bracket,

    (A_h, B_h)_h = gradA^T G(u) gradB,
    G(u) = -1/2 M^{-1} D^T L_PSD(u) D M^{-1}.

Intended for small prototype diagnostics and structure reports, not for
large-scale production use.
"""
function homogeneous_landau_2v_metric_matrix(model::HomogeneousLandau2VModel,
                                             u::AbstractVector)
    _check_homogeneous_landau_state(model, u)
    space = model.space
    data = model.nodal.quadrature
    N = ndofs_total(space)
    T = promote_type(eltype(u), _product_scalar_type(space))
    fvals = data.E * u
    L = assemble_landau_psd_matrix(model.bracket, fvals)
    Gmat = zeros(T, N, N)
    e = zeros(T, N)
    @inbounds for j in 1:N
        fill!(e, zero(T))
        e[j] = one(T)
        Gmat[:, j] .= _homogeneous_apply_with_L(model, L, e)
    end
    return Gmat
end

"""
    homogeneous_landau_2v_rhs!(rhs, model, u, t=0.0)

Evaluate the semi-discrete equation of motion derived from the discretized
metric bracket. Requiring

    dA_h/dt = ∇_u A^T du/dt = (A_h, F_h)_h = ∇_u A^T G(u) ∇_u F

for all coefficient-space gradients `∇_u A` gives the Euler--Lagrange form

    du/dt = G(u) ∇_u F,    F = H - S,

where `G(u)` is the bracket matrix returned by
[`homogeneous_landau_2v_metric_matrix`](@ref). The prototype is autonomous;
`t` is accepted for signature compatibility.
"""
function homogeneous_landau_2v_rhs!(rhs::AbstractVector,
                                    model::HomogeneousLandau2VModel,
                                    u::AbstractVector, t::Real=0.0)
    _check_homogeneous_landau_state(model, u)
    _check_homogeneous_landau_state(model, rhs, "rhs")
    data = model.nodal.quadrature
    gradF = functional_gradient(model.free_energy, model.space, u, data)
    du = homogeneous_landau_2v_metric_apply(model, u, gradF)
    copyto!(rhs, du)
    return rhs
end

"""
    homogeneous_landau_2v_rhs(model, u, t=0.0)

Allocating variant of [`homogeneous_landau_2v_rhs!`](@ref).
"""
function homogeneous_landau_2v_rhs(model::HomogeneousLandau2VModel,
                                   u::AbstractVector, t::Real=0.0)
    _check_homogeneous_landau_state(model, u)
    T = promote_type(eltype(u), _product_scalar_type(model.space))
    rhs = zeros(T, ndofs_total(model.space))
    return homogeneous_landau_2v_rhs!(rhs, model, u, t)
end

const HomogeneousLandau2VInvariants = NamedTuple{
    (:mass, :momentum1, :momentum2, :energy, :entropy, :free_energy),
    NTuple{6,Float64}}

"""
    homogeneous_landau_2v_invariants(model, u)

Evaluate the discrete mass, two momentum components, isotropic kinetic energy,
quadrature entropy, and generalized free energy `F = H - S` of the prototype.
"""
function homogeneous_landau_2v_invariants(model::HomogeneousLandau2VModel,
                                          u::AbstractVector)
    _check_homogeneous_landau_state(model, u)
    data = model.nodal.quadrature
    fvals = data.E * u
    T = promote_type(eltype(data.weights), eltype(data.xs), eltype(data.vs),
                     eltype(fvals), eltype(u))
    mass = zero(T)
    momentum1 = zero(T)
    momentum2 = zero(T)
    @inbounds for q in eachindex(data.weights)
        wf = convert(T, data.weights[q]) * convert(T, fvals[q])
        mass += wf
        momentum1 += wf * convert(T, data.xs[q])
        momentum2 += wf * convert(T, data.vs[q])
    end
    energy = functional_value(model.energy, model.space, u, data)
    entropy = functional_value(model.entropy, model.space, u, data)
    free_energy = energy - entropy
    return HomogeneousLandau2VInvariants(
        (Float64(mass), Float64(momentum1), Float64(momentum2),
         Float64(energy), Float64(entropy), Float64(free_energy)))
end

"""
    homogeneous_landau_2v_entropy_production(model, u)

Return `∂_t S = ∇_u Sᵀ G(u) ∇_u F` for the pure metric bracket flow.
"""
function homogeneous_landau_2v_entropy_production(model::HomogeneousLandau2VModel,
                                                  u::AbstractVector)
    _check_homogeneous_landau_state(model, u)
    data = model.nodal.quadrature
    gradS = functional_gradient(model.entropy, model.space, u, data)
    rhs = homogeneous_landau_2v_rhs(model, u)
    return dot(gradS, rhs)
end

"""
    homogeneous_landau_2v_rk4_step(model, u, dt)

One private fixed-step classical RK4 step of the pure metric bracket RHS.
This is a prototype/diagnostic time stepper, not a structure-preserving
production integrator. The returned state is checked against the entropy
family's admissible domain.
"""
function homogeneous_landau_2v_rk4_step(model::HomogeneousLandau2VModel,
                                        u::AbstractVector, dt::Real)
    _check_homogeneous_landau_state(model, u)
    dtf = Float64(dt)
    (isfinite(dtf) && dtf > 0) ||
        throw(ArgumentError("prototype RK4 dt must be finite and positive, got $dt"))
    k1 = homogeneous_landau_2v_rhs(model, u)
    k2 = homogeneous_landau_2v_rhs(model, u .+ (dtf / 2) .* k1)
    k3 = homogeneous_landau_2v_rhs(model, u .+ (dtf / 2) .* k2)
    k4 = homogeneous_landau_2v_rhs(model, u .+ dtf .* k3)
    unew = u .+ (dtf / 6) .* (k1 .+ 2 .* k2 .+ 2 .* k3 .+ k4)
    _check_homogeneous_landau_admissible(model, unew)
    return unew
end

struct HomogeneousLandau2VTrajectory{M<:HomogeneousLandau2VModel,T<:AbstractFloat}
    model::M
    times::Vector{Float64}
    states::Matrix{T}
    invariants::Vector{HomogeneousLandau2VInvariants}
    min_f::Vector{Float64}
    max_f::Vector{Float64}
    delta_t::Float64
end

"""
    evolve_homogeneous_landau_2v(model, u0; T=0.02, dt=1e-4)

Evolve the minimal homogeneous 2V prototype over `[0,T]` with the private
fixed-step RK4 stepper, using `nsteps = ceil(T/dt)` and actual step
`delta_t = T/nsteps` (for `T == 0`, no step is taken). Returns a trajectory
with stored states, times, discrete invariants, and nodal extrema.
"""
function evolve_homogeneous_landau_2v(model::HomogeneousLandau2VModel,
                                      u0::AbstractVector;
                                      T::Real=0.02, dt::Real=1e-4)
    _check_homogeneous_landau_state(model, u0)
    Tf = Float64(T)
    dtf = Float64(dt)
    (isfinite(Tf) && Tf >= 0) ||
        throw(ArgumentError("prototype horizon T must be finite and nonnegative, got $T"))
    (isfinite(dtf) && dtf > 0) ||
        throw(ArgumentError("prototype dt must be finite and positive, got $dt"))
    _check_homogeneous_landau_admissible(model, u0)

    N = ndofs_total(model.space)
    Tstate = promote_type(eltype(u0), _product_scalar_type(model.space))
    u = Vector{Tstate}(u0)
    if Tf == 0.0
        nsteps = 0
        h = 0.0
    else
        target = Tf / dtf
        nsteps = max(1, ceil(Int, target - 1e-12 * max(1.0, target)))
        h = Tf / nsteps
    end
    ntimes = nsteps + 1
    times = zeros(Float64, ntimes)
    times[end] = Tf
    states = Matrix{Tstate}(undef, N, ntimes)
    states[:, 1] .= u
    invariants = Vector{HomogeneousLandau2VInvariants}(undef, ntimes)
    invariants[1] = homogeneous_landau_2v_invariants(model, u)
    data = model.nodal.quadrature
    fvals = data.E * u
    min_f = Vector{Float64}(undef, ntimes)
    max_f = Vector{Float64}(undef, ntimes)
    min_f[1] = minimum(fvals)
    max_f[1] = maximum(fvals)

    for n in 1:nsteps
        u = homogeneous_landau_2v_rk4_step(model, u, h)
        if n < nsteps
            times[n + 1] = n * h
        end
        states[:, n + 1] .= u
        invariants[n + 1] = homogeneous_landau_2v_invariants(model, u)
        fvals = data.E * u
        min_f[n + 1] = minimum(fvals)
        max_f[n + 1] = maximum(fvals)
    end
    return HomogeneousLandau2VTrajectory(model, times, states, invariants,
                                         min_f, max_f, h)
end

"""
    homogeneous_landau_2v_assumptions(model; T=0.0, dt=0.0)

Return the explicit model, discretization, boundary, and prototype-stepper
assumptions recorded by the homogeneous 2V report.
"""
function homogeneous_landau_2v_assumptions(model::HomogeneousLandau2VModel;
                                           T::Real=0.0, dt::Real=0.0)
    space = model.space
    mesh = space.mesh
    px, pv = cell_degrees(space)
    nq1 = length(space.quadrature.nodes1)
    nq2 = length(space.quadrature.nodes2)
    v1lo, v1hi = extrema(vertices(xmesh(mesh)))
    v2lo, v2hi = extrema(vertices(vmesh(mesh)))
    return String[
        "spatially homogeneous two-velocity (2V) collision prototype on two-axis ProductDGSpace",
        "both product axes interpreted as velocity components (v1,v2); no spatial x dependence",
        "finite velocity box v1=[$v1lo,$v1hi], v2=[$v2lo,$v2hi]; nonperiodic connectivity",
        "boundary lifting at the finite velocity-box faces is omitted; physical velocity-space boundary physics is open",
        "product mesh cells (Nv1,Nv2)=($(ncells_x(mesh)),$(ncells_v(mesh)))",
        "Legendre degrees (p1,p2)=($px,$pv)",
        "Gauss-Legendre quadrature orders (nq1,nq2)=($nq1,$nq2)",
        "entropy family $(entropy_family_name(model.entropy.family))",
        "isotropic kinetic-energy mass=$(model.energy.mass)",
        "Landau kernel dim=$(model.bracket.kernel.dim), eps=$(model.bracket.kernel.eps), kappa=$(model.bracket.kappa)",
        "nodal quadrature metric bracket with same-node pairs omitted and symmetric PSD L_PSD",
        "pure metric bracket flow du/dt = G(u) gradF with F=H-S; no Vlasov advection or Maxwell coupling",
        "explicit fixed-step RK4 diagnostic prototype only; not a production or structure-preserving time integrator",
        "time horizon T=$T, actual step dt=$dt",
    ]
end

"""
    homogeneous_landau_2v_report(trajectory; invariant_atol=1e-9,
                                 metric_atol=1e-9, entropy_atol=1e-12,
                                 evolution_atol=1e-12)

Build a `StructureReport` of numerical verdicts for a stored homogeneous 2V
prototype trajectory: symmetry and negative semidefiniteness of the
coefficient-space metric bracket matrix, its mass/momentum/energy nullspace,
consistency of the derived semi-discrete EoM with the discretized metric
bracket, invariant drifts, entropy nondecrease, free-energy nonincrease,
admissible entropy-domain positivity, and strict entropy increase over the run.
"""
function homogeneous_landau_2v_report(trajectory::HomogeneousLandau2VTrajectory;
                                      invariant_atol::Real=1e-9,
                                      metric_atol::Real=1e-9,
                                      entropy_atol::Real=1e-12,
                                      evolution_atol::Real=1e-12)
    model = trajectory.model
    ntimes = length(trajectory.times)
    ntimes >= 1 ||
        throw(ArgumentError("trajectory must contain at least one time state"))
    size(trajectory.states, 2) == ntimes ||
        throw(ArgumentError("trajectory state/time length mismatch"))
    length(trajectory.invariants) == ntimes ||
        throw(ArgumentError("trajectory invariant/time length mismatch"))

    T = trajectory.times[end]
    dt = trajectory.delta_t
    assumptions = homogeneous_landau_2v_assumptions(model; T=T, dt=dt)
    push!(assumptions,
          "report tolerances invariant_atol=$(Float64(invariant_atol)), metric_atol=$(Float64(metric_atol)), entropy_atol=$(Float64(entropy_atol)), evolution_atol=$(Float64(evolution_atol))")

    report = StructureReport("MetriplecticDG homogeneous 2V Landau minimal prototype report")
    u0 = trajectory.states[:, 1]
    data = model.nodal.quadrature
    space = model.space

    Gmat = homogeneous_landau_2v_metric_matrix(model, u0)
    add_verdict!(report, report_symmetry(
        Gmat; claim="coefficient-space metric operator G(u0) is symmetric",
        atol=metric_atol, assumptions=assumptions))
    add_verdict!(report, report_psd(
        -Gmat; claim="coefficient-space metric operator G(u0) is negative semidefinite",
        atol=metric_atol, assumptions=assumptions))

    gM = transpose(data.E) * data.weights
    gP1 = transpose(data.E) * (data.weights .* data.xs)
    gP2 = transpose(data.E) * (data.weights .* data.vs)
    gH = functional_gradient(model.energy, space, u0, data)
    null_vectors = hcat(gM, gP1, gP2, gH)
    add_verdict!(report, report_nullspace(
        Gmat, null_vectors;
        claim="metric operator G(u0) annihilates mass, momentum, and energy gradients",
        atol=metric_atol, assumptions=assumptions))

    gS = functional_gradient(model.entropy, space, u0, data)
    gF = functional_gradient(model.free_energy, space, u0, data)
    eom0 = homogeneous_landau_2v_rhs(model, u0)
    bracket_SF = homogeneous_landau_2v_bracket(model, u0, gS, gF)
    eom_identity_error = abs(dot(gS, eom0) - bracket_SF)
    add_verdict!(report, numerical_verdict(
        "derived semi-discrete EoM reproduces the discretized metric bracket action",
        eom_identity_error, Float64(metric_atol);
        assumptions=assumptions,
        detail="|gradS' (du/dt) - (S,F)_h| = $eom_identity_error; (S,F)_h=$bracket_SF"))

    inv0 = trajectory.invariants[1]
    invariant_atol_f = Float64(invariant_atol)
    mass_drift = maximum(abs(inv.mass - inv0.mass) for inv in trajectory.invariants)
    p1_drift = maximum(abs(inv.momentum1 - inv0.momentum1) for inv in trajectory.invariants)
    p2_drift = maximum(abs(inv.momentum2 - inv0.momentum2) for inv in trajectory.invariants)
    energy_drift = maximum(abs(inv.energy - inv0.energy) for inv in trajectory.invariants)
    max_drift = max(mass_drift, p1_drift, p2_drift, energy_drift)
    add_verdict!(report, numerical_verdict(
        "discrete mass, momentum components, and energy are conserved along the RK4 trajectory",
        max_drift, invariant_atol_f;
        assumptions=assumptions,
        detail="maximum absolute drifts: mass=$mass_drift, momentum1=$p1_drift, momentum2=$p2_drift, energy=$energy_drift"))

    has_steps = ntimes > 1
    min_ds = has_steps ?
        minimum(trajectory.invariants[i].entropy -
                trajectory.invariants[i - 1].entropy for i in 2:ntimes) : 0.0
    add_verdict!(report, numerical_verdict(
        "discrete entropy is nondecreasing at every RK4 step",
        max(0.0, -min_ds), Float64(entropy_atol);
        assumptions=assumptions,
        detail="minimum one-step entropy increment = $min_ds"))

    max_df = has_steps ?
        maximum(trajectory.invariants[i].free_energy -
                trajectory.invariants[i - 1].free_energy for i in 2:ntimes) : 0.0
    add_verdict!(report, numerical_verdict(
        "generalized free energy F=H-S is nonincreasing at every RK4 step",
        max(0.0, max_df), Float64(evolution_atol);
        assumptions=assumptions,
        detail="maximum one-step free-energy increment = $max_df"))

    min_f = minimum(trajectory.min_f)
    max_f = maximum(trajectory.max_f)
    family = model.entropy.family
    domain_text = if family isa BoltzmannEntropy
        "f > 0"
    elseif family isa FermiDiracEntropy
        "0 < f < 1"
    else
        "finite f"
    end
    domain_violation = if family isa BoltzmannEntropy
        min_f > 0.0 ? 0.0 : Inf
    elseif family isa FermiDiracEntropy
        (min_f > 0.0 && max_f < 1.0) ? 0.0 : Inf
    else
        (isfinite(min_f) && isfinite(max_f)) ? 0.0 : Inf
    end
    add_verdict!(report, numerical_verdict(
        "nodal distribution remains in the entropy-family domain along the trajectory",
        domain_violation, 0.0;
        assumptions=assumptions,
        detail="observed nodal extrema min f=$min_f, max f=$max_f; required $domain_text"))

    dS = trajectory.invariants[end].entropy - inv0.entropy
    strict_violation = dS > Float64(entropy_atol) ? 0.0 : Inf
    add_verdict!(report, numerical_verdict(
        "prototype trajectory exhibits strict entropy dissipation",
        strict_violation, 0.0;
        assumptions=assumptions,
        detail="S_final - S_initial = $dS; measured field is 0 on success and Inf on failure; threshold $(Float64(entropy_atol))"))

    return report
end

"""
    run_homogeneous_landau_2v_prototype(model, u0; T=0.02, dt=1e-4,
                                        invariant_atol=1e-9,
                                        metric_atol=1e-9,
                                        entropy_atol=1e-12,
                                        evolution_atol=1e-12)

Run the minimal homogeneous 2V Landau metric-flow prototype and return
`(trajectory=..., report=...)`, where `report` is a `StructureReport`.
"""
function run_homogeneous_landau_2v_prototype(model::HomogeneousLandau2VModel,
                                             u0::AbstractVector;
                                             T::Real=0.02, dt::Real=1e-4,
                                             invariant_atol::Real=1e-9,
                                             metric_atol::Real=1e-9,
                                             entropy_atol::Real=1e-12,
                                             evolution_atol::Real=1e-12)
    trajectory = evolve_homogeneous_landau_2v(model, u0; T=T, dt=dt)
    report = homogeneous_landau_2v_report(
        trajectory; invariant_atol=invariant_atol, metric_atol=metric_atol,
        entropy_atol=entropy_atol, evolution_atol=evolution_atol)
    return (trajectory=trajectory, report=report)
end
