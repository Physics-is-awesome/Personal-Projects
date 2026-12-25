"""
Small-problem diagnostics for the spatially resolved 1D2V metriplectic model.

The RK4 path here is for short regression runs only. It is not a production or
structure-preserving time integrator, and the discrete Poisson Jacobi and
entropy-Casimir properties remain open.
"""

const Metriplectic1D2VInvariants = NamedTuple{
    (:mass, :momentum1, :momentum2, :energy, :entropy, :free_energy),
    NTuple{6,Float64}}

"""
    metriplectic_1d2v_test_initial_data(x, v1, v2)

Smooth positive test state used by the 1D2V diagnostic runner.
"""
metriplectic_1d2v_test_initial_data(x, v1, v2) =
    1.2 + 0.1 * cos(x) + 0.05 * cos(v1) + 0.04 * sin(v2)

function _check_1d2v_admissible(model::MetriplecticBracketModel1D2V,
                                u::AbstractVector)
    N = ndofs_total(model.space)
    length(u) == N ||
        throw(DimensionMismatch("state vector has length $(length(u)); expected $N"))
    fvals = model.poisson.nodal.quadrature.E * u
    for f in fvals
        entropy_density(model.entropy.family, f)
    end
    return extrema(fvals)
end

function _metriplectic_1d2v_invariants(
        model::MetriplecticBracketModel1D2V, u::AbstractVector)
    _check_1d2v_admissible(model, u)
    space = model.space
    data = model.poisson.nodal.quadrature
    fvals = data.E * u
    T = promote_type(eltype(fvals), eltype(data.weights), eltype(u))
    mass = zero(T)
    momentum1 = zero(T)
    momentum2 = zero(T)
    @inbounds for q in eachindex(data.weights)
        wf = convert(T, data.weights[q]) * convert(T, fvals[q])
        mass += wf
        momentum1 += wf * convert(T, data.v1s[q])
        momentum2 += wf * convert(T, data.v2s[q])
    end
    energy = functional_value(model.energy, space, u, data)
    entropy = functional_value(model.entropy, space, u, data)
    return Metriplectic1D2VInvariants(
        (Float64(mass), Float64(momentum1), Float64(momentum2),
         Float64(energy), Float64(entropy), Float64(energy - entropy)))
end

"""
    Metriplectic1D2VTrajectory

Stored states and quadrature diagnostics from a short fixed-step RK4 run of a
[`MetriplecticBracketModel1D2V`](@ref). This diagnostic trajectory does not
establish a fully discrete conservation or entropy theorem.
"""
struct Metriplectic1D2VTrajectory{M<:MetriplecticBracketModel1D2V,T<:AbstractFloat}
    model::M
    times::Vector{Float64}
    states::Matrix{T}
    invariants::Vector{Metriplectic1D2VInvariants}
    min_f::Vector{Float64}
    max_f::Vector{Float64}
    delta_t::Float64
end

"""
    metriplectic_1d2v_rk4_step(model, u, dt)

Take one fixed-step classical RK4 step, checking entropy-family admissibility
at every stage and at the returned state. Intended only for diagnostics.
"""
function metriplectic_1d2v_rk4_step(model::MetriplecticBracketModel1D2V,
                                    u::AbstractVector, dt::Real)
    _check_1d2v_admissible(model, u)
    h = Float64(dt)
    (isfinite(h) && h > 0) ||
        throw(ArgumentError("1D2V diagnostic RK4 dt must be finite and positive, got $dt"))
    k1 = metriplectic_rhs(model, u)
    u2 = u .+ (h / 2) .* k1
    _check_1d2v_admissible(model, u2)
    k2 = metriplectic_rhs(model, u2)
    u3 = u .+ (h / 2) .* k2
    _check_1d2v_admissible(model, u3)
    k3 = metriplectic_rhs(model, u3)
    u4 = u .+ h .* k3
    _check_1d2v_admissible(model, u4)
    k4 = metriplectic_rhs(model, u4)
    unew = u .+ (h / 6) .* (k1 .+ 2 .* k2 .+ 2 .* k3 .+ k4)
    _check_1d2v_admissible(model, unew)
    return unew
end

"""
    evolve_metriplectic_1d2v(model, u0; T=1e-6, dt=1e-7)

Evolve a small 1D2V problem on `[0,T]` using the private fixed-step RK4
diagnostic. The actual step is `T/ceil(T/dt)`. Every stage is checked against
the entropy family's admissible domain.
"""
function evolve_metriplectic_1d2v(model::MetriplecticBracketModel1D2V,
                                  u0::AbstractVector;
                                  T::Real=1e-6, dt::Real=1e-7)
    _check_1d2v_admissible(model, u0)
    Tf = Float64(T)
    dtf = Float64(dt)
    (isfinite(Tf) && Tf >= 0) ||
        throw(ArgumentError("1D2V diagnostic horizon T must be finite and nonnegative, got $T"))
    (isfinite(dtf) && dtf > 0) ||
        throw(ArgumentError("1D2V diagnostic dt must be finite and positive, got $dt"))
    N = ndofs_total(model.space)
    u = Vector{promote_type(eltype(u0), _product_scalar_type(model.space))}(u0)
    nsteps = Tf == 0 ? 0 : max(1, ceil(Int, Tf / dtf))
    h = nsteps == 0 ? 0.0 : Tf / nsteps
    ntimes = nsteps + 1
    times = collect(range(0.0, Tf; length=ntimes))
    states = Matrix{eltype(u)}(undef, N, ntimes)
    invariants = Vector{Metriplectic1D2VInvariants}(undef, ntimes)
    min_f = Vector{Float64}(undef, ntimes)
    max_f = Vector{Float64}(undef, ntimes)

    states[:, 1] .= u
    invariants[1] = _metriplectic_1d2v_invariants(model, u)
    min_f[1], max_f[1] = _check_1d2v_admissible(model, u)
    for n in 1:nsteps
        u = metriplectic_1d2v_rk4_step(model, u, h)
        states[:, n + 1] .= u
        invariants[n + 1] = _metriplectic_1d2v_invariants(model, u)
        min_f[n + 1], max_f[n + 1] = _check_1d2v_admissible(model, u)
    end
    return Metriplectic1D2VTrajectory(
        model, times, states, invariants, min_f, max_f, h)
end

function _maxabs_1d2v(A)
    return isempty(A) ? 0.0 : Float64(maximum(abs, A))
end

function _1d2v_invariant_gradient(data::ProductQuadratureData1D2V,
                                  values::AbstractVector)
    return Vector{Float64}(transpose(data.E) * (data.weights .* values))
end

"""
    metriplectic_1d2v_assumptions(model; T, dt)

Return the discretization, boundary, kernel, and diagnostic-stepper
assumptions recorded by [`metriplectic_1d2v_report`](@ref).
"""
function metriplectic_1d2v_assumptions(
        model::MetriplecticBracketModel1D2V; T::Real=0.0, dt::Real=0.0)
    space = model.space
    mesh = space.mesh
    px, pv1, pv2 = cell_degrees(space)
    q = space.quadrature
    return vcat(model_assumptions(model), String[
        "axis bounds x=$(extrema(vertices(xmesh(mesh)))), v1=$(extrema(vertices(v1mesh(mesh)))), v2=$(extrema(vertices(v2mesh(mesh))))",
        "Poisson uses periodic x, v1, and v2 wraps; metric uses nonperiodic finite-box v1/v2 connectivity and omits boundary lifting",
        "degrees (px,pv1,pv2)=($px,$pv1,$pv2), quadrature orders ($(length(q.nodes1)),$(length(q.nodes2)),$(length(q.nodes3)))",
        "diagnostic fixed-step classical RK4, final time T=$T, actual step dt=$dt; not a production or structure-preserving integrator",
        "discrete Poisson Jacobi identity and exact entropy Casimir are unproved",
    ])
end

"""
    metriplectic_1d2v_report(trajectory; structure_atol=1e-9,
                             invariant_atol=1e-8, entropy_atol=1e-12)

Return a `StructureReport` for a small 1D2V trajectory. It checks Poisson
skewness, local-in-x metric structure, the derived bracket/RHS identity,
semidiscrete invariants, short-run drift, and entropy-domain behavior. The
Poisson Jacobi and entropy-Casimir properties are explicitly reported as open.
"""
function metriplectic_1d2v_report(
        trajectory::Metriplectic1D2VTrajectory;
        structure_atol::Real=1e-9,
        invariant_atol::Real=1e-8,
        entropy_atol::Real=1e-12)
    model = trajectory.model
    space = model.space
    data = model.poisson.nodal.quadrature
    u = view(trajectory.states, :, 1)
    assumptions = metriplectic_1d2v_assumptions(
        model; T=trajectory.times[end], dt=trajectory.delta_t)
    report = StructureReport("MetriplecticDG spatial 1D2V report")

    J = poisson_operator_matrix(model.poisson, u)
    G = metric_operator_matrix(model.metric, u)
    add_verdict!(report, numerical_verdict(
        "1D2V Poisson operator J(u) is skew-symmetric",
        _maxabs_1d2v(J .+ transpose(J)), structure_atol;
        assumptions=assumptions, detail="maximum absolute entry of J + J^T"))
    add_verdict!(report, report_symmetry(
        G; claim="1D2V Landau metric operator G(u) is symmetric",
        atol=structure_atol, assumptions=assumptions))
    add_verdict!(report, report_psd(
        -G; claim="negative of the 1D2V metric operator is positive semidefinite",
        atol=structure_atol, assumptions=assumptions))

    # A local Landau block can connect velocity cells, but never distinct x cells.
    dof_x = Vector{Int}(undef, ndofs_total(space))
    for e in 1:ncells(space)
        ex = first(cell_indices(space.mesh, e))
        dof_x[global_dof_range(space, e)] .= ex
    end
    cross_x = 0.0
    for j in eachindex(dof_x), i in eachindex(dof_x)
        if dof_x[i] != dof_x[j]
            cross_x = max(cross_x, abs(Float64(G[i, j])))
        end
    end
    add_verdict!(report, numerical_verdict(
        "Landau metric has no coefficient coupling between distinct spatial cells",
        cross_x, structure_atol; assumptions=assumptions,
        detail="maximum absolute metric-matrix entry between different x cells"))

    fvals = data.E * u
    block_psd_violation = 0.0
    for b in eachindex(model.metric.blocks)
        rows = model.metric.block_rows[b]
        L = assemble_landau_psd_matrix(model.metric.blocks[b], fvals[rows])
        block_psd_violation = max(
            block_psd_violation,
            report_psd(L; claim="temporary block PSD check",
                       atol=structure_atol, assumptions=assumptions).measured)
    end
    add_verdict!(report, numerical_verdict(
        "each spatially local nodal Landau block is symmetric positive semidefinite",
        block_psd_violation, structure_atol; assumptions=assumptions,
        detail="maximum block symmetry/PSD violation"))

    const_state = to_global_vector(project_field(
        (x, v1, v2) -> one(eltype(u)), space))
    directional_constant_residual = 0.0
    for axis in (:x, :v1, :v2)
        D = dg_gradient_matrix(space, axis, model.metric.connectivity)
        directional_constant_residual = max(
            directional_constant_residual, _maxabs_1d2v(D * const_state))
    end
    add_verdict!(report, numerical_verdict(
        "configured directional DG gradients annihilate constants on all three axes",
        directional_constant_residual, structure_atol;
        assumptions=assumptions,
        detail="maximum residual over x, v1, and v2 gradients"))

    gradH = functional_gradient(model.energy, space, u, data)
    gradS = functional_gradient(model.entropy, space, u, data)
    gradF = gradH .- gradS
    gradM = _1d2v_invariant_gradient(data, ones(length(data.weights)))
    gradP1 = _1d2v_invariant_gradient(data, data.v1s)
    gradP2 = _1d2v_invariant_gradient(data, data.v2s)
    testA = sin.(1:ndofs_total(space))
    testB = cos.(1:ndofs_total(space))
    matrix_free_violation = _maxabs_1d2v(
        metric_apply(model.metric, u, testB) .- G * testB)
    bracket_matrix_violation = abs(
        metric_bracket_gradients(model.metric, u, testA, testB) -
        dot(testA, G * testB))
    add_verdict!(report, numerical_verdict(
        "matrix-free metric application agrees with its small dense matrix",
        matrix_free_violation, structure_atol; assumptions=assumptions,
        detail="maximum coefficient residual"))
    add_verdict!(report, numerical_verdict(
        "direct metric bracket agrees with the coefficient-space matrix",
        bracket_matrix_violation, structure_atol; assumptions=assumptions,
        detail="absolute bracket/matrix discrepancy"))

    rhs = metriplectic_rhs(model, u)
    eom_violation = 0.0
    for gradA in (gradM, gradP1, gradP2, gradH, gradS, testA)
        bracket_rate =
            poisson_bracket_gradients(model.poisson, u, gradA, gradF) +
            metric_bracket_gradients(model.metric, u, gradA, gradF)
        eom_violation = max(eom_violation,
                            abs(dot(gradA, rhs) - bracket_rate))
    end
    add_verdict!(report, numerical_verdict(
        "combined semi-discrete RHS satisfies the Poisson-plus-metric bracket identity",
        eom_violation, structure_atol; assumptions=assumptions,
        detail="maximum duality residual over mass, momenta, energy, entropy, and a test gradient"))

    rates = (mass=abs(dot(gradM, rhs)),
             momentum1=abs(dot(gradP1, rhs)),
             momentum2=abs(dot(gradP2, rhs)),
             energy=abs(dot(gradH, rhs)))
    for name in keys(rates)
        add_verdict!(report, numerical_verdict(
            "semi-discrete $name rate vanishes on the tested 1D2V state",
            getproperty(rates, name), invariant_atol; assumptions=assumptions,
            detail="absolute coefficient-gradient pairing with the RHS"))
    end

    metric_entropy_rate = dot(
        gradS, metric_apply(model.metric, u, gradF))
    metric_bracket_rate = metric_bracket_gradients(
        model.metric, u, gradS, gradF)
    add_verdict!(report, numerical_verdict(
        "metric entropy production agrees with the metric bracket and is nonnegative",
        max(abs(metric_entropy_rate - metric_bracket_rate),
            max(0.0, -metric_entropy_rate)),
        structure_atol; assumptions=assumptions,
        detail="metric-only entropy rate=$metric_entropy_rate, bracket=$metric_bracket_rate"))

    baseline = first(trajectory.invariants)
    for name in (:mass, :momentum1, :momentum2, :energy)
        drift = maximum(abs(getproperty(inv, name) -
                            getproperty(baseline, name))
                        for inv in trajectory.invariants)
        add_verdict!(report, numerical_verdict(
            "diagnostic trajectory $name drift stays within tolerance",
            drift, invariant_atol; assumptions=assumptions,
            detail="maximum absolute drift over $(length(trajectory.times)-1) steps"))
    end
    entropy_drop = maximum(
        (max(0.0, trajectory.invariants[i].entropy -
                  trajectory.invariants[i + 1].entropy)
         for i in 1:(length(trajectory.times) - 1)); init=0.0)
    free_energy_increase = maximum(
        (max(0.0, trajectory.invariants[i + 1].free_energy -
                  trajectory.invariants[i].free_energy)
         for i in 1:(length(trajectory.times) - 1)); init=0.0)
    add_verdict!(report, numerical_verdict(
        "entropy does not decrease over this short diagnostic trajectory",
        entropy_drop, entropy_atol; assumptions=assumptions,
        detail="largest stepwise entropy decrease; this is not a fully discrete theorem"))
    add_verdict!(report, numerical_verdict(
        "free energy does not increase over this short diagnostic trajectory",
        free_energy_increase, entropy_atol; assumptions=assumptions,
        detail="largest stepwise free-energy increase; this is not a fully discrete theorem"))

    domain_violation = if model.entropy.family isa BoltzmannEntropy
        max(0.0, -minimum(trajectory.min_f))
    elseif model.entropy.family isa FermiDiracEntropy
        max(0.0, -minimum(trajectory.min_f),
            maximum(trajectory.max_f) - 1.0)
    else
        all(isfinite, trajectory.min_f) && all(isfinite, trajectory.max_f) ?
            0.0 : Inf
    end
    add_verdict!(report, numerical_verdict(
        "all stored quadrature states remain in the entropy family's admissible domain",
        domain_violation, 0.0; assumptions=assumptions,
        detail="observed nodal range = [$(minimum(trajectory.min_f)), $(maximum(trajectory.max_f))]"))

    add_verdict!(report, Verdict(
        "discrete Poisson Jacobi identity is not established for the 1D2V DG bracket",
        :open; assumptions=assumptions,
        detail="skewness is checked, but no Jacobi proof is supplied"))
    add_verdict!(report, Verdict(
        "exact local-entropy Casimir property is not established for the 1D2V DG bracket",
        :open; assumptions=assumptions,
        detail="trajectory entropy behavior is a finite numerical observation only"))
    return report
end

"""
    run_metriplectic_1d2v_oracle(; kwargs...)

Build a small periodic 1D2V Poisson / finite-box Landau model, evolve the
documented smooth test state for a short diagnostic horizon, and return
`(model, trajectory, report)`. Dense matrix checks make this runner suitable
only for small regression problems.
"""
function run_metriplectic_1d2v_oracle(;
        Nx::Integer=2, Nv1::Integer=2, Nv2::Integer=2,
        px::Integer=2, pv1::Integer=2, pv2::Integer=2,
        nqx::Integer=px + 1, nqv1::Integer=pv1 + 1, nqv2::Integer=pv2 + 1,
        xbounds::Tuple{<:Real,<:Real}=(-pi, pi),
        v1bounds::Tuple{<:Real,<:Real}=(-2.0, 2.0),
        v2bounds::Tuple{<:Real,<:Real}=(-2.0, 2.0),
        eps::Real=0.1, kappa::Real=1.0, mass::Real=1.0,
        family::AbstractEntropyFamily=BoltzmannEntropy(),
        T::Real=3e-7, dt::Real=1e-7,
        structure_atol::Real=1e-9, invariant_atol::Real=1e-8,
        entropy_atol::Real=1e-12)
    mesh = uniform_product_mesh_1d2v(
        xbounds[1], xbounds[2], Nx,
        v1bounds[1], v1bounds[2], Nv1,
        v2bounds[1], v2bounds[2], Nv2)
    space = ProductDGSpace1D2V(px, pv1, pv2, nqx, nqv1, nqv2, mesh)
    poisson_bc = ProductBoundaryConditions1D2V(
        xperiodic=true, v1periodic=true, v2periodic=true)
    metric_bc = ProductBoundaryConditions1D2V(xperiodic=true)
    poisson = PoissonStructure1D2V(space, poisson_bc)
    connectivity = build_connectivity(mesh, metric_bc)
    metric = LandauMetricStructure1D2V(
        space, connectivity, family; kappa=kappa, eps=eps)
    model = MetriplecticBracketModel1D2V(
        space, poisson, metric, EntropyFunctional(family); mass=mass)
    u0 = to_global_vector(project_field(metriplectic_1d2v_test_initial_data, space))
    trajectory = evolve_metriplectic_1d2v(model, u0; T=T, dt=dt)
    report = metriplectic_1d2v_report(
        trajectory; structure_atol=structure_atol,
        invariant_atol=invariant_atol, entropy_atol=entropy_atol)
    return (model=model, trajectory=trajectory, report=report)
end
