"""
    MetriplecticBracketModel1D2V(space, poisson, metric, entropy; mass=1.0)

Bracket-first 1D2V semidiscrete model evolving from

    du/dt = J(u) ∇_u F + G_2V(u) ∇_u F,    F = H - S,

where `J` comes from [`PoissonStructure1D2V`](@ref), `G_2V` from
[`LandauMetricStructure1D2V`](@ref), `H` is
[`IsotropicKineticEnergyFunctional`](@ref), and `S` is
[`EntropyFunctional`](@ref). The metric mobility entropy family must match the
entropy functional family. The model is the derived-EoM layer only; it owns no
production time integrator, Maxwell fields, or full Vlasov--Maxwell--Landau
coupling.
"""
struct MetriplecticBracketModel1D2V{
        S<:ProductDGSpace1D2V,
        P<:PoissonStructure1D2V,
        M<:LandauMetricStructure1D2V,
        E<:IsotropicKineticEnergyFunctional,
        EN<:EntropyFunctional,
        FE<:FreeEnergyFunctional}
    space::S
    poisson::P
    metric::M
    energy::E
    entropy::EN
    free_energy::FE
end

function MetriplecticBracketModel1D2V(space::ProductDGSpace1D2V,
                                      poisson::PoissonStructure1D2V,
                                      metric::LandauMetricStructure1D2V,
                                      entropy::EntropyFunctional;
                                      mass::Real=1.0)
    poisson.space === space ||
        throw(ArgumentError("Poisson structure was built for a different 1D2V product space"))
    metric.space === space ||
        throw(ArgumentError("metric structure was built for a different 1D2V product space"))
    typeof(metric.family) === typeof(entropy.family) ||
        throw(ArgumentError("metric mobility entropy family $(entropy_family_name(metric.family)) does not match entropy functional family $(entropy_family_name(entropy.family))"))
    energy = IsotropicKineticEnergyFunctional(mass)
    free = FreeEnergyFunctional(energy, entropy)
    return MetriplecticBracketModel1D2V{
        typeof(space),typeof(poisson),typeof(metric),
        typeof(energy),typeof(entropy),typeof(free)}(
        space, poisson, metric, energy, entropy, free)
end

function MetriplecticBracketModel1D2V(space::ProductDGSpace1D2V,
                                      poisson::PoissonStructure1D2V,
                                      metric::LandauMetricStructure1D2V,
                                      family::AbstractEntropyFamily;
                                      mass::Real=1.0)
    return MetriplecticBracketModel1D2V(space, poisson, metric,
                                        EntropyFunctional(family); mass=mass)
end

function model_assumptions(model::MetriplecticBracketModel1D2V)
    space = model.space
    px, pv1, pv2 = cell_degrees(space)
    nqx = length(space.quadrature.nodes1)
    nqv1 = length(space.quadrature.nodes2)
    nqv2 = length(space.quadrature.nodes3)
    return String[
        "1D2V tensor-product Legendre DG on (x,v1,v2)",
        "cell ordering x-fastest, then v1, then v2; local modes i-fastest, then j, then k",
        "polynomial degrees (px,pv1,pv2)=($px,$pv1,$pv2)",
        "quadrature orders (nqx,nqv1,nqv2)=($nqx,$nqv1,$nqv2)",
        "mesh cells (Nx,Nv1,Nv2)=($(ncells_x(space.mesh)),$(ncells_v1(space.mesh)),$(ncells_v2(space.mesh)))",
        "Poisson connectivity: periodic x, v1, v2; nonperiodic boundary faces are rejected",
        "metric connectivity: nonperiodic finite velocity box in v1,v2; spatial locality retained",
        "entropy family $(entropy_family_name(model.entropy.family))",
        "isotropic kinetic-energy mass=$(model.energy.mass)",
        "Landau kernel dim=$(model.metric.kernel.dim), eps=$(model.metric.kernel.eps), kappa=$(model.metric.kappa)",
        "collisions discretized by spatial-block-local two-velocity nodal Landau brackets",
        "bracket RHS du/dt = J(u) gradF + G_2V(u) gradF with F=H-S",
        "discrete Poisson Jacobi identity and exact Casimir preservation are open numerical questions",
    ]
end

function _check_bracket_model_state(model::MetriplecticBracketModel1D2V,
                                    u::AbstractVector)
    N = ndofs_total(model.space)
    length(u) == N ||
        throw(DimensionMismatch("state vector has length $(length(u)); expected $N"))
    return nothing
end

free_energy_functional(model::MetriplecticBracketModel1D2V) = model.free_energy

function metriplectic_rhs!(rhs::AbstractVector,
                           model::MetriplecticBracketModel1D2V,
                           u::AbstractVector, t::Real=0.0)
    _check_bracket_model_state(model, u)
    N = ndofs_total(model.space)
    length(rhs) == N ||
        throw(DimensionMismatch("rhs has length $(length(rhs)); expected $N"))
    space = model.space
    data = model.poisson.nodal.quadrature
    gradH = functional_gradient(model.energy, space, u, data)
    gradS = functional_gradient(model.entropy, space, u, data)
    T = promote_type(eltype(gradH), eltype(gradS), eltype(u))
    gradF = Vector{T}(undef, N)
    @inbounds for i in 1:N
        gradF[i] = convert(T, gradH[i]) - convert(T, gradS[i])
    end
    poisson_part = poisson_apply(model.poisson, u, gradF)
    metric_part = metric_apply(model.metric, u, gradF)
    @inbounds for i in 1:N
        rhs[i] = convert(eltype(rhs), poisson_part[i] + metric_part[i])
    end
    return rhs
end

function metriplectic_rhs(model::MetriplecticBracketModel1D2V,
                          u::AbstractVector, t::Real=0.0)
    _check_bracket_model_state(model, u)
    T = promote_type(eltype(u), _product_scalar_type(model.space))
    rhs = zeros(T, ndofs_total(model.space))
    return metriplectic_rhs!(rhs, model, u, t)
end

function metriplectic_operator_matrix(model::MetriplecticBracketModel1D2V,
                                      u::AbstractVector)
    _check_bracket_model_state(model, u)
    J = poisson_operator_matrix(model.poisson, u)
    G = metric_operator_matrix(model.metric, u)
    return J .+ G
end
