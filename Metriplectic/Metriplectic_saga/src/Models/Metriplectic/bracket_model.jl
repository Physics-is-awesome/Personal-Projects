"""
    MetriplecticBracketModel(space, poisson, metric, entropy; mass=1.0)

Bracket-first semidiscrete 1D1V model evolving from

    du/dt = J(u) ∇_u F + G(u) ∇_u F,    F = H - S,

where `J` comes from a [`PoissonStructure1D1V`](@ref), `G` from a
[`LandauMetricStructure`](@ref), `H` is [`KineticEnergyFunctional`](@ref), and
`S` is [`EntropyFunctional`](@ref). The metric mobility entropy family must
match the entropy functional family.

This structure does not own a production time integrator. On the 1D1V mesh
with a physical Landau kernel, `G` vanishes identically because `U_eps = 0` in
one velocity dimension; the model still exposes the full bracket combination
and evaluates `J ∇F + G ∇F` explicitly.
"""
struct MetriplecticBracketModel{S<:ProductDGSpace,P<:PoissonStructure1D1V,M<:LandauMetricStructure,E<:KineticEnergyFunctional,F<:EntropyFunctional,FE<:FreeEnergyFunctional}
    space::S
    poisson::P
    metric::M
    energy::E
    entropy::F
    free_energy::FE
end

function MetriplecticBracketModel(space::ProductDGSpace,
                                  poisson::PoissonStructure1D1V,
                                  metric::LandauMetricStructure,
                                  entropy::EntropyFunctional;
                                  mass::Real=1.0)
    poisson.space === space ||
        throw(ArgumentError("Poisson structure was built for a different product space"))
    metric.space === space ||
        throw(ArgumentError("metric structure was built for a different product space"))
    typeof(metric.family) === typeof(entropy.family) ||
        throw(ArgumentError("metric mobility entropy family $(entropy_family_name(metric.family)) does not match entropy functional family $(entropy_family_name(entropy.family))"))
    energy = KineticEnergyFunctional(mass)
    free = FreeEnergyFunctional(energy, entropy)
    return MetriplecticBracketModel{typeof(space),typeof(poisson),typeof(metric),
                                    typeof(energy),typeof(entropy),typeof(free)}(
        space, poisson, metric, energy, entropy, free)
end

function MetriplecticBracketModel(space::ProductDGSpace,
                                  poisson::PoissonStructure1D1V,
                                  metric::LandauMetricStructure,
                                  family::AbstractEntropyFamily;
                                  mass::Real=1.0)
    return MetriplecticBracketModel(space, poisson, metric,
                                    EntropyFunctional(family); mass=mass)
end

function model_assumptions(model::MetriplecticBracketModel)
    space = model.space
    px, pv = cell_degrees(space)
    nqx = length(space.quadrature.nodes1)
    nqv = length(space.quadrature.nodes2)
    return String[
        "1D1V tensor-product Legendre DG",
        "polynomial degrees (px,pv)=($px,$pv)",
        "quadrature orders (nqx,nqv)=($nqx,$nqv)",
        "mesh cells (Nx,Nv)=($(ncells_x(space.mesh)),$(ncells_v(space.mesh)))",
        "periodic x and v boundaries; nonperiodic/reflecting boundary physics open",
        "entropy family $(entropy_family_name(model.entropy.family))",
        "kinetic-energy mass=$(model.energy.mass)",
        "Landau kernel dim=$(model.metric.kernel.dim), eps=$(model.metric.kernel.eps), kappa=$(model.metric.kappa)",
        "velocity dimension d=1: physical Landau tensor U_eps vanishes identically, so G(u)=0",
        "bracket RHS du/dt = J(u) gradF + G(u) gradF with F=H-S",
        "discrete Poisson Jacobi identity not established analytically",
    ]
end

function _check_bracket_model_state(model::MetriplecticBracketModel,
                                    u::AbstractVector)
    N = ndofs_total(model.space)
    length(u) == N ||
        throw(DimensionMismatch("state vector has length $(length(u)); expected $N"))
    return nothing
end

"""
    free_energy_functional(model::MetriplecticBracketModel)

Return the model's generalized free-energy functional `F = H - S`.
"""
free_energy_functional(model::MetriplecticBracketModel) = model.free_energy

"""
    metriplectic_rhs!(rhs, model::MetriplecticBracketModel, u, t=0.0)

Assemble the bracket-generated semidiscrete right-hand side

    rhs = J(u) ∇_u F + G(u) ∇_u F,    F = H - S.

The model is autonomous; `t` is accepted for signature compatibility and does
not enter the bracket.
"""
function metriplectic_rhs!(rhs::AbstractVector,
                           model::MetriplecticBracketModel,
                           u::AbstractVector, t::Real=0.0)
    _check_bracket_model_state(model, u)
    N = ndofs_total(model.space)
    length(rhs) == N ||
        throw(DimensionMismatch("rhs has length $(length(rhs)); expected $N"))
    space = model.space
    data = model.poisson.nodal.quadrature
    gradH = functional_gradient(model.energy, space, u, data)
    gradS = functional_gradient(model.entropy, space, u, data)
    T = promote_type(eltype(gradH), eltype(gradS))
    gradF = Vector{T}(undef, N)
    @inbounds for i in 1:N
        gradF[i] = convert(T, gradH[i]) - convert(T, gradS[i])
    end
    poisson_part = poisson_apply(model.poisson, u, gradF)
    metric_part = metric_apply(model.metric, u, gradF)
    @inbounds for i in 1:N
        rhs[i] = poisson_part[i] + metric_part[i]
    end
    return rhs
end

"""
    metriplectic_rhs(model::MetriplecticBracketModel, u, t=0.0)

Allocating variant of [`metriplectic_rhs!`](@ref).
"""
function metriplectic_rhs(model::MetriplecticBracketModel,
                          u::AbstractVector, t::Real=0.0)
    _check_bracket_model_state(model, u)
    T = promote_type(eltype(u), _product_scalar_type(model.space))
    rhs = zeros(T, ndofs_total(model.space))
    return metriplectic_rhs!(rhs, model, u, t)
end

"""
    metriplectic_operator_matrix(model::MetriplecticBracketModel, u)

Return `J(u) + G(u)` in coefficient-gradient ordering.
"""
function metriplectic_operator_matrix(model::MetriplecticBracketModel,
                                      u::AbstractVector)
    _check_bracket_model_state(model, u)
    J = poisson_operator_matrix(model.poisson, u)
    G = metric_operator_matrix(model.metric, u)
    return J .+ G
end
