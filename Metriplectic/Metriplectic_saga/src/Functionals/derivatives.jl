"""
Product phase-space quadrature data and discrete functional derivatives.

A discrete functional `F(u)` on a [`ProductDGSpace`](@ref) is represented by
its value, its coefficient-space gradient `∇_u F`, and its variational
derivative coefficients

    δ_h F = M^{-1} ∇_u F,

which represent the `L^2`-dual density of `δF/δf` in the product DG basis.
"""

"""
    ProductQuadratureData

Global phase-space quadrature data for a [`ProductDGSpace`](@ref).

# Fields
- `E::Matrix`: map from global coefficient vector to nodal values at every
  phase-space quadrature node (`Nq × N`)
- `weights::Vector`: physical quadrature weights including `J_x J_v`
- `xs`, `vs`: physical coordinates of each quadrature node
- `node_cell::Vector{Int}`: phase-space cell index containing each node
"""
struct ProductQuadratureData{T<:AbstractFloat}
    E::Matrix{T}
    weights::Vector{T}
    xs::Vector{T}
    vs::Vector{T}
    node_cell::Vector{Int}
end

"""
    product_quadrature_data(space::ProductDGSpace)

Assemble the global product quadrature evaluation map and physical node data.
"""
function product_quadrature_data(space::ProductDGSpace)
    basis = space.basis
    rule = space.quadrature
    mesh = space.mesh
    Np = ndofs_per_cell(space)
    Ne = ncells(space)
    N = Np * Ne
    nqloc = length(rule.weights)
    Nq = Ne * nqloc
    T = _product_scalar_type(space)

    V = tensor_vandermonde(basis, rule)
    E = zeros(T, Nq, N)
    weights = zeros(T, Nq)
    xs = zeros(T, Nq)
    vs = zeros(T, Nq)
    node_cell = zeros(Int, Nq)

    @inbounds for e in 1:Ne
        el = phase_element(space, e)
        Jx = convert(T, jacobian_x(el))
        Jv = convert(T, jacobian_v(el))
        row_off = (e - 1) * nqloc
        col_off = (e - 1) * Np
        for qloc in 1:nqloc
            row = row_off + qloc
            for m in 1:Np
                E[row, col_off + m] = convert(T, V[qloc, m])
            end
            ξ, η = rule.points[qloc]
            xq, vq = product_reference_to_physical(el, ξ, η)
            xs[row] = convert(T, xq)
            vs[row] = convert(T, vq)
            weights[row] = convert(T, rule.weights[qloc]) * Jx * Jv
            node_cell[row] = e
        end
    end
    return ProductQuadratureData{T}(E, weights, xs, vs, node_cell)
end

"""
    ProductNodalData

Global quadrature data together with the nodal maps for the product DG
discrete directional derivatives `D_x` and `D_v` (including face lifting).

# Fields
- `quadrature::ProductQuadratureData`
- `Dx_nodal::Matrix`: maps coefficients to `∂_x` nodal values (`Nq × N`)
- `Dv_nodal::Matrix`: maps coefficients to `∂_v` nodal values (`Nq × N`)
"""
struct ProductNodalData{T<:AbstractFloat}
    quadrature::ProductQuadratureData{T}
    Dx_nodal::Matrix{T}
    Dv_nodal::Matrix{T}
end

"""
    product_nodal_data(space::ProductDGSpace, conn::ProductConnectivity)

Assemble the product quadrature data and the nodal directional discrete
gradient maps for `space` using the provided face connectivity.
"""
function product_nodal_data(space::ProductDGSpace, conn::ProductConnectivity)
    qdata = product_quadrature_data(space)
    T = eltype(qdata.weights)
    Dx = dg_gradient_matrix(space, :x, conn)
    Dv = dg_gradient_matrix(space, :v, conn)
    Dx_nodal = Matrix{T}(qdata.E * Dx)
    Dv_nodal = Matrix{T}(qdata.E * Dv)
    return ProductNodalData{T}(qdata, Dx_nodal, Dv_nodal)
end

function _check_functional_state(space::ProductDGSpace, u::AbstractVector)
    N = ndofs_total(space)
    length(u) == N ||
        throw(DimensionMismatch("state vector has length $(length(u)); expected $N"))
    return nothing
end

# ---------------------------------------------------------------------------
# Entropy functional
# ---------------------------------------------------------------------------

"""
    functional_value(F::AbstractDiscreteFunctional, space, u[, data])

Evaluate the quadrature discrete functional `F(u)`.
"""
function functional_value(F::EntropyFunctional, space::ProductDGSpace,
                          u::AbstractVector, data::ProductQuadratureData)
    _check_functional_state(space, u)
    fvals = data.E * u
    length(fvals) == length(data.weights) ||
        throw(DimensionMismatch("quadrature data does not match space"))
    T = promote_type(eltype(fvals), eltype(data.weights))
    s = zero(T)
    @inbounds for q in eachindex(data.weights)
        s += convert(T, data.weights[q]) *
             convert(T, entropy_density(F.family, convert(T, fvals[q])))
    end
    return s
end

"""
    functional_gradient(F::AbstractDiscreteFunctional, space, u[, data])

Return the coefficient-space gradient vector `∇_u F`.

For [`EntropyFunctional`](@ref), this is the exact gradient of the quadrature
functional: `(Eᵀ (w .* s'(f_nodes)))`.
"""
function functional_gradient(F::EntropyFunctional, space::ProductDGSpace,
                             u::AbstractVector, data::ProductQuadratureData)
    _check_functional_state(space, u)
    fvals = data.E * u
    T = promote_type(eltype(fvals), eltype(data.weights), eltype(data.E))
    sp = Vector{T}(undef, length(fvals))
    @inbounds for q in eachindex(sp)
        sp[q] = convert(T, entropy_prime(F.family, convert(T, fvals[q])))
    end
    weighted = Vector{T}(undef, length(sp))
    @inbounds for q in eachindex(weighted)
        weighted[q] = convert(T, data.weights[q]) * sp[q]
    end
    g = transpose(data.E) * weighted
    return Vector{T}(g)
end

"""
    functional_variational_derivative(F, space, u[, data])

Return the variational-derivative coefficients `δ_h F = M^{-1} ∇_u F`.
"""
function functional_variational_derivative(F::AbstractDiscreteFunctional,
                                           space::ProductDGSpace,
                                           u::AbstractVector,
                                           data::ProductQuadratureData)
    g = functional_gradient(F, space, u, data)
    return global_mass_solve(space, g)
end

function functional_value(F::AbstractDiscreteFunctional, space::ProductDGSpace,
                          u::AbstractVector)
    return functional_value(F, space, u, product_quadrature_data(space))
end

function functional_gradient(F::AbstractDiscreteFunctional, space::ProductDGSpace,
                             u::AbstractVector)
    return functional_gradient(F, space, u, product_quadrature_data(space))
end

function functional_variational_derivative(F::AbstractDiscreteFunctional,
                                           space::ProductDGSpace,
                                           u::AbstractVector)
    return functional_variational_derivative(F, space, u,
                                             product_quadrature_data(space))
end

# ---------------------------------------------------------------------------
# Kinetic energy and generalized free energy
# ---------------------------------------------------------------------------

function _energy_coefficient_gradient(F::KineticEnergyFunctional,
                                      data::ProductQuadratureData)
    T = promote_type(eltype(data.weights), eltype(data.vs))
    weighted = Vector{T}(undef, length(data.weights))
    halfmass = convert(T, F.mass / 2)
    @inbounds for q in eachindex(weighted)
        v = convert(T, data.vs[q])
        weighted[q] = halfmass * convert(T, data.weights[q]) * v * v
    end
    g = transpose(data.E) * weighted
    return Vector{T}(g)
end

function functional_value(F::KineticEnergyFunctional, space::ProductDGSpace,
                          u::AbstractVector, data::ProductQuadratureData)
    _check_functional_state(space, u)
    g = _energy_coefficient_gradient(F, data)
    T = promote_type(eltype(g), eltype(u))
    s = zero(T)
    @inbounds for i in eachindex(g)
        s += convert(T, g[i]) * convert(T, u[i])
    end
    return s
end

function functional_gradient(F::KineticEnergyFunctional, space::ProductDGSpace,
                             u::AbstractVector, data::ProductQuadratureData)
    _check_functional_state(space, u)
    return _energy_coefficient_gradient(F, data)
end

function functional_variational_derivative(F::KineticEnergyFunctional,
                                           space::ProductDGSpace,
                                           u::AbstractVector,
                                           data::ProductQuadratureData)
    g = functional_gradient(F, space, u, data)
    return global_mass_solve(space, g)
end

function _isotropic_energy_coefficient_gradient(F::IsotropicKineticEnergyFunctional,
                                                data::ProductQuadratureData)
    T = promote_type(eltype(data.weights), eltype(data.xs), eltype(data.vs))
    weighted = Vector{T}(undef, length(data.weights))
    halfmass = convert(T, F.mass / 2)
    @inbounds for q in eachindex(weighted)
        v1 = convert(T, data.xs[q])
        v2 = convert(T, data.vs[q])
        weighted[q] = halfmass * convert(T, data.weights[q]) * (v1 * v1 + v2 * v2)
    end
    g = transpose(data.E) * weighted
    return Vector{T}(g)
end

function functional_value(F::IsotropicKineticEnergyFunctional,
                          space::ProductDGSpace, u::AbstractVector,
                          data::ProductQuadratureData)
    _check_functional_state(space, u)
    g = _isotropic_energy_coefficient_gradient(F, data)
    T = promote_type(eltype(g), eltype(u))
    s = zero(T)
    @inbounds for i in eachindex(g)
        s += convert(T, g[i]) * convert(T, u[i])
    end
    return s
end

function functional_gradient(F::IsotropicKineticEnergyFunctional,
                             space::ProductDGSpace, u::AbstractVector,
                             data::ProductQuadratureData)
    _check_functional_state(space, u)
    return _isotropic_energy_coefficient_gradient(F, data)
end

function functional_variational_derivative(F::IsotropicKineticEnergyFunctional,
                                           space::ProductDGSpace,
                                           u::AbstractVector,
                                           data::ProductQuadratureData)
    g = functional_gradient(F, space, u, data)
    return global_mass_solve(space, g)
end

function functional_value(F::FreeEnergyFunctional, space::ProductDGSpace,
                          u::AbstractVector, data::ProductQuadratureData)
    _check_functional_state(space, u)
    return functional_value(F.energy, space, u, data) -
           functional_value(F.entropy, space, u, data)
end

function functional_gradient(F::FreeEnergyFunctional, space::ProductDGSpace,
                             u::AbstractVector, data::ProductQuadratureData)
    _check_functional_state(space, u)
    ge = functional_gradient(F.energy, space, u, data)
    gs = functional_gradient(F.entropy, space, u, data)
    T = promote_type(eltype(ge), eltype(gs))
    return Vector{T}(ge .- gs)
end

function functional_variational_derivative(F::FreeEnergyFunctional,
                                           space::ProductDGSpace,
                                           u::AbstractVector,
                                           data::ProductQuadratureData)
    ge = functional_variational_derivative(F.energy, space, u, data)
    gs = functional_variational_derivative(F.entropy, space, u, data)
    T = promote_type(eltype(ge), eltype(gs))
    return Vector{T}(ge .- gs)
end
