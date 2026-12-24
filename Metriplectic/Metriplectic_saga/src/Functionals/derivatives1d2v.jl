"""
One-dimensional-in-space, two-velocity-dimensional (1D2V) quadrature data and
discrete functional derivatives.

The global quadrature nodes are additionally grouped into spatial collision
blocks: one block per (spatial cell, local spatial quadrature point). Each
block contains all velocity quadrature nodes at that physical spatial
location, so a nodal Landau bracket applied block-by-block is local in `x`.
"""

"""
    ProductQuadratureData1D2V{T<:AbstractFloat}

Global phase-space quadrature data for [`ProductDGSpace1D2V`](@ref).

# Fields
- `E::Matrix{T}`: `Nq × N` map from global coefficients to nodal values
- `weights::Vector{T}`: full physical weights including `Jx Jv1 Jv2`
- `xs`, `v1s`, `v2s`: physical coordinates of each quadrature node
- `node_cell::Vector{Int}`: linear phase-space cell index of each node
- `node_local::Vector{Int}`: local quadrature index within that cell
- `block_rows::Vector{Vector{Int}}`: global node rows in each spatial block
- `block_weights::Vector{T}`: spatial quadrature weight `w_x J_x` of each block
- `velocity_weights::Vector{T}`: velocity-space weight `w_v1 w_v2 J_v1 J_v2`
  of each node, used as the nodal Landau weight within its spatial block
"""
struct ProductQuadratureData1D2V{T<:AbstractFloat}
    E::Matrix{T}
    weights::Vector{T}
    xs::Vector{T}
    v1s::Vector{T}
    v2s::Vector{T}
    node_cell::Vector{Int}
    node_local::Vector{Int}
    block_rows::Vector{Vector{Int}}
    block_weights::Vector{T}
    velocity_weights::Vector{T}
end

function product_quadrature_data(space::ProductDGSpace1D2V)
    basis = space.basis
    rule = space.quadrature
    mesh = space.mesh
    Np = ndofs_per_cell(space)
    Ne = ncells(space)
    N = Np * Ne
    nq1 = length(rule.nodes1)
    nq2 = length(rule.nodes2)
    nq3 = length(rule.nodes3)
    nqloc = nq1 * nq2 * nq3
    Nq = Ne * nqloc
    T = _product_scalar_type(space)

    V = tensor_vandermonde(basis, rule)
    E = zeros(T, Nq, N)
    weights = zeros(T, Nq)
    xs = zeros(T, Nq)
    v1s = zeros(T, Nq)
    v2s = zeros(T, Nq)
    node_cell = zeros(Int, Nq)
    node_local = zeros(Int, Nq)
    velocity_weights = zeros(T, Nq)

    Nx = ncells_x(mesh)
    blocks = [Int[] for _ in 1:(Nx * nq1)]
    block_weights = Vector{T}(undef, Nx * nq1)

    ex, ev1, ev2 = 0, 0, 0
    el = phase_element(space, 1)
    Jx = zero(T)
    Jv1 = zero(T)
    Jv2 = zero(T)

    @inbounds for e in 1:Ne
        ex, ev1, ev2 = cell_indices(mesh, e)
        el = phase_element(space, e)
        Jx = convert(T, jacobian_x(el))
        Jv1 = convert(T, jacobian_v1(el))
        Jv2 = convert(T, jacobian_v2(el))
        row_off = (e - 1) * nqloc
        col_off = (e - 1) * Np
        for qloc in 1:nqloc
            row = row_off + qloc
            for m in 1:Np
                E[row, col_off + m] = convert(T, V[qloc, m])
            end
            ξ, η, ζ = rule.points[qloc]
            xq, v1q, v2q = product_reference_to_physical(el, ξ, η, ζ)
            xs[row] = convert(T, xq)
            v1s[row] = convert(T, v1q)
            v2s[row] = convert(T, v2q)
            node_cell[row] = e
            node_local[row] = qloc

            qx = mod(qloc - 1, nq1) + 1
            t = fld(qloc - 1, nq1)
            qv1 = mod(t, nq2) + 1
            qv2 = fld(t, nq2) + 1
            b = ex + Nx * (qx - 1)
            wx = convert(T, rule.weights1[qx])
            wv1 = convert(T, rule.weights2[qv1])
            wv2 = convert(T, rule.weights3[qv2])
            omega = wx * Jx
            vweight = wv1 * Jv1 * wv2 * Jv2
            block_weights[b] = omega
            velocity_weights[row] = vweight
            weights[row] = omega * vweight
            push!(blocks[b], row)
        end
    end
    return ProductQuadratureData1D2V{T}(
        E, weights, xs, v1s, v2s, node_cell, node_local,
        blocks, block_weights, velocity_weights)
end

"""
    ProductNodalData1D2V

Global 1D2V quadrature data together with the nodal directional derivative
maps `Dx_nodal`, `Dv1_nodal`, and `Dv2_nodal`.
"""
struct ProductNodalData1D2V{T<:AbstractFloat}
    quadrature::ProductQuadratureData1D2V{T}
    Dx_nodal::Matrix{T}
    Dv1_nodal::Matrix{T}
    Dv2_nodal::Matrix{T}
end

function product_nodal_data(space::ProductDGSpace1D2V,
                            conn::ProductConnectivity1D2V)
    qdata = product_quadrature_data(space)
    T = eltype(qdata.weights)
    Dx = dg_gradient_matrix(space, :x, conn)
    Dv1 = dg_gradient_matrix(space, :v1, conn)
    Dv2 = dg_gradient_matrix(space, :v2, conn)
    return ProductNodalData1D2V{T}(
        qdata, Matrix{T}(qdata.E * Dx),
        Matrix{T}(qdata.E * Dv1), Matrix{T}(qdata.E * Dv2))
end

function _check_functional_state(space::ProductDGSpace1D2V, u::AbstractVector)
    N = ndofs_total(space)
    length(u) == N ||
        throw(DimensionMismatch("state vector has length $(length(u)); expected $N"))
    return nothing
end

# ---------------------------------------------------------------------------
# Entropy
# ---------------------------------------------------------------------------

function functional_value(F::EntropyFunctional, space::ProductDGSpace1D2V,
                          u::AbstractVector,
                          data::ProductQuadratureData1D2V)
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

function functional_gradient(F::EntropyFunctional, space::ProductDGSpace1D2V,
                             u::AbstractVector,
                             data::ProductQuadratureData1D2V)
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
    return Vector{T}(transpose(data.E) * weighted)
end

function functional_variational_derivative(F::AbstractDiscreteFunctional,
                                           space::ProductDGSpace1D2V,
                                           u::AbstractVector,
                                           data::ProductQuadratureData1D2V)
    g = functional_gradient(F, space, u, data)
    return global_mass_solve(space, g)
end

function functional_value(F::AbstractDiscreteFunctional,
                          space::ProductDGSpace1D2V, u::AbstractVector)
    return functional_value(F, space, u, product_quadrature_data(space))
end

function functional_gradient(F::AbstractDiscreteFunctional,
                             space::ProductDGSpace1D2V, u::AbstractVector)
    return functional_gradient(F, space, u, product_quadrature_data(space))
end

function functional_variational_derivative(F::AbstractDiscreteFunctional,
                                           space::ProductDGSpace1D2V,
                                           u::AbstractVector)
    return functional_variational_derivative(F, space, u,
                                             product_quadrature_data(space))
end

# ---------------------------------------------------------------------------
# Isotropic kinetic energy and free energy
# ---------------------------------------------------------------------------

function _isotropic_energy_coefficient_gradient(
        F::IsotropicKineticEnergyFunctional,
        data::ProductQuadratureData1D2V)
    T = promote_type(eltype(data.weights), eltype(data.v1s), eltype(data.v2s))
    weighted = Vector{T}(undef, length(data.weights))
    halfmass = convert(T, F.mass / 2)
    @inbounds for q in eachindex(weighted)
        v1 = convert(T, data.v1s[q])
        v2 = convert(T, data.v2s[q])
        weighted[q] = halfmass * convert(T, data.weights[q]) *
                      (v1 * v1 + v2 * v2)
    end
    g = transpose(data.E) * weighted
    return Vector{T}(g)
end

function functional_value(F::IsotropicKineticEnergyFunctional,
                          space::ProductDGSpace1D2V, u::AbstractVector,
                          data::ProductQuadratureData1D2V)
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
                             space::ProductDGSpace1D2V, u::AbstractVector,
                             data::ProductQuadratureData1D2V)
    _check_functional_state(space, u)
    return _isotropic_energy_coefficient_gradient(F, data)
end

function functional_variational_derivative(F::IsotropicKineticEnergyFunctional,
                                           space::ProductDGSpace1D2V,
                                           u::AbstractVector,
                                           data::ProductQuadratureData1D2V)
    g = functional_gradient(F, space, u, data)
    return global_mass_solve(space, g)
end

function functional_value(F::FreeEnergyFunctional,
                          space::ProductDGSpace1D2V, u::AbstractVector,
                          data::ProductQuadratureData1D2V)
    _check_functional_state(space, u)
    return functional_value(F.energy, space, u, data) -
           functional_value(F.entropy, space, u, data)
end

function functional_gradient(F::FreeEnergyFunctional,
                             space::ProductDGSpace1D2V, u::AbstractVector,
                             data::ProductQuadratureData1D2V)
    _check_functional_state(space, u)
    ge = functional_gradient(F.energy, space, u, data)
    gs = functional_gradient(F.entropy, space, u, data)
    T = promote_type(eltype(ge), eltype(gs))
    return Vector{T}(ge .- gs)
end

function functional_variational_derivative(F::FreeEnergyFunctional,
                                           space::ProductDGSpace1D2V,
                                           u::AbstractVector,
                                           data::ProductQuadratureData1D2V)
    ge = functional_variational_derivative(F.energy, space, u, data)
    gs = functional_variational_derivative(F.entropy, space, u, data)
    T = promote_type(eltype(ge), eltype(gs))
    return Vector{T}(ge .- gs)
end
