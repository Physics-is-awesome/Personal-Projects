"""
    landau_dimension(space::ProductDGSpace1D2V)

Return `2`: a 1D2V product space has two velocity coordinates `(v1,v2)`.
"""
landau_dimension(::ProductDGSpace1D2V) = 2

"""
    LandauMetricStructure1D2V(space, connectivity, family, kernel; kappa=1.0)

Physical Landau collision metric structure on a 1D2V product DG space, local in
physical space `x`.

Each spatial quadrature location `(spatial cell, local x quadrature point)`
defines one two-velocity nodal block. The existing two-velocity
[`NodalLandauBracket`](@ref) kernel is applied independently within each block
with spatial weight `ω_a = w_x J_x` and velocity weights
`w_p = w_v1 w_v2 J_v1 J_v2`, so velocity nodes at different spatial points are
never coupled. With stacked velocity gradients `G_A`, the discretized bracket is

    (A,B)_h = -1/2 ∑_a ω_a G_A^{(a)T} L_PSD^{(a)}(u) G_B^{(a)}
            = ∑_a ω_a landau_bracket_a(u),

and the derived coefficient-space metric operator is

    G_2V(u) grad = -1/2 M^{-1} D_v^T L_PSD^{1D2V}(u) D_v M^{-1} grad.

Periodic velocity wraps are rejected explicitly so the finite-velocity-box
prototype keeps the documented omitted boundary-lifting assumption. Spatial
periodicity is allowed; the metric is local in `x`.
"""
struct LandauMetricStructure1D2V{S<:ProductDGSpace1D2V,C,N,F<:AbstractEntropyFamily,
                                 K<:LandauKernel,B,T<:AbstractFloat} <: AbstractMetricStructure
    space::S
    connectivity::C
    nodal::N
    kernel::K
    family::F
    kappa::T
    blocks::Vector{B}
    block_weights::Vector{T}
    block_rows::Vector{Vector{Int}}
end

function LandauMetricStructure1D2V(space::ProductDGSpace1D2V,
                                   connectivity::ProductConnectivity1D2V,
                                   family::AbstractEntropyFamily,
                                   kernel::LandauKernel; kappa::Real=1.0)
    kernel.dim == 2 ||
        throw(ArgumentError("LandauMetricStructure1D2V requires LandauKernel dimension 2; got $(kernel.dim)"))
    landau_dimension(space) == 2 ||
        throw(ArgumentError("LandauMetricStructure1D2V requires a two-velocity 1D2V space"))
    isempty(connectivity.v1periodic) && isempty(connectivity.v2periodic) ||
        throw(ArgumentError("LandauMetricStructure1D2V requires nonperiodic v1 and v2 finite-box connectivity; periodic velocity wraps are not supported by this prototype"))

    T = _product_scalar_type(space)
    k = convert(T, kappa)
    (isfinite(k) && k >= 0) ||
        throw(ArgumentError("Landau metric kappa must be finite and nonnegative, got $kappa"))

    nodal = product_nodal_data(space, connectivity)
    qd = nodal.quadrature
    B = NodalLandauBracket{typeof(family),typeof(kernel),T}
    nblocks = length(qd.block_rows)
    blocks = Vector{B}(undef, nblocks)
    block_weights = Vector{T}(undef, nblocks)
    @inbounds for b in 1:nblocks
        rows = qd.block_rows[b]
        isempty(rows) &&
            throw(ArgumentError("spatial collision block $b contains no velocity quadrature nodes"))
        nodes = Vector{Vector{T}}(undef, length(rows))
        weights = Vector{T}(undef, length(rows))
        for (p, row) in enumerate(rows)
            nodes[p] = T[qd.v1s[row], qd.v2s[row]]
            weights[p] = convert(T, qd.velocity_weights[row])
        end
        blocks[b] = NodalLandauBracket(nodes, weights, k, kernel, family)
        block_weights[b] = convert(T, qd.block_weights[b])
    end
    return LandauMetricStructure1D2V{typeof(space),typeof(connectivity),
                                     typeof(nodal),typeof(family),
                                     typeof(kernel),B,T}(
        space, connectivity, nodal, kernel, family, k, blocks,
        block_weights, qd.block_rows)
end

function LandauMetricStructure1D2V(space::ProductDGSpace1D2V,
                                   connectivity::ProductConnectivity1D2V,
                                   family::AbstractEntropyFamily;
                                   kappa::Real=1.0, eps::Real=0.0)
    kernel = LandauKernel(2, eps)
    return LandauMetricStructure1D2V(space, connectivity, family, kernel;
                                     kappa=kappa)
end

function _check_metric_state(structure::LandauMetricStructure1D2V,
                             u::AbstractVector)
    N = ndofs_total(structure.space)
    length(u) == N ||
        throw(DimensionMismatch("state vector has length $(length(u)); expected $N"))
    return nothing
end

function _check_metric_gradient(structure::LandauMetricStructure1D2V,
                                g::AbstractVector)
    N = ndofs_total(structure.space)
    length(g) == N ||
        throw(DimensionMismatch("gradient vector has length $(length(g)); expected $N"))
    return nothing
end

function _metric_velocity_nodal_gradients(structure::LandauMetricStructure1D2V,
                                          coeff::AbstractVector)
    nodal = structure.nodal
    dv1 = nodal.Dv1_nodal * coeff
    dv2 = nodal.Dv2_nodal * coeff
    T = promote_type(eltype(dv1), eltype(dv2))
    return Vector{T}(dv1), Vector{T}(dv2)
end

function _metric_stack_block_gradient(rows::Vector{Int},
                                      dv1::AbstractVector,
                                      dv2::AbstractVector)
    T = promote_type(eltype(dv1), eltype(dv2))
    G = Vector{T}(undef, 2 * length(rows))
    @inbounds for (p, row) in enumerate(rows)
        G[2p - 1] = convert(T, dv1[row])
        G[2p] = convert(T, dv2[row])
    end
    return G
end

"""
    metric_operator_matrix(structure::LandauMetricStructure1D2V, u)

Assemble the dense coefficient-space metric operator by applying the
matrix-free routine to unit vectors. Intended only for small verification
problems and reports, not production-size meshes.
"""
function metric_operator_matrix(structure::LandauMetricStructure1D2V,
                                u::AbstractVector)
    _check_metric_state(structure, u)
    N = ndofs_total(structure.space)
    T = promote_type(eltype(u), _product_scalar_type(structure.space))
    Gmat = zeros(T, N, N)
    e = zeros(T, N)
    @inbounds for j in 1:N
        fill!(e, zero(T))
        e[j] = one(T)
        Gmat[:, j] .= metric_apply(structure, u, e)
    end
    return Gmat
end

"""
    metric_apply(structure::LandauMetricStructure1D2V, u, gradF)

Apply the derived coefficient-space metric operator matrix-free:

1. `δ = M^{-1} gradF`,
2. evaluate nodal velocity gradients `D_v1 δ`, `D_v2 δ`,
3. on each spatial block apply `-1/2 ω_a L_PSD^{a}(u)` to the stacked block
   velocity gradient,
4. back-project with `D_v1^T`, `D_v2^T` and apply a final `M^{-1}`.
"""
function metric_apply(structure::LandauMetricStructure1D2V,
                      u::AbstractVector, gradF::AbstractVector)
    _check_metric_state(structure, u)
    _check_metric_gradient(structure, gradF)
    space = structure.space
    nodal = structure.nodal
    qd = nodal.quadrature
    T = promote_type(eltype(u), eltype(gradF), _product_scalar_type(space))

    fvals = qd.E * u
    delta = global_mass_solve(space, gradF)
    dv1, dv2 = _metric_velocity_nodal_gradients(structure, delta)

    q1 = zeros(T, length(qd.weights))
    q2 = zeros(T, length(qd.weights))
    @inbounds for b in eachindex(structure.blocks)
        rows = structure.block_rows[b]
        block = structure.blocks[b]
        G = _metric_stack_block_gradient(rows, dv1, dv2)
        fblock = Vector{T}(undef, length(rows))
        for (p, row) in enumerate(rows)
            fblock[p] = convert(T, fvals[row])
        end
        L = assemble_landau_psd_matrix(block, fblock)
        r = convert(T, -0.5 * structure.block_weights[b]) .* (L * G)
        for (p, row) in enumerate(rows)
            q1[row] += r[2p - 1]
            q2[row] += r[2p]
        end
    end
    w = transpose(nodal.Dv1_nodal) * q1 + transpose(nodal.Dv2_nodal) * q2
    return global_mass_solve(space, Vector{T}(w))
end

"""
    metric_bracket_gradients(structure::LandauMetricStructure1D2V, u, gradA, gradB)

Evaluate the discretized local-in-`x` Landau metric bracket directly from two
coefficient-space functional gradients, block by block.
"""
function metric_bracket_gradients(structure::LandauMetricStructure1D2V,
                                  u::AbstractVector,
                                  gradA::AbstractVector,
                                  gradB::AbstractVector)
    _check_metric_state(structure, u)
    _check_metric_gradient(structure, gradA)
    _check_metric_gradient(structure, gradB)
    space = structure.space
    qd = structure.nodal.quadrature
    T = promote_type(eltype(u), eltype(gradA), eltype(gradB),
                     _product_scalar_type(space))
    fvals = qd.E * u
    deltaA = global_mass_solve(space, gradA)
    deltaB = global_mass_solve(space, gradB)
    dA1, dA2 = _metric_velocity_nodal_gradients(structure, deltaA)
    dB1, dB2 = _metric_velocity_nodal_gradients(structure, deltaB)

    s = zero(T)
    @inbounds for b in eachindex(structure.blocks)
        rows = structure.block_rows[b]
        block = structure.blocks[b]
        GA = _metric_stack_block_gradient(rows, dA1, dA2)
        GB = _metric_stack_block_gradient(rows, dB1, dB2)
        fblock = Vector{T}(undef, length(rows))
        for (p, row) in enumerate(rows)
            fblock[p] = convert(T, fvals[row])
        end
        s += convert(T, structure.block_weights[b]) *
             convert(T, landau_bracket(block, fblock, GA, GB))
    end
    return s
end

function metric_bracket(structure::LandauMetricStructure1D2V,
                        A::AbstractDiscreteFunctional,
                        B::AbstractDiscreteFunctional,
                        u::AbstractVector)
    _check_metric_state(structure, u)
    data = structure.nodal.quadrature
    gradA = functional_gradient(A, structure.space, u, data)
    gradB = functional_gradient(B, structure.space, u, data)
    return metric_bracket_gradients(structure, u, gradA, gradB)
end
