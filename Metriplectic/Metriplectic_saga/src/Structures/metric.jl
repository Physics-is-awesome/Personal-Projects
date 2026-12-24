"""
Abstract supertype for discrete metric (dissipative) structures.
"""
abstract type AbstractMetricStructure end

"""
    NodalLandauBracket(nodes, weights, kappa, kernel, family)

Quadrature Landau metric bracket on an arbitrary-dimensional velocity node set,
with `nodes[p]` a velocity vector of length `kernel.dim`, weights `weights[p]`,
collision scale `kappa >= 0`, and entropy family supplying the mobility
`M(f) = compatible_mobility(family, f)`.

The bracket convention is

    (A,B)_h = -κ/2 ∑_{p,q} w_p w_q (G_A(p)-G_A(q))ᵀ
              [M(f_p)M(f_q) U_eps(v_p-v_q)] (G_B(p)-G_B(q)),

with same-node pairs omitted and `G_A` stacked node-by-node as a vector of
length `dim * length(nodes)`. Because `U_eps` is symmetric positive
semidefinite, `L_PSD` below is symmetric positive semidefinite and the bracket
is symmetric negative semidefinite. In one velocity dimension `U_eps == 0` and
the bracket vanishes identically; use `dim >= 2` for a nontrivial Landau
metric bracket.
"""
struct NodalLandauBracket{F<:AbstractEntropyFamily,K<:LandauKernel,T<:AbstractFloat}
    nodes::Vector{Vector{T}}
    weights::Vector{T}
    kappa::T
    kernel::K
    family::F
    function NodalLandauBracket{F,K,T}(nodes::Vector{Vector{T}},
                                        weights::Vector{T}, kappa::T,
                                        kernel::K, family::F) where
                                           {F<:AbstractEntropyFamily,
                                            K<:LandauKernel,
                                            T<:AbstractFloat}
        return new{F,K,T}(nodes, weights, kappa, kernel, family)
    end
end

function NodalLandauBracket(nodes::AbstractVector{<:AbstractVector},
                            weights::AbstractVector{<:Real},
                            kappa::Real,
                            kernel::LandauKernel,
                            family::AbstractEntropyFamily)
    n = length(nodes)
    n >= 1 || throw(ArgumentError("NodalLandauBracket requires at least one node"))
    length(weights) == n ||
        throw(DimensionMismatch("received $n nodes but $(length(weights)) weights"))

    T = promote_type(Float64, eltype(weights))
    for node in nodes
        T = promote_type(T, eltype(node))
    end
    T <: AbstractFloat || (T = Float64)

    nodevecs = Vector{Vector{T}}(undef, n)
    for p in 1:n
        node = nodes[p]
        length(node) == kernel.dim ||
            throw(DimensionMismatch("node $p has length $(length(node)); expected $(kernel.dim)"))
        nodevecs[p] = collect(T, node)
    end
    w = collect(T, weights)
    @inbounds for p in 1:n
        isfinite(w[p]) && w[p] >= 0 ||
            throw(ArgumentError("Landau quadrature weight $p must be finite and nonnegative, got $(w[p])"))
    end
    k = convert(T, kappa)
    (isfinite(k) && k >= 0) ||
        throw(ArgumentError("Landau bracket kappa must be finite and nonnegative, got $kappa"))
    return NodalLandauBracket{typeof(family),typeof(kernel),T}(
        nodevecs, w, k, kernel, family)
end

function _check_nodal_fvalues(bracket::NodalLandauBracket,
                              fvals::AbstractVector)
    n = length(bracket.nodes)
    length(fvals) == n ||
        throw(DimensionMismatch("expected $n nodal f values; got $(length(fvals))"))
    return nothing
end

function _check_nodal_gradient(bracket::NodalLandauBracket,
                               G::AbstractVector, name::AbstractString)
    d = bracket.kernel.dim
    n = length(bracket.nodes)
    length(G) == d * n ||
        throw(DimensionMismatch("$name has length $(length(G)); expected $(d * n)"))
    return nothing
end

"""
    assemble_landau_psd_matrix(bracket::NodalLandauBracket, fvals)

Assemble the symmetric positive-semidefinite nodal Landau matrix `L_PSD` such
that

    (A,B)_h = -1/2 G_Aᵀ L_PSD G_B

for stacked nodal gradient vectors `G_A`, `G_B`. Each unordered node pair
`p < q` contributes

    2 κ w_p w_q M(f_p) M(f_q) (e_p - e_q) ⊗ U_eps(v_p-v_q) ⊗ (e_p - e_q)ᵀ.

Same-node pairs are omitted before evaluating `U_eps`. In one velocity
dimension the returned matrix is identically zero.
"""
function assemble_landau_psd_matrix(bracket::NodalLandauBracket,
                                    fvals::AbstractVector)
    _check_nodal_fvalues(bracket, fvals)
    n = length(bracket.nodes)
    d = bracket.kernel.dim
    T = promote_type(eltype(bracket.weights), eltype(fvals))
    mobs = Vector{T}(undef, n)
    @inbounds for p in 1:n
        mobs[p] = convert(T, compatible_mobility(bracket.family,
                                                 convert(eltype(fvals), fvals[p])))
    end
    L = zeros(T, d * n, d * n)
    stencil = Vector{T}(undef, d)
    @inbounds for p in 1:(n - 1)
        for q in (p + 1):n
            for a in 1:d
                stencil[a] = bracket.nodes[p][a] - bracket.nodes[q][a]
            end
            U = landau_tensor(bracket.kernel, stencil)
            coeff = convert(T, 2) * convert(T, bracket.kappa) *
                    convert(T, bracket.weights[p]) * convert(T, bracket.weights[q]) *
                    mobs[p] * mobs[q]
            iszero(coeff) && continue
            for b in 1:d
                for a in 1:d
                    val = coeff * convert(T, U[a, b])
                    ia = (p - 1) * d + a
                    ja = (p - 1) * d + b
                    ib = (q - 1) * d + a
                    jb = (q - 1) * d + b
                    L[ia, ja] += val
                    L[ib, jb] += val
                    L[ia, jb] -= val
                    L[ib, ja] -= val
                end
            end
        end
    end
    return L
end

"""
    landau_bracket(bracket::NodalLandauBracket, fvals, GA, GB)

Evaluate `(A,B)_h` directly from stacked nodal gradient vectors `GA`, `GB`.
This agrees with `-0.5 * dot(GA, assemble_landau_psd_matrix(bracket, fvals) * GB)`
up to floating-point roundoff.
"""
function landau_bracket(bracket::NodalLandauBracket,
                        fvals::AbstractVector,
                        GA::AbstractVector,
                        GB::AbstractVector)
    _check_nodal_fvalues(bracket, fvals)
    _check_nodal_gradient(bracket, GA, "GA")
    _check_nodal_gradient(bracket, GB, "GB")
    n = length(bracket.nodes)
    d = bracket.kernel.dim
    T = promote_type(eltype(bracket.weights), eltype(fvals),
                     eltype(GA), eltype(GB))
    mobs = Vector{T}(undef, n)
    @inbounds for p in 1:n
        mobs[p] = convert(T, compatible_mobility(bracket.family,
                                                 convert(eltype(fvals), fvals[p])))
    end
    if d == 1
        return zero(T)
    end
    s = zero(T)
    stencil = Vector{T}(undef, d)
    dgA = Vector{T}(undef, d)
    dgB = Vector{T}(undef, d)
    @inbounds for p in 1:(n - 1)
        for q in (p + 1):n
            for a in 1:d
                stencil[a] = bracket.nodes[p][a] - bracket.nodes[q][a]
                ip = (p - 1) * d + a
                iq = (q - 1) * d + a
                dgA[a] = convert(T, GA[ip]) - convert(T, GA[iq])
                dgB[a] = convert(T, GB[ip]) - convert(T, GB[iq])
            end
            U = landau_tensor(bracket.kernel, stencil)
            coeff = convert(T, bracket.kappa) *
                    convert(T, bracket.weights[p]) * convert(T, bracket.weights[q]) *
                    mobs[p] * mobs[q]
            iszero(coeff) && continue
            quad = zero(T)
            for b in 1:d, a in 1:d
                quad += convert(T, dgA[a]) * convert(T, U[a, b]) *
                        convert(T, dgB[b])
            end
            s += coeff * quad
        end
    end
    return -s
end

"""
    landau_dimension(space::ProductDGSpace)

Return the number of velocity dimensions of a product DG phase-space mesh.
The present product mesh is 1D1V, hence one velocity dimension.
"""
landau_dimension(::ProductDGSpace) = 1

"""
    LandauMetricStructure(space, family, kernel; kappa=1.0)
    LandauMetricStructure(space, family; kappa=1.0, eps=0.0)

Physical Landau metric structure on a 1D1V product DG space. The kernel
dimension must equal the velocity dimension of `space` (one in this slice).
Because `U_eps` vanishes identically in one velocity dimension, the resulting
metric operator is exactly zero. A nontrivial physical Landau bracket requires
`dim >= 2` and can be assembled with [`NodalLandauBracket`](@ref).
"""
struct LandauMetricStructure{S<:ProductDGSpace,F<:AbstractEntropyFamily,K<:LandauKernel,T<:AbstractFloat} <: AbstractMetricStructure
    space::S
    kernel::K
    family::F
    kappa::T
end

function LandauMetricStructure(space::ProductDGSpace,
                               family::AbstractEntropyFamily,
                               kernel::LandauKernel; kappa::Real=1.0)
    kernel.dim == landau_dimension(space) ||
        throw(ArgumentError("LandauMetricStructure on this product space requires kernel dimension $(landau_dimension(space)); a nontrivial velocity-landau bracket needs a d>=2 node set"))
    T = _product_scalar_type(space)
    k = convert(T, kappa)
    (isfinite(k) && k >= 0) ||
        throw(ArgumentError("Landau metric kappa must be finite and nonnegative, got $kappa"))
    return LandauMetricStructure{typeof(space),typeof(family),typeof(kernel),T}(
        space, kernel, family, k)
end

function LandauMetricStructure(space::ProductDGSpace,
                               family::AbstractEntropyFamily;
                               kappa::Real=1.0, eps::Real=0.0)
    kernel = LandauKernel(landau_dimension(space), eps)
    return LandauMetricStructure(space, family, kernel; kappa=kappa)
end

function _check_metric_state(structure::LandauMetricStructure,
                             u::AbstractVector)
    N = ndofs_total(structure.space)
    length(u) == N ||
        throw(DimensionMismatch("state vector has length $(length(u)); expected $N"))
    return nothing
end

function _check_metric_gradient(structure::LandauMetricStructure,
                                g::AbstractVector)
    N = ndofs_total(structure.space)
    length(g) == N ||
        throw(DimensionMismatch("gradient vector has length $(length(g)); expected $N"))
    return nothing
end

"""
    metric_operator_matrix(structure::LandauMetricStructure, u)

Return the coefficient-space metric operator `G = M^{-1} L M^{-1}`. On a 1D1V
space with physical Landau kernel (`d = 1`) this is the zero matrix because
`U_eps == 0`.
"""
function metric_operator_matrix(structure::LandauMetricStructure,
                                u::AbstractVector)
    _check_metric_state(structure, u)
    N = ndofs_total(structure.space)
    T = promote_type(eltype(u), _product_scalar_type(structure.space))
    return zeros(T, N, N)
end

"""
    metric_apply(structure::LandauMetricStructure, u, gradF)

Return `G * gradF`. On a 1D1V physical Landau structure this is identically
zero.
"""
function metric_apply(structure::LandauMetricStructure,
                      u::AbstractVector, gradF::AbstractVector)
    _check_metric_state(structure, u)
    _check_metric_gradient(structure, gradF)
    N = ndofs_total(structure.space)
    T = promote_type(eltype(u), eltype(gradF), _product_scalar_type(structure.space))
    return zeros(T, N)
end

"""
    metric_bracket_gradients(structure::LandauMetricStructure, u, gradA, gradB)

Evaluate the coefficient-space metric bracket `(A,B)_h`. On a 1D1V physical
Landau structure this is zero.
"""
function metric_bracket_gradients(structure::LandauMetricStructure,
                                  u::AbstractVector,
                                  gradA::AbstractVector,
                                  gradB::AbstractVector)
    _check_metric_state(structure, u)
    _check_metric_gradient(structure, gradA)
    _check_metric_gradient(structure, gradB)
    T = promote_type(eltype(u), eltype(gradA), eltype(gradB),
                     _product_scalar_type(structure.space))
    return zero(T)
end

"""
    metric_bracket(structure, A, B, u)

Evaluate the discrete metric bracket `(A,B)_h` for two functionals.
"""
function metric_bracket(structure::LandauMetricStructure,
                        A::AbstractDiscreteFunctional,
                        B::AbstractDiscreteFunctional,
                        u::AbstractVector)
    _check_metric_state(structure, u)
    data = product_quadrature_data(structure.space)
    gradA = functional_gradient(A, structure.space, u, data)
    gradB = functional_gradient(B, structure.space, u, data)
    return metric_bracket_gradients(structure, u, gradA, gradB)
end
