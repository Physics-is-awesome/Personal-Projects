"""
    GaussLegendreRule{T<:AbstractFloat} <: AbstractQuadratureRule1D

Gauss–Legendre quadrature rule on the reference interval `[-1, 1]`.

Nodes and weights are computed using the Golub–Welsch algorithm: the Legendre
Jacobi matrix is assembled and its symmetric eigen-decomposition yields the
nodes (eigenvalues) and weights (`2 * v_{1,k}^2`, where `v_{1,k}` is the first
component of the normalized eigenvector).

An `N`-point rule integrates polynomials up to degree `2N-1` exactly (to
floating-point precision).

# Fields
- `nodes::Vector{T}`: quadrature nodes in `[-1, 1]`
- `weights::Vector{T}`: quadrature weights (sum to 2)
"""
struct GaussLegendreRule{T<:AbstractFloat} <: AbstractQuadratureRule1D
    nodes::Vector{T}
    weights::Vector{T}
    function GaussLegendreRule{T}(nodes::Vector{T}, weights::Vector{T}) where {T<:AbstractFloat}
        length(nodes) == length(weights) || throw(ArgumentError("nodes and weights must have same length"))
        length(nodes) >= 1 || throw(ArgumentError("quadrature rule must have at least one point"))
        return new{T}(nodes, weights)
    end
end

"""
    gauss_legendre(n; T=Float64)

Construct an `n`-point Gauss–Legendre quadrature rule on `[-1, 1]`.

Uses the Golub–Welsch algorithm (symmetric tridiagonal Jacobi matrix eigen-
decomposition via `LinearAlgebra.SymTridiagonal`).
"""
function gauss_legendre(n::Integer; T::Type{<:AbstractFloat}=Float64)
    n >= 1 || throw(ArgumentError("number of quadrature points must be >= 1, got $n"))
    if n == 1
        return GaussLegendreRule{T}(T[0], T[2])
    end

    # Jacobi matrix for Legendre polynomials: diagonal zero, off-diagonal
    # beta_k = k / sqrt(4*k^2 - 1), k = 1,...,n-1
    dv = zeros(T, n)
    ev = Vector{T}(undef, n - 1)
    for k in 1:(n - 1)
        ev[k] = k / sqrt((4 * k^2 - 1) * one(T))
    end

    S = SymTridiagonal(dv, ev)
    eig = eigen(S)
    nodes = Vector{T}(eig.values)
    # Weights: 2 * (first component of normalized eigenvector)^2
    weights = Vector{T}(undef, n)
    @inbounds for i in 1:n
        v1 = eig.vectors[1, i]
        weights[i] = 2 * v1 * v1
    end

    # SymTridiagonal eigenvalues are already sorted ascending; keep paired.
    return GaussLegendreRule{T}(nodes, weights)
end

nnodes(rule::GaussLegendreRule) = length(rule.nodes)
quadrature_nodes(rule::GaussLegendreRule) = rule.nodes
quadrature_weights(rule::GaussLegendreRule) = rule.weights

"""
    map_to_interval(rule::GaussLegendreRule, a, b)

Map a reference rule on `[-1, 1]` to the interval `[a, b]`.

Returns `(nodes, weights)` where `weights` include the interval Jacobian
factor `(b-a)/2`.
"""
function map_to_interval(rule::GaussLegendreRule{T}, a::Real, b::Real) where {T}
    aT, bT = promote(convert(T, a), convert(T, b))
    bT > aT || throw(ArgumentError("interval must satisfy a < b"))
    mid = (aT + bT) / 2
    half = (bT - aT) / 2
    nodes = similar(rule.nodes)
    weights = similar(rule.weights)
    @inbounds for i in eachindex(rule.nodes)
        nodes[i] = mid + half * rule.nodes[i]
        weights[i] = half * rule.weights[i]
    end
    return nodes, weights
end

"""
    integrate(f, rule::GaussLegendreRule)

Integrate a scalar-valued function `f` over the reference interval `[-1, 1]`
using `rule`.
"""
function integrate(f, rule::GaussLegendreRule{T}) where {T}
    s = zero(promote_type(T, typeof(f(rule.nodes[1]))))
    @inbounds for i in eachindex(rule.nodes, rule.weights)
        s += rule.weights[i] * f(rule.nodes[i])
    end
    return s
end

"""
    integrate(f, rule::GaussLegendreRule, a, b)

Integrate a scalar-valued function `f` over `[a, b]` by mapping `rule`.
"""
function integrate(f, rule::GaussLegendreRule, a::Real, b::Real)
    nodes, weights = map_to_interval(rule, a, b)
    s = zero(promote_type(eltype(weights), typeof(f(nodes[1]))))
    @inbounds for i in eachindex(nodes, weights)
        s += weights[i] * f(nodes[i])
    end
    return s
end
