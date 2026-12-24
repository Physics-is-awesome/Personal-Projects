"""
    TensorQuadratureRule{T}

2D tensor-product quadrature rule on `[-1,1]^2` built from two 1D rules.

Fields store 1D nodes/weights and full tensor-product node/weight vectors.
`weights` include no geometric Jacobian (reference-element weights).
"""
struct TensorQuadratureRule{T<:AbstractFloat}
    nodes1::Vector{T}
    nodes2::Vector{T}
    weights1::Vector{T}
    weights2::Vector{T}
    points::Vector{Tuple{T,T}}
    weights::Vector{T}
end

"""
    tensor_quadrature(rule1::GaussLegendreRule, rule2::GaussLegendreRule)

Construct a 2D tensor-product quadrature rule.
Ordering is `(i,j)` with `i` in dimension 1 and `j` in dimension 2, linearized
as `q = (j-1)*n1 + i`.
"""
function tensor_quadrature(rule1::GaussLegendreRule{T1}, rule2::GaussLegendreRule{T2}) where {T1,T2}
    T = promote_type(T1, T2)
    n1, n2 = nnodes(rule1), nnodes(rule2)
    nodes1 = Vector{T}(rule1.nodes)
    nodes2 = Vector{T}(rule2.nodes)
    w1 = Vector{T}(rule1.weights)
    w2 = Vector{T}(rule2.weights)
    points = Vector{Tuple{T,T}}(undef, n1 * n2)
    weights = Vector{T}(undef, n1 * n2)
    idx = 1
    @inbounds for j in 1:n2
        for i in 1:n1
            points[idx] = (nodes1[i], nodes2[j])
            weights[idx] = w1[i] * w2[j]
            idx += 1
        end
    end
    return TensorQuadratureRule{T}(nodes1, nodes2, w1, w2, points, weights)
end

nnodes(rule::TensorQuadratureRule) = length(rule.weights)

"""
    integrate(f, rule::TensorQuadratureRule)

Integrate scalar `f(x,y)` over reference square `[-1,1]^2`.
"""
function integrate(f, rule::TensorQuadratureRule)
    s = zero(promote_type(eltype(rule.weights), typeof(f(rule.points[1]...))))
    @inbounds for q in eachindex(rule.weights)
        x, y = rule.points[q]
        s += rule.weights[q] * f(x, y)
    end
    return s
end
