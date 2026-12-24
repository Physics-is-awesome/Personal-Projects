"""
    TensorLegendreBasis{T<:AbstractFloat}

2D tensor-product Legendre basis on `[-1,1]^2`:
`Φ_{i,j}(ξ,η) = P_i(ξ) P_j(η)`, i=0..p1, j=0..p2.

Mode ordering is linearized as `m = j*(p1+1) + i + 1`.
"""
struct TensorLegendreBasis{T<:AbstractFloat}
    basis1::LegendreBasis{T}
    basis2::LegendreBasis{T}
end

TensorLegendreBasis(p1::Integer, p2::Integer; T::Type{<:AbstractFloat}=Float64) =
    TensorLegendreBasis(LegendreBasis(p1; T=T), LegendreBasis(p2; T=T))

basis1d_x(b::TensorLegendreBasis) = b.basis1
basis1d_y(b::TensorLegendreBasis) = b.basis2
degrees(b::TensorLegendreBasis) = (degree(b.basis1), degree(b.basis2))
npolys(b::TensorLegendreBasis) = npolys(b.basis1) * npolys(b.basis2)

"""
    tensor_vandermonde(basis::TensorLegendreBasis, rule::TensorQuadratureRule)

Return matrix `V` of size `(nq, nmodes)` with
`V[q,m(i,j)] = P_i(ξ_q) * P_j(η_q)`.
"""
function tensor_vandermonde(basis::TensorLegendreBasis{T}, rule::TensorQuadratureRule{T}) where {T}
    V1 = vandermonde(basis.basis1, rule.nodes1)
    V2 = vandermonde(basis.basis2, rule.nodes2)
    n1, m1 = size(V1)
    n2, m2 = size(V2)
    V = Matrix{T}(undef, n1 * n2, m1 * m2)
    @inbounds for j in 1:m2
        for i in 1:m1
            col = (j - 1) * m1 + i
            q = 1
            for q2 in 1:n2
                v2 = V2[q2, j]
                for q1 in 1:n1
                    V[q, col] = V1[q1, i] * v2
                    q += 1
                end
            end
        end
    end
    return V
end

"""
    tensor_derivative_vandermonde_x(basis::TensorLegendreBasis, rule::TensorQuadratureRule)

Derivative matrix in ξ direction: `Dx[q,m(i,j)] = P_i'(ξ_q) * P_j(η_q)`.
"""
function tensor_derivative_vandermonde_x(basis::TensorLegendreBasis{T}, rule::TensorQuadratureRule{T}) where {T}
    D1 = derivative_vandermonde(basis.basis1, rule.nodes1)
    V2 = vandermonde(basis.basis2, rule.nodes2)
    n1, m1 = size(D1)
    n2, m2 = size(V2)
    D = Matrix{T}(undef, n1 * n2, m1 * m2)
    @inbounds for j in 1:m2
        for i in 1:m1
            col = (j - 1) * m1 + i
            q = 1
            for q2 in 1:n2
                v2 = V2[q2, j]
                for q1 in 1:n1
                    D[q, col] = D1[q1, i] * v2
                    q += 1
                end
            end
        end
    end
    return D
end

"""
    tensor_derivative_vandermonde_y(basis::TensorLegendreBasis, rule::TensorQuadratureRule)

Derivative matrix in η direction: `Dy[q,m(i,j)] = P_i(ξ_q) * P_j'(η_q)`.
"""
function tensor_derivative_vandermonde_y(basis::TensorLegendreBasis{T}, rule::TensorQuadratureRule{T}) where {T}
    V1 = vandermonde(basis.basis1, rule.nodes1)
    D2 = derivative_vandermonde(basis.basis2, rule.nodes2)
    n1, m1 = size(V1)
    n2, m2 = size(D2)
    D = Matrix{T}(undef, n1 * n2, m1 * m2)
    @inbounds for j in 1:m2
        for i in 1:m1
            col = (j - 1) * m1 + i
            q = 1
            for q2 in 1:n2
                d2 = D2[q2, j]
                for q1 in 1:n1
                    D[q, col] = V1[q1, i] * d2
                    q += 1
                end
            end
        end
    end
    return D
end

"""
    evaluate_tensor(coeffs, basis::TensorLegendreBasis, ξ, η)

Evaluate 2D tensor polynomial at reference point `(ξ,η)`.
"""
function evaluate_tensor(coeffs::AbstractVector, basis::TensorLegendreBasis, ξ::Real, η::Real)
    length(coeffs) == npolys(basis) || throw(ArgumentError("coeff length mismatch"))
    v1 = evaluate(basis.basis1, ξ)
    v2 = evaluate(basis.basis2, η)
    m1 = length(v1)
    m2 = length(v2)
    s = zero(promote_type(eltype(coeffs), eltype(v1), eltype(v2)))
    @inbounds for j in 1:m2
        v2j = v2[j]
        off = (j - 1) * m1
        for i in 1:m1
            s += coeffs[off + i] * v1[i] * v2j
        end
    end
    return s
end
