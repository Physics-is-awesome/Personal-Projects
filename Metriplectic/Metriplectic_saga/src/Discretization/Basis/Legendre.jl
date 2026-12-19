"""
    LegendreBasis{T<:AbstractFloat} <: AbstractBasis1D

One-dimensional Legendre polynomial basis on the reference interval `[-1, 1]`.

Normalization convention:
- `P_n(1) = 1`
- Orthogonality: `∫_{-1}^{1} P_m(x) P_n(x) dx = 2/(2n+1) * δ_{mn}`

Polynomials and derivatives are evaluated by three-term recurrence relations
(no symbolic differentiation).

# Fields
- `degree::Int`: maximum polynomial degree `p >= 0`
"""
struct LegendreBasis{T<:AbstractFloat} <: AbstractBasis1D
    degree::Int
    function LegendreBasis{T}(degree::Integer) where {T<:AbstractFloat}
        degree >= 0 || throw(ArgumentError("polynomial degree must be >= 0, got $degree"))
        return new{T}(Int(degree))
    end
end

LegendreBasis(degree::Integer; T::Type{<:AbstractFloat}=Float64) = LegendreBasis{T}(degree)

degree(basis::LegendreBasis) = basis.degree
npolys(basis::LegendreBasis) = basis.degree + 1

"""
    legendre_value(n, x)

Evaluate Legendre polynomial `P_n(x)` using the three-term recurrence.
"""
function legendre_value(n::Integer, x::Real)
    n >= 0 || throw(ArgumentError("polynomial order must be >= 0"))
    T = promote_type(typeof(float(x)), Float64)
    xT = convert(T, x)
    if n == 0
        return one(T)
    elseif n == 1
        return xT
    end
    pm1 = one(T)   # P_0
    p = xT         # P_1
    @inbounds for k in 1:(n - 1)
        # (k+1) P_{k+1} = (2k+1) x P_k - k P_{k-1}
        p1 = ((2k + 1) * xT * p - k * pm1) / (k + 1)
        pm1 = p
        p = p1
    end
    return p
end

"""
    legendre_derivative(n, x)

Evaluate derivative `P_n'(x)` using a recurrence relation that is valid on the
full closed interval `[-1, 1]`, including endpoints.
"""
function legendre_derivative(n::Integer, x::Real)
    n >= 0 || throw(ArgumentError("polynomial order must be >= 0"))
    T = promote_type(typeof(float(x)), Float64)
    xT = convert(T, x)
    if n == 0
        return zero(T)
    elseif n == 1
        return one(T)
    end
    # P_0, P_1 and derivatives
    pm1 = one(T)    # P_0
    p = xT          # P_1
    dpm1 = zero(T)  # P_0'
    dp = one(T)     # P_1'
    @inbounds for k in 1:(n - 1)
        # Value recurrence
        p1 = ((2k + 1) * xT * p - k * pm1) / (k + 1)
        # Derivative recurrence obtained by differentiating Bonnet recurrence:
        # (k+1) P_{k+1}' = (2k+1)(P_k + x P_k') - k P_{k-1}'
        dp1 = ((2k + 1) * (p + xT * dp) - k * dpm1) / (k + 1)
        pm1, p = p, p1
        dpm1, dp = dp, dp1
    end
    return dp
end

"""
    evaluate!(values, basis::LegendreBasis, x)

Evaluate all basis polynomials `P_0,..,P_p` at scalar `x`, storing results in
`values` with `values[k+1] = P_k(x)`.
"""
function evaluate!(values::AbstractVector, basis::LegendreBasis{T}, x::Real) where {T}
    p = basis.degree
    length(values) == p + 1 || throw(ArgumentError("values must have length p+1=$(p+1)"))
    xT = convert(T, x)
    @inbounds values[1] = one(T)
    if p >= 1
        @inbounds values[2] = xT
    end
    @inbounds for k in 1:(p - 1)
        values[k + 2] = ((2k + 1) * xT * values[k + 1] - k * values[k]) / (k + 1)
    end
    return values
end

"""
    evaluate_derivative!(derivs, basis::LegendreBasis, x)

Evaluate all basis derivatives `P_0',..,P_p'` at scalar `x`, storing results in
`derivs` with `derivs[k+1] = P_k'(x)`.
"""
function evaluate_derivative!(derivs::AbstractVector, basis::LegendreBasis{T}, x::Real) where {T}
    p = basis.degree
    length(derivs) == p + 1 || throw(ArgumentError("derivs must have length p+1=$(p+1)"))
    xT = convert(T, x)
    @inbounds derivs[1] = zero(T)
    if p == 0
        return derivs
    end
    @inbounds derivs[2] = one(T)
    # We need values too for derivative recurrence; compute on the fly.
    pm1 = one(T)   # P_0
    pval = xT      # P_1
    dpm1 = zero(T) # P_0'
    dp = one(T)    # P_1'
    @inbounds for k in 1:(p - 1)
        p1 = ((2k + 1) * xT * pval - k * pm1) / (k + 1)
        dp1 = ((2k + 1) * (pval + xT * dp) - k * dpm1) / (k + 1)
        derivs[k + 2] = dp1
        pm1, pval = pval, p1
        dpm1, dp = dp, dp1
    end
    return derivs
end

"""
    evaluate(basis::LegendreBasis, x)

Return a vector `[P_0(x), ..., P_p(x)]`.
"""
function evaluate(basis::LegendreBasis{T}, x::Real) where {T}
    vals = Vector{T}(undef, npolys(basis))
    evaluate!(vals, basis, x)
    return vals
end

"""
    evaluate_derivative(basis::LegendreBasis, x)

Return a vector `[P_0'(x), ..., P_p'(x)]`.
"""
function evaluate_derivative(basis::LegendreBasis{T}, x::Real) where {T}
    vals = Vector{T}(undef, npolys(basis))
    evaluate_derivative!(vals, basis, x)
    return vals
end

"""
    vandermonde!(V, basis::LegendreBasis, nodes)

Fill matrix `V` with `V[i, k+1] = P_k(nodes[i])` for all quadrature nodes.
`V` must have size `(length(nodes), npolys(basis))`.
"""
function vandermonde!(V::AbstractMatrix, basis::LegendreBasis{T}, nodes::AbstractVector) where {T}
    n = length(nodes)
    m = npolys(basis)
    size(V) == (n, m) || throw(ArgumentError("V must have size ($n, $m)"))
    @inbounds for i in 1:n
        x = nodes[i]
        V[i, 1] = one(T)
        if m >= 2
            V[i, 2] = convert(T, x)
        end
        for k in 1:(m - 2)
            V[i, k + 2] = ((2k + 1) * convert(T, x) * V[i, k + 1] - k * V[i, k]) / (k + 1)
        end
    end
    return V
end

"""
    vandermonde(basis::LegendreBasis, nodes)

Return matrix `V` with `V[i, k+1] = P_k(nodes[i])`.
"""
function vandermonde(basis::LegendreBasis{T}, nodes::AbstractVector) where {T}
    V = Matrix{T}(undef, length(nodes), npolys(basis))
    vandermonde!(V, basis, nodes)
    return V
end

"""
    derivative_vandermonde!(D, basis::LegendreBasis, nodes)

Fill matrix `D` with `D[i, k+1] = P_k'(nodes[i])` for all nodes.
`D` must have size `(length(nodes), npolys(basis))`.
"""
function derivative_vandermonde!(D::AbstractMatrix, basis::LegendreBasis{T}, nodes::AbstractVector) where {T}
    n = length(nodes)
    m = npolys(basis)
    size(D) == (n, m) || throw(ArgumentError("D must have size ($n, $m)"))
    @inbounds for i in 1:n
        xT = convert(T, nodes[i])
        D[i, 1] = zero(T)
        if m == 1
            continue
        end
        D[i, 2] = one(T)
        pm1 = one(T)
        pval = xT
        dpm1 = zero(T)
        dp = one(T)
        for k in 1:(m - 2)
            p1 = ((2k + 1) * xT * pval - k * pm1) / (k + 1)
            dp1 = ((2k + 1) * (pval + xT * dp) - k * dpm1) / (k + 1)
            D[i, k + 2] = dp1
            pm1, pval = pval, p1
            dpm1, dp = dp, dp1
        end
    end
    return D
end

"""
    derivative_vandermonde(basis::LegendreBasis, nodes)

Return matrix `D` with `D[i, k+1] = P_k'(nodes[i])`.
"""
function derivative_vandermonde(basis::LegendreBasis{T}, nodes::AbstractVector) where {T}
    D = Matrix{T}(undef, length(nodes), npolys(basis))
    derivative_vandermonde!(D, basis, nodes)
    return D
end
