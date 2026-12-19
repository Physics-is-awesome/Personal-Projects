"""
    project_l2!(coeffs, f, basis::LegendreBasis, rule::GaussLegendreRule, elem::LineElement)

Compute local L2 projection coefficients `coeffs` of scalar function `f`
onto the polynomial basis on `elem`.

Solves `M * coeffs = b`, where
`b_i = ∫_K f(x) ϕ_i(x) dx` is assembled by quadrature.

`coeffs` must have length `npolys(basis)`.
"""
function project_l2!(coeffs::AbstractVector, f, basis::LegendreBasis,
                     rule::GaussLegendreRule, elem::LineElement)
    n = npolys(basis)
    length(coeffs) == n || throw(ArgumentError("coeffs must have length $n"))
    T = promote_type(eltype(coeffs), eltype(rule.weights), typeof(float(jacobian(elem))))
    V = vandermonde(LegendreBasis(basis.degree; T=T), rule.nodes)
    # Assemble RHS b_i = ∑ w_q * J * f(x_q) * P_i(xi_q)
    fill!(coeffs, zero(eltype(coeffs)))
    J = jacobian(elem)
    @inbounds for q in eachindex(rule.nodes)
        xq = reference_to_physical(elem, rule.nodes[q])
        fq = f(xq)
        wJf = convert(T, rule.weights[q] * J) * fq
        for i in 1:n
            coeffs[i] += wJf * V[q, i]
        end
    end
    # Solve mass matrix system
    lm = local_mass_matrix(LegendreBasis(basis.degree; T=T), rule, elem)
    ldiv!(lm.factor, coeffs)
    return coeffs
end

"""
    project_l2(f, basis::LegendreBasis, rule::GaussLegendreRule, elem::LineElement)

Return L2 projection coefficients of `f` onto `basis` on `elem`.
"""
function project_l2(f, basis::LegendreBasis, rule::GaussLegendreRule, elem::LineElement)
    T = promote_type(eltype(rule.weights), typeof(float(jacobian(elem))))
    coeffs = zeros(T, npolys(basis))
    project_l2!(coeffs, f, basis, rule, elem)
    return coeffs
end

"""
    project_l2(f, basis::LegendreBasis, rule::GaussLegendreRule)

Project `f` on the reference element `[-1, 1]`.
"""
function project_l2(f, basis::LegendreBasis, rule::GaussLegendreRule)
    T = eltype(rule.weights)
    return project_l2(f, basis, rule, LineElement(-one(T), one(T)))
end

"""
    evaluate_polynomial(coeffs, basis::LegendreBasis, ξ)

Evaluate a polynomial represented by Legendre coefficients `coeffs` at reference
coordinate `ξ`. Coefficients are ordered as `[c_0, ..., c_p]` for
`u(ξ) = ∑ c_k P_k(ξ)`.
"""
function evaluate_polynomial(coeffs::AbstractVector, basis::LegendreBasis, ξ::Real)
    length(coeffs) == npolys(basis) || throw(ArgumentError("coeffs length must match basis"))
    # Evaluate via recurrence without allocating full basis vector? Do Horner-like sum
    # by accumulating values. Simpler: use evaluate! into a small static-like buffer.
    # For small p this is fine to allocate; but we can avoid allocation.
    T = promote_type(eltype(coeffs), typeof(float(ξ)))
    xT = convert(T, ξ)
    p = basis.degree
    @inbounds begin
        p0 = one(T)
        val = coeffs[1] * p0
        if p == 0
            return val
        end
        p1 = xT
        val += coeffs[2] * p1
        pm1 = p0
        pk = p1
        for k in 1:(p - 1)
            pk1 = ((2k + 1) * xT * pk - k * pm1) / (k + 1)
            val += coeffs[k + 2] * pk1
            pm1, pk = pk, pk1
        end
    end
    return val
end

"""
    evaluate_polynomial(coeffs, basis::LegendreBasis, elem::LineElement, x)

Evaluate a polynomial (given by reference-space Legendre coefficients) at
physical coordinate `x` by mapping to reference coordinates.
"""
function evaluate_polynomial(coeffs::AbstractVector, basis::LegendreBasis, elem::LineElement, x::Real)
    ξ = physical_to_reference(elem, x)
    return evaluate_polynomial(coeffs, basis, ξ)
end

"""
    reconstruct(coeffs, basis::LegendreBasis, nodes)

Evaluate polynomial coefficients at multiple reference nodes.
Returns a vector of values.
"""
function reconstruct(coeffs::AbstractVector, basis::LegendreBasis, nodes::AbstractVector)
    vals = Vector{promote_type(eltype(coeffs), eltype(nodes))}(undef, length(nodes))
    reconstruct!(vals, coeffs, basis, nodes)
    return vals
end

"""
    reconstruct!(values, coeffs, basis::LegendreBasis, nodes)

In-place reconstruction of polynomial values at reference `nodes`.
"""
function reconstruct!(values::AbstractVector, coeffs::AbstractVector, basis::LegendreBasis, nodes::AbstractVector)
    length(values) == length(nodes) || throw(ArgumentError("values and nodes must have same length"))
    @inbounds for i in eachindex(nodes)
        values[i] = evaluate_polynomial(coeffs, basis, nodes[i])
    end
    return values
end
