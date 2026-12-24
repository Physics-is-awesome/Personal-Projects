"""
Weak-form DG derivative operators (1D).

For a scalar field `u` on element `K=[a,b]`, the weak derivative coefficients
`q ≈ du/dx` satisfy

`∫_K q_i ϕ_i dx = -∫_K u (dϕ_i/dx) dx + n_R u*_R ϕ_i(x_R) + n_L u*_L ϕ_i(x_L)`,

with outward normals `n_L=-1`, `n_R=+1`.

Using the reference Legendre basis and affine mapping (`J=dx/dξ`), this becomes

`(M_phys q)_i = -∫_{-1}^{1} u(ξ) P_i'(ξ) dξ + u*_R P_i(1) - u*_L P_i(-1)`.
"""

"""
    weak_derivative_rhs!(rhs, coeffs, basis::LegendreBasis, rule::GaussLegendreRule,
                         ustar_left, ustar_right)

Assemble the weak-derivative RHS for one element:
`rhs_i = -∫_{-1}^{1} u(ξ) P_i'(ξ) dξ + u*_R P_i(1) - u*_L P_i(-1)`.
"""
function weak_derivative_rhs!(rhs::AbstractVector, coeffs::AbstractVector,
                              basis::LegendreBasis, rule::GaussLegendreRule,
                              ustar_left::Real, ustar_right::Real)
    n = npolys(basis)
    length(rhs) == n || throw(ArgumentError("rhs length mismatch"))
    length(coeffs) == n || throw(ArgumentError("coeffs length mismatch"))

    fill!(rhs, zero(eltype(rhs)))
    D = derivative_vandermonde(basis, rule.nodes) # D[q,i] = P_i'(xi_q)

    # Volume term: -∫ u(ξ) P_i'(ξ) dξ
    @inbounds for q in eachindex(rule.nodes)
        uq = evaluate_polynomial(coeffs, basis, rule.nodes[q])
        wq = rule.weights[q]
        for i in 1:n
            rhs[i] -= wq * uq * D[q, i]
        end
    end

    # Surface terms: + u*_R * P_i(1) - u*_L * P_i(-1)
    @inbounds for k in 0:(n - 1)
        i = k + 1
        rhs[i] += ustar_right * 1 - ustar_left * ((-1)^k)
    end
    return rhs
end

"""
    weak_derivative!(dq, coeffs, lm::LocalMassMatrix, basis::LegendreBasis,
                     rule::GaussLegendreRule, ustar_left, ustar_right)

Compute physical weak-derivative coefficients `dq` on one element.
"""
function weak_derivative!(dq::AbstractVector, coeffs::AbstractVector,
                          lm::LocalMassMatrix, basis::LegendreBasis,
                          rule::GaussLegendreRule,
                          ustar_left::Real, ustar_right::Real)
    weak_derivative_rhs!(dq, coeffs, basis, rule, ustar_left, ustar_right)
    ldiv!(lm.factor, dq)
    return dq
end

"""
    weak_derivative(coeffs, basis::LegendreBasis, rule::GaussLegendreRule,
                    elem::LineElement, ustar_left, ustar_right)

Convenience: assemble local mass matrix and return weak-derivative coefficients.
"""
function weak_derivative(coeffs::AbstractVector, basis::LegendreBasis,
                         rule::GaussLegendreRule, elem::LineElement,
                         ustar_left::Real, ustar_right::Real)
    lm = local_mass_matrix(basis, rule, elem)
    dq = zeros(promote_type(eltype(coeffs), eltype(rule.weights)), npolys(basis))
    weak_derivative!(dq, coeffs, lm, basis, rule, ustar_left, ustar_right)
    return dq
end
