"""
Differentiation operators for 1D Legendre DG discretizations.

This module distinguishes:
- **Basis derivative evaluation**: values of `P_k'(ξ)` at points.
- **Coefficient-space differentiation**: mapping coefficients of `u(ξ)=∑ c_k P_k(ξ)`
  to coefficients of `du/dξ=∑ d_k P_k(ξ)`.
- (Future) weak DG differentiation operators with numerical fluxes.

Only the first two are implemented in Phase I.
"""

"""
    reference_derivative_matrix(basis::LegendreBasis, nodes)

Return matrix `D` with `D[i,k+1] = P_k'(nodes[i])` (basis derivative evaluation
on the reference element). This maps coefficient vectors to pointwise reference
derivatives: `du/dξ(nodes[i]) = ∑_k D[i,k+1] * c[k+1]`.
"""
function reference_derivative_matrix(basis::LegendreBasis, nodes::AbstractVector)
    return derivative_vandermonde(basis, nodes)
end

function reference_derivative_matrix!(D::AbstractMatrix, basis::LegendreBasis, nodes::AbstractVector)
    return derivative_vandermonde!(D, basis, nodes)
end

"""
    physical_derivative_matrix(basis::LegendreBasis, nodes, elem::LineElement)

Return matrix `Dphys` such that `Dphys * coeffs` gives `du/dx` at mapped
physical points corresponding to reference `nodes`.

`Dphys = derivative_scale(elem) * Dref`.
"""
function physical_derivative_matrix(basis::LegendreBasis, nodes::AbstractVector, elem::LineElement)
    D = reference_derivative_matrix(basis, nodes)
    s = derivative_scale(elem)
    return s .* D
end

function physical_derivative_matrix!(D::AbstractMatrix, basis::LegendreBasis, nodes::AbstractVector, elem::LineElement)
    reference_derivative_matrix!(D, basis, nodes)
    s = derivative_scale(elem)
    @inbounds for i in eachindex(D)
        D[i] *= s
    end
    return D
end

"""
    differentiate_reference(coeffs, basis::LegendreBasis, nodes)

Evaluate reference derivative `du/dξ` at reference `nodes` for polynomial
`u(ξ)=∑ coeffs[k+1] P_k(ξ)`.
"""
function differentiate_reference(coeffs::AbstractVector, basis::LegendreBasis, nodes::AbstractVector)
    D = reference_derivative_matrix(basis, nodes)
    return D * coeffs
end

"""
    differentiate_physical(coeffs, basis::LegendreBasis, nodes, elem::LineElement)

Evaluate physical derivative `du/dx` at physical points corresponding to
reference `nodes`.
"""
function differentiate_physical(coeffs::AbstractVector, basis::LegendreBasis, nodes::AbstractVector, elem::LineElement)
    dref = differentiate_reference(coeffs, basis, nodes)
    return derivative_scale(elem) .* dref
end

"""
    derivative_coefficients!(dcoeffs, coeffs, basis::LegendreBasis)

Compute Legendre coefficients `dcoeffs` of the reference derivative
`du/dξ` from coefficients `coeffs` of `u`.

Uses the Legendre derivative recurrence:
`b_k = (2k+1) * (a_{k+1} + b_{k+2} / (2k+5))`, with `b_p = b_{p+1} = 0`,
where `a_k = coeffs[k+1]`, `b_k = dcoeffs[k+1]`.

`dcoeffs` must have length `npolys(basis)`. The highest coefficient is set to 0.
"""
function derivative_coefficients!(dcoeffs::AbstractVector, coeffs::AbstractVector, basis::LegendreBasis)
    n = npolys(basis)
    length(coeffs) == n || throw(ArgumentError("coeffs must have length $n"))
    length(dcoeffs) == n || throw(ArgumentError("dcoeffs must have length $n"))
    p = basis.degree
    fill!(dcoeffs, zero(eltype(dcoeffs)))

    if p == 0
        return dcoeffs
    end

    # b_{p-1} = (2p-1) * a_p
    @inbounds dcoeffs[p] = (2p - 1) * coeffs[p + 1] # index p corresponds to k=p-1
    if p >= 2
        @inbounds dcoeffs[p - 1] = (2p - 3) * coeffs[p] # k=p-2
    end
    # k from p-3 down to 0
    @inbounds for k in (p - 3):-1:0
        # b_k = (2k+1) * (a_{k+1} + b_{k+2}/(2k+5))
        dcoeffs[k + 1] = (2k + 1) * (coeffs[k + 2] + dcoeffs[k + 3] / (2k + 5))
    end
    # dcoeffs has length p+1 but derivative is degree p-1; top coeff is already zero
    @inbounds dcoeffs[p + 1] = zero(eltype(dcoeffs))
    return dcoeffs
end

"""
    derivative_coefficients(coeffs, basis::LegendreBasis)

Return Legendre coefficients of `du/dξ`.
"""
function derivative_coefficients(coeffs::AbstractVector, basis::LegendreBasis)
    dcoeffs = similar(coeffs)
    derivative_coefficients!(dcoeffs, coeffs, basis)
    return dcoeffs
end

"""
    derivative_coefficients_physical!(dcoeffs, coeffs, basis::LegendreBasis, elem::LineElement)

Compute coefficients of the physical derivative `du/dx` in the reference
Legendre basis. For an affine element this is `derivative_scale(elem)` times
the reference derivative coefficients.
"""
function derivative_coefficients_physical!(dcoeffs::AbstractVector, coeffs::AbstractVector,
                                           basis::LegendreBasis, elem::LineElement)
    derivative_coefficients!(dcoeffs, coeffs, basis)
    s = derivative_scale(elem)
    @inbounds for i in eachindex(dcoeffs)
        dcoeffs[i] *= s
    end
    return dcoeffs
end

function derivative_coefficients_physical(coeffs::AbstractVector, basis::LegendreBasis, elem::LineElement)
    dcoeffs = similar(coeffs)
    derivative_coefficients_physical!(dcoeffs, coeffs, basis, elem)
    return dcoeffs
end
