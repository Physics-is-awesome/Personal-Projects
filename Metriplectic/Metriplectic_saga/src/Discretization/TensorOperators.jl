"""
Tensor-product operators for 2D Legendre DG discretizations.
"""

"""
    tensor_mass_matrix(M1::AbstractMatrix, M2::AbstractMatrix)

2D tensor-product mass matrix for mode ordering `m = j*(n1) + i + 1`
(i fastest, dimension 1; j dimension 2).

Returns `kron(M2, M1)`.
"""
tensor_mass_matrix(M1::AbstractMatrix, M2::AbstractMatrix) = kron(M2, M1)

"""
    tensor_mass_matrix(basis::TensorLegendreBasis, rule::TensorQuadratureRule, J1::Real, J2::Real)

Assemble tensor mass matrix scaled by geometric factors `J1*J2`
(affine rectangular element with `dx/dξ=J1`, `dy/dη=J2`).
"""
function tensor_mass_matrix(basis::TensorLegendreBasis, rule::TensorQuadratureRule, J1::Real, J2::Real)
    r1 = GaussLegendreRule{eltype(rule.weights1)}(copy(rule.nodes1), copy(rule.weights1))
    r2 = GaussLegendreRule{eltype(rule.weights2)}(copy(rule.nodes2), copy(rule.weights2))
    M1ref = assemble_mass_matrix(basis.basis1, r1) # reference [-1,1]
    M2ref = assemble_mass_matrix(basis.basis2, r2)
    return kron(J2 .* M2ref, J1 .* M1ref)
end

"""
    tensor_mass_matrix(basis::TensorLegendreBasis, rule::TensorQuadratureRule)

Reference-element tensor mass matrix on `[-1,1]^2`.
"""
function tensor_mass_matrix(basis::TensorLegendreBasis, rule::TensorQuadratureRule)
    r1 = GaussLegendreRule{eltype(rule.weights1)}(copy(rule.nodes1), copy(rule.weights1))
    r2 = GaussLegendreRule{eltype(rule.weights2)}(copy(rule.nodes2), copy(rule.weights2))
    M1 = assemble_mass_matrix(basis.basis1, r1) # reference [-1,1]
    M2 = assemble_mass_matrix(basis.basis2, r2)
    return tensor_mass_matrix(M1, M2)
end

"""
    apply_tensor_mass(M1, M2, x)

Apply tensor mass matrix `kron(M2,M1)` to vector `x` without forming full 2D matrix.
`x` is ordered with dimension 1 fastest.
"""
function apply_tensor_mass(M1::AbstractMatrix, M2::AbstractMatrix, x::AbstractVector)
    n1 = size(M1, 2)
    n2 = size(M2, 2)
    length(x) == n1 * n2 || throw(ArgumentError("x length mismatch"))
    X = reshape(x, n1, n2)
    Y = M1 * X * transpose(M2)
    return vec(Y)
end
