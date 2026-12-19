"""
    LocalMassMatrix{T<:AbstractFloat, F}

Local element mass matrix with a reusable factorization for linear solves.

For basis functions `ϕ_i` on element `K`,
`M[i,j] = ∫_K ϕ_i(x) ϕ_j(x) dx`.

# Fields
- `matrix::Matrix{T}`: mass matrix (symmetric positive definite)
- `factor::F`: factorization used for solves (Cholesky)
"""
struct LocalMassMatrix{T<:AbstractFloat, F}
    matrix::Matrix{T}
    factor::F
end

"""
    assemble_mass_matrix(basis::LegendreBasis, rule::GaussLegendreRule, elem::LineElement)

Assemble the local DG mass matrix using quadrature:

`M[m+1,n+1] = ∫_K P_m(x) P_n(x) dx = ∑_q w_q * J * P_m(ξ_q) * P_n(ξ_q)`.

The quadrature rule must be sufficiently accurate for the polynomial degree of
the basis (for degree `p`, use at least `p+1` Gauss–Legendre points).
Returns a symmetric `Matrix`.
"""
function assemble_mass_matrix(basis::LegendreBasis, rule::GaussLegendreRule, elem::LineElement)
    T = promote_type(typeof(float(jacobian(elem))), eltype(rule.weights))
    n = npolys(basis)
    V = vandermonde(LegendreBasis(basis.degree; T=T), rule.nodes) # nq x n
    M = zeros(T, n, n)
    J = convert(T, jacobian(elem))
    @inbounds for q in eachindex(rule.nodes)
        wJ = convert(T, rule.weights[q]) * J
        for j in 1:n
            wj = wJ * V[q, j]
            for i in 1:j
                M[i, j] += wj * V[q, i]
            end
        end
    end
    # Symmetrize
    @inbounds for j in 1:n, i in (j + 1):n
        M[i, j] = M[j, i]
    end
    return M
end

"""
    assemble_mass_matrix(basis::LegendreBasis, rule::GaussLegendreRule)

Assemble the local mass matrix on the reference element `[-1, 1]`.
"""
function assemble_mass_matrix(basis::LegendreBasis, rule::GaussLegendreRule)
    T = eltype(rule.weights)
    return assemble_mass_matrix(basis, rule, LineElement(-one(T), one(T)))
end

"""
    local_mass_matrix(basis, rule, elem)

Construct a `LocalMassMatrix` with a reusable Cholesky factorization.
"""
function local_mass_matrix(basis::LegendreBasis, rule::GaussLegendreRule, elem::LineElement)
    M = assemble_mass_matrix(basis, rule, elem)
    F = cholesky(Symmetric(M))
    return LocalMassMatrix(Matrix{eltype(M)}(M), F)
end

function local_mass_matrix(basis::LegendreBasis, rule::GaussLegendreRule)
    T = eltype(rule.weights)
    return local_mass_matrix(basis, rule, LineElement(-one(T), one(T)))
end

"""
    mass_matrix_apply!(y, M, x)

Compute `y = M * x` (mass-matrix application).
"""
function mass_matrix_apply!(y::AbstractVector, M::AbstractMatrix, x::AbstractVector)
    mul!(y, M, x)
    return y
end

function mass_matrix_apply!(y::AbstractVector, lm::LocalMassMatrix, x::AbstractVector)
    return mass_matrix_apply!(y, lm.matrix, x)
end

"""
    mass_matrix_apply(M, x)

Return `M * x`.
"""
mass_matrix_apply(M::AbstractMatrix, x::AbstractVector) = M * x
mass_matrix_apply(lm::LocalMassMatrix, x::AbstractVector) = lm.matrix * x

"""
    mass_matrix_solve!(x, lm::LocalMassMatrix, b)

Solve the mass-matrix system `M * x = b` in place (stores result in `x`).
Uses the stored factorization; does not form an explicit inverse.
"""
function mass_matrix_solve!(x::AbstractVector, lm::LocalMassMatrix, b::AbstractVector)
    copyto!(x, b)
    ldiv!(lm.factor, x)
    return x
end

"""
    mass_matrix_solve(lm::LocalMassMatrix, b)

Solve `M * x = b` and return `x`.
"""
function mass_matrix_solve(lm::LocalMassMatrix, b::AbstractVector)
    x = copy(b)
    ldiv!(lm.factor, x)
    return x
end
