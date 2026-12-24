"""
Face trace matrices, tangential quadrature weights, and face traces for the
1D1V tensor-product Legendre DG space.

For an `x`-face, traces live as functions of the tangential velocity coordinate
`η`; for a `v`-face they live as functions of `ξ`. The matrices here are the
single source of truth for jump/average, lifting, and numerical face fluxes.
"""

"""
    x_face_trace_matrices(basis::TensorLegendreBasis, rule::TensorQuadratureRule)

Return `(Tplus, Tminus)` for `x`-faces, each of size `(nq_v, Np)`:

- `Tplus[q, m(i,j)] = P_i(+1) P_j(η_q) = P_j(η_q)` (trace from the low-`x`
  cell at its high-`x` boundary);
- `Tminus[q, m(i,j)] = P_i(-1) P_j(η_q) = (-1)^i P_j(η_q)` (trace from the
  high-`x` cell at its low-`x` boundary).
"""
function x_face_trace_matrices(basis::TensorLegendreBasis{T},
                               rule::TensorQuadratureRule{T}) where {T}
    m1 = npolys(basis.basis1)
    m2 = npolys(basis.basis2)
    Np = m1 * m2
    V2 = vandermonde(basis.basis2, rule.nodes2)
    nqv, m2b = size(V2)
    m2b == m2 || throw(DimensionMismatch("basis and quadrature mismatch"))
    Tplus = Matrix{T}(undef, nqv, Np)
    Tminus = Matrix{T}(undef, nqv, Np)
    @inbounds for j in 1:m2
        for i in 1:m1
            col = (j - 1) * m1 + i
            s = isodd(i - 1) ? -one(T) : one(T)
            for q in 1:nqv
                v = V2[q, j]
                Tplus[q, col] = v
                Tminus[q, col] = s * v
            end
        end
    end
    return Tplus, Tminus
end

"""
    v_face_trace_matrices(basis::TensorLegendreBasis, rule::TensorQuadratureRule)

Return `(Tplus, Tminus)` for `v`-faces, each of size `(nq_x, Np)`:

- `Tplus[q, m(i,j)] = P_i(ξ_q)` (trace from the low-`v` cell at its high-`v`
  boundary);
- `Tminus[q, m(i,j)] = (-1)^j P_i(ξ_q)` (trace from the high-`v` cell at its
  low-`v` boundary).
"""
function v_face_trace_matrices(basis::TensorLegendreBasis{T},
                               rule::TensorQuadratureRule{T}) where {T}
    m1 = npolys(basis.basis1)
    m2 = npolys(basis.basis2)
    Np = m1 * m2
    V1 = vandermonde(basis.basis1, rule.nodes1)
    nqx, m1b = size(V1)
    m1b == m1 || throw(DimensionMismatch("basis and quadrature mismatch"))
    Tplus = Matrix{T}(undef, nqx, Np)
    Tminus = Matrix{T}(undef, nqx, Np)
    @inbounds for j in 1:m2
        s = isodd(j - 1) ? -one(T) : one(T)
        for i in 1:m1
            col = (j - 1) * m1 + i
            for q in 1:nqx
                v = V1[q, i]
                Tplus[q, col] = v
                Tminus[q, col] = s * v
            end
        end
    end
    return Tplus, Tminus
end

x_face_trace_plus(basis::TensorLegendreBasis, rule::TensorQuadratureRule) =
    first(x_face_trace_matrices(basis, rule))
x_face_trace_minus(basis::TensorLegendreBasis, rule::TensorQuadratureRule) =
    last(x_face_trace_matrices(basis, rule))
v_face_trace_plus(basis::TensorLegendreBasis, rule::TensorQuadratureRule) =
    first(v_face_trace_matrices(basis, rule))
v_face_trace_minus(basis::TensorLegendreBasis, rule::TensorQuadratureRule) =
    last(v_face_trace_matrices(basis, rule))

"""
    x_face_weights(rule::TensorQuadratureRule, elem::ProductElement)

Physical quadrature weights on an `x`-face: tangential Jacobian `J_v` times
the 1D `v` weights. The normal Jacobian `J_x` does not appear on a face.
"""
function x_face_weights(rule::TensorQuadratureRule, elem::ProductElement)
    return jacobian_v(elem) .* rule.weights2
end

"""
    v_face_weights(rule::TensorQuadratureRule, elem::ProductElement)

Physical quadrature weights on a `v`-face: tangential Jacobian `J_x` times
the 1D `x` weights.
"""
function v_face_weights(rule::TensorQuadratureRule, elem::ProductElement)
    return jacobian_x(elem) .* rule.weights1
end

"""
    x_face_traces(coeffs_minus, coeffs_plus, basis, rule)

Return tangential face trace vectors `(u_minus, u_plus)` on an `x`-face from
the low-`x` and high-`x` cell coefficient vectors.
"""
function x_face_traces(coeffs_minus::AbstractVector, coeffs_plus::AbstractVector,
                       basis::TensorLegendreBasis, rule::TensorQuadratureRule)
    Tplus, Tminus = x_face_trace_matrices(basis, rule)
    return (Tplus * coeffs_minus, Tminus * coeffs_plus)
end

"""
    v_face_traces(coeffs_minus, coeffs_plus, basis, rule)

Return tangential face trace vectors `(u_minus, u_plus)` on a `v`-face from
the low-`v` and high-`v` cell coefficient vectors.
"""
function v_face_traces(coeffs_minus::AbstractVector, coeffs_plus::AbstractVector,
                       basis::TensorLegendreBasis, rule::TensorQuadratureRule)
    Tplus, Tminus = v_face_trace_matrices(basis, rule)
    return (Tplus * coeffs_minus, Tminus * coeffs_plus)
end
