"""
Product-space projection, global mass operators, volume gradient blocks, face
lifting, and discrete-gradient helpers for the 1D1V tensor-product DG space.
"""

# ---------------------------------------------------------------------------
# Local tensor mass and projection
# ---------------------------------------------------------------------------

function _product_scalar_type(space::ProductDGSpace)
    return promote_type(eltype(space.mesh.xmesh.vertices),
                        eltype(space.mesh.vmesh.vertices),
                        eltype(space.quadrature.weights))
end

"""
    tensor_mass_diagonal(basis::TensorLegendreBasis, Jx, Jv)

Exact diagonal of the affine tensor Legendre mass matrix:
`M_{m(i,j),m(i,j)} = Jx*Jv * (2/(2i+1)) * (2/(2j+1))`.
"""
function tensor_mass_diagonal(basis::TensorLegendreBasis{T}, Jx::Real, Jv::Real) where {T}
    m1 = npolys(basis.basis1)
    m2 = npolys(basis.basis2)
    JxT = convert(T, Jx)
    JvT = convert(T, Jv)
    d = Vector{T}(undef, m1 * m2)
    @inbounds for j in 0:(m2 - 1)
        wj = T(2) / (2j + 1)
        for i in 0:(m1 - 1)
            m = j * m1 + i + 1
            wi = T(2) / (2i + 1)
            d[m] = JxT * JvT * wi * wj
        end
    end
    return d
end

"""
    project_l2!(coeffs, f, basis::TensorLegendreBasis, rule::TensorQuadratureRule,
                elem::ProductElement; method=:fast)

Compute the local tensor L2 projection of `f(x,v)` on `elem`.

The RHS is `b_m = ∑_q w_q J_x J_v f(x(ξ_q),v(η_q)) V[q,m]`. The default
`:fast` path divides by the exact diagonal Legendre mass; `method=:dense`
solves the dense tensor mass system via Cholesky. Both paths are retained as
cross-checks.
"""
function project_l2!(coeffs::AbstractVector, f,
                     basis::TensorLegendreBasis, rule::TensorQuadratureRule,
                     elem::ProductElement; method::Symbol=:fast)
    Np = npolys(basis)
    length(coeffs) == Np ||
        throw(ArgumentError("coeffs must have length $Np"))
    method in (:fast, :dense) ||
        throw(ArgumentError("projection method must be :fast or :dense, got :$method"))

    offset = promote_type(eltype(coeffs), eltype(rule.weights),
                          typeof(float(jacobian_x(elem))),
                          typeof(float(jacobian_v(elem))))
    V = tensor_vandermonde(basis, rule)
    b = zeros(offset, Np)
    Jx = jacobian_x(elem)
    Jv = jacobian_v(elem)
    meas = convert(offset, Jx * Jv)
    @inbounds for q in eachindex(rule.weights)
        ξ, η = rule.points[q]
        xq, vq = product_reference_to_physical(elem, ξ, η)
        fq = f(xq, vq)
        wf = convert(offset, rule.weights[q]) * meas * fq
        for m in 1:Np
            b[m] += wf * V[q, m]
        end
    end

    if method === :fast
        d = tensor_mass_diagonal(basis, Jx, Jv)
        @inbounds for m in 1:Np
            coeffs[m] = b[m] / d[m]
        end
    else
        M = tensor_mass_matrix(basis, rule, Jx, Jv)
        F = cholesky(Symmetric(Matrix{offset}(M)))
        ldiv!(F, b)
        @inbounds for m in 1:Np
            coeffs[m] = b[m]
        end
    end
    return coeffs
end

"""
    project_l2(f, basis::TensorLegendreBasis, rule::TensorQuadratureRule,
               elem::ProductElement; method=:fast)

Return local tensor L2 projection coefficients of `f(x,v)` on `elem`.
"""
function project_l2(f, basis::TensorLegendreBasis, rule::TensorQuadratureRule,
                    elem::ProductElement; method::Symbol=:fast)
    T = promote_type(eltype(rule.weights), typeof(float(jacobian_x(elem))),
                     typeof(float(jacobian_v(elem))))
    coeffs = zeros(T, npolys(basis))
    return project_l2!(coeffs, f, basis, rule, elem; method=method)
end

"""
    project_field(f, space::ProductDGSpace; T=Float64, method=:fast)

Project scalar function `f(x,v)` onto every phase-space cell of `space` and
return a `ProductDGField`.
"""
function project_field(f, space::ProductDGSpace; T::Type{<:Real}=Float64,
                       method::Symbol=:fast)
    field = ProductDGField(space; T=T)
    c = zeros(T, ndofs_per_cell(space))
    for e in 1:ncells(space)
        el = phase_element(space, e)
        project_l2!(c, f, space.basis, space.quadrature, el; method=method)
        set_cell_coeffs!(field, e, c)
    end
    return field
end

# ---------------------------------------------------------------------------
# Global DOF layout and block-diagonal mass
# ---------------------------------------------------------------------------

"""
    global_dof(space::ProductDGSpace, e, m)

Global DOF index `(e - 1) * Np + m` for local tensor mode `m` on linear cell
`e`.
"""
function global_dof(space::ProductDGSpace, e::Integer, m::Integer)
    1 <= e <= ncells(space) ||
        throw(ArgumentError("element index e=$e out of range 1:$(ncells(space))"))
    1 <= m <= ndofs_per_cell(space) ||
        throw(ArgumentError("local mode index m=$m out of range 1:$(ndofs_per_cell(space))"))
    return (e - 1) * ndofs_per_cell(space) + m
end

"""
    global_dof_range(space::ProductDGSpace, e)

Contiguous global DOF range belonging to element `e`.
"""
function global_dof_range(space::ProductDGSpace, e::Integer)
    1 <= e <= ncells(space) ||
        throw(ArgumentError("element index e=$e out of range 1:$(ncells(space))"))
    Np = ndofs_per_cell(space)
    return ((e - 1) * Np + 1):(e * Np)
end

"""
    element_mass_matrix(space::ProductDGSpace, e)

Local tensor mass matrix of phase-space cell `e` (including `J_x J_v`).
"""
function element_mass_matrix(space::ProductDGSpace, e::Integer)
    1 <= e <= ncells(space) ||
        throw(ArgumentError("element index e=$e out of range 1:$(ncells(space))"))
    el = phase_element(space, e)
    return tensor_mass_matrix(space.basis, space.quadrature,
                              jacobian_x(el), jacobian_v(el))
end

"""
    global_mass_diagonal(space::ProductDGSpace)

Exact diagonal of the global product DG mass matrix in the element-major
ordering: `h_x h_v / ((2i+1)(2j+1))` for local mode `m(i,j)`.
"""
function global_mass_diagonal(space::ProductDGSpace)
    Np = ndofs_per_cell(space)
    Ne = ncells(space)
    m1 = npolys(space.basis.basis1)
    m2 = npolys(space.basis.basis2)
    T = _product_scalar_type(space)
    d = Vector{T}(undef, Np * Ne)
    @inbounds for e in 1:Ne
        ex, ev = cell_indices(space.mesh, e)
        hx = convert(T, element_length(element(xmesh(space.mesh), ex)))
        hv = convert(T, element_length(element(vmesh(space.mesh), ev)))
        off = (e - 1) * Np
        for j in 0:(m2 - 1)
            for i in 0:(m1 - 1)
                m = j * m1 + i + 1
                d[off + m] = hx * hv / ((2i + 1) * (2j + 1))
            end
        end
    end
    return d
end

"""
    assemble_global_mass(space::ProductDGSpace)

Assemble the global product DG mass matrix as a sparse diagonal matrix on the
affine Legendre path.
"""
function assemble_global_mass(space::ProductDGSpace)
    return spdiagm(0 => global_mass_diagonal(space))
end

"""
    assemble_global_mass_quadrature(space::ProductDGSpace)

Assemble the product global mass matrix block-by-block using the local
quadrature tensor mass matrix. This is a dense-quadrature reference path used
to cross-check the diagonal fast path.
"""
function assemble_global_mass_quadrature(space::ProductDGSpace)
    Np = ndofs_per_cell(space)
    Ne = ncells(space)
    N = Np * Ne
    T = _product_scalar_type(space)
    rows = Int[]
    cols = Int[]
    vals = T[]
    @inbounds for e in 1:Ne
        M = element_mass_matrix(space, e)
        off = (e - 1) * Np
        for b in 1:Np, a in 1:Np
            val = convert(T, M[a, b])
            if !iszero(val)
                push!(rows, off + a)
                push!(cols, off + b)
                push!(vals, val)
            end
        end
    end
    return sparse(rows, cols, vals, N, N)
end

function _check_product_mass_vectors(space::ProductDGSpace,
                                     y::AbstractVector, x::AbstractVector)
    N = ndofs_total(space)
    length(y) == N ||
        throw(DimensionMismatch("output vector has length $(length(y)); expected $N"))
    length(x) == N ||
        throw(DimensionMismatch("input vector has length $(length(x)); expected $N"))
    return nothing
end

"""
    global_mass_apply!(y, space::ProductDGSpace, x)

Compute `y = M * x` using the exact diagonal product mass in `O(N)`.
"""
function global_mass_apply!(y::AbstractVector, space::ProductDGSpace,
                            x::AbstractVector)
    _check_product_mass_vectors(space, y, x)
    d = global_mass_diagonal(space)
    @inbounds for i in eachindex(d)
        y[i] = d[i] * x[i]
    end
    return y
end

"""
    global_mass_apply(space::ProductDGSpace, x)

Return `M * x`.
"""
function global_mass_apply(space::ProductDGSpace, x::AbstractVector)
    T = promote_type(eltype(x), _product_scalar_type(space))
    y = Vector{T}(undef, ndofs_total(space))
    return global_mass_apply!(y, space, x)
end

"""
    global_mass_solve!(x, space::ProductDGSpace, b)

Solve `M * x = b` in place using the exact diagonal scaling.
"""
function global_mass_solve!(x::AbstractVector, space::ProductDGSpace,
                            b::AbstractVector)
    _check_product_mass_vectors(space, b, x)
    d = global_mass_diagonal(space)
    @inbounds for i in eachindex(d)
        x[i] = b[i] / d[i]
    end
    return x
end

"""
    global_mass_solve(space::ProductDGSpace, b)

Return the solution of `M * x = b`.
"""
function global_mass_solve(space::ProductDGSpace, b::AbstractVector)
    T = promote_type(eltype(b), _product_scalar_type(space))
    x = Vector{T}(undef, ndofs_total(space))
    return global_mass_solve!(x, space, b)
end

# ---------------------------------------------------------------------------
# Volume broken-gradient blocks
# ---------------------------------------------------------------------------

function _check_product_axis(axis::Symbol)
    axis in (:x, :v) || throw(ArgumentError("axis must be :x or :v, got :$axis"))
    return axis
end

"""
    reference_product_volume_gradient(basis, rule, axis)

Reference-cell matrix `∫ Φ_a ∂_{ξ or η} Φ_b dξ dη` in tensor mode ordering.
"""
function reference_product_volume_gradient(basis::TensorLegendreBasis,
                                           rule::TensorQuadratureRule,
                                           axis::Symbol)
    _check_product_axis(axis)
    V = tensor_vandermonde(basis, rule)
    D = axis === :x ? tensor_derivative_vandermonde_x(basis, rule) :
                      tensor_derivative_vandermonde_y(basis, rule)
    w = rule.weights
    return V' * (w .* D)
end

"""
    local_volume_gradient_matrix(space::ProductDGSpace, elem::ProductElement, axis)

Local physical volume gradient block. Only the tangential Jacobian remains:
`J_v V' diag(w) D_x` for `axis=:x`, and `J_x V' diag(w) D_v` for `axis=:v`.
"""
function local_volume_gradient_matrix(space::ProductDGSpace,
                                      elem::ProductElement, axis::Symbol)
    _check_product_axis(axis)
    Gref = reference_product_volume_gradient(space.basis, space.quadrature, axis)
    J = axis === :x ? jacobian_v(elem) : jacobian_x(elem)
    return J .* Gref
end

"""
    broken_gradient_matrix(space::ProductDGSpace, axis)

Assemble the global block-diagonal broken-gradient volume matrix for `axis`
(`:x` or `:v`) in the element-major product DOF ordering.
"""
function broken_gradient_matrix(space::ProductDGSpace, axis::Symbol)
    _check_product_axis(axis)
    Np = ndofs_per_cell(space)
    Ne = ncells(space)
    N = Np * Ne
    T = _product_scalar_type(space)
    Gref = reference_product_volume_gradient(space.basis, space.quadrature, axis)
    rows = Int[]
    cols = Int[]
    vals = T[]
    @inbounds for e in 1:Ne
        el = phase_element(space, e)
        J = axis === :x ? jacobian_v(el) : jacobian_x(el)
        off = (e - 1) * Np
        for b in 1:Np, a in 1:Np
            val = convert(T, J * Gref[a, b])
            if !iszero(val)
                push!(rows, off + a)
                push!(cols, off + b)
                push!(vals, val)
            end
        end
    end
    return sparse(rows, cols, vals, N, N)
end

# ---------------------------------------------------------------------------
# Product face lifting and discrete gradients
# ---------------------------------------------------------------------------

function _append_product_face_lifting_entries!(rows::Vector{Int},
                                               cols::Vector{Int},
                                               vals::Vector{T},
                                               space::ProductDGSpace,
                                               face::Union{PhaseInteriorFace,PhasePeriodicFace}) where {T}
    axis = face.axis
    _check_product_axis(axis)
    Tplus, Tminus = axis === :x ?
        x_face_trace_matrices(space.basis, space.quadrature) :
        v_face_trace_matrices(space.basis, space.quadrature)
    el = phase_element(space, face.minus)
    w = axis === :x ? x_face_weights(space.quadrature, el) :
                      v_face_weights(space.quadrature, el)
    # R_LL = -1/2 T+ᵀ diag(w) T+, R_LR = +1/2 T+ᵀ diag(w) T-,
    # R_RL = -1/2 T-ᵀ diag(w) T+, R_RR = +1/2 T-ᵀ diag(w) T-.
    RLL = -T(0.5) .* (Tplus' * (w .* Tplus))
    RLR =  T(0.5) .* (Tplus' * (w .* Tminus))
    RRL = -T(0.5) .* (Tminus' * (w .* Tplus))
    RRR =  T(0.5) .* (Tminus' * (w .* Tminus))

    Np = ndofs_per_cell(space)
    offL = (face.minus - 1) * Np
    offR = (face.plus - 1) * Np
    @inbounds for b in 1:Np, a in 1:Np
        push!(rows, offL + a); push!(cols, offL + b); push!(vals, convert(T, RLL[a, b]))
        push!(rows, offL + a); push!(cols, offR + b); push!(vals, convert(T, RLR[a, b]))
        push!(rows, offR + a); push!(cols, offL + b); push!(vals, convert(T, RRL[a, b]))
        push!(rows, offR + a); push!(cols, offR + b); push!(vals, convert(T, RRR[a, b]))
    end
    return nothing
end

"""
    face_lifting_matrix(space::ProductDGSpace, face)

Single-face pre-mass-inverse lifting contribution `R^face` on a phase-space
face. The sign convention is `-∫_F ⟦w⟧ avg{τ} ds` with tangential face
measure (`J_v dv` for `x`-faces, `J_x dx` for `v`-faces).
"""
function face_lifting_matrix(space::ProductDGSpace,
                             face::Union{PhaseInteriorFace,PhasePeriodicFace})
    Np = ndofs_per_cell(space)
    N = Np * ncells(space)
    T = _product_scalar_type(space)
    rows = Int[]
    cols = Int[]
    vals = T[]
    _append_product_face_lifting_entries!(rows, cols, vals, space, face)
    return sparse(rows, cols, vals, N, N)
end

"""
    face_lifting_matrix(space::ProductDGSpace, face::PhaseBoundaryFace)

Boundary faces carry no lifting contribution in this slice (homogeneous zero
normal flux assumption); returns a zero sparse matrix.
"""
function face_lifting_matrix(space::ProductDGSpace, face::PhaseBoundaryFace)
    N = ndofs_total(space)
    T = _product_scalar_type(space)
    return sparse(Int[], Int[], T[], N, N)
end

"""
    face_lifting_matrix(space::ProductDGSpace, conn, axis::Symbol)
    face_lifting_matrix(space::ProductDGSpace, conn::ProductConnectivity)

Assemble the global pre-mass-inverse face lifting matrix for faces on `axis`
(or both axes when `axis` is omitted). Boundary faces are omitted.
"""
function face_lifting_matrix(space::ProductDGSpace, conn::ProductConnectivity,
                             axis::Symbol)
    _check_product_axis(axis)
    Np = ndofs_per_cell(space)
    N = Np * ncells(space)
    T = _product_scalar_type(space)
    rows = Int[]
    cols = Int[]
    vals = T[]
    if axis === :x
        @inbounds for face in conn.xinterior
            _append_product_face_lifting_entries!(rows, cols, vals, space, face)
        end
        @inbounds for face in conn.xperiodic
            _append_product_face_lifting_entries!(rows, cols, vals, space, face)
        end
    else
        @inbounds for face in conn.vinterior
            _append_product_face_lifting_entries!(rows, cols, vals, space, face)
        end
        @inbounds for face in conn.vperiodic
            _append_product_face_lifting_entries!(rows, cols, vals, space, face)
        end
    end
    return sparse(rows, cols, vals, N, N)
end

function face_lifting_matrix(space::ProductDGSpace, conn::ProductConnectivity)
    return face_lifting_matrix(space, conn, :x) +
           face_lifting_matrix(space, conn, :v)
end

function _product_mass_inverse_row_scale(space::ProductDGSpace, A::AbstractMatrix)
    d = global_mass_diagonal(space)
    return spdiagm(0 => 1 ./ d) * A
end

"""
    lifting_matrix(space::ProductDGSpace, face)

Return `M^{-1} R^face` for a single product face.
"""
function lifting_matrix(space::ProductDGSpace,
                        face::Union{PhaseInteriorFace,PhasePeriodicFace,PhaseBoundaryFace})
    return _product_mass_inverse_row_scale(space, face_lifting_matrix(space, face))
end

function lifting_matrix(space::ProductDGSpace, conn::ProductConnectivity,
                        axis::Symbol)
    return _product_mass_inverse_row_scale(space, face_lifting_matrix(space, conn, axis))
end

function lifting_matrix(space::ProductDGSpace, conn::ProductConnectivity)
    return _product_mass_inverse_row_scale(space, face_lifting_matrix(space, conn))
end

"""
    dg_gradient_matrix(space::ProductDGSpace, axis::Symbol,
                       conn::ProductConnectivity)

Assemble the directional product discrete gradient

`D_axis = M^{-1} (G_axis^vol + R_axis^face)`.

`axis=:x` uses only `x`-faces and `axis=:v` uses only `v`-faces.
"""
function dg_gradient_matrix(space::ProductDGSpace, axis::Symbol,
                            conn::ProductConnectivity)
    _check_product_axis(axis)
    Q = broken_gradient_matrix(space, axis) + face_lifting_matrix(space, conn, axis)
    return _product_mass_inverse_row_scale(space, Q)
end

function dg_gradient_matrix(space::ProductDGSpace, axis::Symbol,
                            bc::ProductBoundaryConditions)
    conn = build_connectivity(space.mesh, bc)
    return dg_gradient_matrix(space, axis, conn)
end
