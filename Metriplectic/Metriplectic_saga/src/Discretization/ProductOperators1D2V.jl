"""
Three-axis product DG operators on [`ProductDGSpace1D2V`](@ref): projection,
mass operators, face traces and lifting, broken gradients, and directional
discrete gradient matrices. All global operators use the `x`-fastest,
then `v1`, then `v2` cell ordering and element-major, local-mode-fastest global
DOF ordering.
"""

# ---------------------------------------------------------------------------
# Local tensor projection, mass, and global DOFs
# ---------------------------------------------------------------------------

function _product_scalar_type(space::ProductDGSpace1D2V)
    return promote_type(eltype(space.mesh.xmesh.vertices),
                        eltype(space.mesh.v1mesh.vertices),
                        eltype(space.mesh.v2mesh.vertices),
                        eltype(space.quadrature.weights))
end

"""
    project_l2!(coeffs, f, basis::TensorLegendreBasis3D, rule::TensorQuadratureRule3D,
                elem::ProductElement1D2V; method=:fast)

Compute the local modal L2 projection of `f(x,v1,v2)` on a 1D2V cell. The
default `:fast` path divides by the exact diagonal Legendre mass; `:dense`
solves the quadrature-assembled local tensor mass system by Cholesky.
"""
function project_l2!(coeffs::AbstractVector, f,
                     basis::TensorLegendreBasis3D,
                     rule::TensorQuadratureRule3D,
                     elem::ProductElement1D2V; method::Symbol=:fast)
    Np = npolys(basis)
    length(coeffs) == Np ||
        throw(ArgumentError("coeffs must have length $Np"))
    method in (:fast, :dense) ||
        throw(ArgumentError("projection method must be :fast or :dense, got :$method"))

    T = promote_type(eltype(coeffs), eltype(rule.weights),
                     typeof(float(jacobian_x(elem))),
                     typeof(float(jacobian_v1(elem))),
                     typeof(float(jacobian_v2(elem))))
    V = tensor_vandermonde(basis, rule)
    b = zeros(T, Np)
    Jx = jacobian_x(elem)
    Jv1 = jacobian_v1(elem)
    Jv2 = jacobian_v2(elem)
    meas = convert(T, Jx * Jv1 * Jv2)
    @inbounds for q in eachindex(rule.weights)
        ξ, η, ζ = rule.points[q]
        xq, v1q, v2q = product_reference_to_physical(elem, ξ, η, ζ)
        fq = convert(T, f(xq, v1q, v2q))
        wf = convert(T, rule.weights[q]) * meas * fq
        for m in 1:Np
            b[m] += wf * convert(T, V[q, m])
        end
    end

    if method === :fast
        d = tensor_mass_diagonal(basis, Jx, Jv1, Jv2)
        @inbounds for m in 1:Np
            coeffs[m] = b[m] / d[m]
        end
    else
        M = tensor_mass_matrix(basis, rule, Jx, Jv1, Jv2)
        F = cholesky(Symmetric(Matrix{T}(M)))
        ldiv!(F, b)
        @inbounds for m in 1:Np
            coeffs[m] = b[m]
        end
    end
    return coeffs
end

function project_l2(f, basis::TensorLegendreBasis3D,
                    rule::TensorQuadratureRule3D, elem::ProductElement1D2V;
                    method::Symbol=:fast)
    T = promote_type(eltype(rule.weights),
                     typeof(float(jacobian_x(elem))),
                     typeof(float(jacobian_v1(elem))),
                     typeof(float(jacobian_v2(elem))))
    coeffs = zeros(T, npolys(basis))
    return project_l2!(coeffs, f, basis, rule, elem; method=method)
end

"""
    project_field(f, space::ProductDGSpace1D2V; T=Float64, method=:fast)

Project a three-argument scalar function `f(x,v1,v2)` onto every phase-space
cell and return a [`ProductDGField1D2V`](@ref).
"""
function project_field(f, space::ProductDGSpace1D2V; T::Type{<:Real}=Float64,
                       method::Symbol=:fast)
    field = ProductDGField1D2V(space; T=T)
    c = zeros(T, ndofs_per_cell(space))
    for e in 1:ncells(space)
        el = phase_element(space, e)
        project_l2!(c, f, space.basis, space.quadrature, el; method=method)
        set_cell_coeffs!(field, e, c)
    end
    return field
end

"""
    global_dof(space::ProductDGSpace1D2V, e, m)

Global DOF index `(e - 1) * Np + m` for local tensor mode `m` on cell `e`.
"""
function global_dof(space::ProductDGSpace1D2V, e::Integer, m::Integer)
    1 <= e <= ncells(space) ||
        throw(ArgumentError("element index e=$e out of range 1:$(ncells(space))"))
    1 <= m <= ndofs_per_cell(space) ||
        throw(ArgumentError("local mode index m=$m out of range 1:$(ndofs_per_cell(space))"))
    return (e - 1) * ndofs_per_cell(space) + m
end

function global_dof_range(space::ProductDGSpace1D2V, e::Integer)
    1 <= e <= ncells(space) ||
        throw(ArgumentError("element index e=$e out of range 1:$(ncells(space))"))
    Np = ndofs_per_cell(space)
    return ((e - 1) * Np + 1):(e * Np)
end

function element_mass_matrix(space::ProductDGSpace1D2V, e::Integer)
    1 <= e <= ncells(space) ||
        throw(ArgumentError("element index e=$e out of range 1:$(ncells(space))"))
    el = phase_element(space, e)
    return tensor_mass_matrix(space.basis, space.quadrature,
                              jacobian_x(el), jacobian_v1(el), jacobian_v2(el))
end

"""
    global_mass_diagonal(space::ProductDGSpace1D2V)

Exact diagonal of the global 1D2V product DG mass matrix:
`h_x h_v1 h_v2 / ((2i+1)(2j+1)(2k+1))` for local mode `(i,j,k)`.
"""
function global_mass_diagonal(space::ProductDGSpace1D2V)
    Np = ndofs_per_cell(space)
    Ne = ncells(space)
    m1 = npolys(space.basis.basis1)
    m2 = npolys(space.basis.basis2)
    m3 = npolys(space.basis.basis3)
    T = _product_scalar_type(space)
    d = Vector{T}(undef, Np * Ne)
    @inbounds for e in 1:Ne
        ex, ev1, ev2 = cell_indices(space.mesh, e)
        hx = convert(T, element_length(element(xmesh(space.mesh), ex)))
        hv1 = convert(T, element_length(element(v1mesh(space.mesh), ev1)))
        hv2 = convert(T, element_length(element(v2mesh(space.mesh), ev2)))
        off = (e - 1) * Np
        for k in 0:(m3 - 1), j in 0:(m2 - 1), i in 0:(m1 - 1)
            m = i + m1 * (j + m2 * k) + 1
            d[off + m] = hx * hv1 * hv2 /
                         ((2i + 1) * (2j + 1) * (2k + 1))
        end
    end
    return d
end

function assemble_global_mass(space::ProductDGSpace1D2V)
    return spdiagm(0 => global_mass_diagonal(space))
end

"""
    assemble_global_mass_quadrature(space::ProductDGSpace1D2V)

Assemble the block-diagonal global mass matrix using local quadrature tensor
mass matrices. Dense local cross-checks only; not a production path.
"""
function assemble_global_mass_quadrature(space::ProductDGSpace1D2V)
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

function _check_product_mass_vectors(space::ProductDGSpace1D2V,
                                     y::AbstractVector, x::AbstractVector)
    N = ndofs_total(space)
    length(y) == N ||
        throw(DimensionMismatch("output vector has length $(length(y)); expected $N"))
    length(x) == N ||
        throw(DimensionMismatch("input vector has length $(length(x)); expected $N"))
    return nothing
end

function global_mass_apply!(y::AbstractVector, space::ProductDGSpace1D2V,
                            x::AbstractVector)
    _check_product_mass_vectors(space, y, x)
    d = global_mass_diagonal(space)
    @inbounds for i in eachindex(d)
        y[i] = d[i] * x[i]
    end
    return y
end

function global_mass_apply(space::ProductDGSpace1D2V, x::AbstractVector)
    T = promote_type(eltype(x), _product_scalar_type(space))
    y = Vector{T}(undef, ndofs_total(space))
    return global_mass_apply!(y, space, x)
end

function global_mass_solve!(x::AbstractVector, space::ProductDGSpace1D2V,
                            b::AbstractVector)
    _check_product_mass_vectors(space, b, x)
    d = global_mass_diagonal(space)
    @inbounds for i in eachindex(d)
        x[i] = b[i] / d[i]
    end
    return x
end

function global_mass_solve(space::ProductDGSpace1D2V, b::AbstractVector)
    T = promote_type(eltype(b), _product_scalar_type(space))
    x = Vector{T}(undef, ndofs_total(space))
    return global_mass_solve!(x, space, b)
end

# ---------------------------------------------------------------------------
# Three-direction face traces and weights
# ---------------------------------------------------------------------------

function _check_axis_1d2v(axis::Symbol)
    axis in (:x, :v1, :v2) ||
        throw(ArgumentError("1D2V axis must be :x, :v1, or :v2, got :$axis"))
    return axis
end

"""
    x_face_trace_matrices(basis::TensorLegendreBasis3D, rule::TensorQuadratureRule3D)

Tangential trace matrices on an `x`-face. Rows are ordered with `v1` fastest
and `v2` slowest. `Tplus` evaluates the low-`x` cell trace at `ξ=+1`;
`Tminus` evaluates the high-`x` cell trace at `ξ=-1`.
"""
function x_face_trace_matrices(basis::TensorLegendreBasis3D{T},
                               rule::TensorQuadratureRule3D{T}) where {T}
    m1 = npolys(basis.basis1)
    m2 = npolys(basis.basis2)
    m3 = npolys(basis.basis3)
    Np = m1 * m2 * m3
    V2 = vandermonde(basis.basis2, rule.nodes2)
    V3 = vandermonde(basis.basis3, rule.nodes3)
    n2, m2b = size(V2)
    n3, m3b = size(V3)
    (m2b == m2 && m3b == m3) ||
        throw(DimensionMismatch("basis and quadrature mismatch"))
    nq = n2 * n3
    Tplus = Matrix{T}(undef, nq, Np)
    Tminus = Matrix{T}(undef, nq, Np)
    @inbounds for k in 1:m3, j in 1:m2, i in 1:m1
        col = i + m1 * ((j - 1) + m2 * (k - 1))
        s = isodd(i - 1) ? -one(T) : one(T)
        row = 0
        for q3 in 1:n3, q2 in 1:n2
            row += 1
            v = V2[q2, j] * V3[q3, k]
            Tplus[row, col] = v
            Tminus[row, col] = s * v
        end
    end
    return Tplus, Tminus
end

"""
    v1_face_trace_matrices(basis::TensorLegendreBasis3D, rule::TensorQuadratureRule3D)

Tangential trace matrices on a `v1`-face. Rows are ordered with `x` fastest
and `v2` slowest.
"""
function v1_face_trace_matrices(basis::TensorLegendreBasis3D{T},
                                rule::TensorQuadratureRule3D{T}) where {T}
    m1 = npolys(basis.basis1)
    m2 = npolys(basis.basis2)
    m3 = npolys(basis.basis3)
    Np = m1 * m2 * m3
    V1 = vandermonde(basis.basis1, rule.nodes1)
    V3 = vandermonde(basis.basis3, rule.nodes3)
    n1, m1b = size(V1)
    n3, m3b = size(V3)
    (m1b == m1 && m3b == m3) ||
        throw(DimensionMismatch("basis and quadrature mismatch"))
    nq = n1 * n3
    Tplus = Matrix{T}(undef, nq, Np)
    Tminus = Matrix{T}(undef, nq, Np)
    @inbounds for k in 1:m3, j in 1:m2, i in 1:m1
        col = i + m1 * ((j - 1) + m2 * (k - 1))
        s = isodd(j - 1) ? -one(T) : one(T)
        row = 0
        for q3 in 1:n3, q1 in 1:n1
            row += 1
            v = V1[q1, i] * V3[q3, k]
            Tplus[row, col] = v
            Tminus[row, col] = s * v
        end
    end
    return Tplus, Tminus
end

"""
    v2_face_trace_matrices(basis::TensorLegendreBasis3D, rule::TensorQuadratureRule3D)

Tangential trace matrices on a `v2`-face. Rows are ordered with `x` fastest
and `v1` next.
"""
function v2_face_trace_matrices(basis::TensorLegendreBasis3D{T},
                                rule::TensorQuadratureRule3D{T}) where {T}
    m1 = npolys(basis.basis1)
    m2 = npolys(basis.basis2)
    m3 = npolys(basis.basis3)
    Np = m1 * m2 * m3
    V1 = vandermonde(basis.basis1, rule.nodes1)
    V2 = vandermonde(basis.basis2, rule.nodes2)
    n1, m1b = size(V1)
    n2, m2b = size(V2)
    (m1b == m1 && m2b == m2) ||
        throw(DimensionMismatch("basis and quadrature mismatch"))
    nq = n1 * n2
    Tplus = Matrix{T}(undef, nq, Np)
    Tminus = Matrix{T}(undef, nq, Np)
    @inbounds for k in 1:m3, j in 1:m2, i in 1:m1
        col = i + m1 * ((j - 1) + m2 * (k - 1))
        s = isodd(k - 1) ? -one(T) : one(T)
        row = 0
        for q2 in 1:n2, q1 in 1:n1
            row += 1
            v = V1[q1, i] * V2[q2, j]
            Tplus[row, col] = v
            Tminus[row, col] = s * v
        end
    end
    return Tplus, Tminus
end

x_face_trace_plus(basis::TensorLegendreBasis3D, rule::TensorQuadratureRule3D) =
    first(x_face_trace_matrices(basis, rule))
x_face_trace_minus(basis::TensorLegendreBasis3D, rule::TensorQuadratureRule3D) =
    last(x_face_trace_matrices(basis, rule))
v1_face_trace_plus(basis::TensorLegendreBasis3D, rule::TensorQuadratureRule3D) =
    first(v1_face_trace_matrices(basis, rule))
v1_face_trace_minus(basis::TensorLegendreBasis3D, rule::TensorQuadratureRule3D) =
    last(v1_face_trace_matrices(basis, rule))
v2_face_trace_plus(basis::TensorLegendreBasis3D, rule::TensorQuadratureRule3D) =
    first(v2_face_trace_matrices(basis, rule))
v2_face_trace_minus(basis::TensorLegendreBasis3D, rule::TensorQuadratureRule3D) =
    last(v2_face_trace_matrices(basis, rule))

function _axis_face_trace_matrices(basis::TensorLegendreBasis3D,
                                   rule::TensorQuadratureRule3D,
                                   axis::Symbol)
    _check_axis_1d2v(axis)
    axis === :x && return x_face_trace_matrices(basis, rule)
    axis === :v1 && return v1_face_trace_matrices(basis, rule)
    return v2_face_trace_matrices(basis, rule)
end

"""
    x_face_weights(rule::TensorQuadratureRule3D, elem::ProductElement1D2V)

Physical quadrature weights on an `x`-face: `J_v1 J_v2` times tangential
`v1,v2` weights, with `v1` fastest.
"""
function x_face_weights(rule::TensorQuadratureRule3D, elem::ProductElement1D2V)
    n2, n3 = length(rule.weights2), length(rule.weights3)
    T = promote_type(eltype(rule.weights), typeof(float(jacobian_v1(elem))),
                     typeof(float(jacobian_v2(elem))))
    w = Vector{T}(undef, n2 * n3)
    scale = convert(T, jacobian_v1(elem) * jacobian_v2(elem))
    row = 0
    @inbounds for q3 in 1:n3, q2 in 1:n2
        row += 1
        w[row] = scale * convert(T, rule.weights2[q2]) *
                 convert(T, rule.weights3[q3])
    end
    return w
end

"""
    v1_face_weights(rule::TensorQuadratureRule3D, elem::ProductElement1D2V)

Physical quadrature weights on a `v1`-face: `J_x J_v2` times tangential
`x,v2` weights, with `x` fastest.
"""
function v1_face_weights(rule::TensorQuadratureRule3D, elem::ProductElement1D2V)
    n1, n3 = length(rule.weights1), length(rule.weights3)
    T = promote_type(eltype(rule.weights), typeof(float(jacobian_x(elem))),
                     typeof(float(jacobian_v2(elem))))
    w = Vector{T}(undef, n1 * n3)
    scale = convert(T, jacobian_x(elem) * jacobian_v2(elem))
    row = 0
    @inbounds for q3 in 1:n3, q1 in 1:n1
        row += 1
        w[row] = scale * convert(T, rule.weights1[q1]) *
                 convert(T, rule.weights3[q3])
    end
    return w
end

"""
    v2_face_weights(rule::TensorQuadratureRule3D, elem::ProductElement1D2V)

Physical quadrature weights on a `v2`-face: `J_x J_v1` times tangential
`x,v1` weights, with `x` fastest.
"""
function v2_face_weights(rule::TensorQuadratureRule3D, elem::ProductElement1D2V)
    n1, n2 = length(rule.weights1), length(rule.weights2)
    T = promote_type(eltype(rule.weights), typeof(float(jacobian_x(elem))),
                     typeof(float(jacobian_v1(elem))))
    w = Vector{T}(undef, n1 * n2)
    scale = convert(T, jacobian_x(elem) * jacobian_v1(elem))
    row = 0
    @inbounds for q2 in 1:n2, q1 in 1:n1
        row += 1
        w[row] = scale * convert(T, rule.weights1[q1]) *
                 convert(T, rule.weights2[q2])
    end
    return w
end

function _axis_face_weights(rule::TensorQuadratureRule3D,
                            elem::ProductElement1D2V, axis::Symbol)
    _check_axis_1d2v(axis)
    axis === :x && return x_face_weights(rule, elem)
    axis === :v1 && return v1_face_weights(rule, elem)
    return v2_face_weights(rule, elem)
end

function x_face_traces(coeffs_minus::AbstractVector, coeffs_plus::AbstractVector,
                       basis::TensorLegendreBasis3D, rule::TensorQuadratureRule3D)
    Tplus, Tminus = x_face_trace_matrices(basis, rule)
    return (Tplus * coeffs_minus, Tminus * coeffs_plus)
end

function v1_face_traces(coeffs_minus::AbstractVector, coeffs_plus::AbstractVector,
                        basis::TensorLegendreBasis3D, rule::TensorQuadratureRule3D)
    Tplus, Tminus = v1_face_trace_matrices(basis, rule)
    return (Tplus * coeffs_minus, Tminus * coeffs_plus)
end

function v2_face_traces(coeffs_minus::AbstractVector, coeffs_plus::AbstractVector,
                        basis::TensorLegendreBasis3D, rule::TensorQuadratureRule3D)
    Tplus, Tminus = v2_face_trace_matrices(basis, rule)
    return (Tplus * coeffs_minus, Tminus * coeffs_plus)
end

# ---------------------------------------------------------------------------
# Volume broken gradients
# ---------------------------------------------------------------------------

"""
    reference_product_volume_gradient(basis::TensorLegendreBasis3D,
                                      rule::TensorQuadratureRule3D, axis)

Reference-cell matrix `∫ Φ_a ∂_{axis} Φ_b dξ dη dζ` in tensor mode ordering.
"""
function reference_product_volume_gradient(basis::TensorLegendreBasis3D,
                                           rule::TensorQuadratureRule3D,
                                           axis::Symbol)
    _check_axis_1d2v(axis)
    V = tensor_vandermonde(basis, rule)
    D = axis === :x ? tensor_derivative_vandermonde_x(basis, rule) :
        axis === :v1 ? tensor_derivative_vandermonde_v1(basis, rule) :
                       tensor_derivative_vandermonde_v2(basis, rule)
    w = rule.weights
    return V' * (w .* D)
end

"""
    local_volume_gradient_matrix(space::ProductDGSpace1D2V,
                                 elem::ProductElement1D2V, axis)

Local physical volume gradient block, including the two tangential Jacobians
and excluding the normal Jacobian absorbed into the physical derivative scale.
"""
function local_volume_gradient_matrix(space::ProductDGSpace1D2V,
                                      elem::ProductElement1D2V, axis::Symbol)
    _check_axis_1d2v(axis)
    Gref = reference_product_volume_gradient(space.basis, space.quadrature, axis)
    J = axis === :x ? jacobian_v1(elem) * jacobian_v2(elem) :
        axis === :v1 ? jacobian_x(elem) * jacobian_v2(elem) :
                       jacobian_x(elem) * jacobian_v1(elem)
    return J .* Gref
end

"""
    broken_gradient_matrix(space::ProductDGSpace1D2V, axis)

Assemble the global block-diagonal volume broken-gradient matrix for `axis`
in `(:x, :v1, :v2)`.
"""
function broken_gradient_matrix(space::ProductDGSpace1D2V, axis::Symbol)
    _check_axis_1d2v(axis)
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
        J = axis === :x ? jacobian_v1(el) * jacobian_v2(el) :
            axis === :v1 ? jacobian_x(el) * jacobian_v2(el) :
                           jacobian_x(el) * jacobian_v1(el)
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
# Face lifting and directional DG gradients
# ---------------------------------------------------------------------------

function _append_product_face_lifting_entries!(rows::Vector{Int},
                                               cols::Vector{Int},
                                               vals::Vector{T},
                                               space::ProductDGSpace1D2V,
                                               face::Union{PhaseInteriorFace,PhasePeriodicFace}) where {T}
    axis = face.axis
    _check_axis_1d2v(axis)
    Tplus, Tminus = _axis_face_trace_matrices(space.basis, space.quadrature, axis)
    el = phase_element(space, face.minus)
    w = _axis_face_weights(space.quadrature, el, axis)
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

function face_lifting_matrix(space::ProductDGSpace1D2V,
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

function face_lifting_matrix(space::ProductDGSpace1D2V, face::PhaseBoundaryFace)
    N = ndofs_total(space)
    T = _product_scalar_type(space)
    return sparse(Int[], Int[], T[], N, N)
end

function face_lifting_matrix(space::ProductDGSpace1D2V,
                             conn::ProductConnectivity1D2V, axis::Symbol)
    _check_axis_1d2v(axis)
    Np = ndofs_per_cell(space)
    N = Np * ncells(space)
    T = _product_scalar_type(space)
    rows = Int[]
    cols = Int[]
    vals = T[]
    if axis === :x
        for face in conn.xinterior
            _append_product_face_lifting_entries!(rows, cols, vals, space, face)
        end
        for face in conn.xperiodic
            _append_product_face_lifting_entries!(rows, cols, vals, space, face)
        end
    elseif axis === :v1
        for face in conn.v1interior
            _append_product_face_lifting_entries!(rows, cols, vals, space, face)
        end
        for face in conn.v1periodic
            _append_product_face_lifting_entries!(rows, cols, vals, space, face)
        end
    else
        for face in conn.v2interior
            _append_product_face_lifting_entries!(rows, cols, vals, space, face)
        end
        for face in conn.v2periodic
            _append_product_face_lifting_entries!(rows, cols, vals, space, face)
        end
    end
    return sparse(rows, cols, vals, N, N)
end

function face_lifting_matrix(space::ProductDGSpace1D2V,
                             conn::ProductConnectivity1D2V)
    return face_lifting_matrix(space, conn, :x) +
           face_lifting_matrix(space, conn, :v1) +
           face_lifting_matrix(space, conn, :v2)
end

function _product_mass_inverse_row_scale(space::ProductDGSpace1D2V,
                                         A::AbstractMatrix)
    d = global_mass_diagonal(space)
    return spdiagm(0 => 1 ./ d) * A
end

function lifting_matrix(space::ProductDGSpace1D2V,
                        face::Union{PhaseInteriorFace,PhasePeriodicFace,PhaseBoundaryFace})
    return _product_mass_inverse_row_scale(space, face_lifting_matrix(space, face))
end

function lifting_matrix(space::ProductDGSpace1D2V,
                        conn::ProductConnectivity1D2V, axis::Symbol)
    return _product_mass_inverse_row_scale(space,
        face_lifting_matrix(space, conn, axis))
end

function lifting_matrix(space::ProductDGSpace1D2V,
                        conn::ProductConnectivity1D2V)
    return _product_mass_inverse_row_scale(space,
        face_lifting_matrix(space, conn))
end

"""
    dg_gradient_matrix(space::ProductDGSpace1D2V, axis::Symbol,
                       conn::ProductConnectivity1D2V)

Assemble `D_axis = M^{-1}(G_axis^vol + R_axis^face)` for `axis` in
`(:x, :v1, :v2)`. Only faces normal to that axis enter the lifting. Boundary
faces carry zero lifting in this slice (homogeneous zero normal-flux
prototype).
"""
function dg_gradient_matrix(space::ProductDGSpace1D2V, axis::Symbol,
                            conn::ProductConnectivity1D2V)
    _check_axis_1d2v(axis)
    Q = broken_gradient_matrix(space, axis) +
        face_lifting_matrix(space, conn, axis)
    return _product_mass_inverse_row_scale(space, Q)
end

function dg_gradient_matrix(space::ProductDGSpace1D2V, axis::Symbol,
                            bc::ProductBoundaryConditions1D2V)
    conn = build_connectivity(space.mesh, bc)
    return dg_gradient_matrix(space, axis, conn)
end
