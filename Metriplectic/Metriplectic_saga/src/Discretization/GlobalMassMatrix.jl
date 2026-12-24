"""
Global 1D DG coefficient layout and block-diagonal mass operators.

The global coefficient vector is element-major. For a space with `Np` local
basis functions on each of `Ne` elements, the local mode `a` of element `e`
occupies position

    global_dof(space, e, a) = (e - 1) * Np + a,

so the global vector is `vec(coeffs)` when `coeffs` is the `Np × Ne`
coefficient matrix of a `DGField`.

For the affine Legendre basis the local mass matrix is diagonal,
`M^{(e)}_{aa} = (b_e - a_e) / (2a - 1)`. On this path, applying the global
mass matrix and solving with it are both `O(N)` diagonal scalings, and no
explicit matrix inverse is formed.
"""

"""
    global_dof(space::DGSpace, e, a)

Return the global DOF index of local basis function `a` on element `e`.
Global DOFs are ordered element-major, `(e - 1) * ndofs_per_cell(space) + a`.
"""
function global_dof(space::DGSpace, e::Integer, a::Integer)
    1 <= e <= ncells(space) ||
        throw(ArgumentError("element index e=$e out of range 1:$(ncells(space))"))
    1 <= a <= ndofs_per_cell(space) ||
        throw(ArgumentError("local mode index a=$a out of range 1:$(ndofs_per_cell(space))"))
    return (e - 1) * ndofs_per_cell(space) + a
end

"""
    global_dof_range(space::DGSpace, e)

Return the contiguous range of global DOF indices belonging to element `e`.
"""
function global_dof_range(space::DGSpace, e::Integer)
    1 <= e <= ncells(space) ||
        throw(ArgumentError("element index e=$e out of range 1:$(ncells(space))"))
    Np = ndofs_per_cell(space)
    return ((e - 1) * Np + 1):(e * Np)
end

"""
    to_global_vector(field::DGField)

Copy the coefficients of `field` into a 1D element-major global vector.
"""
function to_global_vector(field::DGField)
    return vec(copy(field.coeffs))
end

"""
    from_global_vector(space::DGSpace, v)

Construct a `DGField` on `space` from an element-major global coefficient
vector `v`. The vector is copied.
"""
function from_global_vector(space::DGSpace, v::AbstractVector{<:Real})
    N = ndofs_total(space)
    length(v) == N ||
        throw(ArgumentError("global vector has length $(length(v)); expected $N"))
    Np = ndofs_per_cell(space)
    Ne = ncells(space)
    coeffs = Matrix{eltype(v)}(undef, Np, Ne)
    @inbounds for e in 1:Ne
        off = (e - 1) * Np
        for a in 1:Np
            coeffs[a, e] = v[off + a]
        end
    end
    return DGField(coeffs, space.basis, space.mesh)
end

function _space_scalar_type(space::DGSpace)
    return promote_type(eltype(quadrature_nodes(space.quadrature)),
                        eltype(space.mesh.vertices))
end

"""
    global_mass_diagonal(space::DGSpace)

Return the diagonal of the global DG mass matrix as a length-`ndofs_total`
vector.

For `LegendreBasis` with `GaussLegendreRule` on affine elements this is the
exact analytical diagonal `h_e / (2a - 1)` for element width `h_e` and local
mode index `a = 1, ..., Np`. A quadrature-assembled fallback is used for other
basis/rule combinations.
"""
function global_mass_diagonal(space::DGSpace)
    Np = ndofs_per_cell(space)
    Ne = ncells(space)
    T = _space_scalar_type(space)
    d = zeros(T, Np * Ne)
    @inbounds for e in 1:Ne
        M = element_mass_matrix(space, e)
        off = (e - 1) * Np
        for a in 1:Np
            d[off + a] = convert(T, M[a, a])
        end
    end
    return d
end

function global_mass_diagonal(space::DGSpace{<:LegendreBasis,<:GaussLegendreRule})
    Np = ndofs_per_cell(space)
    Ne = ncells(space)
    T = _space_scalar_type(space)
    d = Vector{T}(undef, Np * Ne)
    @inbounds for e in 1:Ne
        h = convert(T, element_length(element(space.mesh, e)))
        off = (e - 1) * Np
        for a in 1:Np
            d[off + a] = h / (2a - 1)
        end
    end
    return d
end

"""
    assemble_global_mass(space::DGSpace)

Assemble the global block-diagonal DG mass matrix as a sparse matrix in the
element-major global DOF ordering.

On the affine Legendre path the result is exactly diagonal with entries
[`global_mass_diagonal`](@ref). A block-wise quadrature-assembled fallback is
provided for other basis/rule combinations.
"""
function assemble_global_mass(space::DGSpace)
    Np = ndofs_per_cell(space)
    Ne = ncells(space)
    N = Np * Ne
    T = _space_scalar_type(space)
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

function assemble_global_mass(space::DGSpace{<:LegendreBasis,<:GaussLegendreRule})
    return spdiagm(0 => global_mass_diagonal(space))
end

function _check_mass_vectors(space::DGSpace, y::AbstractVector, x::AbstractVector)
    N = ndofs_total(space)
    length(y) == N ||
        throw(DimensionMismatch("output vector has length $(length(y)); expected $N"))
    length(x) == N ||
        throw(DimensionMismatch("input vector has length $(length(x)); expected $N"))
    return nothing
end

"""
    global_mass_apply!(y, space::DGSpace, x)

Compute `y = M * x` in place for the global DG mass matrix `M`.
On the affine Legendre path this is the `O(N)` diagonal product.
"""
function global_mass_apply!(y::AbstractVector, space::DGSpace, x::AbstractVector)
    _check_mass_vectors(space, y, x)
    Np = ndofs_per_cell(space)
    @inbounds for e in 1:ncells(space)
        idx = ((e - 1) * Np + 1):(e * Np)
        M = element_mass_matrix(space, e)
        yb = M * x[idx]
        for (i, val) in enumerate(yb)
            y[idx[i]] = val
        end
    end
    return y
end

function global_mass_apply!(y::AbstractVector,
                            space::DGSpace{<:LegendreBasis,<:GaussLegendreRule},
                            x::AbstractVector)
    _check_mass_vectors(space, y, x)
    d = global_mass_diagonal(space)
    @inbounds for i in eachindex(d)
        y[i] = d[i] * x[i]
    end
    return y
end

"""
    global_mass_apply(space::DGSpace, x)

Return `M * x` for the global DG mass matrix `M`.
"""
function global_mass_apply(space::DGSpace, x::AbstractVector)
    T = promote_type(eltype(x), _space_scalar_type(space))
    y = Vector{T}(undef, ndofs_total(space))
    return global_mass_apply!(y, space, x)
end

"""
    global_mass_solve!(x, space::DGSpace, b)

Solve `M * x = b` in place for the global DG mass matrix `M`, storing the
result in `x`. On the affine Legendre path this is the `O(N)` diagonal solve
without forming an explicit inverse matrix.
"""
function global_mass_solve!(x::AbstractVector, space::DGSpace, b::AbstractVector)
    _check_mass_vectors(space, b, x)
    Np = ndofs_per_cell(space)
    @inbounds for e in 1:ncells(space)
        idx = ((e - 1) * Np + 1):(e * Np)
        lm = local_mass_matrix(space.basis, space.quadrature, element(space.mesh, e))
        mass_matrix_solve!(view(x, idx), lm, view(b, idx))
    end
    return x
end

function global_mass_solve!(x::AbstractVector,
                            space::DGSpace{<:LegendreBasis,<:GaussLegendreRule},
                            b::AbstractVector)
    _check_mass_vectors(space, b, x)
    d = global_mass_diagonal(space)
    @inbounds for i in eachindex(d)
        x[i] = b[i] / d[i]
    end
    return x
end

"""
    global_mass_solve(space::DGSpace, b)

Return the solution `x` of `M * x = b` for the global DG mass matrix `M`.
"""
function global_mass_solve(space::DGSpace, b::AbstractVector)
    T = promote_type(eltype(b), _space_scalar_type(space))
    x = Vector{T}(undef, ndofs_total(space))
    return global_mass_solve!(x, space, b)
end
