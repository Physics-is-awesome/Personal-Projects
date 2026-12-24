"""
    Mesh1D{T<:Real}

One-dimensional mesh represented by an ordered set of vertex coordinates.

The mesh defines `N = length(vertices)-1` affine line elements `[x_i, x_{i+1}]`.
Vertices must be finite and strictly increasing.

# Fields
- `vertices::Vector{T}`: vertex coordinates of length `N+1`
"""
struct Mesh1D{T<:Real}
    vertices::Vector{T}
    function Mesh1D{T}(vertices::Vector{T}) where {T<:Real}
        length(vertices) >= 2 || throw(ArgumentError("mesh must have at least 2 vertices (1 cell)"))
        all(isfinite, vertices) || throw(ArgumentError("mesh vertices must be finite"))
        for i in 1:(length(vertices) - 1)
            vertices[i] < vertices[i + 1] || throw(ArgumentError("mesh vertices must be strictly increasing"))
        end
        return new{T}(copy(vertices))
    end
end

Mesh1D(vertices::AbstractVector{T}) where {T<:Real} = Mesh1D{T}(collect(vertices))
function Mesh1D(vertices::AbstractVector)
    T = float(promote_type(eltype(vertices)))
    return Mesh1D{T}(collect(T, vertices))
end

"""
    uniform_mesh(a, b, ncells; T=Float64)

Construct a uniform `Mesh1D` on `[a, b]` with `ncells` cells.
"""
function uniform_mesh(a::Real, b::Real, ncells::Integer; T::Type{<:AbstractFloat}=Float64)
    ncells >= 1 || throw(ArgumentError("ncells must be >= 1, got $ncells"))
    aT, bT = convert(T, a), convert(T, b)
    bT > aT || throw(ArgumentError("domain endpoints must satisfy a < b"))
    verts = collect(range(aT, bT; length=ncells + 1))
    return Mesh1D{T}(verts)
end

"""
    ncells(mesh::Mesh1D)

Return the number of cells/elements.
"""
ncells(mesh::Mesh1D) = length(mesh.vertices) - 1

"""
    nvertices(mesh::Mesh1D)

Return the number of mesh vertices.
"""
nvertices(mesh::Mesh1D) = length(mesh.vertices)

vertices(mesh::Mesh1D) = mesh.vertices
domain(mesh::Mesh1D) = (first(mesh.vertices), last(mesh.vertices))

"""
    element(mesh::Mesh1D, i)

Return the `LineElement` for cell `i` (`1 <= i <= ncells(mesh)`).
"""
function element(mesh::Mesh1D, i::Integer)
    1 <= i <= ncells(mesh) || throw(BoundsError(mesh.vertices, i))
    return LineElement(mesh.vertices[i], mesh.vertices[i + 1])
end

"""
    elements(mesh::Mesh1D)

Return a vector of `LineElement`s for all cells in the mesh.
"""
function elements(mesh::Mesh1D{T}) where {T}
    els = Vector{LineElement{T}}(undef, ncells(mesh))
    @inbounds for i in 1:ncells(mesh)
        els[i] = LineElement(mesh.vertices[i], mesh.vertices[i + 1])
    end
    return els
end

"""
    cell_centers(mesh::Mesh1D)

Return cell center coordinates.
"""
function cell_centers(mesh::Mesh1D{T}) where {T}
    n = ncells(mesh)
    c = Vector{T}(undef, n)
    @inbounds for i in 1:n
        c[i] = (mesh.vertices[i] + mesh.vertices[i + 1]) / 2
    end
    return c
end

"""
    cell_widths(mesh::Mesh1D)

Return cell widths.
"""
function cell_widths(mesh::Mesh1D{T}) where {T}
    n = ncells(mesh)
    h = Vector{T}(undef, n)
    @inbounds for i in 1:n
        h[i] = mesh.vertices[i + 1] - mesh.vertices[i]
    end
    return h
end
