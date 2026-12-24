"""
    InteriorFace

Connectivity information for an interior face shared by two adjacent 1D elements.

`left` is the element index on the negative/x-left side of the face, and
`right` is the element index on the positive/x-right side. The face corresponds
to the right boundary (`ξ = +1`) of `left` and the left boundary (`ξ = -1`) of
`right`.
"""
struct InteriorFace
    left::Int
    right::Int
    function InteriorFace(left::Integer, right::Integer)
        left >= 1 || throw(ArgumentError("left element index must be >= 1"))
        right >= 1 || throw(ArgumentError("right element index must be >= 1"))
        left != right || throw(ArgumentError("interior face must connect two distinct elements"))
        return new(Int(left), Int(right))
    end
end

"""
    BoundaryFace

A boundary face of a 1D mesh.

`side` is `:left` (domain minimum, reference `ξ = -1` of element 1) or
`:right` (domain maximum, reference `ξ = +1` of last element).
"""
struct BoundaryFace
    element::Int
    side::Symbol
    function BoundaryFace(element::Integer, side::Symbol)
        element >= 1 || throw(ArgumentError("element index must be >= 1"))
        side in (:left, :right) || throw(ArgumentError("boundary side must be :left or :right, got $side"))
        return new(Int(element), side)
    end
end

"""
    PeriodicFace

Face connecting the right boundary of the last element to the left boundary of
the first element under periodic boundary conditions.
"""
struct PeriodicFace
    left::Int   # last element (right boundary)
    right::Int  # first element (left boundary)
    function PeriodicFace(left::Integer, right::Integer)
        left >= 1 || throw(ArgumentError("left element index must be >= 1"))
        right >= 1 || throw(ArgumentError("right element index must be >= 1"))
        return new(Int(left), Int(right))
    end
end

"""
    MeshConnectivity

Face connectivity for a 1D mesh.

- `interior`: adjacent element interfaces
- `boundary`: physical boundary faces (empty when periodic)
- `periodic`: periodic wrap-around faces (empty when not periodic)
"""
struct MeshConnectivity
    interior::Vector{InteriorFace}
    boundary::Vector{BoundaryFace}
    periodic::Vector{PeriodicFace}
end

"""
    interior_faces(conn::MeshConnectivity)
"""
interior_faces(conn::MeshConnectivity) = conn.interior

"""
    boundary_faces(conn::MeshConnectivity)
"""
boundary_faces(conn::MeshConnectivity) = conn.boundary

"""
    periodic_faces(conn::MeshConnectivity)
"""
periodic_faces(conn::MeshConnectivity) = conn.periodic

"""
    nfaces(conn::MeshConnectivity)

Total number of faces (interior + boundary + periodic).
"""
nfaces(conn::MeshConnectivity) = length(conn.interior) + length(conn.boundary) + length(conn.periodic)
