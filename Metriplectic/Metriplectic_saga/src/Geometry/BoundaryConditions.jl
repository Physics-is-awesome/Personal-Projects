"""
    AbstractBoundaryCondition

Abstract supertype for 1D boundary conditions.
"""
abstract type AbstractBoundaryCondition end

"""
    PeriodicBC <: AbstractBoundaryCondition

Periodic boundary condition. When used on both domain boundaries, the right
boundary of the last element connects to the left boundary of the first.
"""
struct PeriodicBC <: AbstractBoundaryCondition end

"""
    DirichletBC{T} <: AbstractBoundaryCondition

Dirichlet boundary condition with prescribed value `value`.
"""
struct DirichletBC{T} <: AbstractBoundaryCondition
    value::T
end

DirichletBC(value::Real) = DirichletBC{float(typeof(value))}(float(value))

"""
    NeumannBC{T} <: AbstractBoundaryCondition

Neumann boundary condition with prescribed flux/derivative value `flux`.
"""
struct NeumannBC{T} <: AbstractBoundaryCondition
    flux::T
end

NeumannBC(flux::Real) = NeumannBC{float(typeof(flux))}(float(flux))

"""
    OpenBC <: AbstractBoundaryCondition

Marker for a non-periodic boundary whose physical boundary condition is not
specified at the geometry level.
"""
struct OpenBC <: AbstractBoundaryCondition end

"""
    BoundaryConditions{L<:AbstractBoundaryCondition, R<:AbstractBoundaryCondition}

Boundary-condition pair for a 1D domain.

For periodic domains, both `left` and `right` must be `PeriodicBC`.
"""
struct BoundaryConditions{L<:AbstractBoundaryCondition, R<:AbstractBoundaryCondition}
    left::L
    right::R
    function BoundaryConditions{L,R}(left::L, right::R) where {L<:AbstractBoundaryCondition, R<:AbstractBoundaryCondition}
        lper = left isa PeriodicBC
        rper = right isa PeriodicBC
        (lper == rper) || throw(ArgumentError("periodic boundary condition must be applied on both sides"))
        return new{L,R}(left, right)
    end
end

BoundaryConditions(left::L, right::R) where {L<:AbstractBoundaryCondition, R<:AbstractBoundaryCondition} =
    BoundaryConditions{L,R}(left, right)

"""
    isperiodic(bc::BoundaryConditions)

Return true when both sides are periodic.
"""
isperiodic(::BoundaryConditions{PeriodicBC,PeriodicBC}) = true
isperiodic(::BoundaryConditions) = false

"""
    build_connectivity(mesh::Mesh1D, bc::BoundaryConditions)

Build face connectivity for `mesh` under boundary conditions `bc`.

Returns a `MeshConnectivity` containing interior faces, boundary faces, and
periodic faces (if periodic).
"""
function build_connectivity(mesh::Mesh1D, bc::BoundaryConditions)
    n = ncells(mesh)
    interior = InteriorFace[]
    sizehint!(interior, max(0, n - 1))
    @inbounds for i in 1:(n - 1)
        push!(interior, InteriorFace(i, i + 1))
    end

    boundary = BoundaryFace[]
    periodic = PeriodicFace[]

    if isperiodic(bc)
        push!(periodic, PeriodicFace(n, 1))
    else
        push!(boundary, BoundaryFace(1, :left))
        push!(boundary, BoundaryFace(n, :right))
    end

    return MeshConnectivity(interior, boundary, periodic)
end

"""
    build_connectivity(mesh::Mesh1D; periodic::Bool=false)

Build connectivity for `mesh`. By default creates two physical boundary faces.
Set `periodic=true` to connect the last and first elements with a periodic face.
"""
function build_connectivity(mesh::Mesh1D; periodic::Bool=false)
    bc = periodic ? BoundaryConditions(PeriodicBC(), PeriodicBC()) :
                    BoundaryConditions(OpenBC(), OpenBC())
    return build_connectivity(mesh, bc)
end
