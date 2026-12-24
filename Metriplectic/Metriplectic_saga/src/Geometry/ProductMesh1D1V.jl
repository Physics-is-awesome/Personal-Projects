"""
    ProductMesh1D1V{T<:Real}

Genuine 1D1V phase-space product mesh formed from two affine 1D axis meshes.

Elements are rectangles
`K_{e_x,e_v} = [x_{e_x},x_{e_x+1}] × [v_{e_v},v_{e_v+1}]`.

Cells are linearized with `e_x` fastest:
`e(e_x,e_v) = (e_v - 1) * N_x + e_x`, matching the tensor-product quadrature
and tensor Legendre mode ordering.
"""
struct ProductMesh1D1V{T<:Real}
    xmesh::Mesh1D{T}
    vmesh::Mesh1D{T}
    function ProductMesh1D1V{T}(xmesh::Mesh1D{T}, vmesh::Mesh1D{T}) where {T<:Real}
        return new{T}(xmesh, vmesh)
    end
end

function ProductMesh1D1V(xmesh::Mesh1D{Tx}, vmesh::Mesh1D{Tv}) where {Tx,Tv}
    T = float(promote_type(Tx, Tv))
    xm = xmesh isa Mesh1D{T} ? xmesh : Mesh1D{T}(collect(T, vertices(xmesh)))
    vm = vmesh isa Mesh1D{T} ? vmesh : Mesh1D{T}(collect(T, vertices(vmesh)))
    return ProductMesh1D1V{T}(xm, vm)
end

"""
    uniform_product_mesh(xa, xb, Nx, va, vb, Nv; T=Float64)

Construct a uniform `ProductMesh1D1V` on `[xa,xb] × [va,vb]`.
"""
function uniform_product_mesh(xa::Real, xb::Real, Nx::Integer,
                              va::Real, vb::Real, Nv::Integer;
                              T::Type{<:AbstractFloat}=Float64)
    return ProductMesh1D1V(uniform_mesh(xa, xb, Nx; T=T),
                           uniform_mesh(va, vb, Nv; T=T))
end

xmesh(mesh::ProductMesh1D1V) = mesh.xmesh
vmesh(mesh::ProductMesh1D1V) = mesh.vmesh
ncells_x(mesh::ProductMesh1D1V) = ncells(mesh.xmesh)
ncells_v(mesh::ProductMesh1D1V) = ncells(mesh.vmesh)
ncells(mesh::ProductMesh1D1V) = ncells_x(mesh) * ncells_v(mesh)

"""
    cell_index(mesh::ProductMesh1D1V, ex, ev)

Return the linear cell index for axis cell indices `(ex, ev)` with `ex`
fastest.
"""
function cell_index(mesh::ProductMesh1D1V, ex::Integer, ev::Integer)
    1 <= ex <= ncells_x(mesh) ||
        throw(ArgumentError("x cell index ex=$ex out of range 1:$(ncells_x(mesh))"))
    1 <= ev <= ncells_v(mesh) ||
        throw(ArgumentError("v cell index ev=$ev out of range 1:$(ncells_v(mesh))"))
    return (ev - 1) * ncells_x(mesh) + ex
end

"""
    cell_indices(mesh::ProductMesh1D1V, e)

Inverse linearization of cell index `e`: returns `(ex, ev)`.
"""
function cell_indices(mesh::ProductMesh1D1V, e::Integer)
    1 <= e <= ncells(mesh) ||
        throw(ArgumentError("cell index e=$e out of range 1:$(ncells(mesh))"))
    Nx = ncells_x(mesh)
    return (mod(e - 1, Nx) + 1, fld(e - 1, Nx) + 1)
end

"""
    ProductElement{T<:Real}

Affine rectangular phase-space element `[a_x,b_x] × [a_v,b_v]`.
"""
struct ProductElement{T<:Real}
    x::LineElement{T}
    v::LineElement{T}
    function ProductElement{T}(x::LineElement{T}, v::LineElement{T}) where {T<:Real}
        return new{T}(x, v)
    end
end

function ProductElement(x::LineElement{Tx}, v::LineElement{Tv}) where {Tx,Tv}
    T = promote_type(Tx, Tv)
    xe = x isa LineElement{T} ? x : LineElement{T}(convert(T, x.a), convert(T, x.b))
    ve = v isa LineElement{T} ? v : LineElement{T}(convert(T, v.a), convert(T, v.b))
    return ProductElement{T}(xe, ve)
end

"""
    phase_element(mesh::ProductMesh1D1V, ex, ev)
    phase_element(mesh::ProductMesh1D1V, e)

Return the `ProductElement` for axis cell indices `(ex,ev)` or linear cell `e`.
"""
function phase_element(mesh::ProductMesh1D1V, ex::Integer, ev::Integer)
    return ProductElement(element(mesh.xmesh, ex), element(mesh.vmesh, ev))
end

function phase_element(mesh::ProductMesh1D1V, e::Integer)
    ex, ev = cell_indices(mesh, e)
    return phase_element(mesh, ex, ev)
end

jacobian_x(elem::ProductElement) = jacobian(elem.x)
jacobian_v(elem::ProductElement) = jacobian(elem.v)
element_length_x(elem::ProductElement) = element_length(elem.x)
element_length_v(elem::ProductElement) = element_length(elem.v)
element_volume(elem::ProductElement) = element_length(elem.x) * element_length(elem.v)

"""
    product_reference_to_physical(elem::ProductElement, ξ, η)

Map reference coordinates `(ξ,η) ∈ [-1,1]^2` to physical `(x,v)` using the
independent affine maps on the two axes.
"""
function product_reference_to_physical(elem::ProductElement, ξ::Real, η::Real)
    return (reference_to_physical(elem.x, ξ), reference_to_physical(elem.v, η))
end

"""
    product_physical_to_reference(elem::ProductElement, x, v)

Inverse map from physical `(x,v)` to reference `(ξ,η)`.
"""
function product_physical_to_reference(elem::ProductElement, x::Real, v::Real)
    return (physical_to_reference(elem.x, x), physical_to_reference(elem.v, v))
end

"""
    ProductBoundaryConditions{x,v}

Independent 1D boundary-condition pairs for the `x` and `v` axes.
Each axis is periodic on both sides or on neither side.
"""
struct ProductBoundaryConditions{Lx,Rx,Lv,Rv}
    x::BoundaryConditions{Lx,Rx}
    v::BoundaryConditions{Lv,Rv}
    function ProductBoundaryConditions(x::BoundaryConditions{Lx,Rx},
                                       v::BoundaryConditions{Lv,Rv}) where {Lx,Rx,Lv,Rv}
        return new{Lx,Rx,Lv,Rv}(x, v)
    end
end

"""
    ProductBoundaryConditions(; xperiodic=false, vperiodic=false)

Convenience constructor for uniform open or periodic axis conditions.
"""
function ProductBoundaryConditions(; xperiodic::Bool=false, vperiodic::Bool=false)
    xbc = xperiodic ? BoundaryConditions(PeriodicBC(), PeriodicBC()) :
                      BoundaryConditions(OpenBC(), OpenBC())
    vbc = vperiodic ? BoundaryConditions(PeriodicBC(), PeriodicBC()) :
                      BoundaryConditions(OpenBC(), OpenBC())
    return ProductBoundaryConditions(xbc, vbc)
end

axis_periodic(bc::ProductBoundaryConditions, axis::Symbol) =
    axis === :x ? isperiodic(bc.x) :
    axis === :v ? isperiodic(bc.v) :
    throw(ArgumentError("axis must be :x or :v, got :$axis"))

"""
    PhaseInteriorFace

Interior phase-space face shared by adjacent cells along `axis` (`:x` or
`:v`). `minus` is the low-coordinate cell and `plus` the high-coordinate cell
in the linear cell ordering.
"""
struct PhaseInteriorFace
    axis::Symbol
    minus::Int
    plus::Int
    function PhaseInteriorFace(axis::Symbol, minus::Integer, plus::Integer)
        axis in (:x, :v, :v1, :v2) ||
            throw(ArgumentError("face axis must be :x, :v, :v1, or :v2, got :$axis"))
        minus >= 1 || throw(ArgumentError("minus cell index must be >= 1"))
        plus >= 1 || throw(ArgumentError("plus cell index must be >= 1"))
        minus != plus || throw(ArgumentError("interior face must connect distinct cells"))
        if axis === :x
            plus == minus + 1 ||
                throw(ArgumentError("x-interior face requires plus == minus + 1 in x-fastest ordering"))
        else
            plus > minus ||
                throw(ArgumentError("v-interior face requires plus > minus in x-fastest ordering"))
        end
        return new(axis, Int(minus), Int(plus))
    end
end

"""
    PhasePeriodicFace

Periodic wrap face along `axis`, connecting the high-coordinate end cell
(`minus`) back to the low-coordinate start cell (`plus`). On a single-cell
periodic axis `minus == plus` is allowed.
"""
struct PhasePeriodicFace
    axis::Symbol
    minus::Int
    plus::Int
    function PhasePeriodicFace(axis::Symbol, minus::Integer, plus::Integer)
        axis in (:x, :v, :v1, :v2) ||
            throw(ArgumentError("face axis must be :x, :v, :v1, or :v2, got :$axis"))
        minus >= 1 || throw(ArgumentError("minus cell index must be >= 1"))
        plus >= 1 || throw(ArgumentError("plus cell index must be >= 1"))
        minus >= plus ||
            throw(ArgumentError("periodic wrap face requires minus >= plus in x-fastest ordering"))
        return new(axis, Int(minus), Int(plus))
    end
end

"""
    PhaseBoundaryFace

Physical boundary face at the low or high end of `axis` on a nonperiodic
phase-space mesh.
"""
struct PhaseBoundaryFace
    axis::Symbol
    element::Int
    side::Symbol
    function PhaseBoundaryFace(axis::Symbol, element::Integer, side::Symbol)
        axis in (:x, :v, :v1, :v2) ||
            throw(ArgumentError("face axis must be :x, :v, :v1, or :v2, got :$axis"))
        element >= 1 || throw(ArgumentError("boundary face element index must be >= 1"))
        side in (:low, :high) ||
            throw(ArgumentError("boundary face side must be :low or :high, got :$side"))
        return new(axis, Int(element), side)
    end
end

const AnyPhaseFace = Union{PhaseInteriorFace,PhasePeriodicFace,PhaseBoundaryFace}

axis(face::AnyPhaseFace) = face.axis

"""
    ProductConnectivity

Face connectivity of a 1D1V product mesh. The six vectors are kept separate
so assembly never guesses whether a face is an `x`-face or a `v`-face.
"""
struct ProductConnectivity
    xinterior::Vector{PhaseInteriorFace}
    xperiodic::Vector{PhasePeriodicFace}
    xboundary::Vector{PhaseBoundaryFace}
    vinterior::Vector{PhaseInteriorFace}
    vperiodic::Vector{PhasePeriodicFace}
    vboundary::Vector{PhaseBoundaryFace}
    function ProductConnectivity(xinterior::Vector{PhaseInteriorFace},
                                 xperiodic::Vector{PhasePeriodicFace},
                                 xboundary::Vector{PhaseBoundaryFace},
                                 vinterior::Vector{PhaseInteriorFace},
                                 vperiodic::Vector{PhasePeriodicFace},
                                 vboundary::Vector{PhaseBoundaryFace})
        all(f -> f.axis === :x, xinterior) ||
            throw(ArgumentError("xinterior contains a non-x face"))
        all(f -> f.axis === :x, xperiodic) ||
            throw(ArgumentError("xperiodic contains a non-x face"))
        all(f -> f.axis === :x, xboundary) ||
            throw(ArgumentError("xboundary contains a non-x face"))
        all(f -> f.axis === :v, vinterior) ||
            throw(ArgumentError("vinterior contains a non-v face"))
        all(f -> f.axis === :v, vperiodic) ||
            throw(ArgumentError("vperiodic contains a non-v face"))
        all(f -> f.axis === :v, vboundary) ||
            throw(ArgumentError("vboundary contains a non-v face"))
        return new(xinterior, xperiodic, xboundary, vinterior, vperiodic, vboundary)
    end
end

"""
    build_connectivity(mesh::ProductMesh1D1V, bc::ProductBoundaryConditions)

Build phase-space face connectivity for a product mesh with independent axis
boundary conditions.

Ordering is deterministic:
- `x`-faces: interior faces ordered by `e_v` outer and `e_x` inner, followed by
  periodic or boundary `x`-faces in the same order;
- `v`-faces: interior faces ordered by `e_x` outer and `e_v` inner, followed by
  periodic or boundary `v`-faces in the same order.
"""
function build_connectivity(mesh::ProductMesh1D1V, bc::ProductBoundaryConditions)
    Nx = ncells_x(mesh)
    Nv = ncells_v(mesh)

    xinterior = PhaseInteriorFace[]
    xperiodic = PhasePeriodicFace[]
    xboundary = PhaseBoundaryFace[]
    vinterior = PhaseInteriorFace[]
    vperiodic = PhasePeriodicFace[]
    vboundary = PhaseBoundaryFace[]

    sizehint!(xinterior, max(0, Nx - 1) * Nv)
    sizehint!(vinterior, max(0, Nv - 1) * Nx)

    # x-axis interior faces, ev outer / ex inner.
    @inbounds for ev in 1:Nv
        for ex in 1:(Nx - 1)
            minus = cell_index(mesh, ex, ev)
            plus = cell_index(mesh, ex + 1, ev)
            push!(xinterior, PhaseInteriorFace(:x, minus, plus))
        end
    end
    if isperiodic(bc.x)
        sizehint!(xperiodic, Nv)
        @inbounds for ev in 1:Nv
            minus = cell_index(mesh, Nx, ev)
            plus = cell_index(mesh, 1, ev)
            push!(xperiodic, PhasePeriodicFace(:x, minus, plus))
        end
    else
        sizehint!(xboundary, 2 * Nv)
        @inbounds for ev in 1:Nv
            push!(xboundary, PhaseBoundaryFace(:x, cell_index(mesh, 1, ev), :low))
            push!(xboundary, PhaseBoundaryFace(:x, cell_index(mesh, Nx, ev), :high))
        end
    end

    # v-axis interior faces, ex outer / ev inner.
    @inbounds for ex in 1:Nx
        for ev in 1:(Nv - 1)
            minus = cell_index(mesh, ex, ev)
            plus = cell_index(mesh, ex, ev + 1)
            push!(vinterior, PhaseInteriorFace(:v, minus, plus))
        end
    end
    if isperiodic(bc.v)
        sizehint!(vperiodic, Nx)
        @inbounds for ex in 1:Nx
            minus = cell_index(mesh, ex, Nv)
            plus = cell_index(mesh, ex, 1)
            push!(vperiodic, PhasePeriodicFace(:v, minus, plus))
        end
    else
        sizehint!(vboundary, 2 * Nx)
        @inbounds for ex in 1:Nx
            push!(vboundary, PhaseBoundaryFace(:v, cell_index(mesh, ex, 1), :low))
            push!(vboundary, PhaseBoundaryFace(:v, cell_index(mesh, ex, Nv), :high))
        end
    end

    return ProductConnectivity(xinterior, xperiodic, xboundary,
                               vinterior, vperiodic, vboundary)
end

"""
    xfaces(conn::ProductConnectivity)
    vfaces(conn::ProductConnectivity)

Return all phase faces belonging to the `x` or `v` axis (interior, periodic,
and boundary faces) in deterministic order.
"""
xfaces(conn::ProductConnectivity) =
    vcat(conn.xinterior, conn.xperiodic, conn.xboundary)
vfaces(conn::ProductConnectivity) =
    vcat(conn.vinterior, conn.vperiodic, conn.vboundary)

interior_faces(conn::ProductConnectivity) = vcat(conn.xinterior, conn.vinterior)
periodic_faces(conn::ProductConnectivity) = vcat(conn.xperiodic, conn.vperiodic)
boundary_faces(conn::ProductConnectivity) = vcat(conn.xboundary, conn.vboundary)

function nfaces(conn::ProductConnectivity)
    return length(conn.xinterior) + length(conn.xperiodic) + length(conn.xboundary) +
           length(conn.vinterior) + length(conn.vperiodic) + length(conn.vboundary)
end

"""
    validate_closures(closures::BoundaryClosureSet, bc::ProductBoundaryConditions)

Validate boundary-closure coverage and consistency against independent axis
boundary conditions.

- A nonperiodic axis requires explicit `:low` and `:high` closures and rejects
  `:periodic` closures.
- A periodic axis needs no boundary closure; any supplied closure must itself
  be `:periodic`.
- Missing coverage is an `ArgumentError` naming the axis and side.
"""
function validate_closures(closures::BoundaryClosureSet, bc::ProductBoundaryConditions)
    for (axis_name, domain_tag, axis_bc) in ((:x, :dOmegaX, bc.x),
                                             (:v, :dOmegaV, bc.v))
        periodic = isperiodic(axis_bc)
        for side in (:low, :high)
            present = has_closure(closures, domain_tag, side)
            if periodic
                if present
                    c = closure(closures, domain_tag, side)
                    c.kind === :periodic ||
                        throw(ArgumentError("axis :$axis_name is periodic; closure for :$domain_tag side :$side must be :periodic, got :$(c.kind)"))
                end
            else
                present ||
                    throw(ArgumentError("missing boundary closure for axis :$axis_name domain :$domain_tag side :$side"))
                c = closure(closures, domain_tag, side)
                c.kind === :periodic &&
                    throw(ArgumentError(":periodic closure supplied for nonperiodic axis :$axis_name domain :$domain_tag side :$side"))
            end
        end
    end
    return true
end
