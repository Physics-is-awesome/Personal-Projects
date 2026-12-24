"""
    ProductMesh1D2V{T<:Real}

Genuine 1D2V phase-space product mesh formed from three affine 1D axis
meshes: one spatial coordinate `x` and two velocity coordinates `(v1, v2)`.

Elements are rectangular boxes

    K_{e_x,e_v1,e_v2} = [x_{e_x},x_{e_x+1}]
                       × [v1_{e_v1},v1_{e_v1+1}]
                       × [v2_{e_v2},v2_{e_v2+1}].

Cells are linearized with `e_x` fastest, then `e_v1`, then `e_v2`:

    e(e_x,e_v1,e_v2) = e_x + N_x * ((e_v1 - 1) + N_v1 * (e_v2 - 1)).
"""
struct ProductMesh1D2V{T<:Real}
    xmesh::Mesh1D{T}
    v1mesh::Mesh1D{T}
    v2mesh::Mesh1D{T}
    function ProductMesh1D2V{T}(xmesh::Mesh1D{T}, v1mesh::Mesh1D{T},
                                v2mesh::Mesh1D{T}) where {T<:Real}
        return new{T}(xmesh, v1mesh, v2mesh)
    end
end

function ProductMesh1D2V(xmesh::Mesh1D{Tx}, v1mesh::Mesh1D{Tv1},
                         v2mesh::Mesh1D{Tv2}) where {Tx,Tv1,Tv2}
    T = float(promote_type(Tx, Tv1, Tv2))
    xm = xmesh isa Mesh1D{T} ? xmesh : Mesh1D{T}(collect(T, vertices(xmesh)))
    v1m = v1mesh isa Mesh1D{T} ? v1mesh : Mesh1D{T}(collect(T, vertices(v1mesh)))
    v2m = v2mesh isa Mesh1D{T} ? v2mesh : Mesh1D{T}(collect(T, vertices(v2mesh)))
    return ProductMesh1D2V{T}(xm, v1m, v2m)
end

"""
    uniform_product_mesh_1d2v(xa, xb, Nx, v1a, v1b, Nv1, v2a, v2b, Nv2;
                              T=Float64)

Construct a uniform `ProductMesh1D2V` on `[xa,xb] × [v1a,v1b] × [v2a,v2b]`.
"""
function uniform_product_mesh_1d2v(xa::Real, xb::Real, Nx::Integer,
                                   v1a::Real, v1b::Real, Nv1::Integer,
                                   v2a::Real, v2b::Real, Nv2::Integer;
                                   T::Type{<:AbstractFloat}=Float64)
    return ProductMesh1D2V(uniform_mesh(xa, xb, Nx; T=T),
                           uniform_mesh(v1a, v1b, Nv1; T=T),
                           uniform_mesh(v2a, v2b, Nv2; T=T))
end

xmesh(mesh::ProductMesh1D2V) = mesh.xmesh
v1mesh(mesh::ProductMesh1D2V) = mesh.v1mesh
v2mesh(mesh::ProductMesh1D2V) = mesh.v2mesh
ncells_x(mesh::ProductMesh1D2V) = ncells(mesh.xmesh)
ncells_v1(mesh::ProductMesh1D2V) = ncells(mesh.v1mesh)
ncells_v2(mesh::ProductMesh1D2V) = ncells(mesh.v2mesh)
ncells(mesh::ProductMesh1D2V) = ncells_x(mesh) * ncells_v1(mesh) * ncells_v2(mesh)

"""
    cell_index(mesh::ProductMesh1D2V, ex, ev1, ev2)

Return the linear cell index with `x` fastest, then `v1`, then `v2`.
"""
function cell_index(mesh::ProductMesh1D2V, ex::Integer, ev1::Integer,
                    ev2::Integer)
    Nx = ncells_x(mesh)
    Nv1 = ncells_v1(mesh)
    Nv2 = ncells_v2(mesh)
    1 <= ex <= Nx ||
        throw(ArgumentError("x cell index ex=$ex out of range 1:$Nx"))
    1 <= ev1 <= Nv1 ||
        throw(ArgumentError("v1 cell index ev1=$ev1 out of range 1:$Nv1"))
    1 <= ev2 <= Nv2 ||
        throw(ArgumentError("v2 cell index ev2=$ev2 out of range 1:$Nv2"))
    return ex + Nx * ((ev1 - 1) + Nv1 * (ev2 - 1))
end

"""
    cell_indices(mesh::ProductMesh1D2V, e)

Inverse linearization of cell index `e`: returns `(ex, ev1, ev2)`.
"""
function cell_indices(mesh::ProductMesh1D2V, e::Integer)
    1 <= e <= ncells(mesh) ||
        throw(ArgumentError("cell index e=$e out of range 1:$(ncells(mesh))"))
    Nx = ncells_x(mesh)
    Nv1 = ncells_v1(mesh)
    t = e - 1
    ex = mod(t, Nx) + 1
    t1 = fld(t, Nx)
    ev1 = mod(t1, Nv1) + 1
    ev2 = fld(t1, Nv1) + 1
    return (ex, ev1, ev2)
end

"""
    ProductElement1D2V{T<:Real}

Affine box element `[a_x,b_x] × [a_v1,b_v1] × [a_v2,b_v2]`.
"""
struct ProductElement1D2V{T<:Real}
    x::LineElement{T}
    v1::LineElement{T}
    v2::LineElement{T}
    function ProductElement1D2V{T}(x::LineElement{T}, v1::LineElement{T},
                                   v2::LineElement{T}) where {T<:Real}
        return new{T}(x, v1, v2)
    end
end

function ProductElement1D2V(x::LineElement{Tx}, v1::LineElement{Tv1},
                            v2::LineElement{Tv2}) where {Tx,Tv1,Tv2}
    T = float(promote_type(Tx, Tv1, Tv2))
    xe = x isa LineElement{T} ? x : LineElement{T}(convert(T, x.a), convert(T, x.b))
    v1e = v1 isa LineElement{T} ? v1 : LineElement{T}(convert(T, v1.a), convert(T, v1.b))
    v2e = v2 isa LineElement{T} ? v2 : LineElement{T}(convert(T, v2.a), convert(T, v2.b))
    return ProductElement1D2V{T}(xe, v1e, v2e)
end

function phase_element(mesh::ProductMesh1D2V, ex::Integer, ev1::Integer,
                       ev2::Integer)
    return ProductElement1D2V(element(mesh.xmesh, ex),
                              element(mesh.v1mesh, ev1),
                              element(mesh.v2mesh, ev2))
end

function phase_element(mesh::ProductMesh1D2V, e::Integer)
    ex, ev1, ev2 = cell_indices(mesh, e)
    return phase_element(mesh, ex, ev1, ev2)
end

jacobian_x(elem::ProductElement1D2V) = jacobian(elem.x)
jacobian_v1(elem::ProductElement1D2V) = jacobian(elem.v1)
jacobian_v2(elem::ProductElement1D2V) = jacobian(elem.v2)
element_length_x(elem::ProductElement1D2V) = element_length(elem.x)
element_length_v1(elem::ProductElement1D2V) = element_length(elem.v1)
element_length_v2(elem::ProductElement1D2V) = element_length(elem.v2)
element_volume(elem::ProductElement1D2V) =
    element_length(elem.x) * element_length(elem.v1) * element_length(elem.v2)

"""
    product_reference_to_physical(elem::ProductElement1D2V, ξ, η, ζ)

Map reference coordinates `(ξ,η,ζ) ∈ [-1,1]^3` to physical `(x,v1,v2)`.
"""
function product_reference_to_physical(elem::ProductElement1D2V, ξ::Real,
                                       η::Real, ζ::Real)
    return (reference_to_physical(elem.x, ξ),
            reference_to_physical(elem.v1, η),
            reference_to_physical(elem.v2, ζ))
end

"""
    product_physical_to_reference(elem::ProductElement1D2V, x, v1, v2)

Inverse map from physical `(x,v1,v2)` to reference `(ξ,η,ζ)`.
"""
function product_physical_to_reference(elem::ProductElement1D2V, x::Real,
                                       v1::Real, v2::Real)
    return (physical_to_reference(elem.x, x),
            physical_to_reference(elem.v1, v1),
            physical_to_reference(elem.v2, v2))
end

"""
    ProductBoundaryConditions1D2V

Independent 1D boundary-condition pairs for the `x`, `v1`, and `v2` axes.
Each axis is periodic on both sides or on neither side.
"""
struct ProductBoundaryConditions1D2V{Lx,Rx,L1,R1,L2,R2}
    x::BoundaryConditions{Lx,Rx}
    v1::BoundaryConditions{L1,R1}
    v2::BoundaryConditions{L2,R2}
    function ProductBoundaryConditions1D2V(x::BoundaryConditions{Lx,Rx},
                                           v1::BoundaryConditions{L1,R1},
                                           v2::BoundaryConditions{L2,R2}) where {Lx,Rx,L1,R1,L2,R2}
        return new{Lx,Rx,L1,R1,L2,R2}(x, v1, v2)
    end
end

"""
    ProductBoundaryConditions1D2V(; xperiodic=false, v1periodic=false,
                                    v2periodic=false)

Convenience constructor for uniform open or periodic axis conditions.
"""
function ProductBoundaryConditions1D2V(; xperiodic::Bool=false,
                                       v1periodic::Bool=false,
                                       v2periodic::Bool=false)
    mk(p) = p ? BoundaryConditions(PeriodicBC(), PeriodicBC()) :
                BoundaryConditions(OpenBC(), OpenBC())
    return ProductBoundaryConditions1D2V(mk(xperiodic), mk(v1periodic),
                                         mk(v2periodic))
end

axis_periodic(bc::ProductBoundaryConditions1D2V, axis::Symbol) =
    axis === :x ? isperiodic(bc.x) :
    axis === :v1 ? isperiodic(bc.v1) :
    axis === :v2 ? isperiodic(bc.v2) :
    throw(ArgumentError("axis must be :x, :v1, or :v2, got :$axis"))

"""
    ProductConnectivity1D2V

Face connectivity of a 1D2V product mesh. The nine vectors keep the three
axes and face types separate so assembly never guesses an axis.
"""
struct ProductConnectivity1D2V
    xinterior::Vector{PhaseInteriorFace}
    xperiodic::Vector{PhasePeriodicFace}
    xboundary::Vector{PhaseBoundaryFace}
    v1interior::Vector{PhaseInteriorFace}
    v1periodic::Vector{PhasePeriodicFace}
    v1boundary::Vector{PhaseBoundaryFace}
    v2interior::Vector{PhaseInteriorFace}
    v2periodic::Vector{PhasePeriodicFace}
    v2boundary::Vector{PhaseBoundaryFace}
    function ProductConnectivity1D2V(xinterior::Vector{PhaseInteriorFace},
                                     xperiodic::Vector{PhasePeriodicFace},
                                     xboundary::Vector{PhaseBoundaryFace},
                                     v1interior::Vector{PhaseInteriorFace},
                                     v1periodic::Vector{PhasePeriodicFace},
                                     v1boundary::Vector{PhaseBoundaryFace},
                                     v2interior::Vector{PhaseInteriorFace},
                                     v2periodic::Vector{PhasePeriodicFace},
                                     v2boundary::Vector{PhaseBoundaryFace})
        checks = ((xinterior, :x), (xperiodic, :x), (xboundary, :x),
                  (v1interior, :v1), (v1periodic, :v1), (v1boundary, :v1),
                  (v2interior, :v2), (v2periodic, :v2), (v2boundary, :v2))
        for (vec, ax) in checks
            all(f -> f.axis === ax, vec) ||
                throw(ArgumentError("connectivity vector contains a face not on axis :$ax"))
        end
        return new(xinterior, xperiodic, xboundary,
                   v1interior, v1periodic, v1boundary,
                   v2interior, v2periodic, v2boundary)
    end
end

"""
    build_connectivity(mesh::ProductMesh1D2V, bc::ProductBoundaryConditions1D2V)

Build deterministic 1D2V phase-space face connectivity. For each axis the
interior faces are ordered with the two other cell indices in their linear
(non-axis-fastest) order, followed by periodic or boundary faces in the same
order.
"""
function build_connectivity(mesh::ProductMesh1D2V,
                            bc::ProductBoundaryConditions1D2V)
    Nx = ncells_x(mesh)
    Nv1 = ncells_v1(mesh)
    Nv2 = ncells_v2(mesh)

    xinterior = PhaseInteriorFace[]
    xperiodic = PhasePeriodicFace[]
    xboundary = PhaseBoundaryFace[]
    v1interior = PhaseInteriorFace[]
    v1periodic = PhasePeriodicFace[]
    v1boundary = PhaseBoundaryFace[]
    v2interior = PhaseInteriorFace[]
    v2periodic = PhasePeriodicFace[]
    v2boundary = PhaseBoundaryFace[]

    sizehint!(xinterior, max(0, Nx - 1) * Nv1 * Nv2)
    sizehint!(v1interior, max(0, Nv1 - 1) * Nx * Nv2)
    sizehint!(v2interior, max(0, Nv2 - 1) * Nx * Nv1)

    # x-faces: ev2 outer, ev1 middle, ex inner.
    @inbounds for ev2 in 1:Nv2, ev1 in 1:Nv1
        for ex in 1:(Nx - 1)
            push!(xinterior, PhaseInteriorFace(:x,
                cell_index(mesh, ex, ev1, ev2),
                cell_index(mesh, ex + 1, ev1, ev2)))
        end
    end
    if isperiodic(bc.x)
        @inbounds for ev2 in 1:Nv2, ev1 in 1:Nv1
            push!(xperiodic, PhasePeriodicFace(:x,
                cell_index(mesh, Nx, ev1, ev2),
                cell_index(mesh, 1, ev1, ev2)))
        end
    else
        @inbounds for ev2 in 1:Nv2, ev1 in 1:Nv1
            push!(xboundary, PhaseBoundaryFace(:x,
                cell_index(mesh, 1, ev1, ev2), :low))
            push!(xboundary, PhaseBoundaryFace(:x,
                cell_index(mesh, Nx, ev1, ev2), :high))
        end
    end

    # v1-faces: ev2 outer, ex middle, ev1 inner.
    @inbounds for ev2 in 1:Nv2, ex in 1:Nx
        for ev1 in 1:(Nv1 - 1)
            push!(v1interior, PhaseInteriorFace(:v1,
                cell_index(mesh, ex, ev1, ev2),
                cell_index(mesh, ex, ev1 + 1, ev2)))
        end
        if isperiodic(bc.v1)
            push!(v1periodic, PhasePeriodicFace(:v1,
                cell_index(mesh, ex, Nv1, ev2),
                cell_index(mesh, ex, 1, ev2)))
        else
            push!(v1boundary, PhaseBoundaryFace(:v1,
                cell_index(mesh, ex, 1, ev2), :low))
            push!(v1boundary, PhaseBoundaryFace(:v1,
                cell_index(mesh, ex, Nv1, ev2), :high))
        end
    end

    # v2-faces: ev1 outer, ex middle, ev2 inner.
    @inbounds for ev1 in 1:Nv1, ex in 1:Nx
        for ev2 in 1:(Nv2 - 1)
            push!(v2interior, PhaseInteriorFace(:v2,
                cell_index(mesh, ex, ev1, ev2),
                cell_index(mesh, ex, ev1, ev2 + 1)))
        end
        if isperiodic(bc.v2)
            push!(v2periodic, PhasePeriodicFace(:v2,
                cell_index(mesh, ex, ev1, Nv2),
                cell_index(mesh, ex, ev1, 1)))
        else
            push!(v2boundary, PhaseBoundaryFace(:v2,
                cell_index(mesh, ex, ev1, 1), :low))
            push!(v2boundary, PhaseBoundaryFace(:v2,
                cell_index(mesh, ex, ev1, Nv2), :high))
        end
    end

    return ProductConnectivity1D2V(xinterior, xperiodic, xboundary,
                                   v1interior, v1periodic, v1boundary,
                                   v2interior, v2periodic, v2boundary)
end

xfaces(conn::ProductConnectivity1D2V) =
    vcat(conn.xinterior, conn.xperiodic, conn.xboundary)
v1faces(conn::ProductConnectivity1D2V) =
    vcat(conn.v1interior, conn.v1periodic, conn.v1boundary)
v2faces(conn::ProductConnectivity1D2V) =
    vcat(conn.v2interior, conn.v2periodic, conn.v2boundary)

interior_faces(conn::ProductConnectivity1D2V) =
    vcat(conn.xinterior, conn.v1interior, conn.v2interior)
periodic_faces(conn::ProductConnectivity1D2V) =
    vcat(conn.xperiodic, conn.v1periodic, conn.v2periodic)
boundary_faces(conn::ProductConnectivity1D2V) =
    vcat(conn.xboundary, conn.v1boundary, conn.v2boundary)

function nfaces(conn::ProductConnectivity1D2V)
    return length(conn.xinterior) + length(conn.xperiodic) + length(conn.xboundary) +
           length(conn.v1interior) + length(conn.v1periodic) + length(conn.v1boundary) +
           length(conn.v2interior) + length(conn.v2periodic) + length(conn.v2boundary)
end

"""
    validate_closures(closures::BoundaryClosureSet,
                      bc::ProductBoundaryConditions1D2V)

Validate boundary-closure coverage for the three independent 1D2V axes. A
nonperiodic axis requires explicit `:low` and `:high` closures; a periodic
axis accepts no closure or a consistent `:periodic` closure. Missing coverage
is an `ArgumentError`.
"""
function validate_closures(closures::BoundaryClosureSet,
                           bc::ProductBoundaryConditions1D2V)
    for (axis_name, domain_tag, axis_bc) in ((:x, :dOmegaX, bc.x),
                                             (:v1, :dOmegaV1, bc.v1),
                                             (:v2, :dOmegaV2, bc.v2))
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
