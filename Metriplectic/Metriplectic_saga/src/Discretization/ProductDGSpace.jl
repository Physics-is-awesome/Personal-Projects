"""
    ProductDGSpace{T<:AbstractFloat}

Tensor-product Legendre DG approximation space on a genuine 1D1V phase-space
product mesh.

This differs from the mesh-free local [`TensorDGSpace`](@ref): it owns a
[`ProductMesh1D1V`](@ref) and the global element-major degree-of-freedom
layout used by product mass, projection, face, and advection operators.
"""
struct ProductDGSpace{T<:AbstractFloat}
    basis::TensorLegendreBasis{T}
    quadrature::TensorQuadratureRule{T}
    mesh::ProductMesh1D1V{T}
end

"""
    ProductDGSpace(px, pv, nqx, nqv, mesh::ProductMesh1D1V; T=Float64)

Convenience constructor from polynomial degrees `(px,pv)`, 1D Gauss--Legendre
orders `(nqx,nqv)`, and a product mesh.
"""
function ProductDGSpace(px::Integer, pv::Integer, nqx::Integer, nqv::Integer,
                        mesh::ProductMesh1D1V; T::Type{<:AbstractFloat}=Float64)
    Tx = eltype(vertices(xmesh(mesh)))
    Tv = eltype(vertices(vmesh(mesh)))
    Tf = float(promote_type(T, Tx, Tv))
    m = if mesh isa ProductMesh1D1V{Tf}
        mesh
    else
        xm = Mesh1D{Tf}(collect(Tf, vertices(xmesh(mesh))))
        vm = Mesh1D{Tf}(collect(Tf, vertices(vmesh(mesh))))
        ProductMesh1D1V{Tf}(xm, vm)
    end
    b = TensorLegendreBasis(px, pv; T=Tf)
    r = tensor_quadrature(gauss_legendre(nqx; T=Tf), gauss_legendre(nqv; T=Tf))
    return ProductDGSpace{Tf}(b, r, m)
end

basis(space::ProductDGSpace) = space.basis
quadrature(space::ProductDGSpace) = space.quadrature
mesh(space::ProductDGSpace) = space.mesh

ndofs_per_cell(space::ProductDGSpace) = npolys(space.basis)
ncells(space::ProductDGSpace) = ncells(space.mesh)
ndofs_total(space::ProductDGSpace) = ndofs_per_cell(space) * ncells(space)
cell_degrees(space::ProductDGSpace) = degrees(space.basis)

"""
    ProductDGField{T<:Real}

Modal coefficient field on a [`ProductDGSpace`](@ref).

`coeffs` has size `(Np, Ne)`: column `e` contains the local tensor Legendre
coefficients of phase-space cell `e` with `x`-mode index fastest. The global
coefficient vector is `vec(coeffs)`.
"""
struct ProductDGField{T<:Real}
    coeffs::Matrix{T}
    basis::TensorLegendreBasis
    mesh::ProductMesh1D1V
    function ProductDGField{T}(coeffs::Matrix{T}, basis::TensorLegendreBasis,
                               mesh::ProductMesh1D1V) where {T<:Real}
        size(coeffs, 1) == npolys(basis) ||
            throw(ArgumentError("coeffs rows must equal npolys(basis)=$(npolys(basis)), got $(size(coeffs, 1))"))
        size(coeffs, 2) == ncells(mesh) ||
            throw(ArgumentError("coeffs cols must equal ncells(mesh)=$(ncells(mesh)), got $(size(coeffs, 2))"))
        return new{T}(coeffs, basis, mesh)
    end
end

function ProductDGField(coeffs::Matrix{T}, basis::TensorLegendreBasis,
                        mesh::ProductMesh1D1V) where {T<:Real}
    return ProductDGField{T}(coeffs, basis, mesh)
end

"""
    ProductDGField(space::ProductDGSpace; T=Float64)

Allocate a zero-initialized product DG field for `space`.
"""
function ProductDGField(space::ProductDGSpace; T::Type{<:Real}=Float64)
    return ProductDGField(zeros(T, ndofs_per_cell(space), ncells(space)),
                          space.basis, space.mesh)
end

zero_field(space::ProductDGSpace; T::Type{<:Real}=Float64) =
    ProductDGField(space; T=T)

coefficients(field::ProductDGField) = field.coeffs
basis(field::ProductDGField) = field.basis
mesh(field::ProductDGField) = field.mesh
ndofs_per_cell(field::ProductDGField) = size(field.coeffs, 1)
ncells(field::ProductDGField) = size(field.coeffs, 2)

"""
    cell_coeffs(field::ProductDGField, e)

Return a view of the local coefficient vector of phase-space cell `e`.
"""
function cell_coeffs(field::ProductDGField, e::Integer)
    1 <= e <= ncells(field) ||
        throw(ArgumentError("cell index e=$e out of range 1:$(ncells(field))"))
    return view(field.coeffs, :, e)
end

function cell_coeffs_copy(field::ProductDGField{T}, e::Integer) where {T}
    return Vector{T}(cell_coeffs(field, e))
end

function set_cell_coeffs!(field::ProductDGField, e::Integer, coeffs::AbstractVector)
    length(coeffs) == ndofs_per_cell(field) ||
        throw(ArgumentError("coeff length mismatch"))
    1 <= e <= ncells(field) ||
        throw(BoundsError(field.coeffs, (Colon(), e)))
    @inbounds for i in eachindex(coeffs)
        field.coeffs[i, e] = coeffs[i]
    end
    return field
end

"""
    cell_index(space::ProductDGSpace, ex, ev)
    cell_index(space::ProductDGSpace, e)
"""
cell_index(space::ProductDGSpace, ex::Integer, ev::Integer) =
    cell_index(space.mesh, ex, ev)
cell_index(space::ProductDGSpace, e::Integer) = cell_indices(space.mesh, e)

"""
    phase_element(space::ProductDGSpace, e)
    phase_element(space::ProductDGSpace, ex, ev)
"""
phase_element(space::ProductDGSpace, e::Integer) = phase_element(space.mesh, e)
phase_element(space::ProductDGSpace, ex::Integer, ev::Integer) =
    phase_element(space.mesh, ex, ev)

"""
    to_global_vector(field::ProductDGField)

Copy the coefficient matrix into the element-major global vector `vec(coeffs)`.
"""
to_global_vector(field::ProductDGField) = vec(copy(field.coeffs))

"""
    from_global_vector(space::ProductDGSpace, v)

Construct a `ProductDGField` on `space` from an element-major global vector.
The input vector is copied.
"""
function from_global_vector(space::ProductDGSpace, v::AbstractVector{<:Real})
    N = ndofs_total(space)
    length(v) == N ||
        throw(ArgumentError("global vector has length $(length(v)); expected $N"))
    T = eltype(v)
    Np = ndofs_per_cell(space)
    Ne = ncells(space)
    coeffs = Matrix{T}(undef, Np, Ne)
    @inbounds for e in 1:Ne
        off = (e - 1) * Np
        for a in 1:Np
            coeffs[a, e] = v[off + a]
        end
    end
    return ProductDGField(coeffs, space.basis, space.mesh)
end

"""
    evaluate_at(field::ProductDGField, e, ξ, η)

Evaluate the polynomial on cell `e` at reference point `(ξ,η)`.
"""
function evaluate_at(field::ProductDGField, e::Integer, ξ::Real, η::Real)
    return evaluate_tensor(cell_coeffs(field, e), field.basis, ξ, η)
end

"""
    evaluate_at(field::ProductDGField, e, elem::ProductElement, x, v)

Evaluate on cell `e` at physical point `(x,v)` by mapping through `elem`.
"""
function evaluate_at(field::ProductDGField, e::Integer, elem::ProductElement,
                     x::Real, v::Real)
    ξ, η = product_physical_to_reference(elem, x, v)
    return evaluate_at(field, e, ξ, η)
end

"""
    evaluate_physical_at(field::ProductDGField, e, x, v)

Evaluate on cell `e` at physical point `(x,v)` using the mesh's affine map.
"""
function evaluate_physical_at(field::ProductDGField, e::Integer, x::Real, v::Real)
    1 <= e <= ncells(field) ||
        throw(ArgumentError("cell index e=$e out of range 1:$(ncells(field))"))
    elem = phase_element(field.mesh, e)
    return evaluate_at(field, e, elem, x, v)
end
