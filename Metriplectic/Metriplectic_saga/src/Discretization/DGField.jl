"""
    DGField{T, B<:AbstractBasis1D, M<:Mesh1D}

DG coefficient field on a 1D mesh.

Coefficients are stored as a matrix of size `(npolys(basis), ncells(mesh))`,
where column `e` contains modal coefficients for element `e`.
"""
struct DGField{T<:Real, B<:AbstractBasis1D, M<:Mesh1D}
    coeffs::Matrix{T}
    basis::B
    mesh::M
    function DGField{T,B,M}(coeffs::Matrix{T}, basis::B, mesh::M) where {T<:Real,B<:AbstractBasis1D,M<:Mesh1D}
        size(coeffs, 1) == npolys(basis) || throw(ArgumentError("coeffs rows must equal npolys(basis)"))
        size(coeffs, 2) == ncells(mesh) || throw(ArgumentError("coeffs cols must equal ncells(mesh)"))
        return new{T,B,M}(coeffs, basis, mesh)
    end
end

function DGField(coeffs::Matrix{T}, basis::B, mesh::M) where {T<:Real,B<:AbstractBasis1D,M<:Mesh1D}
    return DGField{T,B,M}(coeffs, basis, mesh)
end

"""
    DGField(space::DGSpace; T=Float64)

Allocate a zero-initialized DG field for `space`.
"""
function DGField(space::DGSpace; T::Type{<:Real}=Float64)
    return DGField(zeros(T, ndofs_per_cell(space), ncells(space)), space.basis, space.mesh)
end

coefficients(field::DGField) = field.coeffs
basis(field::DGField) = field.basis
mesh(field::DGField) = field.mesh
ndofs_per_cell(field::DGField) = size(field.coeffs, 1)
ncells(field::DGField) = size(field.coeffs, 2)

"""
    cell_coeffs(field::DGField, e)

Return a view/copy? Here returns a view of coefficients for cell `e`.
"""
cell_coeffs(field::DGField, e::Integer) = view(field.coeffs, :, e)

function cell_coeffs_copy(field::DGField{T}, e::Integer) where {T}
    return Vector{T}(field.coeffs[:, e])
end

"""
    set_cell_coeffs!(field::DGField, e, coeffs)

Copy coefficients into cell `e`.
"""
function set_cell_coeffs!(field::DGField, e::Integer, coeffs::AbstractVector)
    length(coeffs) == ndofs_per_cell(field) || throw(ArgumentError("coeff length mismatch"))
    1 <= e <= ncells(field) || throw(BoundsError(field.coeffs, (Colon(), e)))
    @inbounds for i in eachindex(coeffs)
        field.coeffs[i, e] = coeffs[i]
    end
    return field
end

"""
    evaluate_at(field::DGField, e, ξ)

Evaluate field on element `e` at reference coordinate `ξ`.
"""
function evaluate_at(field::DGField, e::Integer, ξ::Real)
    return evaluate_polynomial(cell_coeffs(field, e), field.basis, ξ)
end

"""
    evaluate_at(field::DGField, e, elem::LineElement, x)

Evaluate field on element `e` at physical coordinate `x`.
"""
function evaluate_at(field::DGField, e::Integer, elem::LineElement, x::Real)
    return evaluate_polynomial(cell_coeffs(field, e), field.basis, elem, x)
end

"""
    project_field(f, space::DGSpace; T=Float64)

Project scalar function `f(x)` onto all elements of `space`, returning a `DGField`.
"""
function project_field(f, space::DGSpace; T::Type{<:Real}=Float64)
    field = DGField(space; T=T)
    c = zeros(T, ndofs_per_cell(space))
    for e in 1:ncells(space)
        project_l2!(c, f, space.basis, space.quadrature, element(space.mesh, e))
        set_cell_coeffs!(field, e, c)
    end
    return field
end
