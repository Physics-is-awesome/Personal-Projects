"""
    LineElement{T<:Real}

Affine one-dimensional physical element `[a, b]` mapped from the reference
interval `[-1, 1]` by

`x(ξ) = (a + b)/2 + (b - a)/2 * ξ`.

# Fields
- `a::T`: left endpoint
- `b::T`: right endpoint
"""
struct LineElement{T<:Real}
    a::T
    b::T
    function LineElement{T}(a::T, b::T) where {T<:Real}
        isfinite(a) && isfinite(b) || throw(ArgumentError("element endpoints must be finite"))
        a < b || throw(ArgumentError("element endpoints must satisfy a < b, got a=$a, b=$b"))
        return new{T}(a, b)
    end
end

LineElement(a::Real, b::Real) = LineElement(promote(a, b)...)
LineElement(a::T, b::T) where {T<:Real} = LineElement{T}(a, b)

"""
    reference_to_physical(elem::LineElement, ξ)

Map reference coordinate `ξ ∈ [-1,1]` to physical coordinate `x ∈ [a,b]`.
"""
function reference_to_physical(elem::LineElement{T}, ξ::Real) where {T}
    ξT = convert(T, ξ)
    return (elem.a + elem.b) / 2 + (elem.b - elem.a) / 2 * ξT
end

"""
    physical_to_reference(elem::LineElement, x)

Map physical coordinate `x ∈ [a,b]` to reference coordinate `ξ ∈ [-1,1]`.
"""
function physical_to_reference(elem::LineElement{T}, x::Real) where {T}
    xT = convert(T, x)
    return (2 * xT - (elem.a + elem.b)) / (elem.b - elem.a)
end

"""
    jacobian(elem::LineElement)

Return the geometric Jacobian `dx/dξ = (b-a)/2` for an affine line element.
For this 1D affine mapping the Jacobian is constant and positive.
"""
jacobian(elem::LineElement{T}) where {T} = (elem.b - elem.a) / 2

"""
    derivative_scale(elem::LineElement)

Return the scaling factor `dξ/dx = 2/(b-a)` used to convert reference
derivatives to physical derivatives: `df/dx = derivative_scale(elem) * df/dξ`.
"""
derivative_scale(elem::LineElement{T}) where {T} = 2 / (elem.b - elem.a)

"""
    element_length(elem::LineElement)

Return the physical length `b-a` of the element.
"""
element_length(elem::LineElement) = elem.b - elem.a

"""
    endpoints(elem::LineElement)

Return `(a, b)` endpoints of the element.
"""
endpoints(elem::LineElement) = (elem.a, elem.b)
