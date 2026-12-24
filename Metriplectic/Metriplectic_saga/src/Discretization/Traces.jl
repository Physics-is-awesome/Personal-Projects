"""
    left_trace(coeffs, basis::LegendreBasis)

Evaluate polynomial trace at the left reference boundary `ξ = -1`.
For Legendre basis this is `∑_k c_k * (-1)^k`.
"""
function left_trace(coeffs::AbstractVector, basis::LegendreBasis)
    length(coeffs) == npolys(basis) || throw(ArgumentError("coeff length mismatch"))
    s = zero(eltype(coeffs))
    @inbounds for k in 0:(length(coeffs) - 1)
        s += coeffs[k + 1] * ((-1)^k)
    end
    return s
end

"""
    right_trace(coeffs, basis::LegendreBasis)

Evaluate polynomial trace at the right reference boundary `ξ = +1`.
For Legendre basis this is `∑_k c_k`.
"""
function right_trace(coeffs::AbstractVector, basis::LegendreBasis)
    length(coeffs) == npolys(basis) || throw(ArgumentError("coeff length mismatch"))
    s = zero(eltype(coeffs))
    @inbounds for i in eachindex(coeffs)
        s += coeffs[i]
    end
    return s
end

"""
    trace_value(coeffs, basis::LegendreBasis, side::Symbol)

Trace at `side == :left` (`ξ=-1`) or `side == :right` (`ξ=+1`).
"""
function trace_value(coeffs::AbstractVector, basis::LegendreBasis, side::Symbol)
    side == :left && return left_trace(coeffs, basis)
    side == :right && return right_trace(coeffs, basis)
    throw(ArgumentError("side must be :left or :right, got $side"))
end

"""
    interface_traces(field::DGField, face::InteriorFace)

Return `(u_minus, u_plus)` at an interior face, oriented in +x direction.

`u_minus` is the trace from the left element (its right boundary),
`u_plus`  is the trace from the right element (its left boundary).
"""
function interface_traces(field::DGField, face::InteriorFace)
    u_minus = right_trace(cell_coeffs(field, face.left), field.basis)
    u_plus = left_trace(cell_coeffs(field, face.right), field.basis)
    return u_minus, u_plus
end

"""
    interface_traces(field::DGField, face::PeriodicFace)

Return `(u_minus, u_plus)` for the periodic wrap-around face, oriented in +x
direction across the domain boundary.
"""
function interface_traces(field::DGField, face::PeriodicFace)
    u_minus = right_trace(cell_coeffs(field, face.left), field.basis)
    u_plus = left_trace(cell_coeffs(field, face.right), field.basis)
    return u_minus, u_plus
end

"""
    boundary_trace(field::DGField, face::BoundaryFace)

Return the interior trace at a boundary face.
"""
function boundary_trace(field::DGField, face::BoundaryFace)
    return trace_value(cell_coeffs(field, face.element), field.basis, face.side)
end
