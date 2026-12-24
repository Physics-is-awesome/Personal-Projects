"""
    TensorDGSpace{T<:AbstractFloat}

Local 2D tensor-product DG approximation space on the reference square `[-1,1]^2`.
"""
struct TensorDGSpace{T<:AbstractFloat}
    basis::TensorLegendreBasis{T}
    quadrature::TensorQuadratureRule{T}
end

"""
    TensorDGSpace(p1, p2, nq1, nq2; T=Float64)

Build a 2D tensor DG space from polynomial degrees and quadrature orders.
"""
function TensorDGSpace(p1::Integer, p2::Integer, nq1::Integer, nq2::Integer; T::Type{<:AbstractFloat}=Float64)
    b = TensorLegendreBasis(p1, p2; T=T)
    r = tensor_quadrature(gauss_legendre(nq1; T=T), gauss_legendre(nq2; T=T))
    return TensorDGSpace{T}(b, r)
end

basis(space::TensorDGSpace) = space.basis
quadrature(space::TensorDGSpace) = space.quadrature
ndofs(space::TensorDGSpace) = npolys(space.basis)
degrees(space::TensorDGSpace) = degrees(space.basis)
