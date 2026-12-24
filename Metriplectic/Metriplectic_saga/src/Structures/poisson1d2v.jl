"""
    PoissonStructure1D2V(space, connectivity)

Discrete free-streaming Poisson structure on a periodic 1D2V product DG space:

    {A,B}_h = ∫ f_h [
        ∂_x δA ∂_{v1} δB - ∂_{v1} δA ∂_x δB
      + ∂_x δA ∂_{v2} δB - ∂_{v2} δA ∂_x δB
    ] dx dv1 dv2,

with `δA = M^{-1} ∇_u A`. In coefficient-gradient form
`{A,B}_h = ∇_u Aᵀ J(u) ∇_u B`, where `J` is skew-symmetric by construction.
Nonperiodic boundary faces are rejected explicitly; no boundary lifting or
physical boundary closure is silently omitted.
"""
struct PoissonStructure1D2V{S<:ProductDGSpace1D2V,C,T<:AbstractFloat} <: AbstractPoissonStructure
    space::S
    connectivity::C
    nodal::ProductNodalData1D2V{T}
    Ux::Matrix{T}
    Uv1::Matrix{T}
    Uv2::Matrix{T}
end

function PoissonStructure1D2V(space::ProductDGSpace1D2V,
                              conn::ProductConnectivity1D2V)
    if !isempty(conn.xboundary) || !isempty(conn.v1boundary) ||
       !isempty(conn.v2boundary)
        throw(ArgumentError("PoissonStructure1D2V requires periodic x, v1, and v2 boundaries in this slice; nonperiodic boundary faces are open"))
    end
    nodal = product_nodal_data(space, conn)
    T = eltype(nodal.quadrature.weights)
    N = ndofs_total(space)
    Nq = length(nodal.quadrature.weights)
    size(nodal.Dx_nodal) == (Nq, N) ||
        throw(DimensionMismatch("nodal derivative map has unexpected size"))
    invM = 1 ./ global_mass_diagonal(space)
    Ux = Matrix{T}(nodal.Dx_nodal .* transpose(invM))
    Uv1 = Matrix{T}(nodal.Dv1_nodal .* transpose(invM))
    Uv2 = Matrix{T}(nodal.Dv2_nodal .* transpose(invM))
    return PoissonStructure1D2V{typeof(space),typeof(conn),T}(
        space, conn, nodal, Ux, Uv1, Uv2)
end

function PoissonStructure1D2V(space::ProductDGSpace1D2V,
                              bc::ProductBoundaryConditions1D2V)
    conn = build_connectivity(space.mesh, bc)
    return PoissonStructure1D2V(space, conn)
end

function _check_poisson_state(structure::PoissonStructure1D2V,
                              u::AbstractVector)
    N = ndofs_total(structure.space)
    length(u) == N ||
        throw(DimensionMismatch("state vector has length $(length(u)); expected $N"))
    return nothing
end

function _check_poisson_gradient(structure::PoissonStructure1D2V,
                                 g::AbstractVector)
    N = ndofs_total(structure.space)
    length(g) == N ||
        throw(DimensionMismatch("gradient vector has length $(length(g)); expected $N"))
    return nothing
end

"""
    poisson_operator_matrix(structure::PoissonStructure1D2V, u)

Assemble the dense coefficient-space Poisson matrix `J(u)` for small
verification problems. The matrix is skew-symmetric by construction.
"""
function poisson_operator_matrix(structure::PoissonStructure1D2V,
                                 u::AbstractVector)
    _check_poisson_state(structure, u)
    nodal = structure.nodal
    qd = nodal.quadrature
    fvals = qd.E * u
    T = promote_type(eltype(fvals), eltype(qd.weights),
                     eltype(structure.Ux), eltype(structure.Uv1),
                     eltype(structure.Uv2))
    wf = Vector{T}(undef, length(fvals))
    @inbounds for q in eachindex(wf)
        wf[q] = convert(T, qd.weights[q]) * convert(T, fvals[q])
    end
    Ux, Uv1, Uv2 = structure.Ux, structure.Uv1, structure.Uv2
    J = transpose(Ux) * (wf .* Uv1) - transpose(Uv1) * (wf .* Ux) +
        transpose(Ux) * (wf .* Uv2) - transpose(Uv2) * (wf .* Ux)
    return Matrix{T}(J)
end

"""
    poisson_apply(structure::PoissonStructure1D2V, u, gradB)

Return `J(u) * gradB` matrix-free.
"""
function poisson_apply(structure::PoissonStructure1D2V,
                       u::AbstractVector, gradB::AbstractVector)
    _check_poisson_state(structure, u)
    _check_poisson_gradient(structure, gradB)
    nodal = structure.nodal
    qd = nodal.quadrature
    fvals = qd.E * u
    T = promote_type(eltype(fvals), eltype(qd.weights), eltype(gradB))
    wf = Vector{T}(undef, length(fvals))
    @inbounds for q in eachindex(wf)
        wf[q] = convert(T, qd.weights[q]) * convert(T, fvals[q])
    end
    gx = structure.Ux * gradB
    gv1 = structure.Uv1 * gradB
    gv2 = structure.Uv2 * gradB
    out = transpose(structure.Ux) * (wf .* gv1) -
          transpose(structure.Uv1) * (wf .* gx) +
          transpose(structure.Ux) * (wf .* gv2) -
          transpose(structure.Uv2) * (wf .* gx)
    return Vector{T}(out)
end

function poisson_bracket_gradients(structure::PoissonStructure1D2V,
                                   u::AbstractVector,
                                   gradA::AbstractVector,
                                   gradB::AbstractVector)
    _check_poisson_state(structure, u)
    _check_poisson_gradient(structure, gradA)
    _check_poisson_gradient(structure, gradB)
    qd = structure.nodal.quadrature
    fvals = qd.E * u
    T = promote_type(eltype(fvals), eltype(qd.weights),
                     eltype(gradA), eltype(gradB))
    ax = structure.Ux * gradA
    av1 = structure.Uv1 * gradA
    av2 = structure.Uv2 * gradA
    bx = structure.Ux * gradB
    bv1 = structure.Uv1 * gradB
    bv2 = structure.Uv2 * gradB
    s = zero(T)
    @inbounds for q in eachindex(fvals)
        wf = convert(T, qd.weights[q]) * convert(T, fvals[q])
        fx = convert(T, ax[q])
        s += wf * (fx * convert(T, bv1[q]) -
                   convert(T, av1[q]) * convert(T, bx[q]) +
                   fx * convert(T, bv2[q]) -
                   convert(T, av2[q]) * convert(T, bx[q]))
    end
    return s
end

function poisson_bracket(structure::PoissonStructure1D2V,
                         A::AbstractDiscreteFunctional,
                         B::AbstractDiscreteFunctional,
                         u::AbstractVector)
    _check_poisson_state(structure, u)
    data = structure.nodal.quadrature
    gradA = functional_gradient(A, structure.space, u, data)
    gradB = functional_gradient(B, structure.space, u, data)
    return poisson_bracket_gradients(structure, u, gradA, gradB)
end
