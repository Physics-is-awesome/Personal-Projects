"""
Abstract supertype for discrete Poisson structures.
"""
abstract type AbstractPoissonStructure end

"""
    PoissonStructure1D1V(space, connectivity)

Discrete Poisson structure on a periodic 1D1V product DG space:

    {A,B}_h = ∫ f_h (∂_x δ_h A ∂_v δ_h B - ∂_v δ_h A ∂_x δ_h B) dx dv,

where `δ_h A = M^{-1} ∇_u A` is the variational derivative and the directional
derivatives use the product DG discrete gradient `D_h` with periodic face
lifting. In coefficient-gradient form,

    {A,B}_h = ∇_u Aᵀ J(u) ∇_u B,

with `J` skew-symmetric by construction. Nonperiodic boundary faces are
rejected in this slice rather than silently omitted. The discrete Jacobi
identity is not claimed analytically; reports classify it as open/numerical.
"""
struct PoissonStructure1D1V{S<:ProductDGSpace,C,T<:AbstractFloat} <: AbstractPoissonStructure
    space::S
    connectivity::C
    nodal::ProductNodalData{T}
    Ux::Matrix{T}
    Uv::Matrix{T}
end

function PoissonStructure1D1V(space::ProductDGSpace, conn::ProductConnectivity)
    if !isempty(conn.xboundary) || !isempty(conn.vboundary)
        throw(ArgumentError("PoissonStructure1D1V requires periodic x and v boundaries in this slice; nonperiodic boundary faces are open"))
    end
    nodal = product_nodal_data(space, conn)
    T = eltype(nodal.quadrature.weights)
    N = ndofs_total(space)
    Nq = length(nodal.quadrature.weights)
    size(nodal.Dx_nodal) == (Nq, N) ||
        throw(DimensionMismatch("nodal derivative map has unexpected size"))
    invM = 1 ./ global_mass_diagonal(space)
    Ux = Matrix{T}(nodal.Dx_nodal .* transpose(invM))
    Uv = Matrix{T}(nodal.Dv_nodal .* transpose(invM))
    return PoissonStructure1D1V{typeof(space),typeof(conn),T}(
        space, conn, nodal, Ux, Uv)
end

function PoissonStructure1D1V(space::ProductDGSpace,
                              bc::ProductBoundaryConditions)
    conn = build_connectivity(space.mesh, bc)
    return PoissonStructure1D1V(space, conn)
end

function _check_poisson_state(structure::PoissonStructure1D1V,
                              u::AbstractVector)
    N = ndofs_total(structure.space)
    length(u) == N ||
        throw(DimensionMismatch("state vector has length $(length(u)); expected $N"))
    return nothing
end

function _check_poisson_gradient(structure::PoissonStructure1D1V,
                                 g::AbstractVector)
    N = ndofs_total(structure.space)
    length(g) == N ||
        throw(DimensionMismatch("gradient vector has length $(length(g)); expected $N"))
    return nothing
end

"""
    poisson_operator_matrix(structure::PoissonStructure1D1V, u)

Assemble the coefficient-space Poisson matrix `J(u)` such that
`{A,B}_h = ∇_u Aᵀ J(u) ∇_u B`. `J` is skew-symmetric by construction.
"""
function poisson_operator_matrix(structure::PoissonStructure1D1V,
                                 u::AbstractVector)
    _check_poisson_state(structure, u)
    nodal = structure.nodal
    qd = nodal.quadrature
    fvals = qd.E * u
    T = promote_type(eltype(fvals), eltype(qd.weights), eltype(structure.Ux))
    wf = Vector{T}(undef, length(fvals))
    @inbounds for q in eachindex(wf)
        wf[q] = convert(T, qd.weights[q]) * convert(T, fvals[q])
    end
    Ux = structure.Ux
    Uv = structure.Uv
    J = transpose(Ux) * (wf .* Uv) - transpose(Uv) * (wf .* Ux)
    return Matrix{T}(J)
end

"""
    poisson_apply(structure::PoissonStructure1D1V, u, gradB)

Return `J(u) * gradB` for the discrete Poisson structure without assembling
the dense matrix.
"""
function poisson_apply(structure::PoissonStructure1D1V,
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
    gv = structure.Uv * gradB
    out = transpose(structure.Ux) * (wf .* gv) -
          transpose(structure.Uv) * (wf .* gx)
    return Vector{T}(out)
end

"""
    poisson_bracket_gradients(structure, u, gradA, gradB)

Evaluate `{A,B}_h` from the coefficient-space gradient vectors `gradA` and
`gradB`.
"""
function poisson_bracket_gradients(structure::PoissonStructure1D1V,
                                   u::AbstractVector,
                                   gradA::AbstractVector,
                                   gradB::AbstractVector)
    _check_poisson_state(structure, u)
    _check_poisson_gradient(structure, gradA)
    _check_poisson_gradient(structure, gradB)
    nodal = structure.nodal
    qd = nodal.quadrature
    fvals = qd.E * u
    T = promote_type(eltype(fvals), eltype(qd.weights), eltype(gradA), eltype(gradB))
    ax = structure.Ux * gradA
    av = structure.Uv * gradA
    bx = structure.Ux * gradB
    bv = structure.Uv * gradB
    s = zero(T)
    @inbounds for q in eachindex(fvals)
        wf = convert(T, qd.weights[q]) * convert(T, fvals[q])
        s += wf * (convert(T, ax[q]) * convert(T, bv[q]) -
                   convert(T, av[q]) * convert(T, bx[q]))
    end
    return s
end

"""
    poisson_bracket(structure, A, B, u)

Evaluate `{A,B}_h` for two discrete functionals from their exact coefficient
gradients. `A` and `B` are [`AbstractDiscreteFunctional`](@ref) objects.
"""
function poisson_bracket(structure::PoissonStructure1D1V,
                         A::AbstractDiscreteFunctional,
                         B::AbstractDiscreteFunctional,
                         u::AbstractVector)
    _check_poisson_state(structure, u)
    data = structure.nodal.quadrature
    gradA = functional_gradient(A, structure.space, u, data)
    gradB = functional_gradient(B, structure.space, u, data)
    return poisson_bracket_gradients(structure, u, gradA, gradB)
end
