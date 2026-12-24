"""
    jump(u_minus, u_plus)

Normal-signed jump of scalar traces at a face, using the default 1D orientation
`n_minus = +1`, `n_plus = -1`: `jump = u_minus - u_plus`.

The two-trace form is appropriate for a face whose left/negative-side element
is on the `left` of the face and whose right element is on the `right`.
"""
jump(u_minus::Real, u_plus::Real) = u_minus - u_plus

"""
    jump(u_minus, u_plus, n_minus, n_plus)

Normal-signed scalar jump `u_minus * n_minus + u_plus * n_plus`.
"""
jump(u_minus::Real, u_plus::Real, n_minus::Real, n_plus::Real) =
    u_minus * n_minus + u_plus * n_plus

"""
    average(u_minus, u_plus)

Face average `(u_minus + u_plus) / 2` of scalar traces.
"""
average(u_minus::Real, u_plus::Real) = (u_minus + u_plus) / 2

"""
    jump(field::DGField, face)

Normal-signed jump of `field` across an `InteriorFace` or `PeriodicFace`,
oriented from the left/negative side to the right/positive side.
"""
function jump(field::DGField, face::Union{InteriorFace,PeriodicFace})
    u_minus, u_plus = interface_traces(field, face)
    return jump(u_minus, u_plus)
end

"""
    average(field::DGField, face)

Average of the two traces of `field` at an `InteriorFace` or `PeriodicFace`.
"""
function average(field::DGField, face::Union{InteriorFace,PeriodicFace})
    u_minus, u_plus = interface_traces(field, face)
    return average(u_minus, u_plus)
end

"""
    reference_broken_gradient_block(basis::LegendreBasis, rule::GaussLegendreRule)

Return the reference-element matrix
`G[a,b] = ∫_{-1}^{1} P_a(ξ) P_b'(ξ) dξ`.
This is the local broken-gradient volume block for an affine physical element:
the physical Jacobian cancels in `∫_K φ_a ∂_x φ_b dx`.

Choose a quadrature rule exact for polynomials of degree `2p - 1`.
"""
function reference_broken_gradient_block(basis::LegendreBasis, rule::GaussLegendreRule)
    V = vandermonde(basis, rule.nodes)
    D = derivative_vandermonde(basis, rule.nodes)
    return V' * (rule.weights .* D)
end

"""
    broken_gradient_matrix(space::DGSpace)

Assemble the global broken-gradient volume matrix `G^vol` in the element-major
global DOF ordering.

`G^vol` is block diagonal, with block `a,b = ∫_K φ_a ∂_x φ_b dx` on every
element. On affine elements with the Legendre basis this block equals
`∫_{-1}^{1} P_a P_b' dξ`, independent of the element Jacobian. The matrix maps
coefficient vectors to the volume part of the weak gradient before the global
mass solve and before face lifting.
"""
function broken_gradient_matrix(space::DGSpace)
    Np = ndofs_per_cell(space)
    Ne = ncells(space)
    N = Np * Ne
    G = reference_broken_gradient_block(space.basis, space.quadrature)
    T = eltype(G)
    rows = Int[]
    cols = Int[]
    vals = T[]
    @inbounds for e in 1:Ne
        off = (e - 1) * Np
        for b in 1:Np, a in 1:Np
            val = G[a, b]
            if !iszero(val)
                push!(rows, off + a)
                push!(cols, off + b)
                push!(vals, val)
            end
        end
    end
    return sparse(rows, cols, vals, N, N)
end

function _append_face_lifting_entries!(rows::Vector{Int}, cols::Vector{Int},
                                       vals::Vector{T},
                                       face::Union{InteriorFace,PeriodicFace},
                                       gL::AbstractVector, gR::AbstractVector,
                                       Np::Integer) where {T}
    eL = face.left
    eR = face.right
    offL = (eL - 1) * Np
    offR = (eR - 1) * Np
    half = one(T) / 2
    @inbounds for b in 1:Np, a in 1:Np
        gLa = convert(T, gL[a])
        gLb = convert(T, gL[b])
        gRa = convert(T, gR[a])
        gRb = convert(T, gR[b])
        # Rows in left element, columns in left element.
        push!(rows, offL + a)
        push!(cols, offL + b)
        push!(vals, -half * gLa * gLb)
        # Rows in left element, columns in right element.
        push!(rows, offL + a)
        push!(cols, offR + b)
        push!(vals, half * gLa * gRb)
        # Rows in right element, columns in left element.
        push!(rows, offR + a)
        push!(cols, offL + b)
        push!(vals, -half * gRa * gLb)
        # Rows in right element, columns in right element.
        push!(rows, offR + a)
        push!(cols, offR + b)
        push!(vals, half * gRa * gRb)
    end
    return nothing
end

"""
    face_lifting_matrix(space::DGSpace, face::Union{InteriorFace,PeriodicFace})
    face_lifting_matrix(space::DGSpace, conn::MeshConnectivity)
    face_lifting_matrix(space::DGSpace)
    face_lifting_matrix(space::DGSpace, bc::BoundaryConditions)

Assemble the pre-mass-inverse face lifting matrix `R^face` in the element-major
global DOF ordering.

In 1D a face is a point, so the face integral is point evaluation. For a face
between elements `eL` (left, trace at `ξ = +1`) and `eR` (right, trace at
`ξ = -1`) with outward normals `n^- = +1`, `n^+ = -1`, the lifting definition
is `∫_Ω R_F(⟦w⟧) τ dx = -∫_F ⟦w⟧ average{τ} ds`, which gives

    R^face[row (i), col (j)] = -(1/2) * basis_trace_i * jump_trace_j.

Boundary faces are omitted, which imposes homogeneous zero normal flux for the
lifting term. Periodic faces are included as ordinary wrap-around faces.

The single-face methods return the contribution of that face only; `D_h` is
formed after applying the global mass inverse to `G^vol + R^face`.
"""
function face_lifting_matrix(space::DGSpace, face::Union{InteriorFace,PeriodicFace})
    Np = ndofs_per_cell(space)
    N = ndofs_total(space)
    gL = evaluate(space.basis, 1.0)   # trace on the right boundary of the left element
    gR = evaluate(space.basis, -1.0)  # trace on the left boundary of the right element
    rows = Int[]
    cols = Int[]
    vals = eltype(gL)[]
    _append_face_lifting_entries!(rows, cols, vals, face, gL, gR, Np)
    return sparse(rows, cols, vals, N, N)
end

function face_lifting_matrix(space::DGSpace, conn::MeshConnectivity)
    Np = ndofs_per_cell(space)
    N = ndofs_total(space)
    gL = evaluate(space.basis, 1.0)
    gR = evaluate(space.basis, -1.0)
    rows = Int[]
    cols = Int[]
    vals = eltype(gL)[]
    @inbounds for face in conn.interior
        _append_face_lifting_entries!(rows, cols, vals, face, gL, gR, Np)
    end
    @inbounds for face in conn.periodic
        _append_face_lifting_entries!(rows, cols, vals, face, gL, gR, Np)
    end
    return sparse(rows, cols, vals, N, N)
end

function face_lifting_matrix(space::DGSpace)
    conn = build_connectivity(space.mesh)
    return face_lifting_matrix(space, conn)
end

function face_lifting_matrix(space::DGSpace, bc::BoundaryConditions)
    conn = build_connectivity(space.mesh, bc)
    return face_lifting_matrix(space, conn)
end

function _mass_inverse_row_scale(space::DGSpace{<:LegendreBasis,<:GaussLegendreRule},
                                 A::AbstractMatrix)
    d = global_mass_diagonal(space)
    return spdiagm(0 => 1 ./ d) * A
end

"""
    lifting_matrix(space::DGSpace{<:LegendreBasis,<:GaussLegendreRule}, face)
    lifting_matrix(space, conn::MeshConnectivity)
    lifting_matrix(space)
    lifting_matrix(space, bc::BoundaryConditions)

Return the lifting operator `M^{-1} R^face` in coefficient space. For the
affine Legendre basis the mass matrix is diagonal, so this is an `O(N)` row
scaling of [`face_lifting_matrix`](@ref) and the result is sparse.

The single-face form has nonzero rows and columns only on the two elements
adjacent to that face.
"""
function lifting_matrix(space::DGSpace{<:LegendreBasis,<:GaussLegendreRule},
                        face::Union{InteriorFace,PeriodicFace})
    return _mass_inverse_row_scale(space, face_lifting_matrix(space, face))
end

function lifting_matrix(space::DGSpace{<:LegendreBasis,<:GaussLegendreRule},
                        conn::MeshConnectivity)
    return _mass_inverse_row_scale(space, face_lifting_matrix(space, conn))
end

function lifting_matrix(space::DGSpace{<:LegendreBasis,<:GaussLegendreRule})
    conn = build_connectivity(space.mesh)
    return lifting_matrix(space, conn)
end

function lifting_matrix(space::DGSpace{<:LegendreBasis,<:GaussLegendreRule},
                        bc::BoundaryConditions)
    conn = build_connectivity(space.mesh, bc)
    return lifting_matrix(space, conn)
end

"""
    dg_gradient_matrix(space::DGSpace{<:LegendreBasis,<:GaussLegendreRule}, conn)
    dg_gradient_matrix(space)
    dg_gradient_matrix(space, bc::BoundaryConditions)

Assemble the global scalar 1D DG discrete gradient

    D_h = M^{-1} (G^vol + R^face),

where `M` is the block-diagonal DG mass matrix, `G^vol` is the broken-gradient
volume matrix, and `R^face` is the face lifting matrix.

For the affine Legendre basis, `M^{-1}` is an exact diagonal scaling and
`D_h` is sparse. Boundary faces carry no lifting, so on a mesh with open
boundaries `D_h` acts as the exact derivative on continuous polynomials. The
matrix acts on element-major global coefficient vectors.
"""
function dg_gradient_matrix(space::DGSpace{<:LegendreBasis,<:GaussLegendreRule},
                            conn::MeshConnectivity)
    Q = broken_gradient_matrix(space) + face_lifting_matrix(space, conn)
    return _mass_inverse_row_scale(space, Q)
end

function dg_gradient_matrix(space::DGSpace{<:LegendreBasis,<:GaussLegendreRule})
    conn = build_connectivity(space.mesh)
    return dg_gradient_matrix(space, conn)
end

function dg_gradient_matrix(space::DGSpace{<:LegendreBasis,<:GaussLegendreRule},
                            bc::BoundaryConditions)
    conn = build_connectivity(space.mesh, bc)
    return dg_gradient_matrix(space, conn)
end
