"""
    VlasovAdvection1D2V{S,FS,A1,A2}

Semidiscrete weak-form Vlasov advection on a genuine 1D2V phase-space product
DG space:

    ∂_t f + ∂_x(v1 f) + ∂_{v1}(a1(x,v1,v2,t) f)
          + ∂_{v2}(a2(x,v1,v2,t) f) = 0.

The selected flux policies must explicitly include `(:hyperbolic,:Fx)`,
`(:hyperbolic,:Fv1)`, and `(:hyperbolic,:Fv2)`; the two velocity directions are
never aliased to the legacy `:Fv` key. Nonperiodic boundary faces are rejected
explicitly in this slice.
"""
struct VlasovAdvection1D2V{S,FS,A1,A2,BC,C}
    space::S
    fluxes::FS
    acceleration1::A1
    acceleration2::A2
    bc::BC
    connectivity::C
end

function _default_periodic_product_bc_1d2v()
    pbc() = BoundaryConditions(PeriodicBC(), PeriodicBC())
    return ProductBoundaryConditions1D2V(pbc(), pbc(), pbc())
end

function VlasovAdvection1D2V(space::ProductDGSpace1D2V,
                             fluxes::FluxSelection,
                             acceleration1, acceleration2;
                             bc::ProductBoundaryConditions1D2V=_default_periodic_product_bc_1d2v())
    has_flux(fluxes, :hyperbolic, :Fx) ||
        throw(ArgumentError("VlasovAdvection1D2V requires flux selection (:hyperbolic, :Fx)"))
    has_flux(fluxes, :hyperbolic, :Fv1) ||
        throw(ArgumentError("VlasovAdvection1D2V requires flux selection (:hyperbolic, :Fv1); legacy :Fv is not aliased"))
    has_flux(fluxes, :hyperbolic, :Fv2) ||
        throw(ArgumentError("VlasovAdvection1D2V requires flux selection (:hyperbolic, :Fv2); legacy :Fv is not aliased"))
    conn = build_connectivity(space.mesh, bc)
    return VlasovAdvection1D2V{typeof(space),typeof(fluxes),
                               typeof(acceleration1),typeof(acceleration2),
                               typeof(bc),typeof(conn)}(
        space, fluxes, acceleration1, acceleration2, bc, conn)
end

function VlasovAdvection1D2V(space::ProductDGSpace1D2V,
                             fluxes::FluxSelection,
                             acceleration1, acceleration2,
                             bc::ProductBoundaryConditions1D2V)
    return VlasovAdvection1D2V(space, fluxes, acceleration1, acceleration2;
                               bc=bc)
end

function VlasovAdvection1D2V(space::ProductDGSpace1D2V,
                             fluxes::FluxSelection,
                             accelerations::Tuple{Any,Any};
                             bc::ProductBoundaryConditions1D2V=_default_periodic_product_bc_1d2v())
    return VlasovAdvection1D2V(space, fluxes,
                               accelerations[1], accelerations[2]; bc=bc)
end

required_flux_keys(::VlasovAdvection1D2V) =
    ((:hyperbolic, :Fx), (:hyperbolic, :Fv1), (:hyperbolic, :Fv2))

function model_assumptions(model::VlasovAdvection1D2V)
    space = model.space
    px, pv1, pv2 = cell_degrees(space)
    nqx = length(space.quadrature.nodes1)
    nqv1 = length(space.quadrature.nodes2)
    nqv2 = length(space.quadrature.nodes3)
    return String[
        "1D2V tensor-product Legendre DG",
        "polynomial degrees (px,pv1,pv2)=($px,$pv1,$pv2)",
        "quadrature orders (nqx,nqv1,nqv2)=($nqx,$nqv1,$nqv2)",
        "mesh cells (Nx,Nv1,Nv2)=($(ncells_x(space.mesh)),$(ncells_v1(space.mesh)),$(ncells_v2(space.mesh)))",
        "x boundary periodic=$(isperiodic(model.bc.x))",
        "v1 boundary periodic=$(isperiodic(model.bc.v1))",
        "v2 boundary periodic=$(isperiodic(model.bc.v2))",
        "matrix-free semidiscrete weak-form Vlasov advection",
    ]
end

function _validate_vlasov_boundaries(model::VlasovAdvection1D2V)
    conn = model.connectivity
    if !isempty(conn.xboundary) || !isempty(conn.v1boundary) ||
       !isempty(conn.v2boundary)
        throw(ArgumentError("Vlasov 1D2V assembly encountered nonperiodic boundary faces; physical boundary-closure physics is outside this slice (xboundary=$(length(conn.xboundary)), v1boundary=$(length(conn.v1boundary)), v2boundary=$(length(conn.v2boundary)))"))
    end
    return true
end

function validate_vlasov_closures(model::VlasovAdvection1D2V,
                                  closures::BoundaryClosureSet)
    return validate_closures(closures, model.bc)
end

function vlasov_rhs!(rhs::AbstractVector, model::VlasovAdvection1D2V,
                     u::AbstractVector, t::Real)
    space = model.space
    N = ndofs_total(space)
    length(rhs) == N ||
        throw(DimensionMismatch("rhs has length $(length(rhs)); expected $N"))
    length(u) == N ||
        throw(DimensionMismatch("u has length $(length(u)); expected $N"))

    _validate_vlasov_boundaries(model)

    basis = space.basis
    rule = space.quadrature
    mesh = space.mesh
    conn = model.connectivity
    Np = ndofs_per_cell(space)
    Ne = ncells(space)
    nq = length(rule.weights)

    T = promote_type(eltype(rhs), eltype(u), _product_scalar_type(space),
                     typeof(float(t)))
    fill!(rhs, zero(eltype(rhs)))

    V = tensor_vandermonde(basis, rule)
    Dx = tensor_derivative_vandermonde_x(basis, rule)
    Dv1 = tensor_derivative_vandermonde_v1(basis, rule)
    Dv2 = tensor_derivative_vandermonde_v2(basis, rule)

    C = reshape(u, Np, Ne)
    R = reshape(rhs, Np, Ne)

    fvals = Vector{T}(undef, nq)
    vol = Vector{T}(undef, Np)
    @inbounds for e in 1:Ne
        ex, ev1, ev2 = cell_indices(mesh, e)
        xel = element(xmesh(mesh), ex)
        v1el = element(v1mesh(mesh), ev1)
        v2el = element(v2mesh(mesh), ev2)
        el = ProductElement1D2V(xel, v1el, v2el)
        Jx = jacobian_x(el)
        Jv1 = jacobian_v1(el)
        Jv2 = jacobian_v2(el)
        fill!(vol, zero(T))
        for q in 1:nq
            s = zero(T)
            for mp in 1:Np
                s += convert(T, V[q, mp]) * convert(T, C[mp, e])
            end
            fvals[q] = s
        end
        for q in 1:nq
            ξ, η, ζ = rule.points[q]
            xq = reference_to_physical(xel, ξ)
            v1q = reference_to_physical(v1el, η)
            v2q = reference_to_physical(v2el, ζ)
            w = convert(T, rule.weights[q])
            fq = fvals[q]
            speed_x = convert(T, v1q)
            a1 = convert(T, model.acceleration1(xq, v1q, v2q, t))
            a2 = convert(T, model.acceleration2(xq, v1q, v2q, t))
            cx = w * speed_x * fq * convert(T, Jv1 * Jv2)
            c1 = w * a1 * fq * convert(T, Jx * Jv2)
            c2 = w * a2 * fq * convert(T, Jx * Jv1)
            for mp in 1:Np
                vol[mp] += cx * convert(T, Dx[q, mp]) +
                           c1 * convert(T, Dv1[q, mp]) +
                           c2 * convert(T, Dv2[q, mp])
            end
        end
        for mp in 1:Np
            R[mp, e] += vol[mp]
        end
    end

    # x-face contributions: flux v1*f, tangential (v1,v2) quadrature.
    if !isempty(conn.xinterior) || !isempty(conn.xperiodic)
        Tplus_x, Tminus_x = x_face_trace_matrices(basis, rule)
        nq2 = length(rule.nodes2)
        nqv = size(Tplus_x, 1)
        fminus = Vector{T}(undef, nqv)
        fplus = Vector{T}(undef, nqv)
        fluxx = Vector{T}(undef, nqv)
        xfaces_list = vcat(conn.xinterior, conn.xperiodic)
        @inbounds for face in xfaces_list
            policy = select_flux(model.fluxes, :hyperbolic, :Fx)
            elm = phase_element(space, face.minus)
            wface = x_face_weights(rule, elm)
            cm = view(C, :, face.minus)
            cp = view(C, :, face.plus)
            for q in 1:nqv
                s1 = zero(T)
                s2 = zero(T)
                for mp in 1:Np
                    s1 += convert(T, Tplus_x[q, mp]) * convert(T, cm[mp])
                    s2 += convert(T, Tminus_x[q, mp]) * convert(T, cp[mp])
                end
                fminus[q] = s1
                fplus[q] = s2
                q2 = mod(q - 1, nq2) + 1
                v1q = reference_to_physical(elm.v1, rule.nodes2[q2])
                fluxx[q] = convert(T, advection_flux(policy, s1, s2, v1q))
            end
            for mp in 1:Np
                lsum = zero(T)
                rsum = zero(T)
                for q in 1:nqv
                    wf = convert(T, wface[q]) * fluxx[q]
                    lsum += convert(T, Tplus_x[q, mp]) * wf
                    rsum += convert(T, Tminus_x[q, mp]) * wf
                end
                R[mp, face.minus] -= lsum
                R[mp, face.plus] += rsum
            end
        end
    end

    # v1-face contributions: flux a1*f, tangential (x,v2) quadrature.
    if !isempty(conn.v1interior) || !isempty(conn.v1periodic)
        Tplus_v1, Tminus_v1 = v1_face_trace_matrices(basis, rule)
        nqx = length(rule.nodes1)
        nq2 = length(rule.nodes2)
        nq3 = length(rule.nodes3)
        nqf = size(Tplus_v1, 1)
        fminus = Vector{T}(undef, nqf)
        fplus = Vector{T}(undef, nqf)
        fluxv1 = Vector{T}(undef, nqf)
        v1faces_list = vcat(conn.v1interior, conn.v1periodic)
        @inbounds for face in v1faces_list
            policy = select_flux(model.fluxes, :hyperbolic, :Fv1)
            elm = phase_element(space, face.minus)
            wface = v1_face_weights(rule, elm)
            v1_face = reference_to_physical(elm.v1, one(eltype(elm.v1.b)))
            cm = view(C, :, face.minus)
            cp = view(C, :, face.plus)
            for q in 1:nqf
                s1 = zero(T)
                s2 = zero(T)
                for mp in 1:Np
                    s1 += convert(T, Tplus_v1[q, mp]) * convert(T, cm[mp])
                    s2 += convert(T, Tminus_v1[q, mp]) * convert(T, cp[mp])
                end
                fminus[q] = s1
                fplus[q] = s2
                q1 = mod(q - 1, nqx) + 1
                q3 = fld(q - 1, nqx) + 1
                xq = reference_to_physical(elm.x, rule.nodes1[q1])
                v2q = reference_to_physical(elm.v2, rule.nodes3[q3])
                speed = model.acceleration1(xq, v1_face, v2q, t)
                fluxv1[q] = convert(T, advection_flux(policy, s1, s2, speed))
            end
            for mp in 1:Np
                lsum = zero(T)
                rsum = zero(T)
                for q in 1:nqf
                    wf = convert(T, wface[q]) * fluxv1[q]
                    lsum += convert(T, Tplus_v1[q, mp]) * wf
                    rsum += convert(T, Tminus_v1[q, mp]) * wf
                end
                R[mp, face.minus] -= lsum
                R[mp, face.plus] += rsum
            end
        end
    end

    # v2-face contributions: flux a2*f, tangential (x,v1) quadrature.
    if !isempty(conn.v2interior) || !isempty(conn.v2periodic)
        Tplus_v2, Tminus_v2 = v2_face_trace_matrices(basis, rule)
        nqx = length(rule.nodes1)
        nq3 = length(rule.nodes3)
        nqf = size(Tplus_v2, 1)
        fminus = Vector{T}(undef, nqf)
        fplus = Vector{T}(undef, nqf)
        fluxv2 = Vector{T}(undef, nqf)
        v2faces_list = vcat(conn.v2interior, conn.v2periodic)
        @inbounds for face in v2faces_list
            policy = select_flux(model.fluxes, :hyperbolic, :Fv2)
            elm = phase_element(space, face.minus)
            wface = v2_face_weights(rule, elm)
            v2_face = reference_to_physical(elm.v2, one(eltype(elm.v2.b)))
            cm = view(C, :, face.minus)
            cp = view(C, :, face.plus)
            for q in 1:nqf
                s1 = zero(T)
                s2 = zero(T)
                for mp in 1:Np
                    s1 += convert(T, Tplus_v2[q, mp]) * convert(T, cm[mp])
                    s2 += convert(T, Tminus_v2[q, mp]) * convert(T, cp[mp])
                end
                fminus[q] = s1
                fplus[q] = s2
                q1 = mod(q - 1, nqx) + 1
                q2 = fld(q - 1, nqx) + 1
                xq = reference_to_physical(elm.x, rule.nodes1[q1])
                v1q = reference_to_physical(elm.v1, rule.nodes2[q2])
                speed = model.acceleration2(xq, v1q, v2_face, t)
                fluxv2[q] = convert(T, advection_flux(policy, s1, s2, speed))
            end
            for mp in 1:Np
                lsum = zero(T)
                rsum = zero(T)
                for q in 1:nqf
                    wf = convert(T, wface[q]) * fluxv2[q]
                    lsum += convert(T, Tplus_v2[q, mp]) * wf
                    rsum += convert(T, Tminus_v2[q, mp]) * wf
                end
                R[mp, face.minus] -= lsum
                R[mp, face.plus] += rsum
            end
        end
    end

    return rhs
end

function vlasov_advection_matrix(model::VlasovAdvection1D2V; t::Real=0.0)
    space = model.space
    N = ndofs_total(space)
    T = promote_type(_product_scalar_type(space), Float64)
    rows = Int[]
    cols = Int[]
    vals = T[]
    e = zeros(T, N)
    y = zeros(T, N)
    for j in 1:N
        fill!(e, zero(T))
        e[j] = one(T)
        vlasov_rhs!(y, model, e, t)
        for i in 1:N
            val = y[i]
            if !iszero(val)
                push!(rows, i)
                push!(cols, j)
                push!(vals, convert(T, val))
            end
        end
    end
    return sparse(rows, cols, vals, N, N)
end

vlasov_advection_matrix(model::VlasovAdvection1D2V, t::Real) =
    vlasov_advection_matrix(model; t=t)

function mass_functional(space::ProductDGSpace1D2V, u::AbstractVector)
    N = ndofs_total(space)
    length(u) == N ||
        throw(ArgumentError("global vector has length $(length(u)); expected $N"))
    T = promote_type(eltype(u), _product_scalar_type(space))
    s = zero(T)
    @inbounds for e in 1:ncells(space)
        ex, ev1, ev2 = cell_indices(space.mesh, e)
        hx = element_length(element(xmesh(space.mesh), ex))
        hv1 = element_length(element(v1mesh(space.mesh), ev1))
        hv2 = element_length(element(v2mesh(space.mesh), ev2))
        idx = global_dof(space, e, 1)
        s += convert(T, hx * hv1 * hv2) * convert(T, u[idx])
    end
    return s
end

mass_functional(space::ProductDGSpace1D2V, field::ProductDGField1D2V) =
    mass_functional(space, to_global_vector(field))
