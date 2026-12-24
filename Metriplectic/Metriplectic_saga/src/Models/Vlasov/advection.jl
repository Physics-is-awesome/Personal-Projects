"""
    VlasovAdvection1D1V{S,FS,AF}

Semidiscrete weak-form Vlasov advection operator in 1D1V phase space:

`∂_t f + ∂_x(v f) + ∂_v(a(x,v,t) f) = 0`

with a prescribed acceleration callable `a(x,v,t)`.

The model is linear in `f` for fixed acceleration and fixed flux policies. It
does not own a time step, Maxwell fields, boundary ghost data, or a collision
operator. The default boundary-condition argument is periodic on both axes for
the planned periodic 1D1V slice; a nonperiodic model can be constructed by
passing explicit `bc` or using the keyword constructor. Nonperiodic boundary
assembly is rejected with an explicit error rather than silently dropped.
"""
struct VlasovAdvection1D1V{S,FS,AF}
    space::S
    fluxes::FS
    acceleration::AF
    bc::ProductBoundaryConditions
    connectivity::ProductConnectivity
end

function _default_periodic_product_bc()
    return ProductBoundaryConditions(
        BoundaryConditions(PeriodicBC(), PeriodicBC()),
        BoundaryConditions(PeriodicBC(), PeriodicBC()))
end

"""
    VlasovAdvection1D1V(space, fluxes, acceleration; bc=periodic both axes)

Construct the 1D1V Vlasov advection model. Both `(:hyperbolic, :Fx)` and
`(:hyperbolic, :Fv)` flux selections must be present immediately; otherwise an
`ArgumentError` is thrown.
"""
function VlasovAdvection1D1V(space::ProductDGSpace, fluxes::FluxSelection,
                             acceleration; bc::ProductBoundaryConditions=_default_periodic_product_bc())
    has_flux(fluxes, :hyperbolic, :Fx) ||
        throw(ArgumentError("VlasovAdvection1D1V requires flux selection (:hyperbolic, :Fx)"))
    has_flux(fluxes, :hyperbolic, :Fv) ||
        throw(ArgumentError("VlasovAdvection1D1V requires flux selection (:hyperbolic, :Fv)"))
    conn = build_connectivity(space.mesh, bc)
    return VlasovAdvection1D1V{typeof(space),typeof(fluxes),typeof(acceleration)}(
        space, fluxes, acceleration, bc, conn)
end

function VlasovAdvection1D1V(space::ProductDGSpace, fluxes::FluxSelection,
                             acceleration, bc::ProductBoundaryConditions)
    return VlasovAdvection1D1V(space, fluxes, acceleration; bc=bc)
end

"""
    required_flux_keys(model::VlasovAdvection1D1V)

Return the mandatory `(class, domain)` flux keys for this model.
"""
required_flux_keys(::VlasovAdvection1D1V) =
    ((:hyperbolic, :Fx), (:hyperbolic, :Fv))

"""
    model_assumptions(model::VlasovAdvection1D1V)

Return a human-readable list of discretization assumptions for reports.
"""
function model_assumptions(model::VlasovAdvection1D1V)
    space = model.space
    px, pv = cell_degrees(space)
    nqx = length(space.quadrature.nodes1)
    nqv = length(space.quadrature.nodes2)
    return String[
        "1D1V tensor-product Legendre DG",
        "polynomial degrees (px,pv)=($px,$pv)",
        "quadrature orders (nqx,nqv)=($nqx,$nqv)",
        "mesh cells (Nx,Nv)=($(ncells_x(space.mesh)),$(ncells_v(space.mesh)))",
        "x boundary periodic=$(isperiodic(model.bc.x))",
        "v boundary periodic=$(isperiodic(model.bc.v))",
        "matrix-free semidiscrete weak-form Vlasov advection",
    ]
end

"""
    vlasov_rhs!(rhs, model::VlasovAdvection1D1V, u, t)

Assemble the semidiscrete weak-form residual `R(u,t)` in `M du/dt = R(u,t)`
for the 1D1V Vlasov advection model.

Volume terms use
`J_v Vᵀ diag(w) D_x` and `J_x Vᵀ diag(w) D_v`; face terms use the
domain-selected `Fx`/`Fv` policies nodewise with tangential face measures.
Only interior and periodic faces are supported; a model with physical boundary
faces throws an `ArgumentError` (boundary-closure physics is outside this
slice).
"""
function vlasov_rhs!(rhs::AbstractVector, model::VlasovAdvection1D1V,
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
    m1 = npolys(basis.basis1)
    m2 = npolys(basis.basis2)
    nq = length(rule.weights)

    T = promote_type(eltype(rhs), eltype(u), _product_scalar_type(space), typeof(float(t)))
    fill!(rhs, zero(eltype(rhs)))

    V = tensor_vandermonde(basis, rule)
    Dx = tensor_derivative_vandermonde_x(basis, rule)
    Dv = tensor_derivative_vandermonde_y(basis, rule)

    C = reshape(u, Np, Ne)
    R = reshape(rhs, Np, Ne)

    # Volume contributions.
    fvals = Vector{T}(undef, nq)
    vol = Vector{T}(undef, Np)
    @inbounds for e in 1:Ne
        ex, ev = cell_indices(mesh, e)
        xel = element(xmesh(mesh), ex)
        vel = element(vmesh(mesh), ev)
        el = ProductElement(xel, vel)
        Jx = jacobian_x(el)
        Jv = jacobian_v(el)
        fill!(vol, zero(T))
        for q in 1:nq
            s = zero(T)
            for mp in 1:Np
                s += convert(T, V[q, mp]) * convert(T, C[mp, e])
            end
            fvals[q] = s
        end
        for q in 1:nq
            ξ, η = rule.points[q]
            xq = reference_to_physical(xel, ξ)
            vq = reference_to_physical(vel, η)
            w = convert(T, rule.weights[q])
            fq = fvals[q]
            vxz = convert(T, vq)
            acc = convert(T, model.acceleration(xq, vq, t))
            cx = w * vxz * fq * convert(T, Jv)
            cv = w * acc * fq * convert(T, Jx)
            for mp in 1:Np
                vol[mp] += cx * convert(T, Dx[q, mp]) + cv * convert(T, Dv[q, mp])
            end
        end
        for mp in 1:Np
            R[mp, e] += vol[mp]
        end
    end

    # x-face contributions.
    if !isempty(conn.xinterior) || !isempty(conn.xperiodic)
        Tplus_x, Tminus_x = x_face_trace_matrices(basis, rule)
        nqv = size(Tplus_x, 1)
        fminus = Vector{T}(undef, nqv)
        fplus = Vector{T}(undef, nqv)
        fluxx = Vector{T}(undef, nqv)
        xfaces_list = vcat(conn.xinterior, conn.xperiodic)
        for face in xfaces_list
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
                vq = reference_to_physical(elm.v, rule.nodes2[q])
                fluxx[q] = convert(T, advection_flux(policy, s1, s2, vq))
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

    # v-face contributions.
    if !isempty(conn.vinterior) || !isempty(conn.vperiodic)
        Tplus_v, Tminus_v = v_face_trace_matrices(basis, rule)
        nqx = size(Tplus_v, 1)
        fminus = Vector{T}(undef, nqx)
        fplus = Vector{T}(undef, nqx)
        fluxv = Vector{T}(undef, nqx)
        vfaces_list = vcat(conn.vinterior, conn.vperiodic)
        for face in vfaces_list
            policy = select_flux(model.fluxes, :hyperbolic, :Fv)
            elm = phase_element(space, face.minus)
            wface = v_face_weights(rule, elm)
            v_face = reference_to_physical(elm.v, one(eltype(elm.v.b)))
            cm = view(C, :, face.minus)
            cp = view(C, :, face.plus)
            for q in 1:nqx
                s1 = zero(T)
                s2 = zero(T)
                for mp in 1:Np
                    s1 += convert(T, Tplus_v[q, mp]) * convert(T, cm[mp])
                    s2 += convert(T, Tminus_v[q, mp]) * convert(T, cp[mp])
                end
                fminus[q] = s1
                fplus[q] = s2
                xq = reference_to_physical(elm.x, rule.nodes1[q])
                speed = model.acceleration(xq, v_face, t)
                fluxv[q] = convert(T, advection_flux(policy, s1, s2, speed))
            end
            for mp in 1:Np
                lsum = zero(T)
                rsum = zero(T)
                for q in 1:nqx
                    wf = convert(T, wface[q]) * fluxv[q]
                    lsum += convert(T, Tplus_v[q, mp]) * wf
                    rsum += convert(T, Tminus_v[q, mp]) * wf
                end
                R[mp, face.minus] -= lsum
                R[mp, face.plus] += rsum
            end
        end
    end

    return rhs
end

"""
    vlasov_advection_matrix(model::VlasovAdvection1D1V; t=0.0)

Assemble the sparse matrix `L(t)` of the semidiscrete operator such that
`L(t) * u == vlasov_rhs!(..., model, u, t)` for fixed `t` and fixed
acceleration. Intended for small verification problems, not production.
"""
function vlasov_advection_matrix(model::VlasovAdvection1D1V; t::Real=0.0)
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

vlasov_advection_matrix(model::VlasovAdvection1D1V, t::Real) =
    vlasov_advection_matrix(model; t=t)

"""
    mass_functional(space::ProductDGSpace, u)

Discrete phase-space mass functional
`M(u) = ∑_e h_{x,e_x} h_{v,e_v} C_{e,m(0,0)}` for global coefficient vector
`u`.
"""
function mass_functional(space::ProductDGSpace, u::AbstractVector)
    N = ndofs_total(space)
    length(u) == N ||
        throw(ArgumentError("global vector has length $(length(u)); expected $N"))
    T = promote_type(eltype(u), _product_scalar_type(space))
    s = zero(T)
    @inbounds for e in 1:ncells(space)
        ex, ev = cell_indices(space.mesh, e)
        hx = element_length(element(xmesh(space.mesh), ex))
        hv = element_length(element(vmesh(space.mesh), ev))
        idx = global_dof(space, e, 1) # local mode m(0,0) = 1
        s += convert(T, hx) * convert(T, hv) * convert(T, u[idx])
    end
    return s
end

mass_functional(space::ProductDGSpace, field::ProductDGField) =
    mass_functional(space, to_global_vector(field))
