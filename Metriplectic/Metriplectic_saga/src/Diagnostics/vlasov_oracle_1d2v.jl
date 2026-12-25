"""
Periodic 1D2V free-streaming convergence oracle.

The private fixed-step RK4 routine is diagnostic only. This oracle tests the
Vlasov transport operator independently of the metriplectic metric flow.
"""

"""
    vlasov_1d2v_free_streaming_initial_data(x, v1, v2)

Smooth, positive, periodic-in-`x` data for the exact free-streaming test.
"""
vlasov_1d2v_free_streaming_initial_data(x, v1, v2) =
    exp(-0.15 * (v1^2 + v2^2)) * (1 + 0.1 * cos(x))

"""
    exact_vlasov_1d2v_free_streaming(f0, t, xbounds, x, v1, v2)

Evaluate the exact solution `f(t,x,v1,v2)=f0(x-v1*t,v1,v2)` on a periodic
spatial interval. The velocity coordinates are constant along this
zero-acceleration characteristic.
"""
function exact_vlasov_1d2v_free_streaming(f0, t::Real,
                                         xbounds::Tuple{<:Real,<:Real},
                                         x::Real, v1::Real, v2::Real)
    xa, xb = xbounds
    Lx = xb - xa
    (isfinite(Lx) && Lx > 0) ||
        throw(ArgumentError("spatial interval must have finite positive length"))
    x0 = mod(x - v1 * t - xa, Lx) + xa
    return f0(x0, v1, v2)
end

function _vlasov_1d2v_rk4_integrate(model::VlasovAdvection1D2V,
                                    u0::AbstractVector, T::Real, dt::Real)
    space = model.space
    N = ndofs_total(space)
    length(u0) == N ||
        throw(DimensionMismatch("u0 has length $(length(u0)); expected $N"))
    Tf = Float64(T)
    dtf = Float64(dt)
    (isfinite(Tf) && Tf >= 0) ||
        throw(ArgumentError("final time T must be finite and nonnegative, got $T"))
    (isfinite(dtf) && dtf > 0) ||
        throw(ArgumentError("time step dt must be finite and positive, got $dt"))

    nsteps = Tf == 0 ? 0 : max(1, ceil(Int, Tf / dtf))
    h = nsteps == 0 ? 0.0 : Tf / nsteps
    Twork = promote_type(eltype(u0), _product_scalar_type(space), Float64)
    u = Vector{Twork}(u0)
    k1 = zeros(Twork, N)
    k2 = zeros(Twork, N)
    k3 = zeros(Twork, N)
    k4 = zeros(Twork, N)
    stage = zeros(Twork, N)

    for n in 1:nsteps
        vlasov_rhs!(k1, model, u, (n - 1) * h)
        global_mass_solve!(k1, space, k1)
        stage .= u .+ (h / 2) .* k1
        vlasov_rhs!(k2, model, stage, (n - 0.5) * h)
        global_mass_solve!(k2, space, k2)
        stage .= u .+ (h / 2) .* k2
        vlasov_rhs!(k3, model, stage, (n - 0.5) * h)
        global_mass_solve!(k3, space, k3)
        stage .= u .+ h .* k3
        vlasov_rhs!(k4, model, stage, n * h)
        global_mass_solve!(k4, space, k4)
        u .+= (h / 6) .* (k1 .+ 2 .* k2 .+ 2 .* k3 .+ k4)
    end
    return (u=u, dt=h, nsteps=nsteps)
end

function _make_vlasov_1d2v_free_streaming_model(
        space::ProductDGSpace1D2V, policy::AbstractFlux)
    fluxes = FluxSelection((:hyperbolic, :Fx) => policy,
                           (:hyperbolic, :Fv1) => policy,
                           (:hyperbolic, :Fv2) => policy)
    bc = ProductBoundaryConditions1D2V(
        xperiodic=true, v1periodic=true, v2periodic=true)
    return VlasovAdvection1D2V(
        space, fluxes, (x, v1, v2, t) -> 0.0,
        (x, v1, v2, t) -> 0.0; bc=bc)
end

function _vlasov_1d2v_l2_norm(space::ProductDGSpace1D2V,
                              delta::AbstractVector)
    return sqrt(max(0.0, dot(delta, global_mass_apply(space, delta))))
end

function _vlasov_1d2v_exact_error(space::ProductDGSpace1D2V,
                                  u::AbstractVector, f0, t::Real,
                                  xbounds::Tuple{<:Real,<:Real})
    exact = (x, v1, v2) ->
        exact_vlasov_1d2v_free_streaming(f0, t, xbounds, x, v1, v2)
    target = to_global_vector(project_field(exact, space; T=eltype(u)))
    return _vlasov_1d2v_l2_norm(space, u .- target)
end

"""
    vlasov_1d2v_spatial_convergence(; Nx_values=(2,4,8), ...)

Run an `x`-mesh refinement study for periodic free streaming, holding the
velocity mesh, polynomial degrees, quadrature, final time, and time step fixed.
Each row includes the L2 coefficient error against the projection of the exact
characteristic solution, mass drift, and observed spatial order.
"""
function vlasov_1d2v_spatial_convergence(;
        Nx_values=(2, 4, 8), Nv1::Integer=2, Nv2::Integer=2,
        px::Integer=2, pv1::Integer=2, pv2::Integer=2,
        T::Real=0.1, dt::Real=0.01,
        xbounds::Tuple{<:Real,<:Real}=(-pi, pi),
        v1bounds::Tuple{<:Real,<:Real}=(-2.0, 2.0),
        v2bounds::Tuple{<:Real,<:Real}=(-2.0, 2.0),
        f0=vlasov_1d2v_free_streaming_initial_data,
        policy::AbstractFlux=Central())
    nx_values = collect(Int, Nx_values)
    (!isempty(nx_values) && all(>(0), nx_values) &&
     all(diff(nx_values) .> 0)) ||
        throw(ArgumentError("Nx_values must be positive and strictly increasing"))
    for (name, bounds) in ((:x, xbounds), (:v1, v1bounds), (:v2, v2bounds))
        isfinite(bounds[1]) && isfinite(bounds[2]) && bounds[2] > bounds[1] ||
            throw(ArgumentError("$name bounds must be finite and increasing"))
    end
    Nv1 > 0 && Nv2 > 0 ||
        throw(ArgumentError("velocity cell counts must be positive"))
    min(px, pv1, pv2) >= 0 ||
        throw(ArgumentError("polynomial degrees must be nonnegative"))

    rows = NamedTuple[]
    previous_error = nothing
    previous_nx = nothing
    for Nx in nx_values
        mesh = uniform_product_mesh_1d2v(
            xbounds[1], xbounds[2], Nx,
            v1bounds[1], v1bounds[2], Nv1,
            v2bounds[1], v2bounds[2], Nv2)
        space = ProductDGSpace1D2V(
            px, pv1, pv2, px + 3, pv1 + 3, pv2 + 3, mesh)
        model = _make_vlasov_1d2v_free_streaming_model(space, policy)
        u0 = to_global_vector(project_field(f0, space))
        initial_mass = mass_functional(space, u0)
        integ = _vlasov_1d2v_rk4_integrate(model, u0, T, dt)
        error = _vlasov_1d2v_exact_error(space, integ.u, f0, T, xbounds)
        rate = previous_error === nothing ? nothing :
            log(previous_error / error) / log(Nx / previous_nx)
        push!(rows, (
            Nx=Nx, Nv1=Nv1, Nv2=Nv2, px=px, pv1=pv1, pv2=pv2,
            nqx=px + 3, nqv1=pv1 + 3, nqv2=pv2 + 3,
            T=Float64(T), dt=integ.dt, nsteps=integ.nsteps,
            error=error,
            mass_drift=mass_functional(space, integ.u) - initial_mass,
            observed_order=rate))
        previous_error = error
        previous_nx = Nx
    end
    return rows
end

"""
    vlasov_1d2v_temporal_convergence(; dts=(0.05,0.025,0.0125), ...)

Compare RK4 runs to a smaller-step reference on the same periodic
semi-discrete free-streaming problem. This isolates time-integration error
from spatial discretization error; reported rows include observed temporal
orders.
"""
function vlasov_1d2v_temporal_convergence(;
        dts=(0.05, 0.025, 0.0125), dt_ref::Real=0.0015625,
        Nx::Integer=2, Nv1::Integer=2, Nv2::Integer=2,
        px::Integer=2, pv1::Integer=2, pv2::Integer=2,
        T::Real=0.1,
        xbounds::Tuple{<:Real,<:Real}=(-pi, pi),
        v1bounds::Tuple{<:Real,<:Real}=(-2.0, 2.0),
        v2bounds::Tuple{<:Real,<:Real}=(-2.0, 2.0),
        f0=vlasov_1d2v_free_streaming_initial_data,
        policy::AbstractFlux=Central())
    dt_values = collect(Float64, dts)
    (!isempty(dt_values) && all(isfinite, dt_values) &&
     all(>(0), dt_values) && all(diff(dt_values) .< 0)) ||
        throw(ArgumentError("dts must be positive, finite, and strictly decreasing"))
    isfinite(dt_ref) && 0 < dt_ref < last(dt_values) ||
        throw(ArgumentError("dt_ref must be positive and smaller than every dt"))
    Nx > 0 && Nv1 > 0 && Nv2 > 0 ||
        throw(ArgumentError("cell counts must be positive"))
    min(px, pv1, pv2) >= 0 ||
        throw(ArgumentError("polynomial degrees must be nonnegative"))

    mesh = uniform_product_mesh_1d2v(
        xbounds[1], xbounds[2], Nx,
        v1bounds[1], v1bounds[2], Nv1,
        v2bounds[1], v2bounds[2], Nv2)
    space = ProductDGSpace1D2V(
        px, pv1, pv2, px + 3, pv1 + 3, pv2 + 3, mesh)
    model = _make_vlasov_1d2v_free_streaming_model(space, policy)
    u0 = to_global_vector(project_field(f0, space))
    ref = _vlasov_1d2v_rk4_integrate(model, u0, T, dt_ref)

    rows = NamedTuple[]
    previous_error = nothing
    previous_dt = nothing
    for dt in dt_values
        integ = _vlasov_1d2v_rk4_integrate(model, u0, T, dt)
        error = _vlasov_1d2v_l2_norm(space, integ.u .- ref.u)
        rate = previous_error === nothing ? nothing :
            log(previous_error / error) / log(previous_dt / integ.dt)
        push!(rows, (dt=integ.dt, nsteps=integ.nsteps,
                     reference_dt=ref.dt, reference_nsteps=ref.nsteps,
                     T=Float64(T), error=error, observed_order=rate))
        previous_error = error
        previous_dt = integ.dt
    end
    return rows
end

"""
    run_vlasov_1d2v_transport_oracle(; kwargs...)

Run small spatial and temporal refinement studies and return their rows plus
a `StructureReport` for error reduction and periodic mass conservation.
"""
function run_vlasov_1d2v_transport_oracle(;
        Nx_values=(2, 4, 8), dts=(0.05, 0.025, 0.0125),
        dt_ref::Real=0.0015625, T::Real=0.1,
        policy::AbstractFlux=Central())
    temporal = vlasov_1d2v_temporal_convergence(
        dts=dts, dt_ref=dt_ref, T=T, policy=policy)
    spatial = vlasov_1d2v_spatial_convergence(
        Nx_values=Nx_values, T=T, dt=minimum(row.dt for row in temporal),
        policy=policy)
    length(spatial) >= 2 ||
        throw(ArgumentError("spatial convergence requires at least two Nx values"))
    length(temporal) >= 2 ||
        throw(ArgumentError("temporal convergence requires at least two dt values"))
    report = StructureReport("Periodic 1D2V free-streaming convergence")
    spatial_reduction = max(0.0, spatial[end].error - spatial[1].error)
    add_verdict!(report, numerical_verdict(
        "periodic 1D2V free-streaming error decreases under x refinement",
        spatial_reduction, 0.0;
        assumptions=["periodic x,v1,v2", "zero velocity acceleration",
                     "central flux", "fixed velocity mesh and polynomial degrees",
                     "error measured against projected exact characteristic",
                     "fixed RK4 step chosen small relative to spatial error"],
        detail="coarse error=$(spatial[1].error), fine error=$(spatial[end].error)"))
    temporal_reduction = max(0.0, temporal[end].error - temporal[1].error)
    add_verdict!(report, numerical_verdict(
        "periodic 1D2V free-streaming time error decreases under RK4 step refinement",
        temporal_reduction, 0.0;
        assumptions=["periodic x,v1,v2", "zero velocity acceleration",
                     "central flux", "fixed semi-discrete spatial operator",
                     "reference RK4 step=$dt_ref"],
        detail="largest-step error=$(temporal[1].error), smallest-step error=$(temporal[end].error)"))
    max_mass_drift = maximum(abs(row.mass_drift) for row in spatial)
    add_verdict!(report, numerical_verdict(
        "periodic 1D2V free-streaming mass is conserved",
        max_mass_drift, 1e-9;
        assumptions=["periodic x,v1,v2", "zero velocity acceleration",
                     "central flux", "RK4 diagnostic trajectory"],
        detail="maximum mass drift over spatial-refinement runs"))
    return (spatial=spatial, temporal=temporal, report=report)
end
