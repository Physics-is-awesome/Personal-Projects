"""
Periodic 1D1V Vlasov advection oracle.

This module provides small deterministic numerical verification routines and
`StructureReport` builders for the semidiscrete advection operator and a
private fixed-step classical RK4 time-integration loop. Every numerical check
is reported through [`numerical_verdict`](@ref) with explicit assumptions and
tolerances. The RK4 loop is a diagnostic helper, not a production time
integrator, and makes no claim of structure preservation.
"""

"""
    vlasov_test_initial_data(x, v)

Smooth doubly periodic initial data used by the 1D1V oracle.
"""
vlasov_test_initial_data(x, v) =
    2.0 + 0.2 * sin(x) + 0.1 * cos(v) + 0.05 * cos(x - v)

"""
    vlasov_accelerated_test_initial_data(x, v)

Smooth doubly periodic data independent of `x`, used for the constant-
acceleration characteristic check. Because it is independent of `x`, the exact
characteristic translation `f0(x - v t + a0 t^2/2, v - a0 t)` remains periodic
in `v` on the periodic torus for every `t`.
"""
vlasov_accelerated_test_initial_data(x, v) =
    2.0 + 0.1 * cos(v) + 0.05 * sin(2 * v)

"""
    exact_vlasov_characteristic(f0, t, a0, xbounds, vbounds, x, v)

Evaluate the exact characteristic solution
`f(t,x,v) = f0(x - v t + a0 t^2 / 2, v - a0 t)` of 1D1V Vlasov with constant
acceleration `a0`, reducing both coordinates periodically into `xbounds` and
`vbounds`.
"""
function exact_vlasov_characteristic(f0, t::Real, a0::Real,
                                     xbounds::Tuple{<:Real,<:Real},
                                     vbounds::Tuple{<:Real,<:Real},
                                     x::Real, v::Real)
    xa, xb = xbounds
    va, vb = vbounds
    Lx = xb - xa
    Lv = vb - va
    v0 = mod(v - a0 * t - va, Lv) + va
    x0 = mod(x - v * t + 0.5 * a0 * t^2 - xa, Lx) + xa
    return f0(x0, v0)
end

function _deterministic_state(space::ProductDGSpace, seed::Integer)
    N = ndofs_total(space)
    T = _product_scalar_type(space)
    u = Vector{T}(undef, N)
    @inbounds for i in 1:N
        u[i] = convert(T, 1.5 * sin(seed * 0.731 + i * 0.37) +
                          0.4 * cos(seed * 0.193 - i * 0.61) +
                          0.2 * sin(i * 1.13 + seed))
    end
    return u
end

function _coeff_l2_norm(space::ProductDGSpace, d::AbstractVector)
    Md = global_mass_apply(space, d)
    s = zero(promote_type(eltype(d), eltype(Md)))
    @inbounds for i in eachindex(d)
        s += d[i] * Md[i]
    end
    return sqrt(max(s, zero(s)))
end

function _vlasov_rk4_integrate(model::VlasovAdvection1D1V,
                               u0::AbstractVector, T::Real, dt::Real;
                               t0::Real=0.0)
    space = model.space
    N = ndofs_total(space)
    length(u0) == N ||
        throw(DimensionMismatch("u0 has length $(length(u0)); expected $N"))
    Ttot = Float64(T)
    dt0 = Float64(dt)
    Ttot >= 0 || throw(ArgumentError("final time T must be nonnegative"))
    dt0 > 0 || throw(ArgumentError("time step dt must be positive"))

    Twork = promote_type(eltype(u0), _product_scalar_type(space), Float64)
    nsteps = Ttot == 0 ? 0 : max(1, round(Int, Ttot / dt0))
    dt_eff = nsteps == 0 ? dt0 : Ttot / nsteps

    u = Vector{Twork}(u0)
    k1 = zeros(Twork, N)
    k2 = zeros(Twork, N)
    k3 = zeros(Twork, N)
    k4 = zeros(Twork, N)
    stage = zeros(Twork, N)
    t = Float64(t0)

    for n in 1:nsteps
        vlasov_rhs!(k1, model, u, t)
        global_mass_solve!(k1, space, k1)
        @inbounds for i in 1:N
            stage[i] = u[i] + (dt_eff / 2) * k1[i]
        end
        vlasov_rhs!(k2, model, stage, t + dt_eff / 2)
        global_mass_solve!(k2, space, k2)
        @inbounds for i in 1:N
            stage[i] = u[i] + (dt_eff / 2) * k2[i]
        end
        vlasov_rhs!(k3, model, stage, t + dt_eff / 2)
        global_mass_solve!(k3, space, k3)
        @inbounds for i in 1:N
            stage[i] = u[i] + dt_eff * k3[i]
        end
        vlasov_rhs!(k4, model, stage, t + dt_eff)
        global_mass_solve!(k4, space, k4)
        @inbounds for i in 1:N
            u[i] += (dt_eff / 6) * (k1[i] + 2 * k2[i] + 2 * k3[i] + k4[i])
        end
        t += dt_eff
    end
    return (u = u, dt = dt_eff, nsteps = nsteps)
end

"""
    vlasov_projection_error(space, u, f0, t, a0, xbounds, vbounds)

Measure the discrete L2 coefficient error between `u` and the tensor L2
projection of the exact characteristic solution at time `t`.
"""
function vlasov_projection_error(space::ProductDGSpace, u::AbstractVector,
                                 f0, t::Real, a0::Real,
                                 xbounds::Tuple{<:Real,<:Real},
                                 vbounds::Tuple{<:Real,<:Real})
    exact = (x, v) -> exact_vlasov_characteristic(f0, t, a0, xbounds, vbounds, x, v)
    target = to_global_vector(project_field(exact, space; T=eltype(u)))
    length(target) == length(u) || throw(DimensionMismatch("state length mismatch"))
    diff = u .- target
    return _coeff_l2_norm(space, diff)
end

function _make_periodic_model(space::ProductDGSpace, policy::AbstractFlux, a0::Real)
    fluxes = FluxSelection((:hyperbolic, :Fx) => policy,
                           (:hyperbolic, :Fv) => policy)
    acceleration = (x, v, t) -> a0
    return VlasovAdvection1D1V(space, fluxes, acceleration)
end

"""
    vlasov_spatial_convergence(; Nx=2, Nv=2,
        degrees=((1,1),(2,2),(3,3)), T=0.1, dt=0.001, a0=0.0,
        xbounds=(-pi,pi), vbounds=(-pi,pi),
        f0=vlasov_test_initial_data, policy=Central())

Run a p-refinement table for the periodic 1D1V Vlasov oracle and return
NamedTuples with degrees, quadrature orders, discretization parameters, L2
error against the projected exact characteristic solution, and mass drift.
"""
function vlasov_spatial_convergence(; Nx::Integer=2, Nv::Integer=2,
                                    degrees=((1, 1), (2, 2), (3, 3)),
                                    T::Real=0.1, dt::Real=0.001, a0::Real=0.0,
                                    xbounds::Tuple{<:Real,<:Real}=(-pi, pi),
                                    vbounds::Tuple{<:Real,<:Real}=(-pi, pi),
                                    f0=vlasov_test_initial_data,
                                    policy::AbstractFlux=Central())
    rows = NamedTuple[]
    for (px, pv) in degrees
        nqx = px + 2
        nqv = pv + 2
        mesh = uniform_product_mesh(xbounds[1], xbounds[2], Nx,
                                    vbounds[1], vbounds[2], Nv)
        space = ProductDGSpace(px, pv, nqx, nqv, mesh)
        model = _make_periodic_model(space, policy, a0)
        u0 = to_global_vector(project_field(f0, space))
        integ = _vlasov_rk4_integrate(model, u0, T, dt)
        err = vlasov_projection_error(space, integ.u, f0, T, a0, xbounds, vbounds)
        mass_drift = mass_functional(space, integ.u) - mass_functional(space, u0)
        push!(rows, (px = px, pv = pv, nqx = nqx, nqv = nqv,
                     Nx = Nx, Nv = Nv, T = Float64(T), dt = integ.dt,
                     nsteps = integ.nsteps, a0 = Float64(a0),
                     error = err, mass_drift = mass_drift))
    end
    return rows
end

"""
    vlasov_temporal_convergence(; Nx=2, Nv=2, px=2, pv=2, T=0.1,
        a0=0.5, dts=(0.02, 0.01, 0.005), dt_ref=0.001, ...)

Run a fixed-step RK4 time-step refinement study on a fixed spatial space.
Errors are measured against a much smaller fixed reference step `dt_ref` on
the same semidiscrete operator, isolating temporal error from spatial error.
"""
function vlasov_temporal_convergence(; Nx::Integer=2, Nv::Integer=2,
                                     px::Integer=2, pv::Integer=2,
                                     T::Real=0.1, a0::Real=0.5,
                                     dts=(0.02, 0.01, 0.005),
                                     dt_ref::Real=0.001,
                                     xbounds::Tuple{<:Real,<:Real}=(-pi, pi),
                                     vbounds::Tuple{<:Real,<:Real}=(-pi, pi),
                                     f0=vlasov_test_initial_data,
                                     policy::AbstractFlux=Central())
    mesh = uniform_product_mesh(xbounds[1], xbounds[2], Nx,
                                vbounds[1], vbounds[2], Nv)
    space = ProductDGSpace(px, pv, px + 2, pv + 2, mesh)
    model = _make_periodic_model(space, policy, a0)
    u0 = to_global_vector(project_field(f0, space))
    ref = _vlasov_rk4_integrate(model, u0, T, dt_ref)
    rows = NamedTuple[]
    for dt in dts
        integ = _vlasov_rk4_integrate(model, u0, T, dt)
        err = _coeff_l2_norm(space, integ.u .- ref.u)
        push!(rows, (dt = integ.dt, nsteps = integ.nsteps,
                     reference_dt = ref.dt, reference_nsteps = ref.nsteps,
                     T = Float64(T), a0 = Float64(a0), error = err))
    end
    return rows
end

function _require_periodic_oracle(model::VlasovAdvection1D1V)
    conn = model.connectivity
    if !isempty(conn.xboundary) || !isempty(conn.vboundary)
        throw(ArgumentError("periodic Vlasov 1D1V oracle requires periodic x and v axes; nonperiodic boundary faces/closures are outside this oracle"))
    end
    return true
end

"""
    vlasov_periodic_oracle(model::VlasovAdvection1D1V, u0, T, dt)

Private fixed-step RK4 evolution on a periodic 1D1V model. Rejects any model
with nonperiodic boundary faces explicitly.
"""
function vlasov_periodic_oracle(model::VlasovAdvection1D1V,
                                u0::AbstractVector, T::Real, dt::Real)
    _require_periodic_oracle(model)
    integ = _vlasov_rk4_integrate(model, u0, T, dt)
    return (u = integ.u, dt = integ.dt, nsteps = integ.nsteps,
            mass = mass_functional(model.space, integ.u))
end

"""
    run_vlasov_oracle(model::VlasovAdvection1D1V, u0, T, dt)

Overload of the periodic oracle for a caller-supplied model; throws an
explicit error if the model has nonperiodic boundary faces.
"""
function run_vlasov_oracle(model::VlasovAdvection1D1V,
                           u0::AbstractVector, T::Real, dt::Real)
    return vlasov_periodic_oracle(model, u0, T, dt)
end

function _convergence_detail(rows)
    parts = String[]
    for r in rows
        push!(parts,
              "p=($(r.px),$(r.pv)) nq=($(r.nqx),$(r.nqv)) " *
              "mesh=($(r.Nx),$(r.Nv)) T=$(r.T) dt=$(r.dt) steps=$(r.nsteps) " *
              "a0=$(r.a0) err=$(r.error) mass_drift=$(r.mass_drift)")
    end
    return join(parts, "; ")
end

function _temporal_detail(rows)
    parts = String[]
    for r in rows
        push!(parts, "dt=$(r.dt) nsteps=$(r.nsteps) err=$(r.error)")
    end
    return join(parts, "; ")
end

"""
    run_vlasov_oracle(; Nx=3, Nv=3, px=2, pv=2, nqx=px+2, nqv=pv+2,
        T=0.2, dt=0.002, a0=0.5, ...)

Run the full periodic 1D1V Vlasov verification suite and return a
`StructureReport` containing semidiscrete mass, central-energy, upwind-
dissipation, constant-kernel, nonperiodic-rejection, and analytic
characteristic convergence observations. All verdicts are numerical
observations with recorded assumptions and tolerances.
"""
function run_vlasov_oracle(; Nx::Integer=3, Nv::Integer=3,
                           px::Integer=2, pv::Integer=2,
                           nqx::Integer=px + 2, nqv::Integer=pv + 2,
                           T::Real=0.2, dt::Real=0.002, a0::Real=0.5,
                           xbounds::Tuple{<:Real,<:Real}=(-pi, pi),
                           vbounds::Tuple{<:Real,<:Real}=(-pi, pi),
                           f0=vlasov_test_initial_data,
                           f0_accelerated=vlasov_accelerated_test_initial_data,
                           convergence_Nx::Integer=2,
                           convergence_Nv::Integer=2,
                           convergence_degrees=((1, 1), (3, 3), (5, 5)),
                           convergence_T::Real=0.1,
                           convergence_dt::Real=0.001,
                           temporal_dts=(0.02, 0.01, 0.005),
                           temporal_dt_ref::Real=0.001,
                           seed::Integer=1)
    report = StructureReport("Vlasov 1D1V periodic oracle")
    mesh = uniform_product_mesh(xbounds[1], xbounds[2], Nx,
                                vbounds[1], vbounds[2], Nv)
    space = ProductDGSpace(px, pv, nqx, nqv, mesh)
    central = _make_periodic_model(space, Central(), a0)
    upwind = _make_periodic_model(space, Upwind(), a0)

    base_assumptions = String[
        "affine periodic 1D1V torus mesh x=[$(xbounds[1]),$(xbounds[2])], v=[$(vbounds[1]),$(vbounds[2])]",
        "uniform cells (Nx,Nv)=($Nx,$Nv)",
        "tensor Legendre degrees (px,pv)=($px,$pv)",
        "Gauss-Legendre quadrature (nqx,nqv)=($nqx,$nqv)",
        "constant acceleration a0=$a0",
        "Float64 arithmetic",
    ]

    N = ndofs_total(space)
    Ne = ncells(space)

    # 1. Semidiscrete mass identity on random-like deterministic states.
    mass_violation = 0.0
    for s in 1:3
        u = _deterministic_state(space, seed + s)
        rhs = zeros(Float64, N)
        for model in (central, upwind)
            vlasov_rhs!(rhs, model, u, 0.123)
            mass_rate = mass_functional(space, rhs)
            raw_const_rate = sum(rhs[global_dof(space, e, 1)] for e in 1:Ne)
            mass_violation = max(mass_violation, abs(mass_rate), abs(raw_const_rate))
        end
    end
    add_verdict!(report, numerical_verdict(
        "semidiscrete periodic mass functional of the RHS vanishes",
        mass_violation, 1e-12;
        assumptions=vcat(base_assumptions, ["central and upwind flux policies"]),
        detail="maximum |mass(R)| and |sum_e R_{e,(0,0)}| over deterministic states"))

    # 2. Central-flux energy neutrality for divergence-free transport.
    central_energy_violation = 0.0
    for s in 1:3
        u = _deterministic_state(space, seed + 10s)
        rhs = zeros(Float64, N)
        vlasov_rhs!(rhs, central, u, 0.0)
        q = sum(u[i] * rhs[i] for i in 1:N)
        central_energy_violation = max(central_energy_violation, abs(q))
    end
    add_verdict!(report, numerical_verdict(
        "central-flux semidiscrete energy derivative u^T R(u,t) is neutral",
        central_energy_violation, 1e-11;
        assumptions=vcat(base_assumptions, ["central flux on both face families"],
                         ["divergence-free constant transport field (v,a0)"]),
        detail="maximum |u^T R| over deterministic test states"))

    # 3. Upwind-flux energy dissipation.
    upwind_violation = 0.0
    observed = Float64[]
    for s in 1:3
        u = _deterministic_state(space, seed + 20s)
        rhs = zeros(Float64, N)
        vlasov_rhs!(rhs, upwind, u, 0.0)
        q = sum(u[i] * rhs[i] for i in 1:N)
        push!(observed, q)
        upwind_violation = max(upwind_violation, max(0.0, q))
    end
    observed_text = join(observed, ", ")
    add_verdict!(report, numerical_verdict(
        "upwind-flux semidiscrete energy derivative is nonpositive (dissipation)",
        upwind_violation, 1e-12;
        assumptions=vcat(base_assumptions, ["upwind flux on both face families"],
                         ["divergence-free constant transport field (v,a0)"]),
        detail="max(0,u^T R) violation; observed u^T R values: $observed_text"))

    # 4. Constant state lies in the kernel of both consistent flux operators.
    uconst = zeros(Float64, N)
    for e in 1:Ne
        uconst[global_dof(space, e, 1)] = 1.0
    end
    kernel_res = 0.0
    rhs = zeros(Float64, N)
    for model in (central, upwind)
        vlasov_rhs!(rhs, model, uconst, 0.0)
        kernel_res = max(kernel_res, maximum(abs, rhs))
    end
    add_verdict!(report, numerical_verdict(
        "constant phase-space state is in the kernel of both central and upwind RHS",
        kernel_res, 1e-12;
        assumptions=vcat(base_assumptions, ["central and upwind flux policies"]),
        detail="maximum |R(u_const)|"))

    # 5. Nonperiodic models are rejected by the periodic oracle.
    nonperiodic_bc = ProductBoundaryConditions()
    fluxes_c = FluxSelection((:hyperbolic, :Fx) => Central(),
                             (:hyperbolic, :Fv) => Central())
    nonperiodic_model = VlasovAdvection1D1V(space, fluxes_c,
                                            (x, v, t) -> a0;
                                            bc=nonperiodic_bc)
    rejected = false
    rejection_message = ""
    try
        vlasov_periodic_oracle(nonperiodic_model, uconst, T, dt)
    catch err
        if err isa ArgumentError
            rejected = true
            rejection_message = sprint(showerror, err)
        else
            rethrow(err)
        end
    end
    add_verdict!(report, numerical_verdict(
        "nonperiodic boundary faces are explicitly rejected by the periodic oracle",
        rejected ? 0.0 : 1.0, 0.0;
        assumptions=base_assumptions,
        detail=rejected ? rejection_message : "oracle failed to reject nonperiodic model"))

    # 6. Semidiscrete oracle initial-state checks (central energy & upwind dissipation).
    u_init = to_global_vector(project_field(f0, space))
    rhs = zeros(Float64, N)
    vlasov_rhs!(rhs, central, u_init, 0.0)
    q_init_central = abs(sum(u_init[i] * rhs[i] for i in 1:N))
    add_verdict!(report, numerical_verdict(
        "central-flux energy neutrality on the projected oracle initial state",
        q_init_central, 1e-11;
        assumptions=vcat(base_assumptions, ["central flux on both face families"],
                         ["initial data f0=vlasov_test_initial_data"]),
        detail="|u_init^T R(u_init)|"))
    vlasov_rhs!(rhs, upwind, u_init, 0.0)
    q_init_upwind = sum(u_init[i] * rhs[i] for i in 1:N)
    add_verdict!(report, numerical_verdict(
        "upwind-flux dissipation on the projected oracle initial state",
        max(0.0, q_init_upwind), 1e-12;
        assumptions=vcat(base_assumptions, ["upwind flux on both face families"],
                         ["initial data f0=vlasov_test_initial_data"]),
        detail="observed u_init^T R = $q_init_upwind"))

    # 7. Free-streaming spatial p-refinement.
    conv_assumptions = String[
        "periodic particle-in-cell-free analytic characteristic translation",
        "uniform cells (Nx,Nv)=($convergence_Nx,$convergence_Nv)",
        "Gauss-Legendre quadrature nq=p+2",
        "fixed RK4 step and final time: (dt,T)=($convergence_dt,$convergence_T)",
        "Float64 arithmetic",
    ]
    free_rows = vlasov_spatial_convergence(
        Nx=convergence_Nx, Nv=convergence_Nv, degrees=convergence_degrees,
        T=convergence_T, dt=convergence_dt, a0=0.0,
        xbounds=xbounds, vbounds=vbounds, f0=f0)
    free_errors = [r.error for r in free_rows]
    add_verdict!(report, numerical_verdict(
        "free-streaming analytic error decreases under p-refinement",
        maximum([max(0.0, free_errors[i + 1] - free_errors[i]) for i in 1:(length(free_errors) - 1)]; init=0.0),
        0.0;
        assumptions=vcat(conv_assumptions, ["constant acceleration a0=0"]),
        detail=_convergence_detail(free_rows)))

    # 8. Constant-acceleration spatial p-refinement.
    accel_rows = vlasov_spatial_convergence(
        Nx=convergence_Nx, Nv=convergence_Nv, degrees=convergence_degrees,
        T=convergence_T, dt=convergence_dt, a0=a0,
        xbounds=xbounds, vbounds=vbounds, f0=f0_accelerated)
    accel_errors = [r.error for r in accel_rows]
    add_verdict!(report, numerical_verdict(
        "accelerated analytic error decreases under p-refinement",
        maximum([max(0.0, accel_errors[i + 1] - accel_errors[i]) for i in 1:(length(accel_errors) - 1)]; init=0.0),
        0.0;
        assumptions=vcat(conv_assumptions,
                         ["constant acceleration a0=$a0",
                          "x-independent, v-periodic initial data vlasov_accelerated_test_initial_data so the exact characteristic remains periodic on the v torus"]),
        detail=_convergence_detail(accel_rows)))

    # 9. Finest spatial errors below observed baseline thresholds.
    fine_tol_free = 1e-4
    fine_tol_accel = 1e-3
    add_verdict!(report, numerical_verdict(
        "finest free-streaming p-refinement error is below baseline threshold",
        free_errors[end], fine_tol_free;
        assumptions=vcat(conv_assumptions, ["constant acceleration a0=0"],
                         ["threshold established from observed oracle baseline"]),
        detail=_convergence_detail(free_rows)))
    add_verdict!(report, numerical_verdict(
        "finest accelerated p-refinement error is below baseline threshold",
        accel_errors[end], fine_tol_accel;
        assumptions=vcat(conv_assumptions, ["constant acceleration a0=$a0"],
                         ["threshold established from observed oracle baseline"]),
        detail=_convergence_detail(accel_rows)))

    # 10. Integrated mass drift over the spatial convergence runs.
    max_mass_drift = maximum(abs(r.mass_drift) for r in vcat(free_rows, accel_rows))
    add_verdict!(report, numerical_verdict(
        "integrated periodic mass drift is at roundoff for RK4 trajectory",
        max_mass_drift, 1e-10;
        assumptions=vcat(base_assumptions, ["fixed-step classical RK4 diagnostic loop"],
                         ["final times and steps recorded in convergence details"]),
        detail="maximum |M(u(T))-M(u(0))| across convergence runs"))

    # 11. Temporal RK4 refinement against a much smaller fixed step.
    temporal_rows = vlasov_temporal_convergence(
        Nx=convergence_Nx, Nv=convergence_Nv, px=px, pv=pv,
        T=convergence_T, a0=a0, dts=temporal_dts, dt_ref=temporal_dt_ref,
        xbounds=xbounds, vbounds=vbounds, f0=f0)
    temporal_errors = [r.error for r in temporal_rows]
    add_verdict!(report, numerical_verdict(
        "private fixed-step RK4 temporal error decreases under dt refinement",
        maximum([max(0.0, temporal_errors[i + 1] - temporal_errors[i]) for i in 1:(length(temporal_errors) - 1)]; init=0.0),
        0.0;
        assumptions=String[
            "fixed spatial space degrees (px,pv)=($px,$pv), cells (Nx,Nv)=($convergence_Nx,$convergence_Nv)",
            "constant acceleration a0=$a0, final time T=$convergence_T",
            "errors measured against fixed reference RK4 step dt=$temporal_dt_ref",
            "Float64 arithmetic",
        ],
        detail=_temporal_detail(temporal_rows)))

    return report
end
