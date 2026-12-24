function _test_vlasov_state(space::ProductDGSpace, seed::Integer)
    N = ndofs_total(space)
    T = MetriplecticDG._product_scalar_type(space)
    u = Vector{T}(undef, N)
    for i in 1:N
        u[i] = 1.2 * sin(seed * 0.61 + i * 0.37) +
               0.5 * cos(seed * 0.23 - i * 0.53)
    end
    return u
end

@testset "Vlasov 1D1V advection model and periodic oracle" begin
    mesh = uniform_product_mesh(-pi, pi, 2, -pi, pi, 2)
    space = ProductDGSpace(2, 2, 4, 4, mesh)
    N = ndofs_total(space)
    Ne = ncells(space)
    fluxes_central = FluxSelection((:hyperbolic, :Fx) => Central(),
                                   (:hyperbolic, :Fv) => Central())
    fluxes_upwind = FluxSelection((:hyperbolic, :Fx) => Upwind(),
                                  (:hyperbolic, :Fv) => Upwind())
    accel = (x, v, t) -> 0.5

    @testset "model construction and flux validation" begin
        model = VlasovAdvection1D1V(space, fluxes_central, accel)
        @test model isa VlasovAdvection1D1V
        @test model.space === space
        @test model.fluxes === fluxes_central
        @test model.acceleration === accel
        @test required_flux_keys(model) ==
              ((:hyperbolic, :Fx), (:hyperbolic, :Fv))
        @test isperiodic(model.bc.x)
        @test isperiodic(model.bc.v)
        @test isempty(model.connectivity.xboundary)
        @test isempty(model.connectivity.vboundary)

        assumptions = model_assumptions(model)
        @test any(a -> occursin("(2,2)", a), assumptions)
        @test any(a -> occursin("(Nx,Nv)=(2,2)", a), assumptions)
        @test any(a -> occursin("x boundary periodic=true", a), assumptions)

        @test_throws ArgumentError VlasovAdvection1D1V(
            space, FluxSelection((:hyperbolic, :Fx) => Central()), accel)
        @test_throws ArgumentError VlasovAdvection1D1V(
            space, FluxSelection((:hyperbolic, :Fv) => Central()), accel)
        @test_throws ArgumentError VlasovAdvection1D1V(
            space, FluxSelection(), accel)

        u = zeros(N)
        rhs = zeros(N)
        @test_throws DimensionMismatch vlasov_rhs!(zeros(N - 1), model, u, 0.0)
        @test_throws DimensionMismatch vlasov_rhs!(rhs, model, zeros(N + 1), 0.0)
    end

    @testset "mass functional and semidiscrete mass identity" begin
        model_c = VlasovAdvection1D1V(space, fluxes_central, accel)
        model_u = VlasovAdvection1D1V(space, fluxes_upwind, accel)
        constant = project_field((x, v) -> 1.0, space)
        area = (2pi) * (2pi)
        @test mass_functional(space, constant) ≈ area atol=1e-11
        @test_throws ArgumentError mass_functional(space, zeros(N - 1))

        uconst = zeros(N)
        for e in 1:Ne
            uconst[global_dof(space, e, 1)] = 1.0
        end
        @test mass_functional(space, uconst) ≈ area atol=1e-12

        max_mass_rate = 0.0
        max_raw_const = 0.0
        for seed in 1:4
            u = _test_vlasov_state(space, seed)
            for model in (model_c, model_u)
                rhs = zeros(N)
                vlasov_rhs!(rhs, model, u, 0.17)
                max_mass_rate = max(max_mass_rate, abs(mass_functional(space, rhs)))
                max_raw_const = max(max_raw_const,
                    abs(sum(rhs[global_dof(space, e, 1)] for e in 1:Ne)))
            end
        end
        verdict = numerical_verdict(
            "semidiscrete periodic mass functional of the RHS vanishes",
            max(max_mass_rate, max_raw_const), 1e-12;
            assumptions=["periodic 1D1V product mesh", "degrees (2,2)",
                         "Gauss-Legendre orders (4,4)", "central and upwind policies"],
            detail="maximum |mass(R)| and |sum_e R_{e,m(0,0)}|")
        @test verdict.status === :numerical
        @test !has_violation(StructureReport("test", [verdict]))
        @test max_mass_rate < 1e-12
        @test max_raw_const < 1e-12
    end

    @testset "two-cell face orientation and constant kernel" begin
        # Small piecewise-constant space: volume derivatives vanish, so the
        # residual is purely the face flux contribution.
        mesh2 = uniform_product_mesh(-1.0, 1.0, 3, 1.0, 3.0, 1)
        space0 = ProductDGSpace(0, 0, 1, 1, mesh2)
        model_up = VlasovAdvection1D1V(
            space0,
            FluxSelection((:hyperbolic, :Fx) => Upwind(),
                          (:hyperbolic, :Fv) => Upwind()),
            (x, v, t) -> 0.0)
        model_ce = VlasovAdvection1D1V(
            space0,
            FluxSelection((:hyperbolic, :Fx) => Central(),
                          (:hyperbolic, :Fv) => Central()),
            (x, v, t) -> 0.0)
        a, b, c = 1.0, 2.0, 4.0
        u = [a, b, c]
        wface = 2.0 # h_v = 3 - 1; one-cell width h_x does not belong on x faces
        speed = 2.0 # center of v-cell [1,3]
        rhs = zeros(3)
        vlasov_rhs!(rhs, model_up, u, 0.0)
        expected_up = [wface * speed * (c - a),
                       wface * speed * (a - b),
                       wface * speed * (b - c)]
        @test rhs ≈ expected_up atol=1e-12

        # Central flux: half of the sum of the two traces on each oriented face.
        vlasov_rhs!(rhs, model_ce, u, 0.0)
        flux12 = speed / 2 * (a + b)
        flux23 = speed / 2 * (b + c)
        flux31 = speed / 2 * (c + a)
        expected_ce = [wface * (-flux12 + flux31),
                       wface * (flux12 - flux23),
                       wface * (flux23 - flux31)]
        @test rhs ≈ expected_ce atol=1e-12
        @test sum(rhs) ≈ 0.0 atol=1e-13

        model_c = VlasovAdvection1D1V(space, fluxes_central, accel)
        model_u = VlasovAdvection1D1V(space, fluxes_upwind, accel)
        uconst = zeros(N)
        for e in 1:Ne
            uconst[global_dof(space, e, 1)] = 1.0
        end
        max_kernel = 0.0
        for model in (model_c, model_u)
            rhs = zeros(N)
            vlasov_rhs!(rhs, model, uconst, 0.0)
            max_kernel = max(max_kernel, maximum(abs, rhs))
        end
        kv = numerical_verdict(
            "constant phase-space state is in the kernel of both RHS policies",
            max_kernel, 1e-12;
            assumptions=["periodic 1D1V torus", "constant acceleration a0=0.5",
                         "central and upwind policies"])
        @test kv.status === :numerical
        @test max_kernel < 1e-12
    end

    @testset "central energy neutrality and upwind dissipation" begin
        model_c = VlasovAdvection1D1V(space, fluxes_central, accel)
        model_u = VlasovAdvection1D1V(space, fluxes_upwind, accel)
        central_violation = 0.0
        upwind_violation = 0.0
        upwind_values = Float64[]
        for seed in 5:8
            u = _test_vlasov_state(space, seed)
            rhs = zeros(N)
            vlasov_rhs!(rhs, model_c, u, 0.0)
            q_c = dot(u, rhs)
            central_violation = max(central_violation, abs(q_c))
            vlasov_rhs!(rhs, model_u, u, 0.0)
            q_u = dot(u, rhs)
            push!(upwind_values, q_u)
            upwind_violation = max(upwind_violation, max(0.0, q_u))
        end
        @test any(q -> q < -1e-8, upwind_values)
        cv = numerical_verdict(
            "central semidiscrete energy derivative u^T R is neutral",
            central_violation, 1e-11;
            assumptions=["periodic torus", "degrees (2,2)", "orders (4,4)",
                         "constant acceleration a0=0.5", "central fluxes"],
            detail="maximum |u^T R| over deterministic states")
        uv = numerical_verdict(
            "upwind semidiscrete energy derivative u^T R is nonpositive",
            upwind_violation, 1e-12;
            assumptions=["periodic torus", "degrees (2,2)", "orders (4,4)",
                         "constant acceleration a0=0.5", "upwind fluxes"],
            detail="observed u^T R = $upwind_values")
        @test cv.status === :numerical
        @test uv.status === :numerical
        @test !has_violation(StructureReport("energy", [cv, uv]))
        @test central_violation < 1e-11
        @test upwind_violation < 1e-12
    end

    @testset "matrix helper and time argument" begin
        small_mesh = uniform_product_mesh(-pi, pi, 2, -pi, pi, 2)
        small_space = ProductDGSpace(1, 1, 3, 3, small_mesh)
        model = VlasovAdvection1D1V(
            small_space,
            FluxSelection((:hyperbolic, :Fx) => Central(),
                          (:hyperbolic, :Fv) => Upwind()),
            (x, v, t) -> 0.3 + 0.2t)
        L = vlasov_advection_matrix(model; t=0.4)
        @test issparse(L)
        @test size(L) == (ndofs_total(small_space), ndofs_total(small_space))
        u = _test_vlasov_state(small_space, 3)
        rhs = zeros(length(u))
        vlasov_rhs!(rhs, model, u, 0.4)
        @test L * u ≈ rhs atol=1e-12
        @test vlasov_advection_matrix(model, 0.4) ≈ L atol=1e-14
    end

    @testset "nonperiodic rejection and closure validation" begin
        model_periodic = VlasovAdvection1D1V(space, fluxes_central, accel)
        @test validate_vlasov_closures(model_periodic, BoundaryClosureSet())
        periodic_closures = BoundaryClosureSet(
            (:dOmegaX, :low) => BoundaryClosure(:periodic, :dOmegaX, nothing),
            (:dOmegaX, :high) => BoundaryClosure(:periodic, :dOmegaX, nothing),
            (:dOmegaV, :low) => BoundaryClosure(:periodic, :dOmegaV, nothing),
            (:dOmegaV, :high) => BoundaryClosure(:periodic, :dOmegaV, nothing))
        @test validate_vlasov_closures(model_periodic, periodic_closures)

        bc_open = ProductBoundaryConditions()
        model_open = VlasovAdvection1D1V(space, fluxes_central, accel; bc=bc_open)
        @test !isempty(model_open.connectivity.xboundary)
        @test !isempty(model_open.connectivity.vboundary)
        u = zeros(N)
        @test_throws ArgumentError vlasov_rhs!(zeros(N), model_open, u, 0.0)
        err = try
            vlasov_periodic_oracle(model_open, u, 0.1, 0.01)
            nothing
        catch e
            e
        end
        @test err isa ArgumentError
        @test occursin("nonperiodic", lowercase(sprint(showerror, err)))
        @test_throws ArgumentError run_vlasov_oracle(model_open, u, 0.1, 0.01)

        inflow = (x, v, t) -> 1.0
        open_closures = BoundaryClosureSet(
            (:dOmegaX, :low) => BoundaryClosure(:inflow, :dOmegaX, inflow),
            (:dOmegaX, :high) => BoundaryClosure(:outflow, :dOmegaX, nothing),
            (:dOmegaV, :low) => BoundaryClosure(:inflow, :dOmegaV, inflow),
            (:dOmegaV, :high) => BoundaryClosure(:outflow, :dOmegaV, nothing))
        @test validate_vlasov_closures(model_open, open_closures)
        @test_throws ArgumentError validate_vlasov_closures(model_open,
                                                            BoundaryClosureSet())

        bc_mixed = ProductBoundaryConditions(xperiodic=true, vperiodic=false)
        model_mixed = VlasovAdvection1D1V(space, fluxes_central, accel, bc_mixed)
        @test isempty(model_mixed.connectivity.xboundary)
        @test !isempty(model_mixed.connectivity.vboundary)
        @test_throws ArgumentError vlasov_rhs!(zeros(N), model_mixed, u, 0.0)
    end

    @testset "characteristic translation and convergence checks" begin
        fv = (x, v) -> cos(v)
        @test exact_vlasov_characteristic(fv, 0.0, 0.0,
                                          (-pi, pi), (-pi, pi), 0.7, 1.1) ≈ cos(1.1)
        @test exact_vlasov_characteristic(fv, 0.2, 0.5,
                                          (-pi, pi), (-pi, pi), 0.7, 1.2) ≈ cos(1.2 - 0.5 * 0.2)

        fwrap = (x, v) -> x + 2v
        t, a0, x, v = 0.3, 0.4, -2.9, 3.0
        x0 = mod(x - v * t + 0.5 * a0 * t^2 + pi, 2pi) - pi
        v0 = mod(v - a0 * t + pi, 2pi) - pi
        @test exact_vlasov_characteristic(fwrap, t, a0,
                                          (-pi, pi), (-pi, pi), x, v) ≈ x0 + 2v0

        free_rows = vlasov_spatial_convergence(
            Nx=2, Nv=2, degrees=((1, 1), (3, 3)), T=0.05, dt=0.002,
            a0=0.0, f0=vlasov_test_initial_data)
        @test free_rows[2].error < free_rows[1].error
        @test abs(free_rows[end].mass_drift) < 1e-10
        accel_rows = vlasov_spatial_convergence(
            Nx=2, Nv=2, degrees=((1, 1), (3, 3)), T=0.05, dt=0.002,
            a0=0.5, f0=vlasov_accelerated_test_initial_data)
        @test accel_rows[2].error < accel_rows[1].error
        @test abs(accel_rows[end].mass_drift) < 1e-10

        temporal_rows = vlasov_temporal_convergence(
            Nx=2, Nv=2, px=2, pv=2, T=0.05, a0=0.5,
            dts=(0.02, 0.01), dt_ref=0.001)
        @test temporal_rows[2].error < temporal_rows[1].error
        @test all(r -> r.reference_dt == 0.001, temporal_rows)

        oracle = run_vlasov_oracle()
        @test oracle isa StructureReport
        @test !has_violation(oracle)
        @test all(v -> v.status === :numerical, verdicts(oracle))
        @test all(v -> !isempty(v.assumptions), verdicts(oracle))
        @test all(v -> v.tolerance !== nothing && v.measured !== nothing,
                  verdicts(oracle))
        @test any(v -> occursin("free-streaming", v.claim), verdicts(oracle))
        @test any(v -> occursin("accelerated", v.claim), verdicts(oracle))
        @test any(v -> occursin("nonperiodic", v.claim), verdicts(oracle))
    end

    @testset "periodic oracle helper" begin
        model = VlasovAdvection1D1V(space, fluxes_central, accel)
        u0 = to_global_vector(project_field(vlasov_test_initial_data, space))
        res = vlasov_periodic_oracle(model, u0, 0.05, 0.01)
        @test res.dt ≈ 0.01
        @test res.nsteps == 5
        @test res.mass ≈ mass_functional(space, res.u) atol=1e-12
        @test abs(res.mass - mass_functional(space, u0)) < 1e-11
    end
end
