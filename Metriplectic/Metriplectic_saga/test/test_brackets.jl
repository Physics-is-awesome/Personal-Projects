@testset "Discrete Poisson bracket and metriplectic bracket model" begin
    mesh = uniform_product_mesh(-pi, pi, 2, -pi, pi, 2)
    space = ProductDGSpace(2, 2, 4, 4, mesh)
    N = ndofs_total(space)
    bc = ProductBoundaryConditions(xperiodic=true, vperiodic=true)
    conn = build_connectivity(space.mesh, bc)
    poisson = PoissonStructure1D1V(space, conn)
    poisson_bc = PoissonStructure1D1V(space, bc)
    fam = BoltzmannEntropy()
    metric = LandauMetricStructure(space, fam; kappa=1.0, eps=0.0)

    @testset "Poisson structure construction and operator" begin
        @test poisson.space === space
        @test poisson.connectivity === conn
        @test poisson_bc.space === space
        @test size(poisson.Ux) == (length(poisson.nodal.quadrature.weights), N)
        @test size(poisson.Uv) == size(poisson.Ux)

        @test_throws ArgumentError PoissonStructure1D1V(space, ProductBoundaryConditions())
        @test_throws ArgumentError PoissonStructure1D1V(
            space, ProductBoundaryConditions(xperiodic=true, vperiodic=false))

        u = to_global_vector(project_field(
            (x, v) -> 1.2 + 0.2 * sin(x) + 0.1 * cos(v) + 0.05 * cos(x - v),
            space))
        J = poisson_operator_matrix(poisson, u)
        @test size(J) == (N, N)
        @test norm(J + transpose(J)) <= 1e-12

        gA = sin.(1:N)
        gB = cos.(1:N)
        @test poisson_apply(poisson, u, gB) ≈ J * gB atol=1e-12
        bAB = poisson_bracket_gradients(poisson, u, gA, gB)
        bBA = poisson_bracket_gradients(poisson, u, gB, gA)
        @test bAB ≈ -bBA atol=1e-12
        @test bAB ≈ sum(gA .* (J * gB)) atol=1e-12
        @test abs(poisson_bracket_gradients(poisson, u, gA, gA)) <= 1e-12

        S = EntropyFunctional(fam)
        H = KineticEnergyFunctional()
        @test poisson_bracket(poisson, S, H, u) ≈
              sum(functional_gradient(S, space, u, poisson.nodal.quadrature) .*
                  poisson_apply(poisson, u,
                                functional_gradient(H, space, u,
                                                    poisson.nodal.quadrature))) atol=1e-12
        @test abs(poisson_bracket(poisson, S, S, u)) <= 1e-12

        zero_state = zeros(N)
        @test all(iszero, poisson_operator_matrix(poisson, zero_state))

        @test_throws DimensionMismatch poisson_operator_matrix(poisson, zeros(N + 1))
        @test_throws DimensionMismatch poisson_apply(poisson, u, zeros(N + 1))
        @test_throws DimensionMismatch poisson_apply(poisson, zeros(N + 1), gA)
        @test_throws DimensionMismatch poisson_bracket_gradients(
            poisson, u, zeros(N + 1), gB)
        @test_throws DimensionMismatch poisson_bracket(
            poisson, S, H, zeros(N + 1))
    end

    @testset "metriplectic bracket model" begin
        model = MetriplecticBracketModel(space, poisson, metric, fam; mass=1.0)
        @test model.space === space
        @test model.poisson === poisson
        @test model.metric === metric
        @test model.energy isa KineticEnergyFunctional
        @test model.entropy isa EntropyFunctional
        @test free_energy_functional(model) === model.free_energy
        assumptions = model_assumptions(model)
        @test any(a -> occursin("d=1", a), assumptions)
        @test any(a -> occursin("Jacobi", a), assumptions)

        model_family = MetriplecticBracketModel(space, poisson, metric, fam)
        @test model_family.energy.mass == 1.0

        metric_quad = LandauMetricStructure(space, QuadraticEntropy())
        @test_throws ArgumentError MetriplecticBracketModel(
            space, poisson, metric_quad, fam)
        @test_throws ArgumentError MetriplecticBracketModel(
            space, poisson, metric, fam; mass=0.0)
        @test_throws ArgumentError MetriplecticBracketModel(
            space, poisson, metric, fam; mass=NaN)

        other_mesh = uniform_product_mesh(-1.0, 1.0, 1, -1.0, 1.0, 1)
        other_space = ProductDGSpace(2, 2, 4, 4, other_mesh)
        other_metric = LandauMetricStructure(other_space, fam)
        @test_throws ArgumentError MetriplecticBracketModel(
            space, poisson, other_metric, fam)

        u = to_global_vector(project_field(
            (x, v) -> 1.2 + 0.2 * sin(x) + 0.1 * cos(v) + 0.05 * cos(x - v),
            space))
        data = poisson.nodal.quadrature
        gradH = functional_gradient(model.energy, space, u, data)
        gradS = functional_gradient(model.entropy, space, u, data)
        gradF = gradH .- gradS

        rhs = metriplectic_rhs(model, u)
        rhs_t = metriplectic_rhs(model, u, 0.25)
        @test rhs ≈ rhs_t atol=1e-15
        @test rhs ≈ poisson_apply(poisson, u, gradF) atol=1e-13

        rhs_mut = zeros(N)
        @test metriplectic_rhs!(rhs_mut, model, u, 0.0) === rhs_mut
        @test rhs_mut ≈ rhs atol=1e-15

        @test metriplectic_operator_matrix(model, u) ≈
              poisson_operator_matrix(poisson, u) atol=1e-15
        @test abs(mass_functional(space, rhs)) <= 1e-12
        @test abs(sum(gradH .* rhs)) <= 1e-3
        @test abs(sum(gradS .* rhs)) <= 1e-3

        # Compatibility cross-check: on a coarse smooth free-streaming state the
        # bracket-generated RHS is close to the legacy weak Vlasov advection RHS,
        # though the two discretizations are not algebraically identical.
        fluxes = FluxSelection((:hyperbolic, :Fx) => Central(),
                               (:hyperbolic, :Fv) => Central())
        vmodel = VlasovAdvection1D1V(space, fluxes, (x, v, t) -> 0.0)
        vres = zeros(N)
        vlasov_rhs!(vres, vmodel, u, 0.0)
        vdu = global_mass_solve(space, vres)
        @test norm(rhs - vdu) <= 0.05 * max(norm(vdu), 1.0)

        @test_throws DimensionMismatch metriplectic_rhs(model, zeros(N + 1))
        @test_throws DimensionMismatch metriplectic_rhs!(zeros(N + 1), model, u)
        @test_throws DimensionMismatch metriplectic_rhs!(zeros(N), model, zeros(N + 1))
        @test_throws DimensionMismatch metriplectic_operator_matrix(
            model, zeros(N + 1))
    end

    @testset "bracket verification report" begin
        report = run_bracket_oracle()
        @test report isa StructureReport
        @test !has_violation(report)
        @test length(verdicts(report)) >= 20
        @test all(v -> v.status in VERDICT_STATUSES, verdicts(report))
        @test any(v -> v.status === :open, verdicts(report))
        @test any(v -> v.status === :identity, verdicts(report))
    end
end
