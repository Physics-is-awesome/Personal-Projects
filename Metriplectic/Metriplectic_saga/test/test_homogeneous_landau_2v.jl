@testset "Homogeneous 2V Landau minimal working prototype" begin
    model = HomogeneousLandau2VModel(
        Nv1=2, Nv2=2, px=2, pv=2, nq1=4, nq2=4,
        v1bounds=(-2.0, 2.0), v2bounds=(-2.0, 2.0),
        eps=0.1, kappa=1.0, mass=1.0,
        family=BoltzmannEntropy())
    space = model.space
    data = model.nodal.quadrature
    N = ndofs_total(space)
    Nq = length(data.weights)

    @test model.energy isa IsotropicKineticEnergyFunctional
    @test model.entropy isa EntropyFunctional{BoltzmannEntropy}
    @test model.free_energy.energy === model.energy
    @test model.free_energy.entropy === model.entropy
    @test model.bracket.kernel.dim == 2
    @test model.bracket.kernel.eps == 0.1
    @test model.bracket.kappa == 1.0
    @test length(model.bracket.nodes) == Nq
    @test all(n -> length(n) == 2, model.bracket.nodes)
    @test size(model.nodal.Dx_nodal) == (Nq, N)
    @test size(model.nodal.Dv_nodal) == (Nq, N)

    assumptions = homogeneous_landau_2v_assumptions(model; T=0.02, dt=1e-4)
    @test any(a -> occursin("spatially homogeneous", a), assumptions)
    @test any(a -> occursin("nonperiodic", a), assumptions)
    @test any(a -> occursin("RK4", a) && occursin("not a production", a), assumptions)
    @test any(a -> occursin("eps=0.1", a), assumptions)

    # Explicit constructor and boundary/dimension validation.
    conn = build_connectivity(space.mesh, ProductBoundaryConditions())
    @test_throws ArgumentError HomogeneousLandau2VModel(
        space, conn, BoltzmannEntropy(), LandauKernel(1, 0.1))
    periodic_conn = build_connectivity(
        space.mesh, ProductBoundaryConditions(xperiodic=true, vperiodic=true))
    @test_throws ArgumentError HomogeneousLandau2VModel(
        space, periodic_conn, BoltzmannEntropy(), LandauKernel(2, 0.1))
    mixed_conn = build_connectivity(
        space.mesh, ProductBoundaryConditions(xperiodic=true, vperiodic=false))
    @test_throws ArgumentError HomogeneousLandau2VModel(
        space, mixed_conn, BoltzmannEntropy(), LandauKernel(2, 0.1))
    @test_throws UndefKeywordError HomogeneousLandau2VModel()
    @test_throws ArgumentError HomogeneousLandau2VModel(; eps=-0.1)
    @test_throws ArgumentError HomogeneousLandau2VModel(; eps=0.1, kappa=-1.0)
    @test_throws ArgumentError HomogeneousLandau2VModel(; eps=0.1, mass=0.0)

    # Isotropic energy functional on the two-axis product space.
    u0 = to_global_vector(project_field(
        homogeneous_landau_2v_test_initial_data, space))
    f0 = data.E * u0
    @test length(u0) == N
    @test minimum(f0) > 0.0

    @test_throws ArgumentError IsotropicKineticEnergyFunctional(0.0)
    @test_throws ArgumentError IsotropicKineticEnergyFunctional(-2.0)
    @test_throws ArgumentError IsotropicKineticEnergyFunctional(NaN)
    @test_throws ArgumentError IsotropicKineticEnergyFunctional(Inf)

    H_iso = IsotropicKineticEnergyFunctional(1.5)
    Hval = functional_value(H_iso, space, u0, data)
    Hgrad = functional_gradient(H_iso, space, u0, data)
    Hdelta = functional_variational_derivative(H_iso, space, u0, data)
    Hval_expected = 0.75 * sum(data.weights .* (data.xs .^ 2 .+ data.vs .^ 2) .* f0)
    @test Hval ≈ Hval_expected atol=1e-12
    @test Hval ≈ sum(Hgrad .* u0) atol=1e-12
    @test global_mass_apply(space, Hdelta) ≈ Hgrad atol=1e-12
    @test data.E * Hdelta ≈ 0.75 .* (data.xs .^ 2 .+ data.vs .^ 2) atol=1e-11
    du_dir = sin.(1:N)
    h_fd = 1e-6
    fd_H = (functional_value(H_iso, space, u0 .+ h_fd .* du_dir, data) -
            functional_value(H_iso, space, u0 .- h_fd .* du_dir, data)) / (2 * h_fd)
    @test fd_H ≈ sum(Hgrad .* du_dir) atol=1e-8
    @test_throws DimensionMismatch functional_value(H_iso, space, zeros(N + 1), data)
    @test_throws DimensionMismatch functional_gradient(H_iso, space, zeros(N + 1), data)
    @test_throws DimensionMismatch functional_variational_derivative(
        H_iso, space, zeros(N + 1), data)

    # Metric RHS and invariant rates at the initial state.
    rhs = homogeneous_landau_2v_rhs(model, u0)
    @test length(rhs) == N
    @test norm(rhs) > 1.0
    rhs_mut = similar(rhs)
    @test homogeneous_landau_2v_rhs!(rhs_mut, model, u0, 0.25) === rhs_mut
    @test rhs_mut ≈ rhs atol=1e-14
    @test_throws DimensionMismatch homogeneous_landau_2v_rhs(model, zeros(N + 1))
    @test_throws DimensionMismatch homogeneous_landau_2v_rhs!(
        zeros(N + 1), model, u0)
    @test_throws DimensionMismatch homogeneous_landau_2v_rhs!(
        zeros(N), model, zeros(N + 1))

    inv0 = homogeneous_landau_2v_invariants(model, u0)
    @test inv0.mass ≈ sum(data.weights .* f0) atol=1e-12
    @test inv0.momentum1 ≈ sum(data.weights .* data.xs .* f0) atol=1e-12
    @test inv0.momentum2 ≈ sum(data.weights .* data.vs .* f0) atol=1e-12
    @test inv0.energy ≈ functional_value(model.energy, space, u0, data) atol=1e-12
    @test inv0.entropy ≈ functional_value(model.entropy, space, u0, data) atol=1e-12
    @test inv0.free_energy ≈ inv0.energy - inv0.entropy atol=1e-12
    @test_throws DimensionMismatch homogeneous_landau_2v_invariants(
        model, zeros(N + 1))

    gM = transpose(data.E) * data.weights
    gP1 = transpose(data.E) * (data.weights .* data.xs)
    gP2 = transpose(data.E) * (data.weights .* data.vs)
    gH = functional_gradient(model.energy, space, u0, data)
    gS = functional_gradient(model.entropy, space, u0, data)
    gF = gH .- gS
    @test abs(dot(gM, rhs)) <= 1e-10
    @test abs(dot(gP1, rhs)) <= 1e-10
    @test abs(dot(gP2, rhs)) <= 1e-10
    @test abs(dot(gH, rhs)) <= 1e-10
    @test dot(gS, rhs) > 1.0
    @test dot(gF, rhs) < -1.0
    @test homogeneous_landau_2v_entropy_production(model, u0) ≈ dot(gS, rhs) atol=1e-12

    # Discretized metric bracket and derivation of the semi-discrete EoM.
    bracket_SS = homogeneous_landau_2v_bracket(model, u0, gS, gS)
    bracket_SF = homogeneous_landau_2v_bracket(model, u0, gS, gF)
    bracket_FF = homogeneous_landau_2v_bracket(model, u0, gF, gF)
    @test bracket_SS < 0.0
    @test bracket_FF < 0.0
    @test bracket_SF > 0.0
    @test homogeneous_landau_2v_bracket(model, u0, gF, gS) ≈ bracket_SF atol=1e-12
    @test homogeneous_landau_2v_bracket(model, u0, gM, gF) ≈ 0.0 atol=1e-10
    @test homogeneous_landau_2v_bracket(model, u0, gP1, gF) ≈ 0.0 atol=1e-10
    @test homogeneous_landau_2v_bracket(model, u0, gP2, gF) ≈ 0.0 atol=1e-10
    @test homogeneous_landau_2v_bracket(model, u0, gH, gF) ≈ 0.0 atol=1e-10
    # Euler-Lagrange/dual derivation: gradA' du/dt = (A, F)_h for all tested A.
    @test dot(gS, rhs) ≈ bracket_SF atol=1e-10
    @test dot(gF, rhs) ≈ bracket_FF atol=1e-10
    @test dot(gH, rhs) ≈ homogeneous_landau_2v_bracket(model, u0, gH, gF) atol=1e-10
    @test dot(gM, rhs) ≈ homogeneous_landau_2v_bracket(model, u0, gM, gF) atol=1e-10
    @test_throws DimensionMismatch homogeneous_landau_2v_bracket(
        model, u0, zeros(N + 1), gF)
    @test_throws DimensionMismatch homogeneous_landau_2v_bracket(
        model, u0, gS, zeros(N + 1))
    @test_throws DimensionMismatch homogeneous_landau_2v_bracket(
        model, zeros(N + 1), gS, gF)

    # Dense coefficient-space bracket/matrix representation.
    Gmat = homogeneous_landau_2v_metric_matrix(model, u0)
    @test size(Gmat) == (N, N)
    @test norm(Gmat - transpose(Gmat)) <= 1e-10
    eigG = eigvals(Symmetric((Gmat + transpose(Gmat)) / 2))
    @test maximum(eigG) <= 1e-9       # negative semidefinite
    @test minimum(eigG) < -1.0        # nontrivial dissipation
    null_vectors = hcat(gM, gP1, gP2, gH)
    @test maximum(abs.(Gmat * null_vectors)) <= 1e-9
    @test homogeneous_landau_2v_metric_apply(model, u0, gF) ≈ Gmat * gF atol=1e-10
    @test dot(gS, Gmat * gF) ≈ bracket_SF atol=1e-10
    @test dot(gF, Gmat * gF) ≈ bracket_FF atol=1e-10
    @test dot(gM, Gmat * gF) ≈ 0.0 atol=1e-10
    @test dot(gP1, Gmat * gF) ≈ 0.0 atol=1e-10
    @test dot(gP2, Gmat * gF) ≈ 0.0 atol=1e-10
    @test dot(gH, Gmat * gF) ≈ 0.0 atol=1e-10
    @test_throws DimensionMismatch homogeneous_landau_2v_metric_apply(
        model, u0, zeros(N + 1))
    @test_throws DimensionMismatch homogeneous_landau_2v_metric_apply(
        model, zeros(N + 1), gF)
    @test_throws DimensionMismatch homogeneous_landau_2v_metric_matrix(
        model, zeros(N + 1))

    # Private RK4 step and trajectory behavior.
    @test_throws ArgumentError homogeneous_landau_2v_rk4_step(model, u0, 0.0)
    @test_throws ArgumentError homogeneous_landau_2v_rk4_step(model, u0, -1e-4)
    @test_throws ArgumentError homogeneous_landau_2v_rk4_step(model, u0, NaN)
    @test_throws ArgumentError homogeneous_landau_2v_rhs(model, -u0)
    @test_throws ArgumentError evolve_homogeneous_landau_2v(
        model, -u0; T=0.001, dt=1e-4)
    @test_throws ArgumentError evolve_homogeneous_landau_2v(
        model, u0; T=-0.001, dt=1e-4)
    @test_throws ArgumentError evolve_homogeneous_landau_2v(
        model, u0; T=0.001, dt=0.0)
    @test_throws DimensionMismatch evolve_homogeneous_landau_2v(
        model, zeros(N + 1); T=0.001, dt=1e-4)

    traj0 = evolve_homogeneous_landau_2v(model, u0; T=0.0, dt=1e-4)
    @test length(traj0.times) == 1
    @test traj0.times == [0.0]
    @test traj0.delta_t == 0.0
    @test traj0.states[:, 1] == u0
    @test traj0.invariants[1] == inv0

    result = run_homogeneous_landau_2v_prototype(
        model, u0; T=0.002, dt=1e-4)
    trajectory = result.trajectory
    report = result.report
    @test trajectory isa HomogeneousLandau2VTrajectory
    @test length(trajectory.times) == 21
    @test trajectory.times[1] == 0.0
    @test trajectory.times[end] ≈ 0.002 atol=1e-15
    @test trajectory.delta_t ≈ 1e-4 atol=1e-15
    @test size(trajectory.states) == (N, 21)
    @test all(trajectory.min_f .> 0.0)
    invs = trajectory.invariants
    @test minimum(invs[i].entropy - invs[i - 1].entropy for i in 2:21) > 0.0
    @test maximum(abs(inv.mass - inv0.mass) for inv in invs) <= 1e-10
    @test maximum(abs(inv.momentum1 - inv0.momentum1) for inv in invs) <= 1e-10
    @test maximum(abs(inv.momentum2 - inv0.momentum2) for inv in invs) <= 1e-10
    @test maximum(abs(inv.energy - inv0.energy) for inv in invs) <= 1e-10
    @test invs[end].free_energy < invs[1].free_energy
    @test invs[end].entropy > invs[1].entropy

    @test report isa StructureReport
    @test !has_violation(report)
    @test length(verdicts(report)) == 9
    @test all(v -> v.status === :numerical, verdicts(report))
    @test any(v -> occursin("metric operator", v.claim), verdicts(report))
    @test any(v -> occursin("derived semi-discrete EoM", v.claim), verdicts(report))
    @test any(v -> occursin("conserved", v.claim), verdicts(report))
    @test any(v -> occursin("entropy is nondecreasing", v.claim), verdicts(report))
    @test any(v -> occursin("strict entropy dissipation", v.claim), verdicts(report))
    @test all(!isempty(v.assumptions) for v in verdicts(report))
    @test all(v -> v.tolerance !== nothing, verdicts(report))
end
