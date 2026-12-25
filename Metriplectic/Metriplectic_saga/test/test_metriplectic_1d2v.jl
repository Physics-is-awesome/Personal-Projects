@testset "Spatial 1D2V metriplectic discretization" begin
    mesh = uniform_product_mesh_1d2v(
        -1.0, 1.0, 2, -2.0, 2.0, 2, -1.5, 1.5, 2)

    @test ncells(mesh) == 8
    for ev2 in 1:ncells_v2(mesh), ev1 in 1:ncells_v1(mesh),
        ex in 1:ncells_x(mesh)
        e = cell_index(mesh, ex, ev1, ev2)
        @test cell_indices(mesh, e) == (ex, ev1, ev2)
    end
    @test_throws ArgumentError cell_index(mesh, 0, 1, 1)
    @test_throws ArgumentError cell_indices(mesh, ncells(mesh) + 1)
    @test_throws ArgumentError uniform_product_mesh_1d2v(
        1.0, -1.0, 2, -1.0, 1.0, 2, -1.0, 1.0, 2)
    @test_throws ArgumentError uniform_product_mesh_1d2v(
        -1.0, 1.0, 2, -1.0, 1.0, 0, -1.0, 1.0, 2)

    elem = phase_element(mesh, 2, 1, 2)
    @test jacobian_x(elem) ≈ element_length_x(elem) / 2
    @test jacobian_v1(elem) ≈ element_length_v1(elem) / 2
    @test jacobian_v2(elem) ≈ element_length_v2(elem) / 2
    @test element_volume(elem) ≈ element_length_x(elem) *
                                    element_length_v1(elem) *
                                    element_length_v2(elem)
    physical = product_reference_to_physical(elem, -0.37, 0.21, 0.63)
    @test collect(product_physical_to_reference(elem, physical...)) ≈
          [-0.37, 0.21, 0.63] atol=1e-14

    space = ProductDGSpace1D2V(2, 2, 2, 4, 4, 4, mesh)
    @test cell_degrees(space) == (2, 2, 2)
    @test ndofs_total(space) == 8 * 27
    @test npolys(space.basis) == 27

    fpoly(x, v1, v2) = 0.4 + 0.1x - 0.03v1 + 0.02v2 +
                        0.01x^2 * v1 * v2^2
    field = project_field(fpoly, space)
    for e in 1:ncells(space)
        el = phase_element(space, e)
        xq, v1q, v2q = product_reference_to_physical(el, 0.23, -0.31, 0.47)
        @test evaluate_physical_at(field, e, xq, v1q, v2q) ≈
              fpoly(xq, v1q, v2q) atol=2e-12
    end
    @test to_global_vector(from_global_vector(space, to_global_vector(field))) ==
          to_global_vector(field)
    @test_throws ArgumentError from_global_vector(
        space, zeros(ndofs_total(space) + 1))

    mass_diag = global_mass_diagonal(space)
    Mquad = assemble_global_mass_quadrature(space)
    @test Matrix(Mquad) ≈ Matrix(assemble_global_mass(space)) atol=2e-12
    coeff = sin.(1:ndofs_total(space))
    @test global_mass_apply(space, coeff) ≈ Mquad * coeff atol=2e-12
    @test global_mass_solve(space, Mquad * coeff) ≈ coeff atol=2e-12
    @test all(mass_diag .> 0)
    @test_throws DimensionMismatch global_mass_solve(
        space, zeros(ndofs_total(space) + 1))

    openbc = ProductBoundaryConditions1D2V()
    openconn = build_connectivity(mesh, openbc)
    periodicbc = ProductBoundaryConditions1D2V(
        xperiodic=true, v1periodic=true, v2periodic=true)
    periodicconn = build_connectivity(mesh, periodicbc)
    @test length(openconn.xboundary) == 2 * ncells_v1(mesh) * ncells_v2(mesh)
    @test length(openconn.v1boundary) == 2 * ncells_x(mesh) * ncells_v2(mesh)
    @test length(openconn.v2boundary) == 2 * ncells_x(mesh) * ncells_v1(mesh)
    @test length(periodicconn.xperiodic) == ncells_v1(mesh) * ncells_v2(mesh)
    @test length(periodicconn.v1periodic) == ncells_x(mesh) * ncells_v2(mesh)
    @test length(periodicconn.v2periodic) == ncells_x(mesh) * ncells_v1(mesh)
    @test all(face.axis === :x for face in xfaces(periodicconn))
    @test all(face.axis === :v1 for face in v1faces(periodicconn))
    @test all(face.axis === :v2 for face in v2faces(periodicconn))

    face = first(openconn.xinterior)
    face_lift = face_lifting_matrix(space, face)
    touched_dofs = Set(vcat(
        collect(global_dof_range(space, face.minus)),
        collect(global_dof_range(space, face.plus))))
    face_rows, face_cols, _ = findnz(face_lift)
    @test all(in(touched_dofs), face_rows)
    @test all(in(touched_dofs), face_cols)
    @test all(iszero, face_lifting_matrix(space, first(openconn.xboundary)))
    Tplus, Tminus = x_face_trace_matrices(space.basis, space.quadrature)
    @test Tplus * vcat([1.0], zeros(ndofs_per_cell(space) - 1)) ≈ ones(size(Tplus, 1))
    @test Tminus * vcat([1.0], zeros(ndofs_per_cell(space) - 1)) ≈ ones(size(Tminus, 1))
    @test length(x_face_weights(space.quadrature, elem)) ==
          length(space.quadrature.nodes2) * length(space.quadrature.nodes3)

    # A single cell avoids a non-periodic outer-face contribution to polynomial
    # derivative reproduction.
    one_mesh = uniform_product_mesh_1d2v(
        -1.0, 1.0, 1, -2.0, 2.0, 1, -3.0, 3.0, 1)
    one_space = ProductDGSpace1D2V(2, 2, 2, 4, 4, 4, one_mesh)
    one_conn = build_connectivity(one_mesh, ProductBoundaryConditions1D2V())
    one_const = to_global_vector(project_field((x, v1, v2) -> 1.0, one_space))
    @test norm(dg_gradient_matrix(one_space, :x, one_conn) * one_const) < 1e-12
    for (axis, poly) in ((:x, (x, v1, v2) -> x),
                         (:v1, (x, v1, v2) -> v1),
                         (:v2, (x, v1, v2) -> v2))
        linear = to_global_vector(project_field(poly, one_space))
        derivative = dg_gradient_matrix(one_space, axis, one_conn) * linear
        constant = to_global_vector(project_field(
            (x, v1, v2) -> 1.0, one_space))
        @test derivative ≈ constant atol=2e-12
    end

    data = product_quadrature_data(space)
    u = to_global_vector(project_field(
        (x, v1, v2) -> 0.45 + 0.03cos(x) + 0.02sin(v1) + 0.01cos(v2),
        space))
    @test minimum(data.E * u) > 0
    family = BoltzmannEntropy()
    entropy = EntropyFunctional(family)
    energy = IsotropicKineticEnergyFunctional(1.3)
    free = FreeEnergyFunctional(energy, entropy)
    direction = sin.(1:ndofs_total(space))
    hfd = 1e-6
    for F in (entropy, energy, free)
        grad = functional_gradient(F, space, u, data)
        finite_difference =
            (functional_value(F, space, u .+ hfd .* direction, data) -
             functional_value(F, space, u .- hfd .* direction, data)) / (2hfd)
        @test finite_difference ≈ dot(grad, direction) atol=2e-8
        delta = functional_variational_derivative(F, space, u, data)
        @test global_mass_apply(space, delta) ≈ grad atol=2e-11
    end
    Hgrad = functional_gradient(energy, space, u, data)
    Hnode = data.E * functional_variational_derivative(energy, space, u, data)
    @test Hnode ≈ 1.3 / 2 .* (data.v1s .^ 2 .+ data.v2s .^ 2) atol=2e-11
    @test functional_value(energy, space, u, data) ≈ dot(Hgrad, u) atol=2e-11
    @test_throws ArgumentError functional_value(
        entropy, space, -u, data)
    @test_throws ArgumentError functional_value(
        EntropyFunctional(FermiDiracEntropy()), space,
        fill(1.1, ndofs_total(space)), data)
    @test_throws ArgumentError functional_value(
        EntropyFunctional(QuadraticEntropy()), space,
        fill(NaN, ndofs_total(space)), data)

    poisson = PoissonStructure1D2V(space, periodicbc)
    @test_throws ArgumentError PoissonStructure1D2V(space, openbc)
    J = poisson_operator_matrix(poisson, u)
    @test norm(J + transpose(J)) < 2e-10
    gA = cos.(1:ndofs_total(space))
    gB = sin.(1:ndofs_total(space))
    @test poisson_bracket_gradients(poisson, u, gA, gB) ≈
          -poisson_bracket_gradients(poisson, u, gB, gA) atol=2e-10
    @test poisson_apply(poisson, u, gB) ≈ J * gB atol=2e-10

    metric_conn = build_connectivity(
        mesh, ProductBoundaryConditions1D2V(xperiodic=true))
    metric = LandauMetricStructure1D2V(
        space, metric_conn, family, LandauKernel(2, 0.1))
    @test landau_dimension(space) == 2
    @test length(metric.blocks) == ncells_x(mesh) * length(space.quadrature.nodes1)
    @test_throws ArgumentError LandauMetricStructure1D2V(
        space, periodicconn, family, LandauKernel(2, 0.1))
    @test_throws ArgumentError LandauMetricStructure1D2V(
        space, metric_conn, family, LandauKernel(1, 0.1))
    @test_throws ArgumentError LandauMetricStructure1D2V(
        space, metric_conn, family, LandauKernel(2, 0.1); kappa=-1)

    U = landau_tensor(LandauKernel(2, 0.1), [0.3, -0.4])
    @test U ≈ transpose(U) atol=1e-14
    @test minimum(eigvals(Symmetric(U))) >= -1e-14
    @test norm(U * [0.3, -0.4]) < 1e-14
    @test landau_tensor(LandauKernel(2, 0.1), [0.0, 0.0]) == zeros(2, 2)
    @test_throws ArgumentError landau_tensor(LandauKernel(2), [0.0, 0.0])

    model = MetriplecticBracketModel1D2V(space, poisson, metric, entropy; mass=1.3)
    @test_throws ArgumentError MetriplecticBracketModel1D2V(
        space, poisson, metric, EntropyFunctional(QuadraticEntropy()))
    G = metric_operator_matrix(metric, u)
    @test norm(G - transpose(G)) < 2e-9
    @test maximum(eigvals(Symmetric((G + transpose(G)) / 2))) < 2e-9
    @test metric_apply(metric, u, gA) ≈ G * gA atol=2e-9
    @test metric_bracket_gradients(metric, u, gA, gB) ≈
          dot(gA, G * gB) atol=2e-9
    @test metric_bracket_gradients(metric, u, gA, gB) ≈
          metric_bracket_gradients(metric, u, gB, gA) atol=2e-9

    grad_mass = transpose(data.E) * data.weights
    grad_p1 = transpose(data.E) * (data.weights .* data.v1s)
    grad_p2 = transpose(data.E) * (data.weights .* data.v2s)
    grad_energy = functional_gradient(model.energy, space, u, data)
    nulls = hcat(grad_mass, grad_p1, grad_p2, grad_energy)
    @test maximum(abs, G * nulls) < 2e-8

    fluxes = FluxSelection((:hyperbolic, :Fx) => Central(),
                           (:hyperbolic, :Fv1) => Central(),
                           (:hyperbolic, :Fv2) => Central())
    @test_throws ArgumentError VlasovAdvection1D2V(
        space, FluxSelection((:hyperbolic, :Fx) => Central(),
                             (:hyperbolic, :Fv1) => Central()),
        (x, v1, v2, t) -> 0.0, (x, v1, v2, t) -> 0.0)
    vlasov = VlasovAdvection1D2V(
        space, fluxes, (x, v1, v2, t) -> 0.0,
        (x, v1, v2, t) -> 0.0; bc=periodicbc)
    constant_u = to_global_vector(project_field(
        (x, v1, v2) -> 1.0, space))
    rhs = zeros(ndofs_total(space))
    @test vlasov_rhs!(rhs, vlasov, constant_u, 0.0) === rhs
    @test norm(rhs) < 2e-10
    @test abs(mass_functional(space, vlasov_rhs!(
        similar(rhs), vlasov, u, 0.0))) < 2e-9
    @test_throws ArgumentError vlasov_rhs!(
        rhs, VlasovAdvection1D2V(space, fluxes,
            (x, v1, v2, t) -> 0.0, (x, v1, v2, t) -> 0.0;
            bc=ProductBoundaryConditions1D2V()),
        u, 0.0)

    trajectory = evolve_metriplectic_1d2v(model, u; T=2e-7, dt=1e-7)
    @test length(trajectory.times) == 3
    @test trajectory.times[end] == 2e-7
    @test trajectory.delta_t == 1e-7
    @test minimum(trajectory.min_f) > 0
    @test_throws ArgumentError metriplectic_1d2v_rk4_step(model, u, 0.0)
    @test_throws ArgumentError metriplectic_1d2v_rk4_step(model, -u, 1e-7)
    @test_throws DimensionMismatch evolve_metriplectic_1d2v(
        model, zeros(ndofs_total(space) + 1); T=0.0)

    result = run_metriplectic_1d2v_oracle(T=2e-7, dt=1e-7)
    @test result.trajectory isa Metriplectic1D2VTrajectory
    @test result.report isa StructureReport
    @test !has_violation(result.report)
    @test length(verdicts(result.report)) == 23
    @test all(v -> !isempty(v.assumptions), verdicts(result.report))
    @test all(v -> v.tolerance !== nothing || v.status === :open,
              verdicts(result.report))
    @test count(v -> v.status === :open, verdicts(result.report)) == 2
    @test any(v -> occursin("distinct spatial cells", v.claim),
              verdicts(result.report))
    @test any(v -> occursin("semi-discrete energy rate", v.claim),
              verdicts(result.report))
end
