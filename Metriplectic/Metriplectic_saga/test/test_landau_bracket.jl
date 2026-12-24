@testset "Landau kernel and metric brackets" begin
    @testset "Landau kernel tensor" begin
        @test_throws ArgumentError LandauKernel(0)
        @test_throws ArgumentError LandauKernel(-1)
        @test_throws ArgumentError LandauKernel(2, -0.1)
        @test_throws ArgumentError LandauKernel(2, NaN)
        k2 = LandauKernel(2, 0.1)
        @test landau_dimension(k2) == 2
        @test k2.eps == 0.1

        # d=1 vanishes identically for every regularization.
        for eps in (0.0, 0.1)
            k1 = LandauKernel(1, eps)
            U = landau_tensor(k1, [0.37])
            @test size(U) == (1, 1)
            @test abs(U[1, 1]) <= 1e-15
        end
        @test landau_tensor(LandauKernel(1, 0.1), [0.0]) == zeros(1, 1)
        @test_throws ArgumentError landau_tensor(LandauKernel(1, 0.0), [0.0])

        # d=2 analytic evaluations.
        k20 = LandauKernel(2, 0.0)
        @test landau_tensor(k20, [1.0, 0.0]) ≈ [0.0 0.0; 0.0 1.0] atol=1e-15
        @test landau_tensor(k20, [0.0, 2.0]) ≈ [0.5 0.0; 0.0 0.0] atol=1e-15
        @test landau_tensor(k20, [0.3, -0.4]) ≈
              landau_tensor(k20, [0.3, -0.4], [0.0, 0.0]) atol=1e-15
        @test landau_tensor(LandauKernel(2, 0.2), [0.0, 0.0]) == zeros(2, 2)
        @test_throws ArgumentError landau_tensor(k20, [0.0, 0.0])
        @test_throws DimensionMismatch landau_tensor(k20, [1.0])
        @test_throws DimensionMismatch landau_tensor(k20, [1.0, 2.0], [1.0])

        # Symmetry, PSD, and tangency in d=2 and d=3.
        for d in (2, 3)
            g = [0.2 + 0.1 * i for i in 1:d]
            for eps in (0.0, 0.1)
                kernel = LandauKernel(d, eps)
                U = landau_tensor(kernel, g)
                @test U ≈ transpose(U) atol=1e-14
                @test minimum(eigvals(Symmetric((U + transpose(U)) / 2))) >= -1e-13
                @test norm(U * g) <= 1e-13
            end
        end
    end

    @testset "nodal Landau bracket and PSD matrix" begin
        nodes = [[1.0, 0.0], [-1.0, 0.0], [0.0, 1.0], [0.0, -1.0]]
        weights = fill(0.25, 4)
        @test_throws ArgumentError NodalLandauBracket(
            Vector{Vector{Float64}}(), Float64[], 1.0,
            LandauKernel(2, 0.1), BoltzmannEntropy())
        @test_throws DimensionMismatch NodalLandauBracket(
            nodes, [0.25, 0.25], 1.0, LandauKernel(2, 0.1), BoltzmannEntropy())
        @test_throws DimensionMismatch NodalLandauBracket(
            [[1.0], [2.0]], [0.5, 0.5], 1.0,
            LandauKernel(2, 0.1), BoltzmannEntropy())
        @test_throws ArgumentError NodalLandauBracket(
            nodes, [0.25, -0.25, 0.25, 0.25], 1.0,
            LandauKernel(2, 0.1), BoltzmannEntropy())
        @test_throws ArgumentError NodalLandauBracket(
            nodes, weights, -1.0, LandauKernel(2, 0.1), BoltzmannEntropy())
        @test_throws ArgumentError NodalLandauBracket(
            nodes, weights, NaN, LandauKernel(2, 0.1), BoltzmannEntropy())

        # d=1 nodal bracket is identically zero.
        b1 = NodalLandauBracket([[-1.0], [0.3], [1.1]], [0.2, 0.3, 0.5],
                                1.0, LandauKernel(1, 0.1), BoltzmannEntropy())
        f1 = [1.2, 0.8, 1.5]
        L1 = assemble_landau_psd_matrix(b1, f1)
        @test all(iszero, L1)
        @test landau_bracket(b1, f1, [1.0, 2.0, 3.0], [3.0, 1.0, -2.0]) == 0.0

        # d=2 four-node bracket matrix.
        for family in (BoltzmannEntropy(), QuadraticEntropy())
            b = NodalLandauBracket(nodes, weights, 1.0,
                                   LandauKernel(2, 0.1), family)
            fvals = [1.2, 1.1, 1.15, 1.05]
            L = assemble_landau_psd_matrix(b, fvals)
            @test size(L) == (8, 8)
            @test L ≈ transpose(L) atol=1e-14
            @test minimum(eigvals(Symmetric((L + transpose(L)) / 2))) >= -1e-12

            G_mass = zeros(8)
            G_px = reduce(vcat, [[1.0, 0.0] for _ in nodes])
            G_py = reduce(vcat, [[0.0, 1.0] for _ in nodes])
            G_energy = reduce(vcat, nodes)
            @test norm(L * G_mass) <= 1e-13
            @test norm(L * G_px) <= 1e-13
            @test norm(L * G_py) <= 1e-13
            @test norm(L * G_energy) <= 1e-13

            GA = sin.(1:8)
            GB = cos.(1:8)
            direct = landau_bracket(b, fvals, GA, GB)
            matrix_form = -0.5 * sum(GA .* (L * GB))
            @test direct ≈ matrix_form atol=1e-12
            @test direct ≈ landau_bracket(b, fvals, GB, GA) atol=1e-12
            @test landau_bracket(b, fvals, GA, GA) <= 1e-12
            @test landau_bracket(b, fvals, GA, GA + GB) ≈
                  direct + landau_bracket(b, fvals, GA, GA) atol=1e-12
        end

        # eps=0 is allowed for distinct nodes and still has energy in its nullspace.
        b0 = NodalLandauBracket(nodes, weights, 0.5,
                                LandauKernel(2, 0.0), QuadraticEntropy())
        fvals = [1.0, 1.0, 1.0, 1.0]
        L0 = assemble_landau_psd_matrix(b0, fvals)
        @test norm(L0 * reduce(vcat, nodes)) <= 1e-13
        @test L0 ≈ transpose(L0) atol=1e-14

        # Coincident distinct nodes are singular for eps=0, regularized for eps>0.
        dup_nodes = [[1.0, 0.0], [1.0, 0.0]]
        bdup0 = NodalLandauBracket(dup_nodes, [0.5, 0.5], 1.0,
                                   LandauKernel(2, 0.0), QuadraticEntropy())
        @test_throws ArgumentError assemble_landau_psd_matrix(bdup0, [1.0, 1.0])
        bdup = NodalLandauBracket(dup_nodes, [0.5, 0.5], 1.0,
                                  LandauKernel(2, 0.1), QuadraticEntropy())
        @test all(iszero, assemble_landau_psd_matrix(bdup, [1.0, 1.0]))

        # Dimension and mobility validation.
        b = NodalLandauBracket(nodes, weights, 1.0,
                               LandauKernel(2, 0.1), BoltzmannEntropy())
        @test_throws DimensionMismatch assemble_landau_psd_matrix(b, [1.0, 1.0])
        @test_throws DimensionMismatch landau_bracket(
            b, [1.2, 1.1, 1.15, 1.05], ones(7), ones(8))
        @test_throws DimensionMismatch landau_bracket(
            b, [1.2, 1.1, 1.15, 1.05], ones(8), ones(7))
        @test_throws ArgumentError assemble_landau_psd_matrix(
            b, [1.0, 0.0, 1.0, 1.0])
        @test_throws ArgumentError assemble_landau_psd_matrix(
            NodalLandauBracket(nodes, weights, 1.0,
                               LandauKernel(2, 0.1), FermiDiracEntropy()),
            [0.2, 0.3, 0.4, 1.2])
    end

    @testset "1D1V product Landau metric structure" begin
        mesh = uniform_product_mesh(-pi, pi, 2, -pi, pi, 2)
        space = ProductDGSpace(2, 2, 4, 4, mesh)
        N = ndofs_total(space)
        @test landau_dimension(space) == 1

        fam = BoltzmannEntropy()
        metric = LandauMetricStructure(space, fam; kappa=2.0, eps=0.0)
        @test metric.space === space
        @test metric.kernel.dim == 1
        @test metric.kernel.eps == 0.0
        @test metric.kappa == 2.0

        u = to_global_vector(project_field(
            (x, v) -> 1.2 + 0.2 * sin(x) + 0.1 * cos(v), space))
        g = sin.(1:N)
        G = metric_operator_matrix(metric, u)
        @test size(G) == (N, N)
        @test all(iszero, G)
        @test all(iszero, metric_apply(metric, u, g))
        @test metric_bracket_gradients(metric, u, g, cos.(1:N)) == 0.0
        @test metric_bracket(metric, EntropyFunctional(fam),
                             EntropyFunctional(BoltzmannEntropy()), u) == 0.0

        @test_throws ArgumentError LandauMetricStructure(
            space, fam, LandauKernel(2, 0.1))
        @test_throws ArgumentError LandauMetricStructure(space, fam; kappa=-1.0)
        @test_throws DimensionMismatch metric_operator_matrix(metric, zeros(N + 1))
        @test_throws DimensionMismatch metric_apply(metric, u, zeros(N + 1))
        @test_throws DimensionMismatch metric_bracket_gradients(
            metric, u, g, zeros(N + 1))
    end
end
