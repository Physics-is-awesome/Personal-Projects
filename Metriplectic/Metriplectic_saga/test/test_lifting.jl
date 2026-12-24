@testset "Face operators, lifting, and discrete gradient" begin
    @testset "jump and average" begin
        @test jump(2.0, 0.5) ≈ 1.5
        @test average(2.0, 0.5) ≈ 1.25
        @test jump(2.0, 0.5, 1.0, -1.0) ≈ 1.5
        @test jump(2.0, 0.5, -1.0, 1.0) ≈ -1.5

        mesh = uniform_mesh(0.0, 1.0, 3)
        basis = LegendreBasis(3)
        rule = gauss_legendre(5)
        space = DGSpace(basis, rule, mesh)
        field = project_field(x -> x^2, space)

        conn = build_connectivity(mesh)
        face = interior_faces(conn)[1]
        u_minus, u_plus = interface_traces(field, face)
        @test jump(field, face) ≈ jump(u_minus, u_plus) atol=1e-14
        @test average(field, face) ≈ average(u_minus, u_plus) atol=1e-14
        @test abs(jump(field, face)) < 1e-13
        xf = mesh.vertices[face.left + 1]
        @test average(field, face) ≈ xf^2 atol=1e-12

        connp = build_connectivity(mesh; periodic=true)
        pface = periodic_faces(connp)[1]
        @test jump(field, pface) ≈
              jump(interface_traces(field, pface)...) atol=1e-14
        @test average(field, pface) ≈
              average(interface_traces(field, pface)...) atol=1e-14
    end

    @testset "broken gradient and lifting matrices" begin
        mesh = Mesh1D([0.0, 0.5, 2.0, 3.0])
        basis = LegendreBasis(3)
        rule = gauss_legendre(5)
        space = DGSpace(basis, rule, mesh)
        Np = ndofs_per_cell(space)
        Ne = ncells(space)
        N = ndofs_total(space)
        conn = build_connectivity(mesh)

        V = vandermonde(basis, rule.nodes)
        D = derivative_vandermonde(basis, rule.nodes)
        Gref = V' * (rule.weights .* D)

        Gvol = broken_gradient_matrix(space)
        @test issparse(Gvol)
        @test size(Gvol) == (N, N)
        for e in 1:Ne
            idx = global_dof_range(space, e)
            @test Matrix(Gvol[idx, idx]) ≈ Gref atol=1e-13
            for f in 1:Ne
                f == e && continue
                jdx = global_dof_range(space, f)
                @test nnz(Gvol[idx, jdx]) == 0
            end
        end

        wconst = to_global_vector(project_field(x -> 1.0, space))
        @test Gvol * wconst ≈ zeros(N) atol=1e-14

        Rface = face_lifting_matrix(space, conn)
        @test issparse(Rface)
        @test size(Rface) == (N, N)
        @test nnz(Rface) > 0
        @test Matrix(face_lifting_matrix(space)) ≈ Matrix(Rface) atol=1e-15

        faces = interior_faces(conn)
        Rsum = face_lifting_matrix(space, faces[1])
        for face in faces[2:end]
            Rsum += face_lifting_matrix(space, face)
        end
        @test Matrix(Rface) ≈ Matrix(Rsum) atol=1e-14
        # Constant functions have no jump, so their face lifting vanishes.
        @test Rface * wconst ≈ zeros(N) atol=1e-14

        L = lifting_matrix(space, conn)
        @test issparse(L)
        @test Matrix(lifting_matrix(space)) ≈ Matrix(L) atol=1e-15
        w = sin.(1:N) .+ 0.3
        @test L * w ≈ global_mass_solve(space, Rface * w) atol=1e-12

        # A single-face lifting touches only the two adjacent elements.
        for face in faces
            Lf = lifting_matrix(space, face)
            @test issparse(Lf)
            rows, cols, vals = findnz(Lf)
            @test !isempty(rows)
            allowed = vcat(collect(global_dof_range(space, face.left)),
                           collect(global_dof_range(space, face.right)))
            @test all(i -> i in allowed, rows)
            @test all(j -> j in allowed, cols)
            @test all(v -> abs(v) > 0, vals)
        end

        # Periodic face lifting touches the last and first elements.
        connp = build_connectivity(mesh; periodic=true)
        pface = periodic_faces(connp)[1]
        Lp = lifting_matrix(space, pface)
        rows, cols, vals = findnz(Lp)
        @test !isempty(rows)
        allowedp = vcat(collect(global_dof_range(space, pface.left)),
                        collect(global_dof_range(space, pface.right)))
        @test all(i -> i in allowedp, rows)
        @test all(j -> j in allowedp, cols)
        @test all(v -> abs(v) > 0, vals)
    end

    @testset "discrete gradient D_h" begin
        mesh = Mesh1D([0.0, 0.5, 2.0, 3.0])
        basis = LegendreBasis(3)
        rule = gauss_legendre(5)
        space = DGSpace(basis, rule, mesh)
        N = ndofs_total(space)
        conn = build_connectivity(mesh)

        Gvol = broken_gradient_matrix(space)
        Rface = face_lifting_matrix(space, conn)
        D_h = dg_gradient_matrix(space, conn)
        @test issparse(D_h)
        @test size(D_h) == (N, N)
        @test nnz(D_h) < N^2
        @test Matrix(dg_gradient_matrix(space)) ≈ Matrix(D_h) atol=1e-15

        w = sin.(1:N) .+ 0.3
        rhs = Gvol * w + Rface * w
        @test D_h * w ≈ global_mass_solve(space, rhs) atol=1e-12

        # D_h reproduces the exact derivative of continuous polynomials.
        funcs = (x -> 1.0, x -> x, x -> x^2, x -> 3x^2 - x + 2)
        derivs = (x -> 0.0, x -> 1.0, x -> 2x, x -> 6x - 1)
        for (f, df) in zip(funcs, derivs)
            coeffs = to_global_vector(project_field(f, space))
            expected = to_global_vector(project_field(df, space))
            @test D_h * coeffs ≈ expected atol=1e-11
        end

        # Periodic constants remain in the kernel.
        connp = build_connectivity(mesh; periodic=true)
        Dp = dg_gradient_matrix(space, connp)
        @test issparse(Dp)
        wconst = to_global_vector(project_field(x -> 1.0, space))
        @test Dp * wconst ≈ zeros(N) atol=1e-13
    end

    @testset "piecewise-constant jump sign" begin
        mesh = uniform_mesh(0.0, 1.0, 2)
        space = DGSpace(LegendreBasis(0), gauss_legendre(1), mesh)
        conn = build_connectivity(mesh)
        D0 = dg_gradient_matrix(space, conn)
        @test Matrix(D0) ≈ [-1.0 1.0; -1.0 1.0] atol=1e-12
        @test D0 * [1.0, 1.0] ≈ zeros(2) atol=1e-14
        @test D0 * [1.0, 0.0] ≈ [-1.0, -1.0] atol=1e-12
        @test D0 * [0.0, 1.0] ≈ [1.0, 1.0] atol=1e-12
    end
end
