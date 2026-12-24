@testset "Global 1D mass assembly" begin
    mesh = Mesh1D([0.0, 0.5, 2.0, 3.0])
    basis = LegendreBasis(3)
    rule = gauss_legendre(5)
    space = DGSpace(basis, rule, mesh)
    Np = ndofs_per_cell(space)
    Ne = ncells(space)
    N = ndofs_total(space)
    @test Np == 4
    @test Ne == 3
    @test N == 12

    @testset "global DOF layout and field conversion" begin
        for e in 1:Ne
            @test collect(global_dof_range(space, e)) ==
                  collect(((e - 1) * Np + 1):(e * Np))
            for a in 1:Np
                @test global_dof(space, e, a) == (e - 1) * Np + a
            end
        end
        @test_throws ArgumentError global_dof(space, 0, 1)
        @test_throws ArgumentError global_dof(space, Ne + 1, 1)
        @test_throws ArgumentError global_dof(space, 1, 0)
        @test_throws ArgumentError global_dof(space, 1, Np + 1)
        @test_throws ArgumentError global_dof_range(space, 0)
        @test_throws ArgumentError global_dof_range(space, Ne + 1)

        f(x) = x^2 - 1
        field = project_field(f, space)
        v = to_global_vector(field)
        @test length(v) == N
        @test v == vec(field.coeffs)
        v0 = copy(v)
        v[1] += 1.0
        @test field.coeffs[1, 1] == v0[1]
        @test field.coeffs[1, 1] != v[1]

        reconstructed = from_global_vector(space, v0)
        @test coefficients(reconstructed) == field.coeffs
        @test_throws ArgumentError from_global_vector(space, zeros(N - 1))
    end

    @testset "global mass diagonal and sparse assembly" begin
        widths = cell_widths(mesh)
        d = global_mass_diagonal(space)
        @test length(d) == N
        for e in 1:Ne
            h = widths[e]
            Mloc = element_mass_matrix(space, e)
            for a in 1:Np
                @test d[global_dof(space, e, a)] ≈ h / (2a - 1) atol=1e-15
            end
            @test d[global_dof_range(space, e)] ≈
                  [Mloc[a, a] for a in 1:Np] atol=1e-12
        end

        M = assemble_global_mass(space)
        @test issparse(M)
        @test size(M) == (N, N)
        @test nnz(M) == N
        @test Matrix(M) ≈ Matrix(Diagonal(d)) atol=1e-15
        @test M == spdiagm(0 => d)
    end

    @testset "mass application and solves" begin
        M = assemble_global_mass(space)
        x = collect(1.0:N) .+ 0.1 .* sin.(1:N)
        y = global_mass_apply(space, x)
        @test y ≈ M * x atol=1e-12

        ylocal = similar(x)
        for e in 1:Ne
            idx = global_dof_range(space, e)
            ylocal[idx] = element_mass_matrix(space, e) * x[idx]
        end
        @test y ≈ ylocal atol=1e-12

        y2 = zeros(N)
        global_mass_apply!(y2, space, x)
        @test y2 ≈ y atol=1e-15

        b = sin.(1:N) .+ 0.5
        xsol = global_mass_solve(space, b)
        @test M * xsol ≈ b atol=1e-12
        @test xsol ≈ b ./ global_mass_diagonal(space) atol=1e-15

        xlocal = similar(b)
        for e in 1:Ne
            idx = global_dof_range(space, e)
            lm = local_mass_matrix(basis, rule, element(mesh, e))
            mass_matrix_solve!(view(xlocal, idx), lm, view(b, idx))
        end
        @test xsol ≈ xlocal atol=1e-11

        x3 = similar(b)
        global_mass_solve!(x3, space, b)
        @test x3 ≈ xsol atol=1e-15

        # In-place solve supports aliasing the right-hand side.
        b2 = copy(b)
        global_mass_solve!(b2, space, b2)
        @test M * b2 ≈ b atol=1e-12

        @test_throws DimensionMismatch global_mass_apply(space, zeros(N - 1))
        @test_throws DimensionMismatch global_mass_solve(space, zeros(N + 1))
        @test_throws DimensionMismatch global_mass_apply!(zeros(N - 1), space, x)
        @test_throws DimensionMismatch global_mass_solve!(zeros(N - 1), space, b)
    end
end
