@testset "Mass matrix" begin
    @testset "reference element analytical agreement" begin
        for p in 0:6
            basis = LegendreBasis(p)
            rule = gauss_legendre(p + 1)
            M = assemble_mass_matrix(basis, rule)
            @test size(M) == (p + 1, p + 1)
            @test M ≈ Symmetric(M) atol=1e-14

            # analytical diagonal
            Mexact = zeros(p + 1, p + 1)
            for i in 0:p
                Mexact[i + 1, i + 1] = 2 / (2i + 1)
            end
            @test M ≈ Mexact atol=1e-13
        end
    end

    @testset "symmetry and positive definiteness" begin
        basis = LegendreBasis(5)
        rule = gauss_legendre(6)
        elem = LineElement(-2.0, 3.0)
        M = assemble_mass_matrix(basis, rule, elem)
        @test issymmetric(M)
        vals = eigvals(Symmetric(M))
        @test all(vals .> 0)
    end

    @testset "physical element scaling" begin
        basis = LegendreBasis(4)
        rule = gauss_legendre(5)
        elem = LineElement(1.0, 4.0) # length 3
        M = assemble_mass_matrix(basis, rule, elem)

        Mexact = zeros(5, 5)
        for i in 0:4
            Mexact[i + 1, i + 1] = (4.0 - 1.0) / (2i + 1)
        end
        @test M ≈ Mexact atol=1e-13
    end

    @testset "apply and solve" begin
        basis = LegendreBasis(3)
        rule = gauss_legendre(4)
        elem = LineElement(0.0, 2.0)
        lm = local_mass_matrix(basis, rule, elem)

        x = [1.0, -2.0, 0.5, 3.0]
        y = mass_matrix_apply(lm, x)
        @test y ≈ lm.matrix * x atol=1e-14

        y2 = zeros(4)
        mass_matrix_apply!(y2, lm, x)
        @test y2 ≈ y

        b = copy(y)
        xsol = mass_matrix_solve(lm, b)
        @test xsol ≈ x atol=1e-13

        xsol2 = zeros(4)
        mass_matrix_solve!(xsol2, lm, b)
        @test xsol2 ≈ x atol=1e-13

        # solve should not mutate factorization's meaning; matrix intact
        @test lm.matrix * xsol ≈ b atol=1e-13
    end
end
