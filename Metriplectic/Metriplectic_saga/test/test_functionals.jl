@testset "Functionals and discrete functional derivatives" begin
    @testset "entropy families and domains" begin
        @test entropy_family_name(BoltzmannEntropy()) == "boltzmann"
        @test entropy_family_name(QuadraticEntropy()) == "quadratic"
        @test entropy_family_name(FermiDiracEntropy()) == "fermi_dirac"

        # Analytic values at selected admissible points.
        f = 1.0
        @test entropy_density(BoltzmannEntropy(), f) ≈ 0.0 atol=1e-15
        @test entropy_prime(BoltzmannEntropy(), f) ≈ -1.0 atol=1e-15
        @test entropy_second(BoltzmannEntropy(), f) ≈ -1.0 atol=1e-15
        @test compatible_mobility(BoltzmannEntropy(), f) ≈ 1.0 atol=1e-15

        f = 2.0
        @test entropy_density(QuadraticEntropy(), f) ≈ -2.0 atol=1e-15
        @test entropy_prime(QuadraticEntropy(), f) ≈ -2.0 atol=1e-15
        @test entropy_second(QuadraticEntropy(), f) ≈ -1.0 atol=1e-15
        @test compatible_mobility(QuadraticEntropy(), f) ≈ 1.0 atol=1e-15

        f = 0.25
        @test entropy_density(FermiDiracEntropy(), f) ≈
              -f * log(f) - (1 - f) * log(1 - f) atol=1e-15
        @test entropy_prime(FermiDiracEntropy(), f) ≈ log((1 - f) / f) atol=1e-15
        @test entropy_second(FermiDiracEntropy(), f) ≈ -1 / (f * (1 - f)) atol=1e-14
        @test compatible_mobility(FermiDiracEntropy(), f) ≈ f * (1 - f) atol=1e-15

        for fam in (BoltzmannEntropy(), QuadraticEntropy(), FermiDiracEntropy())
            for probe in (0.15, 0.4, 0.85)
                @test abs(morrison_residual(fam, probe)) <= 1e-13
                @test compatible_mobility(fam, probe) * entropy_second(fam, probe) ≈
                      -1.0 atol=1e-13
            end
        end

        # Explicit domain rejection.
        @test_throws ArgumentError entropy_density(BoltzmannEntropy(), 0.0)
        @test_throws ArgumentError entropy_density(BoltzmannEntropy(), -0.2)
        @test_throws ArgumentError entropy_prime(BoltzmannEntropy(), 0.0)
        @test_throws ArgumentError entropy_second(BoltzmannEntropy(), -1.0)
        @test_throws ArgumentError compatible_mobility(BoltzmannEntropy(), 0.0)
        @test_throws ArgumentError morrison_residual(BoltzmannEntropy(), -1.0)

        @test_throws ArgumentError entropy_density(FermiDiracEntropy(), 0.0)
        @test_throws ArgumentError entropy_density(FermiDiracEntropy(), 1.0)
        @test_throws ArgumentError entropy_density(FermiDiracEntropy(), 1.5)
        @test_throws ArgumentError entropy_prime(FermiDiracEntropy(), -0.1)
        @test_throws ArgumentError compatible_mobility(FermiDiracEntropy(), 1.0)

        @test_throws ArgumentError entropy_density(QuadraticEntropy(), NaN)
        @test_throws ArgumentError entropy_prime(QuadraticEntropy(), Inf)
        @test_throws ArgumentError entropy_second(QuadraticEntropy(), -Inf)
    end

    @testset "quadrature data and functional gradients" begin
        mesh = uniform_product_mesh(-pi, pi, 2, -pi, pi, 2)
        space = ProductDGSpace(2, 2, 4, 4, mesh)
        N = ndofs_total(space)
        data = product_quadrature_data(space)
        @test size(data.E) == (length(data.weights), N)
        @test length(data.xs) == length(data.weights) ==
              ncells(space) * length(space.quadrature.weights)
        @test sum(data.weights) ≈ (2pi) * (2pi) atol=1e-12

        u = to_global_vector(project_field(
            (x, v) -> 1.2 + 0.2 * sin(x) + 0.1 * cos(v) + 0.05 * cos(x - v),
            space))
        du = sin.(1:N)
        h = 1e-6

        S = EntropyFunctional(BoltzmannEntropy())
        value = functional_value(S, space, u, data)
        @test value ≈ functional_value(S, space, u) atol=1e-13
        grad = functional_gradient(S, space, u, data)
        @test grad ≈ functional_gradient(S, space, u) atol=1e-13
        fd = (functional_value(S, space, u .+ h .* du, data) -
              functional_value(S, space, u .- h .* du, data)) / (2h)
        @test fd ≈ sum(grad .* du) atol=1e-6
        delta = functional_variational_derivative(S, space, u, data)
        @test global_mass_apply(space, delta) ≈ grad atol=1e-12

        # Fermi-Dirac test state strictly in (0,1).
        u_fd = to_global_vector(project_field((x, v) -> 0.4, space))
        S_fd = EntropyFunctional(FermiDiracEntropy())
        grad_fd = functional_gradient(S_fd, space, u_fd, data)
        fd_fd = (functional_value(S_fd, space, u_fd .+ h .* du, data) -
                 functional_value(S_fd, space, u_fd .- h .* du, data)) / (2h)
        @test fd_fd ≈ sum(grad_fd .* du) atol=1e-6
        @test global_mass_apply(space, functional_variational_derivative(
            S_fd, space, u_fd, data)) ≈ grad_fd atol=1e-12

        # Nonpositive nodal values are rejected by the discrete Boltzmann functional.
        u_neg = copy(u)
        u_neg[1] = -1.0
        @test_throws ArgumentError functional_value(S, space, u_neg, data)
        @test_throws ArgumentError functional_gradient(S, space, u_neg, data)

        H = KineticEnergyFunctional(1.5)
        @test H.mass == 1.5
        gH = functional_gradient(H, space, u, data)
        @test functional_value(H, space, u, data) ≈ sum(gH .* u) atol=1e-11
        fdH = (functional_value(H, space, u .+ h .* du, data) -
               functional_value(H, space, u .- h .* du, data)) / (2h)
        @test fdH ≈ sum(gH .* du) atol=1e-8
        dH = functional_variational_derivative(H, space, u, data)
        @test global_mass_apply(space, dH) ≈ gH atol=1e-12
        # pv=2 represents v^2 exactly, so delta_h H = (mass/2) v^2 nodally.
        @test data.E * dH ≈ (1.5 / 2) .* (data.vs .^ 2) atol=1e-11

        F = FreeEnergyFunctional(H, S)
        @test functional_value(F, space, u, data) ≈
              functional_value(H, space, u, data) - value atol=1e-13
        @test functional_gradient(F, space, u, data) ≈ gH .- grad atol=1e-12
        @test functional_variational_derivative(F, space, u, data) ≈
              dH .- delta atol=1e-12

        @test_throws ArgumentError KineticEnergyFunctional(0.0)
        @test_throws ArgumentError KineticEnergyFunctional(-1.0)
        @test_throws ArgumentError KineticEnergyFunctional(NaN)
        @test_throws DimensionMismatch functional_value(S, space, zeros(N + 1))
        @test_throws DimensionMismatch functional_gradient(S, space, zeros(N + 1))
        @test_throws DimensionMismatch functional_variational_derivative(
            S, space, zeros(N + 1))
        @test_throws DimensionMismatch functional_value(H, space, zeros(N + 1))
        @test_throws DimensionMismatch functional_gradient(F, space, zeros(N + 1))
    end
end
