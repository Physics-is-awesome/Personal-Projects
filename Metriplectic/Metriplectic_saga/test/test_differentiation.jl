@testset "Differentiation" begin
    @testset "reference derivative of constants and linear polynomials" begin
        basis = LegendreBasis(3)
        nodes = [-1.0, -0.2, 0.5, 1.0]

        # constant u = 2
        c = [2.0, 0.0, 0.0, 0.0]
        dref = differentiate_reference(c, basis, nodes)
        @test all(abs.(dref) .< 1e-14)

        # linear u = 3 + 2x = 3*P0 + 2*P1
        c = [3.0, 2.0, 0.0, 0.0]
        dref = differentiate_reference(c, basis, nodes)
        @test all(dref .≈ 2.0)
    end

    @testset "higher-order polynomial derivative" begin
        basis = LegendreBasis(4)
        # u = x^3 => du/dx = 3x^2
        # x^3 = (2P3 + 3P1)/5
        c = [0.0, 3/5, 0.0, 2/5, 0.0]
        nodes = [-0.9, -0.3, 0.0, 0.4, 1.0]
        dref = differentiate_reference(c, basis, nodes)
        for (i, x) in enumerate(nodes)
            @test dref[i] ≈ 3x^2 atol=1e-13
        end

        # u = P4, derivative known: P4' = 7P3 + 3P1? wait compute
        # P4 = (35x^4 - 30x^2 + 3)/8, P4' = (140x^3 - 60x)/8 = (35x^3 - 15x)/2
        c4 = [0.0, 0.0, 0.0, 0.0, 1.0]
        dref4 = differentiate_reference(c4, basis, nodes)
        for (i, x) in enumerate(nodes)
            @test dref4[i] ≈ (35x^3 - 15x) / 2 atol=1e-12
        end
    end

    @testset "coefficient-space differentiation agrees with pointwise" begin
        basis = LegendreBasis(5)
        # arbitrary polynomial coefficients
        c = [1.0, -2.0, 0.5, 3.0, -1.0, 2.0]
        dc = derivative_coefficients(c, basis)

        nodes = [-1.0, -0.7, -0.1, 0.3, 0.8, 1.0]
        dref = differentiate_reference(c, basis, nodes)
        # evaluate derivative polynomial from dc at same nodes
        drecon = [evaluate_polynomial(dc, basis, ξ) for ξ in nodes]
        @test dref ≈ drecon atol=1e-12

        # also check in-place
        dc2 = zeros(6)
        derivative_coefficients!(dc2, c, basis)
        @test dc2 ≈ dc
    end

    @testset "physical element scaling" begin
        elem = LineElement(2.0, 6.0) # length 4, jacobian 2, scale 0.5
        basis = LegendreBasis(2)
        # represent physical polynomial u(x) = x^2 in reference coeffs
        # x = 4 + 2ξ, u = (4+2ξ)^2 = 16 + 16ξ + 4ξ^2
        # ξ = P1, ξ^2 = (2P2 + P0)/3
        # u = 16*P0 + 16*P1 + 4*(2P2 + P0)/3 = (16 + 4/3)P0 + 16P1 + (8/3)P2
        c = [16 + 4/3, 16.0, 8/3]

        nodes = [-1.0, -0.5, 0.0, 0.5, 1.0]
        dphys = differentiate_physical(c, basis, nodes, elem)
        for (i, ξ) in enumerate(nodes)
            x = reference_to_physical(elem, ξ)
            @test dphys[i] ≈ 2x atol=1e-12
        end

        # coefficient-space physical derivative
        dcphys = derivative_coefficients_physical(c, basis, elem)
        for (i, ξ) in enumerate(nodes)
            x = reference_to_physical(elem, ξ)
            @test evaluate_polynomial(dcphys, basis, ξ) ≈ 2x atol=1e-12
        end
    end

    @testset "derivative matrix shapes and consistency" begin
        basis = LegendreBasis(3)
        rule = gauss_legendre(4)
        elem = LineElement(0.0, 2.0)
        Dref = reference_derivative_matrix(basis, rule.nodes)
        Dphys = physical_derivative_matrix(basis, rule.nodes, elem)
        @test size(Dref) == (4, 4)
        @test Dphys ≈ derivative_scale(elem) .* Dref

        # in-place
        D2 = zeros(4, 4)
        reference_derivative_matrix!(D2, basis, rule.nodes)
        @test D2 ≈ Dref
        physical_derivative_matrix!(D2, basis, rule.nodes, elem)
        @test D2 ≈ Dphys
    end
end
