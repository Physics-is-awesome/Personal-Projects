@testset "L2 projection" begin
    @testset "exact polynomial reproduction on reference element" begin
        # f(x) = 2 + 3x - x^2 + 0.5*x^3
        f(x) = 2 + 3x - x^2 + 0.5 * x^3
        # Represent in Legendre basis? easier: check pointwise reconstruction
        basis = LegendreBasis(3)
        rule = gauss_legendre(4) # enough for degree 3*? projection needs integral f*P_i up to deg 3+3
        coeffs = project_l2(f, basis, rule)

        xs = [-1.0, -0.4, 0.0, 0.25, 0.9]
        for x in xs
            @test evaluate_polynomial(coeffs, basis, x) ≈ f(x) atol=1e-13
        end

        # also check coefficients by manual Legendre expansion
        # x = P1, x^2 = (2P2 + P0)/3, x^3 = (2P3 + 3P1)/5
        # f = 2*P0 + 3*P1 - (2P2+P0)/3 + 0.5*(2P3+3P1)/5
        #   = (2 - 1/3) P0 + (3 + 0.3) P1 + (-2/3) P2 + (0.2) P3
        #   = (5/3) P0 + (3.3) P1 + (-2/3) P2 + 0.2 P3
        @test coeffs[1] ≈ 5/3 atol=1e-13
        @test coeffs[2] ≈ 3.3 atol=1e-13
        @test coeffs[3] ≈ -2/3 atol=1e-13
        @test coeffs[4] ≈ 0.2 atol=1e-13
    end

    @testset "exact reproduction on physical element" begin
        elem = LineElement(2.0, 5.0)
        # polynomial in physical coordinate
        f(x) = 1 - 2x + x^2
        basis = LegendreBasis(2)
        rule = gauss_legendre(4)
        coeffs = project_l2(f, basis, rule, elem)

        # check at physical points
        for x in [2.0, 2.7, 3.5, 4.8, 5.0]
            @test evaluate_polynomial(coeffs, basis, elem, x) ≈ f(x) atol=1e-12
        end
    end

    @testset "nonpolynomial projection and orthogonality of residual" begin
        elem = LineElement(-1.0, 1.0)
        f(x) = sin(pi * x)
        basis = LegendreBasis(5)
        rule = gauss_legendre(10) # high order for nonpolynomial
        coeffs = project_l2(f, basis, rule, elem)
        lm = local_mass_matrix(basis, rule, elem)

        # Orthogonality of residual: ∫ (f - u_h) P_i dx = 0
        V = vandermonde(basis, rule.nodes)
        for i in 0:basis.degree
            residual = integrate(x -> (f(x) - evaluate_polynomial(coeffs, basis, elem, x)) * legendre_value(i, x), rule)
            @test abs(residual) < 1e-13
        end

        # Projection should be better than raw point sampling in L2 sense
        # (basic sanity)
        err2 = integrate(x -> (f(x) - evaluate_polynomial(coeffs, basis, elem, x))^2, rule)
        @test err2 < 1e-4
    end

    @testset "convergence with polynomial degree" begin
        elem = LineElement(0.0, 1.0)
        f(x) = exp(x)
        rule = gauss_legendre(20)
        errors = Float64[]
        for p in 0:8
            basis = LegendreBasis(p)
            coeffs = project_l2(f, basis, rule, elem)
            # L2 error via quadrature
            err2 = 0.0
            for (ξ, w) in zip(rule.nodes, rule.weights)
                x = reference_to_physical(elem, ξ)
                diff = f(x) - evaluate_polynomial(coeffs, basis, ξ)
                err2 += w * jacobian(elem) * diff^2
            end
            push!(errors, sqrt(max(err2, 0.0)))
        end
        # errors should decrease monotonically until roundoff plateau
        for i in 2:length(errors)
            if errors[i - 1] > 1e-13
                @test errors[i] < errors[i - 1] * 1.1 # allow tiny numerical wiggle
            end
        end
        @test minimum(errors) < 1e-10
    end

    @testset "different degrees on non-reference element" begin
        elem = LineElement(-2.0, 3.0)
        f(x) = x^4 - 2x + 1
        for p in 4:7
            basis = LegendreBasis(p)
            rule = gauss_legendre(p + 3)
            coeffs = project_l2(f, basis, rule, elem)
            for x in range(elem.a, elem.b; length=7)
                @test evaluate_polynomial(coeffs, basis, elem, x) ≈ f(x) atol=1e-11
            end
        end
    end

    @testset "in-place projection" begin
        f(x) = x^2
        basis = LegendreBasis(2)
        rule = gauss_legendre(3)
        elem = LineElement(-1.0, 1.0)
        coeffs = zeros(3)
        project_l2!(coeffs, f, basis, rule, elem)
        coeffs2 = project_l2(f, basis, rule, elem)
        @test coeffs ≈ coeffs2
    end
end
