@testset "Legendre basis" begin
    @testset "low-order values" begin
        xs = [-1.0, -0.5, 0.0, 0.2, 1.0]
        for x in xs
            @test legendre_value(0, x) ≈ 1.0
            @test legendre_value(1, x) ≈ x
            @test legendre_value(2, x) ≈ (3x^2 - 1) / 2
            @test legendre_value(3, x) ≈ (5x^3 - 3x) / 2
            @test legendre_value(4, x) ≈ (35x^4 - 30x^2 + 3) / 8
        end
    end

    @testset "endpoints" begin
        for n in 0:10
            @test legendre_value(n, 1.0) ≈ 1.0 atol=1e-14
            @test legendre_value(n, -1.0) ≈ (-1)^n atol=1e-14
        end
    end

    @testset "derivative values" begin
        xs = [-0.9, -0.25, 0.0, 0.4, 0.8]
        for x in xs
            @test legendre_derivative(0, x) ≈ 0.0 atol=1e-14
            @test legendre_derivative(1, x) ≈ 1.0 atol=1e-14
            @test legendre_derivative(2, x) ≈ 3x atol=1e-14
            @test legendre_derivative(3, x) ≈ (15x^2 - 3) / 2 atol=1e-14
            @test legendre_derivative(4, x) ≈ (35x^3 - 15x) / 2 atol=1e-13
        end
    end

    @testset "endpoint derivatives" begin
        for n in 0:12
            @test legendre_derivative(n, 1.0) ≈ n * (n + 1) / 2 atol=1e-12
            @test legendre_derivative(n, -1.0) ≈ (-1)^(n + 1) * n * (n + 1) / 2 atol=1e-12
        end
    end

    @testset "orthogonality" begin
        pmax = 6
        rule = gauss_legendre(pmax + 1) # integrates up to degree 2pmax+1
        for m in 0:pmax, n in 0:pmax
            val = integrate(x -> legendre_value(m, x) * legendre_value(n, x), rule)
            expected = m == n ? 2 / (2n + 1) : 0.0
            @test val ≈ expected atol=1e-13
        end
    end

    @testset "vandermonde and in-place evaluation" begin
        basis = LegendreBasis(4)
        nodes = [-1.0, -0.3, 0.1, 0.9]
        V = vandermonde(basis, nodes)
        D = derivative_vandermonde(basis, nodes)
        @test size(V) == (4, 5)
        @test size(D) == (4, 5)

        for (i, x) in enumerate(nodes)
            vals = evaluate(basis, x)
            dvals = evaluate_derivative(basis, x)
            @test V[i, :] ≈ vals
            @test D[i, :] ≈ dvals

            vals2 = zeros(5)
            dvals2 = zeros(5)
            evaluate!(vals2, basis, x)
            evaluate_derivative!(dvals2, basis, x)
            @test vals2 ≈ vals
            @test dvals2 ≈ dvals
        end
    end

    @testset "input validation" begin
        @test_throws ArgumentError LegendreBasis(-1)
        @test_throws ArgumentError legendre_value(-1, 0.0)
        @test_throws ArgumentError legendre_derivative(-1, 0.0)
    end
end
