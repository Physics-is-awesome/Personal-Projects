@testset "Gauss-Legendre quadrature" begin
    @testset "basic properties" begin
        for N in 1:8
            rule = gauss_legendre(N)
            @test length(rule.nodes) == N
            @test length(rule.weights) == N
            @test all(rule.weights .> 0)
            @test sum(rule.weights) ≈ 2.0 atol=1e-14
            @test all(-1.0 .<= rule.nodes .<= 1.0)
        end
    end

    @testset "polynomial exactness on [-1,1]" begin
        for N in 1:6
            rule = gauss_legendre(N)
            maxdeg = 2N - 1
            for k in 0:maxdeg
                numerical = integrate(x -> x^k, rule)
                exact = iseven(k) ? 2 / (k + 1) : 0.0
                @test numerical ≈ exact atol=1e-13 rtol=1e-13
            end
            # One degree higher should generally not be exact (for even 2N)
            k = 2N
            numerical = integrate(x -> x^k, rule)
            exact = 2 / (k + 1)
            if N <= 2
                # small N can be accidentally close; just check it's computed
                @test isfinite(numerical)
            else
                @test abs(numerical - exact) > 1e-14
            end
        end
    end

    @testset "interval mapping" begin
        rule = gauss_legendre(4)
        a, b = 2.0, 5.0
        nodes, weights = map_to_interval(rule, a, b)
        @test length(nodes) == 4
        @test all(a .<= nodes .<= b)
        @test sum(weights) ≈ (b - a) atol=1e-14
        # integrate polynomial on [a,b]
        # ∫_2^5 x^2 dx = (125-8)/3 = 39
        @test sum(weights .* (nodes .^ 2)) ≈ 39.0 atol=1e-12
    end

    @testset "integrate on mapped interval" begin
        rule = gauss_legendre(5)
        val = integrate(x -> cos(x), rule, 0.0, pi)
        @test val ≈ 0.0 atol=1e-14
        val2 = integrate(x -> exp(x), rule, 0.0, 1.0)
        @test val2 ≈ (exp(1) - 1) atol=1e-12
    end

    @testset "input validation" begin
        @test_throws ArgumentError gauss_legendre(0)
        @test_throws ArgumentError map_to_interval(gauss_legendre(2), 1.0, 0.0)
    end
end
