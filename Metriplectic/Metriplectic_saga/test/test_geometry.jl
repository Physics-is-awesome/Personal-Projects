@testset "Geometry elements" begin
    @testset "affine mapping" begin
        elem = LineElement(2.0, 6.0)
        @test reference_to_physical(elem, -1.0) ≈ 2.0
        @test reference_to_physical(elem, 1.0) ≈ 6.0
        @test reference_to_physical(elem, 0.0) ≈ 4.0
        @test reference_to_physical(elem, 0.5) ≈ 5.0

        @test physical_to_reference(elem, 2.0) ≈ -1.0
        @test physical_to_reference(elem, 6.0) ≈ 1.0
        @test physical_to_reference(elem, 4.0) ≈ 0.0

        # round trip
        for ξ in [-1.0, -0.3, 0.0, 0.7, 1.0]
            x = reference_to_physical(elem, ξ)
            @test physical_to_reference(elem, x) ≈ ξ atol=1e-14
        end
    end

    @testset "jacobian and scaling" begin
        elem = LineElement(-3.0, 1.0)
        @test jacobian(elem) ≈ 2.0
        @test derivative_scale(elem) ≈ 0.5
        @test element_length(elem) ≈ 4.0
        @test jacobian(elem) * derivative_scale(elem) ≈ 1.0

        elem2 = LineElement(0.0, 1.0)
        @test jacobian(elem2) ≈ 0.5
        @test derivative_scale(elem2) ≈ 2.0
    end

    @testset "endpoints" begin
        elem = LineElement(1, 3)
        @test endpoints(elem) == (1, 3)
        @test elem isa LineElement{Int}
        @test jacobian(elem) == 1
    end

    @testset "invalid elements" begin
        @test_throws ArgumentError LineElement(1.0, 1.0)
        @test_throws ArgumentError LineElement(2.0, -1.0)
        @test_throws ArgumentError LineElement(NaN, 1.0)
        @test_throws ArgumentError LineElement(0.0, Inf)
    end
end
