@testset "Tensor-product discretization" begin
    @testset "tensor quadrature" begin
        r1 = gauss_legendre(3)
        r2 = gauss_legendre(2)
        tq = tensor_quadrature(r1, r2)
        @test length(tq.weights) == 6
        @test sum(tq.weights) ≈ 4.0 atol=1e-14
        # integrate x^2 * y^2 over [-1,1]^2 = (2/3)*(2/3)=4/9
        val = integrate((x, y) -> x^2 * y^2, tq)
        @test val ≈ 4/9 atol=1e-14
    end

    @testset "tensor basis and vandermonde" begin
        basis = TensorLegendreBasis(2, 1) # 3*2 = 6 modes
        tq = tensor_quadrature(gauss_legendre(3), gauss_legendre(2))
        V = tensor_vandermonde(basis, tq)
        @test size(V) == (6, 6)

        # test evaluation consistency
        coeffs = zeros(6)
        # set mode (i=2,j=1) -> m = j*(p1+1)+i+1 = 1*3 + 2 + 1 = 6
        coeffs[6] = 1.0
        for q in 1:length(tq.weights)
            ξ, η = tq.points[q]
            @test evaluate_tensor(coeffs, basis, ξ, η) ≈ legendre_value(2, ξ) * legendre_value(1, η) atol=1e-14
            @test V[q, 6] ≈ legendre_value(2, ξ) * legendre_value(1, η) atol=1e-14
        end
    end

    @testset "tensor mass matrix" begin
        basis = TensorLegendreBasis(2, 2)
        tq = tensor_quadrature(gauss_legendre(3), gauss_legendre(3))
        M = tensor_mass_matrix(basis, tq)
        @test size(M) == (9, 9)
        @test M ≈ Symmetric(M) atol=1e-14

        # check diagonal analytical values: M_{(i,j),(i,j)} = (2/(2i+1))*(2/(2j+1))
        for j in 0:2, i in 0:2
            m = j * 3 + i + 1
            @test M[m, m] ≈ (2/(2i+1)) * (2/(2j+1)) atol=1e-13
        end

        # apply_tensor_mass matches full matrix
        r1 = gauss_legendre(3); r2 = gauss_legendre(3)
        M1 = assemble_mass_matrix(basis.basis1, r1)
        M2 = assemble_mass_matrix(basis.basis2, r2)
        x = collect(1.0:9.0)
        @test apply_tensor_mass(M1, M2, x) ≈ M * x atol=1e-13
    end

    @testset "TensorDGSpace" begin
        space = TensorDGSpace(2, 3, 4, 4)
        @test ndofs(space) == 12
        @test degrees(space) == (2, 3)
        @test size(tensor_vandermonde(space.basis, space.quadrature), 2) == 12
    end
end
