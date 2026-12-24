@testset "DG space/field/traces/fluxes/weak derivative" begin
    @testset "DGSpace and DGField projection" begin
        mesh = uniform_mesh(0.0, 2.0, 4)
        basis = LegendreBasis(3)
        rule = gauss_legendre(5)
        space = DGSpace(basis, rule, mesh)

        @test ndofs_per_cell(space) == 4
        @test ncells(space) == 4
        @test ndofs_total(space) == 16

        f(x) = x^3 - 2x + 1
        field = project_field(f, space)
        @test size(coefficients(field)) == (4, 4)

        for e in 1:ncells(mesh)
            el = element(mesh, e)
            for x in range(el.a, el.b; length=4)
                @test evaluate_at(field, e, el, x) ≈ f(x) atol=1e-12
            end
        end
    end

    @testset "traces" begin
        basis = LegendreBasis(2)
        # u(ξ) = 1 + 2*ξ + 3*P2(ξ), P2(-1)=1, P2(1)=1
        c = [1.0, 2.0, 3.0]
        @test right_trace(c, basis) ≈ (1 + 2 + 3)
        @test left_trace(c, basis) ≈ (1 - 2 + 3)
        @test trace_value(c, basis, :left) ≈ left_trace(c, basis)
        @test trace_value(c, basis, :right) ≈ right_trace(c, basis)

        mesh = uniform_mesh(0.0, 1.0, 2)
        space = DGSpace(basis, gauss_legendre(4), mesh)
        # project linear function for continuity across interior face
        field = project_field(x -> 2x + 1, space)
        conn = build_connectivity(mesh)
        uminus, uplus = interface_traces(field, interior_faces(conn)[1])
        @test uminus ≈ uplus atol=1e-12
        @test uminus ≈ 2 * 0.5 + 1 atol=1e-12
    end

    @testset "numerical fluxes" begin
        f(u) = u
        @test numerical_flux(CentralFlux(), 1.0, 3.0, f) ≈ 2.0
        @test numerical_flux(UpwindFlux(1.0), 1.0, 3.0, f) ≈ 1.0
        @test numerical_flux(UpwindFlux(-2.0), 1.0, 3.0, f) ≈ 3.0
        @test numerical_flux(RusanovFlux(2.0), 1.0, 3.0, f) ≈ (1 + 3) / 2 - (2 / 2) * (3 - 1)
        # convenience
        @test numerical_flux(UpwindFlux(1.0), 1.0, 3.0) ≈ 1.0
    end

    @testset "weak derivative" begin
        # exact for polynomial when traces are exact
        basis = LegendreBasis(3)
        rule = gauss_legendre(4)
        elem = LineElement(0.0, 2.0) # J=1, scale=1? jacobian=(2)/2=1, derivative_scale=1
        # physical polynomial u(x)=x^2. On reference x = 1 + ξ, u = (1+ξ)^2 = 1+2ξ+ξ^2
        # ξ=P1, ξ^2=(2P2+P0)/3 => u = (1+1/3)P0 + 2P1 + 2/3 P2
        c = [4/3, 2.0, 2/3, 0.0]
        uL = evaluate_polynomial(c, basis, -1.0)
        uR = evaluate_polynomial(c, basis, 1.0)
        dq = weak_derivative(c, basis, rule, elem, uL, uR)
        # du/dx = 2x = 2+2ξ = 2P0 + 2P1
        @test dq[1] ≈ 2.0 atol=1e-12
        @test dq[2] ≈ 2.0 atol=1e-12
        @test abs(dq[3]) < 1e-12
        @test abs(dq[4]) < 1e-12
    end
end
