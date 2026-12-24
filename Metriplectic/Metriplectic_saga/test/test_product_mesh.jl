@testset "1D1V product mesh and phase connectivity" begin
    @testset "product cell indexing and linearization" begin
        for (Nx, Nv) in ((1, 1), (2, 3), (3, 2))
            mesh = uniform_product_mesh(-1.0, 1.0, Nx, -2.0, 2.0, Nv)
            @test ncells_x(mesh) == Nx
            @test ncells_v(mesh) == Nv
            @test ncells(mesh) == Nx * Nv
            @test ncells(xmesh(mesh)) == Nx
            @test ncells(vmesh(mesh)) == Nv

            seen = Set{Int}()
            for ev in 1:Nv, ex in 1:Nx
                e = cell_index(mesh, ex, ev)
                @test e == (ev - 1) * Nx + ex
                push!(seen, e)
                ex2, ev2 = cell_indices(mesh, e)
                @test ex2 == ex
                @test ev2 == ev
            end
            @test seen == Set(1:(Nx * Nv))
            @test length(seen) == ncells(mesh)

            @test_throws ArgumentError cell_index(mesh, 0, 1)
            @test_throws ArgumentError cell_index(mesh, Nx + 1, 1)
            @test_throws ArgumentError cell_index(mesh, 1, 0)
            @test_throws ArgumentError cell_index(mesh, 1, Nv + 1)
            @test_throws ArgumentError cell_indices(mesh, 0)
            @test_throws ArgumentError cell_indices(mesh, Nx * Nv + 1)
        end
    end

    @testset "product elements and coordinate maps" begin
        xm = Mesh1D([-2.0, -0.5, 1.25, 3.0])
        vm = Mesh1D([-1.0, 0.25, 2.5])
        mesh = ProductMesh1D1V(xm, vm)
        @test mesh isa ProductMesh1D1V{Float64}
        @test xmesh(mesh) === xm || vertices(xmesh(mesh)) == vertices(xm)
        @test vertices(vmesh(mesh)) == vertices(vm)

        for ev in 1:ncells(vm), ex in 1:ncells(xm)
            e = cell_index(mesh, ex, ev)
            el = phase_element(mesh, e)
            xel = element(xm, ex)
            vel = element(vm, ev)
            @test el.x.a == xel.a
            @test el.x.b == xel.b
            @test el.v.a == vel.a
            @test el.v.b == vel.b
            @test jacobian_x(el) ≈ (xel.b - xel.a) / 2
            @test jacobian_v(el) ≈ (vel.b - vel.a) / 2
            @test element_length_x(el) ≈ xel.b - xel.a
            @test element_length_v(el) ≈ vel.b - vel.a
            @test element_volume(el) ≈ (xel.b - xel.a) * (vel.b - vel.a)
            @test element_volume(el) ≈ 4 * jacobian_x(el) * jacobian_v(el)

            for (ξ, η) in ((-1.0, -1.0), (-0.3, 0.7), (1.0, 1.0))
                xq, vq = product_reference_to_physical(el, ξ, η)
                @test xq ≈ reference_to_physical(xel, ξ)
                @test vq ≈ reference_to_physical(vel, η)
                ξr, ηr = product_physical_to_reference(el, xq, vq)
                @test ξr ≈ ξ atol=1e-13
                @test ηr ≈ η atol=1e-13
            end
        end

        promoted = ProductMesh1D1V(Mesh1D([0, 1, 3]), Mesh1D([0.0, 2.0]))
        @test promoted isa ProductMesh1D1V{Float64}
        p = ProductElement(LineElement(0.0, 2.0), LineElement(-1.0, 3.0))
        @test p isa ProductElement{Float64}
        @test jacobian_x(p) ≈ 1.0
        @test jacobian_v(p) ≈ 2.0
        @test element_volume(p) ≈ 8.0
        @test_throws ArgumentError phase_element(mesh, 0)
        @test_throws ArgumentError phase_element(mesh, ncells(mesh) + 1)
        @test_throws BoundsError phase_element(mesh, 0, 1)
    end

    @testset "product boundary conditions and face validation" begin
        bc = ProductBoundaryConditions(xperiodic=true, vperiodic=false)
        @test isperiodic(bc.x)
        @test !isperiodic(bc.v)
        @test axis_periodic(bc, :x)
        @test !axis_periodic(bc, :v)
        @test_throws ArgumentError axis_periodic(bc, :z)

        @test_throws ArgumentError PhaseInteriorFace(:z, 1, 2)
        @test_throws ArgumentError PhaseInteriorFace(:x, 1, 3)
        @test_throws ArgumentError PhaseInteriorFace(:x, 2, 1)
        @test_throws ArgumentError PhaseInteriorFace(:x, 0, 1)
        @test_throws ArgumentError PhaseInteriorFace(:v, 3, 2)
        @test_throws ArgumentError PhasePeriodicFace(:z, 2, 1)
        @test_throws ArgumentError PhasePeriodicFace(:x, 1, 2)
        @test_throws ArgumentError PhasePeriodicFace(:x, 0, 1)
        @test_throws ArgumentError PhaseBoundaryFace(:z, 1, :low)
        @test_throws ArgumentError PhaseBoundaryFace(:x, 0, :low)
        @test_throws ArgumentError PhaseBoundaryFace(:x, 1, :left)
        @test axis(PhaseInteriorFace(:x, 1, 2)) === :x
        @test axis(PhasePeriodicFace(:v, 2, 1)) === :v
        @test axis(PhaseBoundaryFace(:v, 1, :high)) === :v
    end

    @testset "periodic connectivity counts, ordering, and wraps" begin
        Nx, Nv = 3, 2
        mesh = uniform_product_mesh(-1.0, 1.0, Nx, -2.0, 2.0, Nv)
        bc = ProductBoundaryConditions(xperiodic=true, vperiodic=true)
        conn = build_connectivity(mesh, bc)

        @test length(conn.xinterior) == (Nx - 1) * Nv
        @test length(conn.xperiodic) == Nv
        @test isempty(conn.xboundary)
        @test length(conn.vinterior) == (Nv - 1) * Nx
        @test length(conn.vperiodic) == Nx
        @test isempty(conn.vboundary)
        @test nfaces(conn) == 2 * Nx * Nv

        # x-interior: e_v outer, e_x inner.
        expected_xint = Tuple{Int,Int}[]
        for ev in 1:Nv, ex in 1:(Nx - 1)
            push!(expected_xint, (cell_index(mesh, ex, ev), cell_index(mesh, ex + 1, ev)))
        end
        @test [(f.minus, f.plus) for f in conn.xinterior] == expected_xint
        @test all(f -> f.axis === :x, conn.xinterior)

        # x-periodic wraps Nx -> 1 in each v row.
        expected_xper = [(cell_index(mesh, Nx, ev), cell_index(mesh, 1, ev)) for ev in 1:Nv]
        @test [(f.minus, f.plus) for f in conn.xperiodic] == expected_xper
        @test all(f -> f.axis === :x, conn.xperiodic)

        # v-interior: e_x outer, e_v inner.
        expected_vint = Tuple{Int,Int}[]
        for ex in 1:Nx, ev in 1:(Nv - 1)
            push!(expected_vint, (cell_index(mesh, ex, ev), cell_index(mesh, ex, ev + 1)))
        end
        @test [(f.minus, f.plus) for f in conn.vinterior] == expected_vint
        @test all(f -> f.axis === :v, conn.vinterior)

        expected_vper = [(cell_index(mesh, ex, Nv), cell_index(mesh, ex, 1)) for ex in 1:Nx]
        @test [(f.minus, f.plus) for f in conn.vperiodic] == expected_vper
        @test all(f -> f.axis === :v, conn.vperiodic)

        @test length(xfaces(conn)) == length(conn.xinterior) + length(conn.xperiodic) +
                                     length(conn.xboundary)
        @test length(vfaces(conn)) == length(conn.vinterior) + length(conn.vperiodic) +
                                     length(conn.vboundary)
        @test length(interior_faces(conn)) == length(conn.xinterior) + length(conn.vinterior)
        @test length(periodic_faces(conn)) == length(conn.xperiodic) + length(conn.vperiodic)
        @test isempty(boundary_faces(conn))
        @test all(f -> f.axis === :x, xfaces(conn))
        @test all(f -> f.axis === :v, vfaces(conn))
    end

    @testset "nonperiodic, mixed, and single-cell connectivity" begin
        Nx, Nv = 3, 2
        mesh = uniform_product_mesh(0.0, 3.0, Nx, 0.0, 2.0, Nv)

        conn = build_connectivity(mesh, ProductBoundaryConditions())
        @test length(conn.xinterior) == (Nx - 1) * Nv
        @test isempty(conn.xperiodic)
        @test length(conn.xboundary) == 2 * Nv
        @test length(conn.vinterior) == (Nv - 1) * Nx
        @test isempty(conn.vperiodic)
        @test length(conn.vboundary) == 2 * Nx
        @test nfaces(conn) == 2 * Nx * Nv + Nx + Nv

        expected_xb = PhaseBoundaryFace[]
        for ev in 1:Nv
            push!(expected_xb, PhaseBoundaryFace(:x, cell_index(mesh, 1, ev), :low))
            push!(expected_xb, PhaseBoundaryFace(:x, cell_index(mesh, Nx, ev), :high))
        end
        @test [(f.axis, f.element, f.side) for f in conn.xboundary] ==
              [(f.axis, f.element, f.side) for f in expected_xb]
        expected_vb = PhaseBoundaryFace[]
        for ex in 1:Nx
            push!(expected_vb, PhaseBoundaryFace(:v, cell_index(mesh, ex, 1), :low))
            push!(expected_vb, PhaseBoundaryFace(:v, cell_index(mesh, ex, Nv), :high))
        end
        @test [(f.axis, f.element, f.side) for f in conn.vboundary] ==
              [(f.axis, f.element, f.side) for f in expected_vb]

        mixed = build_connectivity(mesh, ProductBoundaryConditions(xperiodic=true, vperiodic=false))
        @test isempty(mixed.xboundary)
        @test length(mixed.xperiodic) == Nv
        @test length(mixed.vboundary) == 2 * Nx
        @test isempty(mixed.vperiodic)

        # Single-cell periodic axes allow coincident wrap faces.
        one = uniform_product_mesh(0.0, 1.0, 1, 0.0, 1.0, 1)
        conn1 = build_connectivity(one, ProductBoundaryConditions(xperiodic=true, vperiodic=true))
        @test isempty(conn1.xinterior)
        @test isempty(conn1.vinterior)
        @test isempty(conn1.xboundary)
        @test isempty(conn1.vboundary)
        @test length(conn1.xperiodic) == 1
        @test length(conn1.vperiodic) == 1
        @test conn1.xperiodic[1].minus == conn1.xperiodic[1].plus == 1
        @test conn1.vperiodic[1].minus == conn1.vperiodic[1].plus == 1

        conn1b = build_connectivity(one, ProductBoundaryConditions())
        @test length(conn1b.xboundary) == 2
        @test length(conn1b.vboundary) == 2
        @test all(f -> f.element == 1, conn1b.xboundary)
        @test all(f -> f.element == 1, conn1b.vboundary)
        @test Set(f.side for f in conn1b.xboundary) == Set((:low, :high))
        @test Set(f.side for f in conn1b.vboundary) == Set((:low, :high))

        # Constructors reject faces placed in the wrong axis vector.
        @test_throws ArgumentError ProductConnectivity(
            [PhaseInteriorFace(:v, 1, 2)], PhasePeriodicFace[], PhaseBoundaryFace[],
            PhaseInteriorFace[], PhasePeriodicFace[], PhaseBoundaryFace[])
        @test_throws ArgumentError ProductConnectivity(
            PhaseInteriorFace[], PhasePeriodicFace[], PhaseBoundaryFace[],
            PhaseInteriorFace[], [PhasePeriodicFace(:x, 2, 1)], PhaseBoundaryFace[])
    end

    @testset "boundary closure coverage validation" begin
        bcxx = ProductBoundaryConditions(xperiodic=true, vperiodic=true)
        @test validate_closures(BoundaryClosureSet(), bcxx)
        periodic_closures = BoundaryClosureSet(
            (:dOmegaX, :low) => BoundaryClosure(:periodic, :dOmegaX, nothing),
            (:dOmegaX, :high) => BoundaryClosure(:periodic, :dOmegaX, nothing),
            (:dOmegaV, :low) => BoundaryClosure(:periodic, :dOmegaV, nothing),
            (:dOmegaV, :high) => BoundaryClosure(:periodic, :dOmegaV, nothing))
        @test validate_closures(periodic_closures, bcxx)
        @test_throws ArgumentError validate_closures(
            BoundaryClosureSet((:dOmegaX, :low) =>
                BoundaryClosure(:outflow, :dOmegaX, nothing)), bcxx)

        bcnp = ProductBoundaryConditions()
        inflow = (x, v, t) -> 1.0
        closures = BoundaryClosureSet(
            (:dOmegaX, :low) => BoundaryClosure(:inflow, :dOmegaX, inflow),
            (:dOmegaX, :high) => BoundaryClosure(:outflow, :dOmegaX, nothing),
            (:dOmegaV, :low) => BoundaryClosure(:inflow, :dOmegaV, inflow),
            (:dOmegaV, :high) => BoundaryClosure(:outflow, :dOmegaV, nothing))
        @test validate_closures(closures, bcnp)
        @test_throws ArgumentError validate_closures(
            BoundaryClosureSet(
                (:dOmegaX, :low) => BoundaryClosure(:inflow, :dOmegaX, inflow),
                (:dOmegaX, :high) => BoundaryClosure(:outflow, :dOmegaX, nothing),
                (:dOmegaV, :low) => BoundaryClosure(:inflow, :dOmegaV, inflow)),
            bcnp)
        @test_throws ArgumentError validate_closures(
            BoundaryClosureSet(
                (:dOmegaX, :low) => BoundaryClosure(:periodic, :dOmegaX, nothing),
                (:dOmegaX, :high) => BoundaryClosure(:periodic, :dOmegaX, nothing),
                (:dOmegaV, :low) => BoundaryClosure(:inflow, :dOmegaV, inflow),
                (:dOmegaV, :high) => BoundaryClosure(:outflow, :dOmegaV, nothing)),
            bcnp)

        mixed = ProductBoundaryConditions(xperiodic=true, vperiodic=false)
        @test validate_closures(BoundaryClosureSet(
            (:dOmegaV, :low) => BoundaryClosure(:inflow, :dOmegaV, inflow),
            (:dOmegaV, :high) => BoundaryClosure(:outflow, :dOmegaV, nothing)), mixed)
        @test_throws ArgumentError validate_closures(BoundaryClosureSet(), mixed)
    end
end
