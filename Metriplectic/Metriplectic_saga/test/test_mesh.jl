@testset "Mesh1D, connectivity, boundary conditions" begin
    @testset "uniform mesh construction" begin
        mesh = uniform_mesh(0.0, 1.0, 4)
        @test ncells(mesh) == 4
        @test nvertices(mesh) == 5
        @test vertices(mesh) ≈ [0.0, 0.25, 0.5, 0.75, 1.0]
        @test domain(mesh) == (0.0, 1.0)
        @test cell_centers(mesh) ≈ [0.125, 0.375, 0.625, 0.875]
        @test cell_widths(mesh) ≈ [0.25, 0.25, 0.25, 0.25]

        e2 = element(mesh, 2)
        @test e2 isa LineElement
        @test endpoints(e2) == (0.25, 0.5)
        @test jacobian(e2) ≈ 0.125

        els = elements(mesh)
        @test length(els) == 4
        @test endpoints(els[1]) == (0.0, 0.25)
        @test endpoints(els[end]) == (0.75, 1.0)
    end

    @testset "nonuniform mesh construction" begin
        mesh = Mesh1D([0.0, 0.1, 0.4, 1.0])
        @test ncells(mesh) == 3
        @test cell_widths(mesh) ≈ [0.1, 0.3, 0.6]
        @test domain(mesh) == (0.0, 1.0)
        @test endpoints(element(mesh, 3)) == (0.4, 1.0)
    end

    @testset "mesh validation" begin
        @test_throws ArgumentError Mesh1D([1.0])
        @test_throws ArgumentError Mesh1D([0.0, 0.0, 1.0])
        @test_throws ArgumentError Mesh1D([0.0, 1.0, 0.5])
        @test_throws ArgumentError Mesh1D([0.0, NaN])
        @test_throws ArgumentError uniform_mesh(0.0, 1.0, 0)
        @test_throws ArgumentError uniform_mesh(1.0, 0.0, 2)
        @test_throws BoundsError element(uniform_mesh(0.0, 1.0, 2), 3)
    end

    @testset "non-periodic connectivity" begin
        mesh = uniform_mesh(-1.0, 1.0, 3)
        conn = build_connectivity(mesh)
        @test length(interior_faces(conn)) == 2
        @test length(boundary_faces(conn)) == 2
        @test length(periodic_faces(conn)) == 0
        @test nfaces(conn) == 4

        @test interior_faces(conn)[1].left == 1
        @test interior_faces(conn)[1].right == 2
        @test interior_faces(conn)[2].left == 2
        @test interior_faces(conn)[2].right == 3

        @test boundary_faces(conn)[1] == BoundaryFace(1, :left)
        @test boundary_faces(conn)[2] == BoundaryFace(3, :right)
    end

    @testset "periodic connectivity" begin
        mesh = uniform_mesh(0.0, 2pi, 8)
        bc = BoundaryConditions(PeriodicBC(), PeriodicBC())
        conn = build_connectivity(mesh, bc)
        @test length(interior_faces(conn)) == 7
        @test length(boundary_faces(conn)) == 0
        @test length(periodic_faces(conn)) == 1
        @test periodic_faces(conn)[1].left == 8
        @test periodic_faces(conn)[1].right == 1
        @test nfaces(conn) == 8

        conn2 = build_connectivity(mesh; periodic=true)
        @test nfaces(conn2) == 8
        @test length(periodic_faces(conn2)) == 1
    end

    @testset "boundary condition validation" begin
        @test isperiodic(BoundaryConditions(PeriodicBC(), PeriodicBC()))
        @test !isperiodic(BoundaryConditions(OpenBC(), OpenBC()))
        @test !isperiodic(BoundaryConditions(DirichletBC(0.0), NeumannBC(0.0)))

        @test_throws ArgumentError BoundaryConditions(PeriodicBC(), OpenBC())
        @test_throws ArgumentError BoundaryConditions(OpenBC(), PeriodicBC())
        @test_throws ArgumentError BoundaryFace(1, :top)
        @test_throws ArgumentError InteriorFace(1, 1)
    end

    @testset "connectivity matches element geometry" begin
        mesh = Mesh1D([0.0, 0.2, 0.5, 1.0])
        conn = build_connectivity(mesh)
        for f in interior_faces(conn)
            left_el = element(mesh, f.left)
            right_el = element(mesh, f.right)
            # shared face coordinate
            @test endpoints(left_el)[2] ≈ endpoints(right_el)[1]
        end
        bfaces = boundary_faces(conn)
        @test endpoints(element(mesh, bfaces[1].element))[1] ≈ domain(mesh)[1]
        @test endpoints(element(mesh, bfaces[2].element))[2] ≈ domain(mesh)[2]
    end
end
