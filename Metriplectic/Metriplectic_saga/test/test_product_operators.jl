@testset "1D1V product DG space and operators" begin
    xm = Mesh1D([-1.0, -0.2, 0.7, 2.0])
    vm = Mesh1D([-2.0, -0.3, 0.8, 1.5])
    mesh = ProductMesh1D1V(xm, vm)
    px, pv = 3, 2
    nqx, nqv = px + 2, pv + 2
    space = ProductDGSpace(px, pv, nqx, nqv, mesh)
    Np = ndofs_per_cell(space)
    Ne = ncells(space)
    N = ndofs_total(space)

    @testset "space, field, and global DOF layout" begin
        @test space isa ProductDGSpace{Float64}
        @test basis(space) === space.basis
        @test quadrature(space) === space.quadrature
        @test MetriplecticDG.mesh(space) === mesh
        @test cell_degrees(space) == (px, pv)
        @test degrees(space.basis) == (px, pv)
        @test Np == (px + 1) * (pv + 1)
        @test Ne == ncells_x(mesh) * ncells_v(mesh)
        @test N == Np * Ne
        @test cell_index(space, 2, 3) == cell_index(mesh, 2, 3)
        @test cell_index(space, cell_index(mesh, 2, 3)) == (2, 3)
        @test phase_element(space, 2, 1).x.a == element(xm, 2).a
        @test phase_element(space, 1).v.b == element(vm, 1).b

        field = ProductDGField(space)
        @test size(coefficients(field)) == (Np, Ne)
        @test all(iszero, coefficients(field))
        @test zero_field(space) isa ProductDGField{Float64}
        @test_throws ArgumentError ProductDGField(zeros(Np, Ne + 1), space.basis, space.mesh)
        @test_throws ArgumentError ProductDGField(zeros(Np + 1, Ne), space.basis, space.mesh)

        c = collect(1.0:Np)
        set_cell_coeffs!(field, 2, c)
        @test cell_coeffs_copy(field, 2) == c
        viewc = cell_coeffs(field, 2)
        viewc[1] = 99.0
        @test coefficients(field)[1, 2] == 99.0
        @test_throws ArgumentError cell_coeffs(field, 0)
        @test_throws ArgumentError cell_coeffs(field, Ne + 1)
        @test_throws ArgumentError set_cell_coeffs!(field, 1, zeros(Np - 1))

        for e in 1:Ne
            @test collect(global_dof_range(space, e)) ==
                  collect(((e - 1) * Np + 1):(e * Np))
            for m in 1:Np
                @test global_dof(space, e, m) == (e - 1) * Np + m
            end
        end
        @test_throws ArgumentError global_dof(space, 0, 1)
        @test_throws ArgumentError global_dof(space, Ne + 1, 1)
        @test_throws ArgumentError global_dof(space, 1, 0)
        @test_throws ArgumentError global_dof(space, 1, Np + 1)
        @test_throws ArgumentError global_dof_range(space, 0)
        @test_throws ArgumentError global_dof_range(space, Ne + 1)

        # Element-major storage: local tensor modes fastest, then x cells, then v cells.
        M = reshape(collect(1.0:(Np * Ne)), Np, Ne)
        f = ProductDGField(M, space.basis, space.mesh)
        u = to_global_vector(f)
        @test u == vec(M)
        @test u[global_dof(space, 2, 3)] == M[3, 2]
        f2 = from_global_vector(space, u)
        @test coefficients(f2) == M
        @test !(coefficients(f2) === M)
        @test_throws ArgumentError from_global_vector(space, zeros(N - 1))
    end

    @testset "local and global mass fast path" begin
        m1 = npolys(space.basis.basis1)
        m2 = npolys(space.basis.basis2)
        d = global_mass_diagonal(space)
        @test length(d) == N
        for e in 1:Ne
            ex, ev = cell_indices(mesh, e)
            hx = element_length(element(xm, ex))
            hv = element_length(element(vm, ev))
            el = phase_element(space, e)
            Jx = jacobian_x(el)
            Jv = jacobian_v(el)
            Mloc = element_mass_matrix(space, e)
            @test size(Mloc) == (Np, Np)
            @test isposdef(Symmetric(Matrix(Mloc)))
            @test Mloc ≈ Diagonal(diag(Mloc)) atol=1e-12
            dloc = tensor_mass_diagonal(space.basis, Jx, Jv)
            @test diag(Mloc) ≈ dloc atol=1e-13
            for j in 0:(m2 - 1), i in 0:(m1 - 1)
                m = j * m1 + i + 1
                @test dloc[m] ≈ hx * hv / ((2i + 1) * (2j + 1)) atol=1e-13
                @test d[global_dof(space, e, m)] ≈ dloc[m] atol=1e-13
            end
        end

        M = assemble_global_mass(space)
        @test issparse(M)
        @test size(M) == (N, N)
        @test nnz(M) == N
        @test Matrix(M) ≈ Diagonal(d)
        Mq = assemble_global_mass_quadrature(space)
        @test issparse(Mq)
        @test norm(Matrix(Mq) - Matrix(M)) < 1e-11
        @test Matrix(Mq) ≈ Diagonal(d) atol=1e-12

        x = sin.(1:N) .+ 0.3 .* cos.(2 .* (1:N))
        y = global_mass_apply(space, x)
        @test y ≈ M * x atol=1e-12
        @test y ≈ d .* x atol=1e-15
        y2 = zeros(N)
        @test global_mass_apply!(y2, space, x) === y2
        @test y2 ≈ y atol=1e-15

        ylocal = similar(x)
        for e in 1:Ne
            idx = global_dof_range(space, e)
            ylocal[idx] = element_mass_matrix(space, e) * x[idx]
        end
        @test y ≈ ylocal atol=1e-12

        b = cos.(1:N) .+ 0.7
        xsol = global_mass_solve(space, b)
        @test M * xsol ≈ b atol=1e-12
        @test xsol ≈ b ./ d atol=1e-15
        xlocal = similar(b)
        for e in 1:Ne
            idx = global_dof_range(space, e)
            Mloc = element_mass_matrix(space, e)
            xlocal[idx] = cholesky(Symmetric(Matrix(Mloc))) \ b[idx]
        end
        @test xsol ≈ xlocal atol=1e-11
        x3 = similar(b)
        @test global_mass_solve!(x3, space, b) === x3
        @test x3 ≈ xsol atol=1e-15
        @test_throws DimensionMismatch global_mass_apply(space, zeros(N - 1))
        @test_throws DimensionMismatch global_mass_apply!(zeros(N + 1), space, x)
        @test_throws DimensionMismatch global_mass_solve(space, zeros(N - 1))
        @test_throws DimensionMismatch global_mass_solve!(zeros(N + 1), space, b)
    end

    @testset "projection, evaluation, and separable projection" begin
        @test_throws ArgumentError project_l2!(zeros(Np), (x, v) -> 1.0,
            space.basis, space.quadrature, phase_element(space, 1); method=:unknown)

        # Fast diagonal projection agrees with dense mass solve.
        f = (x, v) -> exp(0.2x - 0.1v) + sin(x) * cos(v)
        for e in 1:Ne
            el = phase_element(space, e)
            cf = zeros(Np)
            cd = zeros(Np)
            project_l2!(cf, f, space.basis, space.quadrature, el; method=:fast)
            project_l2!(cd, f, space.basis, space.quadrature, el; method=:dense)
            @test cf ≈ cd atol=1e-11
        end

        # Tensor projection reproduces tensor polynomials on every cell.
        for a in 0:px, b in 0:pv
            fmon = (x, v) -> x^a * v^b
            field = project_field(fmon, space)
            for e in 1:Ne
                el = phase_element(space, e)
                for (ξ, η) in ((-0.37, 0.61), (0.2, -0.8))
                    xq, vq = product_reference_to_physical(el, ξ, η)
                    @test evaluate_physical_at(field, e, xq, vq) ≈ fmon(xq, vq) atol=1e-10
                    @test evaluate_at(field, e, el, xq, vq) ≈ fmon(xq, vq) atol=1e-10
                    @test evaluate_at(field, e, ξ, η) ≈ fmon(xq, vq) atol=1e-10
                end
            end
        end

        # Separable projection equals the tensor product of 1D projections.
        px2, pv2 = 2, 2
        sp2 = ProductDGSpace(px2, pv2, px2 + 3, pv2 + 3, mesh)
        b2 = sp2.basis
        r1 = gauss_legendre(px2 + 3)
        r2 = gauss_legendre(pv2 + 3)
        g = x -> exp(0.3x) + sin(x)
        hfun = v -> cos(0.5v) + 0.2 * v^2
        sep = project_field((x, v) -> g(x) * hfun(v), sp2)
        m1b = npolys(b2.basis1)
        for e in 1:ncells(sp2)
            ex, ev = cell_indices(mesh, e)
            cg = project_l2(g, b2.basis1, r1, element(xm, ex))
            ch = project_l2(hfun, b2.basis2, r2, element(vm, ev))
            expected = zeros(ndofs_per_cell(sp2))
            for j in 1:length(ch), i in 1:length(cg)
                expected[(j - 1) * m1b + i] = cg[i] * ch[j]
            end
            @test cell_coeffs_copy(sep, e) ≈ expected atol=1e-11
        end

        # Random basis vector has support only on its own element.
        randfield = ProductDGField(space)
        crand = sin.(1:Np) .+ 0.2
        set_cell_coeffs!(randfield, 2, crand)
        for e in 1:Ne
            e == 2 && continue
            el = phase_element(space, e)
            xmid, vmid = product_reference_to_physical(el, 0.1, -0.2)
            @test evaluate_physical_at(randfield, e, xmid, vmid) == 0.0
        end
    end

    @testset "Vandermonde, traces, and face weights" begin
        V = tensor_vandermonde(space.basis, space.quadrature)
        Dx = tensor_derivative_vandermonde_x(space.basis, space.quadrature)
        Dv = tensor_derivative_vandermonde_y(space.basis, space.quadrature)
        @test size(V) == (length(space.quadrature.weights), Np)
        @test size(Dx) == size(V)
        @test size(Dv) == size(V)

        c = sin.(1:Np) .+ 0.4 .* cos.(2 .* (1:Np))
        for q in eachindex(space.quadrature.weights)
            ξ, η = space.quadrature.points[q]
            @test evaluate_tensor(c, space.basis, ξ, η) ≈ dot(V[q, :], c) atol=1e-13
        end

        Txp, Txm = x_face_trace_matrices(space.basis, space.quadrature)
        Tvp, Tvm = v_face_trace_matrices(space.basis, space.quadrature)
        @test size(Txp) == (length(space.quadrature.nodes2), Np)
        @test size(Tvp) == (length(space.quadrature.nodes1), Np)
        @test x_face_trace_plus(space.basis, space.quadrature) == Txp
        @test x_face_trace_minus(space.basis, space.quadrature) == Txm
        @test v_face_trace_plus(space.basis, space.quadrature) == Tvp
        @test v_face_trace_minus(space.basis, space.quadrature) == Tvm

        cminus = cos.(1:Np) .+ 0.1
        cplus = sin.(1:Np) .- 0.3
        for q in eachindex(space.quadrature.nodes2)
            η = space.quadrature.nodes2[q]
            @test dot(Txp[q, :], cminus) ≈ evaluate_tensor(cminus, space.basis, 1.0, η) atol=1e-13
            @test dot(Txm[q, :], cplus) ≈ evaluate_tensor(cplus, space.basis, -1.0, η) atol=1e-13
        end
        for q in eachindex(space.quadrature.nodes1)
            ξ = space.quadrature.nodes1[q]
            @test dot(Tvp[q, :], cminus) ≈ evaluate_tensor(cminus, space.basis, ξ, 1.0) atol=1e-13
            @test dot(Tvm[q, :], cplus) ≈ evaluate_tensor(cplus, space.basis, ξ, -1.0) atol=1e-13
        end

        el = phase_element(space, 2)
        @test x_face_weights(space.quadrature, el) ≈
              jacobian_v(el) .* space.quadrature.weights2
        @test v_face_weights(space.quadrature, el) ≈
              jacobian_x(el) .* space.quadrature.weights1
        @test x_face_traces(cminus, cplus, space.basis, space.quadrature) ==
              (Txp * cminus, Txm * cplus)
        @test v_face_traces(cminus, cplus, space.basis, space.quadrature) ==
              (Tvp * cminus, Tvm * cplus)
    end

    @testset "volume gradient, face lifting, and discrete gradient" begin
        # Direct quadrature check of local volume gradient blocks.
        basis1 = space.basis.basis1
        basis2 = space.basis.basis2
        rule = space.quadrature
        el = phase_element(space, 2)
        for axis in (:x, :v)
            Gdirect = zeros(Np, Np)
            for q in eachindex(rule.weights)
                ξ, η = rule.points[q]
                b1 = evaluate(basis1, ξ)
                b2 = evaluate(basis2, η)
                d1 = evaluate_derivative(basis1, ξ)
                d2 = evaluate_derivative(basis2, η)
                for j in 1:npolys(basis2), i in 1:npolys(basis1)
                    col = (j - 1) * npolys(basis1) + i
                    testval = b1[i] * b2[j]
                    if axis === :x
                        derivval = d1[i] * b2[j]
                        weight = rule.weights[q] * jacobian_v(el)
                    else
                        derivval = b1[i] * d2[j]
                        weight = rule.weights[q] * jacobian_x(el)
                    end
                    for j2 in 1:npolys(basis2), i2 in 1:npolys(basis1)
                        row = (j2 - 1) * npolys(basis1) + i2
                        test2 = b1[i2] * b2[j2]
                        Gdirect[row, col] += weight * test2 * derivval
                    end
                end
            end
            @test local_volume_gradient_matrix(space, el, axis) ≈ Gdirect atol=1e-11
        end
        @test_throws ArgumentError reference_product_volume_gradient(space.basis, rule, :z)
        @test_throws ArgumentError local_volume_gradient_matrix(space, el, :z)
        @test_throws ArgumentError broken_gradient_matrix(space, :z)

        Gx = broken_gradient_matrix(space, :x)
        Gv = broken_gradient_matrix(space, :v)
        for e in 1:Ne
            elc = phase_element(space, e)
            idx = global_dof_range(space, e)
            @test Matrix(Gx[idx, idx]) ≈ local_volume_gradient_matrix(space, elc, :x) atol=1e-12
            @test Matrix(Gv[idx, idx]) ≈ local_volume_gradient_matrix(space, elc, :v) atol=1e-12
        end

        conn = build_connectivity(mesh, ProductBoundaryConditions(xperiodic=true, vperiodic=true))
        xf = vcat(conn.xinterior, conn.xperiodic)
        vf = vcat(conn.vinterior, conn.vperiodic)
        Rx = face_lifting_matrix(space, conn, :x)
        Rv = face_lifting_matrix(space, conn, :v)
        @test issparse(Rx)
        @test issparse(Rv)
        @test size(Rx) == (N, N)
        @test size(Rv) == (N, N)
        @test Matrix(face_lifting_matrix(space, conn)) ≈ Matrix(Rx) + Matrix(Rv) atol=1e-14

        Rsumx = spzeros(eltype(Rx), N, N)
        for face in xf
            Rf = face_lifting_matrix(space, face)
            Rsumx += Rf
            rows, cols, _ = findnz(Rf)
            allowed = vcat(collect(global_dof_range(space, face.minus)),
                           collect(global_dof_range(space, face.plus)))
            @test all(i -> i in allowed, rows)
            @test all(j -> j in allowed, cols)
            w = sin.(1:N) .+ 0.2
            @test lifting_matrix(space, face) * w ≈
                  global_mass_solve(space, Rf * w) atol=1e-11
        end
        @test Matrix(Rsumx) ≈ Matrix(Rx) atol=1e-14

        Rsumv = spzeros(eltype(Rv), N, N)
        for face in vf
            Rf = face_lifting_matrix(space, face)
            Rsumv += Rf
            rows, cols, _ = findnz(Rf)
            allowed = vcat(collect(global_dof_range(space, face.minus)),
                           collect(global_dof_range(space, face.plus)))
            @test all(i -> i in allowed, rows)
            @test all(j -> j in allowed, cols)
        end
        @test Matrix(Rsumv) ≈ Matrix(Rv) atol=1e-14

        w = cos.(1:N) .+ 0.5
        @test lifting_matrix(space, conn, :x) * w ≈
              global_mass_solve(space, Rx * w) atol=1e-11
        @test lifting_matrix(space, conn) * w ≈
              global_mass_solve(space, (Rx + Rv) * w) atol=1e-11
        Dxmat = dg_gradient_matrix(space, :x, conn)
        Dvmat = dg_gradient_matrix(space, :v, conn)
        @test issparse(Dxmat)
        @test issparse(Dvmat)
        @test Dxmat * w ≈ global_mass_solve(space, (Gx + Rx) * w) atol=1e-11
        @test Dvmat * w ≈ global_mass_solve(space, (Gv + Rv) * w) atol=1e-11
        @test_throws ArgumentError dg_gradient_matrix(space, :z, conn)

        # Continuous polynomials: directional derivatives are reproduced.
        conn_open = build_connectivity(mesh, ProductBoundaryConditions())
        Dxopen = dg_gradient_matrix(space, :x, conn_open)
        Dvopen = dg_gradient_matrix(space, :v, conn_open)
        for (f, dfx, dfv) in (
            ((x, v) -> 1.0, (x, v) -> 0.0, (x, v) -> 0.0),
            ((x, v) -> x, (x, v) -> 1.0, (x, v) -> 0.0),
            ((x, v) -> v, (x, v) -> 0.0, (x, v) -> 1.0),
            ((x, v) -> x^2 + 2x * v, (x, v) -> 2x + 2v, (x, v) -> 2x),
        )
            u = to_global_vector(project_field(f, space))
            ex = to_global_vector(project_field(dfx, space))
            ev = to_global_vector(project_field(dfv, space))
            @test Dxopen * u ≈ ex atol=1e-10
            @test Dvopen * u ≈ ev atol=1e-10
        end

        # Periodic constants lie in the kernel of both directional gradients.
        uconst = zeros(N)
        for e in 1:Ne
            uconst[global_dof(space, e, 1)] = 1.0
        end
        @test norm(Dxmat * uconst) < 1e-12
        @test norm(Dvmat * uconst) < 1e-12
        @test norm(Rx * uconst) < 1e-12
        @test norm(Rv * uconst) < 1e-12
    end
end
