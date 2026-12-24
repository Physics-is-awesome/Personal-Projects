#!/usr/bin/env julia
#
# Minimal working check for the global 1D DG assembly, lifting, and Verdict
# layers.
#
# Run from the package root:
#   julia --project=. scripts/dg_structure_check.jl

using MetriplecticDG
using SparseArrays: findnz
using Printf

function max_outside_support(L, allowed::AbstractVector{<:Integer}, N::Integer)
    mask = falses(N)
    mask[allowed] .= true
    rows, cols, vals = findnz(L)
    worst = 0.0
    for (i, j, v) in zip(rows, cols, vals)
        if !mask[i] || !mask[j]
            worst = max(worst, abs(v))
        end
    end
    return worst
end

function main()
    mesh = uniform_mesh(0.0, 1.0, 4)
    basis = LegendreBasis(3)
    rule = gauss_legendre(5)
    space = DGSpace(basis, rule, mesh)
    conn = build_connectivity(mesh)
    N = ndofs_total(space)
    assumptions = ("affine 1D mesh", "uniform 4-element mesh", "modal Legendre p=3",
                   "5-point Gauss-Legendre quadrature")

    report = StructureReport("MetriplecticDG 1D global assembly and lifting check")

    # 1. Fast diagonal mass application and solve agree with element blocks.
    x = sin.(1:N) .+ 0.25
    yfast = global_mass_apply(space, x)
    ylocal = similar(x)
    for e in 1:ncells(space)
        idx = global_dof_range(space, e)
        ylocal[idx] = element_mass_matrix(space, e) * x[idx]
    end
    add_verdict!(report, numerical_verdict(
        "O(N) diagonal global mass application matches local block assembly",
        maximum(abs, yfast - ylocal), 1e-12; assumptions=assumptions))

    b = cos.(1:N) .+ 0.5
    xfast = global_mass_solve(space, b)
    xlocal = similar(b)
    for e in 1:ncells(space)
        idx = global_dof_range(space, e)
        lm = local_mass_matrix(basis, rule, element(mesh, e))
        mass_matrix_solve!(view(xlocal, idx), lm, view(b, idx))
    end
    add_verdict!(report, numerical_verdict(
        "O(N) diagonal global mass solve matches local Cholesky solves",
        maximum(abs, xfast - xlocal), 1e-11; assumptions=assumptions))

    # 2. D_h acts as the exact derivative on continuous polynomials.
    Gvol = broken_gradient_matrix(space)
    Rface = face_lifting_matrix(space, conn)
    D_h = dg_gradient_matrix(space, conn)

    cases = ((x -> 1.0, x -> 0.0, "1"),
             (x -> x, x -> 1.0, "x"),
             (x -> x^2, x -> 2x, "x^2"),
             (x -> 3x^2 - x + 2, x -> 6x - 1, "3x^2 - x + 2"))
    for (f, df, label) in cases
        w = to_global_vector(project_field(f, space))
        expected = to_global_vector(project_field(df, space))
        err = maximum(abs, D_h * w - expected)
        add_verdict!(report, numerical_verdict(
            "D_h reproduces the exact derivative of $label", err, 1e-11;
            assumptions=assumptions))
    end

    wconst = to_global_vector(project_field(x -> 1.0, space))
    add_verdict!(report, numerical_verdict(
        "constant is in the kernel of D_h", maximum(abs, D_h * wconst), 1e-12;
        assumptions=assumptions))

    w = sin.(1:N) .+ 0.3
    solve_check = maximum(abs, D_h * w - global_mass_solve(space, Gvol * w + Rface * w))
    add_verdict!(report, numerical_verdict(
        "D_h equals M^{-1}(G^vol + R^face)", solve_check, 1e-12;
        assumptions=assumptions))

    # 3. Single-face lifting is supported only on the two adjacent elements.
    worst_support = 0.0
    for face in interior_faces(conn)
        Lf = lifting_matrix(space, face)
        allowed = vcat(collect(global_dof_range(space, face.left)),
                       collect(global_dof_range(space, face.right)))
        worst_support = max(worst_support, max_outside_support(Lf, allowed, N))
    end
    add_verdict!(report, numerical_verdict(
        "each single-face lifting is supported only on its adjacent elements",
        worst_support, 0.0; assumptions=assumptions))

    # 4. Periodic constant remains in the kernel.
    connp = build_connectivity(mesh; periodic=true)
    Dp = dg_gradient_matrix(space, connp)
    add_verdict!(report, numerical_verdict(
        "periodic constant is in the kernel of D_h",
        maximum(abs, Dp * wconst), 1e-12; assumptions=assumptions))

    show(stdout, MIME("text/plain"), report)
    println()
    println("violations: ", has_violation(report))
    return has_violation(report) ? 1 : 0
end

exit(main())
