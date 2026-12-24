#!/usr/bin/env julia
#
# Minimal working homogeneous 2V Landau metric-flow prototype.
#
# This prototype is deliberately small and self-contained so it can be extended:
#   * two-axis ProductDGSpace on a finite 2V velocity box v1 x v2
#   * isotropic kinetic energy H, Boltzmann entropy S, free energy F = H - S
#   * nodal Landau metric bracket G(u) = -1/2 M^{-1} D^T L_PSD(u) D M^{-1}
#   * pure metric bracket flow du/dt = G(u) gradF
#   * private fixed-step RK4 diagnostic driver (not production time integration)
#
# Run from the package root:
#   julia --project=. scripts/minimal_prototype.jl
#
# Exits with status 1 if any StructureReport verdict is :violated.

using MetriplecticDG
using LinearAlgebra: dot

function selected_steps(ntimes::Int)
    if ntimes <= 6
        return collect(1:ntimes)
    end
    marks = [1, ntimes]
    for f in (0.1, 0.25, 0.5, 0.75)
        push!(marks, max(1, min(ntimes, round(Int, 1 + f * (ntimes - 1)))))
    end
    return sort(unique(marks))
end

function main()
    model = HomogeneousLandau2VModel(
        Nv1=2, Nv2=2, px=2, pv=2, nq1=4, nq2=4,
        v1bounds=(-2.0, 2.0), v2bounds=(-2.0, 2.0),
        eps=0.1, kappa=1.0, mass=1.0,
        family=BoltzmannEntropy(),
    )
    space = model.space
    N = ndofs_total(space)
    u0 = to_global_vector(project_field(
        homogeneous_landau_2v_test_initial_data, space))

    T = 0.02
    dt_requested = 1.0e-4

    println("MetriplecticDG minimal working prototype: homogeneous 2V Landau metric flow")
    println("  state dofs N=$N, velocity nodes Nq=$(length(model.nodal.quadrature.weights))")
    println("  velocity box: v1=[-2,2], v2=[-2,2], mesh cells (Nv1,Nv2)=($(ncells_x(space.mesh)),$(ncells_v(space.mesh)))")
    println("  DG degrees (p1,p2)=(2,2), quadrature orders (nq1,nq2)=(4,4)")
    println("  entropy family: $(entropy_family_name(model.entropy.family)), mass=$(model.energy.mass)")
    println("  Landau kernel: dim=$(model.bracket.kernel.dim), eps=$(model.bracket.kernel.eps), kappa=$(model.bracket.kappa)")
    println("  metric discretization: nodal pair Landau bracket -> L_PSD -> coefficient bracket G(u) = -1/2 M^-1 D^T L_PSD D M^-1")
    println("  derived EoM (variation of discrete bracket): du/dt = G(u) gradF, F = H - S")
    println("  scope: pure metric collision block; no Maxwell/Vlasov x-advection yet")
    println("  time driver: fixed-step classical RK4 prototype, T=$T, requested dt=$dt_requested")
    println("  note: finite velocity box is truncated and nonperiodic; this is a prototype, not a production Landau operator")
    println()

    result = run_homogeneous_landau_2v_prototype(
        model, u0; T=T, dt=dt_requested,
        invariant_atol=1e-9, metric_atol=1e-9,
        entropy_atol=1e-12, evolution_atol=1e-12)
    trajectory = result.trajectory
    report = result.report

    println("Trajectory checkpoints (actual dt=$(trajectory.delta_t), steps=$(length(trajectory.times) - 1)):")
    println("  step    time        mass        momentum1       momentum2       energy       entropy        free_energy     min_f")
    for idx in selected_steps(length(trajectory.times))
        inv = trajectory.invariants[idx]
        println("  $(rpad(idx - 1, 6))  $(rpad(round(trajectory.times[idx]; digits=6), 10))  " *
                "$(rpad(round(inv.mass; digits=12), 11))  " *
                "$(rpad(round(inv.momentum1; digits=6), 15))  " *
                "$(rpad(round(inv.momentum2; digits=6), 15))  " *
                "$(rpad(round(inv.energy; digits=12), 12))  " *
                "$(rpad(round(inv.entropy; digits=10), 14))  " *
                "$(rpad(round(inv.free_energy; digits=10), 14))  " *
                "$(round(trajectory.min_f[idx]; digits=8))")
    end
    data = model.nodal.quadrature
    gS = functional_gradient(model.entropy, space, u0, data)
    gF = functional_gradient(model.free_energy, space, u0, data)
    rhs0 = homogeneous_landau_2v_rhs(model, u0)
    bracket_SF = homogeneous_landau_2v_bracket(model, u0, gS, gF)
    prod0 = dot(gS, rhs0)
    eom_identity_err = abs(prod0 - bracket_SF)
    deltaS = trajectory.invariants[end].entropy - trajectory.invariants[1].entropy
    println()
    println("Derived-EoM check: gradS' (du/dt) = $prod0, discrete bracket (S,F)_h = $bracket_SF, |difference| = $eom_identity_err")
    println("Initial entropy production gradS' du/dt = $prod0")
    println("Entropy change S_final - S_initial = $deltaS")
    println()

    show(stdout, MIME("text/plain"), report)
    println()
    violated = has_violation(report)
    println("violations: ", violated)
    return violated ? 1 : 0
end

exit(main())
