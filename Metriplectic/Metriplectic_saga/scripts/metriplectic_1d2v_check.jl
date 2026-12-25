#!/usr/bin/env julia
#
# Small spatial 1D2V metriplectic structure and trajectory check.
# The dense matrix checks and fixed-step RK4 run are diagnostic only.

using MetriplecticDG

function main()
    result = run_metriplectic_1d2v_oracle()
    model = result.model
    trajectory = result.trajectory
    space = model.space
    q = space.quadrature

    println("MetriplecticDG spatial 1D2V diagnostic")
    println("  DOFs=$(ndofs_total(space)), quadrature nodes=$(length(model.poisson.nodal.quadrature.weights))")
    println("  mesh cells (Nx,Nv1,Nv2)=($(ncells_x(space.mesh)),$(ncells_v1(space.mesh)),$(ncells_v2(space.mesh)))")
    println("  polynomial degrees=$(cell_degrees(space)), quadrature orders=($(length(q.nodes1)),$(length(q.nodes2)),$(length(q.nodes3)))")
    println("  entropy=$(entropy_family_name(model.entropy.family)), mass=$(model.energy.mass)")
    println("  Landau kernel dim=$(model.metric.kernel.dim), eps=$(model.metric.kernel.eps), kappa=$(model.metric.kappa)")
    println("  Poisson axes periodic; metric v1/v2 use a truncated finite box with boundary lifting omitted")
    println("  diagnostic RK4 horizon=$(trajectory.times[end]), actual dt=$(trajectory.delta_t)")
    println("  caveat: this small diagnostic is not a production solver or a fully discrete structure theorem")
    println()
    println("  step       time          mass       momentum1       momentum2        energy        entropy      free energy       min(f)")
    for i in eachindex(trajectory.times)
        inv = trajectory.invariants[i]
        println("  ", i - 1, "  ", trajectory.times[i], "  ", inv.mass,
                "  ", inv.momentum1, "  ", inv.momentum2, "  ", inv.energy,
                "  ", inv.entropy, "  ", inv.free_energy, "  ",
                trajectory.min_f[i])
    end
    println()
    for verdict in verdicts(result.report)
        measured = verdict.measured === nothing ? "n/a" : string(verdict.measured)
        tolerance = verdict.tolerance === nothing ? "n/a" : string(verdict.tolerance)
        println("  [", verdict.status, "] ", verdict.claim,
                " (measured=", measured, ", tolerance=", tolerance, ")")
    end
    violated = has_violation(result.report)
    println("\nviolations: ", violated)
    return violated ? 1 : 0
end

exit(main())
