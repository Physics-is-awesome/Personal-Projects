#!/usr/bin/env julia

using MetriplecticDG

function print_rows(title, rows, columns)
    println(title)
    for row in rows
        println("  ", join(("$name=$(getproperty(row, name))" for name in columns), "  "))
    end
end

function main()
    result = run_vlasov_1d2v_transport_oracle()
    println("MetriplecticDG periodic 1D2V free-streaming convergence")
    println("  equation: ∂t f + ∂x(v1 f) = 0; a1=a2=0")
    println("  edges: x, v1, and v2 are periodic for this transport oracle")
    println("  time integrator: private classical RK4 diagnostic only")
    println()
    print_rows("Spatial refinement (error vs. projected exact characteristic):",
               result.spatial,
               (:Nx, :Nv1, :Nv2, :px, :pv1, :pv2, :dt, :nsteps,
                :error, :observed_order, :mass_drift))
    println()
    print_rows("Temporal refinement (error vs. fine-step semidiscrete reference):",
               result.temporal,
               (:dt, :nsteps, :reference_dt, :reference_nsteps,
                :error, :observed_order))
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
