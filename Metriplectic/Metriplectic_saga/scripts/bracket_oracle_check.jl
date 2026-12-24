#!/usr/bin/env julia
#
# Bracket-first 1D1V MetriplecticDG verification check.
#
# Prints the full verification report and `violations: false/true`, and exits
# with status 1 if any numerical verdict is violated. Open verdicts (for
# example the unproved discrete Poisson Jacobi/Casimir identities) are printed
# explicitly and do not by themselves count as violations.
#
# Run from the package root:
#   julia --project=. scripts/bracket_oracle_check.jl

using MetriplecticDG

function main()
    Nx, Nv = 2, 2
    px, pv = 2, 2
    nqx, nqv = px + 2, pv + 2
    eps = 0.1
    kappa = 1.0
    mass = 1.0

    println("MetriplecticDG 1D1V bracket configuration")
    println("  mesh: uniform product mesh (Nx,Nv)=($Nx,$Nv), " *
            "x=[-$(pi),$(pi)], v=[-$(pi),$(pi)]")
    println("  space: degrees (px,pv)=($px,$pv), " *
            "Gauss-Legendre quadrature (nqx,nqv)=($nqx,$nqv)")
    println("  boundaries: periodic x and v")
    println("  entropy family: Boltzmann")
    println("  energy: kinetic, mass=$mass")
    println("  metric structure: physical Landau kernel on d=1 velocity dimension " *
            "(U_eps=0 identically), kappa=$kappa, eps=$eps for d=2 kernel checks")
    println("  RHS: du/dt = J(u) gradF + G(u) gradF, F=H-S")
    println()

    report = run_bracket_oracle(
        Nx=Nx, Nv=Nv, px=px, pv=pv, nqx=nqx, nqv=nqv,
        eps=eps, kappa=kappa, mass=mass,
    )

    show(stdout, MIME("text/plain"), report)
    println()
    violated = has_violation(report)
    println("violations: ", violated)
    return violated ? 1 : 0
end

exit(main())
