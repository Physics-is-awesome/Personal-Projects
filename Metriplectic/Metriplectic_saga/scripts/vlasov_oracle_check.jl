#!/usr/bin/env julia
#
# Periodic 1D1V Vlasov advection oracle check.
#
# Prints the full verification report and `violations: false/true`, and exits
# with status 1 if any numerical verdict is violated.
#
# Run from the package root:
#   julia --project=. scripts/vlasov_oracle_check.jl

using MetriplecticDG
using Printf

function main()
    # Primary semidiscrete diagnostic setup.
    Nx, Nv = 3, 3
    px, pv = 2, 2
    nqx, nqv = px + 2, pv + 2
    T = 0.2
    dt = 0.002
    a0 = 0.5

    # Spatial p-refinement setup.
    convergence_Nx, convergence_Nv = 2, 2
    convergence_degrees = ((1, 1), (3, 3), (5, 5))
    convergence_T = 0.1
    convergence_dt = 0.001

    # Temporal RK4 refinement setup.
    temporal_dts = (0.02, 0.01, 0.005)
    temporal_dt_ref = 0.001

    println("Vlasov 1D1V periodic oracle configuration")
    println("  mesh: uniform product mesh (Nx,Nv)=($Nx,$Nv), " *
            "x=[-$(pi),$(pi)], v=[-$(pi),$(pi)]")
    println("  convergence mesh: uniform product mesh (Nx,Nv)=($convergence_Nx,$convergence_Nv)")
    println("  degrees: primary (px,pv)=($px,$pv); " *
            "convergence degrees=$(convergence_degrees)")
    println("  quadrature: Gauss-Legendre (nqx,nqv)=($nqx,$nqv); " *
            "convergence nq=(p+2,p+2)")
    println("  dt: primary=$dt; convergence=$convergence_dt; " *
            "temporal dts=$temporal_dts (reference dt=$temporal_dt_ref)")
    println("  T: primary=$T; convergence=$convergence_T")
    println("  acceleration: a0=$a0 (free-streaming convergence uses a0=0)")
    println("  policies: primary Central and Upwind on both " *
            "(:hyperbolic,:Fx) and (:hyperbolic,:Fv); convergence Central")
    println()

    report = run_vlasov_oracle(
        Nx=Nx, Nv=Nv, px=px, pv=pv, nqx=nqx, nqv=nqv,
        T=T, dt=dt, a0=a0,
        convergence_Nx=convergence_Nx, convergence_Nv=convergence_Nv,
        convergence_degrees=convergence_degrees,
        convergence_T=convergence_T, convergence_dt=convergence_dt,
        temporal_dts=temporal_dts, temporal_dt_ref=temporal_dt_ref,
    )

    show(stdout, MIME("text/plain"), report)
    println()
    violated = has_violation(report)
    println("violations: ", violated)
    return violated ? 1 : 0
end

exit(main())
