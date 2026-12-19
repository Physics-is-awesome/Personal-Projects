#!/usr/bin/env julia
#
# Phase I example: local L2 projection onto a Legendre DG basis.
#
# Run from the package root:
#   julia --project=. scripts/polynomial_projection.jl

using MetriplecticDG
using Printf

function l2_error(f, coeffs, basis, rule, elem)
    err2 = 0.0
    for (ξ, w) in zip(quadrature_nodes(rule), quadrature_weights(rule))
        x = reference_to_physical(elem, ξ)
        diff = f(x) - evaluate_polynomial(coeffs, basis, elem, x)
        err2 += w * jacobian(elem) * diff^2
    end
    return sqrt(max(err2, 0.0))
end

function main()
    # 1) Construct an element
    elem = LineElement(0.0, 2.0)

    # 2) Choose an analytical function
    f(x) = sin(pi * x) + 0.2 * cos(3x)

    println("MetriplecticDG Phase I: polynomial L2 projection demo")
    println("Element: [", elem.a, ", ", elem.b, "]")
    println("Function: f(x) = sin(pi*x) + 0.2*cos(3x)")
    println()

    # 3) Single projection example
    p_demo = 4
    basis = LegendreBasis(p_demo)
    rule = gauss_legendre(p_demo + 3) # quadrature order chosen for accuracy
    coeffs = project_l2(f, basis, rule, elem)

    println("Single projection (degree p = $p_demo):")
    println("  coefficients (P_0..P_$p_demo):")
    for i in 0:p_demo
        @printf("    c_%d = %+ .10f\n", i, coeffs[i + 1])
    end

    # 5) Reconstruct and sample
    sample_points = range(elem.a, elem.b; length=5)
    println("\n  sample reconstruction:")
    @printf("    %10s %14s %14s %14s\n", "x", "f(x)", "f_h(x)", "error")
    for x in sample_points
        fh = evaluate_polynomial(coeffs, basis, elem, x)
        @printf("    %10.4f %14.8f %14.8f %14.3e\n", x, f(x), fh, f(x) - fh)
    end

    err_demo = l2_error(f, coeffs, basis, gauss_legendre(20), elem)
    @printf("\n  L2 error (p=%d): %.6e\n", p_demo, err_demo)

    # 8) Convergence as polynomial degree increases
    println("\nConvergence study (increasing polynomial degree):")
    @printf("  %4s %16s\n", "p", "L2 error")
    err_rule = gauss_legendre(30)
    prev = NaN
    for p in 0:10
        bp = LegendreBasis(p)
        rp = gauss_legendre(p + 5)
        cp = project_l2(f, bp, rp, elem)
        err = l2_error(f, cp, bp, err_rule, elem)
        ratio = isnan(prev) || err == 0 ? "" : @sprintf("  ratio=%.2e", err / prev)
        @printf("  %4d %16.6e%s\n", p, err, ratio)
        prev = err
    end

    return nothing
end

main()
