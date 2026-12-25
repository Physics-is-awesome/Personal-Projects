# Verification, Validation, and Uncertainty

**Navigation:** [Home](../../Home.md) | [Site Map](../../Site-Map.md) | [Thruster Design](../../02-Technical-Subgroups/Thruster-Design/Overview.md) | [Thruster Experimental](../../02-Technical-Subgroups/Thruster-Experimental/Overview.md) | [Reactor Design](../../02-Technical-Subgroups/Reactor-Design/Overview.md) | [Reactor Experimental](../../02-Technical-Subgroups/Reactor-Experimental/Overview.md) | [Power Processing](../../02-Technical-Subgroups/Power-Processing/Overview.md) | [Integration](../../02-Technical-Subgroups/Integration/Integration-Index.md) | [Projects](../../03-Projects/Project-Directory.md) | [Reference](../README.md)

**Status:** Draft  
**Subgroup:** Cross-cutting (all subgroups)  
**Author:** TBD  
**Created:** 2026-12-16  
**Last reviewed:** 2026-12-16  
**Reviewers:** TBD

## Overview

Computational models and simulations are useful only when their credibility is understood. Verification, validation, and uncertainty quantification (VVUQ) provide a disciplined way to assess whether a model is implemented correctly, solved accurately enough, and appropriate for its intended use. This article defines key distinctions used in simulation workflows.

## Physical Principles / Core Concepts

- **Model:** A mathematical representation of a physical system (equations, boundary conditions, material properties, assumptions).
- **Simulation:** Numerical solution of the model.
- **Credibility:** Evidence that results are adequate for a specific decision/context (not universal "truth").

## Mathematical Formulation

### Error and Uncertainty (basic)

$$
E = S - T
$$

Where:
- $E$ = error (difference)
- $S$ = simulation result
- $T$ = true/reference value (often unknown in practice)

Uncertainty is commonly represented as an interval or distribution rather than a single signed error when the true value is unknown.

### Discretization Error (illustrative)

For a numerical method of order $p$ with characteristic mesh/time step $h$ (asymptotic regime):

$$
E_h \approx C h^p
$$

Where:
- $E_h$ = discretization error
- $C$ = problem/method-dependent constant
- $p$ = observed/expected order of accuracy

Use grid/time-step refinement studies to assess this; do not assume nominal order without evidence.

## Engineering Considerations

### Verification

- **Code verification:** "Are the equations implemented correctly?" (unit tests, manufactured solutions, benchmarks).
- **Solution verification:** "Is the numerical solution accurate enough for this case?" (mesh/time-step convergence, residuals, conservation checks).

### Validation

- **Validation:** "Are we solving the right equations?" Compare model predictions to experimental/observational data over the intended domain.
- Requires quantified experimental uncertainty and defined validation metrics.
- Validation is context-specific; a model validated for one regime may be invalid in another.

### Uncertainty Quantification (UQ)

- Identify input uncertainties (material properties, boundary conditions, dimensions, measurements).
- Propagate uncertainties (sensitivity analysis, Monte Carlo, intervals, etc., as appropriate).
- Report uncertainty alongside results.

### Documentation Requirements

For every simulation record:
- Problem definition and intended use
- Equations/model form and assumptions
- Inputs, units, and sources
- Numerical method and discretization
- Verification evidence
- Validation evidence (or explicit statement that none exists)
- Uncertainty/sensitivity results
- Software version and reproducibility notes

## Applications

- Reactor Design: neutronics/thermal model credibility and assumptions.
- Thruster/Plasma modeling: plasma simulations with uncertain cross sections/boundary conditions.
- Power Processing: circuit/control simulation verification against analytic/bench results.
- Experimental analysis: uncertainty propagation for derived quantities.

## Related Articles

- [Simulation Workflow](../../01-Organization/Workflows/Simulation-Workflow.md)
- [Experimental Workflow](../../01-Organization/Workflows/Experimental-Workflow.md)
- [Nuclear Reactor Fundamentals](../Nuclear-Engineering/nuclear-reactor-fundamentals.md)

## References

1. W. L. Oberkampf and C. J. Roy, *Verification and Validation in Scientific Computing*. Cambridge University Press, 2010.
2. ASME, *V&V 20: Standard for Verification and Validation in Computational Fluid Dynamics and Heat Transfer*, ASME.
3. AIAA, *Guide for the Verification and Validation of Computational Fluid Dynamics Simulations* (AIAA G-077).
4. P. J. Roache, *Verification and Validation in Computational Science and Engineering*. Hermosa Publishers, 1998.
