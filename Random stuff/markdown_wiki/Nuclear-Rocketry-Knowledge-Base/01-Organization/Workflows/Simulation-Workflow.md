# Simulation Workflow

**Navigation:** [Home](../../Home.md) | [Site Map](../../Site-Map.md) | [Thruster Design](../../02-Technical-Subgroups/Thruster-Design/Overview.md) | [Thruster Experimental](../../02-Technical-Subgroups/Thruster-Experimental/Overview.md) | [Reactor Design](../../02-Technical-Subgroups/Reactor-Design/Overview.md) | [Reactor Experimental](../../02-Technical-Subgroups/Reactor-Experimental/Overview.md) | [Power Processing](../../02-Technical-Subgroups/Power-Processing/Overview.md) | [Integration](../../02-Technical-Subgroups/Integration/Integration-Index.md) | [Projects](../../03-Projects/Project-Directory.md) | [Reference](../../04-Engineering-Reference/README.md)

**Status:** Draft  
**Last reviewed:** 2026-12-16

## Purpose

Standardize computational/simulation work so results are reproducible and credible.

## Workflow Stages

| Stage | Objective | Required Artifacts | Exit Criteria |
|---|---|---|---|
| 1. Problem Definition | Define question and intended use | Objective, domain, success criteria, required outputs | Scope documented |
| 2. Mathematical Model | Define governing equations/assumptions | Model description, equations, BCs/ICs, properties | Assumptions explicit |
| 3. Numerical Method | Select discretization/solver | Method choice, mesh/time step, convergence criteria | Method justified |
| 4. Software Implementation | Implement/run model | Code/scripts, version, inputs, config | Reproducible run |
| 5. Verification | Confirm correct implementation/solution | Code verification tests; solution verification (convergence) | Verification evidence recorded |
| 6. Validation | Compare to reality (if data exists) | Validation dataset, metrics, uncertainty comparison | Agreement/limits documented |
| 7. Results | Present outputs for intended use | Plots/tables, sensitivities, limitations | Results traceable |
| 8. Documentation | Package for review/reuse | Report/page with all above + links | Reviewable record |

## Verification vs Validation (required distinction)

- **Code verification:** is the math implemented correctly? (unit tests, benchmarks, manufactured solutions)
- **Solution verification:** is the numerical error small enough? (grid/time refinement, residuals)
- **Validation:** does the model represent the real system for the intended use? (comparison to experiment/observation with uncertainty)

If no validation data exists, state "Not validated" and document the consequence.

## Required Documentation

- Use [Technical Reference Article](../../Templates/technical-reference-article.md) or a project-specific simulation report format.
- Include software versions, input files, and reproducibility notes (see [Software Documentation template](../../Templates/software-documentation.md)).
- Link to [Verification, Validation, and Uncertainty](../../04-Engineering-Reference/Computational-Engineering/verification-validation-and-uncertainty.md).
