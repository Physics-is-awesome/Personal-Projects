# Nuclear Reactor Fundamentals

**Navigation:** [Home](../../Home.md) | [Site Map](../../Site-Map.md) | [Thruster Design](../../02-Technical-Subgroups/Thruster-Design/Overview.md) | [Thruster Experimental](../../02-Technical-Subgroups/Thruster-Experimental/Overview.md) | [Reactor Design](../../02-Technical-Subgroups/Reactor-Design/Overview.md) | [Reactor Experimental](../../02-Technical-Subgroups/Reactor-Experimental/Overview.md) | [Power Processing](../../02-Technical-Subgroups/Power-Processing/Overview.md) | [Integration](../../02-Technical-Subgroups/Integration/Integration-Index.md) | [Projects](../../03-Projects/Project-Directory.md) | [Reference](../README.md)

**Status:** Draft  
**Subgroup:** Cross-cutting (primary: Reactor Design, Reactor Experimental)  
**Author:** TBD  
**Created:** 2026-12-16  
**Last reviewed:** 2026-12-16  
**Reviewers:** TBD

## Overview

A nuclear fission reactor sustains a controlled neutron chain reaction to produce heat. For nuclear rocketry concepts, reactor fundamentals inform how heat is generated, controlled, and transferred to a working fluid or power conversion system. This article covers baseline concepts needed for reactor design discussions; it is not a design or safety approval document.

## Physical Principles

- **Fission:** A heavy nucleus (e.g., U-235) absorbs a neutron and splits, releasing energy, fission products, and neutrons.
- **Chain reaction:** Neutrons from fission may induce further fissions. The balance between neutron production, absorption, and leakage determines reactor behavior.
- **Moderation/control:** Some reactor concepts use moderators to slow neutrons and control materials/geometry to regulate reactivity.
- **Heat removal:** Fission energy is deposited as heat in fuel/structures and must be removed by a coolant/heat-transfer system.

## Mathematical Formulation

### Effective Multiplication Factor

$$
k_{eff} = \frac{\text{neutrons in one generation}}{\text{neutrons in preceding generation}}
$$

- $k_{eff} < 1$: subcritical (chain reaction dies out)
- $k_{eff} = 1$: critical (steady chain reaction)
- $k_{eff} > 1$: supercritical (power increases)

### Reactivity

$$
\rho = \frac{k_{eff}-1}{k_{eff}}
$$

Where:
- $\rho$ = reactivity (dimensionless; often expressed in pcm or $)

### Six-Factor Formula (conceptual)

For thermal reactors, $k_{eff}$ is often decomposed as:

$$
k_{eff} = \eta f p \epsilon P_{FNL} P_{TNL}
$$

Where (typical definitions):
- $\eta$ = reproduction factor
- $f$ = thermal utilization factor
- $p$ = resonance escape probability
- $\epsilon$ = fast fission factor
- $P_{FNL}$ = fast non-leakage probability
- $P_{TNL}$ = thermal non-leakage probability

The exact form/utility depends on reactor type and analysis method.

### Power and Reaction Rate

$$
P = \int_V E_f \Sigma_f(\mathbf{r},E) \phi(\mathbf{r},E)\, dE\, dV
$$

Where:
- $P$ = thermal power (W)
- $E_f$ = energy released per fission (J; ~200 MeV per fission, approx.)
- $\Sigma_f$ = macroscopic fission cross section (1/m)
- $\phi$ = neutron flux (neutrons/m²·s)
- $\mathbf{r}, E, V$ = position, energy, volume

## Engineering Considerations

- **Reactivity control and safety margins:** Concepts must account for shutdown margin, feedback coefficients, and transient behavior (requires detailed analysis).
- **Heat transfer limits:** Fuel/cladding/material temperatures and thermal stresses constrain power density.
- **Materials under irradiation:** Radiation damage, activation, and property changes affect lifetime and design.
- **Shielding:** Neutron/gamma shielding is critical for crew/payload/electronics but adds mass.
- **Regulatory/compliance:** Any real reactor work is subject to strict institutional/regulatory controls; documentation must distinguish concept studies from approved activities.

## Applications

- Reactor Design: concept screening, neutronics/thermal coupling assumptions, trade studies.
- Reactor Experimental: planning/measuring subcritical or non-nuclear surrogate experiments (only when approved); interpreting neutron/thermal data.
- Cross-subgroup: interfaces to power conversion, thermal management, and shielding.

## Related Articles

- [Reactor Design Overview](../../02-Technical-Subgroups/Reactor-Design/Overview.md)
- [Reactor Experimental Overview](../../02-Technical-Subgroups/Reactor-Experimental/Overview.md)
- [Verification, Validation, and Uncertainty](../Computational-Engineering/verification-validation-and-uncertainty.md)

## References

1. J. J. Duderstadt and L. J. Hamilton, *Nuclear Reactor Analysis*. Wiley, 1976.
2. J. R. Lamarsh and A. J. Baratta, *Introduction to Nuclear Engineering*, 4th ed., Pearson, 2018.
3. K. S. Krane, *Introductory Nuclear Physics*, 3rd ed., Wiley, 1988.
4. U.S. DOE Nuclear Energy, "Nuclear 101" / technical fundamentals resources: https://www.energy.gov/ne
