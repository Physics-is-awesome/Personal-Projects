# Orbital Mechanics Basics

**Navigation:** [Home](../../Home.md) | [Site Map](../../Site-Map.md) | [Thruster Design](../../02-Technical-Subgroups/Thruster-Design/Overview.md) | [Thruster Experimental](../../02-Technical-Subgroups/Thruster-Experimental/Overview.md) | [Reactor Design](../../02-Technical-Subgroups/Reactor-Design/Overview.md) | [Reactor Experimental](../../02-Technical-Subgroups/Reactor-Experimental/Overview.md) | [Power Processing](../../02-Technical-Subgroups/Power-Processing/Overview.md) | [Integration](../../02-Technical-Subgroups/Integration/Integration-Index.md) | [Projects](../../03-Projects/Project-Directory.md) | [Reference](../README.md)

**Status:** Draft  
**Subgroup:** Cross-cutting (mission/system context for all technical subgroups)  
**Author:** TBD  
**Created:** 2026-12-16  
**Last reviewed:** 2026-12-16  
**Reviewers:** TBD

## Overview

Orbital mechanics describes spacecraft motion under gravity. For nuclear/electric propulsion concepts, basic orbital relations connect propulsion performance (thrust, $I_{sp}$, $\Delta v$) to mission capability and transfer time. This article provides a minimal reference for system-level discussions.

## Physical Principles

For a two-body approximation (spacecraft and central body), motion is governed by Newtonian gravity. Many practical missions also require accounting for perturbations (oblateness, drag, third-body effects), but the two-body model is a useful first-order reference.

## Mathematical Formulation

### Gravitational Parameter

$$
\mu = G M
$$

Where:
- $\mu$ = standard gravitational parameter (m³/s²)
- $G$ = gravitational constant
- $M$ = central-body mass (kg)

### Circular Orbit Velocity

$$
v_c = \sqrt{\frac{\mu}{r}}
$$

Where:
- $v_c$ = circular orbital speed (m/s)
- $r$ = orbital radius from center of body (m)

### Vis-Viva Equation

$$
v = \sqrt{\mu\left(\frac{2}{r}-\frac{1}{a}\right)}
$$

Where:
- $v$ = spacecraft speed (m/s)
- $a$ = semi-major axis (m)

### Hohmann Transfer (coplanar circular orbits, impulsive approximation)

$$
\Delta v_1 = \sqrt{\frac{\mu}{r_1}}\left(\sqrt{\frac{2r_2}{r_1+r_2}}-1\right), \qquad
\Delta v_2 = \sqrt{\frac{\mu}{r_2}}\left(1-\sqrt{\frac{2r_1}{r_1+r_2}}\right)
$$

Where:
- $r_1, r_2$ = initial/final orbit radii (m)
- $\Delta v_1, \Delta v_2$ = transfer burns (m/s)

Note: Low-thrust EP transfers differ from impulsive Hohmann transfers; use this only as a first-order comparison.

## Engineering Considerations

- **Low-thrust vs impulsive:** EP missions often use continuous/spiral trajectories; $\Delta v$ estimates may still be useful but time-of-flight and steering matter.
- **Power availability:** EP thrust depends on power (see Electric Propulsion Fundamentals), linking mission design to power-system mass.
- **System budgets:** Mission analysis must couple $\Delta v$, propellant mass, power, thermal rejection, and dry mass.
- **Assumptions:** State central body, orbit regime, perturbations ignored, and impulsive/low-thrust model used.

## Applications

- System-level sizing for thruster and reactor/power concepts.
- Comparing propellant-mass benefits of higher $I_{sp}$ against power-system penalties.
- Context for mission-analysis tooling in `05-Software-and-Computational-Tools/Orbital-Mechanics/`.

## Related Articles

- [Electric Propulsion Fundamentals](../Propulsion-and-Plasma/electric-propulsion-fundamentals.md)
- [Project Directory](../../03-Projects/Project-Directory.md)

## References

1. H. D. Curtis, *Orbital Mechanics for Engineering Students*, 4th ed., Elsevier, 2020.
2. D. A. Vallado, *Fundamentals of Astrodynamics and Applications*, 5th ed., Microcosm Press, 2022.
3. B. Wie, *Space Vehicle Dynamics and Control*, 2nd ed., AIAA, 2008.
