# Hall-Effect Thruster Operation

**Navigation:** [Home](../../Home.md) | [Site Map](../../Site-Map.md) | [Thruster Design](../../02-Technical-Subgroups/Thruster-Design/Overview.md) | [Thruster Experimental](../../02-Technical-Subgroups/Thruster-Experimental/Overview.md) | [Reactor Design](../../02-Technical-Subgroups/Reactor-Design/Overview.md) | [Reactor Experimental](../../02-Technical-Subgroups/Reactor-Experimental/Overview.md) | [Power Processing](../../02-Technical-Subgroups/Power-Processing/Overview.md) | [Integration](../../02-Technical-Subgroups/Integration/Integration-Index.md) | [Projects](../../03-Projects/Project-Directory.md) | [Reference](../README.md)

**Status:** Draft  
**Subgroup:** Cross-cutting (primary: Thruster Design, Thruster Experimental, Power Processing)  
**Author:** TBD  
**Created:** 2026-12-16  
**Last reviewed:** 2026-12-16  
**Reviewers:** TBD

## Overview

A Hall-effect thruster (HET) is an electric propulsion device that accelerates ions using an axial electric field while using a radial magnetic field to impede electron motion. Neutral propellant (commonly xenon in flight systems; other propellants may be studied) is ionized in a discharge channel and accelerated downstream to produce thrust. This article provides a high-level, technically grounded reference for design and experimental documentation.

## Physical Principles

In a typical HET:
1. **Propellant injection:** Neutral gas is injected into an annular (or cylindrical) discharge channel.
2. **Electron source:** A cathode emits electrons; some neutralize the ion beam downstream, others enter the channel.
3. **Crossed-field configuration:** An applied radial magnetic field $B_r$ and axial electric field $E_z$ create an azimuthal $\mathbf{E}\times\mathbf{B}$ electron drift.
4. **Ionization:** Trapped/drifting electrons collide with neutrals, creating ions.
5. **Acceleration:** Ions, being much heavier and weakly magnetized under typical conditions, are accelerated primarily by the axial electric field.
6. **Neutralization:** The cathode supplies electrons to neutralize the exiting ion beam to prevent spacecraft charging.

## Mathematical Formulation

### $\mathbf{E}\times\mathbf{B}$ Drift (guiding-center)

$$
\mathbf{v}_{E\times B} = \frac{\mathbf{E} \times \mathbf{B}}{B^2}
$$

Where:
- $\mathbf{v}_{E\times B}$ = drift velocity (m/s)
- $\mathbf{E}$ = electric field (V/m)
- $\mathbf{B}$ = magnetic flux density (T)

### Cyclotron Frequency and Larmor Radius

$$
\omega_c = \frac{|q|B}{m}, \qquad r_L = \frac{m v_\perp}{|q|B}
$$

Where:
- $\omega_c$ = cyclotron frequency (rad/s)
- $q$ = particle charge (C)
- $m$ = particle mass (kg)
- $r_L$ = Larmor radius (m)
- $v_\perp$ = velocity component perpendicular to $B$ (m/s)

HET design typically aims for electrons to be magnetized ($r_{L,e}$ small relative to channel scale) while ions are not magnetized ($r_{L,i}$ large).

### Ideal Ion Exhaust Velocity (single-charge)

For an ion accelerated through potential difference $V_a$:

$$
v_i = \sqrt{\frac{2 q V_a}{m_i}}
$$

Where:
- $v_i$ = ion velocity (m/s)
- $V_a$ = accelerating potential (V)
- $m_i$ = ion mass (kg)

Real performance is reduced by beam divergence, multiply charged ions, incomplete ionization, and other losses.

### Basic Performance Metrics

$$
T \approx \dot{m}_i v_i, \qquad I_{sp} = \frac{T}{\dot{m} g_0}, \qquad P_{in}=V_d I_d + P_{other}
$$

Where:
- $\dot{m}_i$ = ion mass flow rate (kg/s)
- $\dot{m}$ = total propellant mass flow rate (kg/s)
- $V_d$, $I_d$ = discharge voltage (V) and discharge current (A)
- $P_{other}$ = auxiliary power (cathode, magnets, etc.) (W)

## Engineering Considerations

- **Magnetic circuit:** Field topology strongly affects confinement, ionization region, and wall losses.
- **Channel erosion/lifetime:** Ion bombardment of channel walls (and pole erosion in some designs) is a major life-limiting mechanism.
- **Thermal management:** Power losses heat magnets, structure, and discharge channel; thermal paths must be characterized.
- **Propellant and feed system:** Flow stability and purity affect discharge stability and performance.
- **Electrical interfaces:** PPU must supply stable discharge, magnet, heater/keeper, and ignition functions with appropriate protection.
- **Testing effects:** Vacuum facility background pressure and electrical grounding can influence plume and performance; report facility conditions.

## Applications

- Thruster Design: magnetic circuit, channel geometry, cathode integration, and performance modeling.
- Thruster Experimental: measurement of thrust, discharge I-V, plume properties, and erosion/wear indicators.
- Power Processing: defines electrical load characteristics and control/protection requirements.

## Related Articles

- [Electric Propulsion Fundamentals](electric-propulsion-fundamentals.md)
- [DC-DC Converters for Power Processing](../Power-Electronics/dc-dc-converters-for-power-processing.md)
- [Thruster Design Overview](../../02-Technical-Subgroups/Thruster-Design/Overview.md)
- [Thruster Experimental Overview](../../02-Technical-Subgroups/Thruster-Experimental/Overview.md)

## References

1. D. M. Goebel, I. Katz, and I. G. Mikellides, *Fundamentals of Electric Propulsion: Ion and Hall Thrusters*, 2nd ed., JPL/Wiley, 2023. https://descanso.jpl.nasa.gov/SciTechBook/series1/Goebel__cmprsd_opt.pdf
2. J.-P. Boeuf, "Tutorial: Physics and modeling of Hall thrusters," *Journal of Applied Physics*, 121, 011101, 2017. https://doi.org/10.1063/1.4972269
3. E. Y. Choueiri, "Fundamental difference between the two Hall thruster variants," *Physics of Plasmas*, 8(11), 2001. https://doi.org/10.1063/1.1409344
4. V. Kim, "Main Physical Features and Processes Determining the Performance of Stationary Plasma Thrusters," *Journal of Propulsion and Power*, 14(5), 1998. https://doi.org/10.2514/2.5335
