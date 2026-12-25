# Electric Propulsion Fundamentals

**Navigation:** [Home](../../Home.md) | [Site Map](../../Site-Map.md) | [Thruster Design](../../02-Technical-Subgroups/Thruster-Design/Overview.md) | [Thruster Experimental](../../02-Technical-Subgroups/Thruster-Experimental/Overview.md) | [Reactor Design](../../02-Technical-Subgroups/Reactor-Design/Overview.md) | [Reactor Experimental](../../02-Technical-Subgroups/Reactor-Experimental/Overview.md) | [Power Processing](../../02-Technical-Subgroups/Power-Processing/Overview.md) | [Integration](../../02-Technical-Subgroups/Integration/Integration-Index.md) | [Projects](../../03-Projects/Project-Directory.md) | [Reference](../README.md)

**Status:** Draft  
**Subgroup:** Cross-cutting (primary: Thruster Design, Thruster Experimental, Power Processing)  
**Author:** TBD  
**Created:** 2026-12-16  
**Last reviewed:** 2026-12-16  
**Reviewers:** TBD

## Overview

Electric propulsion (EP) uses electrical power to accelerate propellant to high exhaust velocity. Compared with chemical propulsion, EP typically provides much higher specific impulse but much lower thrust, making it suitable for missions where propellant efficiency dominates over short-duration thrust. This article summarizes core EP relationships used across thruster design, testing, and power-system sizing.

## Physical Principles

EP systems convert input electrical power into propellant kinetic power with some efficiency. A power source (e.g., solar, reactor, or other spacecraft bus) supplies the thruster/power-processing system; the thruster ionizes and/or accelerates propellant by electric and/or magnetic means depending on the device type.

Key trade-off: for a fixed electrical power, increasing exhaust velocity (higher $I_{sp}$) reduces available thrust.

## Mathematical Formulation

### Thrust

$$
T = \dot{m} v_e
$$

Where:
- $T$ = thrust (N)
- $\dot{m}$ = propellant mass flow rate (kg/s)
- $v_e$ = effective exhaust velocity (m/s)

### Specific Impulse

$$
I_{sp} = \frac{v_e}{g_0}
$$

Where:
- $I_{sp}$ = specific impulse (s)
- $g_0$ = standard gravity, 9.80665 m/s²

### Jet Power

The kinetic power in the exhaust (jet power) is:

$$
P_{jet} = \frac{1}{2}\dot{m}v_e^2 = \frac{T v_e}{2} = \frac{T I_{sp} g_0}{2}
$$

Where:
- $P_{jet}$ = jet power (W)

### Electrical-to-Jet Efficiency

$$
\eta = \frac{P_{jet}}{P_{in}}
$$

Where:
- $\eta$ = total thruster/system efficiency (dimensionless)
- $P_{in}$ = input electrical power (W)

Combining gives a useful sizing relation:

$$
T = \frac{2 \eta P_{in}}{I_{sp} g_0}
$$

This shows thrust is proportional to available power and efficiency, and inversely proportional to specific impulse.

### Rocket Equation (Mission Context)

$$
\Delta v = v_e \ln\left(\frac{m_0}{m_f}\right) = I_{sp} g_0 \ln\left(\frac{m_0}{m_f}\right)
$$

Where:
- $\Delta v$ = change in velocity (m/s)
- $m_0$ = initial mass (kg)
- $m_f$ = final mass (kg)

## Engineering Considerations

- **Power limit:** EP thrust is often constrained by available electrical power and thermal rejection.
- **System mass:** Higher $I_{sp}$ can reduce propellant mass but may increase power-system mass (reactor/solar arrays, radiators, PPU).
- **Efficiency definition:** Be explicit about which efficiency is reported (thruster-only, PPU-inclusive, total system).
- **Propellant choice:** Affects ionization, storage, contamination, cost, and performance.
- **Lifetime/facility effects:** Ground-test results can be affected by facility backpressure and sputtering/erosion; distinguish test conditions from flight-relevant operation.

## Applications

- Thruster Design: uses these relations for preliminary sizing and performance targets.
- Power Processing: uses $P_{in}$, voltage/current, and efficiency assumptions for PPU requirements.
- Thruster Experimental: uses measured $T$, $\dot{m}$, voltage/current to compute $I_{sp}$ and efficiency.
- Mission/System analysis: uses $\Delta v$ and power-thrust trade studies.

## Related Articles

- [Hall-Effect Thruster Operation](hall-effect-thruster-operation.md)
- [DC-DC Converters for Power Processing](../Power-Electronics/dc-dc-converters-for-power-processing.md)
- [Orbital Mechanics Basics](../Aerospace-Engineering/orbital-mechanics-basics.md)
- [Thruster Design Overview](../../02-Technical-Subgroups/Thruster-Design/Overview.md)
- [Power Processing Overview](../../02-Technical-Subgroups/Power-Processing/Overview.md)

## References

1. D. M. Goebel, I. Katz, and I. G. Mikellides, *Fundamentals of Electric Propulsion: Ion and Hall Thrusters*, 2nd ed., JPL/Wiley, 2023. https://descanso.jpl.nasa.gov/SciTechBook/series1/Goebel__cmprsd_opt.pdf
2. R. G. Jahn, *Physics of Electric Propulsion*. Dover, 2006 (orig. McGraw-Hill, 1968).
3. E. Y. Choueiri, "A Critical History of Electric Propulsion: The First 50 Years (1906–1956)," *Journal of Propulsion and Power*, 20(2), 2004. https://doi.org/10.2514/1.9245
4. G. P. Sutton and O. Biblarz, *Rocket Propulsion Elements*, 9th ed., Wiley, 2016.
