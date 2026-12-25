# DC-DC Converters for Power Processing

**Navigation:** [Home](../../Home.md) | [Site Map](../../Site-Map.md) | [Thruster Design](../../02-Technical-Subgroups/Thruster-Design/Overview.md) | [Thruster Experimental](../../02-Technical-Subgroups/Thruster-Experimental/Overview.md) | [Reactor Design](../../02-Technical-Subgroups/Reactor-Design/Overview.md) | [Reactor Experimental](../../02-Technical-Subgroups/Reactor-Experimental/Overview.md) | [Power Processing](../../02-Technical-Subgroups/Power-Processing/Overview.md) | [Integration](../../02-Technical-Subgroups/Integration/Integration-Index.md) | [Projects](../../03-Projects/Project-Directory.md) | [Reference](../README.md)

**Status:** Draft  
**Subgroup:** Cross-cutting (primary: Power Processing; relevant to Thruster Design/Experimental)  
**Author:** TBD  
**Created:** 2026-12-16  
**Last reviewed:** 2026-12-16  
**Reviewers:** TBD

## Overview

DC-DC converters transform one DC voltage/current level to another. In electric propulsion systems, power processing units (PPUs) use DC-DC (and related power electronic) stages to condition spacecraft/source power into the regulated voltages and currents required by thruster loads (e.g., discharge, keeper, heaters, magnets) while managing efficiency, mass, and thermal limits.

## Physical Principles

Switch-mode DC-DC converters store and transfer energy through inductors and capacitors using controlled semiconductor switching. By varying duty cycle, switching frequency, and topology, the converter regulates output despite input/load changes. Isolation (e.g., transformer-based topologies) may be used for safety, grounding, or large conversion ratios.

## Mathematical Formulation

### Ideal Buck Converter (continuous conduction mode)

$$
V_{out} = D V_{in}
$$

### Ideal Boost Converter (continuous conduction mode)

$$
V_{out} = \frac{V_{in}}{1-D}
$$

Where:
- $V_{in}$ = input voltage (V)
- $V_{out}$ = output voltage (V)
- $D$ = switch duty cycle (0 < D < 1)

### Power and Efficiency

$$
P_{in} = V_{in} I_{in}, \qquad P_{out} = V_{out} I_{out}, \qquad \eta = \frac{P_{out}}{P_{in}}
$$

Where:
- $I_{in}, I_{out}$ = input/output current (A)
- $\eta$ = converter efficiency (dimensionless)

### Inductor Ripple (buck example)

$$
\Delta i_L = \frac{(V_{in}-V_{out})D}{L f_s}
$$

Where:
- $\Delta i_L$ = inductor ripple current (A peak-to-peak)
- $L$ = inductance (H)
- $f_s$ = switching frequency (Hz)

These ideal equations omit losses, parasitics, control dynamics, and discontinuous conduction.

## Engineering Considerations

- **Topology selection:** Buck/boost/buck-boost/flyback/forward/full-bridge/LLC etc. depend on conversion ratio, isolation, power level, and efficiency.
- **Device stresses:** Voltage/current ratings, switching losses, thermal limits, and safe operating area.
- **Control:** Stability, transient response, current limiting, startup, and fault protection.
- **EMI and layout:** Switching edges create EMI; layout, filtering, and grounding are critical.
- **Thermal design:** Losses ($P_{in}-P_{out}$) drive heatsinking/radiator requirements.
- **Thruster load behavior:** Plasma loads can be dynamic/noisy; interfaces must define regulation, ripple, impedance, and protection.

## Applications

- Power Processing: PPU architecture, converter design, component selection, control/testing.
- Thruster Design/Experimental: defines available electrical operating envelope and telemetry signals.
- Systems: power budget and thermal dissipation estimates.

## Related Articles

- [Electric Propulsion Fundamentals](../Propulsion-and-Plasma/electric-propulsion-fundamentals.md)
- [Hall-Effect Thruster Operation](../Propulsion-and-Plasma/hall-effect-thruster-operation.md)
- [Power Processing Overview](../../02-Technical-Subgroups/Power-Processing/Overview.md)

## References

1. N. Mohan, T. M. Undeland, and W. P. Robbins, *Power Electronics: Converters, Applications, and Design*, 3rd ed., Wiley, 2002.
2. R. W. Erickson and D. Maksimovic, *Fundamentals of Power Electronics*, 3rd ed., Springer, 2020.
3. Texas Instruments, "Power Topologies Handbook" / application notes: https://www.ti.com/power-management/overview.html
4. D. M. Goebel et al., *Fundamentals of Electric Propulsion*, 2nd ed., JPL/Wiley, 2023 (PPU/thruster interface context).
