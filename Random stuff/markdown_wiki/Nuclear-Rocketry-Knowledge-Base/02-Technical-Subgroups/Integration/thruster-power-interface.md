# Thruster–Power Processing Interface

**Navigation:** [Home](../../Home.md) | [Site Map](../../Site-Map.md) | [Thruster Design](../Thruster-Design/Overview.md) | [Thruster Experimental](../Thruster-Experimental/Overview.md) | [Reactor Design](../Reactor-Design/Overview.md) | [Reactor Experimental](../Reactor-Experimental/Overview.md) | [Power Processing](../Power-Processing/Overview.md) | [Integration](Integration-Index.md) | [Projects](../../03-Projects/Project-Directory.md) | [Reference](../../04-Engineering-Reference/README.md)

**Status:** Draft  
**Subgroup:** Thruster Design, Power Processing (also Thruster Experimental)  
**Author:** TBD  
**Created:** 2026-12-16  
**Last reviewed:** 2026-12-16  
**Reviewers:** TBD

## Overview

This document defines the interface documentation needed between the thruster and power processing unit (PPU). It is a template/placeholder for a real interface control document (ICD). Do not fill with assumed values.

## Interface Scope

- Electrical supply outputs from PPU to thruster subsystems (discharge/anode, cathode heater/keeper, magnets, valves/aux as applicable).
- Telemetry/commands between PPU and control system.
- Grounding, shielding, and harness constraints.
- Startup/shutdown sequencing and fault protection.

## Required Interface Parameters (TBD)

| Parameter | Symbol | Value | Units | Owner | Notes |
|---|---|---:|---|---|---|
| Discharge voltage range | $V_d$ | TBD | V | Thruster Design |  |
| Discharge current range | $I_d$ | TBD | A | Thruster Design |  |
| Discharge power max | $P_d$ | TBD | W | Thruster Design |  |
| Output ripple limits |  | TBD | % / Vpp | Joint |  |
| Keeper/heater requirements |  | TBD | V/A/W | Thruster Design |  |
| Magnet supply requirements |  | TBD | V/A | Thruster Design |  |
| Startup sequence |  | TBD | - | Joint |  |
| Fault responses |  | TBD | - | Joint | Arc, open/short, overtemp |

## Governing References

- [Electric Propulsion Fundamentals](../../04-Engineering-Reference/Propulsion-and-Plasma/electric-propulsion-fundamentals.md)
- [Hall-Effect Thruster Operation](../../04-Engineering-Reference/Propulsion-and-Plasma/hall-effect-thruster-operation.md)
- [DC-DC Converters for Power Processing](../../04-Engineering-Reference/Power-Electronics/dc-dc-converters-for-power-processing.md)

## Open Gaps

- No confirmed thruster electrical requirements exist in this repo. *Input needed from Thruster Design.*
- No PPU architecture selected. *Input needed from Power Processing.*
- Grounding/isolation scheme undefined. *Joint decision required.*
