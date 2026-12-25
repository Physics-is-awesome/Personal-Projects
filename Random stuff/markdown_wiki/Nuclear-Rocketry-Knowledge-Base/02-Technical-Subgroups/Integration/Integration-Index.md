# Cross-Subgroup Integration Index

**Navigation:** [Home](../../Home.md) | [Site Map](../../Site-Map.md) | [Thruster Design](../Thruster-Design/Overview.md) | [Thruster Experimental](../Thruster-Experimental/Overview.md) | [Reactor Design](../Reactor-Design/Overview.md) | [Reactor Experimental](../Reactor-Experimental/Overview.md) | [Power Processing](../Power-Processing/Overview.md) | [Integration](Integration-Index.md) | [Projects](../../03-Projects/Project-Directory.md) | [Reference](../../04-Engineering-Reference/README.md)

**Status:** Draft  
**Last reviewed:** 2026-12-16

This section documents interfaces and system-level coupling between the five technical subgroups. It exists to prevent isolated design decisions and to make assumptions explicit.

## Integration Priorities

| Interface | Subgroups | Status | Document | Key Open Inputs |
|---|---|---|---|---|
| Thruster electrical requirements ↔ PPU | Thruster Design, Power Processing | Draft | [Thruster-Power Interface](thruster-power-interface.md) | Voltage/current ranges, startup sequence, ripple limits (TBD by subgroups) |
| Thruster thermal requirements ↔ thermal management | Thruster Design, Thruster Experimental, Power Processing | Gap | TBD | Heat loads, allowable temps, cooling method (TBD) |
| Experimental characterization ↔ design iteration | Thruster Experimental, Thruster Design | Draft | [Test-to-Design Feedback Loop](test-to-design-feedback-loop.md) | Test metrics, acceptance criteria, data format (TBD) |
| Reactor power generation ↔ electrical power conditioning | Reactor Design, Power Processing | Gap | TBD | Power level, output type, conversion architecture (TBD) |
| Reactor thermal output ↔ propulsion integration | Reactor Design, Thruster Design | Gap | TBD | Cycle concept, temperatures, working fluid (TBD) |
| Experimental data ↔ engineering design | Reactor Experimental, Reactor Design | Gap | TBD | Validated datasets, uncertainty bounds (TBD) |
| System budgets (mass/power/thermal/performance) | All | Draft | [System Budgets](system-budgets.md) | Mission target, baseline architecture (TBD) |

## Missing Interfaces / Documentation Gaps

The following are known gaps (no confirmed club-specific definitions yet):

1. **Thruster thermal interface control document (ICD):** heat dissipation by component, cooling interfaces, max temperatures. *Owner: Thruster Design + Thruster Experimental.*
2. **Reactor-to-power-conversion interface:** electrical output assumptions, transient behavior, fault modes. *Owner: Reactor Design + Power Processing.*
3. **Reactor-to-propulsion thermal interface:** operating temperatures, heat exchanger assumptions, materials limits. *Owner: Reactor Design + Thruster Design.*
4. **Shared test data schema:** metadata, calibration, units, uncertainty format for experimental data. *Owner: Thruster Experimental + Reactor Experimental.*
5. **System-level baseline architecture:** required before budgets are meaningful. *Owner: club leadership / systems lead (TBD).*

## Related

- [Subgroup Index](../../01-Organization/Subgroups.md)
- [Project Directory](../../03-Projects/Project-Directory.md)
- [Documentation Standards](../../Documentation-Standards.md)
