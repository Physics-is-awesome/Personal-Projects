# Content Gaps Report

**Navigation:** [Home](Home.md) | [Site Map](Site-Map.md) | [Thruster Design](02-Technical-Subgroups/Thruster-Design/Overview.md) | [Thruster Experimental](02-Technical-Subgroups/Thruster-Experimental/Overview.md) | [Reactor Design](02-Technical-Subgroups/Reactor-Design/Overview.md) | [Reactor Experimental](02-Technical-Subgroups/Reactor-Experimental/Overview.md) | [Power Processing](02-Technical-Subgroups/Power-Processing/Overview.md) | [Integration](02-Technical-Subgroups/Integration/Integration-Index.md) | [Projects](03-Projects/Project-Directory.md) | [Reference](04-Engineering-Reference/README.md)

**Status:** Draft  
**Last reviewed:** 2026-12-16

This report identifies documentation gaps remaining after the initial framework and starter reference/workflow build. It is intended to guide next contributions.

## High-Priority Gaps (inputs needed from club)

| Gap | Why it matters | Needed from | Suggested location |
|---|---|---|---|
| Club mission, leadership, contacts | Org pages are placeholders | Club leadership | `01-Organization/` |
| Confirmed active projects | Project directory is empty | Subgroup leads | `03-Projects/Active-Projects/` |
| Safety approvals/training requirements | Safety docs are controlled placeholders | Leadership / facility EHS | `08-Safety-and-Compliance/` |
| SharePoint tenant configuration | Platform not validated from this environment | M365/SharePoint admin | `Implementation-Report.md` |
| Data storage conventions | Experiments need traceable data locations | Experimental subgroups + admin | `01-Organization/Workflows/Experimental-Workflow.md` |
| Review/approval authority | "Reviewed" status needs defined owners | Club leadership | `Documentation-Quality-Assurance.md` |

## Technical Documentation Gaps

| Area | Gap | Owner (suggested) |
|---|---|---|
| Thruster Design | No requirements, architecture, or design records | Thruster Design |
| Thruster Experimental | No test plans/procedures/reports; no instrumentation/calibration records | Thruster Experimental |
| Reactor Design | No concept studies/models/decision records (must distinguish concept vs approved) | Reactor Design |
| Reactor Experimental | No approved experiment docs or data packages | Reactor Experimental |
| Power Processing | No PPU architecture, circuit designs, component selections, or test reports | Power Processing |
| Integration | Thruster-PPU electrical ICD values; thermal interfaces; reactor-power interface; system baseline/budgets | All subgroups |
| Reference library | More articles needed (ion propulsion, sheath/ionization, neutron transport/cross sections, control systems, thermal management, etc.) | Relevant subgroup authors |
| Research library | No confirmed textbooks/papers/reports added yet | All members (with citations) |

## Suggested Next Documents to Create (first real content)

1. Thruster electrical requirements draft (Thruster Design) → feeds `Integration/thruster-power-interface.md`.
2. One experimental procedure template instance for an existing/planned test setup (Thruster Experimental).
3. PPU top-level architecture draft (Power Processing).
4. Reactor concept study template instance (Reactor Design), clearly marked conceptual.
5. Subgroup-specific reading lists in `06-Research-Library/`.

## Notes

- Do not fill gaps with fabricated values. Use `TBD` and identify the required input.
- When a gap is closed, update this report and the relevant index.
