# Documentation Standards

**Navigation:** [Home](Home.md) | [Site Map](Site-Map.md) | [Thruster Design](02-Technical-Subgroups/Thruster-Design/Overview.md) | [Thruster Experimental](02-Technical-Subgroups/Thruster-Experimental/Overview.md) | [Reactor Design](02-Technical-Subgroups/Reactor-Design/Overview.md) | [Reactor Experimental](02-Technical-Subgroups/Reactor-Experimental/Overview.md) | [Power Processing](02-Technical-Subgroups/Power-Processing/Overview.md) | [Integration](02-Technical-Subgroups/Integration/Integration-Index.md) | [Projects](03-Projects/Project-Directory.md) | [Reference](04-Engineering-Reference/README.md)

**Status:** Draft  
**Last reviewed:** 2026-12-16

This document defines the formatting, structure, and quality standards for articles in the Nuclear Rocketry Club knowledge base. It complements [CONTRIBUTING.md](CONTRIBUTING.md).

## 1. File Organization

- **One topic per file.** Keep articles focused; split large topics into linked pages.
- **Directory placement.** Place files in the most specific applicable folder (subgroup > category). Cross-link rather than duplicating.
- **Filenames:** `lowercase-kebab-case.md` (e.g., `magnetic-circuit-design.md`). Use dates for meeting notes: `YYYY-MM-DD-meeting-notes.md`.
- **Index pages:** Each major folder should have an `Overview.md` or `README.md` that lists and describes its contents.

## 2. Markdown Formatting

- One H1 (`#`) per file, matching the document title.
- Use H2 (`##`) for major sections and H3 (`###`) for subsections; do not skip levels.
- Use fenced code blocks with language tags (e.g., ```python).
- Use tables for structured data.
- Use relative links for internal references: `[Text](../path/to/file.md)`.
- Prefer standard GitHub-flavored Markdown for portability. Avoid platform-specific macros unless the target SharePoint environment supports them and the Markdown source remains readable.

## 3. Required Metadata

Place at the top of every article (below the title):

```md
**Status:** Draft | Under Review | Reviewed  
**Subgroup:** <name>  
**Author:** <name or TBD>  
**Created:** YYYY-MM-DD  
**Last reviewed:** YYYY-MM-DD  
**Reviewers:** <names or TBD>  
```

Optional fields: `Project`, `Tags`, `Supersedes`, `Superseded by`.

## 4. Technical Content Standards

- **Sources required.** Cite textbooks, papers, standards, datasheets, or internal reports for technical claims.
- **Equations.** Use LaTeX (`$...$`, `$$...$$`). Define variables and units. State applicability/limits.
- **Units.** Use SI units unless there is a documented reason not to. Indicate units for all quantities.
- **Assumptions.** List assumptions explicitly. Label estimates as estimates.
- **Uncertainty.** For experimental results, report uncertainty and the method used to determine it.
- **Distinguish status.** Clearly mark content as conceptual, simulated, experimentally validated, or operational. Do not present untested concepts as verified results.

## 5. Design Decision Records

When a non-trivial engineering decision is made, record:

- **Decision:** what was chosen
- **Date / Author:**
- **Context:** problem and constraints
- **Alternatives considered:**
- **Rationale:** why this option was chosen
- **Consequences / trade-offs:**
- **Status:** Proposed | Accepted | Superseded (link to replacement)

Never delete prior decisions. Mark superseded decisions and link to the new record.

## 6. Review and Approval

- **Draft → Under Review:** author confirms the article is complete enough for review and references are in place.
- **Under Review → Reviewed:** a qualified technical reviewer signs off (name + date). Administrative approval is recorded separately when required.
- Safety/compliance documents require review by an authorized reviewer designated by club leadership.

## 7. Versioning and Change Control

- Preserve Markdown source files as the authoritative record.
- Use meaningful change summaries (commit messages or SharePoint version comments).
- For major revisions, note what changed in a "Revision History" section or rely on version history.
- Do not overwrite prior engineering decisions without preserving their history (see Section 5).

## 8. Linking and Cross-Referencing

- Use relative links between Markdown files.
- When linking to a section, use stable heading anchors where supported.
- Add "Related Articles" to connect theory, design, experiments, and software pages.
- Avoid circular duplication; pick one canonical page per topic.

## 9. Safety, Compliance, and Sensitive Information

- Treat safety and compliance documentation as controlled references requiring appropriate review.
- Do not publish sensitive, restricted, export-controlled, or unapproved information.
- Clearly label hazard warnings, required PPE, and procedural controls in experimental/safety documents.
- When content is restricted, document the restriction and point to the authorized access channel (without exposing the restricted content).

## 10. Templates

Use the standard templates in [Templates/](Templates/README.md):

- Technical Reference Article
- Engineering Design Document
- Experimental Report
- Meeting Notes
- Software Documentation
