# Contributing to the Knowledge Base

**Navigation:** [Home](Home.md) | [Site Map](Site-Map.md) | [Thruster Design](02-Technical-Subgroups/Thruster-Design/Overview.md) | [Thruster Experimental](02-Technical-Subgroups/Thruster-Experimental/Overview.md) | [Reactor Design](02-Technical-Subgroups/Reactor-Design/Overview.md) | [Reactor Experimental](02-Technical-Subgroups/Reactor-Experimental/Overview.md) | [Power Processing](02-Technical-Subgroups/Power-Processing/Overview.md) | [Integration](02-Technical-Subgroups/Integration/Integration-Index.md) | [Projects](03-Projects/Project-Directory.md) | [Reference](04-Engineering-Reference/README.md)

**Status:** Draft  
**Last reviewed:** 2026-12-16

This guide defines how club members create and maintain documentation in the Nuclear Rocketry Club knowledge base.

## Before You Write

1. **Check for existing pages.** Avoid duplicating information that is already documented. Link to the canonical page instead.
2. **Pick the right location.** Place the article in the directory that matches its subject and subgroup (see [Home](Home.md)).
3. **Use a template.** Start from the appropriate template in [Templates](Templates/README.md).
4. **Do not fabricate.** Never invent test data, design values, project status, policies, or citations. If information is unknown, mark it as `TBD` and note who/what is needed to confirm it.

## Writing Standards

1. **One primary subject per article.** If a page grows to cover multiple topics, split it and cross-link.
2. **Descriptive filenames.** Use clear, kebab-case names (e.g., `hall-effect-thruster-fundamentals.md`). Avoid generic names like `notes.md`.
3. **Consistent headings.** Use a single `#` title, then `##` / `###` sections. Do not skip heading levels.
4. **Cite technical claims.** Provide references for equations, data, external facts, and non-obvious claims. Prefer primary sources (papers, standards, textbooks).
5. **Math notation.** Use LaTeX notation for equations when supported (`$...$` inline, `$$...$$` for display). Also include a brief symbol definition for non-trivial equations.
6. **Cross-link related articles.** Add a "Related Articles" section with relative links.
7. **State assumptions.** Clearly label assumptions, estimates, and boundary conditions. Distinguish assumptions from measured or established results.
8. **Record design decisions.** Document the decision, alternatives considered, rationale, date, and author/reviewer. Do not overwrite prior decisions; add a new decision record or mark the old one as superseded with a link.
9. **Preserve history.** Use version history/commits. Do not delete or silently rewrite historical records. Supersede them with an explanation.

## Documentation Status

Every article must declare a status near the top:

| Status | Meaning |
|---|---|
| **Draft** | In development. May be incomplete or unverified. Not a reference. |
| **Under Review** | Content complete enough for review; awaiting technical/administrative review. |
| **Reviewed** | Reviewed and approved for reference (see approval rules below). |

### Approval

- **Technical approval:** A technically qualified reviewer confirms correctness, assumptions, and safety relevance. Record reviewer name and date.
- **Administrative approval:** An authorized club officer/admin confirms the document may be shared in its intended audience scope (e.g., internal, public).
- Technical and administrative approval are distinct. A document may be technically reviewed but not cleared for broader sharing, or vice versa (though technical review should precede reference use).

For safety/compliance documents, follow the controlled-review process required by club leadership (see [Safety and Compliance](08-Safety-and-Compliance/General-Safety.md)).

## Article Metadata (Recommended)

Include a small metadata block at the top of each article:

```md
**Status:** Draft | Under Review | Reviewed  
**Subgroup:** Thruster Design | Thruster Experimental | Reactor Design | Reactor Experimental | Power Processing | Organization | Cross-cutting  
**Author:**  
**Last reviewed:** YYYY-MM-DD  
**Reviewers:**  
```

When using SharePoint, mirror these fields in document library metadata where configured.

## How to Add or Update a Page

1. Create/edit the Markdown file in the appropriate folder.
2. Use relative links to other `.md` files (e.g., `../Thruster-Design/Overview.md`).
3. Add the page to the relevant index/overview page.
4. Fill in metadata and references.
5. Request review when ready (move status to *Under Review*).

## File and Media Conventions

- Store images/diagrams next to the article in an `assets/` or `images/` subfolder when practical, and use relative links.
- Prefer vector or high-resolution diagrams for engineering figures.
- Name data files descriptively and include units/context in a companion README or the report.
- Do not commit large binary datasets without agreement; link to approved storage locations.

## Safety and Sensitive Information

- Do not publish sensitive, restricted, export-controlled, or unapproved engineering information.
- Do not publish credentials, private contact details, or internal-only access information.
- When in doubt, mark the content as restricted and escalate to club leadership before publishing.

## Questions

If you are unsure where something belongs or whether it can be published, ask a subgroup lead or club administrator before merging/uploading.
