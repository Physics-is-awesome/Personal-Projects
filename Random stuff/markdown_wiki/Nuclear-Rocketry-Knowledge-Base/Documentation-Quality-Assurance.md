# Documentation Quality Assurance

**Navigation:** [Home](Home.md) | [Site Map](Site-Map.md) | [Thruster Design](02-Technical-Subgroups/Thruster-Design/Overview.md) | [Thruster Experimental](02-Technical-Subgroups/Thruster-Experimental/Overview.md) | [Reactor Design](02-Technical-Subgroups/Reactor-Design/Overview.md) | [Reactor Experimental](02-Technical-Subgroups/Reactor-Experimental/Overview.md) | [Power Processing](02-Technical-Subgroups/Power-Processing/Overview.md) | [Integration](02-Technical-Subgroups/Integration/Integration-Index.md) | [Projects](03-Projects/Project-Directory.md) | [Reference](04-Engineering-Reference/README.md)

**Status:** Draft  
**Last reviewed:** 2026-12-16

This document defines how documentation is reviewed for technical quality and maintainability.

## Review Checklist (use for every article before "Reviewed")

### Technical

- [ ] Technical content is accurate for the stated scope.
- [ ] Claims are supported by sources or clearly marked as assumptions/TBD.
- [ ] Equations are correct and consistently formatted.
- [ ] Variables, symbols, and units are defined.
- [ ] Assumptions and limitations are explicitly stated.
- [ ] Experimental results (if any) include uncertainty and method.
- [ ] The document distinguishes theory, simulation, and experimental evidence.

### Structure and Navigation

- [ ] Title, metadata, and status are present.
- [ ] File is in the correct folder and named clearly.
- [ ] Internal links work (relative links).
- [ ] Related articles/subgroup pages are cross-linked.
- [ ] Article is listed in the relevant index (section README/overview and/or [Document Index](Document-Index.md)).
- [ ] No unnecessary duplication of another canonical page.

### Safety / Compliance / Access

- [ ] No sensitive, restricted, export-controlled, or unapproved information.
- [ ] No credentials, private personal data, or internal-only access secrets.
- [ ] Safety-relevant content has required review/approval.

## Review Process

1. **Author** completes draft, self-checks against this checklist, sets status to `Under Review`.
2. **Technical reviewer** (subgroup lead or designated reviewer) checks technical accuracy and records comments.
3. **Author** resolves comments; major changes may require another review pass.
4. **Reviewer** records approval (name, date, scope) in the document metadata/revision notes; status becomes `Reviewed`.
5. **Administrative approval** (if required for sharing/safety) is recorded separately by authorized leadership.

## Minimum Review Record

Add to the reviewed document:

```md
**Reviewers:** Name (technical), Date; Name (admin, if required), Date
**Review notes:** brief summary or link to issue/comment thread
```

## Periodic Audits

- Quarterly: check for broken links, stale "Under Review" docs, and missing owners.
- Before major tests/design reviews: verify relevant docs are current and reviewed.
- See [Maintenance Plan](Maintenance-Plan.md).
