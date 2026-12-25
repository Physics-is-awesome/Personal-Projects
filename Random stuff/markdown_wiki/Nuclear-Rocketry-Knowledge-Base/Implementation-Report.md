# SharePoint Knowledge Base — Implementation Report

**Navigation:** [Home](Home.md) | [Site Map](Site-Map.md) | [Thruster Design](02-Technical-Subgroups/Thruster-Design/Overview.md) | [Thruster Experimental](02-Technical-Subgroups/Thruster-Experimental/Overview.md) | [Reactor Design](02-Technical-Subgroups/Reactor-Design/Overview.md) | [Reactor Experimental](02-Technical-Subgroups/Reactor-Experimental/Overview.md) | [Power Processing](02-Technical-Subgroups/Power-Processing/Overview.md) | [Integration](02-Technical-Subgroups/Integration/Integration-Index.md) | [Projects](03-Projects/Project-Directory.md) | [Reference](04-Engineering-Reference/README.md)

**Status:** Draft  
**Date:** 2026-12-16  
**Prepared in:** local workspace (`/home/ajcason/Coding/Personal-Projects/Random stuff/markdown_wiki`)  

## Summary

A local, Markdown-first knowledge base foundation was created in this repository under `Nuclear-Rocketry-Knowledge-Base/`. It includes the initial directory structure, homepage, contribution/documentation standards, reusable templates, and overview pages for the five technical subgroups.

**No SharePoint tenant changes were made.** This environment does not have access to the club's Microsoft 365/SharePoint tenant, and no existing SharePoint content, permissions, or organizational settings were modified.

## Phase 1 — Platform Assessment (What Requires Tenant Access)

The following checks must be performed by a club member/admin with SharePoint/Microsoft 365 access:

| Check | What to determine | Why it matters |
|---|---|---|
| SharePoint Knowledge Base availability | Is the "Knowledge Base" site/app feature available in the org's M365/SharePoint plan? | Determines whether to use Knowledge Base or a standard document library. |
| Markdown viewing/editing | Can `.md` files be viewed/rendered in-browser? Can they be edited in-browser or only via desktop/VS Code/SharePoint sync? | Affects contributor workflow; may require "Open in app" or sync. |
| Markdown preview quality | Does SharePoint render headings, tables, code blocks, links, images, and LaTeX? | Determines whether math/diagrams need workarounds. |
| Version history | Confirm version history is available and enabled for the target library (default in most libraries). | Required for traceability. |
| Permissions model | Who can view/edit/approve? Can subgroup-based permissions be applied if needed? | Controls access and review workflow. |
| Metadata/columns | Can custom columns (Subgroup, Category, Status, Author, Last Reviewed, Project) be added to a document library? | Enables filtering and lightweight workflow. |
| Search behavior | Are `.md` file contents indexed and searchable? | Core requirement for "searchable" knowledge base. |
| Navigation | Can library/folder navigation or site navigation be configured to point to Home/sections? | Usability. |
| External sharing / guest access | Is external sharing allowed/needed? | Must be restricted for sensitive content. |
| Storage limits / binary handling | Limits for images, CAD exports, datasets. | Determines where large data/CAD should live. |

### Recommended Platform Decision

- **Preferred (if available and suitable):** SharePoint Knowledge Base, only if it supports Markdown source files as first-class content and preserves them as authoritative.
- **Default/fallback:** SharePoint document library named `Nuclear-Rocketry-Knowledge-Base` containing the Markdown files from this repository. This is the most portable and least complex option.
- **Do not introduce** external wiki services, paid add-ons, or custom web apps unless the document-library approach fails a required need (e.g., Markdown rendering). If a gap is found, document the trade-off before adopting a tool.

## Phase 2 — Infrastructure (Local Build Completed; SharePoint Setup Pending)

### Created locally

- Root structure: `Nuclear-Rocketry-Knowledge-Base/` (see "Directory Structure" below).
- Core pages: `Home.md`, `About.md`, `CONTRIBUTING.md`, `Documentation-Standards.md`.
- Subgroup overviews for all 5 subgroups.
- Templates under `Templates/`.
- Section index/placeholder pages for organization, projects, reference, software, research library, training, and safety.

### SharePoint setup steps (admin action required)

1. **Create a dedicated SharePoint site or use an existing club site** (confirm with club leadership). Do not modify existing sites without authorization.
2. **Create a document library** named `Nuclear-Rocketry-Knowledge-Base`.
3. **Enable version history** (Library Settings > Versioning). Recommended: major versions, require check-out only if needed (check-out adds friction).
4. **Configure permissions** (least privilege):
   - Owners/Admins: club leadership / designated maintainers.
   - Members/Editors: approved club members who can contribute.
   - Visitors/Read-only: optional, for members who should not edit.
   - Use SharePoint groups; avoid item-level permission sprawl where possible.
5. **Upload the Markdown structure** from this repository (preserve folder structure). Use SharePoint sync or upload.
6. **Set `Home.md` as the entry point** (pin/link in site navigation; or use a site page that links to the library Home). Note: SharePoint may not render `.md` as a site homepage natively.
7. **Add metadata columns** (optional but recommended):
   - `Subgroup` (Choice): Thruster Design, Thruster Experimental, Reactor Design, Reactor Experimental, Power Processing, Organization, Cross-cutting
   - `Document Type` (Choice): Reference, Design, Experiment, Meeting Notes, Software, Policy/Safety, Template, Index
   - `Status` (Choice): Draft, Under Review, Reviewed
   - `Author` (Person or Text)
   - `Last Reviewed` (Date)
   - `Project` (Text/Choice)
8. **Configure navigation**: add links to Home, Subgroups, Projects, Safety, Contributing.
9. **Validate search/indexing** by uploading and searching for a known term.

## Phase 3 — Documentation Framework (Completed)

Created:

- `Home.md` — main entry point / directory
- `About.md` — purpose and principles
- `CONTRIBUTING.md` — contribution workflow and rules
- `Documentation-Standards.md` — formatting/quality/review standards
- `Templates/`:
  - `technical-reference-article.md`
  - `engineering-design-document.md`
  - `experimental-report.md`
  - `meeting-notes.md`
  - `software-documentation.md`
- Subgroup overviews:
  - `02-Technical-Subgroups/Thruster-Design/Overview.md`
  - `02-Technical-Subgroups/Thruster-Experimental/Overview.md`
  - `02-Technical-Subgroups/Reactor-Design/Overview.md`
  - `02-Technical-Subgroups/Reactor-Experimental/Overview.md`
  - `02-Technical-Subgroups/Power-Processing/Overview.md`

## Phase 4 — Navigation (Completed for local Markdown)

- Home links to all major sections and the five subgroups.
- Each subgroup overview links to its category folders and relevant templates.
- Cross-links established between related subgroups (design <-> experimental, thruster <-> power processing, safety).
- Relative Markdown links are used throughout.

**SharePoint verification needed:** SharePoint's Markdown viewer (if any) may handle relative links differently than GitHub/VS Code. After upload, click-test navigation from Home and each subgroup overview.

## Phase 5 — Review

### Local checks performed

- Directory structure created as specified (with minor pragmatic additions: `Templates/`, `README.md` indexes for empty containers).
- All referenced core pages/templates created.
- No fabricated technical/project/policy content added; TBD placeholders used where confirmation is required.

### Checks requiring SharePoint/tenant

- Markdown rendering fidelity (tables, LaTeX, code fences, images).
- Link behavior in SharePoint Markdown viewer.
- Permissions and version history behavior.
- Search indexing of `.md` content.
- Mobile/browser editing experience.

## Directory Structure (Initial)

```
Nuclear-Rocketry-Knowledge-Base/
├── Home.md
├── About.md
├── CONTRIBUTING.md
├── Documentation-Standards.md
├── Implementation-Report.md
├── Templates/
├── 01-Organization/
│   ├── Club-Overview.md
│   ├── Organizational-Structure.md
│   ├── Subgroups.md
│   ├── Membership.md
│   └── Meetings/
├── 02-Technical-Subgroups/
│   ├── Thruster-Design/ (+ Fundamentals, Design, Modeling, CAD, Design-Decisions)
│   ├── Thruster-Experimental/ (+ Experimental-Setup, Instrumentation, Procedures, Data, Analysis, Reports)
│   ├── Reactor-Design/ (+ Fundamentals, Reactor-Physics, Thermal-Hydraulics, Materials, Modeling, Design-Decisions)
│   ├── Reactor-Experimental/ (+ Experimental-Setup, Instrumentation, Procedures, Data, Analysis, Reports)
│   └── Power-Processing/ (+ Fundamentals, Electrical-Architecture, Circuit-Design, Components, Modeling, Control-Systems, Testing)
├── 03-Projects/ (Active-Projects, Archived-Projects)
├── 04-Engineering-Reference/ (topic folders)
├── 05-Software-and-Computational-Tools/ (topic folders)
├── 06-Research-Library/ (Textbooks, Research-Papers, Technical-Reports, Reference-Databases)
├── 07-Training-and-Education/ (New-Member-Guide, topic folders)
├── 08-Safety-and-Compliance/ (General/Lab/Documentation-Requirements/Compliance-References)
└── 09-Archive/
```

## Unresolved Platform Limitations / Risks

- **No tenant access from this environment:** SharePoint configuration could not be inspected or applied.
- **Markdown rendering in SharePoint:** SharePoint's native `.md` rendering may be limited or inconsistent (especially for LaTeX math, Mermaid diagrams, and relative links). If rendering is insufficient, use SharePoint sync + VS Code/Obsidian for editing, or store Markdown as source and publish selected pages as SharePoint pages (trade-off: duplication).
- **LaTeX math:** Native SharePoint Markdown may not render `$...$`/`$$...$$`. Fallbacks: pre-rendered images, or keep math in Markdown and view via a compatible editor.
- **Link behavior:** Relative links work in standard Markdown viewers; verify in SharePoint.
- **No SSO/permission enforcement in local repo:** Access control depends on SharePoint configuration.
- **Large binaries (CAD/data):** SharePoint can store files, but large datasets/CAD may be better in dedicated systems; link from Markdown.
- **Controlled documents:** Safety/compliance docs need a defined approval workflow (owner, review cadence, sign-off) which is organizational, not just technical.

## Recommendations (Next Stage)

1. **Perform Phase 1 checks** in the actual M365 tenant and record results in this report.
2. **Create the SharePoint document library** and upload this structure (after authorization).
3. **Assign owners** for each subgroup and for safety/compliance documentation.
4. **Define the review workflow** (who can mark "Reviewed", where sign-off is recorded).
5. **Pilot with one real document per subgroup** (e.g., an existing design note or test procedure) to validate templates and navigation.
6. **Add a "How to edit Markdown" short guide** tailored to the confirmed SharePoint workflow (web edit vs. sync + VS Code).
7. **Create a project folder template** under `03-Projects/Active-Projects/` once the first real project is documented.
8. **Establish a review cadence** for safety/compliance pages and subgroup overviews.
9. **Avoid adding automation** until the manual workflow is working; if needed later, consider simple link checking in CI for the Markdown repo.
