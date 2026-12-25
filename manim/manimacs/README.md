# manimacs

A Doom-Emacs-*inspired*, theme-driven [Manim](https://www.manim.community/)
framework for technical physics and mathematics videos. The goal is a small
domain-specific layer on top of Manim where a video's *content* (equations,
derivations, code, physics) is separated from its *appearance* (colors,
fonts, spacing, timing) — so styling stays consistent across a whole catalog
of videos, and changing the look of everything is a one-line theme swap
instead of a rewrite.

`manimacs` is not a replacement for Manim. It's a layer on top of it.

## Status: Phase 2 of 8 — theme system + Emacs UI components

Phase 1 (theme/design system) and Phase 2 (Emacs-inspired UI components)
are done. See [Roadmap](#roadmap) for what's next.

**Phase 1 — theme system:**

- A complete, semantic, three-tier design-token system (colors, typography,
  spacing, radii, borders, shadows, opacity, window geometry, motion/timing,
  cursor style, and component-level styling for code/equations/plots/
  titles/panels).
- Four fully-realized presets: `DOOM`, `PAPER`, `COSMOLOGY`, `PRESENTATION`.
- An immutable `Theme` object with a `.derive(...)` method for making
  variants without touching the original.
- A theme registry + a "current theme" context manager.

**Phase 2 — Emacs UI components** (`manimacs.emacs_ui`):

- `EmacsWindow` — title bar, content area, modeline, `open_file()`,
  `set_buffer()`, and one-level `split()` (horizontal or vertical panes,
  each with its own modeline).
- `CodeBuffer` — real syntax highlighting (pygments tokenization mapped to
  `theme.colors.syntax`), optional line numbers, `highlight_line()`,
  `get_line()`.
- `OrgDocument` — headings with TODO/DONE state and tags, body prose,
  embedded syntax-highlighted code blocks, and a static per-heading
  `folded` flag.
- `ModeLine`, `MiniBuffer`, `FileTree`, `PopupWindow`, `CompileBuffer`,
  `EmacsCursor`, `StatusIndicator`, and a `scratch_buffer()` factory.
- Every component is an ordinary Manim `VGroup` subclass — no special
  glue needed to compose them, `self.play(FadeIn(window))` and
  `window.next_to(tree, RIGHT)` just work.

Deliberately **not** in Phase 2: typing/scrolling/fold *animation*, cursor
blink/movement, selection/deletion/undo, search — all explicitly Phase 3
("typing, cursor, scrolling, and editing animations") per the brief.
These components expose the hooks Phase 3 needs (`get_line()`,
`set_code()`, the `folded` flag) without pre-empting that layer's design.

128 tests pass across both phases; example scenes for both phases render
cleanly through actual Manim with no warnings.

## Install

```bash
pip install -e .
# or, for running the test suite too:
pip install -e ".[dev]"
```

Requires Python 3.10+, Manim, and pygments (both pulled in automatically).
Rendering equations later (Phase 4) will additionally need a LaTeX
distribution; nothing built so far needs LaTeX.

## Quick usage

```python
from manimacs.theme import DOOM, PAPER
from manimacs.emacs_ui import EmacsWindow, CodeBuffer, OrgDocument, OrgHeading

theme = DOOM
theme.colors.syntax.keyword     # "#c678dd" — purple/magenta
theme.colors.math.tensor        # "#c678dd" — same role, same meaning, everywhere
theme.typography.sizes.title    # 72
theme.motion.pauses.medium      # 0.75 (seconds)

# Make a one-off variant without mutating DOOM:
my_theme = DOOM.derive({
    "colors": {"syntax": {"keyword": "#ff8800"}},
    "motion": {"typing_chars_per_second": 30},
}, name="my-doom-variant")

# Look a theme up by name (handy for a --theme=doom CLI flag):
from manimacs.theme import get_theme, list_themes
list_themes()          # ['cosmology', 'doom', 'paper', 'presentation']
get_theme("cosmology")

# Build an Emacs-style window around a syntax-highlighted buffer:
code = "H2 = (8*pi*G/3) * rho - k*c**2/a(t)**2"
buf = CodeBuffer(theme, code, language="python")
buf.highlight_line(1)
window = EmacsWindow(theme, width=10, height=4, filename="friedmann.py", mode="Python")
window.set_buffer(buf)
# window is a VGroup — use it like any Manim mobject:
#   self.play(FadeIn(window))
```

Run the preview scenes yourself:

```bash
manim -ql examples/phase1_theme_preview.py DoomThemePreview
manim -ql examples/phase2_emacs_ui_preview.py Phase2Preview
```

## Architecture

**Three-tier tokens.** Global tokens (`Spacing`, `Radii`, `Borders`, ...) →
semantic/alias tokens (`ColorPalette` roles like `syntax.keyword` or
`math.tensor`) → component tokens (`EquationStyle`, `PlotStyle`, ...). Colors
live in exactly one place (`ColorPalette`); component style bundles hold
only non-color sizing so nothing is ever defined twice.

**Semantic, not arbitrary, colors.** A tensor is always the same color as
every other tensor in a project, because code asks for `theme.colors.math.tensor`,
never a hex literal. The same discipline applies to syntax highlighting,
UI chrome, and plot colors.

**The theme package has zero Manim dependency at the data level.** Every
file under `manimacs/theme/` except `manim_adapters.py` is plain
`dataclasses` — hex strings, floats, tuples of strings. You can import,
inspect, and unit-test the entire token system without Manim installed.
`manim_adapters.py` is the *only* bridge: `to_manim_color()`,
`resolve_rate_func()`, and `resolve_font()` are the sole points where a
theme token turns into an actual Manim object. This is what "separate
content from presentation" means concretely, not just as a slogan.

**Immutable + derivable.** Every dataclass is frozen. `Theme.derive(dict)`
deep-merges a nested override dict and hands back a new `Theme`; the
original is never touched, and every leaf value is re-validated on the way
through (so a typo'd hex color in an override fails immediately, same as
in a preset).

**Two unit spaces, on purpose.** Manim itself has two incompatible-looking
unit systems: scene units (`width=`, `.shift()`, ~14.2 × 8.0 for a default
16:9 frame) and stroke-width units (`stroke_width=`, SVG-like, independent
of camera framing). `Spacing`/`Radii`/window geometry are scene units;
`Borders` is stroke-width units. This is called out once in
`geometry.py` rather than left for every future component to rediscover.

## The four presets

| Theme | Mode | Feel |
|---|---|---|
| `DOOM` | dark | Doom-Emacs-inspired (dark blue-gray, cyan accents, magenta keywords, green strings, gold/orange numbers, red warnings). The primary/default theme. |
| `PAPER` | light | Warm academic paper — cream background, restrained ink colors, serif-leaning UI font. |
| `COSMOLOGY` | dark | Deep-space black/navy, starlight foreground, glowier shadows, slower/sweeping default motion. |
| `PRESENTATION` | light | Clean, high-contrast, minimal shadows, bigger type scale for back-of-the-room legibility. |

None of these claim to be a pixel-perfect copy of anything — DOOM in
particular is *inspired by* doom-one/atom-one-dark, adapted for physics
content, per the brief. Nudge any of them with `.derive(...)`.

## Roadmap

Planned structure for the phases not yet built (each a sibling of
`manimacs/theme/`):

```
manimacs/
  theme/          <- Phase 1 (done)
  emacs_ui/       <- Phase 2 (done): EmacsWindow, code buffers, Org
                     documents, modeline, minibuffer, file tree, split
                     windows, popups, scratch buffers, cursor appearance,
                     compile buffers, status indicators
  editing/        <- Phase 3: typing/cursor/scroll/selection/fold animation,
                     driven by intent ("editor.type(code)"), not manual
                     per-character animation
  equations/      <- Phase 4: LaTeX equations, EquationChain derivations,
                     substitution/transform highlighting, matrices, tensors
  physics/        <- Phase 5: planets, black holes, fields, spacetime grids,
                     light cones, particles, and their standard animations
  plotting/       <- Phase 6: xy/log plots, histograms, confidence bands,
                     phase-space and convergence plots — theirs colors from
                     theme.colors.plot, sizing from theme.plot
  camera/         <- Phase 7a: FocusOn/ZoomTo/PanTo/Follow/Orbit/Reveal/...
  timeline/        <- Phase 7b: higher-level orchestration over
                     self.play()/self.wait() sequences
  examples/       <- Phase 8: worked example scenes
```

Do not start Phase 2 by porting the *"Can You Destroy a Universe with a
Force?"* video — that video is only a reference for the kind of content
this framework should eventually make faster to produce, not the first
thing to build.

## Development

```bash
pip install -e ".[dev]"
pytest tests/ -v
```

`tests/test_theme.py` covers: every preset constructs and validates;
presets are frozen and don't alias each other's nested objects; the
registry and current-theme context manager; `.derive()`'s deep-merge
(including that it rejects unknown fields and re-validates leaves);
color-utility math; and that every rate-function name any preset
references actually resolves in the installed Manim version.

`tests/test_emacs_ui.py` covers: syntax highlighting produces the right
line count and theme colors for known and unknown languages; the
fixed-row-pitch layout helpers (including that blank lines get the same
row height as non-blank ones, not zero); every component constructs
across multiple themes; `CodeBuffer` line access/highlighting and
out-of-range errors; `OrgDocument` folding actually changes what's
rendered and indents body/code relative to headings; `EmacsWindow.split()`
produces evenly-sized panes in both directions and rejects a bad
direction; and that splitting hides the now-meaningless outer modeline
rather than leaving a stray line showing no buffer.
