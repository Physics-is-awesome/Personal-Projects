# manimacs — API reference

Quick reference for `manimacs.theme` (Phase 1) and `manimacs.emacs_ui`
(Phase 2). See `README.md` for architecture, design rationale, and the
full 8-phase roadmap — this file is just "what's the call signature".

```bash
pip install -e .
```

---

## `manimacs.theme`

### Shape of a `Theme`

Every `Theme` is a frozen, nested dataclass. Full shape (see
`manimacs/theme/*.py` for field-by-field docstrings):

```
Theme
├─ name: str            mode: "dark" | "light"
├─ colors: ColorPalette
│   ├─ surface     base, primary, elevated, overlay, sunken, selection, line_highlight
│   ├─ foreground  primary, secondary, muted, faint, inverse
│   ├─ accent      primary, secondary, tertiary
│   ├─ syntax      keyword, string, comment, function, type, number, constant,
│   │              operator, variable, parameter, builtin, decorator,
│   │              punctuation, tag, error, docstring
│   ├─ math        scalar, vector, tensor, matrix, constant, variable, index,
│   │              operator, differential, integral, function, highlight,
│   │              substitution, new_term, unchanged, warning, error, annotation
│   ├─ status      success, warning, error, info
│   ├─ ui          border_default/subtle/focus, cursor, line_number(_current),
│   │              modeline_active/inactive_bg/fg, minibuffer_bg/fg,
│   │              popup_bg/border, file_tree_bg/fg/selected_bg/selected_fg/
│   │              icon_dir/icon_file, shadow
│   └─ plot        axis, gridline, series (tuple of colors), error_band, reference_line
├─ typography: Typography
│   ├─ code_font, ui_font: tuple[str, ...]   (fallback stacks)
│   ├─ math_font_package: str | None          (LaTeX package, Phase 4)
│   ├─ sizes    modeline, code_small, caption, label, code, body, equation,
│   │           equation_emphasis, subtitle, heading, title
│   └─ weights  light, regular, medium, bold   (Pango weight strings)
├─ spacing: Spacing        xxs, xs, sm, md, lg, xl, xxl        (scene units)
├─ radii: Radii            none, sm, md, lg, xl                (scene units)
├─ borders: Borders        thin, default, thick, heavy         (stroke-width units)
├─ shadow: Shadow          opacity, offset_x, offset_y, blur, layers
├─ opacity: Opacity        disabled, dim, subtle, hover, scrim, full
├─ window: WindowGeometry  default_width/height, title_bar_height,
│                          modeline_height, padding, corner_radius
├─ motion: Motion
│   ├─ typing_chars_per_second, typing_jitter
│   ├─ pauses        beat, short, medium, long           (seconds)
│   ├─ transitions   fast, base, slow, camera             (seconds)
│   └─ rate_funcs    default, entrance, exit, emphasis, camera, warning_shake
│                     (names resolved via resolve_rate_func — must exist in
│                      manim.utils.rate_functions)
├─ cursor: CursorStyle     shape ("bar"|"block"|"underline"), width, blink, blink_period
├─ code: CodeStyle         tab_width, show_line_numbers, show_indent_guides,
│                          active_line_highlight, gutter_width, line_spacing
├─ equation: EquationStyle highlight_box_corner_radius/stroke_width/fill_opacity,
│                          term_spacing, row_spacing, arrow_stroke_width
├─ plot: PlotStyle         axis/gridline_stroke_width, gridline_opacity, line_width,
│                          point_radius, error_band_opacity, error_bar_cap_size
├─ title: TitleStyle       show_accent_bar, accent_bar_height, accent_bar_buffer
└─ panel: PanelStyle       padding, corner_radius, border_width, show_shadow
```

Note the two unit spaces: `spacing`/`radii`/`window` are **scene units**
(same as `width=`/`.shift()`); `borders` is **stroke-width units** (like
SVG stroke-width — doesn't scale with camera framing).

### Presets

`DOOM` (dark, default) · `PAPER` (light academic) · `COSMOLOGY` (dark
spacetime) · `PRESENTATION` (light, high-contrast, bigger type).

```python
from manimacs.theme import DOOM, PAPER, COSMOLOGY, PRESENTATION
DOOM.colors.syntax.keyword   # '#c678dd'
```

### Working with themes

```python
from manimacs.theme import DOOM, get_theme, list_themes, use_theme, get_current_theme

# Look up by name
list_themes()                 # ['cosmology', 'doom', 'paper', 'presentation']
get_theme("paper")

# Make a variant without mutating the original — nested dict, deep-merged,
# every leaf re-validated (bad hex colors etc. raise immediately)
my_theme = DOOM.derive({
    "colors": {"syntax": {"keyword": "#ff8800"}},
    "motion": {"typing_chars_per_second": 30},
}, name="my-doom-variant")

# Optional global "current theme" (explicit theme= passing is still preferred)
with use_theme(PAPER):
    get_current_theme()       # PAPER, restored on exit
```

### Manim bridge (`manim_adapters.py` — the only theme file that imports Manim)

```python
from manimacs.theme import to_manim_color, resolve_rate_func, resolve_font

to_manim_color(DOOM.colors.accent.primary)      # -> ManimColor
resolve_rate_func("smooth")                      # -> callable, from manim.utils.rate_functions
resolve_font(DOOM.typography.ui_font)             # -> first installed family in the stack
```

### Color utilities (`color_utils.py`, pure Python, no Manim)

`hex_to_rgb`, `rgb_to_hex`, `blend(a, b, t)`, `lighten(hex, amount)`,
`darken(hex, amount)`, `relative_luminance(hex)`, `validate_hex(hex)`.

---

## `manimacs.emacs_ui`

Every component below is a `manim.VGroup` subclass — add it, `FadeIn` it,
`.next_to()`/`.shift()`/`.scale()` it like any other Mobject. All take
`theme: Theme` as the first argument.

Not included (by design — see README "Phase boundaries"): typing
animation, smooth scrolling, animated fold/unfold, cursor blink/movement,
selection/undo/search. Phase 3 territory.

### `EmacsWindow(theme, *, width=None, height=None, buffer=None, filename="*scratch*", mode="Fundamental", show_title_bar=True, show_modeline=True, show_border=True)`

The top-level frame: title bar + content area + modeline.

| Method | Does |
|---|---|
| `set_buffer(buffer)` | Attach any of the buffer components below to the content area |
| `open_file(filename, buffer, *, mode=None)` | `set_buffer` + update title bar text + modeline buffer name/mode |
| `split(direction="horizontal"\|"vertical", ratio=0.5)` | Returns `(pane_a, pane_b)`, each a borderless/title-bar-less `EmacsWindow` with its own modeline. One level deep (no recursive nesting). Hides the outer window's own modeline (it no longer refers to any single buffer once split). |

```python
buf = CodeBuffer(DOOM, "H2 = rho - k", language="python")
win = EmacsWindow(DOOM, width=10, height=4, filename="friedmann.py", mode="Python")
win.set_buffer(buf)
```

### `CodeBuffer(theme, code="", *, language="python", width=None, show_line_numbers=None)`

Syntax-highlighted code (pygments tokens → `theme.colors.syntax` roles),
fixed-row-pitch line layout, optional gutter.

| Method | Does |
|---|---|
| `set_code(code, language=None)` | Instant full re-render |
| `get_line(n)` | 1-indexed; returns the line's `Text`/`MarkupText` mobject |
| `highlight_line(n)` / `unhighlight_line(n)` / `clear_highlights()` | Instant highlight-rectangle toggle behind a line |
| `.line_count` | property |

### `scratch_buffer(theme, code="", *, language="python", width=None) -> CodeBuffer`

Factory, not a class — a `CodeBuffer` pre-seeded with the conventional
scratch-buffer comment header.

### `OrgDocument(theme, headings: list[OrgHeading], *, width=None)`

```python
@dataclass
class OrgHeading:
    text: str
    level: int = 1
    todo: str | None = None       # colored via theme.colors.status (warning/success for DONE)
    tags: tuple[str, ...] = ()
    body: str = ""
    code: str | None = None
    code_language: str = "python"
    children: tuple["OrgHeading", ...] = ()
    folded: bool = False           # instant show/hide of body+code+children
```

| Method | Does |
|---|---|
| `rebuild()` | Re-render from current heading/fold state — call after mutating any `OrgHeading.folded` |

### `ModeLine(theme, width, *, buffer_name="*scratch*", mode="Fundamental", position=(1,1), active=True)`

`set_buffer_name()`, `set_mode()`, `set_position(line, col)`, `set_active(bool)`.

### `MiniBuffer(theme, width, *, prompt="", text="")`

`set_prompt()`, `set_text()`, `clear()`.

### `FileTree(theme, entries: list[FileTreeEntry], *, width, height)`

```python
@dataclass(frozen=True)
class FileTreeEntry:
    name: str
    is_dir: bool = False
    depth: int = 0
```

`select(index)` / `clear_selection()` — highlights/unhighlights a row,
raises `IndexError` out of range.

### `PopupWindow(theme, items: list[str], *, title=None, width=None)`

A which-key/completion-style floating box. No mutation methods — rebuild
a new one to change contents (it's meant to be ephemeral).

### `CompileBuffer(theme, *, width, height, title="*compilation*")`

`add_line(text, status="default"|"success"|"warning"|"error")` colors via
`theme.colors.status`; only the most recent lines that fit are shown
(full history kept internally). `clear()`.

### `EmacsCursor(theme, *, row_height=0.4)`

Static shape only (`theme.cursor.shape`) — `place_at(point)` moves it
instantly, left-aligned. Blink/movement animation is Phase 3.

### `StatusIndicator(theme, label, *, status="info")`

A colored dot + label. `set_status("success"|"warning"|"error"|"info")`
(raises `ValueError` otherwise), `set_label(text)`.

### `highlight_code_lines(code, language, theme) -> list[str]`

The underlying pygments→Pango-markup tokenizer `CodeBuffer`/`OrgDocument`
use internally — one markup string per source line, always exactly
`len(code.splitlines()) or 1` entries. Useful directly if you're building
a custom component that needs the same highlighting.
