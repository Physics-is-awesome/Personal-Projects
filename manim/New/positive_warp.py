

"""
positive_mass_warp_drives.py
================================================================================
Manim animation for "Positive Mass Warp Drives and their Critiques",
synchronized to the narration track (positive_mass_warp_drives.srt).
Built on the same machinery as metriplectic_integration.py (SyncedScene,
cue-driven PLAN, Emacs-buffer chrome).

Render one scene at a time (each clip starts at self.time == 0):

    python3 -m manim -pqh positive_mass_warp_drives.py W0
    ...  or all of them:
    for s in W0 W1 W2 W3 W4 W5 W6 W7 W8 W8_1 W9 W10 W10_1 W11 W11_1; do
        python3 -m manim -qh positive_mass_warp_drives.py $s
    done

Scene map (script section -> scene -> narration cues in the .srt)
    W0     title card, outline, warp drive concept, WEC             cues   1-  7
    W1     scope: Lentz, Celmaster-Rubin, no-go, subluminal         cues   8- 12
    W2     ADM formulation, N=1, flat slices, K_ij, Eulerian E      cues  13- 21
    W3     Lentz hyperbolic PDE, phi_L claim, Celmaster-Rubin       cues  22- 29
    W4     hyperbolic PDE, gradient shift, Hessian, 3 conditions    cues  30- 36
    W5     rhomboidal source: properties, W, rho_rhomb, p_i, g_i    cues  37- 48
    W6     4 geometric constraints, 7 rhomboids, table, Fig. 1      cues  49- 59
    W7     Lentz potential phi_L, 2D Green's fn, N_z^L & N_x^L      cues  60- 66
    W8     E_L discontinuity at y=0, off-plane plot, WEC violated   cues  67- 71
    W8_1   why Fig. 3 looked positive: Eq. 17, gamma=1, 45° bands   cues  72- 82
    W9     no-go theorem for curl-free flat-slice warp drives       cues  83- 95
    W10    superluminal generalization: NEC, Raychaudhuri eq.       cues  96-100
    W10_1  Raychaudhuri terms, focusing vs light-cone tilting       cues 101-106
    W11    subluminal loophole, curved slices (3)R, Bobrick/Fuchs   cues 107-113
    W11_1  physical hurdles, final takeaway, thanks                 cues 114-119

Audio sync, SNAP debugging, the late-beat report, and the emacs_theme fallback
all work exactly as in metriplectic_integration.py:
    SNAP=1 python3 -m manim -ql positive_mass_warp_drives.py W9   -> snaps/*.png
    WARP_SRT=/path/to/file.srt                                    -> custom SRT

Optional figure images for W6, W7, W8 (shown if present, otherwise a labelled
placeholder is drawn -- no fake data is ever plotted):
    Src_rhom.png   (WARP_IMG_SRC)    Nz_rhom.png  (WARP_IMG_NZ)
    Nx_rhom.png    (WARP_IMG_NX)     E_L_rhom.png (WARP_IMG_EL)
Also checks ../text/part_3/<name>.png automatically.
================================================================================
"""

import os
import re
import math
from collections import namedtuple
from pathlib import Path

import numpy as np
from manim import *

try:
    from emacs_theme import *  # noqa: F401,F403
    THEME = "emacs_theme"
except ImportError:  # ------------------------------------------------ fallback
    THEME = "fallback"
    BG, FG, FG_DIM, FONT = "#15171c", "#d9dce3", "#7a8294", "Monospace"

    def code_line(parts, font_size=28):
        items = [Text(s, font=FONT, color=c, font_size=font_size) for s, c in parts]
        return VGroup(*items).arrange(RIGHT, buff=0.06, aligned_edge=DOWN)

    def fit_width(m, max_width=None):
        max_width = max_width or (config.frame_width - 1.6)
        if m.width > max_width:
            m.set_width(max_width)
        return m

    def starfield(n=50, seed=0):
        rng = np.random.default_rng(seed)
        dots = VGroup()
        for _ in range(n):
            p = np.array([rng.uniform(-7, 7), rng.uniform(-4, 4), 0])
            dots.add(Dot(p, radius=float(rng.uniform(0.008, 0.025)),
                         color=WHITE).set_opacity(float(rng.uniform(0.15, 0.6))))
        return dots

    class BufferChrome(VGroup):
        def __init__(self, filename="x.tex", mode="LaTeX", position="0%", tab=None):
            super().__init__()
            w, h = config.frame_width, config.frame_height
            top = Rectangle(width=w, height=0.45, stroke_width=0, fill_color="#0d0f13",
                            fill_opacity=1).move_to([0, h / 2 - 0.225, 0])
            bot = Rectangle(width=w, height=0.45, stroke_width=0, fill_color="#0d0f13",
                            fill_opacity=1).move_to([0, -h / 2 + 0.225, 0])
            tl = Text(tab or filename, font=FONT, font_size=16, color=FG_DIM)
            tl.move_to(top).to_edge(LEFT, buff=0.4)
            bl = Text(f"-:---  {filename}    {position}    ({mode})", font=FONT,
                      font_size=15, color=FG_DIM)
            bl.move_to(bot).to_edge(LEFT, buff=0.4)
            self.add(top, bot, tl, bl)

# Our own TeX template (independent of the theme module): amsmath + amssymb
_TPL = TexTemplate()
_TPL.add_to_preamble(r"\usepackage{amsmath,amssymb}")
MathTex.set_default(tex_template=_TPL)
Tex.set_default(tex_template=_TPL)

# --------------------------------------------------------------------------
# Layout constants (clear of the chrome bars)
# --------------------------------------------------------------------------
TOP_Y = config.frame_height / 2 - 0.9
BOT_Y = -config.frame_height / 2 + 0.75
LEFT_X = -config.frame_width / 2 + 0.8
RIGHT_X = config.frame_width / 2 - 0.8
CONTENT_MAX_WIDTH = RIGHT_X - LEFT_X - 0.4

# --------------------------------------------------------------------------
# Narration timing
# --------------------------------------------------------------------------
Cue = namedtuple("Cue", "start end text")


def _find_srt():
    cands = [os.environ.get("WARP_SRT")]
    names = ["positive_mass_warp_drives.srt", "positive_warp.srt"]
    for name in names:
        try:
            cands.append(Path(__file__).with_name(name))
        except NameError:
            pass
        cands += [Path.cwd() / name,
                  Path(f"~/Music/{name}").expanduser(),
                  Path(f"/mnt/user-data/uploads/{name}")]
    for c in cands:
        if c and Path(c).exists():
            return Path(c)
    raise FileNotFoundError(
        "positive_mass_warp_drives.srt not found (set WARP_SRT=/path/to/file)")


def _load_cues(path):
    block = re.compile(
        r"(\d+)\s*\n(\d\d):(\d\d):(\d\d),(\d\d\d)\s*-->\s*(\d\d):(\d\d):(\d\d),(\d\d\d)"
        r"\s*\n(.*?)(?=\n\s*\n|\Z)", re.S)
    sec = lambda h, m, s, ms: int(h) * 3600 + int(m) * 60 + int(s) + int(ms) / 1000
    cues = {}
    text = Path(path).read_text(encoding="utf-8").replace("\r\n", "\n")
    for m in block.finditer(text.strip() + "\n\n"):
        g = m.groups()
        cues[int(g[0])] = Cue(sec(*g[1:5]), sec(*g[5:9]), " ".join(g[9].split()))
    return cues


CUES = _load_cues(_find_srt())
TOTAL_DURATION = max(c.end for c in CUES.values())

# scene name -> first cue.  A scene runs from the start of its first cue to the
# start of the next scene's first cue (W0 starts at t = 0).
PLAN = [
    ("W0", 1),
    ("W1", 8),
    ("W2", 13),
    ("W3", 22),
    ("W4", 30),
    ("W5", 37),
    ("W6", 49),
    ("W7", 60),
    ("W8", 67),
    ("W8_1", 72),
    ("W9", 83),
    ("W10", 96),
    ("W10_1", 101),
    ("W11", 107),
    ("W11_1", 114),
]
START, END = {}, {}
for _i, (_n, _c) in enumerate(PLAN):
    START[_n] = 0.0 if _i == 0 else CUES[_c].start
for _i, (_n, _c) in enumerate(PLAN):
    END[_n] = START[PLAN[_i + 1][0]] if _i + 1 < len(PLAN) else TOTAL_DURATION
ALL_SCENES = [n for n, _ in PLAN]


def chrome_for(position, tab="warp_drives.tex"):
    return BufferChrome(filename=tab, mode="LaTeX/Preview", position=position, tab=tab)


def audio_pct(t):
    return f"{round(100 * t / TOTAL_DURATION)}%"


def place_header(h, max_width=None):
    fit_width(h, max_width)
    h.to_edge(UP, buff=1.0).to_edge(LEFT, buff=0.8)
    return h


def clamp_width(m, max_width=CONTENT_MAX_WIDTH):
    if m.width > max_width:
        m.set_width(max_width)
    return m


class SyncedScene(Scene):
    AUDIO_START = 0.0
    AUDIO_END = None
    STARS = None            # (count, seed) -> starfield backdrop

    # -- lifecycle ---------------------------------------------------------
    def setup(self):
        super().setup()
        self.camera.background_color = BG
        self._late, self._persist = [], []
        if self.STARS:
            stars = starfield(*self.STARS)
            self.add(stars)
            self._persist.append(stars)
        chrome = chrome_for(audio_pct(self.AUDIO_START))
        self.add(chrome)
        self._persist.append(chrome)

    def tear_down(self):
        super().tear_down()
        span = (self.AUDIO_END - self.AUDIO_START) if self.AUDIO_END else self.time
        late = ", ".join(f"cue {c} (+{d:.2f}s)" for c, d in self._late) or "none"
        print(f"[sync] {type(self).__name__}: clip {self.time:.2f}s / audio {span:.2f}s "
              f"| late beats: {late}")

    # -- timing ------------------------------------------------------------
    def sync(self, t, tag=None):
        dt = (t - self.AUDIO_START) - self.time
        if dt > 1e-6:
            self.wait(dt)
        elif dt < -0.12 and tag is not None:
            self._late.append((tag, -dt))

    def at(self, n, *anims, offset=0.0, **kw):
        """Wait for the start of cue n (+offset) then play anims."""
        self.sync(CUES[n].start + offset, tag=n)
        if anims:
            self.play(*anims, **kw)

    def frac(self, n, f, *anims, **kw):
        """Wait for a fraction f (0..1) of cue n's duration, then play anims."""
        c = CUES[n]
        self.sync(c.start + f * (c.end - c.start), tag=f"{n}@{f:g}")
        if anims:
            self.play(*anims, **kw)

    def finish(self, fade=0.4, keep=()):
        """Fade everything out except persistent chrome and `keep`."""
        t_end = self.AUDIO_END
        self.sync(t_end - fade - 0.05)
        objs = [m for m in self.mobjects
                if m not in self._persist and m not in keep and not isinstance(m, ValueTracker)]
        for o in objs:
            for sub in o.get_family():
                sub.clear_updaters()
        if objs:
            self.play(FadeOut(*objs), run_time=fade)
        self.sync(t_end)

    def snap(self, label):
        if os.environ.get("SNAP"):
            os.makedirs("snaps", exist_ok=True)
            self.renderer.update_frame(self)
            self.renderer.camera.get_image().save(f"snaps/{type(self).__name__}_{label}.png")

    def clear_content(self, *keep, run_time=0.4):
        """Fade out everything on screen except chrome, the header and `keep`."""
        objs = [m for m in self.mobjects
                if m not in self._persist and m not in keep and not isinstance(m, ValueTracker)]
        if objs:
            self.play(FadeOut(*objs), run_time=run_time)


# --------------------------------------------------------------------------
# Small building blocks (shared with metriplectic_integration.py)
# --------------------------------------------------------------------------
def hdr(text, size=34, kind="subsection"):
    h = code_line([("\\" + kind, BLUE), ("{", FG_DIM), (text, PURPLE), ("}", FG_DIM)],
                  font_size=size)
    return place_header(h)


def note(text, size=20, color=GREY_B, **kw):
    return Text(text, font_size=size, color=color, line_spacing=0.9, **kw)


def tex(s, size=34, color=None, **kw):
    m = MathTex(s, font_size=size, **kw)
    if color is not None:
        m.set_color(color)
    return m


def chip(label, color=BLUE, size=22, dashed=False, fill=0.0):
    t = Text(label, font_size=size)
    box = RoundedRectangle(corner_radius=0.12, width=t.width + 0.5, height=t.height + 0.38,
                           color=color, fill_color=color, fill_opacity=fill)
    if dashed:
        box = DashedVMobject(box, num_dashes=40)
    t.move_to(box.get_center())
    return VGroup(box, t)


def card(lines, color=BLUE, size=20, width=None, line_spacing=0.9):
    t = Text(lines, font_size=size, line_spacing=line_spacing)
    w = width or t.width + 0.5
    box = RoundedRectangle(corner_radius=0.12, width=w, height=t.height + 0.4, color=color)
    t.move_to(box.get_center())
    return VGroup(box, t)


def at_left(m, y, x=LEFT_X):
    """Place m with its left edge at x and its centre line at y."""
    m.move_to([x, y, 0], aligned_edge=LEFT)
    return m


def eq(s, y, size=32, color=None, x=LEFT_X, maxw=12.2):
    """Left-aligned, width-clamped equation line."""
    m = tex(s, size, color)
    clamp_width(m, maxw)
    return at_left(m, y, x)


def tick():
    return Text("✓", font_size=30, color=GREEN)


def cross():
    return Text("✗", font_size=30, color=RED)


# --------------------------------------------------------------------------
# Warp-drive-specific palette and visual helpers
# --------------------------------------------------------------------------
C_ADM = BLUE       # ADM metric, lapse, shift, extrinsic curvature
C_POS = GREEN      # positive energy, WEC satisfied, subluminal loophole
C_NEG = RED        # negative energy, WEC / NEC violation
C_SRC = ORANGE     # rhomboidal source, potential, charge distribution
C_RAY = PURPLE     # null geodesics, Raychaudhuri, light cones
C_CURV = TEAL      # spatial curvature (3)R, matter shell


def maybe_image(env_name, default_stem, width, placeholder_text):
    """ImageMobject if the file exists, otherwise a dashed placeholder frame."""
    cands = []
    if os.environ.get(env_name):
        cands.append(Path(os.environ[env_name]))
    exts = ["", ".png", ".jpg", ".jpeg"]
    bases = [Path("."), Path("results"), Path("../../LaTeX/Axiom/text/part_3")]
    try:
        script_dir = Path(__file__).parent
        bases += [script_dir, script_dir / "results", script_dir / "../text/part_3"]
    except NameError:
        pass
    for b in bases:
        for ext in exts:
            cands.append(b / f"{default_stem}{ext}")
    for c in cands:
        if c and c.exists() and c.is_file():
            im = ImageMobject(str(c))
            im.set_width(width)
            return im
    box = DashedVMobject(
        RoundedRectangle(corner_radius=0.12, width=width, height=width * 0.62,
                         color=GREY_B), num_dashes=60)
    t = note(placeholder_text, 20, GREY_B)
    clamp_width(t, width - 0.5)
    t.move_to(box.get_center())
    return VGroup(box, t)


def adm_stack(center, n_slices=3):
    """Schematic stack of 3D spacelike hypersurfaces evolving in time."""
    slices = VGroup()
    for i in range(n_slices):
        y = (i - (n_slices - 1) / 2) * 0.95
        poly = Polygon(
            [-1.7, y - 0.25, 0], [1.1, y - 0.25, 0],
            [1.7, y + 0.25, 0], [-1.1, y + 0.25, 0],
            color=C_ADM, stroke_width=2.5, fill_color=C_ADM, fill_opacity=0.12
        )
        slices.add(poly)
    p0 = np.array([0.0, -0.95, 0.0])
    p1_norm = np.array([0.0, 0.0, 0.0])
    p1_shift = np.array([0.75, 0.0, 0.0])
    n_arr = Arrow(p0, p1_norm, buff=0, color=YELLOW, stroke_width=4, max_tip_length_to_length_ratio=0.18)
    s_arr = Arrow(p1_norm, p1_shift, buff=0, color=C_SRC, stroke_width=4, max_tip_length_to_length_ratio=0.22)
    n_lab = tex(r"N\,dt", 24, YELLOW).next_to(n_arr, LEFT, buff=0.1)
    s_lab = tex(r"N^i dt", 24, C_SRC).next_to(s_arr, UP, buff=0.08)
    t_lab = tex(r"\Sigma_t", 24, C_ADM).next_to(slices[1], RIGHT, buff=0.15)
    grp = VGroup(slices, n_arr, s_arr, n_lab, s_lab, t_lab).move_to(center)
    return grp


def rhomboid_config(center, scale=0.82):
    """
    Exact 7-rhomboid configuration in the (x, z) plane (y = 0) from the
    parameter table:
      i=1: (beta=1, xi=-1, alpha=+25)  and mirror (-1, -1)
      i=2: (beta=2, xi= 0, alpha=-25)  and mirror (-2,  0)
      i=3: (beta=1, xi= 1, alpha=-25)  and mirror (-1,  1)
      i=4: (beta=0, xi= 2, alpha=+50)  (on-axis)
      L_x = 1, L_z = 1/8 (drawn with L_z slightly widened for visibility)
    """
    ax = Axes(
        x_range=[-3.4, 3.4, 1], y_range=[-2.0, 3.0, 1],
        x_length=6.0 * scale, y_length=4.4 * scale,
        axis_config={"include_tip": True, "include_numbers": False, "stroke_width": 2, "color": GREY_B}
    )
    ax.move_to(center)
    xl = tex("x", 24, GREY_B).next_to(ax.x_axis.get_end(), RIGHT, buff=0.1)
    zl = tex("z", 24, GREY_B).next_to(ax.y_axis.get_end(), UP, buff=0.1)

    lx, lz = 0.85, 0.22  # elongated L_x >> L_z
    params = [
        (1, -1, +25), (-1, -1, +25),
        (2,  0, -25), (-2,  0, -25),
        (1,  1, -25), (-1,  1, -25),
        (0,  2, +50),
    ]
    rhombs = VGroup()
    for bx, xi, alpha in params:
        col = C_POS if alpha > 0 else C_NEG
        pts = [
            ax.c2p(bx + lx, xi),
            ax.c2p(bx, xi + lz),
            ax.c2p(bx - lx, xi),
            ax.c2p(bx, xi - lz),
        ]
        poly = Polygon(*pts, color=col, stroke_width=2.5, fill_color=col, fill_opacity=0.45)
        rhombs.add(poly)

    # 45-degree centroid guide lines
    d1 = DashedLine(ax.c2p(0, 2), ax.c2p(2.2, -0.2), color=YELLOW, stroke_width=2)
    d2 = DashedLine(ax.c2p(0, 2), ax.c2p(-2.2, -0.2), color=YELLOW, stroke_width=2)
    ang = tex(r"45^\circ", 20, YELLOW).move_to(ax.c2p(0.55, 2.35))
    return VGroup(ax, xl, zl, d1, d2, rhombs, ang)


def param_table(center):
    """Clean Manim table for the rhomboidal source parameters in W6."""
    header_color = YELLOW
    rows = [
        ("i",        ["1",   "2",   "3",   "4"]),
        (r"\beta_i", ["1",   "2",   "1",   "0"]),
        (r"\xi_i",   ["-1",  "0",   "1",   "2"]),
        (r"\alpha_i",["25", "-25", "-25",  "50"]),
    ]
    g = VGroup()
    col_x = [-2.2, -0.8, 0.4, 1.6, 2.8]
    row_y = [1.55, 1.0, 0.45, -0.1]
    for r_idx, (sym, vals) in enumerate(rows):
        y = row_y[r_idx]
        c = header_color if r_idx == 0 else FG
        g.add(tex(sym, 26, c).move_to([col_x[0], y, 0]))
        for c_idx, v in enumerate(vals):
            vc = C_POS if (r_idx == 3 and not v.startswith("-")) else (C_NEG if r_idx == 3 else c)
            g.add(tex(v, 26, vc).move_to([col_x[c_idx + 1], y, 0]))

    # Horizontal divider lines
    for y in [1.28, 0.72, 0.18, -0.4]:
        g.add(Line([-2.8, y, 0], [3.4, y, 0], color=GREY_B, stroke_width=1.5))
    g.add(Line([-1.5, 1.85, 0], [-1.5, -0.4, 0], color=GREY_B, stroke_width=1.5))

    # Scalar parameters underneath
    scalars = [
        (r"L_x = 1,\qquad L_z = \tfrac{1}{8}", -0.82),
        (r"W = v / N_z(0,0,0),\qquad v = 1", -1.32),
        (r"Q_{\max} = 1,\qquad Q_{\min} = \tfrac{1}{4}", -1.82),
    ]
    for s, y in scalars:
        g.add(tex(s, 26, TEAL).move_to([0.3, y, 0]))

    frame = RoundedRectangle(corner_radius=0.14, width=6.8, height=4.35, color=C_SRC, stroke_width=2)
    frame.move_to([0.3, -0.1, 0])
    out = VGroup(frame, g).move_to(center)
    return out


def light_cone(origin, tilt_deg=0.0, scale=0.7, color=C_RAY):
    """A 2D spacetime light cone (t vertical, x horizontal) tilted by tilt_deg."""
    rad = math.radians(tilt_deg)
    a_left = math.radians(135) - rad
    a_right = math.radians(45) - rad
    p0 = np.array(origin, dtype=float)
    pl = p0 + scale * np.array([math.cos(a_left), math.sin(a_left), 0.0])
    pr = p0 + scale * np.array([math.cos(a_right), math.sin(a_right), 0.0])
    tri = Polygon(p0, pl, pr, color=color, stroke_width=2.5, fill_color=color, fill_opacity=0.22)
    wl = Arrow(p0, p0 + scale * 0.9 * np.array([math.sin(rad), math.cos(rad), 0.0]),
               buff=0, color=YELLOW, stroke_width=3, max_tip_length_to_length_ratio=0.22)
    return VGroup(tri, wl)


# ==========================================================================
# W0 -- title card, outline, warp drive concept, WEC   (cues 1-7)
# ==========================================================================
class W0(SyncedScene):
    AUDIO_START, AUDIO_END = START["W0"], END["W0"]
    STARS = (45, 7)

    def construct(self):
        # cue 1-2: title card + outline bullet points appearing one by one
        title = code_line([
            ("\\section", BLUE), ("{", FG_DIM),
            ("Positive Mass Warp Drives and their Critiques", PURPLE), ("}", FG_DIM)
        ], font_size=26)
        fit_width(title)
        title.to_edge(UP, buff=1.0).to_edge(LEFT, buff=0.8)
        self.at(1, Write(title), run_time=1.0)

        outline_items = [
            "1.  Introduction",
            "2.  Scope",
            "3.  Lentz Warp Drives",
            "4.  Violations of the Weak Energy Condition",
            "5.  Generalizing Superluminal Warp Drives",
            "6.  Subluminal Warp Drives",
        ]
        bullets = VGroup(*[
            Text(item, font_size=26, color=FG) for item in outline_items
        ]).arrange(DOWN, aligned_edge=LEFT, buff=0.34).move_to([-0.6, -0.35, 0])
        self.at(2, LaggedStart(*[FadeIn(b, shift=RIGHT * 0.2) for b in bullets], lag_ratio=0.35),
                run_time=4.8)
        self.snap("outline")

        # cue 3: warp drive concept — contracting space in front, expanding behind
        self.at(3, FadeOut(bullets), run_time=0.5)
        ax = Axes(x_range=[-4, 4, 1], y_range=[-1.5, 1.5, 1], x_length=9.0, y_length=2.8,
                  axis_config={"include_tip": False, "include_numbers": False, "stroke_width": 2})
        ax.move_to([0, 0.35, 0])
        # Schematic expansion/contraction wave (Alcubierre-style expansion theta)
        curve = ax.plot(lambda x: -1.1 * x * math.exp(-0.65 * x * x), x_range=[-4, 4],
                        color=C_ADM, stroke_width=4)
        ship = Dot(ax.c2p(0, 0), radius=0.12, color=YELLOW)
        lbl_exp = note("expanding space\n(behind)", 20, C_POS).move_to([-3.2, 1.55, 0])
        lbl_con = note("contracting space\n(in front)", 20, C_SRC).move_to([3.2, -0.95, 0])
        lbl_cap = note("apparent faster-than-light travel via local spacetime geometry", 22, GREY_B)
        lbl_cap.move_to([0, -2.15, 0])
        self.play(Create(ax), Create(curve), FadeIn(ship), run_time=1.8)
        self.frac(3, 0.5, FadeIn(lbl_exp), FadeIn(lbl_con), FadeIn(lbl_cap), run_time=1.0)

        # cue 4-5: Weak Energy Condition (WEC) with highlights on T_{\mu\nu} and u^\mu
        self.at(4, *[FadeOut(m) for m in [ax, curve, ship, lbl_exp, lbl_con, lbl_cap]], run_time=0.5)
        obs = chip("severe physical obstacle: the Weak Energy Condition (WEC)", C_NEG, 26, fill=0.08)
        obs.move_to([0, 1.55, 0])
        clamp_width(obs)
        self.play(FadeIn(obs, shift=UP * 0.15), run_time=0.8)

        wec = MathTex(r"T_{\mu\nu}", r"u^{\mu}", r"u^{\nu}", r"\geq 0", font_size=68).move_to([0, 0.0, 0])
        wec[0].set_color(C_SRC)
        wec[1].set_color(C_ADM)
        wec[2].set_color(C_ADM)
        wec[3].set_color(C_POS)
        b_t = SurroundingRectangle(wec[0], color=C_SRC, buff=0.12, corner_radius=0.08)
        b_u = SurroundingRectangle(VGroup(wec[1], wec[2]), color=C_ADM, buff=0.12, corner_radius=0.08)
        lt = note("stress-energy tensor", 22, C_SRC).next_to(b_t, DOWN, buff=0.35).shift(LEFT * 0.9)
        lu = note("timelike four-velocity", 22, C_ADM).next_to(b_u, DOWN, buff=0.35).shift(RIGHT * 0.9)
        self.at(5, Write(wec), run_time=1.3)
        self.frac(5, 0.42, Create(b_t), FadeIn(lt), run_time=0.9)
        self.frac(5, 0.72, Create(b_u), FadeIn(lu), run_time=0.9)
        self.snap("wec")

        # cue 6: exotic matter with negative energy density
        ex = chip("violating WEC  →  exotic matter  (negative energy density)", C_NEG, 24, fill=0.1)
        ex.move_to([0, -2.35, 0])
        clamp_width(ex)
        self.at(6, FadeIn(ex, shift=UP * 0.15), run_time=0.8)

        # cue 7: surge of research into positive-energy warp drives
        q = chip("Can a warp drive satisfy WEC everywhere?", C_POS, 28, fill=0.1)
        q.move_to([0, -2.35, 0])
        self.at(7, FadeOut(ex), FadeIn(q, shift=UP * 0.15), run_time=0.9)
        self.finish()


# ==========================================================================
# W1 -- scope  (cues 8-12)
# ==========================================================================
class W1(SyncedScene):
    AUDIO_START, AUDIO_END = START["W1"], END["W1"]

    def construct(self):
        header = hdr("Scope")
        self.at(8, Write(header), run_time=0.6)

        steps = [
            ("1.  Original Lentz warp drive", "positive-energy, superluminal geometry", C_ADM),
            ("2.  Celmaster & Rubin critique", "why the Lentz geometry still violates WEC", C_NEG),
            ("3.  General no-go theorems", "curl-free identity & Raychaudhuri equation", C_RAY),
            ("4.  Subluminal warp drives", "spatial curvature avoids WEC violation", C_POS),
        ]
        cards = VGroup(*[
            card(f"{t}\n{sub}", col, 22, 10.6) for t, sub, col in steps
        ]).arrange(DOWN, buff=0.28).move_to([0, -0.25, 0])

        # cue 8-9: Lentz warp drive
        self.sync(CUES[8].start + 0.8)
        self.play(FadeIn(cards[0], shift=UP * 0.15), run_time=0.8)
        self.at(9, Indicate(cards[0], color=YELLOW, scale_factor=1.02), run_time=0.7)
        # cue 10: Celmaster & Rubin
        self.at(10, FadeIn(cards[1], shift=UP * 0.15), run_time=0.8)
        # cue 11: curl-free identity & Raychaudhuri
        self.at(11, FadeIn(cards[2], shift=UP * 0.15), run_time=0.8)
        # cue 12: subluminal warp drives
        self.at(12, FadeIn(cards[3], shift=UP * 0.15), run_time=0.8)
        self.snap("scope")
        self.finish()


# ==========================================================================
# W2 -- ADM formulation, N=1, flat slices, K_ij, Eulerian E   (cues 13-21)
# ==========================================================================
class W2(SyncedScene):
    AUDIO_START, AUDIO_END = START["W2"], END["W2"]

    def construct(self):
        header = hdr("Lentz Warp Drive")
        # cue 13-14: ADM decomposition + metric
        self.at(13, Write(header), run_time=0.6)
        stack = adm_stack([3.9, -0.35, 0])
        adm_lbl = note("ADM 3+1 decomposition", 24, C_ADM).move_to([3.9, 1.85, 0])
        metric = eq(
            r"ds^2 = -\left(N^2 - N^i N_i\right)dt^2 - 2 N_i\,dx^i\,dt + h_{ij}\,dx^i\,dx^j",
            1.45, 32, FG, maxw=7.6
        )
        self.at(14, Create(stack), FadeIn(adm_lbl), Write(metric), run_time=1.8)

        # cue 15: lapse function N
        d1 = eq(r"N:\ \text{lapse function}", 0.25, 28, YELLOW, maxw=7.2)
        self.at(15, Write(d1), run_time=0.7)
        # cue 16: shift vector N^i
        d2 = eq(r"N^i:\ \text{shift vector (coordinate drag)}", -0.55, 28, C_SRC, maxw=7.2)
        self.at(16, Write(d2), run_time=0.9)
        # cue 17: induced spatial metric h_ij
        d3 = eq(r"h_{ij}:\ \text{induced spatial metric}", -1.35, 28, C_ADM, maxw=7.2)
        self.at(17, Write(d3), run_time=0.9)
        self.snap("adm")

        # cue 18-19: N = 1, h_ij = delta_ij
        self.at(18, *[FadeOut(m) for m in [stack, adm_lbl, d1, d2, d3]], run_time=0.45)
        simp = chip("Alcubierre / Lentz simplification", YELLOW, 24, fill=0.08).move_to([0, 0.35, 0])
        c1 = tex(r"N = 1", 46, YELLOW).move_to([-2.8, -0.85, 0])
        c2 = tex(r"h_{ij} = \delta_{ij}", 46, C_ADM).move_to([2.4, -0.85, 0])
        c2n = note("flat spatial slices", 22, C_ADM).next_to(c2, DOWN, buff=0.25)
        self.play(FadeIn(simp), Write(c1), run_time=1.0)
        self.at(19, Write(c2), FadeIn(c2n), run_time=0.9)

        # cue 20: extrinsic curvature K_ij
        self.at(20, *[FadeOut(m) for m in [metric, simp, c1, c2, c2n]], run_time=0.45)
        k_eq = eq(r"K_{ij} = \frac{1}{2}\left(\partial_i N_j + \partial_j N_i\right)", 1.5, 42, C_ADM)
        k_n = note("extrinsic curvature = symmetrized gradient of shift vector", 22, GREY_B)
        at_left(k_n, 0.72)
        self.play(Write(k_eq), FadeIn(k_n), run_time=1.5)

        # cue 21: Hamiltonian constraint -> Eulerian energy density E and trace K
        e_eq = eq(r"E = \frac{1}{16\pi}\left(K^2 - K_{ij} K^{ij}\right)", -0.55, 44, YELLOW)
        e_n = note("Eulerian energy density (from the Hamiltonian constraint)", 22, YELLOW)
        at_left(e_n, -1.35)
        tr_eq = eq(r"K = \delta^{ij} K_{ij} = \nabla \cdot \mathbf{N}", -2.35, 36, C_POS)
        self.at(21, Write(e_eq), FadeIn(e_n), run_time=1.8)
        self.frac(21, 0.65, Write(tr_eq), run_time=1.2)
        self.snap("eulerian")
        self.finish()


# ==========================================================================
# W3 -- Lentz hyperbolic PDE, phi_L claim, Celmaster-Rubin   (cues 22-29)
# ==========================================================================
class W3(SyncedScene):
    AUDIO_START, AUDIO_END = START["W3"], END["W3"]

    def construct(self):
        header = hdr("Lentz Warp Drive")
        self.add(header)

        # cue 22: scalar potential phi-tilde satisfying hyperbolic PDE
        pde = eq(
            r"\partial_x^2 \tilde{\phi} + \partial_y^2 \tilde{\phi} - \frac{2}{v_h^2}\partial_z^2 \tilde{\phi} = \tilde{\rho}",
            1.5, 42, C_SRC
        )
        pden = note("hyperbolic PDE for scalar potential  φ̃   with rhomboidal source  ρ̃", 22, GREY_B)
        at_left(pden, 0.65)
        self.at(22, Write(pde), FadeIn(pden), run_time=2.0)

        # cue 23-24: Lentz defines phi_L, claims WEC satisfied numerically
        claim = card(
            "Lentz's claim:\n"
            "defines potential φ_L  →  numerical E ≥ 0  →  WEC satisfied",
            C_POS, 24, 10.8
        ).move_to([0, -0.7, 0])
        self.at(23, FadeIn(claim, shift=UP * 0.15), run_time=0.9)
        self.at(24, Indicate(claim, color=C_POS, scale_factor=1.03), run_time=0.8)

        # cue 25-26: Celmaster & Rubin critique: critical errors, WEC violated
        self.at(25, FadeOut(claim), run_time=0.4)
        crit = card(
            "Celmaster & Rubin critique:\n"
            "critical errors in Lentz's calculation",
            C_NEG, 26, 10.6
        ).move_to([0, -0.45, 0])
        self.play(FadeIn(crit, shift=UP * 0.15), run_time=0.8)

        viol = chip("E is NOT everywhere positive  →  WEC violated", C_NEG, 26, fill=0.1)
        viol.move_to([0, -1.95, 0])
        self.at(26, FadeIn(viol, shift=UP * 0.15), FadeIn(cross().next_to(viol, RIGHT, buff=0.25)), run_time=0.9)

        # cue 27-29: phi_L is not a solution; modified phi_rh fails globally
        self.at(27, *[FadeOut(m) for m in [crit, viol]], run_time=0.4)
        # Also fade the stray cross if present
        self.clear_content(header, pde, pden, run_time=0.2)

        b1 = chip("φ_L is NOT a solution to Lentz's hyperbolic PDE", C_NEG, 26, fill=0.08)
        b1.move_to([0, -0.45, 0])
        self.play(FadeIn(b1, shift=UP * 0.15), run_time=0.8)

        b2 = chip("modified potential φ_rh solves the PDE almost everywhere", YELLOW, 25, fill=0.08)
        b2.move_to([0, -1.55, 0])
        self.at(28, FadeIn(b2, shift=UP * 0.15), run_time=0.8)

        b3 = note("yet no solution holds for all values of the coordinates", 24, C_NEG).move_to([0, -2.55, 0])
        self.at(29, FadeIn(b3), run_time=0.7)
        self.snap("critique_overview")
        self.finish()


# ==========================================================================
# W4 -- Hyperbolic PDE, gradient shift, Hessian, 3 conditions   (cues 30-36)
# ==========================================================================
class W4(SyncedScene):
    AUDIO_START, AUDIO_END = START["W4"], END["W4"]

    def construct(self):
        header = hdr("Hyperbolic Differential Equation", kind="subsubsection")
        self.at(30, Write(header), run_time=0.6)

        # cue 30: PDE + shift vector N = grad phi-tilde
        pde = eq(
            r"\partial_x^2 \tilde{\phi} + \partial_y^2 \tilde{\phi} - \frac{2}{v_h^2}\partial_z^2 \tilde{\phi} = \tilde{\rho}",
            1.65, 36, C_SRC
        )
        grad = eq(r"\mathbf{N} = \nabla \tilde{\phi}", 0.55, 44, C_ADM)
        grad_n = note("shift vector = spatial gradient of the potential", 22, GREY_B).next_to(grad, RIGHT, buff=0.7)
        self.sync(CUES[30].start + 0.8)
        self.play(Write(pde), run_time=1.2)
        self.frac(30, 0.55, Write(grad), FadeIn(grad_n), run_time=1.0)

        # cue 31-32: Hessian matrix K_ij = \partial_i \partial_j \tilde{\phi}
        hess = eq(r"K_{ij} = \partial_i \partial_j \tilde{\phi}", -0.65, 44, YELLOW)
        hess_n = note("extrinsic curvature = Hessian matrix of second derivatives", 22, YELLOW)
        at_left(hess_n, -1.45)
        self.at(31, Write(hess), run_time=1.0)
        self.at(32, FadeIn(hess_n), run_time=0.8)
        self.snap("hessian")

        # cue 33-36: three additional conditions
        self.at(33, *[FadeOut(m) for m in [pde, grad, grad_n, hess, hess_n]], run_time=0.45)
        t33 = note("three additional conditions for a unique solution:", 26, YELLOW).move_to([0, 1.9, 0])
        self.play(FadeIn(t33), run_time=0.6)

        # (1) Boundary condition
        c1_lbl = note("1.  Boundary condition:", 24, C_ADM)
        at_left(c1_lbl, 1.0)
        c1_eq = eq(r"\tilde{\phi} \to 0 \quad \text{as} \quad z \to -\infty", 0.35, 34, FG, x=LEFT_X + 0.5)
        self.at(34, FadeIn(c1_lbl), Write(c1_eq), run_time=1.1)

        # (2) Dimensional reduction
        c2_lbl = note("2.  Dimensional reduction  (requires x ↔ y symmetry):", 24, C_SRC)
        at_left(c2_lbl, -0.45)
        c2_eq1 = eq(
            r"s(x,y) = |x| + |y|,\qquad \tilde{\rho}(x,y,z) = \rho(s,z) = \rho(-s,z)",
            -1.1, 30, FG, x=LEFT_X + 0.5
        )
        c2_eq2 = eq(r"\tilde{\phi}(x,y,z) = \hat{\phi}\big(s(x,y),\,z\big)", -1.75, 30, FG, x=LEFT_X + 0.5)
        self.at(35, FadeIn(c2_lbl), Write(c2_eq1), run_time=1.6)
        self.frac(35, 0.55, Write(c2_eq2), run_time=1.2)

        # (3) Time dependence
        c3_lbl = note("3.  Time dependence  (warp velocity v along z):", 24, C_POS)
        at_left(c3_lbl, -2.5)
        c3_eq = eq(r"(x,y,z) \to (x,y,z - vt),\qquad \mathbf{v} = (0,0,v)", -3.1, 30, FG, x=LEFT_X + 0.5)
        self.at(36, FadeIn(c3_lbl), Write(c3_eq), run_time=1.3)
        self.snap("conditions")
        self.finish()


# ==========================================================================
# W5 -- Rhomboidal Source: properties, W, rho_rhomb, p_i, g_i   (cues 37-48)
# ==========================================================================
class W5(SyncedScene):
    AUDIO_START, AUDIO_END = START["W5"], END["W5"]

    def construct(self):
        header = hdr("Lentz's Rhomboidal Source", kind="subsubsection")
        self.at(37, Write(header), run_time=0.6)

        # cue 38-39: analytical rhomboidal source rho_rhomb
        intro = card(
            "Lentz provides only a plot of rhomboids in the y = 0 plane\n"
            "Celmaster & Rubin construct an analytical source  ρ_rhomb(s, z)",
            C_SRC, 24, 11.4
        ).move_to([0, 1.2, 0])
        self.at(38, FadeIn(intro, shift=UP * 0.15), run_time=0.9)
        self.at(39, Indicate(intro, color=YELLOW, scale_factor=1.02), run_time=0.7)

        # cue 40-41: central region properties
        p1 = chip("1.  N_z ≠ 0 and flat across central region", C_ADM, 24, fill=0.08)
        p2 = chip("2.  N_x = N_y = 0 over central region", C_ADM, 24, fill=0.08)
        props = VGroup(p1, p2).arrange(DOWN, buff=0.35).move_to([0, -0.65, 0])
        self.at(40, FadeIn(props[0], shift=UP * 0.15), run_time=0.7)
        self.at(41, FadeIn(props[1], shift=UP * 0.15), run_time=0.7)

        # cue 42: scale factor W = v / N_z(0,0,0)
        w_eq = tex(r"W = \frac{v}{N_z(0,0,0)}", 42, YELLOW).move_to([-2.4, -2.35, 0])
        w_n = note("synchronizes Eulerian observers\nwith the warp bubble", 20, YELLOW).next_to(w_eq, RIGHT, buff=0.5)
        self.at(42, Write(w_eq), FadeIn(w_n), run_time=1.2)

        # cue 43-45: rho_rhomb, Theta, p_i, g_i
        self.at(43, *[FadeOut(m) for m in [intro, props, w_eq, w_n]], run_time=0.45)
        e_rho = eq(
            r"\rho_{\text{rhomb}}(s,z) = W \sum_{i=1}^{4} \alpha_i\,\Theta\big(p_i(s,z)\big)\,g_i(s)",
            1.65, 36, C_SRC
        )
        self.play(Write(e_rho), run_time=1.6)

        th_n = note("Θ: Heaviside step function", 22, GREY_B)
        at_left(th_n, 0.85)
        self.at(44, FadeIn(th_n), run_time=0.6)

        e_p = eq(
            r"p_i(s,z) = L_x - \frac{L_x}{L_z}|z - \xi_i| - \big|\,|s| - \beta_i\,\big|",
            -0.05, 34, C_ADM
        )
        e_g = eq(
            r"g_i(s) = Q_{\min} + \left(Q_{\max} - Q_{\min}\right)(|s| - \beta_i)^2",
            -1.05, 34, C_POS
        )
        self.at(45, Write(e_p), run_time=1.6)
        self.frac(45, 0.55, Write(e_g), run_time=1.5)

        # cue 46-48: parameter definitions
        l1 = note("L_x, L_z : semi-lengths along x and z", 21, C_ADM)
        l2 = note("α_i : positive / negative weights", 21, C_SRC)
        l3 = note("β_i, ξ_i : centroids in (s, z)    |    Q_max, Q_min : charge densities", 21, C_POS)
        at_left(l1, -1.95)
        at_left(l2, -2.42)
        at_left(l3, -2.89)
        self.at(46, FadeIn(l1), run_time=0.7)
        self.at(47, FadeIn(l2), run_time=0.6)
        self.at(48, FadeIn(l3), run_time=0.8)
        self.snap("rhomb_eqs")
        self.finish()


# ==========================================================================
# W6 -- 4 constraints, 7 rhomboids, parameter table, Fig. 1   (cues 49-59)
# ==========================================================================
class W6(SyncedScene):
    AUDIO_START, AUDIO_END = START["W6"], END["W6"]

    def construct(self):
        header = hdr("Geometric Constraints & Parameters", kind="subsubsection")
        self.at(49, Write(header), run_time=0.6)

        # cue 50-55: four geometric constraints
        c1 = eq(r"1.\ \ L_x \gg L_z \quad (\text{elongated in } x,\ \text{narrow in } z)", 1.55, 30, C_ADM)
        c2 = eq(r"2.\ \ \theta = \arctan\!\left(\pm\frac{\Delta\beta}{\Delta\xi}\right) = \arctan\!\left(\pm\frac{1}{v_h}\right) = \pm 45^\circ\ \ (v_h=1)",
                0.55, 28, YELLOW)
        c3 = eq(r"3.\ \ \Delta\xi \geq L_z,\quad |\beta_i| \geq L_x\ \ (\text{no overlap})", -0.45, 30, C_SRC)
        c4 = eq(r"4.\ \ \sum_{i=1}^{4} \alpha_i = 0,\quad \alpha_i \neq 0 \quad (\text{zero total charge})", -1.45, 30, C_POS)

        self.at(50, Write(c1), run_time=1.2)
        self.at(51, Write(c2), run_time=1.8)
        self.at(52, Indicate(c2, color=YELLOW, scale_factor=1.02), run_time=0.9)
        self.at(53, Write(c3), run_time=1.0)
        self.at(54, Write(c4), run_time=1.2)
        self.at(55, Indicate(c4, color=C_POS, scale_factor=1.03), run_time=0.7)

        # cue 56-57: 7-rhomboid diagram (left) + parameter table (right)
        self.at(56, *[FadeOut(m) for m in [c1, c2, c3, c4]], run_time=0.45)
        diag = rhomboid_config([-3.3, -0.25, 0], scale=0.84)
        dlbl = note("180° symmetry  →  7 rhomboids total", 21, YELLOW).next_to(diag, DOWN, buff=0.18)
        self.play(Create(diag), FadeIn(dlbl), run_time=1.8)

        tbl = param_table([3.1, -0.2, 0])
        self.at(57, FadeIn(tbl, shift=LEFT * 0.2), run_time=1.1)
        self.snap("rhomb_table")

        # cue 58-59: unscaled source plot (Fig. 1)
        self.at(58, FadeOut(diag), FadeOut(dlbl), FadeOut(tbl), run_time=0.45)
        fig = maybe_image(
            "WARP_IMG_SRC", "Src_rhom", 7.4,
            "[ Fig. 1: Unscaled rhomboidal source  ρ̃_rhomb / W  at y = 0\n"
            "  set WARP_IMG_SRC or place Src_rhom.png in ../text/part_3/ ]"
        ).move_to([0, 0.05, 0])
        cap = note("unscaled rhomboidal source  ρ̃_rhomb / W   (y = 0, v = 1)", 22, C_SRC)
        cap.next_to(fig, DOWN, buff=0.25)
        self.play(FadeIn(fig), FadeIn(cap), run_time=1.0)
        m_note = note("matches Lentz Figure 1; parameter tweaks do not alter conclusions", 21, GREY_B)
        m_note.next_to(cap, DOWN, buff=0.18)
        self.at(59, FadeIn(m_note), run_time=0.8)
        self.finish()


# ==========================================================================
# W7 -- Lentz's potential phi_L, 2D Green's fn, N_z^L & N_x^L   (cues 60-66)
# ==========================================================================
class W7(SyncedScene):
    AUDIO_START, AUDIO_END = START["W7"], END["W7"]

    def construct(self):
        header = hdr("Lentz's Potential & Shift Vector", kind="subsubsection")
        self.at(60, Write(header), run_time=0.6)

        # cue 60: phi_L integral
        phi_eq = eq(
            r"\phi_L(x,y,z(t)) = \frac{1}{4 v_h}\int_{-\infty}^{\infty} dx'\,dz'\,"
            r"\Theta\!\left(z(t) - z' - \frac{1}{v_h}|x - x'|\right)\rho_{\text{rhomb}}(|x'|+|y|,\,z'(t))",
            1.45, 29, C_SRC
        )
        vh_n = note("with  z(t) = z − vt   and   v_h = 1", 21, GREY_B)
        at_left(vh_n, 0.55)
        self.sync(CUES[60].start + 0.8)
        self.play(Write(phi_eq), FadeIn(vh_n), run_time=2.0)

        # cue 61-62: 2D wave operator, ignores d_y^2
        op = eq(r"\partial_x^2 - \frac{1}{v_h^2}\partial_z^2 \quad (\text{2D wave operator})", -0.45, 34, C_ADM)
        miss = eq(r"\partial_y^2 \ \text{completely ignored!}", -1.3, 34, C_NEG)
        self.at(61, Write(op), run_time=1.2)
        self.at(62, Write(miss), run_time=0.9)

        # cue 63-64: breaks x <-> y symmetry -> does NOT solve 3D PDE
        sym = chip("φ_L is NOT symmetric under x ↔ y", C_NEG, 25, fill=0.08).move_to([-3.2, -2.4, 0])
        nosol = chip("φ_L does NOT solve the 3D hyperbolic PDE", C_NEG, 25, fill=0.12).move_to([3.0, -2.4, 0])
        clamp_width(VGroup(sym, nosol))
        self.at(63, FadeIn(sym, shift=UP * 0.15), run_time=0.9)
        self.at(64, FadeIn(nosol, shift=UP * 0.15), run_time=0.9)
        self.snap("phiL_bug")

        # cue 65-66: shift vector plots N_z^L and N_x^L on y=0
        self.at(65, *[FadeOut(m) for m in [phi_eq, vh_n, op, miss, sym, nosol]], run_time=0.45)
        fz = maybe_image(
            "WARP_IMG_NZ", "Nz_rhom", 5.8,
            "[ Fig. 2a: N_z^L  on  y = 0\n  place Nz_rhom.png in ../text/part_3/ ]"
        ).move_to([-3.3, 0.15, 0])
        fx = maybe_image(
            "WARP_IMG_NX", "Nx_rhom", 5.8,
            "[ Fig. 2b: N_x^L  on  y = 0\n  place Nx_rhom.png in ../text/part_3/ ]"
        ).move_to([3.3, 0.15, 0])
        lz = note("N_z^L  (y = 0)", 22, C_ADM).next_to(fz, DOWN, buff=0.22)
        lx = note("N_x^L  (y = 0)", 22, C_ADM).next_to(fx, DOWN, buff=0.22)
        self.play(FadeIn(fz), FadeIn(lz), FadeIn(fx), FadeIn(lx), run_time=1.3)

        sgn = note("closely matches Lentz's plots (aside from a harmless sign reversal in N_x^L)", 22, GREY_B)
        sgn.move_to([0, -2.75, 0])
        clamp_width(sgn)
        self.at(66, FadeIn(sgn), run_time=0.8)
        self.finish()


# ==========================================================================
# W8 -- E_L discontinuity at y=0, off-plane plot, WEC violated   (cues 67-71)
# ==========================================================================
class W8(SyncedScene):
    AUDIO_START, AUDIO_END = START["W8"], END["W8"]

    def construct(self):
        header = hdr("The Energy Density Discrepancy", kind="subsubsection")
        self.at(67, Write(header), run_time=0.6)

        # cue 67-68: |y| -> discontinuity in N_y at y=0 -> E_L undefined on y=0
        e1 = eq(r"\rho_{\text{rhomb}}(|x'| + |y|,\,z') \implies N_y \text{ discontinuous at } y = 0", 1.4, 32, C_SRC)
        e2 = eq(r"\partial_y^2 \phi_L,\ E_L \ \text{undefined on } y = 0", 0.3, 34, C_NEG)
        self.sync(CUES[67].start + 1.0)
        self.play(Write(e1), run_time=1.6)
        self.at(68, Write(e2), run_time=1.1)

        # cue 69-71: evaluate at y = 1e-6, gamma = 0.43 -> both positive & negative regions
        self.at(69, FadeOut(e1), FadeOut(e2), run_time=0.45)
        fe = maybe_image(
            "WARP_IMG_EL", "E_L_rhom", 6.8,
            "[ Fig. 3: Eulerian energy density E_L\n"
            "  at y = 1.0 × 10⁻⁶,  γ = 0.43\n"
            "  place E_L_rhom.png in ../text/part_3/ ]"
        ).move_to([-2.4, -0.1, 0])
        cap = note("y = 1.0 × 10⁻⁶,   γ = 0.43", 21, YELLOW).next_to(fe, DOWN, buff=0.22)
        self.play(FadeIn(fe), FadeIn(cap), run_time=1.2)

        verdict = card(
            "Result is unambiguous:\n\n"
            "E_L > 0  AND  E_L < 0\n\n"
            "WEC is VIOLATED",
            C_NEG, 24, 4.4
        ).move_to([3.85, 0.0, 0])
        self.at(70, FadeIn(verdict, shift=LEFT * 0.2), run_time=0.8)
        self.at(71, Indicate(verdict, color=C_NEG, scale_factor=1.05), run_time=0.9)
        self.snap("EL_plot")
        self.finish()


# ==========================================================================
# W8_1 -- Two compounding errors & infinite total energy   (cues 72-82)
# ==========================================================================
class W8_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["W8_1"], END["W8_1"]

    def construct(self):
        header = hdr("Why Did Lentz's Figure Look Positive?", kind="subsubsection")
        self.at(72, Write(header), run_time=0.6)

        q = note("Celmaster & Rubin identify two compounding errors:", 26, YELLOW).move_to([0, 1.85, 0])
        self.at(73, FadeIn(q), run_time=0.6)

        # cue 74-75: Error 1 — Eq. 17 assumes PDE holds -> sign error
        c1 = card(
            "Error 1:  Lentz's Equation 17 shortcut\n"
            "eliminates transverse derivatives assuming the 3D PDE holds",
            C_NEG, 22, 11.4
        ).move_to([0, 0.65, 0])
        eq17 = tex(r"\partial_x^2\phi + \partial_y^2\phi \;\stackrel{\text{FALSE}}{=}\; \frac{2}{v_h^2}\partial_z^2\phi + \rho",
                   36, C_NEG).move_to([0, -0.6, 0])
        c1n = note("false assumption  →  overall sign error  →  illusion of positive energy", 22, YELLOW)
        c1n.move_to([0, -1.65, 0])
        self.at(74, FadeIn(c1, shift=UP * 0.15), Write(eq17), run_time=1.8)
        self.at(75, FadeIn(c1n), run_time=0.9)

        # cue 76-78: Error 2 — Graphical artifact (gamma = 1 vs 0.43)
        self.at(76, *[FadeOut(m) for m in [c1, eq17, c1n]], run_time=0.45)
        c2 = card(
            "Error 2:  Graphical artifact (gamma correction)",
            C_SRC, 26, 10.6
        ).move_to([0, 0.85, 0])
        g1 = chip("γ = 1  (no correction):  negative pockets nearly invisible", GREY_B, 23).move_to([0, -0.45, 0])
        g2 = chip("γ = 0.43  (lowered γ):  negative pockets immediately revealed", C_NEG, 23, fill=0.1).move_to([0, -1.55, 0])
        self.play(FadeIn(c2, shift=UP * 0.15), run_time=0.7)
        self.at(77, FadeIn(g1, shift=UP * 0.15), run_time=0.9)
        self.at(78, FadeIn(g2, shift=UP * 0.15), run_time=0.9)

        # cue 79-82: 45-degree bands -> infinite total energy
        self.at(79, *[FadeOut(m) for m in [q, c2, g1, g2]], run_time=0.45)
        ax = Axes(x_range=[-3, 3, 1], y_range=[0, 3.5, 1], x_length=5.2, y_length=3.4,
                  axis_config={"include_tip": True, "include_numbers": False, "stroke_width": 2, "color": GREY_B})
        ax.move_to([-3.2, -0.35, 0])
        b_l = Line(ax.c2p(0, 0.4), ax.c2p(-2.7, 3.1), color=C_NEG, stroke_width=8)
        b_r = Line(ax.c2p(0, 0.4), ax.c2p(2.7, 3.1), color=C_NEG, stroke_width=8)
        ang = tex(r"45^\circ,\ z \to +\infty", 24, YELLOW).move_to([-3.2, 1.85, 0])
        self.play(Create(ax), Create(b_l), Create(b_r), FadeIn(ang), run_time=1.3)

        inf_eq = tex(r"\int_{\mathbb{R}^3} E_L \, d^3x = \infty", 44, C_NEG).move_to([3.0, 0.85, 0])
        self.at(80, Write(inf_eq), run_time=1.1)

        w1 = note("rhomboids were meant to cancel\nstray wave-cone branches", 21, GREY_B).move_to([3.0, -0.45, 0])
        w2 = note("broken x ↔ y symmetry kills\ncancellation off the y = 0 plane", 21, C_NEG).move_to([3.0, -1.75, 0])
        self.at(81, FadeIn(w1), run_time=0.8)
        self.at(82, FadeIn(w2), run_time=0.8)
        self.snap("infinite_energy")
        self.finish()


# ==========================================================================
# W9 -- No-Go Theorem for Curl-Free Flat-Slice Warp Drives   (cues 83-95)
# ==========================================================================
class W9(SyncedScene):
    AUDIO_START, AUDIO_END = START["W9"], END["W9"]

    def construct(self):
        header = hdr("No-Go Theorem: Curl-Free Flat Slices")
        self.at(83, Write(header), run_time=0.6)

        # cue 84-85: what if we fix the integral or use a rectangular source?
        q1 = chip("What if we fix Lentz's integral?", C_ADM, 26, fill=0.08).move_to([0, 1.15, 0])
        q2 = chip("Find a true symmetric 3D solution, or use a rectangular source?", C_SRC, 24, fill=0.08)
        q2.move_to([0, 0.05, 0])
        clamp_width(q2)
        self.at(84, FadeIn(q1, shift=UP * 0.15), run_time=0.7)
        self.at(85, FadeIn(q2, shift=UP * 0.15), run_time=0.8)

        # cue 86-87: NO localized curl-free warp drive on flat slices can satisfy WEC
        thm = card(
            "NO localized, curl-free warp drive on flat spatial slices\n"
            "can EVER satisfy the Weak Energy Condition",
            C_NEG, 26, 11.4
        ).move_to([0, -1.55, 0])
        self.at(86, FadeIn(thm, shift=UP * 0.15), run_time=0.9)
        pr = note("3-line proof from vector calculus:", 24, YELLOW).move_to([0, -2.75, 0])
        self.at(87, FadeIn(pr), run_time=0.7)

        # cue 88: Line 1 — Eulerian energy density
        self.at(88, *[FadeOut(m) for m in [q1, q2, thm, pr]], run_time=0.45)
        l1_tag = note("Line 1  (N = ∇φ,  K_ij = ∂_i ∂_j φ):", 21, C_ADM)
        at_left(l1_tag, 1.95)
        l1 = eq(
            r"16\pi E = \left(\nabla^2 \phi\right)^2 - \left(\partial_i \partial_j \phi\right)\left(\partial^i \partial^j \phi\right)",
            1.25, 36, FG
        )
        self.play(FadeIn(l1_tag), Write(l1), run_time=1.8)

        # cue 89-91: Line 2 — exact total divergence identity
        l2_tag = note("Line 2  (exact total divergence identity):", 21, YELLOW)
        at_left(l2_tag, 0.25)
        l2 = eq(
            r"16\pi E = \partial_i \Big[\left(\partial^i \phi\right)\nabla^2 \phi - \left(\partial_j \phi\right)\left(\partial^i \partial^j \phi\right)\Big] = \nabla \cdot \mathbf{V}",
            -0.45, 32, YELLOW
        )
        l2_n = note("product rule: third-derivative terms cancel identically", 20, GREY_B)
        at_left(l2_n, -1.12)
        self.at(89, FadeIn(l2_tag), Write(l2), run_time=2.0)
        self.at(90, FadeIn(l2_n), run_time=0.7)
        self.at(91, Indicate(l2, color=YELLOW, scale_factor=1.02), run_time=0.9)

        # cue 92-93: Line 3 — Gauss's Divergence Theorem
        l3_tag = note("Line 3  (Gauss's Divergence Theorem,  V → 0 at ∞):", 21, C_POS)
        at_left(l3_tag, -1.8)
        l3 = eq(
            r"16\pi \int_{\mathbb{R}^3} E \, d^3x = \oint_{S_\infty} \mathbf{V} \cdot d\mathbf{A} = 0",
            -2.55, 36, C_POS
        )
        self.at(92, FadeIn(l3_tag), Write(l3), run_time=2.0)
        self.at(93, Indicate(l3, color=C_POS, scale_factor=1.03), run_time=0.9)
        self.snap("divergence_proof")

        # cue 94-95: E > 0 anywhere => E < 0 somewhere else
        self.at(94, *[FadeOut(m) for m in [l1_tag, l1, l2_tag, l2, l2_n, l3_tag]], run_time=0.45)
        self.play(l3.animate.move_to([0, 1.35, 0]), run_time=0.7)
        conc = tex(r"E > 0\ \text{somewhere} \quad \Longrightarrow \quad E < 0\ \text{somewhere else}",
                   38, C_NEG).move_to([0, -0.1, 0])
        clamp_width(conc)
        self.play(Write(conc), run_time=1.2)
        esc = chip("No symmetry fix or source tweak can escape this theorem", C_NEG, 25, fill=0.1)
        esc.move_to([0, -1.6, 0])
        clamp_width(esc)
        self.at(95, FadeIn(esc, shift=UP * 0.15), run_time=0.8)
        self.finish()


# ==========================================================================
# W10 -- Generalizing Superluminal Warp Drives: NEC & Raychaudhuri (96-100)
# ==========================================================================
class W10(SyncedScene):
    AUDIO_START, AUDIO_END = START["W10"], END["W10"]

    def construct(self):
        header = hdr("Generalizing Superluminal Warp Drives")
        self.at(96, Write(header), run_time=0.6)

        # cue 96: drop curl-free or flat slices?
        q = card(
            "What if we drop curl-free shift vectors or flat spatial slices?\n"
            "Is negative energy required for ALL faster-than-light warp drives?",
            C_RAY, 24, 11.4
        ).move_to([0, 0.9, 0])
        self.sync(CUES[96].start + 0.8)
        self.play(FadeIn(q, shift=UP * 0.15), run_time=0.9)

        # cue 97: Santiago, Schuster, Visser (2022) -> Null Energy Condition (NEC)
        self.at(97, FadeOut(q), run_time=0.4)
        cite = note("Santiago, Schuster & Visser (2022): generic superluminal warp drives violate NEC",
                    22, YELLOW).move_to([0, 1.8, 0])
        clamp_width(cite)
        nec = MathTex(r"T_{\mu\nu}", r"k^{\mu}", r"k^{\nu}", r"\geq 0", font_size=62).move_to([0, 0.6, 0])
        nec[0].set_color(C_SRC)
        nec[1].set_color(C_RAY)
        nec[2].set_color(C_RAY)
        nec[3].set_color(C_POS)
        nk = note("for every null vector  k^μ", 22, C_RAY).next_to(nec, DOWN, buff=0.25)
        self.play(FadeIn(cite), Write(nec), FadeIn(nk), run_time=1.8)

        # cue 98: WEC => NEC by continuity
        imp = tex(r"\text{WEC} \;\Longrightarrow\; \text{NEC} \qquad \Longleftrightarrow \qquad \neg\text{NEC} \;\Longrightarrow\; \neg\text{WEC}",
                  32, C_NEG).move_to([0, -1.2, 0])
        clamp_width(imp)
        self.at(98, Write(imp), run_time=1.5)

        # cue 99-100: Raychaudhuri equation for null geodesic congruence
        self.at(99, *[FadeOut(m) for m in [cite, nec, nk, imp]], run_time=0.45)
        r_lbl = note("Raychaudhuri equation for a congruence of null geodesics (bundle of light rays):",
                     22, C_RAY).move_to([0, 1.75, 0])
        clamp_width(r_lbl)
        ray = MathTex(
            r"\frac{d\theta}{d\lambda}", r"=",
            r"-\frac{1}{2}\theta^2",
            r"-\sigma_{\mu\nu}\sigma^{\mu\nu}",
            r"+\omega_{\mu\nu}\omega^{\mu\nu}",
            r"-R_{\mu\nu} k^{\mu} k^{\nu}",
            font_size=44
        ).move_to([0, 0.25, 0])
        clamp_width(ray)
        ray[0].set_color(YELLOW)
        ray[2].set_color(C_ADM)
        ray[3].set_color(C_ADM)
        ray[4].set_color(GREY_B)
        ray[5].set_color(C_NEG)
        self.play(FadeIn(r_lbl), Write(ray), run_time=2.2)

        bundle = note("tracks how a bundle of light rays focuses or diverges through the warp bubble",
                      22, GREY_B).move_to([0, -1.35, 0])
        self.at(100, FadeIn(bundle), run_time=0.8)
        self.snap("raychaudhuri")
        self.finish()


# ==========================================================================
# W10_1 -- Raychaudhuri terms, focusing vs light-cone tilting   (cues 101-106)
# ==========================================================================
class W10_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["W10_1"], END["W10_1"]

    def construct(self):
        header = hdr("Generalizing Superluminal Warp Drives")
        self.add(header)

        ray = MathTex(
            r"\frac{d\theta}{d\lambda}", r"=",
            r"-\frac{1}{2}\theta^2",
            r"-\sigma_{\mu\nu}\sigma^{\mu\nu}",
            r"+\omega_{\mu\nu}\omega^{\mu\nu}",
            r"-R_{\mu\nu} k^{\mu} k^{\nu}",
            font_size=42
        ).move_to([0, 1.7, 0])
        clamp_width(ray)
        ray[0].set_color(YELLOW)
        ray[2].set_color(C_ADM)
        ray[3].set_color(C_ADM)
        ray[4].set_color(GREY_B)
        ray[5].set_color(C_NEG)
        self.add(ray)

        # cue 101: term definitions
        terms = VGroup(
            note("θ : expansion scalar     |     λ : affine parameter", 22, YELLOW),
            note("σ_μν : shear tensor      |     ω_μν = 0 : vorticity (hypersurface-orthogonal)", 22, C_ADM),
            note("R_μν : Ricci curvature tensor", 22, C_NEG),
        ).arrange(DOWN, aligned_edge=LEFT, buff=0.25).move_to([-0.5, -0.05, 0])
        self.at(101, LaggedStart(*[FadeIn(t, shift=RIGHT * 0.15) for t in terms], lag_ratio=0.35),
                run_time=2.4)

        # cue 102: Einstein field equations
        efe = tex(r"R_{\mu\nu} k^{\mu} k^{\nu} = 8\pi\, T_{\mu\nu} k^{\mu} k^{\nu}", 38, C_SRC)
        efe.move_to([0, -1.95, 0])
        self.at(102, Write(efe), run_time=1.4)

        # cue 103-104: minus signs -> NEC implies focusing only
        self.at(103, FadeOut(terms), run_time=0.4)
        self.play(efe.animate.move_to([0, 0.55, 0]), run_time=0.6)
        foc = chip("NEC holds  ⇒  dθ/dλ ≤ 0  (gravity can ONLY focus light rays)", C_POS, 25, fill=0.08)
        foc.move_to([0, -0.75, 0])
        clamp_width(foc)
        self.at(104, FadeIn(foc, shift=UP * 0.15), run_time=0.9)

        # cue 105-106: superluminal light-cone tilting past 45 deg -> repulsion -> NEC violated
        self.at(105, FadeOut(efe), FadeOut(foc), run_time=0.4)
        c_sub = light_cone([-3.6, -1.6, 0], tilt_deg=0.0, scale=1.55, color=C_POS)
        c_sup = light_cone([1.8, -1.6, 0], tilt_deg=55.0, scale=1.55, color=C_NEG)
        l_sub = note("flat space (45° cone)", 20, C_POS).move_to([-3.6, -2.35, 0])
        l_sup = note("superluminal wall (> 45° tilt)\nhorizon forces rays to diverge", 20, C_NEG).move_to([2.4, -2.45, 0])
        arr = Arrow([-1.5, -0.9, 0], [0.5, -0.9, 0], color=YELLOW, stroke_width=4)
        self.play(FadeIn(c_sub), FadeIn(l_sub), run_time=1.0)
        self.frac(105, 0.45, GrowArrow(arr), FadeIn(c_sup), FadeIn(l_sup), run_time=1.4)

        viol = chip("requires  R_μν k^μ k^ν < 0   ⇒   NEC & WEC VIOLATED", C_NEG, 25, fill=0.12)
        viol.move_to([0, 0.55, 0])
        clamp_width(viol)
        self.at(106, FadeIn(viol, shift=UP * 0.15), run_time=0.9)
        self.snap("lightcones")
        self.finish()


# ==========================================================================
# W11 -- Subluminal Loophole, Curved Slices, Bobrick/Fuchs   (cues 107-113)
# ==========================================================================
class W11(SyncedScene):
    AUDIO_START, AUDIO_END = START["W11"], END["W11"]

    def construct(self):
        header = hdr("Subluminal Warp Drives")
        self.at(107, Write(header), run_time=0.6)

        # cue 107-108: staying below the speed of light (v < c)
        loop = chip("One mathematically rigorous loophole:   v < c", C_POS, 30, fill=0.1)
        loop.move_to([0, 1.45, 0])
        self.sync(CUES[107].start + 0.8)
        self.play(FadeIn(loop, shift=UP * 0.15), run_time=0.8)

        nogo = note("no superluminal horizons  →  no-go theorems no longer apply", 24, GREY_B)
        nogo.move_to([0, 0.35, 0])
        self.at(108, FadeIn(nogo), run_time=0.8)

        # cue 109: curved spatial slices h_ij != delta_ij -> (3)R term
        curv = eq(r"h_{ij} \neq \delta_{ij} \quad \Longrightarrow \quad 16\pi E = {}^{(3)}R + K^2 - K_{ij} K^{ij}",
                  -0.85, 36, C_CURV)
        curv_n = note("(3)R : three-dimensional spatial Ricci scalar", 22, C_CURV)
        at_left(curv_n, -1.65)
        self.at(109, Write(curv), FadeIn(curv_n), run_time=1.8)

        # cue 110: positive (3)R outweighs negative extrinsic curvature -> E >= 0
        bal = tex(r"{}^{(3)}R > 0 \ \text{outweighs}\ K^2 - K_{ij}K^{ij} < 0 \quad \Longrightarrow \quad E \geq 0\ \text{everywhere}",
                  28, C_POS).move_to([0, -2.6, 0])
        clamp_width(bal)
        self.at(110, Write(bal), run_time=1.8)
        self.snap("ricci3")

        # cue 111: Bobrick & Martire (2021) — matter shell enclosing flat interior
        self.at(111, *[FadeOut(m) for m in [loop, nogo, curv, curv_n, bal]], run_time=0.45)
        outer = Circle(radius=1.85, color=C_CURV, stroke_width=4, fill_color=C_CURV, fill_opacity=0.28)
        inner = Circle(radius=1.05, color=C_POS, stroke_width=3, fill_color=BG, fill_opacity=1.0)
        shell_g = VGroup(outer, inner).move_to([-3.4, -0.2, 0])
        sh_lbl = note("ordinary matter shell\n(3)R > 0", 19, C_CURV).move_to([-3.4, 2.05, 0])
        in_lbl = note("flat interior\nh_ij = δ_ij", 18, C_POS).move_to([-3.4, -0.2, 0])
        bm = card(
            "Bobrick & Martire (2021):\n"
            "physical warp drive = shell of regular\n"
            "positive-energy matter enclosing a\n"
            "flat passenger interior",
            C_CURV, 22, 6.2
        ).move_to([2.6, 0.75, 0])
        self.play(FadeIn(shell_g), FadeIn(sh_lbl), FadeIn(in_lbl), FadeIn(bm, shift=LEFT * 0.2), run_time=1.4)

        # cue 112-113: Fuchs et al. / Applied Physics (2024)
        fuchs = card(
            "Fuchs et al. / Applied Physics (2024):\n"
            "explicit constant-velocity subluminal\n"
            "metric combining a stable matter shell\n"
            "with a shift vector  (E ≥ 0 everywhere)",
            C_POS, 22, 6.2
        ).move_to([2.6, -1.45, 0])
        self.at(112, FadeIn(fuchs, shift=UP * 0.15), run_time=0.7)
        self.at(113, Indicate(fuchs, color=C_POS, scale_factor=1.03), run_time=0.9)
        self.snap("subluminal_shell")
        self.finish()


# ==========================================================================
# W11_1 -- Physical hurdles, final takeaway, thanks   (cues 114-119)
# ==========================================================================
class W11_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["W11_1"], END["W11_1"]
    STARS = (40, 19)

    def construct(self):
        header = hdr("Remaining Physical Hurdles")
        self.at(114, Write(header), run_time=0.6)

        h1 = chip("1.  Cannot exceed the speed of light  (v < c)", C_SRC, 26, fill=0.08)
        h2 = chip("2.  Planetary-scale positive mass-energy required", C_SRC, 26, fill=0.08)
        h3 = chip("3.  Accelerating from rest without transient WEC violation is open", C_SRC, 25, fill=0.08)
        hurdles = VGroup(h1, h2, h3).arrange(DOWN, buff=0.45).move_to([0, 0.25, 0])
        clamp_width(hurdles)

        self.at(115, FadeIn(h1, shift=UP * 0.15), run_time=0.7)
        self.at(116, FadeIn(h2, shift=UP * 0.15), run_time=0.8)
        self.at(117, FadeIn(h3, shift=UP * 0.15), run_time=0.9)

        # cue 118: final takeaway
        self.at(118, FadeOut(hurdles), run_time=0.45)
        take = card(
            "Positive-mass warp drives are mathematically viable below light speed.\n\n"
            "True faster-than-light travel remains locked behind negative energy.",
            YELLOW, 25, 11.6
        ).move_to([0, 0.25, 0])
        self.play(FadeIn(take, shift=UP * 0.15), run_time=1.0)
        self.snap("takeaway")

        # cue 119: thank you
        self.at(119, FadeOut(take), run_time=0.35)
        ty = Text("Thank you for watching", font_size=44, color=FG).move_to([0, 0.2, 0])
        self.play(FadeIn(ty, shift=UP * 0.2), run_time=0.6)
        self.finish()