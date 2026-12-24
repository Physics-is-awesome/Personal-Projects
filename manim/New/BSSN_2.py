#!/usr/bin/env python3

"""
bssn_part2.py
================================================================================
Manim animation for "Developing Numerical General Relativity: Part 2, Vacuum
Kerr Black Hole (moving-puncture update)", synchronized to the narration track
(BSSN_2.srt).  Built on the same machinery as metriplectic_integration.py
(SyncedScene, cue-driven PLAN, Emacs-buffer chrome).

Render one scene at a time (each clip starts at self.time == 0):

    python3 -m manim -qh bssn_part2.py B0
    ...  or all of them, then join:
    ./render_all.sh -qh          -> bssn_part2.mp4

Scene map (script section -> scene -> narration cues in the .srt)
    B0   title, what Part 1 did                                cues   1-  3
    B1   it worked, then fell apart                            cues   4-  6
    B2   the quasi-star goal; scope of this step               cues   7- 12
    B3   pendulum analogy for constraint drift                 cues  13- 25
    B4   evolution vs constraint equations, free evolution     cues  26- 39
    B5   change 1: evolve W instead of phi                     cues  40- 51
    B6   the cost of W                                         cues  52- 56
    B7   change 2: puncture data, Schwarzschild                cues  57- 61
    B8   areal radius, wormhole, the puncture                  cues  62- 68
    B9   pre-collapsed lapse                                   cues  69- 72
    B10  Bowen-York spin                                       cues  73- 81
    B11  solving for chi                                       cues  82- 95
    B12  the tradeoff: junk radiation, bare parameters         cues  96-100
    B13  change 3: 1+log slicing                               cues 101-112
    B14  Gamma-driver shift                                    cues 113-124
    B15  advective (mode 3) vs non-advective (mode 4)          cues 125-130
    B16  wormhole -> trumpet                                   cues 131-139
    B17  change 4: why excision is a problem                   cues 140-145
    B18  no inner boundary; causality                          cues 146-151
    B19  what is still open                                    cues 152-155
    B20  summary and next step                                 cues 156-158

Audio sync, SNAP debugging, the late-beat report and the emacs_theme fallback
work exactly as in metriplectic_integration.py:
    SNAP=1 python3 -m manim -ql bssn_part2.py B5      -> snaps/*.png
    BSSN_SRT=/path/to/file.srt                        -> custom SRT

Optional footage for B1 (shown if present, otherwise a labelled placeholder is
drawn):   old_run.png   or   BSSN_IMG_OLDRUN=...

Curves that are computed (pendulum drift, psi/phi/W, R(r), lapses, the BY
source, both embedding diagrams) come from the actual formulas.  Pictures that
are only cartoons are labelled "schematic" on screen.
================================================================================
"""

import os
import re
import math
from collections import namedtuple
from functools import lru_cache
from pathlib import Path

import numpy as np
from scipy.optimize import brentq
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

# Our own TeX template (independent of the theme module).
_TPL = TexTemplate()
_TPL.add_to_preamble(r"\usepackage{amsmath,amssymb}")
_TPL.add_to_preamble(r"\newcommand{\gt}{\tilde\gamma}")
_TPL.add_to_preamble(r"\newcommand{\Gt}{\tilde\Gamma}")
_TPL.add_to_preamble(r"\newcommand{\Ab}{\bar A}")
_TPL.add_to_preamble(r"\newcommand{\adv}{(\partial_t-\beta^j\partial_j)}")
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
    cands = [os.environ.get("BSSN_SRT")]
    try:
        cands.append(Path(__file__).with_name("BSSN_2.srt"))
    except NameError:
        pass
    cands += [Path.cwd() / "BSSN_2.srt",
              Path("~/Music/BSSN_2.srt").expanduser()]
    for c in cands:
        if c and Path(c).exists():
            return Path(c)
    raise FileNotFoundError("BSSN_2.srt not found (set BSSN_SRT=/path/to/file)")


def _load_cues(path):
    block = re.compile(
        r"(\d+)\s*\n(\d\d):(\d\d):(\d\d),(\d\d\d)\s*-->\s*(\d\d):(\d\d):(\d\d),(\d\d\d)"
        r"\s*\n(.*?)(?=\n\s*\n|\Z)", re.S)
    sec = lambda h, m, s, ms: int(h) * 3600 + int(m) * 60 + int(s) + int(ms) / 1000
    cues = {}
    text = Path(path).read_text(encoding="utf-8-sig").replace("\r\n", "\n")
    for m in block.finditer(text.strip() + "\n\n"):
        g = m.groups()
        cues[int(g[0])] = Cue(sec(*g[1:5]), sec(*g[5:9]), " ".join(g[9].split()))
    return cues


CUES = _load_cues(_find_srt())
TOTAL_DURATION = max(c.end for c in CUES.values())

# scene name -> first cue.  A scene runs from the start of its first cue to the
# start of the next scene's first cue (B0 starts at t = 0).
PLAN = [("B0", 1), ("B1", 4), ("B2", 7), ("B3", 13), ("B4", 26), ("B5", 40),
        ("B6", 52), ("B7", 57), ("B8", 62), ("B9", 69), ("B10", 73), ("B11", 82),
        ("B12", 96), ("B13", 101), ("B14", 113), ("B15", 125), ("B16", 131),
        ("B17", 140), ("B18", 146), ("B19", 152), ("B20", 156)]
START, END = {}, {}
for _i, (_n, _c) in enumerate(PLAN):
    START[_n] = 0.0 if _i == 0 else CUES[_c].start
for _i, (_n, _c) in enumerate(PLAN):
    END[_n] = START[PLAN[_i + 1][0]] if _i + 1 < len(PLAN) else TOTAL_DURATION + 1.0
ALL_SCENES = [n for n, _ in PLAN]


def chrome_for(position, tab="numerical_gr_part2.tex"):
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
        # round to whole frames so that rounding never accumulates into drift
        frames = int(round(dt * config.frame_rate))
        if frames >= 1:
            self.wait(frames / config.frame_rate)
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

    def _removable(self, keep):
        objs = [m for m in self.mobjects
                if m not in self._persist and m not in keep and not isinstance(m, ValueTracker)]
        for o in objs:
            for sub in o.get_family():
                sub.clear_updaters()
        return objs

    def finish(self, fade=0.4, keep=()):
        """Fade everything out except persistent chrome and `keep`."""
        t_end = self.AUDIO_END
        self.sync(t_end - fade - 0.05)
        objs = self._removable(keep)
        if objs:
            self.play(FadeOut(*objs), run_time=fade)
        self.sync(t_end)

    def snap(self, label):
        if os.environ.get("SNAP"):
            os.makedirs("snaps", exist_ok=True)
            self.renderer.update_frame(self)
            self.renderer.camera.get_image().save(f"snaps/{type(self).__name__}_{label}.png")

    def clear_content(self, *keep, run_time=0.4):
        """Fade out everything on screen except chrome and `keep`."""
        objs = self._removable(keep)
        if objs:
            self.play(FadeOut(*objs), run_time=run_time)


# --------------------------------------------------------------------------
# Small building blocks (shared with the metriplectic files)
# --------------------------------------------------------------------------
def hdr(text, size=34, kind="subsection"):
    h = code_line([("\\" + kind, BLUE), ("{", FG_DIM), (text, PURPLE), ("}", FG_DIM)],
                  font_size=size)
    return place_header(h)


def note(text, size=20, color=GREY_B, **kw):
    # rendered large and scaled down: avoids Pango's uneven kerning at small sizes
    return Text(text, font_size=size * 3, color=color, line_spacing=0.9, **kw).scale(1 / 3)


def tex(s, size=34, color=None, **kw):
    m = MathTex(s, font_size=size, **kw)
    if color is not None:
        m.set_color(color)
    return m


def chip(label, color=BLUE, size=22, dashed=False, fill=0.0):
    t = note(label, size, WHITE)
    box = RoundedRectangle(corner_radius=0.12, width=t.width + 0.5, height=t.height + 0.38,
                           color=color, fill_color=color, fill_opacity=fill)
    if dashed:
        box = DashedVMobject(box, num_dashes=40)
    t.move_to(box.get_center())
    return VGroup(box, t)


def card(lines, color=BLUE, size=20, width=None):
    t = note(lines, size, WHITE)
    w = width or t.width + 0.5
    box = RoundedRectangle(corner_radius=0.12, width=w, height=t.height + 0.45, color=color)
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
    return MathTex(r"\checkmark", font_size=44, color=GREEN)


def cross():
    return Text("✗", font_size=30, color=RED)


def codetext(string, colors, font_size=28):
    """One line of code as a single Text, so baselines and spaces survive."""
    return Text(string, font=FONT, color=FG, font_size=font_size, t2c=colors)


def lattice(origin, nx, ny, d, color, stroke=2):
    """Thin square grid lines starting at `origin` (lower left)."""
    g = VGroup()
    ox, oy = origin[0], origin[1]
    for i in range(nx + 1):
        g.add(Line([ox + i * d, oy, 0], [ox + i * d, oy + ny * d, 0], color=color, stroke_width=stroke))
    for j in range(ny + 1):
        g.add(Line([ox, oy + j * d, 0], [ox + nx * d, oy + j * d, 0], color=color, stroke_width=stroke))
    return g


def maybe_image(env_name, default_name, width, placeholder_text):
    """ImageMobject if the file exists, otherwise a dashed placeholder frame."""
    cands = [os.environ.get(env_name), default_name, Path("results") / default_name]
    try:
        cands.append(Path(__file__).with_name(default_name))
    except NameError:
        pass
    for c in cands:
        if c and Path(c).exists():
            im = ImageMobject(str(c))
            im.set_width(width)
            return im
    box = DashedVMobject(RoundedRectangle(corner_radius=0.12, width=width, height=width * 0.5,
                                          color=GREY_B), num_dashes=60)
    t = note(placeholder_text, 20, GREY_B)
    clamp_width(t, width - 0.5)
    t.move_to(box.get_center())
    return VGroup(box, t)


# --------------------------------------------------------------------------
# Relativity-specific building blocks
# --------------------------------------------------------------------------
C_PSI, C_PHI, C_W = BLUE, ORANGE, GREEN                # conformal factor variables
C_A, C_B = YELLOW, TEAL                                # lapse / shift
C_BAD = RED


def axes(x_range, y_range, x_length, y_length, center, numbers_x=(), numbers_y=()):
    """Axes with hand-placed TeX tick labels."""
    ax = Axes(x_range=x_range, y_range=y_range, x_length=x_length, y_length=y_length,
              axis_config={"include_tip": False, "stroke_width": 2, "color": GREY_B})
    ax.move_to(center)
    labs = VGroup()
    for v, s in numbers_x:
        labs.add(tex(s, 22, GREY_B).next_to(ax.c2p(v, y_range[0]), DOWN, buff=0.12))
    for v, s in numbers_y:
        labs.add(tex(s, 22, GREY_B).next_to(ax.c2p(x_range[0], v), LEFT, buff=0.12))
    return ax, labs


def curve(ax, f, a, b, color, width=4):
    return ax.plot(f, x_range=[a, b, (b - a) / 300], color=color, stroke_width=width,
                   use_smoothing=False)


# -- pendulum: free evolution of a constrained system -----------------------
PEND_TH0, PEND_DT, PEND_T = 1.2, 0.025, 20.0


def _pendulum_cartesian():
    """Ball (x,y) under gravity + string tension, g = L = 1, forward Euler.

    The tension is chosen so that d^2(x^2+y^2)/dt^2 = 0 exactly; nothing ever
    re-imposes x^2+y^2 = L^2, so truncation error accumulates ("free evolution").
    """
    n = int(round(PEND_T / PEND_DT))
    s = np.zeros((n + 1, 4))
    s[0] = [math.sin(PEND_TH0), -math.cos(PEND_TH0), 0.0, 0.0]
    for i in range(n):
        x, y, u, v = s[i]
        lam = (u * u + v * v - y) / (x * x + y * y)
        s[i + 1] = s[i] + PEND_DT * np.array([u, v, -lam * x, -1.0 - lam * y])
    return s


def _pendulum_angle():
    """Reference solution in the angle variable (RK4)."""
    n = int(round(PEND_T / PEND_DT))
    th = np.zeros((n + 1, 2))
    th[0] = [PEND_TH0, 0.0]
    f = lambda q: np.array([q[1], -math.sin(q[0])])
    h = PEND_DT
    for i in range(n):
        q = th[i]
        k1 = f(q); k2 = f(q + h / 2 * k1); k3 = f(q + h / 2 * k2); k4 = f(q + h * k3)
        th[i + 1] = q + h / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
    return th


PEND_XY = _pendulum_cartesian()
PEND_TH = _pendulum_angle()


def pend_index(t):
    return int(np.clip(round(t / PEND_DT), 0, len(PEND_XY) - 1))


# -- Schwarzschild slices (M = 1) -------------------------------------------
def areal_R(r):
    return r * (1 + 0.5 / r) ** 2


ALPHA_C = math.sqrt(10) - 3                     # critical point of stationary 1+log
RC = 1 / (4 * ALPHA_C)
C2 = 2 * ALPHA_C * RC ** 4 * math.exp(-ALPHA_C)
R0 = brentq(lambda R: R ** 4 - 2 * R ** 3 + C2, 1.01, 1.5)        # ~1.3124 M


@lru_cache(maxsize=None)
def trumpet_alpha(R):
    """Regular branch of  alpha^2 = 1 - 2/R + C^2 e^alpha / R^4."""
    k = C2 / R ** 4
    F = lambda a: a * a - 1 + 2 / R - k * math.exp(a)
    amin = brentq(lambda a: 2 * a - k * math.exp(a), 0.0, 1.0)
    if abs(R - RC) < 1e-6:
        return ALPHA_C
    return brentq(F, 0.0, amin) if R < RC else brentq(F, amin, 1.0)


ZMAX = math.sqrt(8 * (7.0 - 2.0))               # embedding height at R = 7M


def embedding_profiles(n=241):
    """R(z) for the t=const wormhole slice and for the 1+log trumpet slice."""
    z = np.linspace(-ZMAX, ZMAX, n)
    R_worm = 2 + z ** 2 / 8                                        # Flamm paraboloid
    # trumpet: (dz/dR)^2 = 1/alpha^2 - 1, integrated inwards from R = 7M
    s = np.linspace(math.log(7.0 - R0), math.log(1e-9), 4000)
    R = R0 + np.exp(s)
    dzdR = np.array([math.sqrt(max(1 / trumpet_alpha(float(q)) ** 2 - 1, 0)) for q in R])
    dz = -np.diff(R) * 0.5 * (dzdR[1:] + dzdR[:-1])
    zz = ZMAX - np.concatenate([[0], np.cumsum(dz)])
    R_trum = np.interp(z, zz[::-1], R[::-1])
    return z, R_worm, R_trum


def embedding(z, R, center, sx=0.34, sz=0.27, color=BLUE, ring_color=None, nrings=11):
    """Side view of a surface of revolution with profile R(z)."""
    cx, cy = center[0], center[1]
    pts = lambda sign: [np.array([cx + sign * sx * r, cy + sz * h, 0]) for h, r in zip(z, R)]
    g = VGroup()
    for i in np.linspace(0, len(z) - 1, nrings).astype(int):
        e = Ellipse(width=2 * sx * R[i], height=0.22 * sx * R[i], color=ring_color or color,
                    stroke_width=1.5).move_to([cx, cy + sz * z[i], 0])
        g.add(e.set_stroke(opacity=0.55))
    for sign in (-1, 1):
        side = VMobject(color=color, stroke_width=4)
        side.set_points_as_corners(pts(sign))
        g.add(side)
    return g


# ==========================================================================
# B0 -- title, what Part 1 did   (cues 1-3)
# ==========================================================================
class B0(SyncedScene):
    AUDIO_START, AUDIO_END = START["B0"], END["B0"]
    STARS = (40, 11)

    def construct(self):
        title = code_line([("* ", FG_DIM),
                           ("Numerical General Relativity, part 2: moving punctures", FG)],
                          font_size=26)
        fit_width(title)
        title.to_edge(UP, buff=1.0).to_edge(LEFT, buff=0.8)
        sub = note("vacuum Kerr black hole", 24, YELLOW).move_to([0, 1.5, 0])
        eqn = tex(r"G_{\mu\nu}=0", 76).move_to([0, -0.1, 0])
        units = tex(r"G=c=1", 34, GREY_B).move_to([0, -1.6, 0])
        self.at(1, Write(title), run_time=1.4)
        self.play(FadeIn(sub), Write(eqn), FadeIn(units), run_time=1.2)

        self.at(2, FadeOut(sub), FadeOut(eqn), FadeOut(units), run_time=0.5)
        c1 = chip("Part 1: a numerical relativity code for Kerr", BLUE, 28, fill=0.08).move_to([0, 0.6, 0])
        a = note("watch it first: this video assumes it", 24, YELLOW).move_to([0, -0.8, 0])
        self.play(FadeIn(c1, shift=UP * 0.2), run_time=0.6)
        self.frac(2, 0.4, FadeIn(a), run_time=0.5)

        # cue 3: the short version of part 1
        self.at(3, FadeOut(c1), FadeOut(a), run_time=0.4)
        head = note("the short version", 24, GREY_B).move_to([0, 2.1, 0])
        xs = [-5.1, -1.7, 1.7, 5.1]
        labs = ["Einstein's\nequations", "3+1 split:\nspace + time", "written in\nBSSN form", "spinning BH\non a grid"]
        boxes = VGroup(*[card(s, c, 24, 2.7).move_to([x, 0.7, 0])
                         for s, x, c in zip(labs, xs, (BLUE, TEAL, GREEN, ORANGE))])
        arrs = VGroup(*[Arrow(boxes[i].get_right(), boxes[i + 1].get_left(), buff=0.08, color=WHITE,
                              max_tip_length_to_length_ratio=0.3) for i in range(3)])
        under = VGroup(tex(r"G_{\mu\nu}=0", 30).move_to([xs[0], -0.8, 0]),
                       tex(r"(\gamma_{ij},\,K_{ij})", 30).move_to([xs[1], -0.8, 0]),
                       tex(r"(\phi,\,\gt_{ij},\,K,\,\tilde A_{ij},\,\Gt^i)", 28).move_to([xs[2], -0.8, 0]))
        grid = lattice([xs[3] - 0.9, -2.2], 8, 8, 0.225, GREY_D, 1.2)
        hole = Circle(radius=0.38, color=YELLOW, fill_color=BLACK, fill_opacity=1).move_to(grid.get_center())
        spin = CurvedArrow(hole.get_center() + np.array([0.55, -0.15, 0]),
                           hole.get_center() + np.array([-0.15, 0.55, 0]), color=YELLOW, stroke_width=3)
        self.play(FadeIn(head), FadeIn(boxes[0]), FadeIn(under[0]), run_time=0.6)
        for i, f in zip((1, 2), (0.25, 0.5)):
            self.frac(3, f, GrowArrow(arrs[i - 1]), FadeIn(boxes[i]), FadeIn(under[i]), run_time=0.7)
        self.frac(3, 0.75, GrowArrow(arrs[2]), FadeIn(boxes[3]), FadeIn(grid), FadeIn(hole), Create(spin),
                  run_time=1.0)
        self.snap("part1")
        self.finish()


# ==========================================================================
# B1 -- it worked, then fell apart   (cues 4-6)
# ==========================================================================
class B1(SyncedScene):
    AUDIO_START, AUDIO_END = START["B1"], END["B1"]

    def construct(self):
        header = hdr("Introduction")
        self.at(4, Write(header), run_time=0.5)
        w = chip("it worked...", GREEN, 30, fill=0.08).move_to([-2.8, 1.7, 0])
        l = chip("...but it was very limited", ORANGE, 30, fill=0.08).move_to([2.4, 1.7, 0])
        self.play(FadeIn(w), run_time=0.4)
        self.frac(4, 0.6, FadeIn(l), run_time=0.4)

        img = maybe_image("BSSN_IMG_OLDRUN", "old_run.png", 7.0,
                          "[ old Kerr-Schild run blowing up\n  add old_run.png ]").move_to([0, -0.9, 0])
        fell = note("ran for a moderately short time, then fell apart", 24, C_BAD).move_to([0, -3.1, 0])
        #self.at(5, FadeIn(img), run_time=0.7)
        self.wait(0.5)
        self.frac(5, 0.55, FadeIn(fell), run_time=0.5)

        self.at(6, FadeOut(w), FadeOut(l), FadeOut(img), FadeOut(fell), run_time=0.4)
        q1 = chip("why did it fall apart?", C_BAD, 32, fill=0.08).move_to([0, 0.8, 0])
        q2 = chip("what changed, so that it runs much longer?", GREEN, 32, fill=0.08).move_to([0, -0.9, 0])
        self.play(FadeIn(q1, shift=UP * 0.2), run_time=0.6)
        self.frac(6, 0.5, FadeIn(q2, shift=UP * 0.2), run_time=0.6)
        self.snap("questions")
        self.finish()


# ==========================================================================
# B2 -- quasi-star goal; scope of this step   (cues 7-12)
# ==========================================================================
class B2(SyncedScene):
    AUDIO_START, AUDIO_END = START["B2"], END["B2"]

    def construct(self):
        header = hdr("The Bigger Picture")
        self.at(7, Write(header), run_time=0.6)
        c = np.array([-3.4, -0.4, 0])
        env = VGroup(*[Circle(radius=r, stroke_width=0, fill_color=col, fill_opacity=op).move_to(c)
                       for r, col, op in ((2.5, RED_E, 0.22), (1.9, ORANGE, 0.22),
                                          (1.25, YELLOW_E, 0.25))])
        disk = Ellipse(width=1.5, height=0.42, color=YELLOW, stroke_width=6).move_to(c)
        bh = Circle(radius=0.24, color=WHITE, stroke_width=2, fill_color=BLACK, fill_opacity=1).move_to(c)
        goal = note("long-term goal: a toy model of a quasi-star", 24, YELLOW).move_to([3.0, 1.7, 0])
        l1 = note("massive stellar envelope", 22, ORANGE).move_to([2.6, 0.6, 0])
        a1 = Arrow(l1.get_left(), c + np.array([1.6, 1.2, 0]), buff=0.15, color=ORANGE, stroke_width=3)
        l2 = note("black hole inside", 22, WHITE).move_to([2.6, -0.5, 0])
        a2 = Arrow(l2.get_left(), bh.get_center() + np.array([0.3, 0, 0]), buff=0.1, color=WHITE,
                   stroke_width=3)
        l3 = note("where the accretion physics really matters", 22, YELLOW_E).move_to([3.0, -1.6, 0])
        sch = note("schematic", 16, FG_DIM).move_to([-5.9, -3.2, 0])
        self.play(FadeIn(env), FadeIn(goal), FadeIn(sch), run_time=0.9)
        self.frac(7, 0.3, FadeIn(l1), GrowArrow(a1), run_time=0.7)
        self.frac(7, 0.55, FadeIn(bh), FadeIn(l2), GrowArrow(a2), run_time=0.7)
        self.frac(7, 0.75, Create(disk), FadeIn(l3), run_time=0.8)

        # cue 8: several steps remain
        self.at(8, *[FadeOut(m) for m in [env, disk, bh, goal, l1, a1, l2, a2, l3, sch]], run_time=0.4)
        steps = VGroup(chip("general\nrelativity", GREEN, 26, fill=0.1),
                       chip("relativistic\nhydrodynamics", BLUE, 26),
                       chip("microphysics\n(B fields, nuclear EOS)", PURPLE, 26, dashed=True),
                       chip("quasi-star\ntoy model", YELLOW, 26, dashed=True))
        steps.arrange(RIGHT, buff=0.75).move_to([0, 0.6, 0])
        clamp_width(steps)
        arrs = VGroup(*[Arrow(steps[i].get_right(), steps[i + 1].get_left(), buff=0.06, color=WHITE,
                              max_tip_length_to_length_ratio=0.3) for i in range(3)])
        self.play(LaggedStart(*[FadeIn(s) for s in steps], lag_ratio=0.3), FadeIn(arrs), run_time=1.4)
        # cue 9: may not be possible
        doubt = note("a challenging goal: it might turn out not to be feasible for me", 24, ORANGE)
        doubt.move_to([0, -1.2, 0])
        self.at(9, FadeIn(doubt), run_time=0.6)

        # cue 10: scope of this step
        self.at(10, *[FadeOut(m) for m in [steps, arrs, doubt]], run_time=0.4)
        t = note("this step is deliberately narrow", 28, YELLOW).move_to([0, 1.8, 0])
        s = VGroup(chip("vacuum Kerr black hole", C_PSI, 28, fill=0.08),
                   chip("axisymmetry", C_W, 28, fill=0.08),
                   chip("no matter", C_PHI, 28, fill=0.08)).arrange(RIGHT, buff=0.5).move_to([0, 0.6, 0])
        self.play(FadeIn(t), run_time=0.4)
        self.play(LaggedStart(*[FadeIn(m, shift=UP * 0.15) for m in s], lag_ratio=0.5), run_time=1.6)

        # cue 11: get these right ...
        right = note("the point is to get these right:", 24, GREY_B).move_to([0, -0.7, 0])
        g = VGroup(card("spacetime\nevolution", GREEN, 24, 3.0), card("the gauge", GREEN, 24, 3.0),
                   card("the numerics", GREEN, 24, 3.0))
        for m in g[1:]:
            m[0].stretch_to_fit_height(g[0][0].height)
        g.arrange(RIGHT, buff=0.5).move_to([0, -1.8, 0])
        self.at(11, FadeIn(right), run_time=0.3)
        self.play(LaggedStart(*[FadeIn(m, shift=UP * 0.15) for m in g], lag_ratio=0.5), run_time=1.6)
        # cue 12: ... before coupling anything to it
        b = note("...before coupling anything to it", 26, YELLOW).move_to([0, -3.05, 0])
        self.at(12, FadeIn(b), run_time=0.4)
        self.snap("scope")
        self.finish()


# ==========================================================================
# B3 -- pendulum analogy   (cues 13-25)
# ==========================================================================
class B3(SyncedScene):
    AUDIO_START, AUDIO_END = START["B3"], END["B3"]

    def construct(self):
        header = hdr("Why Numerical Relativity is Fragile")
        self.at(13, Write(header), run_time=0.7)
        last = chip("last video: an analytic derivation", GREY_B, 28).move_to([0, 0.8, 0])
        self.play(FadeIn(last), run_time=0.5)
        now = chip("this video: a more intuitive look", YELLOW, 30, fill=0.1).move_to([0, -0.6, 0])
        self.at(14, FadeIn(now, shift=UP * 0.2), run_time=0.6)

        # cue 15: a pendulum
        self.at(15, FadeOut(last), FadeOut(now), run_time=0.4)
        P = np.array([-3.6, 0.55, 0])
        S = 1.7
        to_screen = lambda x, y: P + S * np.array([x, y, 0])
        t = ValueTracker(0.0)

        def ball_angle():
            th = PEND_TH[pend_index(t.get_value()), 0]
            return to_screen(math.sin(th), -math.cos(th))

        pivot = Dot(P, color=WHITE, radius=0.07)
        string = always_redraw(lambda: Line(P, ball_angle(), color=GREY_B, stroke_width=3))
        ball = always_redraw(lambda: Dot(ball_angle(), radius=0.17, color=BLUE))
        self.play(FadeIn(pivot), FadeIn(string), FadeIn(ball), run_time=0.5)
        self.play(t.animate.set_value(1.6), rate_func=linear,
                  run_time=max(0.3, CUES[16].start - self.AUDIO_START - self.time))

        # cue 16: one number, the angle
        vert = DashedLine(P, P + DOWN * S * 1.1, color=GREY_D)
        arc = always_redraw(lambda: Arc(radius=0.6, start_angle=-PI / 2,
                                        angle=PEND_TH[pend_index(t.get_value()), 0],
                                        arc_center=P, color=YELLOW))
        one = note("evolve one number: the angle", 26, YELLOW).move_to([2.8, 1.7, 0])
        eth = tex(r"\ddot\theta=-\frac{g}{L}\sin\theta", 48).move_to([2.8, 0.5, 0])
        self.add(vert, arc)
        self.play(FadeIn(one), Write(eth), t.animate.set_value(2.6), run_time=1.0, rate_func=linear)
        self.play(t.animate.set_value(6.5), rate_func=linear,
                  run_time=max(0.3, CUES[17].start - self.AUDIO_START - self.time))

        # cue 17: ball and string as separate objects
        frozen = 0.0                      # restart both descriptions from rest
        self.play(FadeOut(one), FadeOut(eth), run_time=0.4)
        arc.clear_updaters()
        self.play(FadeOut(arc), FadeOut(vert), t.animate.set_value(frozen), run_time=0.8)
        string.clear_updaters()
        ball.clear_updaters()

        def xy():
            x, y = PEND_XY[pend_index(t.get_value()), :2]
            return to_screen(x, y)

        string.add_updater(lambda m: m.become(Line(P, xy(), color=GREY_B, stroke_width=3)))
        ball.add_updater(lambda m: m.become(Dot(xy(), radius=0.17, color=ORANGE)))
        two = note("instead: ball and string as separate objects", 24, ORANGE).move_to([2.8, 1.9, 0])
        e1 = tex(r"\dot x=u,\qquad\dot y=v", 40).move_to([2.8, 0.9, 0])
        e2 = tex(r"m\dot u=-T\,\frac{x}{L},\qquad m\dot v=-T\,\frac{y}{L}-mg", 36).move_to([2.8, -0.2, 0])
        self.play(FadeIn(two), Write(e1), run_time=1.0)
        self.frac(17, 0.55, Write(e2), run_time=1.6)

        # cue 18-20: the geometric constraint
        g1 = note("now the system depends on a geometric constraint", 22, YELLOW).move_to([2.8, -1.3, 0])
        self.at(18, FadeIn(g1), run_time=0.6)
        con = tex(r"x^2+y^2=L^2", 52, YELLOW).move_to([2.8, -2.2, 0])
        self.at(19, Write(con), run_time=1.0)
        circ = DashedVMobject(Circle(radius=S, color=YELLOW).move_to(P), num_dashes=60)
        self.at(20, Create(circ), run_time=1.2)

        # cue 21-22: every time step introduces a tiny error
        self.at(21, *[FadeOut(m) for m in [two, e1, e2, g1]], con.animate.move_to([2.8, 1.7, 0]),
                run_time=0.6)
        pb = note("here's the problem", 28, C_BAD).move_to([2.8, 0.6, 0])
        self.play(FadeIn(pb), run_time=0.4)
        err = note("every time step introduces a tiny error", 24, WHITE).move_to([2.8, -0.2, 0])
        self.at(22, FadeIn(err), run_time=0.6)

        # cue 23-25: real forward-Euler integration drifting off the circle
        trail = VMobject(color=ORANGE, stroke_width=2.5)

        def upd_trail(m):
            i = max(pend_index(t.get_value()), 1)
            m.set_points_as_corners([to_screen(*p) for p in PEND_XY[:i + 1, :2]])

        trail.add_updater(upd_trail)
        readout_lab = tex(r"x^2+y^2-L^2=", 40).move_to([2.1, -1.3, 0])
        readout = DecimalNumber(0, num_decimal_places=3, font_size=40, color=C_BAD)
        readout.add_updater(lambda m: m.set_value(
            float(np.sum(PEND_XY[pend_index(t.get_value()), :2] ** 2) - 1))
            .next_to(readout_lab, RIGHT, buff=0.2))
        meth = note(f"actual integration: forward Euler, dt = {PEND_DT}, g = L = 1", 16, FG_DIM)
        meth.move_to([2.8, -3.2, 0])
        self.at(23, FadeIn(readout_lab), FadeIn(readout), FadeIn(meth), run_time=0.5)
        self.add(trail)
        self.bring_to_front(ball)
        t_end = CUES[25].end - 0.2
        total = t_end - (self.AUDIO_START + self.time)
        self.play(t.animate.set_value(PEND_T * (CUES[24].start - self.AUDIO_START - self.time) / total),
                  rate_func=linear, run_time=CUES[24].start - self.AUDIO_START - self.time)
        look = note("positions and velocities look reasonable,\nbut this is no longer a pendulum", 24, YELLOW)
        look.move_to([2.8, -2.3, 0])
        now_t = t.get_value()
        span = CUES[25].start - CUES[24].start
        rate = (PEND_T - now_t) / (t_end - CUES[24].start)
        self.play(FadeIn(look), t.animate.set_value(now_t + rate * 0.6), run_time=0.6, rate_func=linear)
        self.play(t.animate.set_value(now_t + rate * span), run_time=span - 0.6, rate_func=linear)
        fall = note("closer to a ball in free fall:\nthe string no longer holds it", 24, C_BAD)
        fall.move_to([2.8, 0.3, 0])
        rest = t_end - (self.AUDIO_START + self.time)
        self.play(FadeOut(pb), FadeOut(err), FadeIn(fall), t.animate.set_value(now_t + rate * (span + 0.7)),
                  run_time=0.7, rate_func=linear)
        self.play(t.animate.set_value(PEND_T), run_time=rest - 0.7, rate_func=linear)
        self.snap("drift")
        self.finish()


# ==========================================================================
# B4 -- evolution and constraint equations   (cues 26-39)
# ==========================================================================
class B4(SyncedScene):
    AUDIO_START, AUDIO_END = START["B4"], END["B4"]

    def construct(self):
        header = hdr("Evolution and Constraints")
        self.at(26, Write(header), run_time=0.6)
        same = chip("numerical relativity does the same thing", YELLOW, 30, fill=0.1).move_to([0, 0.3, 0])
        self.play(FadeIn(same), run_time=0.5)

        self.at(27, FadeOut(same), run_time=0.3)
        k = note("Einstein's equations come in two kinds", 28, WHITE).move_to([0, 2.0, 0])
        self.play(FadeIn(k), run_time=0.5)

        ev = card("evolution equations\nhow the fields change in time", C_PSI, 24, 6.0).move_to([-3.3, 0.9, 0])
        cn = card("constraint equations\nwhat is allowed on one slice", C_PHI, 24, 6.0).move_to([3.3, 0.9, 0])
        e1 = tex(r"\partial_t\gamma_{ij}=-2\alpha K_{ij}+\mathcal{L}_\beta\gamma_{ij}", 34, C_PSI).move_to([-3.3, -0.5, 0])
        e2 = tex(r"\partial_t K_{ij}=\ldots", 34, C_PSI).move_to([-3.3, -1.4, 0])
        self.at(28, FadeIn(ev), Write(e1), FadeIn(e2), run_time=1.2)
        self.frac(28, 0.6, FadeIn(cn), run_time=0.6)
        hl = note("Hamiltonian", 20, C_PHI).move_to([3.3, -0.1, 0])
        h = tex(r"\mathcal{H}=R+K^2-K_{ij}K^{ij}=0", 36, C_PHI).move_to([3.3, -0.7, 0])
        ml = note("momentum", 20, C_PHI).move_to([3.3, -1.5, 0])
        m = tex(r"\mathcal{M}^i=D_j\big(K^{ij}-\gamma^{ij}K\big)=0", 36, C_PHI).move_to([3.3, -2.1, 0])
        self.at(29, FadeIn(hl), Write(h), run_time=1.2)
        self.frac(29, 0.5, FadeIn(ml), Write(m), run_time=1.2)

        # cue 30-31: exact theory
        self.at(30, *[FadeOut(o) for o in [k, ev, cn, e1, e2, hl, h, ml, m]], run_time=0.4)
        ex = note("in the exact theory", 28, GREEN).move_to([0, 2.0, 0])
        imp = tex(r"\mathcal{H},\mathcal{M}^i\big|_{t=0}=0\quad\Longrightarrow\quad"
                  r"\mathcal{H},\mathcal{M}^i=0\ \ \text{for all }t", 40).move_to([0, 0.6, 0])
        self.play(FadeIn(ex), Write(imp), run_time=1.6)
        bi = tex(r"\nabla_\mu G^{\mu\nu}=0", 56, GREEN).move_to([0, -1.1, 0])
        bil = note("a consequence of the Bianchi identities", 24, GREY_B).move_to([0, -2.1, 0])
        self.at(31, Write(bi), FadeIn(bil), run_time=1.0)

        # cue 32-34: free evolution
        self.at(32, *[FadeOut(o) for o in [ex, imp, bi, bil]], run_time=0.4)
        ne = note("but we do not evolve that exact theory", 28, C_BAD).move_to([0, 2.0, 0])
        self.play(FadeIn(ne), run_time=0.5)
        fe = chip("free evolution", YELLOW, 34, fill=0.1).move_to([0, 0.9, 0])
        self.at(33, FadeIn(fe, shift=UP * 0.2), run_time=0.6)
        line = Arrow([-5.6, -1.0, 0], [5.8, -1.0, 0], buff=0, color=WHITE, stroke_width=4,
                     max_tip_length_to_length_ratio=0.04)
        d0 = Dot([-4.6, -1.0, 0], radius=0.14, color=C_PHI)
        l0 = note("t = 0: solve the\nconstraints once", 22, C_PHI).next_to(d0, DOWN, buff=0.3)
        steps = VGroup(*[Dot([x, -1.0, 0], radius=0.08, color=C_PSI) for x in np.linspace(-3.0, 4.8, 12)])
        ls = note("afterwards: only march the evolution equations", 22, C_PSI).move_to([1.2, -0.3, 0])
        self.at(34, Create(line), FadeIn(d0), FadeIn(l0), run_time=1.0)
        self.frac(34, 0.45, FadeIn(ls), LaggedStart(*[FadeIn(s) for s in steps], lag_ratio=0.15), run_time=1.6)

        # cue 35-36: pushed off the constraint surface
        self.at(35, *[FadeOut(o) for o in [ne, fe, line, d0, l0, steps, ls]], run_time=0.3)
        surf_f = lambda x: -0.9 + 0.9 * math.sin(0.75 * (x + 5.8))
        surf = ParametricFunction(lambda s: np.array([s, surf_f(s), 0]), t_range=[-6.0, -0.9], color=YELLOW,
                                  stroke_width=5)
        sl = note("constraint surface  H = M = 0", 20, YELLOW).move_to([-3.6, -2.55, 0])
        xs = np.linspace(-5.8, -1.1, 14)
        offs = 0.0028 * np.arange(14) ** 2.4
        pts = [np.array([x, surf_f(x) + o, 0]) for x, o in zip(xs, offs)]
        path = VMobject(color=C_BAD, stroke_width=3).set_points_as_corners(pts)
        dots = VGroup(*[Dot(p, radius=0.055, color=C_BAD) for p in pts])
        pl = note("numerical solution", 20, C_BAD).next_to(pts[-1], UP, buff=0.25).shift(LEFT * 0.5)
        tr = note("truncation error pushes us off (schematic)", 20, GREY_B).move_to([-3.6, -3.05, 0])
        self.play(Create(surf), FadeIn(sl), run_time=0.7)
        self.play(Create(path), FadeIn(dots), FadeIn(pl), FadeIn(tr), run_time=1.4)

        ax, _ = axes([0, 5, 1], [0, 5, 1], 4.6, 3.0, [3.6, -0.6, 0])
        xl = note("time", 18).next_to(ax, DOWN, buff=0.15)
        yl = note("constraint violation (schematic)", 18).next_to(ax, UP, buff=0.15)
        small = curve(ax, lambda x: 0.5 + 0.12 * math.sin(4 * x), 0, 5, GREEN)
        grow = curve(ax, lambda x: 0.5 * math.exp(0.47 * x), 0, 4.8, C_BAD)
        sm_l = note("stays small", 20, GREEN).next_to(ax.c2p(5, 0.5), UP, buff=0.2).shift(LEFT * 0.5)
        gr_l = note("grows exponentially", 20, C_BAD).next_to(ax.c2p(4.6, 4.4), LEFT, buff=0.2)
        dep = note("which one depends on the formulation\nof the equations and on the gauge", 22, YELLOW)
        dep.move_to([3.6, -3.0, 0])
        self.at(36, FadeIn(ax), FadeIn(xl), FadeIn(yl), Create(small), FadeIn(sm_l), run_time=1.0)
        self.frac(36, 0.35, Create(grow), FadeIn(gr_l), run_time=1.0)
        self.frac(36, 0.6, FadeIn(dep), run_time=0.6)

        # cue 37-38: BSSN
        self.at(37, *[FadeOut(o) for o in [surf, sl, path, dots, pl, tr, ax, xl, yl, small, grow,
                                             sm_l, gr_l, dep]], run_time=0.4)
        b = chip("BSSN: the standard choice", GREEN, 34, fill=0.1).move_to([0, 1.0, 0])
        self.play(FadeIn(b, shift=UP * 0.2), run_time=0.6)
        why = note("arranged so that constraint violations\nare controlled instead of amplified", 28, WHITE)
        why.move_to([0, -0.6, 0])
        self.at(38, FadeIn(why), run_time=0.7)

        # cue 39: relationships between variables
        self.at(39, FadeOut(b), FadeOut(why), run_time=0.4)
        names = [r"\gamma_{ij}", r"K_{ij}", r"\alpha", r"\beta^i"]
        where = [[-2.6, 0.9, 0], [2.6, 0.9, 0], [-2.6, -1.3, 0], [2.6, -1.3, 0]]
        vs = VGroup(*[VGroup(Circle(radius=0.55, color=C_PSI), tex(n, 40)).move_to(p)
                      for n, p in zip(names, where)])
        links = VGroup(*[Line(vs[i].get_center(), vs[j].get_center(), buff=0.6, color=YELLOW)
                         for i, j in ((0, 1), (0, 2), (1, 3), (2, 3), (0, 3), (1, 2))])
        a = note("not just the accuracy of each variable...", 26, GREY_B).move_to([0, 2.1, 0])
        z = note("...but the relationships that make it a spacetime", 26, YELLOW).move_to([0, -2.7, 0])
        self.play(FadeIn(vs), FadeIn(a), run_time=0.8)
        self.frac(39, 0.45, Create(links), FadeIn(z), run_time=1.4)
        self.snap("relations")
        self.finish()


# ==========================================================================
# B5 -- change 1: evolve W   (cues 40-51)
# ==========================================================================
class B5(SyncedScene):
    AUDIO_START, AUDIO_END = START["B5"], END["B5"]

    def construct(self):
        header = hdr("Change 1: evolving W")
        overview = VGroup(*[chip(s, c, 26, fill=0.06) for s, c in (
            ("1   evolve a regular conformal variable", C_W), ("2   puncture initial data", C_PSI),
            ("3   a dynamical moving-puncture gauge", C_A), ("4   no more excision", C_PHI))])
        overview.arrange(DOWN, buff=0.3, aligned_edge=LEFT).move_to([0, -0.2, 0])
        ov = note("what changed", 28, YELLOW).move_to([0, 2.0, 0])
        self.at(40, FadeIn(ov), LaggedStart(*[FadeIn(o) for o in overview], lag_ratio=0.3), run_time=1.3)

        self.at(41, FadeOut(ov), FadeOut(overview), FadeIn(header), run_time=0.5)
        split = tex(r"\gamma_{ij}=e^{4\phi}\,\gt_{ij},\qquad\det\gt_{ij}=1", 48).move_to([0, 1.5, 0])
        fl = note("conformal factor  ×  conformal metric with unit determinant", 22).move_to([0, 0.6, 0])
        self.play(Write(split), FadeIn(fl), run_time=1.6)
        old = chip("old code: evolves φ", C_PHI, 28).move_to([-3.2, -0.8, 0])
        self.at(42, FadeIn(old), run_time=0.6)
        new = chip("new code: a different variable", C_W, 28, fill=0.1).move_to([3.0, -0.8, 0])
        self.at(43, FadeIn(new), run_time=0.6)
        w = tex(r"W=e^{-2\phi}\quad\Longrightarrow\quad\gt_{ij}=W^2\,\gamma_{ij}", 46, C_W).move_to([0, -2.0, 0])
        iw = codetext("in the code:  IW", {"in the code:": FG_DIM, "IW": C_W}, 26).move_to([0, -3.0, 0])
        self.at(44, Write(w), FadeIn(iw), run_time=1.4)

        # cue 45-48: what happens at a puncture
        self.at(45, *[FadeOut(o) for o in [split, fl, old, new, w, iw]], run_time=0.4)
        psi = tex(r"\psi=e^{\phi}\sim 1+\frac{M}{2r}", 42, C_PSI).move_to([-3.6, 2.0, 0])
        self.play(Write(psi), run_time=1.2)
        ax, labs = axes([0, 3, 1], [0, 6, 2], 4.8, 3.6, [-3.4, -0.75, 0],
                        numbers_x=[(1, "1"), (2, "2"), (3, "3")], numbers_y=[(2, "2"), (4, "4"), (6, "6")])
        xl = tex(r"r/M", 24, GREY_B).next_to(ax.c2p(3, 0), RIGHT, buff=0.15)
        cpsi = curve(ax, lambda r: 1 + 0.5 / r, 0.1, 3, C_PSI)
        cphi = curve(ax, lambda r: math.log(1 + 0.5 / r), 0.00125, 3, C_PHI)
        lpsi = tex(r"\psi", 36, C_PSI).next_to(ax.c2p(0.3, 2.67), UR, buff=0.05)
        lphi = tex(r"\phi=\ln\psi", 32, C_PHI).next_to(ax.c2p(1.6, 0.27), UP, buff=0.2)
        self.frac(45, 0.55, FadeIn(ax), FadeIn(labs), FadeIn(xl), run_time=0.6)
        self.at(46, Create(cpsi), FadeIn(lpsi), run_time=1.2)
        dv = note("diverges as r → 0", 22, C_BAD).move_to([-2.6, 1.0, 0])
        self.play(Create(cphi), FadeIn(lphi), FadeIn(dv), run_time=1.0)
        logn = note("φ diverges too, only logarithmically", 20, C_PHI).move_to([-3.4, -3.15, 0])
        self.at(47, FadeIn(logn), run_time=0.4)
        rs = np.arange(0.0, 0.61, 0.12)
        gdots = VGroup(*[Dot(ax.c2p(r, 0), radius=0.06, color=WHITE) for r in rs])
        inf = VGroup(cross(), note("no finite-difference derivative of ∞", 22, C_BAD)).arrange(RIGHT, buff=0.2)
        inf.move_to([2.9, 0.4, 0])
        self.at(48, FadeIn(gdots), FadeIn(inf), run_time=0.8)

        # cue 49-51: W is regular
        self.at(49, FadeOut(inf), run_time=0.3)
        ax2, labs2 = axes([0, 3, 1], [0, 1, 0.5], 4.8, 3.6, [3.3, -0.75, 0],
                          numbers_x=[(1, "1"), (2, "2"), (3, "3")], numbers_y=[(0.5, "0.5"), (1, "1")])
        xl2 = tex(r"r/M", 24, GREY_B).next_to(ax2.c2p(3, 0), RIGHT, buff=0.15)
        wt = tex(r"W=\psi^{-2}", 42, C_W).move_to([3.3, 2.0, 0])
        cw = curve(ax2, lambda r: (r / (r + 0.5)) ** 2, 0, 3, C_W)
        self.play(FadeIn(ax2), FadeIn(labs2), FadeIn(xl2), Write(wt), run_time=0.6)
        self.play(Create(cw), run_time=1.0)
        cap = DashedVMobject(curve(ax2, lambda r: 4 * r * r, 0, 0.5, YELLOW), num_dashes=16)
        ql = tex(r"W\approx\frac{4r^2}{M^2}\to 0", 34, YELLOW).next_to(ax2.c2p(0.5, 0.93), RIGHT, buff=0.15)
        self.at(50, Create(cap), Write(ql), run_time=1.2)
        safe = note("finite, smooth, safe to evolve", 24, C_W).move_to([3.3, -3.15, 0])
        self.at(51, FadeIn(safe), run_time=0.5)
        self.snap("regular")
        self.finish()


# ==========================================================================
# B6 -- the cost of W   (cues 52-56)
# ==========================================================================
class B6(SyncedScene):
    AUDIO_START, AUDIO_END = START["B6"], END["B6"]

    def construct(self):
        header = hdr("Change 1: the cost")
        self.add(header)
        cost = note("there is a cost", 34, C_PHI).move_to([0, 2.0, 0])
        self.at(52, FadeIn(cost), run_time=0.5)
        re_ = note("every place the equations use φ has to be rebuilt from W", 26).move_to([0, 1.1, 0])
        self.at(53, FadeIn(re_), run_time=0.7)
        g = tex(r"\partial_i\phi=-\frac{\partial_i W}{2\,W}", 68).move_to([0, -0.4, 0])
        self.at(54, Write(g), run_time=1.6)
        box = SurroundingRectangle(g[0][-2:], color=C_BAD, buff=0.1)
        dz = note("division by W, which → 0 at the puncture", 24, C_BAD).move_to([0, -2.0, 0])
        self.frac(54, 0.6, Create(box), FadeIn(dz), run_time=0.8)

        self.at(55, *[FadeOut(o) for o in [cost, re_, box, dz]], g.animate.move_to([0, 1.6, 0]),
                run_time=0.6)
        c1 = note("singular pieces cancel analytically in the full equations", 24, GREEN).move_to([0, 0.2, 0])
        fl = tex(r"\text{numerically:}\quad W\ \to\ \max(W,\,W_{\rm floor})", 40, YELLOW).move_to([0, -0.8, 0])
        self.play(FadeIn(c1), run_time=0.6)
        self.frac(55, 0.45, Write(fl), run_time=1.4)

        self.at(56, *[FadeOut(o) for o in [g, c1, fl]], run_time=0.4)
        t = note("one convention everywhere", 30, YELLOW).move_to([0, 1.8, 0])
        a = VGroup(chip("initial data", C_PSI, 30, fill=0.08), chip("right-hand sides", C_W, 30, fill=0.08),
                   chip("diagnostics", C_PHI, 30, fill=0.08)).arrange(RIGHT, buff=0.7).move_to([0, 0.3, 0])
        self.play(FadeIn(t), run_time=0.4)
        self.play(LaggedStart(*[FadeIn(o, shift=UP * 0.2) for o in a], lag_ratio=0.5), run_time=2.0)
        bad = note("mix φ in one piece with W in another → errors", 26, C_BAD).move_to([0, -1.6, 0])
        self.frac(56, 0.65, FadeIn(bad), run_time=0.6)
        self.snap("convention")
        self.finish()


# ==========================================================================
# B7 -- change 2: puncture data, Schwarzschild   (cues 57-61)
# ==========================================================================
class B7(SyncedScene):
    AUDIO_START, AUDIO_END = START["B7"], END["B7"]

    def construct(self):
        header = hdr("Change 2: Puncture Initial Data")
        self.at(57, Write(header), run_time=0.6)
        ks = card("last time: analytic Kerr-Schild data", C_PHI, 28, 8.0).move_to([0, 1.6, 0])
        self.play(FadeIn(ks), run_time=0.6)
        ex = VGroup(tick(), note("exact", 26, GREEN)).arrange(RIGHT, buff=0.2).move_to([0, 0.4, 0])
        self.frac(57, 0.25, FadeIn(ex), run_time=0.5)
        tied = note("but tied to one slicing and one set of coordinates", 26, ORANGE).move_to([0, -0.6, 0])
        self.frac(57, 0.45, FadeIn(tied), run_time=0.6)
        free = note("exactly what the evolution should now be free to change", 26, YELLOW).move_to([0, -1.6, 0])
        self.frac(57, 0.7, FadeIn(free), run_time=0.6)

        self.at(58, *[FadeOut(o) for o in [ks, ex, tied, free]], run_time=0.4)
        sw = chip("now: puncture initial data", GREEN, 34, fill=0.1).move_to([0, 0.8, 0])
        md = codetext("initial_data_mode = 2", {"initial_data_mode": BLUE, "2": ORANGE}, 34).move_to([0, -0.7, 0])
        self.play(FadeIn(sw), run_time=0.5)
        self.frac(58, 0.5, FadeIn(md), run_time=0.5)

        # cue 59: Schwarzschild, built up step by step
        self.at(59, FadeOut(sw), FadeOut(md), run_time=0.3)
        t = note("start with no spin: Schwarzschild, where everything is analytic", 24, YELLOW)
        t.move_to([0, 2.1, 0])
        l1 = eq(r"\gamma_{ij}=\psi^4\,\delta_{ij}\qquad\text{(conformally flat)}", 1.2, 38)
        l2 = eq(r"K_{ij}=0\qquad\text{(time-symmetric slice)}", 0.35, 38)
        l3 = eq(r"\mathcal{H}=0\quad\longrightarrow\quad\nabla^2\psi=0", -0.55, 38, C_PHI)
        l4 = eq(r"\psi=1+\frac{M}{2r}", -1.6, 46, C_PSI)
        l5 = eq(r"W=\psi^{-2},\quad\alpha=\psi^{-2},\quad\beta^i=0,\quad K_{ij}=0,\quad\gt_{ij}=\delta_{ij}",
                -2.8, 36, C_W)
        self.play(FadeIn(t), Write(l1), run_time=1.3)
        self.frac(59, 0.2, Write(l2), run_time=1.1)
        self.frac(59, 0.4, Write(l3), run_time=1.3)
        self.frac(59, 0.6, Write(l4), run_time=1.3)
        self.frac(59, 0.78, Write(l5), run_time=1.6)

        # cue 60-61: isotropic vs areal radius
        self.at(60, *[FadeOut(o) for o in [t, l1, l2, l3, l5]], l4.animate.move_to([0, 1.7, 0]),
                run_time=0.5)
        iso = note("r is the isotropic radius, not the areal radius", 30, YELLOW).move_to([0, 0.3, 0])
        self.play(FadeIn(iso), run_time=0.6)
        ar = tex(r"R=r\,\psi^2=r\Big(1+\frac{M}{2r}\Big)^2", 56).move_to([0, -1.4, 0])
        al = note("areal radius: a sphere at r has area 4πR²", 22).move_to([0, -2.8, 0])
        self.at(61, Write(ar), FadeIn(al), run_time=1.0)
        self.snap("radius")
        self.finish()


# ==========================================================================
# B8 -- areal radius minimum, wormhole   (cues 62-68)
# ==========================================================================
class B8(SyncedScene):
    AUDIO_START, AUDIO_END = START["B8"], END["B8"]

    def construct(self):
        header = hdr("The Puncture")
        self.add(header)
        ax, labs = axes([0, 2.5, 0.5], [0, 6, 2], 5.4, 4.0, [-3.4, -0.6, 0],
                        numbers_x=[(0.5, "M/2"), (1.5, r"3M/2"), (2.5, r"5M/2")],
                        numbers_y=[(2, "2M"), (4, "4M"), (6, "6M")])
        xl = tex("r", 28, GREY_B).next_to(ax.c2p(2.5, 0), RIGHT, buff=0.15)
        yl = tex("R", 28, GREY_B).next_to(ax.c2p(0, 6), UP, buff=0.15)
        fn = tex(r"R(r)=r\Big(1+\frac{M}{2r}\Big)^2", 36, C_PSI).move_to([-2.3, 1.6, 0])
        rhs = curve(ax, areal_R, 0.5, 2.5, C_PSI, 5)
        lhs = curve(ax, areal_R, 0.0506, 0.5, C_PHI, 5)
        mn = Dot(ax.c2p(0.5, 2), color=YELLOW, radius=0.1)
        mnl = tex(r"\min:\ r=\tfrac{M}{2},\ R=2M", 30, YELLOW).next_to(mn, DOWN, buff=0.45).shift(RIGHT * 0.9)
        self.at(62, FadeIn(ax), FadeIn(labs), FadeIn(xl), FadeIn(yl), FadeIn(fn), run_time=0.5)
        self.play(Create(rhs), FadeIn(mn), FadeIn(mnl), run_time=1.3)
        hz = DashedLine(ax.c2p(0, 2), ax.c2p(2.5, 2), color=YELLOW)
        ht = note("that is the horizon:\nthe throat of a wormhole", 24, YELLOW).move_to([3.4, 1.9, 0])
        self.at(63, Create(hz), FadeIn(ht), run_time=0.8)
        inside = note("r < M/2:  R → ∞ as r → 0", 22, C_PHI).move_to([-2.4, 0.5, 0])
        self.at(64, Create(lhs), FadeIn(inside), run_time=1.2)

        # cue 65-68: embedding diagram of the slice
        z, Rw, _ = embedding_profiles()
        half = len(z) // 2
        ctr = [3.4, -0.9, 0]
        top = embedding(z[half:], Rw[half:], ctr, color=C_PSI, nrings=5)
        bot = embedding(z[:half + 1], Rw[:half + 1], ctr, color=C_PHI, nrings=5)
        throat = Ellipse(width=2 * 0.34 * 2, height=0.22 * 0.34 * 2, color=YELLOW, stroke_width=5).move_to(ctr)
        self.at(65, FadeIn(top), FadeIn(bot), Create(throat), run_time=1.0)
        e1 = note("our asymptotically flat end   (r → ∞)", 20, C_PSI).move_to([3.4, 1.15, 0])
        e2 = note("a second asymptotically flat end", 20, C_PHI).move_to([3.4, -3.1, 0])
        self.at(66, FadeOut(ht), FadeIn(e1), FadeIn(e2), run_time=0.8)
        pt = Dot(ax.c2p(0.0506, areal_R(0.0506)), color=C_BAD, radius=0.09)
        ns = note("the puncture r = 0 is not a singularity", 24, WHITE).move_to([3.4, 1.9, 0])
        self.at(67, FadeIn(pt), FadeIn(ns), Flash(pt, color=C_BAD), run_time=1.0)
        e3 = note("r = 0 is the point at infinity of the other universe", 20, C_PHI).move_to([-3.4, -3.25, 0])
        self.at(68, e2.animate.set_color(YELLOW), FadeIn(e3), run_time=0.9)
        self.snap("wormhole")
        self.finish()


# ==========================================================================
# B9 -- pre-collapsed lapse   (cues 69-72)
# ==========================================================================
class B9(SyncedScene):
    AUDIO_START, AUDIO_END = START["B9"], END["B9"]

    def construct(self):
        header = hdr("The Pre-collapsed Lapse")
        self.at(69, Write(header), run_time=0.6)
        a = tex(r"\alpha\big|_{t=0}=\psi^{-2}", 52, C_A).move_to([3.3, 1.6, 0])
        self.play(Write(a), run_time=1.0)
        ax, labs = axes([0, 4, 1], [-1, 1, 0.5], 6.4, 4.4, [-3.0, -0.5, 0],
                        numbers_x=[], numbers_y=[(-1, "-1"), (1, "1")])
        zero = DashedLine(ax.c2p(0, 0), ax.c2p(4, 0), color=GREY_D)
        zl = tex("0", 22, GREY_B).next_to(ax.c2p(0, 0), LEFT, buff=0.12)
        th = DashedLine(ax.c2p(0.5, -1), ax.c2p(0.5, 1), color=GREY_D)
        thl = tex(r"r=M/2", 24, GREY_B).next_to(ax.c2p(0.5, -1), DOWN, buff=0.12)
        xl = tex("r/M", 26, GREY_B).next_to(ax.c2p(4, -1), DOWN, buff=0.15)
        self.frac(69, 0.5, FadeIn(ax), FadeIn(labs), FadeIn(zero), FadeIn(zl), FadeIn(th), FadeIn(thl),
                  FadeIn(xl), run_time=0.6)
        stat = curve(ax, lambda r: (1 - 0.5 / r) / (1 + 0.5 / r) if r > 0 else -1.0, 0, 4, C_BAD)
        sl = tex(r"\alpha_{\rm static}=\frac{1-M/2r}{1+M/2r}", 34, C_BAD).move_to([3.3, 0.2, 0])
        neg = note("negative inside the throat: useless", 22, C_BAD).move_to([3.3, -0.55, 0])
        self.at(70, Create(stat), Write(sl), run_time=1.4)
        self.frac(70, 0.55, FadeIn(neg), run_time=0.5)
        pc = curve(ax, lambda r: (r / (r + 0.5)) ** 2, 0, 4, C_A, 5)
        props = note("1 at infinity, positive everywhere,\n0 at the puncture", 22, C_A).move_to([3.3, -1.45, 0])
        self.at(71, Create(pc), FadeIn(props), run_time=1.4)
        gt = note("close to where the evolved lapse\nends up anyway: less initial\ngauge transient", 22, YELLOW)
        gt.move_to([3.3, -2.75, 0])
        self.at(72, FadeIn(gt), run_time=0.7)
        self.snap("lapse")
        self.finish()


# ==========================================================================
# B10 -- Bowen-York   (cues 73-81)
# ==========================================================================
class B10(SyncedScene):
    AUDIO_START, AUDIO_END = START["B10"], END["B10"]

    def construct(self):
        header = hdr("Adding Spin: Bowen-York")
        self.at(73, Write(header), run_time=0.6)
        t = tex(r"a\neq 0", 56, YELLOW).move_to([0, 2.0, 0])
        k = VGroup(chip("conformally flat metric", C_PSI, 28, fill=0.08),
                   chip("trace  K = 0", C_W, 28, fill=0.08)).arrange(RIGHT, buff=0.8).move_to([0, 0.5, 0])
        m = note("→ the momentum constraint can be solved analytically", 28, GREEN).move_to([0, -1.1, 0])
        self.play(FadeIn(t), run_time=0.4)
        self.frac(73, 0.25, FadeIn(k), run_time=0.7)
        self.frac(73, 0.6, FadeIn(m), run_time=0.6)

        # cue 74: components on the y = 0 cartoon plane
        self.at(74, *[FadeOut(o) for o in [t, k, m]], run_time=0.4)
        org = np.array([-5.2, -0.9, 0])
        plane = Rectangle(width=2.8, height=3.8, stroke_width=0, fill_color=C_PSI,
                          fill_opacity=0.15).move_to(org + RIGHT * 1.4)
        zax = Arrow(org + DOWN * 2.0, org + UP * 2.5, buff=0, color=WHITE, stroke_width=4)
        xax = Arrow(org, org + RIGHT * 3.1, buff=0, color=WHITE, stroke_width=4)
        zl = tex("z", 30).next_to(zax, UP, buff=0.1)
        xl = tex("x", 30).next_to(xax, RIGHT, buff=0.1)
        spin = Arc(radius=0.45, start_angle=0, angle=1.6 * PI, color=YELLOW, stroke_width=4).add_tip(
            tip_length=0.18).stretch(0.35, 1).move_to(org + UP * 1.7)
        sl = tex("S=aM", 32, YELLOW).next_to(spin, RIGHT, buff=0.15)
        hole = Dot(org, radius=0.13, color=YELLOW)
        pl = note("y = 0 plane (cartoon method)", 18, C_PSI).move_to([-4.2, -3.2, 0])
        self.play(FadeIn(plane), GrowArrow(zax), GrowArrow(xax), FadeIn(zl), FadeIn(xl), FadeIn(hole),
                  Create(spin), FadeIn(sl), FadeIn(pl), run_time=1.2)
        d = eq(r"\text{conformal extrinsic curvature }\Ab_{ij}\text{; nonzero components:}", 1.7, 32,
               x=-1.3, maxw=7.6)
        c1 = eq(r"\Ab_{xy}=\frac{3Sx^2}{r^5}", 0.5, 46, C_W, x=-1.0)
        c2 = eq(r"\Ab_{yz}=\frac{3Sxz}{r^5}", -0.8, 46, C_W, x=-1.0)
        c3 = eq(r"\tilde A_{ij}=\psi^{-6}\,\Ab_{ij}", -2.1, 40, x=-1.0)
        self.frac(74, 0.2, FadeIn(d), run_time=0.8)
        self.frac(74, 0.45, Write(c1), run_time=1.3)
        self.frac(74, 0.6, Write(c2), run_time=1.3)
        self.frac(74, 0.8, Write(c3), run_time=1.3)

        # cue 75-76: the scalar that sources the Hamiltonian constraint
        self.at(75, *[FadeOut(o) for o in [plane, zax, xax, zl, xl, spin, sl, hole, pl, d, c1, c2, c3]],
                run_time=0.4)
        w = note("what these combine into", 28, YELLOW).move_to([0, 1.8, 0])
        self.play(FadeIn(w), run_time=0.5)
        s = tex(r"\Ab_{ij}\Ab^{ij}=\frac{18\,S^2\sin^2\theta}{r^6}", 60, C_PHI).move_to([0, 0.0, 0])
        sn = note("the source term of the Hamiltonian constraint", 24).move_to([0, -1.6, 0])
        self.at(76, Write(s), FadeIn(sn), run_time=1.6)

        # cue 77-79
        self.at(77, *[FadeOut(o) for o in [w, sn]], s.animate.scale(0.6).move_to([0, -2.6, 0]), run_time=0.6)
        nl = note("the Hamiltonian constraint is no longer Laplace's equation", 26, ORANGE).move_to([0, 1.9, 0])
        self.play(FadeIn(nl), run_time=0.5)
        ham = tex(r"\nabla^2\psi+\tfrac18\,\psi^{-7}\,\Ab_{ij}\Ab^{ij}=0", 60).move_to([0, 0.4, 0])
        self.at(78, Write(ham), run_time=1.2)
        nc = note("no closed-form solution: solve numerically", 28, YELLOW).move_to([0, -1.2, 0])
        self.at(79, FadeIn(nc), run_time=0.6)

        # cue 80-81
        self.at(80, *[FadeOut(o) for o in [nl, nc, s]], ham.animate.move_to([0, 1.7, 0]), run_time=0.6)
        bad = VGroup(cross(), note("ψ is singular: don't finite-difference a singular function", 26, C_BAD))
        bad.arrange(RIGHT, buff=0.25).move_to([0, 0.1, 0])
        self.play(FadeIn(bad), run_time=0.6)
        sp = note("so split off the singular part by hand", 30, GREEN).move_to([0, -1.6, 0])
        self.at(81, FadeIn(sp, shift=UP * 0.2), run_time=0.6)
        self.snap("by")
        self.finish()


# ==========================================================================
# B11 -- solving for chi   (cues 82-95)
# ==========================================================================
class B11(SyncedScene):
    AUDIO_START, AUDIO_END = START["B11"], END["B11"]

    def construct(self):
        header = hdr("Solving for the Correction")
        self.add(header)
        sp = tex(r"\psi=\psi_s+\chi,\qquad\psi_s=1+\frac{M}{2r}", 52).move_to([0, 1.4, 0])
        a = tex(r"\psi_s:\ \text{the }1/r\text{ singularity, carried analytically}", 36, C_PSI).move_to([0, 0.1, 0])
        b = tex(r"\chi:\ \text{the smooth correction the computer solves for}", 36, C_W).move_to([0, -0.6, 0])
        c = note("(χ here is not a BSSN evolution variable)", 18, FG_DIM).move_to([0, -1.3, 0])
        self.at(82, Write(sp), run_time=1.2)
        self.play(FadeIn(a), run_time=0.5)
        self.frac(82, 0.55, FadeIn(b), FadeIn(c), run_time=0.6)

        self.at(83, *[FadeOut(o) for o in [sp, a, b, c]], run_time=0.4)
        chi = tex(r"\nabla^2\chi+\tfrac18\,(\psi_s+\chi)^{-7}\,\Ab_{ij}\Ab^{ij}=0", 48, C_W).move_to([0, 2.0, 0])
        self.play(Write(chi), run_time=1.6)
        two = note("two things make this well behaved", 26, YELLOW).move_to([0, 0.8, 0])
        self.at(84, FadeIn(two), run_time=0.5)

        # cue 85-88: the source goes to zero
        self.at(85, FadeOut(two), run_time=0.3)
        f1 = eq(r"\text{1.\quad near the puncture:}\quad\psi\approx\frac{M}{2r}", 0.8, 36, maxw=7.0)
        f2 = eq(r"\psi^{-7}\sim r^{7}", -0.3, 40, C_PSI, x=LEFT_X + 0.8)
        f3 = eq(r"\Ab_{ij}\Ab^{ij}\sim r^{-6}", -1.3, 40, C_PHI, x=LEFT_X + 0.8)
        f4 = eq(r"\psi^{-7}\,\Ab_{ij}\Ab^{ij}\sim r\ \to\ 0", -2.5, 44, YELLOW, x=LEFT_X + 0.8)
        self.play(Write(f1), run_time=1.2)
        self.at(86, Write(f2), run_time=1.0)
        self.at(87, Write(f3), run_time=0.9)
        self.play(Write(f4), run_time=1.1)
        S = 0.5
        src = lambda r: 0.0 if r <= 0 else 0.125 * (1 + 0.5 / r) ** -7 * 18 * S * S / r ** 6
        ax, labs = axes([0, 3, 1], [0, 0.4, 0.1], 4.6, 3.0, [3.6, -1.0, 0],
                        numbers_x=[(1, "1"), (2, "2"), (3, "3")], numbers_y=[(0.2, "0.2"), (0.4, "0.4")])
        xl = tex("r/M", 24, GREY_B).next_to(ax.c2p(3, 0), DOWN, buff=0.45)
        yl = note("the source, equator, S = 0.5 M²", 18).next_to(ax, UP, buff=0.15)
        sc = curve(ax, src, 0, 3, YELLOW)
        self.at(88, FadeIn(ax), FadeIn(labs), FadeIn(xl), FadeIn(yl), Create(sc), run_time=1.6)
        z = note("goes to zero instead of blowing up", 20, YELLOW).move_to([3.6, -3.1, 0])
        self.play(FadeIn(z), run_time=0.4)

        sm = note("2.  χ is smooth, so finite differences of it are meaningful", 28, C_W).move_to([0, -0.4, 0])
        self.at(89, *[FadeOut(o) for o in [f1, f2, f3, f4, ax, labs, xl, yl, sc, z]], FadeIn(sm), run_time=0.8)

        # cue 90-92: why not just psi_s
        q = tex(r"\text{why not just use }\psi_s\text{ and skip the solve?}", 44, ORANGE).move_to([0, 0.7, 0])
        self.at(90, FadeOut(sm), FadeIn(q), run_time=0.6)
        v = tex(r"\mathcal{H}\big[\psi_s\big]\ \propto\ \nabla^2\psi_s+\tfrac18\,\psi_s^{-7}\Ab_{ij}\Ab^{ij}"
                r"=\tfrac18\,\psi_s^{-7}\Ab_{ij}\Ab^{ij}\neq 0", 38, C_BAD).move_to([0, -0.8, 0])
        clamp_width(v)
        vl = note("violates the Hamiltonian constraint at t = 0 by exactly the dropped source", 24)
        vl.move_to([0, -1.8, 0])
        self.at(91, Write(v), run_time=1.6)
        self.play(FadeIn(vl), run_time=0.5)
        fr = note("an error that can be avoided for free", 28, GREEN).move_to([0, -2.8, 0])
        self.at(92, FadeIn(fr), run_time=0.5)

        # cue 93-95: the discrete problem
        self.at(93, *[FadeOut(o) for o in [chi, q, v, vl, fr]], run_time=0.4)
        org = np.array([-5.3, -0.6, 0])
        dom = lattice([org[0], org[1] - 2.2], 8, 11, 0.4, GREY_D, 1.2)
        axis = Line(org + DOWN * 2.2, org + UP * 2.2, color=C_PHI, stroke_width=6)
        outer = VGroup(Line(org + UP * 2.2, org + np.array([3.2, 2.2, 0])),
                       Line(org + np.array([3.2, 2.2, 0]), org + np.array([3.2, -2.2, 0])),
                       Line(org + np.array([3.2, -2.2, 0]), org + DOWN * 2.2))
        outer.set_color(C_PSI).set_stroke(width=6)
        punct = Dot(org + DOWN * 0.2, radius=0.13, color=YELLOW)
        xl = note("x: cylindrical radius  →", 18).move_to([-3.7, -3.2, 0])
        zl = tex("z", 30).next_to(axis, UP, buff=0.1)
        self.play(FadeIn(dom), Create(axis), Create(outer), FadeIn(punct), FadeIn(xl), FadeIn(zl),
                  run_time=1.0)
        t1 = eq(r"\text{axisymmetric Laplacian on the }(x,z)\text{ half-plane:}", 1.8, 32, x=-1.2, maxw=7.6)
        lap = eq(r"\nabla^2\chi=\partial_x^2\chi+\frac1x\,\partial_x\chi+\partial_z^2\chi", 0.7, 44, x=-0.9)
        self.play(FadeIn(t1), Write(lap), run_time=1.6)
        t2 = eq(r"\text{on the axis }(x=0)\text{, regularity gives:}", -0.3, 32, C_PHI, x=-1.2, maxw=7.6)
        lap0 = eq(r"\nabla^2\chi=2\,\partial_x^2\chi+\partial_z^2\chi", -1.05, 44, C_PHI, x=-0.9)
        self.at(94, FadeIn(t2), Write(lap0), run_time=1.4)
        bc = VGroup(note("damped iterative relaxation", 24, YELLOW),
                    note("χ = 0 at the outer boundary", 22, C_PSI),
                    note("χ = 0 at the puncture", 22, YELLOW),
                    note("regularity on the axis", 22, C_PHI))
        bc.arrange(DOWN, aligned_edge=LEFT, buff=0.18).move_to([-1.0, -2.55, 0], aligned_edge=LEFT)
        self.at(95, FadeIn(bc[0]), run_time=0.6)
        self.frac(95, 0.3, FadeIn(bc[1]), Indicate(outer, color=WHITE, scale_factor=1.02), run_time=0.9)
        self.frac(95, 0.55, FadeIn(bc[2]), Flash(punct, color=YELLOW), run_time=0.9)
        self.frac(95, 0.8, FadeIn(bc[3]), Indicate(axis, color=WHITE, scale_factor=1.02), run_time=0.9)
        self.snap("solve")
        self.finish()


# ==========================================================================
# B12 -- the tradeoff   (cues 96-100)
# ==========================================================================
class B12(SyncedScene):
    AUDIO_START, AUDIO_END = START["B12"], END["B12"]

    def construct(self):
        header = hdr("The Tradeoff")
        self.at(96, Write(header), run_time=0.6)
        ok = VGroup(tick(), note("puncture-compatible", 30, GREEN)).arrange(RIGHT, buff=0.25)
        no = VGroup(cross(), note("not a slice of Kerr", 30, C_BAD)).arrange(RIGHT, buff=0.25)
        v = VGroup(ok, no).arrange(DOWN, buff=0.6, aligned_edge=LEFT).move_to([0, 0.3, 0])
        self.play(FadeIn(ok), run_time=0.5)
        self.frac(96, 0.5, FadeIn(no), run_time=0.5)

        self.at(97, FadeOut(v), run_time=0.3)
        fl = note("Bowen-York: conformally flat.   Kerr: not.", 26, YELLOW).move_to([0, 2.0, 0])
        ctr = np.array([0, -0.4, 0])
        bh = Circle(radius=0.45, color=YELLOW, fill_color=BLACK, fill_opacity=1).move_to(ctr)
        ex = note("extra gravitational-wave content that does not\nbelong to a stationary black hole", 24)
        ex.move_to([0, -3.0, 0])
        self.play(FadeIn(fl), FadeIn(bh), run_time=0.6)
        self.frac(97, 0.45, FadeIn(ex), run_time=0.5)

        # cue 98: junk radiation leaves
        jr = note("junk radiation: emitted, then the hole settles down", 26, ORANGE).move_to([0, 1.3, 0])
        self.at(98, FadeIn(jr), run_time=0.5)
        tr = ValueTracker(0.0)

        def waves():
            g = VGroup()
            for k in range(4):
                r = 0.5 + 3.6 * (tr.get_value() - 0.18 * k)
                if 0.5 < r < 2.6:
                    g.add(Circle(radius=r, color=ORANGE, stroke_width=3).move_to(ctr)
                          .set_stroke(opacity=max(0.0, 1 - (r - 0.5) / 2.1)).stretch(0.6, 1))
            return g

        w = always_redraw(waves)
        self.add(w)
        self.play(tr.animate.set_value(1.3), rate_func=linear,
                  run_time=CUES[99].start - self.AUDIO_START - self.time)
        w.clear_updaters()
        self.remove(w)

        # cue 99-100: spin limit and bare parameters
        self.at(99, *[FadeOut(o) for o in [fl, bh, ex, jr]], run_time=0.4)
        lim = note("conformally flat Bowen-York data cannot reach arbitrarily high spin", 24, YELLOW)
        lim.move_to([0, 2.0, 0])
        line = NumberLine(x_range=[0, 1, 0.2], length=9.0, color=GREY_B).move_to([0, 0.6, 0])
        nums = VGroup(*[tex(s, 26, GREY_B).next_to(line.n2p(val), DOWN, buff=0.2)
                        for val, s in ((0, "0"), (0.2, "0.2"), (0.4, "0.4"), (0.6, "0.6"), (0.8, "0.8"), (1, "1"))])
        al = tex("a/M", 32).next_to(line, RIGHT, buff=0.3)
        self.play(FadeIn(lim), Create(line), FadeIn(nums), FadeIn(al), run_time=1.0)
        reach = Line(line.n2p(0), line.n2p(0.93), color=GREEN, stroke_width=9)
        mark = Line(line.n2p(0.93) + DOWN * 0.3, line.n2p(0.93) + UP * 0.3, color=C_BAD, stroke_width=6)
        ml = tex(r"a/M\approx 0.93", 36, C_BAD).next_to(mark, UP, buff=0.15)
        self.at(100, Create(reach), Create(mark), Write(ml), run_time=1.2)
        bare = tex(r"M,\ S\ \text{in the puncture data}\;\neq\;\text{final mass and spin}", 38).move_to([0, -1.2, 0])
        bn = note("they are bare parameters", 26, ORANGE).move_to([0, -2.0, 0])
        hd = chip("another reason to need horizon diagnostics", GREEN, 28, fill=0.08).move_to([0, -3.0, 0])
        self.frac(100, 0.35, Write(bare), FadeIn(bn), run_time=1.6)
        self.frac(100, 0.75, FadeIn(hd, shift=UP * 0.15), run_time=0.7)
        self.snap("tradeoff")
        self.finish()


# ==========================================================================
# B13 -- change 3: the lapse   (cues 101-112)
# ==========================================================================
class B13(SyncedScene):
    AUDIO_START, AUDIO_END = START["B13"], END["B13"]

    def construct(self):
        header = hdr("Change 3: a Dynamical Gauge")
        self.at(101, Write(header), run_time=0.6)
        imp = chip("arguably the most important change", YELLOW, 32, fill=0.1).move_to([0, 0.3, 0])
        self.play(FadeIn(imp), run_time=0.5)

        self.at(102, FadeOut(imp), run_time=0.3)
        fr = card("last time: gauge frozen to an analytic background", C_PHI, 28).move_to([0, 1.4, 0])
        self.play(FadeIn(fr), run_time=0.6)
        nr = note("lapse and shift never respond to the actual evolution", 28, ORANGE).move_to([0, -0.1, 0])
        self.at(103, FadeIn(nr), run_time=0.5)
        die = note("a big part of why the old code died", 28, C_BAD).move_to([0, -1.3, 0])
        self.at(104, FadeIn(die), run_time=0.6)

        self.at(105, *[FadeOut(o) for o in [fr, nr, die]], run_time=0.4)
        mp = chip("now: evolve the gauge too (moving-puncture form)", GREEN, 32, fill=0.1).move_to([0, 0.3, 0])
        clamp_width(mp)
        self.play(FadeIn(mp, shift=UP * 0.2), run_time=0.6)

        # cue 106: 1+log
        self.at(106, FadeOut(mp), run_time=0.3)
        opl = note("slicing: 1+log", 28, C_A).move_to([0, 2.1, 0])
        law = tex(r"\adv\,\alpha=-2\,\alpha K", 56, C_A).move_to([0, 1.0, 0])
        code = codetext("slicing_mode = 0", {"slicing_mode": BLUE, "0": ORANGE}, 26)
        code.move_to([0, -0.1, 0])
        self.play(FadeIn(opl), Write(law), FadeIn(code), run_time=1.3)

        # cue 107: intuition chain
        chain = VGroup(chip("volume shrinks fast", C_PSI, 26), chip("K gets large", C_PHI, 26),
                       chip("lapse driven to 0", C_A, 26)).arrange(RIGHT, buff=1.0).move_to([0, -1.7, 0])
        arr = VGroup(*[Arrow(chain[i].get_right(), chain[i + 1].get_left(), buff=0.08, color=WHITE,
                             max_tip_length_to_length_ratio=0.25) for i in range(2)])
        kn = note("K measures how fast volume is shrinking", 22).move_to([0, -2.8, 0])
        self.at(107, FadeIn(kn), run_time=0.5)
        self.frac(107, 0.35, FadeIn(chain[0]), run_time=0.5)
        self.frac(107, 0.6, GrowArrow(arr[0]), FadeIn(chain[1]), run_time=0.6)
        self.frac(107, 0.8, GrowArrow(arr[1]), FadeIn(chain[2]), run_time=0.6)

        # cue 108-110: spacetime diagram (schematic)
        self.at(108, *[FadeOut(o) for o in [opl, code, chain, arr, kn]],
                law.animate.scale(0.65).move_to([3.3, 2.0, 0]), run_time=0.6)
        x0, x1, y0 = -6.0, -0.4, -2.7
        xax = Arrow([x0, y0, 0], [x1 + 0.4, y0, 0], buff=0, color=GREY_B, stroke_width=3,
                    max_tip_length_to_length_ratio=0.04)
        tax = Arrow([x0, y0, 0], [x0, 2.2, 0], buff=0, color=GREY_B, stroke_width=3,
                    max_tip_length_to_length_ratio=0.04)
        al = note("space", 18).move_to([x1, y0 - 0.3, 0])
        tl = note("time", 18).move_to([x0 + 0.45, 2.1, 0])
        sx = np.linspace(x0, x0 + 2.6, 27)
        sing = VMobject(color=C_BAD, stroke_width=5).set_points_as_corners(
            [np.array([x, 0.55 + 0.11 * (-1) ** i - 0.02 * i, 0]) for i, x in enumerate(sx)])
        singl = note("singularity", 20, C_BAD).move_to([-4.6, 1.15, 0])

        def slice_curve(level, color):
            stall = 2.7 * (1 - math.exp(-level / 2.7))          # height reached next to the hole
            f = lambda x: y0 + stall + (level - stall) * (1 - math.exp(-((x - x0) / 1.8) ** 2))
            return ParametricFunction(lambda s: np.array([s, f(s), 0]), t_range=[x0, x1], color=color,
                                      stroke_width=3)

        slices = VGroup(*[slice_curve(0.5 * i, C_A) for i in range(1, 10)])
        sch = note("schematic", 16, FG_DIM).move_to([-1.0, -3.2, 0])
        s1 = note("small lapse: proper time\nadvances slowly there", 24).move_to([3.3, 0.6, 0])
        s2 = note("the slices stall before\nreaching the singularity", 24, C_A).move_to([3.3, -0.6, 0])
        self.play(FadeIn(xax), FadeIn(tax), FadeIn(al), FadeIn(tl), Create(sing), FadeIn(singl),
                  FadeIn(sch), FadeIn(s1), run_time=0.9)
        self.play(LaggedStart(*[Create(s) for s in slices], lag_ratio=0.3), run_time=3.2)
        self.play(FadeIn(s2), run_time=0.5)
        s3 = note("→ long evolutions without excision", 24, GREEN).move_to([3.3, -1.7, 0])
        self.at(109, FadeIn(s3), run_time=0.6)
        sa = chip("singularity-avoiding slicing", GREEN, 26, fill=0.1).move_to([3.3, -2.7, 0])
        self.at(110, FadeIn(sa, shift=UP * 0.15), run_time=0.5)

        # cue 111-112: advection term
        self.at(111, *[FadeOut(o) for o in [xax, tax, al, tl, sing, singl, slices, sch, s1, s2, s3, sa]],
                law.animate.scale(1 / 0.65).move_to([0, 1.3, 0]), run_time=0.7)
        adv = tex(r"\beta^j\partial_j\alpha\ \ \text{(advection term)}", 40, C_B).move_to([0, -0.1, 0])
        self.play(Write(adv), run_time=1.0)
        w = VGroup(tick(), note("with it: a truly stationary solution is admitted", 26, GREEN))
        w.arrange(RIGHT, buff=0.2).move_to([0, -1.4, 0])
        wo = tex(r"\text{without it, stationarity would require }K=0", 38, ORANGE).move_to([0, -2.5, 0])
        self.at(112, FadeIn(w), run_time=0.6)
        self.frac(112, 0.45, Write(wo), run_time=1.4)
        self.snap("advect")
        self.finish()


# ==========================================================================
# B14 -- Gamma-driver   (cues 113-124)
# ==========================================================================
class B14(SyncedScene):
    AUDIO_START, AUDIO_END = START["B14"], END["B14"]

    def construct(self):
        header = hdr("Shift: the Gamma-driver")
        self.at(113, Write(header), run_time=0.6)
        ne = note("singularity-avoiding slices are not enough on their own", 28, ORANGE).move_to([0, 0.5, 0])
        self.play(FadeIn(ne), run_time=0.5)

        # cue 114: slice stretching (schematic radial grid)
        self.at(114, FadeOut(ne), run_time=0.3)
        q = np.linspace(0, 1, 11)
        rows = lambda pos, y, col: VGroup(Line([-5.5, y, 0], [5.5, y, 0], color=GREY_D),
                                          *[Dot([-5.5 + 11 * p, y, 0], radius=0.09, color=col) for p in pos])
        before = rows(q, 1.2, C_PSI)
        bl = note("grid points in physical distance, before", 20, C_PSI).move_to([0, 1.8, 0])
        after = rows(q, -0.4, C_BAD)
        al = note("as the lapse collapses, the slice stretches radially", 22, C_BAD).move_to([0, 0.3, 0])
        self.play(FadeIn(before), FadeIn(bl), FadeIn(after), FadeIn(al), run_time=0.8)
        stretched = rows(q ** 2.4, -0.4, C_BAD)
        self.play(Transform(after, stretched), run_time=2.2)
        gr = note("the conformal metric develops gradients the grid cannot resolve   (schematic)", 22)
        gr.move_to([0, -1.5, 0])
        self.frac(114, 0.6, FadeIn(gr), run_time=0.6)

        # cue 115: the driver equations
        self.at(115, *[FadeOut(o) for o in [before, bl, after, al, gr]], run_time=0.4)
        sh = note("the shift counters the stretching: a hyperbolic equation", 26, C_B).move_to([0, 2.1, 0])
        e1 = tex(r"\adv\,\beta^i=\tfrac34\,B^i", 50, C_B).move_to([0, 1.0, 0])
        e2 = tex(r"\adv\,B^i=\adv\,\Gt^i-\eta\,B^i", 50, C_B).move_to([0, -0.2, 0])
        self.play(FadeIn(sh), Write(e1), run_time=1.2)
        self.play(Write(e2), run_time=1.4)
        g = tex(r"\Gt^i=-\partial_j\gt^{ij}", 48, YELLOW).move_to([0, -1.6, 0])
        gl = note("BSSN variable measuring how the conformal metric is stretched", 22).move_to([0, -2.5, 0])
        self.at(116, Write(g), FadeIn(gl), run_time=1.2)
        fz = tex(r"\text{the driver pushes }\Gt^i\text{ toward frozen}\ \to\ \text{coordinates stop stretching}",
                 32, GREEN)
        fz.move_to([0, -3.15, 0])
        self.at(117, FadeIn(fz), run_time=0.8)

        # cue 118-121: gauge-mode speeds
        self.at(118, *[FadeOut(o) for o in [sh, e2, g, gl, fz]], e1.animate.move_to([0, 1.9, 0]),
                run_time=0.6)
        three = SurroundingRectangle(e1[0][-5:-2], color=YELLOW, buff=0.1)
        na = note("the 3/4 is not arbitrary", 28, YELLOW).move_to([0, 0.7, 0])
        self.play(Create(three), FadeIn(na), run_time=0.6)
        sp = note("it sets the speed of the shift's own wave modes (far field)", 24).move_to([0, 0.0, 0])
        self.at(119, FadeIn(sp), run_time=0.5)
        tr = ValueTracker(0.02)
        cl, cr_ = np.array([-3.4, -1.7, 0]), np.array([3.4, -1.7, 0])
        ref = VGroup(*[DashedVMobject(Circle(radius=1.15, color=GREY_D).move_to(c), num_dashes=40)
                       for c in (cl, cr_)])
        ring1 = always_redraw(lambda: Circle(radius=1.15 * tr.get_value(), color=C_A,
                                             stroke_width=5).move_to(cl))
        ring2 = always_redraw(lambda: Circle(radius=1.15 * tr.get_value() * math.sqrt(3) / 2,
                                             color=C_B, stroke_width=5).move_to(cr_))
        l1 = tex(r"\text{longitudinal: }v=c", 36, C_A).move_to([-3.4, -0.3, 0])
        l2 = tex(r"\text{transverse: }v=\tfrac{\sqrt3}{2}\,c", 36, C_B).move_to([3.4, -0.3, 0])
        rl = note("dashed: a light signal", 16, FG_DIM).move_to([0, -3.2, 0])
        self.at(120, FadeOut(na), FadeOut(sp), FadeOut(three), FadeIn(ref), FadeIn(l1), FadeIn(rl),
                run_time=0.5)
        self.add(ring1)
        self.play(tr.animate.set_value(1.0), rate_func=linear, run_time=2.6)
        tr.set_value(0.02)
        self.add(ring2)
        self.at(121, FadeIn(l2), run_time=0.4)
        self.play(tr.animate.set_value(1.0), rate_func=linear, run_time=2.8)

        # cue 122-123: damping
        self.at(122, *[FadeOut(o) for o in [e1, ref, l1, l2, rl]], FadeOut(ring1), FadeOut(ring2),
                run_time=0.4)
        ring1.clear_updaters()
        ring2.clear_updaters()
        et = tex(r"\eta:\ \text{damping parameter, units of }1/M", 40, YELLOW).move_to([0, 2.0, 0])
        ax, _ = axes([0, 10, 2], [-1.2, 1.2, 1], 8.0, 2.8, [-1.0, -0.4, 0])
        un = curve(ax, lambda t: math.cos(2.4 * t), 0, 10, C_BAD, 3)
        da = curve(ax, lambda t: math.exp(-0.55 * t) * math.cos(2.4 * t), 0, 10, C_W, 5)
        u_l = note("η = 0: rings", 22, C_BAD).move_to([4.6, 0.5, 0])
        d_l = note("damped", 22, C_W).move_to([4.2, -0.4, 0])
        xl = note("time  (schematic)", 18).next_to(ax, DOWN, buff=0.15)
        self.play(Write(et), FadeIn(ax), FadeIn(xl), Create(un), FadeIn(u_l), run_time=1.6)
        self.frac(122, 0.6, Create(da), FadeIn(d_l), run_time=1.2)
        ev = tex(r"\eta\sim\frac{2}{M}", 56, C_W).move_to([0, -2.8, 0])
        self.at(123, Write(ev), run_time=0.9)

        # cue 124: eta moves the coordinate horizon
        self.at(124, *[FadeOut(o) for o in [ax, un, da, u_l, d_l, xl]], ev.animate.move_to([0, 1.0, 0]),
                run_time=0.6)
        pn = note("η is not purely numerical:\nit changes where the horizon sits in coordinates", 24, ORANGE)
        pn.move_to([0, -0.15, 0])
        h1 = VGroup(Circle(radius=0.55, color=YELLOW), tex(r"\eta_1", 30)).move_to([-2.2, -1.6, 0])
        h2 = VGroup(Circle(radius=0.85, color=YELLOW), tex(r"\eta_2", 30)).move_to([2.2, -1.6, 0])
        same = note("when comparing two runs, use the same η   (schematic)", 24, YELLOW).move_to([0, -3.05, 0])
        self.play(FadeIn(pn), run_time=0.6)
        self.frac(124, 0.35, Create(h1), Create(h2), run_time=1.0)
        self.frac(124, 0.7, FadeIn(same), run_time=0.6)
        self.snap("eta")
        self.finish()


# ==========================================================================
# B15 -- mode 3 vs mode 4   (cues 125-130)
# ==========================================================================
class B15(SyncedScene):
    AUDIO_START, AUDIO_END = START["B15"], END["B15"]

    def construct(self):
        header = hdr("Two Versions of the Shift")
        self.at(125, Write(header), run_time=0.5)
        a_t = note("mode 3: advective", 30, C_B).move_to([-3.4, 1.9, 0])
        a1 = tex(r"\adv\,\beta^i=\tfrac34 B^i", 34).move_to([-3.4, 0.9, 0])
        a2 = tex(r"\adv\,B^i=\adv\,\Gt^i-\eta B^i", 34).move_to([-3.4, 0.0, 0])
        self.at(126, FadeIn(a_t), Write(a1), Write(a2), run_time=1.6)
        car = note("gauge fields are carried along with the shift:\nwhat you want if the puncture moves", 22, C_B)
        car.move_to([-3.4, -1.3, 0])
        self.at(127, FadeIn(car), run_time=0.8)
        b_t = note("mode 4: non-advective", 30, C_PHI).move_to([3.4, 1.9, 0])
        b1 = tex(r"\partial_t\,\beta^i=\tfrac34 B^i", 34).move_to([3.4, 0.9, 0])
        b2 = tex(r"\partial_t B^i=\partial_t\Gt^i-\eta B^i", 34).move_to([3.4, 0.0, 0])
        drop = note("simply drops the advection terms", 22, C_PHI).move_to([3.4, -1.3, 0])
        div = DashedLine([0, 2.2, 0], [0, -1.7, 0], color=GREY_D)
        self.at(128, Create(div), FadeIn(b_t), Write(b1), Write(b2), FadeIn(drop), run_time=1.6)
        ex = chip("both are exposed in the code", GREEN, 28, fill=0.08).move_to([0, -2.4, 0])
        self.at(129, FadeIn(ex), run_time=0.7)
        dk = note("stability depends on the mode and the initial data: test each case", 22, YELLOW)
        dk.move_to([0, -3.15, 0])
        self.at(130, FadeIn(dk), run_time=0.7)
        self.snap("modes")
        self.finish()


# ==========================================================================
# B16 -- wormhole to trumpet   (cues 131-139)
# ==========================================================================
class B16(SyncedScene):
    AUDIO_START, AUDIO_END = START["B16"], END["B16"]

    def construct(self):
        header = hdr("Where the Gauge Takes the Spacetime")
        self.at(131, Write(header), run_time=0.6)
        z, Rw, Rt = embedding_profiles()
        ctr = [-2.8, -0.55, 0]
        s = ValueTracker(0.0)

        def surface():
            a = s.get_value()
            return embedding(z, (1 - a) * Rw + a * Rt, ctr, sx=0.40, sz=0.40,
                             color=interpolate_color(ManimColor(BLUE), ManimColor(GREEN), a))

        surf = always_redraw(surface)
        wl = note("t = 0: wormhole data", 26, C_PSI).move_to([3.3, 1.9, 0])
        self.at(132, FadeIn(surf), FadeIn(wl), run_time=1.0)
        np_ = note("1+log and the Gamma-driver\ndo not preserve this geometry", 22, ORANGE).move_to([3.5, 1.05, 0])
        self.frac(132, 0.45, FadeIn(np_), run_time=0.6)
        tl = note("within a few tens of M:\na stationary trumpet", 28, C_W).move_to([3.3, -0.1, 0])
        self.at(133, FadeIn(tl), run_time=0.6)
        self.play(s.animate.set_value(1.0), run_time=CUES[135].start - self.AUDIO_START - self.time - 0.1,
                  rate_func=smooth)
        op = note("the throat opens; the second universe\ndisappears from view", 22).move_to([3.3, -1.4, 0])
        self.at(135, FadeIn(op), run_time=0.6)

        # cue 136: finite areal radius
        x_l, x_r = ctr[0] - 0.40 * R0, ctr[0] + 0.40 * R0
        ylo = ctr[1] - 0.40 * ZMAX
        rad = DoubleArrow([x_l, ylo - 0.25, 0], [x_r, ylo - 0.25, 0], buff=0, color=YELLOW,
                          stroke_width=3, max_tip_length_to_length_ratio=0.15)
        rl = tex(r"R_0\approx 1.31\,M", 36, YELLOW).next_to(rad, RIGHT, buff=0.4)
        cy = note("the puncture is now an infinitely long\ncylinder of finite areal radius", 22, YELLOW)
        cy.move_to([3.3, -2.5, 0])
        self.at(136, FadeIn(cy), FadeIn(rad), Write(rl), run_time=1.2)
        src = note("both end shapes are computed from the slices;\nthe morph between them is illustrative",
                   14, FG_DIM).move_to([3.9, -3.25, 0])
        self.play(FadeIn(src), run_time=0.3)

        # cue 137-139
        surf.clear_updaters()
        self.at(137, *[FadeOut(o) for o in [wl, np_, tl, op, cy, src]], run_time=0.4)
        why = chip("why the moving-puncture\nmethod works", GREEN, 26, fill=0.1).move_to([3.5, 1.6, 0])
        self.play(FadeIn(why), run_time=0.5)
        nr = note("the puncture never has to be resolved:", 24).move_to([3.3, 0.4, 0])
        ca = note("the gauge carries the grid to a slice\nwhere it is just a regular-looking point", 24, C_W)
        ca.move_to([3.3, -0.5, 0])
        self.at(138, FadeIn(nr), run_time=0.5)
        self.frac(138, 0.35, FadeIn(ca), run_time=0.6)
        bu = note("before settling: a burst of gauge dynamics,\nhence the pre-collapsed lapse", 22, ORANGE)
        bu.move_to([3.3, -2.2, 0])
        self.at(139, FadeIn(bu), run_time=0.8)
        self.snap("trumpet")
        self.finish()


# ==========================================================================
# B17 / B18 -- excision vs puncture
# ==========================================================================
def excision_grid(center, n=13, d=0.3):
    """Square cells around the origin: exterior / boundary ('ghost') / cut out."""
    ext, ghost, hole = VGroup(), VGroup(), VGroup()
    half = n // 2
    for i in range(-half, half + 1):
        for j in range(-half, half + 1):
            r = math.hypot(i, j)
            sq = Square(side_length=d, stroke_width=1.2, color=GREY_D).move_to(
                [center[0] + i * d, center[1] + j * d, 0])
            if r < 2.2:
                hole.add(sq.set_fill(BLACK, 1))
            elif r < 3.4:
                ghost.add(sq.set_fill(ORANGE, 0.6))
            else:
                ext.add(sq)
    return ext, ghost, hole


class B17(SyncedScene):
    AUDIO_START, AUDIO_END = START["B17"], END["B17"]

    def construct(self):
        header = hdr("Change 4: No More Excision")
        self.at(140, Write(header), run_time=0.6)
        ctr = [-3.5, -0.6, 0]
        ext, ghost, hole = excision_grid(ctr)
        hz = DashedVMobject(Circle(radius=1.45, color=YELLOW).move_to(ctr), num_dashes=40)
        hzl = note("horizon", 18, YELLOW).move_to([-3.5, 1.65, 0])
        ol = note("old code: excision   (schematic)", 22, C_PHI).move_to([-3.5, -3.05, 0])
        self.play(FadeIn(ext), FadeIn(ghost), FadeIn(hole), Create(hz), FadeIn(hzl), FadeIn(ol), run_time=1.0)
        t1 = note("a hole cut inside the horizon", 26).move_to([3.1, 1.7, 0])
        t2 = note("its boundary filled with extrapolated data", 24, ORANGE).move_to([3.1, 1.0, 0])
        self.frac(140, 0.25, FadeIn(t1), Indicate(hole, color=WHITE), run_time=0.9)
        self.frac(140, 0.6, FadeIn(t2), Indicate(ghost, color=YELLOW, scale_factor=1.1), run_time=0.9)
        ne = note("this can work: nothing physical escapes\nfrom inside the horizon", 24, GREEN)
        ne.move_to([3.1, -0.1, 0])
        self.at(141, FadeIn(ne), run_time=0.7)
        inv = note("but those values are invented\nby an algorithm, where the\nfields are strongest", 24, C_BAD)
        inv.move_to([3.1, -1.35, 0])
        self.at(142, FadeIn(inv), run_time=0.7)

        # cue 143: error leaking outward
        c3 = np.array([ctr[0], ctr[1], 0])
        arrows = VGroup(*[Arrow(c3 + 0.85 * np.array([math.cos(a), math.sin(a), 0]),
                                c3 + 2.05 * np.array([math.cos(a), math.sin(a), 0]),
                                buff=0, color=C_BAD, stroke_width=5)
                          for a in np.linspace(PI / 8, 2 * PI + PI / 8, 8, endpoint=False)])
        lk = note("stencil width, gauge modes and\nconstraint-violating modes can\ncarry that error back out",
                  22, ORANGE).move_to([3.1, -2.85, 0])
        self.at(143, LaggedStart(*[GrowArrow(a) for a in arrows], lag_ratio=0.1), FadeIn(lk), run_time=1.6)

        self.at(144, *[FadeOut(o) for o in [t1, t2, ne, inv, lk]], run_time=0.4)
        dp = note("a design problem at the most extreme\nplace in the whole spacetime", 28, C_BAD)
        dp.move_to([3.1, 0.6, 0])
        self.play(FadeIn(dp), run_time=0.7)
        mp = chip("moving punctures remove that problem", GREEN, 26, fill=0.1).move_to([3.1, -1.2, 0])
        self.at(145, FadeIn(mp, shift=UP * 0.2), FadeOut(arrows), run_time=0.7)
        self.snap("excision")
        self.finish()


class B18(SyncedScene):
    AUDIO_START, AUDIO_END = START["B18"], END["B18"]

    def construct(self):
        header = hdr("Change 4: No More Excision")
        self.add(header)
        ctr = [-3.5, -0.6, 0]
        d, n = 0.3, 13
        grid = lattice([ctr[0] - n * d / 2, ctr[1] - n * d / 2], n, n, d, GREY_D, 1.2)
        pt = Dot(ctr, radius=0.11, color=C_W)
        gl = note("new code: the puncture is\nan ordinary evolved point", 20, C_W).move_to([-3.5, -3.05, 0])
        none = note("no inner boundary at all", 30, GREEN).move_to([3.1, 1.6, 0])
        self.at(146, FadeIn(grid), FadeIn(pt), FadeIn(gl), FadeIn(none), run_time=0.8)
        li = VGroup(*[VGroup(cross(), note(s, 24)).arrange(RIGHT, buff=0.2) for s in (
            "excision mask", "inter-stage ghost filling", "analytic anchoring of the interior")])
        li.arrange(DOWN, aligned_edge=LEFT, buff=0.3).move_to([3.1, -0.4, 0])
        rhs = note("right-hand sides are evaluated everywhere", 24, YELLOW).move_to([3.1, 0.8, 0])
        self.at(147, FadeIn(rhs), run_time=0.5)
        for k, f in enumerate((0.3, 0.55, 0.75)):
            self.frac(147, f, FadeIn(li[k]), run_time=0.5)
        saf = note("made safe by two ingredients:", 24).move_to([3.1, -1.75, 0])
        two = VGroup(chip("regular variable W", C_W, 24, fill=0.1), chip("moving-puncture gauge", C_A, 24, fill=0.1))
        two.arrange(DOWN, buff=0.15).move_to([3.1, -2.75, 0])
        self.at(148, FadeIn(saf), run_time=0.5)
        self.frac(148, 0.45, FadeIn(two), Flash(pt, color=C_W), run_time=0.9)

        # cue 149-151: causality
        self.at(149, *[FadeOut(o) for o in [grid, gl, none, li, rhs, saf, two]], run_time=0.4)
        q = note("does this violate causality?", 30, YELLOW).move_to([3.1, 1.6, 0])
        hz = Circle(radius=1.7, color=YELLOW, stroke_width=5).move_to(ctr)
        hzl = note("horizon", 20, YELLOW).move_to([-3.5, 1.4, 0])
        self.play(FadeIn(q), Create(hz), FadeIn(hzl), pt.animate.set_color(WHITE), run_time=0.7)
        no = note("No.  Physical signals inside\ncannot reach the outside.", 28, GREEN).move_to([3.1, 0.2, 0])
        sig = Circle(radius=0.15, color=GREEN, stroke_width=5).move_to(ctr)
        self.at(150, FadeIn(no), FadeIn(sig), run_time=0.4)
        self.play(sig.animate.scale(1.55 / 0.15), run_time=2.2, rate_func=linear)
        gm = note("subtler: gauge modes are not physical and\ncan propagate differently", 24, ORANGE)
        gm.move_to([3.1, -1.3, 0])
        gw = Circle(radius=0.15, color=ORANGE, stroke_width=4).move_to(ctr)
        self.at(151, FadeIn(gm), FadeIn(gw), run_time=0.5)
        self.play(gw.animate.scale(2.5 / 0.15).set_stroke(opacity=0.35), run_time=2.6, rate_func=linear)
        keep = note("so: keep the gauge options\nexposed, and test them", 24, YELLOW).move_to([3.1, -2.6, 0])
        self.frac(151, 0.65, FadeIn(keep), run_time=0.6)
        self.snap("causality")
        self.finish()


# ==========================================================================
# B19 -- what is still open   (cues 152-155)
# ==========================================================================
class B19(SyncedScene):
    AUDIO_START, AUDIO_END = START["B19"], END["B19"]

    def construct(self):
        header = hdr("What is Still Broken")
        self.at(152, Write(header), run_time=0.6)
        nf = note("it is still not finished", 28, ORANGE).move_to([0, 2.0, 0])
        self.play(FadeIn(nf), run_time=0.4)

        def item(title, body, y):
            box = RoundedRectangle(corner_radius=0.12, width=11.6, height=0.95, color=ORANGE).move_to([0, y, 0])
            a = note(title, 24, YELLOW)
            b = note(body, 20, WHITE)
            VGroup(a, b).arrange(DOWN, buff=0.14).move_to(box)
            return VGroup(box, a, b)

        i1 = item("long-run stability", "lifetime improved, but convergence over long evolutions not yet shown", 0.9)
        i2 = item("spinning data", "junk radiation and gauge settling are still messy", -0.25)
        i3 = item("gauge tuning", "η, mode 3 vs 4, and advection: still partly trial and error", -1.4)
        i4 = item("cleanup", "legacy excision code paths still need to be removed", -2.55)
        self.at(153, FadeIn(i1, shift=UP * 0.2), run_time=0.7)
        self.at(154, FadeIn(i2, shift=UP * 0.2), run_time=0.7)
        self.at(155, FadeIn(i3, shift=UP * 0.2), run_time=0.7)
        self.frac(155, 0.6, FadeIn(i4, shift=UP * 0.2), run_time=0.7)
        self.snap("open")
        self.finish()


# ==========================================================================
# B20 -- summary and next step   (cues 156-158)
# ==========================================================================
class B20(SyncedScene):
    AUDIO_START, AUDIO_END = START["B20"], END["B20"]
    STARS = (40, 5)

    def construct(self):
        header = hdr("Conclusion")
        self.at(156, Write(header), run_time=0.5)
        li = VGroup(*[VGroup(tick(), note(s, 28, WHITE)).arrange(RIGHT, buff=0.25) for s in (
            "starts from puncture data", "evolves a regular variable W",
            "dynamical moving-puncture gauge", "no inner boundary")])
        li.arrange(DOWN, aligned_edge=LEFT, buff=0.45).move_to([0, -0.3, 0])
        for k, f in enumerate((0.15, 0.35, 0.55, 0.78)):
            self.frac(156, f, FadeIn(li[k], shift=RIGHT * 0.2), run_time=0.5)
        self.at(157, FadeOut(li), run_time=0.4)
        nx = note("next step", 28, GREY_B).move_to([0, 1.5, 0])
        hy = chip("relativistic hydrodynamics: put matter on the grid", BLUE, 34, fill=0.1).move_to([0, 0.2, 0])
        sh = note("shocks, conservation form, ...", 24, ORANGE).move_to([0, -1.3, 0])
        self.play(FadeIn(nx), FadeIn(hy, shift=UP * 0.2), run_time=0.8)
        self.frac(157, 0.6, FadeIn(sh), run_time=0.5)
        self.at(158, *[FadeOut(o) for o in [nx, hy, sh]], run_time=0.3)
        ty = Text("Thank you for watching", font_size=44, color=FG).move_to([0, 0.2, 0])
        self.snap("end")
        self.play(FadeIn(ty, shift=UP * 0.2), run_time=0.5)
        self.finish()