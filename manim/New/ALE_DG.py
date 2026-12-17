#!/usr/bin/env python3

"""
ALE_DG.py
================================================================================
Manim animation for "ALE locally and globally divergence-free semi-implicit
FV/DG scheme for ideal magnetohydrodynamics at all Mach and Alfven numbers",
synchronized to the narration track (ALE_DG.srt).  Built on the same machinery
as metriplectic_integration.py (SyncedScene, cue-driven PLAN, Emacs-buffer chrome).

Render one scene at a time (each clip starts at self.time == 0):

    python3 -m manim -pqh ALE_DG.py A0
    ...  or all of them:
    for s in A0 A1 A1_1 A2 A2_1 A3 A3_1 A4 A4_1 A5 A5_1 A5_2 A5_3 A5_4 \
             A6 A6_1 A6_2 A6_3 A7 A7_1 A8 A8_1 A8_2 A9 A9_1 A9_2 A9_3 A9_4 A9_5 \
             A10 A10_1 A11 A12; do python3 -m manim -qh ALE_DG.py $s; done

Scene map (script section -> scene -> narration cues in the .srt)
    A0     title card, outline                                       cues   1-  2
    A1     introduction: extreme wave-speed separation               cues   3- 10
    A1_1   introduction: Eulerian vs Lagrangian vs ALE               cues  11- 16
    A2     introduction: GCL, div B = 0, why standard fixes fail     cues  17- 23
    A2_1   introduction: the unified scheme and its five goals       cues  24- 26
    A3     scope: Cardona et al. fixed-mesh paper                    cues  27- 29
    A3_1   scope: constrained-mesh-motion paper, algebraic-geometric cues  30- 33
    A4     baseline: governing equations                             cues  34- 36
    A4_1   baseline: three-way flux splitting                        cues  37- 43
    A5     baseline: FV for the fluid, Rusanov flux                  cues  44- 49
    A5_1   baseline: locally divergence-free DG basis for B          cues  50- 52
    A5_2   baseline: Richardson extrapolation, five stages           cues  53- 54
    A5_3   stages 1-4: convective, predictor, magnetic wave, limiter cues  55- 62
    A5_4   stage 5: magnetic energy, pressure wave, momentum         cues  63- 66
    A6     ALE: moving-mesh kinematics, exact discrete GCL           cues  67- 74
    A6_1   ALE: why naive flux subtraction fails                     cues  75- 77
    A6_2   ALE: reason 1, FV vs DG induction fluxes                  cues  78- 85
    A6_3   ALE: reasons 2-4                                          cues  86- 89
    A7     ALE: vertex-centered divergence operator                  cues  90- 94
    A7_1   ALE: affine in the vertex velocities                      cues  95- 97
    A8     putting it together: target velocity, relative CFL        cues  98-102
    A8_1   moving locally solenoidal DG basis                        cues 103-106
    A8_2   exact basis time derivatives                              cues 107-112
    A9     outer Picard loop, step 1 (trial geometry)                cues 113-116
    A9_1   Picard step 2 (explicit ALE convective step)              cues 117-119
    A9_2   Picard step 3 (implicit ALE-DG magnetic wave solve)       cues 120-123
    A9_3   Picard step 4 (constrained mesh-motion projection)        cues 124-129
    A9_4   Picard step 4 (unmagnetized regions, active set)          cues 130-133
    A9_5   Picard step 5 (convergence, troubled-cell limiting)       cues 134-138
    A10    final acoustic stage: Lorentz force, elliptic solve       cues 139-144
    A10_1  conservative updates, Poynting balance                    cues 145-148
    A11    synchronized moving-mesh Richardson extrapolation         cues 149-157
    A12    results: benchmark placeholders                           cues 158

Audio sync, SNAP debugging, the late-beat report and the emacs_theme fallback
all work exactly as in metriplectic_integration.py:
    SNAP=1 python3 -m manim -ql ALE_DG.py A9_3      -> snaps/*.png
    ALE_DG_SRT=/path/to/file.srt                     -> custom SRT

Honesty note: nothing in here fakes solver output.  The "toy" panels (A8, A9_3,
A9_4, A6, A6_3, A7_1) run real arithmetic (shoelace areas, the exact discrete
GCL identity, the vertex-divergence operator, the KKT projection) on small
hand-made meshes and print the numbers they actually obtain.  Result clips for
A12 are shown if present, otherwise a labelled placeholder is drawn.
    ALE_DG_IMG_1..4=/path/to/image.png   (optional tiles for A12)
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
# plus short macros for the (long) MHD formulas.
_TPL = TexTemplate()
_TPL.add_to_preamble(r"\usepackage{amsmath,amssymb}")
for _m in [r"\newcommand{\vB}{\mathbf{B}}", r"\newcommand{\vu}{\mathbf{u}}",
           r"\newcommand{\vV}{\mathbf{V}}", r"\newcommand{\vm}{\mathbf{m}}",
           r"\newcommand{\vn}{\mathbf{n}}", r"\newcommand{\vq}{\mathbf{q}}",
           r"\newcommand{\vx}{\mathbf{x}}", r"\newcommand{\vX}{\mathbf{X}}",
           r"\newcommand{\vb}{\mathbf{b}}", r"\newcommand{\vg}{\mathbf{g}}",
           r"\newcommand{\vw}{\mathbf{w}}", r"\newcommand{\vS}{\mathbf{S}}",
           r"\newcommand{\vphi}{\boldsymbol{\phi}}", r"\newcommand{\vell}{\boldsymbol{\ell}}",
           r"\newcommand{\vlam}{\boldsymbol{\lambda}}", r"\newcommand{\bB}{\bar{\mathbf{B}}}",
           r"\newcommand{\FF}{\mathbb{F}}", r"\newcommand{\II}{\mathbb{I}}",
           r"\newcommand{\Dt}{\Delta t}", r"\newcommand{\Div}{\nabla\!\cdot\!}",
           r"\newcommand{\LL}{\mathbf{L}}", r"\newcommand{\WW}{\mathbf{W}}"]:
    _TPL.add_to_preamble(_m)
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
    cands = [os.environ.get("ALE_DG_SRT")]
    try:
        cands.append(Path(__file__).with_name("ALE_DG.srt"))
    except NameError:
        pass
    cands += [Path.cwd() / "ALE_DG.srt",
              Path("~/Music/ALE_DG.srt").expanduser(),
              Path("/mnt/user-data/uploads/ALE_DG.srt")]
    for c in cands:
        if c and Path(c).exists():
            return Path(c)
    raise FileNotFoundError("ALE_DG.srt not found (set ALE_DG_SRT=/path/to/file)")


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
# start of the next scene's first cue (A0 starts at t = 0).
PLAN = [("A0", 1), ("A1", 3), ("A1_1", 11), ("A2", 17), ("A2_1", 24), ("A3", 27),
        ("A3_1", 30), ("A4", 34), ("A4_1", 37), ("A5", 44), ("A5_1", 50), ("A5_2", 53),
        ("A5_3", 55), ("A5_4", 63), ("A6", 67), ("A6_1", 75), ("A6_2", 78), ("A6_3", 86),
        ("A7", 90), ("A7_1", 95), ("A8", 98), ("A8_1", 103), ("A8_2", 107), ("A9", 113),
        ("A9_1", 117), ("A9_2", 120), ("A9_3", 124), ("A9_4", 130), ("A9_5", 134),
        ("A10", 139), ("A10_1", 145), ("A11", 149), ("A12", 158)]
START, END = {}, {}
for _i, (_n, _c) in enumerate(PLAN):
    START[_n] = 0.0 if _i == 0 else CUES[_c].start
for _i, (_n, _c) in enumerate(PLAN):
    END[_n] = START[PLAN[_i + 1][0]] if _i + 1 < len(PLAN) else TOTAL_DURATION
ALL_SCENES = [n for n, _ in PLAN]


def chrome_for(position, tab="ale_dg.tex"):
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
# Small building blocks (same family as the 4-bracket / integrator files)
# --------------------------------------------------------------------------
def hdr(text, size=34, kind="subsection"):
    h = code_line([("\\" + kind, BLUE), ("{", FG_DIM), (text, PURPLE), ("}", FG_DIM)],
                  font_size=size)
    return place_header(h, max_width=11.5)


def note(text, size=20, color=GREY_B, **kw):
    return Text(text, font_size=size, color=color, line_spacing=0.9, **kw)


def tex(s, size=34, color=None, **kw):
    m = MathTex(s, font_size=size, **kw)
    if color is not None:
        m.set_color(color)
    return m


def mt(parts, size=32, colors=None, **kw):
    """MathTex from several (balanced) parts; colors = {part_index: colour}."""
    m = MathTex(*parts, font_size=size, **kw)
    for i, c in (colors or {}).items():
        m[i].set_color(c)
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
    if t.width > w - 0.5:
        t.scale_to_fit_width(w - 0.5)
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
    box = DashedVMobject(RoundedRectangle(corner_radius=0.12, width=width, height=width * 0.58,
                                          color=GREY_B), num_dashes=60)
    t = note(placeholder_text, 18, GREY_B)
    clamp_width(t, width - 0.5)
    t.move_to(box.get_center())
    return VGroup(box, t)


# --------------------------------------------------------------------------
# ALE-specific colours
# --------------------------------------------------------------------------
C_CONV, C_MAG, C_PRES = BLUE, ORANGE, TEAL      # the three flux sub-systems
C_MESH, C_KEY, C_BAD = GREEN, YELLOW, RED
C_B = PURPLE                                     # magnetic field


# --------------------------------------------------------------------------
# Geometry helpers: meshes, swirl warps, vector-field panels, step rails
# --------------------------------------------------------------------------
def P3(p, c=(0.0, 0.0), s=1.0):
    return np.array([c[0] + s * p[0], c[1] + s * p[1], 0.0])


def make_mesh(nx, ny, w, h, jit=0.0, seed=0):
    """Jittered structured triangulation; returns (P, tris, edges, interior_mask)."""
    rng = np.random.default_rng(seed)
    xs = np.linspace(-w / 2, w / 2, nx + 1)
    ys = np.linspace(-h / 2, h / 2, ny + 1)
    P = np.array([[x, y] for y in ys for x in xs])
    idx = lambda i, j: j * (nx + 1) + i
    interior = np.array([(0 < i < nx and 0 < j < ny) for j in range(ny + 1) for i in range(nx + 1)])
    dx, dy = w / nx, h / ny
    P = P + jit * np.stack([rng.uniform(-dx, dx, len(P)) * interior,
                            rng.uniform(-dy, dy, len(P)) * interior], 1)
    tris = []
    for j in range(ny):
        for i in range(nx):
            a, b, c, d = idx(i, j), idx(i + 1, j), idx(i + 1, j + 1), idx(i, j + 1)
            if (i + j) % 2 == 0:
                tris += [(a, b, c), (a, c, d)]
            else:
                tris += [(a, b, d), (b, c, d)]
    tris = np.array(tris)
    edges = sorted({tuple(sorted(e)) for t in tris for e in ((t[0], t[1]), (t[1], t[2]), (t[2], t[0]))})
    return P, tris, edges, interior


def tri_areas(P, tris):
    a, b, c = P[tris[:, 0]], P[tris[:, 1]], P[tris[:, 2]]
    return 0.5 * ((b[:, 0] - a[:, 0]) * (c[:, 1] - a[:, 1]) - (c[:, 0] - a[:, 0]) * (b[:, 1] - a[:, 1]))


def mesh_lines(P, edges, c=(0.0, 0.0), s=1.0, color=GREY_B, sw=2, opacity=1.0):
    return VGroup(*[Line(P3(P[a], c, s), P3(P[b], c, s), color=color, stroke_width=sw,
                         stroke_opacity=opacity) for a, b in edges])


def swirl(p, a, rho=1.6):
    """Rotate p by an angle a*exp(-r^2/rho^2): a smooth vortex-like warp."""
    th = a * math.exp(-(p[0] ** 2 + p[1] ** 2) / rho ** 2)
    c, s = math.cos(th), math.sin(th)
    return np.array([c * p[0] - s * p[1], s * p[0] + c * p[1]])


def field_panel(fn, c, size=1.5, n=5, color=BLUE, scale=0.3, frame=True):
    """Small panel of arrows for a 2-D field fn(xi, eta) on [-1,1]^2."""
    g = VGroup()
    if frame:
        g.add(Square(side_length=size, color=GREY_B, stroke_width=2).move_to([c[0], c[1], 0]))
    for i in range(n):
        for j in range(n):
            xi = -1 + 2 * (i + 0.5) / n
            eta = -1 + 2 * (j + 0.5) / n
            vx, vy = fn(xi, eta)
            pos = np.array([c[0] + xi * size / 2, c[1] + eta * size / 2, 0.0])
            d = np.array([vx, vy, 0.0]) * scale
            if np.linalg.norm(d) < 1e-3:
                g.add(Dot(pos, radius=0.02, color=color))
            else:
                g.add(Arrow(pos - d / 2, pos + d / 2, buff=0, color=color, stroke_width=2.5,
                            tip_length=0.09, max_tip_length_to_length_ratio=0.5))
    return g


def rail(labels, x=-5.3, y=0.0, w=3.0, size=18, gap=0.2):
    """Vertical list of step boxes, all dimmed; light one up with rail_set()."""
    items = VGroup()
    for lab in labels:
        t = Text(lab, font_size=size, line_spacing=0.85, color=GREY_B)
        if t.width > w - 0.3:
            t.scale_to_fit_width(w - 0.3)
        box = RoundedRectangle(corner_radius=0.1, width=w, height=max(0.55, t.height + 0.25),
                               color=GREY_B, stroke_width=2)
        t.move_to(box.get_center())
        items.add(VGroup(box, t))
    items.arrange(DOWN, buff=gap).move_to([x, y, 0])
    return items


def rail_set(r, i, color=YELLOW):
    """Animations lighting up item i (and dimming the rest)."""
    anims = []
    for k, it in enumerate(r):
        if k == i:
            anims += [it[0].animate.set_stroke(color, 4).set_fill(color, 0.12),
                      it[1].animate.set_color(WHITE)]
        else:
            anims += [it[0].animate.set_stroke(GREY_B, 2).set_fill(BLACK, 0),
                      it[1].animate.set_color(GREY_B)]
    return anims


def quad_area(P):
    x, y = P[:, 0], P[:, 1]
    return 0.5 * float(np.sum(x * np.roll(y, -1) - np.roll(x, -1) * y))


# --------------------------------------------------------------------------
# Toy computations (real arithmetic on small meshes; used as illustrations)
# --------------------------------------------------------------------------
def perp(v):
    return np.array([-v[1], v[0]])


def vertex_divergence(X, tris, Bbar):
    """D_p(Bbar, X) = - sum_{c in C(p)} ell_cp(X) . Bbar_c   for every vertex p."""
    D = np.zeros(len(X))
    for t, Bc in zip(tris, Bbar):
        for i in range(3):
            p, pm, pp = t[i], t[(i + 1) % 3], t[(i + 2) % 3]
            ell = 0.5 * perp(X[pp] - X[pm])
            D[p] -= ell @ Bc
    return D


_TOY = {}


def toy_projection(zero_region=False, nx=6, ny=5, w=4.6, h=3.6, dt=0.5, seed=7):
    """Move a small mesh with a swirl target velocity, then project that velocity onto
    the linear constraint  L V = r  (exactly the KKT / Schur-complement recipe of the
    script, with W = I and fixed boundary).  Everything returned is computed."""
    key = (zero_region, nx, ny, w, h, dt, seed)
    if key in _TOY:
        return _TOY[key]
    P, tris, edges, interior = make_mesh(nx, ny, w, h, jit=0.16, seed=seed)
    n = len(P)
    cen = P[tris].mean(axis=1)

    def Bfield(p):
        x, y = p
        return np.array([0.9 * 1.3 * math.sin(1.1 * x) * math.cos(1.3 * y) + 0.7,
                         -0.9 * 1.1 * math.cos(1.1 * x) * math.sin(1.3 * y) + 0.25])

    Bbar = np.array([Bfield(c) for c in cen])
    if zero_region:
        Bbar[cen[:, 0] > 0.12 * w] = 0.0

    def Vt_of(p):
        x, y = p
        win = (1 - (2 * x / w) ** 2) * (1 - (2 * y / h) ** 2)
        return 0.8 * 0.95 * np.array([-y, x]) * win

    Vt = np.array([Vt_of(p) for p in P]) * interior[:, None]
    a0 = tri_areas(P, tris)
    while tri_areas(P + dt * Vt, tris).min() < 0.25 * a0.min():
        dt *= 0.8

    ids = np.where(interior)[0]
    iidx = -np.ones(n, int)
    iidx[ids] = np.arange(len(ids))
    m = len(ids)
    L = np.zeros((m, 2 * m))
    for t, Bc in zip(tris, Bbar):
        g = np.array([Bc[1], -Bc[0]])
        for i in range(3):
            p, pm, pp = t[i], t[(i + 1) % 3], t[(i + 2) % 3]
            if iidx[p] < 0:
                continue
            row = iidx[p]
            if iidx[pp] >= 0:
                L[row, 2 * iidx[pp]:2 * iidx[pp] + 2] += 0.5 * dt * g
            if iidx[pm] >= 0:
                L[row, 2 * iidx[pm]:2 * iidx[pm] + 2] -= 0.5 * dt * g
    r = vertex_divergence(P, tris, Bbar)[ids]
    # sanity: D(X^n + dt V) = r - L V   (the exact affine structure of the script)
    chk = vertex_divergence(P + dt * Vt, tris, Bbar)[ids] - (r - L @ Vt[ids].ravel())
    assert np.abs(chk).max() < 1e-12, "affine identity failed"

    Vt_int = Vt[ids].ravel()
    active = np.linalg.norm(L, axis=1) > 1e-12
    La = L[active]
    S = La @ La.T
    lam = np.linalg.solve(S, La @ Vt_int - r[active])
    Vp_int = Vt_int - La.T @ lam
    Vp = np.zeros_like(Vt)
    Vp[ids] = Vp_int.reshape(-1, 2)
    res_t = vertex_divergence(P + dt * Vt, tris, Bbar)[ids]
    res_p = vertex_divergence(P + dt * Vp, tris, Bbar)[ids]
    out = dict(P=P, tris=tris, edges=edges, interior=interior, ids=ids, Vt=Vt, Vp=Vp, dt=dt,
               Bbar=Bbar, cen=cen, res_t=res_t, res_p=res_p, active=active,
               lam_min=float(np.linalg.eigvalsh(S).min()) if active.any() else float("nan"),
               n_active=int(active.sum()), n_int=int(m),
               corr=float(np.abs(Vp - Vt).max()), vmax=float(np.abs(Vt).max()),
               min_area=float(tri_areas(P + dt * Vp, tris).min()))
    _TOY[key] = out
    return out


def star_geometry(scale=1.0):
    """A closed star of six triangles around an interior vertex p at the origin."""
    ang = np.radians([0, 58, 117, 181, 240, 302])
    rad = np.array([1.0, 1.25, 0.95, 1.15, 1.05, 1.3]) * scale
    nb = np.stack([rad * np.cos(ang), rad * np.sin(ang)], 1)
    return np.zeros(2), nb      # cell k = (p, nb[k], nb[k+1]); p- = nb[k], p+ = nb[k+1]


def fmt_e(x):
    return f"{x:.1e}".replace("e-0", "e-").replace("e+0", "e+")


# ==========================================================================
# Small drawing helpers used by the first scenes
# ==========================================================================
def warped_grid(a, nx=14, ny=8, w=13.0, h=7.0, color=BLUE_E, op=0.45):
    """Slowly breathing background mesh (a = phase)."""
    def wp(x, y):
        return np.array([x + 0.35 * math.sin(0.8 * y + a), y + 0.30 * math.sin(0.7 * x - 0.8 * a), 0.0])
    g = VGroup()
    for i in range(nx + 1):
        x = -w / 2 + i * w / nx
        g.add(VMobject(stroke_color=color, stroke_width=1.5, stroke_opacity=op)
              .set_points_as_corners([wp(x, -h / 2 + j * h / 24) for j in range(25)]))
    for j in range(ny + 1):
        y = -h / 2 + j * h / ny
        g.add(VMobject(stroke_color=color, stroke_width=1.5, stroke_opacity=op)
              .set_points_as_corners([wp(-w / 2 + i * w / 28, y) for i in range(29)]))
    g.set_z_index(-5)
    return g


def swirl_grid(c, a, nx=6, ny=4, w=3.4, h=2.4, color=GREY_B, sw=2, rho=1.1):
    g = VGroup()
    for i in range(nx + 1):
        x = -w / 2 + i * w / nx
        g.add(VMobject(stroke_color=color, stroke_width=sw).set_points_as_corners(
            [P3(swirl(np.array([x, -h / 2 + j * h / 20]), a, rho), c) for j in range(21)]))
    for j in range(ny + 1):
        y = -h / 2 + j * h / ny
        g.add(VMobject(stroke_color=color, stroke_width=sw).set_points_as_corners(
            [P3(swirl(np.array([-w / 2 + i * w / 24, y]), a, rho), c) for i in range(25)]))
    return g


def swirl_blob(c, a, glow=False, color=YELLOW, rho=1.1):
    th = np.linspace(0, TAU, 64)
    pts = [P3(swirl(np.array([0.5 + 0.45 * math.cos(t), 0.45 * math.sin(t)]), a, rho), c) for t in th]
    g = VGroup()
    specs = [(16, 0.10), (10, 0.18), (5, 0.35)] if glow else [(4, 1.0)]
    for sw, op in specs:
        g.add(VMobject(stroke_color=color, stroke_width=sw, stroke_opacity=op).set_points_as_corners(pts))
    return g


# ==========================================================================
# A0 -- title card + outline   (cues 1-2)
# ==========================================================================
class A0(SyncedScene):
    AUDIO_START, AUDIO_END = START["A0"], END["A0"]
    STARS = (40, 11)

    def construct(self):
        tr = ValueTracker(0.0)
        tr.add_updater(lambda m, dt: m.increment_value(dt * 0.5))
        self.add(tr)
        self.add(always_redraw(lambda: warped_grid(tr.get_value())))

        t1 = code_line([("\\section{", BLUE), ("ALE locally and globally divergence-free", PURPLE)], font_size=28)
        t2 = code_line([("semi-implicit FV/DG scheme for ideal magnetohydrodynamics", PURPLE)], font_size=28)
        t3 = code_line([("at all Mach and Alfvén numbers", PURPLE), ("}", BLUE)], font_size=28)
        title = VGroup(t1, t2, t3).arrange(DOWN, aligned_edge=LEFT, buff=0.12)
        fit_width(title, CONTENT_MAX_WIDTH)
        title.to_edge(UP, buff=1.0).to_edge(LEFT, buff=0.8)
        # cue 1: welcome
        self.at(1, Write(title), run_time=1.4)

        # cue 2: the outline of the video (itemize)
        items = ["Introduction", "Scope", "Semi-Implicit FV/DG", "Arbitrary Lagrangian Eulerian",
                 "Putting it together", "Results"]
        bi = code_line([("\\begin{itemize}", BLUE)], font_size=24)
        lines = [VGroup(*code_line([("\\item", BLUE), (s, FG)], font_size=24)).arrange(RIGHT, buff=0.35, aligned_edge=DOWN)
                 for s in items]
        ei = code_line([("\\end{itemize}", BLUE)], font_size=24)
        col = VGroup(bi, *lines, ei).arrange(DOWN, aligned_edge=LEFT, buff=0.28)
        col.move_to([-2.4, -0.9, 0])
        self.at(2, FadeIn(bi), run_time=0.4)
        for k, ln in enumerate(lines):
            self.frac(2, 0.10 + 0.12 * k, FadeIn(ln, shift=RIGHT * 0.2), run_time=0.5)
        self.frac(2, 0.86, FadeIn(ei), run_time=0.4)
        self.snap("outline")
        self.finish()


# ==========================================================================
# A1 -- introduction: extreme wave-speed separation   (cues 3-10)
# ==========================================================================
class A1(SyncedScene):
    AUDIO_START, AUDIO_END = START["A1"], END["A1"]

    def construct(self):
        header = hdr("Introduction", kind="section")
        # cue 3: accurate and efficient across broad physical regimes
        c3 = chip("a solver that is accurate and efficient across broad physical regimes", C_MESH, 26,
                  fill=0.08).move_to([0, 0.4, 0])
        clamp_width(c3, 11.5)
        self.at(3, Write(header), FadeIn(c3, shift=UP * 0.15), run_time=0.8)
        # cue 4: two structural challenges
        k1 = card("1\nextreme wave-speed separation", C_CONV, 26, 5.6)
        k2 = card("2\nsharp moving interfaces\nwithout geometric breakdown", C_MAG, 26, 5.6)
        pair = VGroup(k1, k2).arrange(RIGHT, buff=0.7).move_to([0, 0.3, 0])
        self.at(4, FadeOut(c3), FadeIn(pair, shift=UP * 0.15), run_time=0.7)
        # cue 5: the first being ...
        self.at(5, k2.animate.set_opacity(0.3), Indicate(k1, color=YELLOW, scale_factor=1.04), run_time=0.9)

        # cue 6: entropy waves at the bulk fluid velocity
        self.at(6, FadeOut(pair), run_time=0.4)
        top = chip("1   extreme wave-speed separation", C_CONV, 22, fill=0.08).move_to([0, 2.0, 0])
        ay = 0.1
        axis = Arrow([-6.2, ay, 0], [6.2, ay, 0], buff=0, color=GREY_B, stroke_width=3)
        axl = note("wave speed  (log scale)", 18, GREY_B).move_to([4.6, ay + 0.35, 0])

        def marker(x, sym, desc, col):
            d = Dot([x, ay, 0], radius=0.1, color=col)
            lab = VGroup(tex(sym, 34, col), note(desc, 18, col)).arrange(DOWN, buff=0.08)
            lab.next_to(d, DOWN, buff=0.25)
            return VGroup(d, lab)
        m_u = marker(-4.3, r"u", "entropy\nwaves", C_CONV)
        m_s = marker(-1.5, r"c_{\rm slow}", "slow\nmagnetosonic", C_B)
        m_a = marker(0.6, r"c_A", "Alfvén\nwaves", C_MAG)
        m_f = marker(4.0, r"c_f", "fast\nmagnetosonic", RED)
        self.play(FadeIn(top, shift=UP * 0.15), Create(axis), FadeIn(axl), run_time=0.8)
        self.play(FadeIn(m_u, shift=UP * 0.15), run_time=0.7)
        # cue 7: Alfven, slow and fast magnetosonic waves
        self.at(7, FadeIn(m_a, shift=UP * 0.15), run_time=0.6)
        self.frac(7, 0.35, FadeIn(m_s, shift=UP * 0.15), run_time=0.6)
        self.frac(7, 0.65, FadeIn(m_f, shift=UP * 0.15), run_time=0.6)

        # cue 8: astrophysical, tokamak edge, reconnection; Mach numbers vary by orders of magnitude
        ctx = VGroup(chip("astrophysical plasmas", GREY_B, 18), chip("tokamak edge flows", GREY_B, 18),
                     chip("reconnection layers", GREY_B, 18)).arrange(RIGHT, buff=0.35).move_to([0, 1.3, 0])
        self.at(8, FadeIn(ctx, shift=UP * 0.15), run_time=0.7)
        MM = mt([r"M=|\vu|/c_s", r"\qquad", r"M_A=|\vu|/c_A"], 34).move_to([0, -2.35, 0])
        self.frac(8, 0.2, FadeIn(MM), run_time=0.6)
        sweep = DoubleArrow([-5.6, -1.5, 0], [-2.9, -1.5, 0], buff=0, color=YELLOW, stroke_width=3,
                            tip_length=0.18)
        swl = note("several orders of magnitude", 18, YELLOW).next_to(sweep, UP, buff=0.1)
        self.frac(8, 0.4, m_u.animate.shift(LEFT * 1.2), FadeIn(sweep), FadeIn(swl), run_time=1.2)
        self.frac(8, 0.7, m_u.animate.shift(RIGHT * 2.2), run_time=1.2)

        # cue 9: low Mach / low beta: explicit schemes pay twice
        self.at(9, FadeOut(ctx), FadeOut(MM), FadeOut(sweep), FadeOut(swl), run_time=0.5)
        beta = tex(r"\beta=\frac{8\pi p}{|\vB|^2}\ll1", 34, YELLOW).move_to([-3.2, 1.3, 0])
        lowm = note("low-Mach or strongly magnetized (low β)", 22, YELLOW).next_to(beta, RIGHT, buff=0.5)
        gap = DoubleArrow([-4.3, 0.6, 0], [4.0, 0.6, 0], buff=0, color=RED, stroke_width=3, tip_length=0.18)
        gapl = tex(r"u\ll c_f", 30, RED).next_to(gap, UP, buff=0.05)
        pen = note("explicit time stepping pays a double penalty", 24, WHITE).move_to([0, -2.3, 0])
        self.play(Write(beta), FadeIn(lowm), run_time=1.0)
        self.frac(9, 0.35, GrowArrow(gap), FadeIn(gapl), run_time=0.8)
        self.frac(9, 0.65, FadeIn(pen), run_time=0.6)
        # cue 10: CFL by the fast speed; dissipation proportional to the fast speed
        self.at(10, FadeOut(pen), run_time=0.4)
        p1 = card("CFL stability constraint\nset by the fast magnetosonic speed:\nprohibitively small time steps",
                  RED, 19, 5.8).move_to([-3.2, -2.3, 0])
        p2 = card("numerical dissipation ∝ fast speed\nsmears slow convective structures,\nshear layers, contact discontinuities",
                  RED, 19, 5.8).move_to([3.2, -2.3, 0])
        self.play(FadeIn(p1, shift=UP * 0.15), run_time=0.7)
        self.frac(10, 0.45, FadeIn(p2, shift=UP * 0.15), run_time=0.7)
        self.snap("waves")
        self.finish()


# ==========================================================================
# A1_1 -- Eulerian vs Lagrangian vs ALE   (cues 11-16)
# ==========================================================================
class A1_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["A1_1"], END["A1_1"]

    def construct(self):
        header = hdr("Introduction", kind="section")
        s = ValueTracker(0.0)
        self.add(s)
        cs = [(-4.3, -0.3), (0.0, -0.3), (4.3, -0.3)]
        sv = lambda: s.get_value()
        boxes = VGroup(*[Rectangle(width=3.7, height=2.7, color=GREY_B, stroke_width=2).move_to([c[0], c[1], 0])
                         for c in cs])
        eul_grid = swirl_grid(cs[0], 0.0)
        lag_grid = always_redraw(lambda: swirl_grid(cs[1], 2.4 * sv()))
        ale_grid = always_redraw(lambda: swirl_grid(cs[2], 1.1 * sv(), color=C_MESH))
        eul_blob = always_redraw(lambda: swirl_blob(cs[0], 2.4 * sv(), glow=True))
        lag_blob = always_redraw(lambda: swirl_blob(cs[1], 2.4 * sv()))
        ale_blob = always_redraw(lambda: swirl_blob(cs[2], 2.4 * sv()))
        titles = VGroup(note("Eulerian: fixed grid", 22, C_CONV), note("Lagrangian: mesh = fluid", 22, C_MAG),
                        note("ALE: mesh ≠ fluid", 22, C_MESH))
        for t, c in zip(titles, cs):
            t.move_to([c[0], c[1] + 1.7, 0])
        # cue 11: the second challenge
        k2 = chip("2   sharp moving interfaces without geometric breakdown", C_MAG, 24, fill=0.08)
        k2.move_to([0, 2.15, 0])
        self.at(11, Write(header), FadeIn(k2, shift=UP * 0.15), run_time=0.8)
        self.play(FadeIn(boxes), FadeIn(eul_grid), FadeIn(lag_grid), FadeIn(ale_grid), FadeIn(eul_blob),
                  FadeIn(lag_blob), FadeIn(ale_blob), run_time=0.9)
        d1 = note("numerical diffusion\nblurs the interface", 18, C_CONV).move_to([cs[0][0], -2.1, 0])
        d2 = note("no convective flux across faces:\nrazor-sharp interface", 18, C_MAG).move_to([cs[1][0], -2.1, 0])
        d3 = note("sharp interface, healthy mesh", 18, C_MESH).move_to([cs[2][0], -2.1, 0])
        # cue 12: fixed Eulerian grid
        self.at(12, FadeIn(titles[0]), s.animate.set_value(0.5), FadeIn(d1), run_time=3.0)
        # cue 13: purely Lagrangian
        self.at(13, FadeIn(titles[1]), FadeIn(d2), run_time=0.7)
        # cue 14: vorticity and shear: the Lagrangian grid tangles
        d2b = note("vorticity / shear: the grid deforms,\nskews and tangles", 18, RED).move_to([cs[1][0], -2.1, 0])
        self.at(14, s.animate.set_value(1.0), FadeOut(d2), FadeIn(d2b), run_time=4.0)
        # cue 15: ALE: principled middle ground
        self.at(15, FadeIn(titles[2]), FadeIn(d3), Indicate(boxes[2], color=C_MESH, scale_factor=1.03), run_time=1.0)
        # cue 16: decouple mesh velocity from fluid velocity
        vne = mt([r"\vV", r"\;\neq\;", r"\vu"], 44, {0: C_MESH, 2: C_MAG}).move_to([-5.2, -3.0, 0])
        self.at(16, Write(vne), run_time=1.0)
        trk = note("track the dominant convective motion  +  smooth the interior vertices", 20, C_MESH)
        trk.move_to([0.8, -3.1, 0])
        self.frac(16, 0.45, FadeIn(trk), run_time=0.7)
        self.snap("ale")
        self.finish()


# ==========================================================================
# A2 -- GCL, div B = 0, why standard remedies fail   (cues 17-23)
# ==========================================================================
class A2(SyncedScene):
    AUDIO_START, AUDIO_END = START["A2"], END["A2"]

    def construct(self):
        header = hdr("Introduction", kind="section")
        # cue 17: ALE in ideal MHD is delicate
        c17 = chip("ALE mesh motion in ideal MHD: far more delicate than in pure gas dynamics", C_BAD, 26,
                   fill=0.06).move_to([0, 0.5, 0])
        clamp_width(c17, 11.8)
        self.at(17, Write(header), FadeIn(c17, shift=UP * 0.15), run_time=0.8)
        # cue 18: the geometric conservation law
        self.at(18, FadeOut(c17), run_time=0.4)
        Q0 = np.array([[-1.6, -0.9], [0.5, -1.0], [0.8, 0.8], [-1.4, 0.9]])
        Vq = np.array([[0.5, 0.15], [0.8, -0.15], [0.95, 0.25], [0.35, 0.35]]) * 0.9
        Q1 = Q0 + Vq
        c = (-3.2, 0.2)
        old = Polygon(*[P3(p, c) for p in Q0], color=GREY_B, stroke_width=3)
        old = DashedVMobject(old, num_dashes=40)
        new = Polygon(*[P3(p, c) for p in Q1], color=C_MESH, stroke_width=4, fill_color=C_MESH, fill_opacity=0.12)
        strips = VGroup(*[Polygon(P3(Q0[i], c), P3(Q0[(i + 1) % 4], c), P3(Q1[(i + 1) % 4], c), P3(Q1[i], c),
                                  stroke_width=0, fill_color=C_KEY, fill_opacity=0.3) for i in range(4)])
        vel = VGroup(*[Arrow(P3(Q0[i], c), P3(Q1[i], c), buff=0, color=C_KEY, stroke_width=3, tip_length=0.15)
                       for i in range(4)])
        uni = VGroup(*[Arrow([c[0] + x - 0.25, c[1] + y, 0], [c[0] + x + 0.25, c[1] + y, 0], buff=0, color=C_CONV,
                             stroke_width=2.5, tip_length=0.1) for x in (-0.4, 0.5) for y in (-0.3, 0.4)])
        gcl = mt([r"\frac{d}{dt}|\omega_c|", r"=", r"\oint_{\partial\omega_c}\vV\cdot\vn\,dS"], 40,
                 {0: C_MESH, 2: C_KEY}).move_to([3.0, 1.0, 0])
        gn = note("Geometric Conservation Law (GCL)", 22, C_KEY).next_to(gcl, UP, buff=0.35)
        gt = note("cell-volume change  =  swept volume of the faces\n→ a uniform flow stays completely undisturbed\n   by the grid deformation",
                  20, WHITE).move_to([3.0, -1.2, 0])
        self.play(Create(old), FadeIn(new), run_time=0.7)
        self.play(FadeIn(strips), LaggedStart(*[GrowArrow(a) for a in vel], lag_ratio=0.15), run_time=1.0)
        self.frac(18, 0.3, FadeIn(uni), run_time=0.5)
        self.frac(18, 0.4, Write(gcl), FadeIn(gn), run_time=1.0)
        self.frac(18, 0.7, FadeIn(gt), run_time=0.8)

        # cue 19-20: the magnetic involution
        self.at(19, *[FadeOut(m) for m in [old, new, strips, vel, uni, gcl, gn, gt]], run_time=0.5)
        divb = tex(r"\nabla\cdot\vB=0", 76, C_B).move_to([-3.5, 0.9, 0])
        invl = note("differential involution of ideal MHD", 24, C_B).next_to(divb, DOWN, buff=0.4)
        self.play(Write(divb), FadeIn(invl), run_time=1.1)
        alw = note("beyond the GCL: must hold at all times", 22, WHITE).next_to(invl, DOWN, buff=0.35)
        self.at(20, FadeIn(alw), run_time=0.6)
        # cue 21: violation -> monopoles, parallel Lorentz force, instabilities
        mc = np.array([3.8, 1.0, 0.0])
        rays = VGroup(*[Arrow(mc + 0.18 * np.array([math.cos(a), math.sin(a), 0]),
                              mc + 1.0 * np.array([math.cos(a), math.sin(a), 0]), buff=0, color=RED,
                              stroke_width=3, tip_length=0.14) for a in np.linspace(0, TAU, 9)[:-1]])
        mdot = Dot(mc, radius=0.12, color=RED)
        ml = note("magnetic monopole", 20, RED).move_to(mc + np.array([0, -1.4, 0]))
        self.at(21, FadeIn(mdot), LaggedStart(*[GrowArrow(r) for r in rays], lag_ratio=0.08), FadeIn(ml),
                run_time=1.2)
        cons = VGroup(note("spurious parallel Lorentz force along B", 20, RED),
                      note("nonlinear numerical instabilities", 20, RED)).arrange(DOWN, aligned_edge=LEFT, buff=0.2)
        cons.move_to([2.2, -2.15, 0])
        self.frac(21, 0.4, FadeIn(cons), run_time=0.8)

        # cue 22-23: standard remedies
        self.at(22, *[FadeOut(m) for m in [divb, invl, alw, rays, mdot, ml, cons]], run_time=0.5)
        r1 = card("generalized Lagrange multiplier\n(GLM) divergence cleaning\n\nintroduces artificial damping waves",
                  C_BAD, 22, 5.8).move_to([-3.3, 0.5, 0])
        r2 = card("staggered constrained transport\n\nrelies on dual-grid curl topologies:\nbrittle on general unstructured\nmoving polygonal meshes",
                  C_BAD, 22, 5.8).move_to([3.3, 0.5, 0])
        x1, x2 = cross().next_to(r1, UP, buff=0.2), cross().next_to(r2, UP, buff=0.2)
        self.play(FadeIn(r1, shift=UP * 0.15), FadeIn(x1), run_time=0.7)
        self.at(23, FadeIn(r2, shift=UP * 0.15), FadeIn(x2), run_time=0.7)
        self.snap("remedies")
        self.finish()


# ==========================================================================
# A2_1 -- the unified scheme and its goals   (cues 24-26)
# ==========================================================================
class A2_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["A2_1"], END["A2_1"]

    def construct(self):
        header = hdr("Introduction", kind="section")
        # cue 24: unified moving-mesh scheme from two ingredients
        a = chip("locally divergence-free polynomial basis\ninside every moving element", C_B, 22, fill=0.08)
        b = chip("geometric constraint on the\nvertex velocities themselves", C_MESH, 22, fill=0.08)
        row = VGroup(a, b).arrange(RIGHT, buff=1.4).move_to([0, 1.7, 0])
        plus = tex(r"+", 56).move_to([(a.get_right()[0] + b.get_left()[0]) / 2, 1.7, 0])
        core = card("unified moving-mesh semi-implicit FV/DG scheme", YELLOW, 26, 8.4).move_to([0, 0.2, 0])
        arr = VGroup(Arrow(a.get_bottom(), core.get_top() + LEFT * 1.6, buff=0.12, color=WHITE),
                     Arrow(b.get_bottom(), core.get_top() + RIGHT * 1.6, buff=0.12, color=WHITE))
        self.at(24, Write(header), FadeIn(a, shift=UP * 0.15), run_time=0.7)
        self.frac(24, 0.3, FadeIn(plus), FadeIn(b, shift=UP * 0.15), run_time=0.7)
        self.frac(24, 0.6, *[GrowArrow(x) for x in arr], FadeIn(core), run_time=0.9)
        # cue 25: sharp interface, exact conservation
        goals = ["sharp moving-interface resolution", "exact conservation", "exact GCL satisfaction",
                 "machine-precision ∇·B = 0", "unconditional stability w.r.t.\nacoustic and Alfvén waves"]
        gs = [chip(t, C_MESH, 20, fill=0.08) for t in goals]
        r1 = VGroup(gs[0], gs[1], gs[2]).arrange(RIGHT, buff=0.35).move_to([0, -1.5, 0])
        r2 = VGroup(gs[3], gs[4]).arrange(RIGHT, buff=0.5).move_to([0, -2.5, 0])
        clamp_width(r1, 12.2)
        self.at(25, FadeIn(gs[0], shift=UP * 0.15), run_time=0.6)
        self.frac(25, 0.5, FadeIn(gs[1], shift=UP * 0.15), run_time=0.6)
        # cue 26: GCL, solenoidality, stability
        self.at(26, FadeIn(gs[2], shift=UP * 0.15), run_time=0.5)
        self.frac(26, 0.35, FadeIn(gs[3], shift=UP * 0.15), run_time=0.5)
        self.frac(26, 0.65, FadeIn(gs[4], shift=UP * 0.15), run_time=0.5)
        self.snap("goals")
        self.finish()


# ==========================================================================
# A3 -- scope, part 1: the fixed-mesh paper   (cues 27-29)
# ==========================================================================
class A3(SyncedScene):
    AUDIO_START, AUDIO_END = START["A3"], END["A3"]

    def construct(self):
        header = hdr("Scope")
        # cue 27: inspired by the Cardona et al. paper
        p1 = card("A locally and globally divergence-free semi-implicit FV/DG scheme\n"
                  "for ideal magnetohydrodynamics at all Mach and Alfvén numbers\n\nCardona et al.",
                  TEAL, 26, 12.0).move_to([0, 1.3, 0])
        self.at(27, Write(header), FadeIn(p1, shift=UP * 0.2), run_time=0.9)
        self.frac(27, 0.5, Indicate(p1, color=YELLOW, scale_factor=1.02), run_time=0.8)
        # cue 28: fixed-mesh method -> ALE moving mesh
        fx = chip("fixed-mesh method", C_CONV, 26, fill=0.08)
        al = chip("Arbitrary-Lagrangian-Eulerian\nmoving-mesh solver", C_MESH, 26, fill=0.08)
        row = VGroup(fx, al).arrange(RIGHT, buff=2.2).move_to([0, -0.7, 0])
        arr = Arrow(fx.get_right(), al.get_left(), buff=0.12, color=WHITE)
        self.at(28, FadeIn(fx, shift=UP * 0.15), run_time=0.6)
        self.frac(28, 0.4, GrowArrow(arr), FadeIn(al, shift=UP * 0.15), run_time=0.9)
        # cue 29: retain every structural property
        keep = note("rigorously retain every structural property:", 22, YELLOW).move_to([0, -1.75, 0])
        k = VGroup(chip("discrete local and global\ndivergence constraints", C_B, 18, fill=0.08),
                   chip("exact conservation of mass,\nmomentum, total energy", C_MESH, 18, fill=0.08),
                   chip("asymptotic-preserving stability,\nall Mach and Alfvén numbers", C_MAG, 18, fill=0.08)
                   ).arrange(RIGHT, buff=0.4).move_to([0, -2.6, 0])
        clamp_width(k, 12.2)
        self.at(29, FadeIn(keep), run_time=0.5)
        for i, m in enumerate(k):
            self.frac(29, 0.2 + 0.25 * i, FadeIn(m, shift=UP * 0.15), run_time=0.5)
        self.snap("paper1")
        self.finish()


# ==========================================================================
# A3_1 -- scope, part 2: constrained mesh motion   (cues 30-33)
# ==========================================================================
class A3_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["A3_1"], END["A3_1"]

    def construct(self):
        header = hdr("Scope")
        self.add(header)
        # cue 30: mesh deformation must respect the involution
        p2 = card("Involution-Preserving Schemes Through Constrained Mesh Motion:\n"
                  "A Novel Arbitrary-Lagrangian-Eulerian Framework\n\nCardona et al.",
                  TEAL, 26, 12.0).move_to([0, 1.5, 0])
        w = note("make the mesh deformation respect the magnetic involution, rather than fight it", 22, YELLOW)
        w.move_to([0, -0.2, 0])
        clamp_width(w, 12.0)
        self.at(30, FadeIn(p2, shift=UP * 0.2), run_time=0.9)
        self.frac(30, 0.55, FadeIn(w), run_time=0.7)
        # cue 31: algebraic-geometric duality
        self.at(31, FadeOut(p2), FadeOut(w), run_time=0.5)
        dual = tex(r"\text{algebraic}\ \longleftrightarrow\ \text{geometric}", 56, YELLOW).move_to([0, 1.8, 0])
        dn = note("the governing philosophy: an algebraic–geometric duality", 22, GREY_B).move_to([0, 0.8, 0])
        self.play(Write(dual), FadeIn(dn), run_time=1.1)
        # cue 32: DG basis inside each cell + vertex motion for normal-trace continuity
        al = card("algebraic  (inside each cell)\n\nlocally divergence-free polynomial\nbases of arbitrary degree,\nhigh-order DG",
                  C_B, 20, 5.6).move_to([-3.3, -1.3, 0])
        ge = card("geometric  (at the vertices)\n\ninterior vertex motion chosen to\nenforce continuity of the normal\nmagnetic trace across interfaces",
                  C_MESH, 20, 5.6).move_to([3.3, -1.3, 0])
        self.at(32, FadeIn(al, shift=UP * 0.15), run_time=0.7)
        self.frac(32, 0.5, FadeIn(ge, shift=UP * 0.15), run_time=0.7)
        # cue 33: coupling keeps B solenoidal locally and globally, without over-constraining
        self.at(33, FadeOut(dn), run_time=0.3)
        out = chip("B stays solenoidal locally and globally", C_MESH, 24, fill=0.1).move_to([0, 0.8, 0])
        oc = note("without over-constraining the discrete PDE operator", 20, GREY_B).move_to([0, 0.15, 0])
        self.play(FadeIn(out, shift=UP * 0.15), FadeIn(oc), run_time=0.7)
        self.snap("duality")
        self.finish()


# ==========================================================================
# A4 -- baseline solver: governing equations   (cues 34-36)
# ==========================================================================
class A4(SyncedScene):
    AUDIO_START, AUDIO_END = START["A4"], END["A4"]

    def construct(self):
        header = hdr("Semi-Implicit FV/DG", kind="section")
        # cue 34: work backwards from the fixed-grid solver
        c = [chip("continuous PDE splitting", C_CONV, 24, fill=0.08),
             chip("hybrid spatial discretization", C_MAG, 24, fill=0.08),
             chip("temporal integrator", C_PRES, 24, fill=0.08)]
        row = VGroup(*c).arrange(RIGHT, buff=0.9).move_to([0, 0.5, 0])
        ar = VGroup(Arrow(c[0].get_right(), c[1].get_left(), buff=0.1, color=WHITE),
                    Arrow(c[1].get_right(), c[2].get_left(), buff=0.1, color=WHITE))
        t34 = note("before the mesh moves: work backwards from the baseline fixed-grid solver", 22, YELLOW)
        t34.move_to([0, 2.0, 0])
        clamp_width(t34, 12.0)
        self.at(34, Write(header), FadeIn(t34), run_time=0.7)
        self.frac(34, 0.3, LaggedStart(FadeIn(c[0]), GrowArrow(ar[0]), FadeIn(c[1]), GrowArrow(ar[1]),
                                       FadeIn(c[2]), lag_ratio=0.3), run_time=1.6)
        # cue 35: the 2-D ideal MHD conservation laws
        self.at(35, *[FadeOut(m) for m in [t34, row, ar]], run_time=0.5)
        X = LEFT_X
        q = eq(r"\vq=(\rho,\ \vm,\ E,\ \vB)^\top,\qquad \vm=\rho\vu", 2.0, 32, YELLOW, x=X)
        qn = note("two-dimensional ideal MHD, Gaussian units", 18, GREY_B).next_to(q, RIGHT, buff=0.7)
        e1 = eq(r"\partial_t\rho+\Div(\rho\vu)=0", 1.15, 30, C_CONV, x=X, maxw=9.5)
        e2 = eq(r"\partial_t\vm+\Div\Big(\vm\otimes\vu+\big(p+\tfrac{|\vB|^2}{8\pi}\big)\II-\tfrac{\vB\otimes\vB}{4\pi}\Big)=\mathbf{0}",
                0.3, 30, C_CONV, x=X, maxw=11.4)
        e3 = eq(r"\partial_tE+\Div\Big[\big(E+p+\tfrac{|\vB|^2}{8\pi}\big)\vu-\tfrac{(\vu\cdot\vB)}{4\pi}\vB\Big]=0",
                -0.6, 30, C_CONV, x=X, maxw=11.4)
        e4 = eq(r"\partial_t\vB+\Div\big(\vB\otimes\vu-\vu\otimes\vB\big)=\mathbf{0}", -1.45, 30, C_B, x=X, maxw=10.0)
        ns = VGroup(note("mass", 18, GREY_B), note("momentum", 18, GREY_B), note("total energy", 18, GREY_B),
                    note("induction (Faraday)", 18, GREY_B))
        for n_, e_ in zip(ns, [e1, e2, e3, e4]):
            n_.move_to([RIGHT_X - 0.9, e_.get_center()[1], 0])
        self.play(Write(q), FadeIn(qn), run_time=1.2)
        for e_, n_, f in zip([e1, e2, e3, e4], ns, (0.25, 0.45, 0.65, 0.85)):
            self.frac(35, f, Write(e_), FadeIn(n_), run_time=1.3)
        # cue 36: solenoidality involution and ideal-gas closure
        d = eq(r"\nabla\cdot\vB=0", -2.25, 32, C_B, x=X, maxw=5)
        dn = note("solenoidality involution", 18, C_B).next_to(d, RIGHT, buff=0.5)
        eos = eq(r"E=\frac{p}{\gamma-1}+\tfrac12\rho|\vu|^2+\frac{|\vB|^2}{8\pi}", -2.9, 30, YELLOW, x=X, maxw=9)
        eosn = note("ideal-gas closure: thermal + kinetic + magnetic energy", 18, YELLOW).next_to(eos, RIGHT, buff=0.5)
        self.at(36, Write(d), FadeIn(dn), run_time=0.9)
        self.frac(36, 0.35, Write(eos), FadeIn(eosn), run_time=1.3)
        self.snap("mhd")
        self.finish()


# ==========================================================================
# A4_1 -- three-way flux splitting   (cues 37-43)
# ==========================================================================
class A4_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["A4_1"], END["A4_1"]

    def construct(self):
        header = hdr("Semi-Implicit FV/DG", kind="section")
        # cue 37: partition the flux into three sub-systems
        tot = mt([r"\FF(\vq)", r"=", r"\FF^{c}(\vq)", r"+", r"\FF^{m}(\vq)", r"+", r"\FF^{p}(\vq)"], 40,
                 {2: C_CONV, 4: C_MAG, 6: C_PRES}).move_to([0, 1.9, 0])
        why = note("so the time step depends only on the fluid velocity: remove acoustic and Alfvén stiffness", 20, GREY_B)
        why.move_to([0, 1.2, 0])
        clamp_width(why, 12.0)
        self.at(37, Write(header), Write(tot), run_time=1.2)
        self.frac(37, 0.5, FadeIn(why), run_time=0.7)
        # cue 38: convective flux
        Fc = tex(r"\FF^{c}=\begin{pmatrix}\rho\vu\\ \vm\otimes\vu\\ E\vu\\ \mathbf{0}\end{pmatrix}", 38, C_CONV)
        Fc.move_to([-3.4, -0.9, 0])
        lc = note("purely convective:\nmass, momentum, total energy\ntransported at the fluid velocity,\nB untouched", 20, C_CONV)
        lc.move_to([3.2, -0.9, 0])
        self.at(38, FadeOut(why), FadeIn(Fc, shift=UP * 0.15), FadeIn(lc), run_time=0.9)
        # cue 39: eigenvalues
        ev = mt([r"\lambda_k=\vu\cdot\vn"], 40, {0: YELLOW}).move_to([3.2, -2.3, 0])
        evn = note("no acoustic or Alfvén speeds", 18, YELLOW).next_to(ev, DOWN, buff=0.15)
        self.at(39, Write(ev), FadeIn(evn), run_time=0.9)
        # cue 40: magnetic flux
        Fm = tex(r"\FF^{m}=\begin{pmatrix}\mathbf{0}\\ \frac{|\vB|^2}{8\pi}\II-\frac{\vB\otimes\vB}{4\pi}\\"
                 r"\frac{|\vB|^2}{8\pi}\vu-\frac{(\vu\cdot\vB)}{4\pi}\vB\\ \vB\otimes\vu-\vu\otimes\vB\end{pmatrix}",
                 32, C_MAG).move_to([-2.4, -0.95, 0])
        lm = note("magnetic:\nMaxwell stress in the momentum row,\nmagnetic work in the energy row,\nfull induction flux (Faraday)",
                  20, C_MAG).move_to([4.0, -0.9, 0])
        self.at(40, *[FadeOut(m) for m in [Fc, lc, ev, evn]], run_time=0.4)
        self.play(FadeIn(Fm, shift=UP * 0.15), FadeIn(lm), run_time=0.8)
        # cue 41: 1/8pi versus 1/4pi in the energy row
        er = mt([r"\frac{|\vB|^2}{8\pi}\vu-\frac{(\vu\cdot\vB)}{4\pi}\vB"], 34, {0: C_MAG}).move_to([-1.5, -2.55, 0])
        ern = note("energy row: 1/8π, not 1/4π\n(F^c already carries one copy of the magnetic energy)", 18, YELLOW)
        ern.next_to(er, RIGHT, buff=0.5)
        self.at(41, *[FadeOut(m) for m in [lm]], FadeIn(er), FadeIn(ern), run_time=0.9)
        # cue 42: the sum is the exact Poynting flux
        self.at(42, *[FadeOut(m) for m in [Fm, er, ern]], run_time=0.5)
        py = mt([r"\underbrace{\frac{|\vB|^2}{8\pi}\vu}_{\text{in }E\vu\ \in\ \FF^{c}}", r"+",
                 r"\underbrace{\Big[\frac{|\vB|^2}{8\pi}\vu-\frac{(\vu\cdot\vB)}{4\pi}\vB\Big]}_{\FF^{m}}",
                 r"=", r"\frac{|\vB|^2}{4\pi}\vu-\frac{(\vu\cdot\vB)}{4\pi}\vB"], 30,
                {0: C_CONV, 2: C_MAG, 4: YELLOW}).move_to([0, -0.6, 0])
        clamp_width(py, 12.4)
        pyn = note("= the exact Poynting flux", 22, YELLOW).move_to([0, -2.0, 0])
        self.play(Write(py), run_time=1.5)
        self.frac(42, 0.6, FadeIn(pyn), run_time=0.6)
        # cue 43: acoustic pressure flux
        self.at(43, FadeOut(py), FadeOut(pyn), run_time=0.5)
        Fp = tex(r"\FF^{p}=\begin{pmatrix}\mathbf{0}\\ p\,\II\\ p\,\vu\\ \mathbf{0}\end{pmatrix}", 38, C_PRES)
        Fp.move_to([-3.0, -0.9, 0])
        lp = note("acoustic pressure flux:\nthermal pressure force\nand acoustic pressure work", 20, C_PRES)
        lp.move_to([3.0, -0.9, 0])
        self.play(FadeIn(Fp, shift=UP * 0.15), FadeIn(lp), run_time=0.8)
        self.snap("split")
        self.finish()


# ==========================================================================
# A5 -- baseline: FV for the fluid, Rusanov flux   (cues 44-49)
# ==========================================================================
class A5(SyncedScene):
    AUDIO_START, AUDIO_END = START["A5"], END["A5"]

    def construct(self):
        header = hdr("Hybrid Spatial Discretization", kind="subsubsection")
        # cue 44: two discretizations tailored to fluid and magnetic subsystems
        hf = chip("fluid:  ρ, m, E   →   finite volume", C_CONV, 24, fill=0.08)
        hm = chip("magnetic:  B   →   discontinuous Galerkin", C_B, 24, fill=0.08)
        heads = VGroup(hf, hm).arrange(RIGHT, buff=0.7).move_to([0, 1.65, 0])
        clamp_width(heads, 12.2)
        self.at(44, Write(header), FadeIn(hf, shift=UP * 0.15), run_time=0.7)
        self.frac(44, 0.4, FadeIn(hm, shift=UP * 0.15), run_time=0.7)
        # cue 45: second-order FV for rho, m, E
        cL = Square(side_length=1.7, color=C_CONV, stroke_width=3, fill_color=C_CONV, fill_opacity=0.08)
        cR = cL.copy()
        cL.move_to([-1.2, 0.0, 0]); cR.move_to([0.5, 0.0, 0])
        qc = tex(r"\vq_c", 30, C_CONV).move_to(cL.get_center() + LEFT * 0.25)
        qn = tex(r"\vq_{c'}", 30, C_CONV).move_to(cR.get_center() + RIGHT * 0.25)
        t45 = note("cell averages of the\nconserved fluid variables,\nsecond-order accurate", 18, C_CONV)
        t45.move_to([-4.7, 0.0, 0])
        self.at(45, hm.animate.set_opacity(0.35), FadeIn(cL), FadeIn(cR), FadeIn(qc), FadeIn(qn), FadeIn(t45),
                run_time=0.8)
        # cue 46: explicit convective flux at each quadrature point (Rusanov)
        face = Line([-0.35, -0.85, 0], [-0.35, 0.85, 0], color=YELLOW, stroke_width=5)
        qp = VGroup(*[Dot([-0.35, y, 0], radius=0.07, color=YELLOW) for y in (-0.55, 0.0, 0.55)])
        qpl = note("quadrature points\non the face", 16, YELLOW).move_to([-0.35, -1.35, 0])
        rus = mt([r"\widehat{\FF}^{c}_{f,q}=", r"\tfrac12\big(\FF^c(\vq^-_{f,q})+\FF^c(\vq^+_{f,q})\big)\vn_{cf}",
                  r"-\tfrac12\,s^{\max}_{f,q}\,(\vq^+_{f,q}-\vq^-_{f,q})"], 30, {1: C_CONV, 2: C_MAG})
        clamp_width(rus, 12.2)
        rus.move_to([0, -2.2, 0])
        rn = note("Rusanov numerical flux", 20, YELLOW).move_to([-4.6, -1.65, 0])
        self.at(46, Create(face), FadeIn(qp), FadeIn(qpl), run_time=0.8)
        self.frac(46, 0.4, Write(rus), FadeIn(rn), run_time=1.6)
        # cue 47: reconstructed left/right states, normal, dissipation bounds only the convective speed
        qm = tex(r"\vq^-", 28, C_CONV).move_to([-0.8, 0.62, 0])
        qpp = tex(r"\vq^+", 28, C_CONV).move_to([0.1, 0.62, 0])
        nn = Arrow([-0.35, 0.0, 0], [0.9, 0.0, 0], buff=0, color=WHITE, stroke_width=3, tip_length=0.15)
        nl = tex(r"\vn_{cf}", 28).move_to([0.45, -0.3, 0])
        sm = note("s_max bounds only the local\nconvective normal speed |u·n|", 18, C_MAG).move_to([4.4, 0.1, 0])
        self.at(47, FadeOut(qpl), FadeIn(qm), FadeIn(qpp), GrowArrow(nn), FadeIn(nl), FadeIn(sm), run_time=0.9)
        # cue 48: neither sound speed nor Alfven speed
        no = VGroup(VGroup(tex(r"c_s", 30, RED), cross()).arrange(RIGHT, buff=0.2),
                    VGroup(tex(r"c_A", 30, RED), cross()).arrange(RIGHT, buff=0.2)).arrange(RIGHT, buff=0.8)
        no.move_to([4.4, -1.0, 0])
        self.at(48, FadeIn(no), run_time=0.7)
        # cue 49: no excessive numerical diffusion at low Mach / low beta
        out = chip("no excessive numerical diffusion in the low-Mach and low-β limits", C_MESH, 22, fill=0.1)
        out.move_to([0, -3.0, 0])
        clamp_width(out, 11.8)
        self.at(49, FadeIn(out, shift=UP * 0.15), run_time=0.7)
        self.snap("fv")
        self.finish()


# ==========================================================================
# A5_1 -- the five-coefficient locally divergence-free DG basis   (cues 50-52)
# ==========================================================================
class A5_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["A5_1"], END["A5_1"]

    def construct(self):
        header = hdr("Hybrid Spatial Discretization", kind="subsubsection")
        # cue 50: B in five locally divergence-free DG modes per 2-D cell
        fns = [lambda x, y: (1.0, 0.0), lambda x, y: (0.0, 1.0), lambda x, y: (y, 0.0),
               lambda x, y: (0.0, x), lambda x, y: (x, -y)]
        labs = [r"\vphi_1=\binom{1}{0}", r"\vphi_2=\binom{0}{1}", r"\vphi_3=\binom{\eta}{0}",
                r"\vphi_4=\binom{0}{\xi}", r"\vphi_5\propto\binom{\xi}{-\eta}"]
        xs = [-4.8, -2.4, 0.0, 2.4, 4.8]
        panels = VGroup(*[field_panel(f, np.array([x, 0.5, 0]), size=1.9, n=5, color=C_B, scale=0.32)
                          for f, x in zip(fns, xs)])
        lab = VGroup(*[tex(s, 26, C_B).move_to([x, -0.9, 0]) for s, x in zip(labs, xs)])
        t50 = note("B is expanded in five locally divergence-free polynomial modes on each 2-D cell", 22, YELLOW)
        t50.move_to([0, 1.9, 0])
        clamp_width(t50, 12.2)
        self.at(50, Write(header), FadeIn(t50), run_time=0.7)
        self.play(LaggedStart(*[FadeIn(p) for p in panels], lag_ratio=0.25), run_time=1.6)
        self.frac(50, 0.6, FadeIn(lab), run_time=0.7)
        # cue 51: pointwise divergence vanishes identically
        dv = VGroup(*[tex(r"\nabla\cdot\vphi_k=0", 26, GREEN).move_to([x, -1.65, 0]) for x in xs])
        tk = VGroup(*[tick().move_to([x, -2.25, 0]) for x in xs])
        self.at(51, FadeIn(dv), FadeIn(tk), run_time=0.9)
        alg = chip("pointwise divergence vanishes identically, by algebraic construction", GREEN, 22, fill=0.08)
        alg.move_to([0, -3.0, 0])
        clamp_width(alg, 11.8)
        self.frac(51, 0.5, FadeIn(alg), run_time=0.6)
        # cue 52: normal-trace continuity across interfaces -> global compatibility
        self.at(52, *[FadeOut(m) for m in [panels, lab, dv, tk, alg, t50]], run_time=0.5)
        A, Bp = np.array([0.0, -1.3]), np.array([0.0, 1.3])
        aL, aR = np.array([-2.6, 0.1]), np.array([2.4, -0.1])
        c0 = (-0.2, 0.2)
        tL = Polygon(P3(A, c0), P3(Bp, c0), P3(aL, c0), color=C_CONV, stroke_width=3, fill_color=C_CONV,
                     fill_opacity=0.08)
        tR = Polygon(P3(A, c0), P3(Bp, c0), P3(aR, c0), color=C_MAG, stroke_width=3, fill_color=C_MAG,
                     fill_opacity=0.08)
        edge = Line(P3(A, c0), P3(Bp, c0), color=YELLOW, stroke_width=6)
        BL, BR = np.array([1.0, 0.5]), np.array([1.0, -0.3])
        arL = Arrow(P3(np.array([-1.3, 0.1]) - BL * 0.5, c0), P3(np.array([-1.3, 0.1]) + BL * 0.5, c0), buff=0,
                    color=C_B, stroke_width=4)
        arR = Arrow(P3(np.array([1.2, 0.0]) - BR * 0.5, c0), P3(np.array([1.2, 0.0]) + BR * 0.5, c0), buff=0,
                    color=C_B, stroke_width=4)
        nv = Arrow(P3(np.array([0.0, 0.0]), c0), P3(np.array([0.9, 0.0]), c0), buff=0, color=WHITE, stroke_width=3,
                   tip_length=0.15)
        nvl = tex(r"\vn", 28).move_to(P3(np.array([0.9, -0.3]), c0))
        e = tex(r"\vB^-\cdot\vn=\vB^+\cdot\vn", 40, YELLOW).move_to([-0.2, -2.1, 0])
        g = chip("normal-trace continuity across cell interfaces  ⇒  global divergence-free compatibility", C_MESH, 20,
                 fill=0.08).move_to([0, -3.0, 0])
        clamp_width(g, 12.2)
        self.play(FadeIn(tL), FadeIn(tR), Create(edge), run_time=0.8)
        self.play(GrowArrow(arL), GrowArrow(arR), GrowArrow(nv), FadeIn(nvl), run_time=0.8)
        self.frac(52, 0.4, Write(e), run_time=1.0)
        self.frac(52, 0.65, FadeIn(g), run_time=0.7)
        self.snap("dg")
        self.finish()


# ==========================================================================
# A5_2 -- Richardson extrapolation and the five stages   (cues 53-54)
# ==========================================================================
class A5_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["A5_2"], END["A5_2"]

    def construct(self):
        header = hdr("Temporal Discretization and Five-Stage Splitting", kind="subsubsection")
        # cue 53: second order in time via Richardson extrapolation
        y0 = -0.4
        xa, xm, xb = -4.5, 0.0, 4.5
        base = Line([xa - 0.3, y0, 0], [xb + 0.3, y0, 0], color=GREY_B, stroke_width=2)
        dots = VGroup(*[Dot([x, y0, 0], radius=0.09, color=WHITE) for x in (xa, xm, xb)])
        dl = VGroup(tex(r"\vq^n", 30).move_to([xa, y0 - 0.45, 0]), tex(r"t^{n}+\tfrac{\Dt}{2}", 26).move_to([xm, y0 - 0.5, 0]),
                    tex(r"\vq^{n+1}", 30).move_to([xb, y0 - 0.45, 0]))
        full = CurvedArrow([xa, y0 + 0.1, 0], [xb, y0 + 0.1, 0], angle=-1.0, color=C_MAG)
        fl = tex(r"\Phi_{\Dt}", 34, C_MAG).move_to([0, y0 + 1.55, 0])
        h1 = CurvedArrow([xa, y0 - 0.05, 0], [xm, y0 - 0.05, 0], angle=1.0, color=C_CONV)
        h2 = CurvedArrow([xm, y0 - 0.05, 0], [xb, y0 - 0.05, 0], angle=1.0, color=C_CONV)
        hl = VGroup(tex(r"\Phi_{\Dt/2}", 28, C_CONV).move_to([-2.25, y0 - 1.15, 0]),
                    tex(r"\Phi_{\Dt/2}", 28, C_CONV).move_to([2.25, y0 - 1.15, 0]))
        rich = mt([r"\vq^{n+1}=", r"2\,\Phi_{\Dt/2}\big(\Phi_{\Dt/2}(\vq^n)\big)", r"-", r"\Phi_{\Dt}(\vq^n)"], 38,
                  {1: C_CONV, 3: C_MAG}).move_to([0, 2.0, 0])
        self.at(53, Write(header), Create(base), FadeIn(dots), FadeIn(dl), run_time=0.8)
        self.frac(53, 0.15, Create(h1), Create(h2), FadeIn(hl), run_time=1.0)
        self.frac(53, 0.4, Create(full), FadeIn(fl), run_time=1.0)
        self.frac(53, 0.6, Write(rich), run_time=1.4)
        fo = note("first-order update operator Φ wrapped in Richardson extrapolation: second order in time", 20, YELLOW)
        fo.move_to([0, -3.0, 0])
        clamp_width(fo, 12.2)
        self.frac(53, 0.85, FadeIn(fo), run_time=0.6)
        # cue 54: five sequential stages
        self.at(54, *[FadeOut(m) for m in [base, dots, dl, full, fl, h1, h2, hl, rich, fo]], run_time=0.5)
        labels = ["explicit\nconvective\nupdate", "pressure\npredictor", "implicit linear\nmagnetic wave\nsolve",
                  "energy-bounded\nsolenoidal\nlimiting", "magnetic energy,\nimplicit pressure\nwave, momentum"]
        cols = [C_CONV, C_PRES, C_MAG, C_B, YELLOW]
        chips_ = VGroup(*[card(f"{i + 1}\n" + l, c, 18, 2.2) for i, (l, c) in enumerate(zip(labels, cols))])
        chips_.arrange(RIGHT, buff=0.25).move_to([0, 0.2, 0])
        clamp_width(chips_, 12.2)
        arrs = VGroup(*[Arrow(chips_[i].get_right(), chips_[i + 1].get_left(), buff=0.03, color=WHITE,
                              stroke_width=2, tip_length=0.12) for i in range(4)])
        t54 = note("each invocation of Φ executes five sequential stages of the semi-discrete splitting", 22, YELLOW)
        t54.move_to([0, 2.0, 0])
        clamp_width(t54, 12.2)
        self.play(FadeIn(t54), LaggedStart(*[FadeIn(c, shift=UP * 0.15) for c in chips_], lag_ratio=0.2),
                  FadeIn(arrs), run_time=1.6)
        self.snap("stages")
        self.finish()


# --------------------------------------------------------------------------
STAGES = ["1  explicit convective\n    update", "2  pressure predictor", "3  implicit magnetic\n    wave solve",
          "4  energy-bounded\n    limiting", "5  magnetic energy, pressure\n    wave, momentum"]


def stage_eq(s, y, size=28, color=None, maxw=9.2):
    return eq(s, y, size, color, x=-2.9, maxw=maxw)


# ==========================================================================
# A5_3 -- stages 1-4   (cues 55-62)
# ==========================================================================
class A5_3(SyncedScene):
    AUDIO_START, AUDIO_END = START["A5_3"], END["A5_3"]

    def construct(self):
        header = hdr("Temporal Discretization and Five-Stage Splitting", kind="subsubsection")
        r = rail(STAGES, x=-5.0, y=-0.2, w=3.3, size=17)
        # cue 55: explicit convective update; density fixed
        e1 = stage_eq(r"\vq^*=\vq^n-\Dt\,\Div\FF^{c}(\vq^n)", 1.5, 34, C_CONV)
        e2 = stage_eq(r"\rho^{n+1}=\rho^*", 0.4, 34, YELLOW)
        n2 = note("the updated mass density is fixed for the rest of the step", 18, GREY_B).move_to([3.0, 0.4, 0])
        self.at(55, Write(header), FadeIn(r), run_time=0.7)
        self.play(*rail_set(r, 0), Write(e1), run_time=1.2)
        self.frac(55, 0.5, Write(e2), FadeIn(n2), run_time=1.0)
        # cue 56: explicit pressure-gradient predictor
        self.at(56, *rail_set(r, 1), *[FadeOut(m) for m in [e1, e2, n2]], run_time=0.5)
        p1 = stage_eq(r"\widetilde{\vm}^{*}=\vm^*-\Dt\,\nabla p^n", 1.2, 34, C_PRES)
        pn = note("explicit pressure-gradient predictor applied to the intermediate momentum:\n"
                  "supplies a consistent advective velocity for the induction step", 18, GREY_B)
        pn.move_to([1.6, -0.2, 0])
        clamp_width(pn, 9.2)
        self.play(Write(p1), FadeIn(pn), run_time=1.1)
        # cue 57: semi-implicit Maxwell stress
        self.at(57, *rail_set(r, 2), *[FadeOut(m) for m in [p1, pn]], run_time=0.5)
        tb = stage_eq(r"\mathbb{T}_B=\frac{\vB^n\cdot\vB^{n+1}}{8\pi}\,\II-\frac{\vB^{n+1}\otimes\vB^n}{4\pi}", 1.7, 30, C_MAG)
        tbn = note("semi-implicitly linearized Maxwell stress: known B^n, unknown B^{n+1}", 17, GREY_B)
        tbn.move_to([1.6, 0.85, 0])
        clamp_width(tbn, 9.2)
        self.play(Write(tb), FadeIn(tbn), run_time=1.3)
        # cue 58: coupled momentum and induction equations
        c1 = stage_eq(r"\vm^{**}=\vm^*-\Dt\,\Div\mathbb{T}_B", 0.0, 30)
        c2 = stage_eq(r"\vB^{n+1}=\vB^n-\Dt\,\Div\big(\vB^n\otimes\vu^{**}-\vu^{**}\otimes\vB^n\big)", -0.9, 30)
        self.at(58, Write(c1), run_time=1.0)
        self.play(Write(c2), run_time=1.3)
        # cue 59: substitute u** = m**/rho*: one linear magnetic wave equation
        self.at(59, *[FadeOut(m) for m in [c1, c2, tbn]], tb.animate.shift(UP * 0.1), run_time=0.5)
        wv = stage_eq(r"\vB^{n+1}-\Dt^2\,\Div\big(\vB^n\otimes\vw-\vw\otimes\vB^n\big)=\vb^n", 0.4, 30, YELLOW)
        wd = stage_eq(r"\vw:=\frac{\Div\mathbb{T}_B}{\rho^*},\qquad \vu^{**}=\frac{\vm^{**}}{\rho^*}", -0.6, 28)
        wn = note("a single linear vector magnetic wave equation for B^{n+1}", 18, YELLOW).move_to([1.6, 1.05, 0])
        self.play(Write(wv), FadeIn(wn), run_time=1.3)
        self.frac(59, 0.5, Write(wd), run_time=1.0)
        # cue 60: explicit right-hand side; Alfven stiffness removed
        bn = stage_eq(r"\vb^n=\vB^n-\Dt\,\Div\Big(\vB^n\otimes\frac{\vm^*}{\rho^*}-\frac{\vm^*}{\rho^*}\otimes\vB^n\Big)", -1.85, 28, C_MAG)
        self.at(60, Write(bn), run_time=1.3)
        sv = chip("solved in the constrained DG space: Alfvén stiffness removed completely", C_MESH, 18, fill=0.08)
        sv.move_to([1.6, -2.85, 0])
        clamp_width(sv, 9.2)
        self.frac(60, 0.5, FadeIn(sv), run_time=0.6)

        # cue 61: troubled cells and neighbours
        self.at(61, *rail_set(r, 3), *[FadeOut(m) for m in [tb, wv, wd, wn, bn, sv]], run_time=0.5)
        avg = [0.1, 0.18, 0.35, 0.75, 0.4, 0.22, 0.15]
        slope = [0.05, 0.08, 0.7, 1.5, -0.9, 0.08, 0.05]
        x0, cw, yb = -2.5, 1.3, 0.2
        cells = VGroup(*[Rectangle(width=cw, height=0.7, color=GREY_B, stroke_width=2)
                         .move_to([x0 + k * cw, yb - 1.0, 0]) for k in range(7)])
        for k in (2, 4):
            cells[k].set_stroke(ORANGE, 4).set_fill(ORANGE, 0.12)
        cells[3].set_stroke(RED, 4).set_fill(RED, 0.18)
        before = VGroup(*[Line([x0 + k * cw - cw * 0.45, yb + 0.3 + 1.3 * avg[k] - 0.5 * slope[k] * 0.55, 0],
                               [x0 + k * cw + cw * 0.45, yb + 0.3 + 1.3 * avg[k] + 0.5 * slope[k] * 0.55, 0],
                               color=GREY_B, stroke_width=5) for k in range(7)])
        tl = note("troubled cell", 17, RED).move_to([x0 + 3 * cw, yb - 1.7, 0])
        nl = note("face neighbours", 17, ORANGE).move_to([x0 + 3 * cw, yb - 2.1, 0])
        self.play(FadeIn(cells), FadeIn(before), FadeIn(tl), FadeIn(nl), run_time=0.9)
        t61 = note("flagged near shocks and strong current sheets", 20, YELLOW).move_to([1.6, 2.0, 0])
        self.frac(61, 0.3, FadeIn(t61), run_time=0.5)
        # cue 62: limiter damps spurious slopes, keeps divergence-freeness, bounds the energy
        th = 0.25
        after = VGroup(*[Line([x0 + k * cw - cw * 0.45, yb + 0.3 + 1.3 * avg[k] - 0.5 * slope[k] * (th if k in (2, 3, 4) else 1) * 0.55, 0],
                              [x0 + k * cw + cw * 0.45, yb + 0.3 + 1.3 * avg[k] + 0.5 * slope[k] * (th if k in (2, 3, 4) else 1) * 0.55, 0],
                              color=GREEN, stroke_width=5) for k in range(7)])
        self.at(62, *[Transform(b, a_) for b, a_ in zip(before, after)], run_time=1.4)
        thl = tex(r"\theta_c\in[0,1]", 30, GREEN).move_to([1.6, 2.0 - 0.0, 0])
        f1 = VGroup(note("damps spurious high-order magnetic slopes", 17, GREEN),
                    note("keeps local divergence-freeness", 17, GREEN),
                    note("prevents unphysical magnetic-energy growth", 17, GREEN)).arrange(DOWN, aligned_edge=LEFT, buff=0.12)
        f1.move_to([1.6, -3.0 + 0.2, 0])
        self.play(FadeOut(t61), FadeIn(thl), FadeIn(f1), run_time=0.8)
        self.snap("limiter")
        self.finish()


# ==========================================================================
# A5_4 -- stage 5: magnetic energy, pressure wave, momentum   (cues 63-66)
# ==========================================================================
class A5_4(SyncedScene):
    AUDIO_START, AUDIO_END = START["A5_4"], END["A5_4"]

    def construct(self):
        header = hdr("Temporal Discretization and Five-Stage Splitting", kind="subsubsection")
        r = rail(STAGES, x=-5.0, y=-0.2, w=3.3, size=17)
        self.add(header, r)
        for _k, _it in enumerate(r):
            if _k == 4:
                _it[0].set_stroke(YELLOW, 4).set_fill(YELLOW, 0.12); _it[1].set_color(WHITE)
        # cue 63: magnetic work enters the energy
        a1 = stage_eq(r"m_B^{n+1}=\frac{|\vB^{n+1}|^2}{8\pi}", 1.7, 32, C_B)
        a2 = stage_eq(r"E^{**}=E^*-\Dt\,\Div\Big(2\,m_B^{n+1}\vu^n-\frac{(\vu^n\cdot\vB^{n+1})\vB^{n+1}}{4\pi}\Big)", 0.4, 30, C_MAG)
        an = note("updated magnetic energy density  →  incorporate the magnetic work", 18, GREY_B).move_to([1.6, -0.6, 0])
        self.at(63, Write(a1), run_time=0.9)
        self.play(Write(a2), FadeIn(an), run_time=1.5)
        # cue 64: implicit pressure-gradient update in the enthalpy-form energy update
        self.at(64, *[FadeOut(m) for m in [a1, a2, an]], run_time=0.5)
        b1 = stage_eq(r"\vm^{n+1}=\vm^{**}-\Dt\,\Div\big(p^{n+1}\II\big)", 1.5, 32, C_PRES)
        b2 = stage_eq(r"E^{n+1}=E^{**}-\Dt\,\Div\big(h^n\,\vm^{n+1}\big)", 0.4, 32, C_PRES)
        bn = note("implicit pressure-gradient momentum update coupled into\nthe enthalpy-form total-energy update", 18, GREY_B)
        bn.move_to([1.6, -0.8, 0])
        self.play(Write(b1), run_time=1.0)
        self.frac(64, 0.4, Write(b2), FadeIn(bn), run_time=1.0)
        # cue 65: eliminating the new momentum -> elliptic pressure wave equation
        self.at(65, *[FadeOut(m) for m in [b1, b2, bn]], run_time=0.5)
        c1 = stage_eq(r"E^{n+1}-\Dt^2\,\Div\big(h^n\nabla p^{n+1}\big)", 1.3, 32, YELLOW)
        c2 = stage_eq(r"\qquad=E^{**}-(\rho k)^n-m_B^{n+1}-\Dt\,\Div\big(h^n\vm^{**}\big)", 0.3, 30)
        cn = note("elliptic pressure wave equation: removes acoustic stiffness", 18, YELLOW).move_to([1.6, -0.9, 0])
        self.play(Write(c1), run_time=1.1)
        self.frac(65, 0.4, Write(c2), FadeIn(cn), run_time=1.1)
        # cue 66: closed by the ideal-gas EOS; final conservative momentum update
        d1 = stage_eq(r"p^{n+1}=p(E^{n+1})", -1.8, 32, GREEN)
        d1n = note("closed by the ideal-gas equation of state", 18, GREEN).move_to([3.6, -1.8, 0])
        d2 = stage_eq(r"\vm^{n+1}=\vm^{**}-\Dt\,\nabla p^{n+1}", -2.7, 32, C_PRES)
        d2n = note("final conservative momentum update", 18, C_PRES).move_to([3.6, -2.7, 0])
        self.at(66, Write(d1), FadeIn(d1n), run_time=1.0)
        self.frac(66, 0.45, Write(d2), FadeIn(d2n), run_time=1.0)
        self.snap("pressure")
        self.finish()


# ==========================================================================
# A6 -- moving-mesh kinematics, exact discrete GCL   (cues 67-74)
# ==========================================================================
def _mesh_motion(seed=3, nx=6, ny=4, w=5.4, h=3.6, dt=0.6):
    P, tris, edges, interior = make_mesh(nx, ny, w, h, jit=0.14, seed=seed)
    V = np.array([0.8 * np.array([-p[1], p[0]]) * (1 - (2 * p[0] / w) ** 2) * (1 - (2 * p[1] / h) ** 2)
                  for p in P]) * interior[:, None]
    a0 = tri_areas(P, tris)
    while tri_areas(P + dt * V, tris).min() < 0.25 * a0.min():
        dt *= 0.85
    return P, tris, edges, interior, V, dt


class A6(SyncedScene):
    AUDIO_START, AUDIO_END = START["A6"], END["A6"]

    def construct(self):
        header = hdr("Arbitrary Lagrangian Eulerian", kind="section")
        P, tris, edges, interior, V, dt = _mesh_motion()
        c = (-3.2, -0.55)
        # cue 67: now introduce mesh motion
        c67 = chip("now let the mesh move: where do the Eulerian assumptions break down?", C_MESH, 24, fill=0.08)
        c67.move_to([0, 0.4, 0])
        clamp_width(c67, 11.8)
        self.at(67, Write(header), FadeIn(c67, shift=UP * 0.15), run_time=0.8)
        # cue 68: conformal mesh, piecewise-linear trajectories
        tt = ValueTracker(0.0)
        self.add(tt)
        mesh = always_redraw(lambda: mesh_lines(P + tt.get_value() * dt * V, edges, c, 1.0, GREY_B, 2))
        # highlighted triangle: the interior one that moves the most
        cand = [k for k, t in enumerate(tris) if all(interior[i] for i in t)]
        k0 = max(cand, key=lambda k: sum(np.linalg.norm(V[i]) for i in tris[k]))
        tv = tris[k0]
        old = DashedVMobject(Polygon(*[P3(P[i], c) for i in tv], color=GREY_B, stroke_width=3), num_dashes=30)
        cell = always_redraw(lambda: Polygon(*[P3(P[i] + tt.get_value() * dt * V[i], c) for i in tv], color=YELLOW,
                                             stroke_width=4, fill_color=YELLOW, fill_opacity=0.25))
        traj = mt([r"\vx_p(t)=\vx_p^n+(t-t^n)\,\vV_p^n,\quad t\in[t^n,t^{n+1}]"], 28, {0: C_MESH})
        clamp_width(traj, 5.7)
        traj.move_to([3.6, 1.6, 0])
        tn = note("conformal 2-D unstructured mesh;\nvertices follow piecewise-linear paths", 18, GREY_B).move_to([3.6, 0.7, 0])
        self.at(68, FadeOut(c67), FadeIn(mesh), run_time=0.7)
        self.play(Write(traj), FadeIn(tn), FadeIn(old), FadeIn(cell), run_time=1.0)
        self.play(tt.animate.set_value(1.0), run_time=3.0)
        # cue 69: Reynolds transport theorem
        rtt = mt([r"\frac{d}{dt}\int_{\omega_c(t)}\psi\,d\vx&=\int_{\omega_c(t)}\partial_t\psi\,d\vx\\ &\quad"
                  r"+\int_{\partial\omega_c(t)}\psi\,(\vV\cdot\vn)\,dS"], 26)
        clamp_width(rtt, 5.8)
        rtt.move_to([3.6, -0.55, 0])
        rl = note("Reynolds Transport Theorem", 18, YELLOW).move_to([3.6, 0.3, 0])
        self.at(69, FadeOut(traj), FadeOut(tn), FadeIn(rl), Write(rtt), run_time=1.4)
        # cue 70: psi = 1 -> continuous GCL
        gcl = mt([r"\frac{d}{dt}|\omega_c(t)|=\int_{\partial\omega_c(t)}\vV\cdot\vn\,dS"], 26, {0: C_KEY})
        clamp_width(gcl, 5.8)
        gcl.move_to([3.6, -2.1, 0])
        gl = note("ψ ≡ 1  →  Geometric Conservation Law", 18, C_KEY).move_to([3.6, -1.4, 0])
        self.at(70, FadeIn(gl), Write(gcl), run_time=1.2)
        # cue 71: edge normals are linear in time
        self.at(71, FadeOut(rtt), FadeOut(rl), FadeOut(gl), gcl.animate.move_to([3.6, 1.7, 0]), run_time=0.5)
        lin = mt([r"|f|\,\vn_{cf}(t)\ \text{linear in }t,\qquad \vV_f\ \text{constant}"], 24, {0: C_MESH})
        clamp_width(lin, 5.8)
        lin.move_to([3.6, 0.5, 0])
        ln = note("straight edge, endpoints at constant velocity:\nlength-weighted normal varies linearly in time", 17, GREY_B)
        ln.move_to([3.6, -0.5, 0])
        self.play(FadeIn(lin), FadeIn(ln), run_time=0.8)
        # cue 72: midpoint rule integrates the swept volume exactly (numerical check)
        X0 = P[tv]
        V0 = V[tv]
        Xm = X0 + 0.5 * dt * V0
        dA = quad_area(X0 + dt * V0) - quad_area(X0)
        sweep = 0.0
        for i in range(3):
            e = Xm[(i + 1) % 3] - Xm[i]
            nvec = np.array([e[1], -e[0]])
            sweep += dt * 0.5 * (V0[i] + V0[(i + 1) % 3]) @ nvec
        assert abs(dA - sweep) < 1e-12
        self.at(72, *[FadeOut(m) for m in [lin, ln]], run_time=0.4)
        dg = mt([r"|\omega_c^{n+1}|-|\omega_c^n|=\Dt\sum_{f}|f^{n+1/2}|\,\vV_f\cdot\vn_{cf}^{n+1/2}"], 26, {0: C_KEY})
        clamp_width(dg, 5.8)
        dg.move_to([3.6, 0.6, 0])
        dgn = note("temporal midpoint rule: zero quadrature error", 17, YELLOW).move_to([3.6, -0.1, 0])
        chk = VGroup(note(f"highlighted cell:   Δ|ω| = {dA:+.8f}", 17, WHITE),
                     note(f"face sum:                  {sweep:+.8f}", 17, WHITE)).arrange(DOWN, aligned_edge=LEFT, buff=0.1)
        chk.move_to([3.6, -1.0, 0])
        self.play(Write(dg), FadeIn(dgn), run_time=1.2)
        self.frac(72, 0.5, FadeIn(chk), run_time=0.7)
        # cue 73: foundation of free-stream preservation
        self.at(73, FadeOut(gcl), run_time=0.3)
        fs = chip("foundation of free-stream preservation", C_MESH, 22, fill=0.1).move_to([3.6, -2.1, 0])
        self.play(FadeIn(fs, shift=UP * 0.15), run_time=0.6)
        # cue 74: uniform fields: sweeping cancels the volume change to machine precision
        fs2 = note("uniform fluid and magnetic fields: boundary sweeping terms\ncancel the cell-volume change to machine precision", 17, GREEN)
        fs2.move_to([3.6, -2.8, 0])
        self.at(74, FadeIn(fs2), run_time=0.6)
        self.snap("gcl")
        self.finish()


# ==========================================================================
# A6_1 -- why naive flux subtraction fails   (cues 75-77)
# ==========================================================================
class A6_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["A6_1"], END["A6_1"]

    def construct(self):
        header = hdr("Why Naive Flux Subtraction Fails", kind="subsubsection")
        # cue 75: the natural heuristic
        h = note("the natural first heuristic when converting a fixed-grid solver to ALE:", 22, YELLOW)
        h.move_to([0, 1.7, 0])
        f1 = mt([r"\FF_{\rm new}=\FF_{\rm orig}-\mathbf{U}\otimes\vw"], 44, {0: C_CONV}).move_to([-3.2, 0.5, 0])
        f1n = note("subtract the mesh advection term", 18, GREY_B).next_to(f1, DOWN, buff=0.3)
        f2 = mt([r"\alpha_{\rm new}=\max_k|\lambda_k-w_n|"], 44, {0: C_MAG}).move_to([3.4, 0.5, 0])
        f2n = note("shift the Rusanov / Lax–Friedrichs speed\nby the normal mesh velocity", 18, GREY_B).next_to(f2, DOWN, buff=0.3)
        self.at(75, Write(header), FadeIn(h), run_time=0.7)
        self.frac(75, 0.15, Write(f1), FadeIn(f1n), run_time=1.1)
        self.frac(75, 0.5, Write(f2), FadeIn(f2n), run_time=1.1)
        # cue 76: fine for pure explicit advection; our solver mixes everything
        ok = VGroup(tick(), note("captures pure explicit advection", 20, GREEN)).arrange(RIGHT, buff=0.2)
        ok.move_to([-3.4, -1.5, 0])
        bad = VGroup(cross(), note("but our solver mixes FV, DG, explicit convection\nand semi-implicit wave solves", 20, RED)
                     ).arrange(RIGHT, buff=0.2).move_to([3.0, -1.5, 0])
        self.at(76, FadeIn(ok), run_time=0.6)
        self.frac(76, 0.45, FadeIn(bad), run_time=0.7)
        # cue 77: four critical reasons
        self.at(77, *[FadeOut(m) for m in [h, f1, f1n, f2, f2n, ok, bad]], run_time=0.4)
        rs = ["asymmetric ALE structure of\nFV vs DG induction fluxes", "time-dependent DG mass matrices\nand basis-function time derivatives",
              "coupling semi-implicit wave solves\nwith evolving geometry", "geometric breakdown of the\nglobal divergence involution"]
        cards = VGroup(*[card(f"{i + 1}\n{t}", RED, 20, 5.6) for i, t in enumerate(rs)])
        cards.arrange_in_grid(rows=2, cols=2, buff=(0.5, 0.45)).move_to([0, 0.1, 0])
        self.play(LaggedStart(*[FadeIn(c_, shift=UP * 0.15) for c_ in cards], lag_ratio=0.2), run_time=1.4)
        self.snap("four")
        self.finish()


# ==========================================================================
# A6_2 -- reason 1: FV versus DG induction fluxes   (cues 78-85)
# ==========================================================================
class A6_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["A6_2"], END["A6_2"]

    def construct(self):
        header = hdr("Reason 1: Asymmetric ALE Structure", kind="subsubsection")
        # cue 78-79: finite-volume convective step: relative velocity
        tag = chip("1   FV convective step", C_CONV, 24, fill=0.08).move_to([-4.6, 1.7, 0])
        fc = tex(r"\FF^{c}_{\rm ALE}(\vq,\vV)=\begin{pmatrix}\rho(\vu-\vV)\\ \vm\otimes(\vu-\vV)\\ E(\vu-\vV)\end{pmatrix}", 38, C_CONV)
        fc.move_to([0, -0.3, 0])
        self.at(78, Write(header), FadeIn(tag), run_time=0.7)
        self.play(Write(fc), run_time=1.3)
        rel = note("every conserved fluid quantity is transported at the relative velocity  u − V\n"
                   "because the convective flux is purely advective", 20, YELLOW).move_to([0, -2.4, 0])
        clamp_width(rel, 12.0)
        self.at(79, FadeIn(rel), run_time=0.7)
        # cue 80: Faraday with a moving test function (Reynolds transport on the DG weak form)
        self.at(80, *[FadeOut(m) for m in [fc, rel]], run_time=0.4)
        tag2 = chip("1   DG induction step", C_B, 20, fill=0.08).move_to([-4.6, 2, 0])
        self.play(Transform(tag, tag2), run_time=0.4)
        rt = mt([r"\frac{d}{dt}\int_{\omega_c(t)}\vB\cdot\vphi_{c,k}\,d\vx&=",
                 r"\int_{\omega_c}\partial_t\vB\cdot\vphi_{c,k}\,d\vx",
                 r"+\int_{\omega_c}\vB\cdot\partial_t\vphi_{c,k}\,d\vx\\ &\quad",
                 r"+\int_{\partial\omega_c}(\vB\cdot\vphi_{c,k})(\vV\cdot\vn)\,dS"], 28,
                {1: C_CONV, 2: GREEN, 3: C_MAG})
        clamp_width(rt, 11.8)
        rt.move_to([0, 0.5, 0])
        rn = note("Reynolds Transport Theorem applied to the DG weak form with a moving test function", 18, GREY_B)
        rn.move_to([0, 1.5, 0])
        self.play(FadeIn(rn), Write(rt), run_time=2.2)
        # cue 81: substitute the induction law, integrate the divergence by parts
        bp = mt([r"\int_{\omega_c}(\Div\FF_B)\cdot\vphi_{c,k}\,d\vx=", r"\int_{\partial\omega_c}(\FF_B\vn)\cdot\vphi_{c,k}\,dS",
                 r"-\int_{\omega_c}\FF_B:\nabla\vphi_{c,k}\,d\vx"], 28, {1: C_MAG, 2: C_B})
        clamp_width(bp, 11.8)
        bp.move_to([0, -1.1, 0])
        bn = note("substitute  ∂t B = −∇·F_B  and integrate by parts:  interior gradient pairing + surface flux", 18, GREY_B)
        bn.move_to([0, -0.4, 0])
        clamp_width(bn, 12.0)
        self.at(81, FadeIn(bn), Write(bp), run_time=1.8)
        # cue 82: combine the surface integrals -> the exact ALE induction boundary flux
        self.at(82, *[FadeOut(m) for m in [rn, bn, bp]], rt.animate.scale(0.8).move_to([0, 1.6, 0]), run_time=0.7)
        ale = mt([r"\FF_B^{\rm ALE}(\vu,\vB,\vV)\,\vn=\FF_B\,\vn-\vB(\vV\cdot\vn)=\big[\vB\otimes(", r"\vu-\vV", r")",
                  r"-\vu\otimes\vB", r"\big]\vn"], 34, {1: GREEN, 3: ORANGE})
        clamp_width(ale, 12.0)
        ale.move_to([0, -0.4, 0])
        aln = note("combining the two surface integrals: the exact ALE induction boundary flux", 18, YELLOW)
        aln.move_to([0, 0.4, 0])
        self.play(FadeIn(aln), Write(ale), run_time=1.8)
        # cue 83: the stretching term keeps the fluid velocity
        box = SurroundingRectangle(ale[3], color=ORANGE, buff=0.1)
        s1 = note("stretching term keeps the fluid velocity u, not u − V:", 19, ORANGE).move_to([-2.9, -1.75, 0])
        s2 = mt([r"\text{uniform state:}\quad \text{net surface integral}\ \to\ -\vB_0(\vV\cdot\vn)"], 26, {0: WHITE})
        clamp_width(s2, 9.5)
        s2.move_to([-0.5, -2.45, 0])
        self.at(83, Create(box), FadeIn(s1), run_time=0.8)
        self.frac(83, 0.45, Write(s2), run_time=1.0)
        # cue 84-85: interior volume integral keeps the Eulerian flux
        self.at(84, *[FadeOut(m) for m in [rt, aln, ale, box, s1, s2]], run_time=0.5)
        vi = mt([r"\int_{\omega_c(t)}\FF_B(\vu,\vB):\nabla\vphi_{c,k}\,d\vx"], 40, {0: C_B}).move_to([-3.2, 0.6, 0])
        vn = note("interior volume integral:\nkeeps the Eulerian induction flux F_B(u, B)\nwithout subtracting the mesh velocity", 19, C_B)
        vn.move_to([-3.2, -0.8, 0])
        self.play(Write(vi), FadeIn(vn), run_time=1.3)
        td = tex(r"\int_{\omega_c}\vB\cdot\partial_t\vphi_{c,k}\,d\vx", 40, GREEN).move_to([3.4, 0.6, 0])
        tn = note("mesh motion inside the element is accounted\nfor instead by the test-function time derivative", 19, GREEN)
        tn.move_to([3.4, -0.8, 0])
        self.at(85, Write(td), FadeIn(tn), run_time=1.3)
        self.snap("fluxes")
        self.finish()


# ==========================================================================
# A6_3 -- reasons 2-4   (cues 86-89)
# ==========================================================================
class A6_3(SyncedScene):
    AUDIO_START, AUDIO_END = START["A6_3"], END["A6_3"]

    @staticmethod
    def _pair(c, Bp):
        A = np.array([0.0, -1.2])
        aL, aR = np.array([-1.9, 0.0]), np.array([1.8, 0.0])
        tL = Polygon(P3(A, c), P3(Bp, c), P3(aL, c), color=C_CONV, stroke_width=3, fill_color=C_CONV, fill_opacity=0.08)
        tR = Polygon(P3(A, c), P3(Bp, c), P3(aR, c), color=C_MAG, stroke_width=3, fill_color=C_MAG, fill_opacity=0.08)
        ed = Line(P3(A, c), P3(Bp, c), color=YELLOW, stroke_width=6)
        BL, BR = np.array([1.0, 0.5]), np.array([1.0, -0.3])
        mL, mR = (A + Bp + aL) / 3, (A + Bp + aR) / 3
        arL = Arrow(P3(mL - 0.45 * BL, c), P3(mL + 0.45 * BL, c), buff=0, color=C_B, stroke_width=4)
        arR = Arrow(P3(mR - 0.45 * BR, c), P3(mR + 0.45 * BR, c), buff=0, color=C_B, stroke_width=4)
        e = Bp - A
        n = np.array([e[1], -e[0]]) / np.linalg.norm(e)
        jump = float((BL - BR) @ n)
        return VGroup(tL, tR, ed, arL, arR), jump

    def construct(self):
        header = hdr("Reasons 2, 3 and 4", kind="subsubsection")
        # cue 86: DG mass matrix evolves from level n to n+1
        t86 = chip("2   time-dependent DG mass matrices", C_B, 24, fill=0.08).move_to([-4.0, 1.7, 0])
        Q0 = np.array([[-1.5, -0.8], [1.0, -0.9], [1.3, 0.8], [-1.2, 1.0]])
        Q1 = np.array([[-1.1, -1.0], [1.5, -0.6], [1.9, 1.1], [-1.4, 0.7]])
        c = (-3.6, -0.6)
        o = DashedVMobject(Polygon(*[P3(p, c) for p in Q0], color=GREY_B, stroke_width=3), num_dashes=40)
        nq = Polygon(*[P3(p, c) for p in Q1], color=GREEN, stroke_width=4, fill_color=GREEN, fill_opacity=0.1)
        tr = note("the cell translates, stretches and rotates\nover a time step", 18, GREY_B).move_to([-3.6, -2.5, 0])
        M = mt([r"\mathbf{M}^{n}", r"\ \longrightarrow\ ", r"\mathbf{M}^{n+1}"], 40, {0: GREY_B, 2: GREEN}).move_to([3.0, 0.9, 0])
        Mn = note("the DG mass matrix evolves continuously", 19, GREEN).move_to([3.0, 0.1, 0])
        self.at(86, Write(header), FadeIn(t86), Create(o), FadeIn(nq), FadeIn(tr), run_time=1.0)
        self.play(Write(M), FadeIn(Mn), run_time=1.0)
        # cue 87: basis time derivative appears as a geometric volume integral
        dphi = mt([r"\int_{\omega_c^{n+1/2}}\vB_h^n\cdot\partial_t\vphi_{c,k}\,d\vx"], 34, {0: GREEN}).move_to([3.0, -1.2, 0])
        clamp_width(dphi, 6.2)
        dn = note("the basis-function time derivative appears explicitly\nas a geometric volume integral in the weak form", 17, GREY_B)
        dn.move_to([3.0, -2.1, 0])
        self.at(87, Write(dphi), FadeIn(dn), run_time=1.2)
        # cue 88: reason 3: wave solves on updated geometry; energy compatibility
        self.at(88, *[FadeOut(m) for m in [t86, o, nq, tr, M, Mn, dphi, dn]], run_time=0.5)
        t88 = chip("3   coupling semi-implicit solves with evolving geometry", C_MAG, 24, fill=0.08).move_to([-2.4, 1.7, 0])
        s1 = card("implicit magnetic\nwave solve", C_B, 22, 3.6)
        s2 = card("implicit acoustic\npressure solve", C_PRES, 22, 3.6)
        geo = card("updated geometry  ω^{n+1}", C_MESH, 22, 4.4)
        row = VGroup(s1, s2).arrange(RIGHT, buff=1.2).move_to([0, 0.4, 0])
        geo.move_to([0, -1.1, 0])
        ar = VGroup(Arrow(geo.get_top() + LEFT * 1.2, s1.get_bottom(), buff=0.1, color=WHITE),
                    Arrow(geo.get_top() + RIGHT * 1.2, s2.get_bottom(), buff=0.1, color=WHITE))
        e1 = chip("advected magnetic energy\n(explicit convective step)", C_CONV, 18, fill=0.06)
        e2 = chip("Poynting work\n(final conservative energy update)", C_MAG, 18, fill=0.06)
        er = VGroup(e1, e2).arrange(RIGHT, buff=1.6).move_to([0, -2.5, 0])
        eqs = tex(r"=", 40, YELLOW).move_to(er.get_center())
        enn = note("exact compatibility", 17, YELLOW).next_to(eqs, UP, buff=0.1)
        self.play(FadeIn(t88), FadeIn(row), FadeIn(geo), *[GrowArrow(a) for a in ar], run_time=1.2)
        self.frac(88, 0.4, FadeIn(er), FadeIn(eqs), FadeIn(enn), run_time=1.0)
        # cue 89: reason 4: normal-trace continuity broken by arbitrary vertex motion
        self.at(89, *[FadeOut(m) for m in [t88, row, geo, ar, er, eqs, enn]], run_time=0.5)
        t89 = chip("4   geometric breakdown of the global divergence involution", RED, 24, fill=0.06).move_to([-1.6, 1.7, 0])
        g0, j0 = self._pair((-3.6, -0.3), np.array([0.0, 1.2]))
        g1, j1 = self._pair((3.6, -0.3), np.array([0.55, 1.2]))
        l0 = VGroup(note("before", 18, GREY_B), tex(rf"[\vB]\cdot\vn={j0:+.3f}", 28, GREEN)).arrange(DOWN, buff=0.1)
        l0.move_to([-3.6, -2.15, 0])
        l1 = VGroup(note("after moving one vertex", 18, GREY_B), tex(rf"[\vB]\cdot\vn={j1:+.3f}", 28, RED)).arrange(DOWN, buff=0.1)
        l1.move_to([3.6, -2.15, 0])
        mid = Arrow([-1.2, -0.3, 0], [1.2, -0.3, 0], buff=0, color=WHITE)
        self.play(FadeIn(t89), FadeIn(g0), FadeIn(l0), run_time=0.9)
        self.frac(89, 0.25, GrowArrow(mid), FadeIn(g1), FadeIn(l1), run_time=1.0)
        law = note("edge lengths and normals change at every interface unless the vertex velocities obey a discrete compatibility law",
                   18, YELLOW).move_to([0, -3.0, 0])
        clamp_width(law, 12.2)
        self.frac(89, 0.6, FadeIn(law), run_time=0.7)
        self.snap("break")
        self.finish()


# ==========================================================================
# A7 -- vertex-centred divergence operator   (cues 90-94)
# ==========================================================================
class A7(SyncedScene):
    AUDIO_START, AUDIO_END = START["A7"], END["A7"]

    def construct(self):
        header = hdr("Discrete Vertex-Centered Divergence", kind="subsection")
        p, nb = star_geometry(1.5)
        c = (-3.5, -0.45)
        k = 0                                      # highlighted cell: (p, nb[0], nb[1])
        tri = lambda j: Polygon(P3(p, c), P3(nb[j], c), P3(nb[(j + 1) % 6], c), stroke_width=2, color=GREY_B)
        star = VGroup(*[tri(j) for j in range(6)])
        pdot = Dot(P3(p, c), radius=0.09, color=YELLOW)
        pl = tex(r"p", 30, YELLOW).move_to(P3(p, c) + np.array([-0.22, -0.22, 0]))
        nbdots = VGroup(*[Dot(P3(q, c), radius=0.05, color=GREY_B) for q in nb])
        # cue 90: a vertex and the cells around it form its star
        t90 = note("interior vertex p and the cells around it:\nthe local star", 19, YELLOW).move_to([3.4, 1.55, 0])
        self.at(90, Write(header), Create(star), FadeIn(pdot), FadeIn(pl), FadeIn(nbdots), FadeIn(t90), run_time=1.4)
        # cue 91: connect edge midpoints with cell centroids -> dual polygon
        dual = VGroup()
        for j in range(6):
            q0, q1 = nb[j], nb[(j + 1) % 6]
            cen = (p + q0 + q1) / 3
            m0, m1 = (p + q0) / 2, (p + q1) / 2
            dual.add(Polygon(P3(m0, c), P3(cen, c), P3(m1, c), P3(p, c), stroke_width=0, fill_color=C_MESH, fill_opacity=0.0))
        ring = VGroup()
        pts = []
        for j in range(6):
            q0, q1 = nb[j], nb[(j + 1) % 6]
            pts += [(p + q0) / 2, (p + q0 + q1) / 3]
        ring = Polygon(*[P3(q, c) for q in pts], color=C_MESH, stroke_width=4, fill_color=C_MESH, fill_opacity=0.12)
        t91 = note("join edge midpoints and cell centroids:\nclosed dual control volume around p", 19, C_MESH).move_to([3.4, 0.5, 0])
        self.at(91, Create(ring), FadeIn(t91), run_time=1.4)
        # cue 92: divergence theorem on piecewise-constant cell-average B
        Bbar = np.array([[1.0, 0.35], [0.9, 0.8], [0.4, 1.0], [-0.1, 0.9], [0.2, 0.5], [0.8, 0.1]])
        cens = [(p + nb[j] + nb[(j + 1) % 6]) / 3 for j in range(6)]
        arrows = VGroup(*[Arrow(P3(cn - 0.22 * b, c), P3(cn + 0.22 * b, c), buff=0, color=C_B, stroke_width=4,
                                tip_length=0.13) for cn, b in zip(cens, Bbar)])
        bl = tex(r"\bB_c", 28, C_B).move_to([2.2, -0.5, 0])
        Dp = mt([r"D_p(\bB,\vX)=", r"-\sum_{c\in\mathcal{C}(p)}", r"\vell_{cp}", r"\cdot\bB_c"], 36, {1: C_MESH, 2: YELLOW, 3: C_B})
        Dp.move_to([3.4, -1.4, 0])
        clamp_width(Dp, 5.8)
        self.at(92, FadeIn(arrows), FadeIn(bl), Write(Dp), run_time=1.6)
        # cue 93: dual edge vector = rotation of half the chord p-,p+
        j = k
        q0, q1 = nb[j], nb[(j + 1) % 6]
        chord = Line(P3(q0, c), P3(q1, c), color=ORANGE, stroke_width=4)
        half = 0.5 * (q1 - q0)
        mid = (q0 + q1) / 2
        ell = perp(half)
        ell_ar = Arrow(P3(mid, c), P3(mid + ell, c), buff=0, color=YELLOW, stroke_width=5, tip_length=0.16)
        ell_l = tex(r"\vell_{cp}", 28, YELLOW).move_to(P3(mid + ell * 1.25, c))
        ch_l = tex(r"\vx_{p^+}-\vx_{p^-}", 24, ORANGE).move_to(P3((q0 + q1) / 2 + np.array([0.9, -0.05]) , c))
        form = mt([r"\vell_{cp}=\tfrac12\,\big(\vx_{p^+}-\vx_{p^-}\big)^{\perp}"], 34, {0: YELLOW})
        clamp_width(form, 5.8)
        form.move_to([3.4, -2.4, 0])
        self.at(93, Create(chord), GrowArrow(ell_ar), FadeIn(ell_l), FadeIn(form), run_time=1.5)
        self.frac(93, 0.55, FadeOut(Dp), FadeOut(t91), FadeOut(t90), FadeOut(bl), run_time=0.5)
        # cue 94: perpendicular operator = 90-degree CCW rotation
        pp = mt([r"(a,b)^{\perp}=(-b,\,a)"], 38, {0: GREEN}).move_to([3.4, 0.9, 0])
        pn = note("perpendicular operator: 90° counter-clockwise rotation", 19, GREEN).move_to([3.4, 0.1, 0])
        self.at(94, FadeIn(pn), Write(pp), run_time=1.0)
        self.snap("star")
        self.finish()


# ==========================================================================
# A7_1 -- exact affine structure: the mathematical key   (cues 95-97)
# ==========================================================================
class A7_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["A7_1"], END["A7_1"]

    def construct(self):
        header = hdr("The Mathematical Key", kind="subsection")
        # real numbers: one star, random velocities, verify D_p(X+dt V) = D_p(X) - (L V)_p
        rng = np.random.default_rng(11)
        p, nb = star_geometry(1.0)
        X = np.vstack([p, nb])
        tris = np.array([[0, 1 + j, 1 + (j + 1) % 6] for j in range(6)])
        Bbar = rng.uniform(-1, 1, (6, 2))
        V = rng.uniform(-0.6, 0.6, (7, 2))
        dt = 0.37
        Dnow = vertex_divergence(X, tris, Bbar)[0]
        Dnew = vertex_divergence(X + dt * V, tris, Bbar)[0]
        LV = 0.0
        for j, t in enumerate(tris):
            g = np.array([Bbar[j][1], -Bbar[j][0]])      # (a,b)^perp . B = a*(-B_y)... checked below
            pm, pp_ = t[1], t[2]
            LV += 0.5 * dt * (perp(V[pp_] - V[pm]) @ Bbar[j])
        affine = Dnow - LV
        err = abs(Dnew - affine)
        assert err < 1e-12
        # cue 95: coordinates evolve linearly in t -> geometric vector exact function of V
        lin = mt([r"\vx_p(t)=\vx_p^n+(t-t^n)\vV_p", r"\ \Longrightarrow\ ", r"\vell_{cp}(\vX^n+\Dt\,\vV)\ \text{affine in}\ \vV"],
                 32, {0: C_MESH, 2: YELLOW})
        clamp_width(lin, 12.2)
        lin.move_to([0, 1.5, 0])
        aff = mt([r"\vell_{cp}(\vX^n+\Dt\vV)=", r"\vell_{cp}(\vX^n)", r"+\tfrac{\Dt}{2}\big(\vV_{p^+}-\vV_{p^-}\big)^{\perp}"],
                 36, {1: GREY_B, 2: C_MAG})
        clamp_width(aff, 12.2)
        aff.move_to([0, 0.3, 0])
        self.at(95, Write(header), Write(lin), run_time=1.3)
        self.frac(95, 0.45, Write(aff), run_time=1.3)
        # cue 96: this is the key
        key = chip("exact affine structure  =  the mathematical key to the whole algorithm", C_KEY, 24, fill=0.1)
        key.move_to([0, -0.9, 0])
        clamp_width(key, 12.0)
        self.at(96, FadeIn(key, shift=UP * 0.15), run_time=0.8)
        # cue 97: fixed cell averages -> strictly linear constraint, no linearisation error
        con = mt([r"D_p(\bB,\vX^n+\Dt\,\vV)=0", r"\ \Longleftrightarrow\ ", r"\LL(\bB)\,\vV=\mathbf{r}(\bB)"], 38,
                 {0: C_B, 2: YELLOW})
        clamp_width(con, 12.0)
        con.move_to([0, -1.8, 0])
        num = note(f"computed on a test star:   D_p(X^n+Δt V) = {Dnew:+.10f}     D_p(X^n) − (L V)_p = {affine:+.10f}     difference {fmt_e(err)}",
                   16, GREEN)
        clamp_width(num, 12.2)
        num.move_to([0, -2.75, 0])
        nl = note("strictly linear in the interior vertex velocities: no linearisation error whatsoever", 20, GREEN)
        nl.move_to([0, -3.2 + 0.0, 0])
        nl.shift(DOWN * 0.0)
        self.at(97, Write(con), run_time=1.3)
        self.frac(97, 0.5, FadeIn(num), run_time=0.7)
        self.frac(97, 0.75, FadeIn(nl), run_time=0.6)
        self.snap("key")
        self.finish()


# ==========================================================================
# A8 -- target mesh velocity and relative CFL   (cues 98-102)
# ==========================================================================
class A8(SyncedScene):
    AUDIO_START, AUDIO_END = START["A8"], END["A8"]

    def construct(self):
        header = hdr("Putting It Together", kind="section")
        # cue 98: one full ALE step
        steps = ["target mesh velocity", "Picard loop: geometry ⇄ B", "acoustic stage", "Richardson (synchronised)"]
        cols = [C_MESH, C_B, C_PRES, YELLOW]
        ch = VGroup(*[card(f"{i + 1}\n{s}", c_, 20, 2.9) for i, (s, c_) in enumerate(zip(steps, cols))])
        ch.arrange(RIGHT, buff=0.35).move_to([0, 1.1, 0])
        clamp_width(ch, 12.2)
        arr = VGroup(*[Arrow(ch[i].get_right(), ch[i + 1].get_left(), buff=0.03, color=WHITE, stroke_width=2,
                             tip_length=0.12) for i in range(3)])
        t98 = note("a complete, self-consistent semi-implicit ALE step across one full time step", 21, YELLOW)
        t98.move_to([0, 2.0, 0])
        self.at(98, Write(header), FadeIn(t98), LaggedStart(*[FadeIn(x_, shift=UP * 0.1) for x_ in ch], lag_ratio=0.2),
                FadeIn(arr), run_time=1.8)
        # cue 99-100: target velocity: interpolate fluid velocity to vertices, smooth, project boundary
        self.at(99, *[FadeOut(m) for m in [ch, arr, t98]], run_time=0.5)
        P, tris, edges, interior = make_mesh(5, 4, 5.0, 3.4, jit=0.12, seed=4)
        cc = (-3.0, -0.75)
        rng = np.random.default_rng(2)
        cen = P[tris].mean(axis=1)
        uc = np.array([[-p_[1], p_[0]] for p_ in cen]) * 0.45 + rng.normal(0, 0.12, (len(cen), 2))
        ar = tri_areas(P, tris)
        Vv = np.zeros_like(P); wsum = np.zeros(len(P))
        for t, u_, a_ in zip(tris, uc, ar):
            for i in t:
                Vv[i] += a_ * u_; wsum[i] += a_
        Vv /= wsum[:, None]
        Vv0 = Vv * interior[:, None]
        Vs = Vv0.copy()
        nbrs = [[] for _ in P]
        for a_, b_ in edges:
            nbrs[a_].append(b_); nbrs[b_].append(a_)
        for _ in range(8):
            Vn = Vs.copy()
            for i in range(len(P)):
                if interior[i]:
                    Vn[i] = np.mean([Vs[j] for j in nbrs[i]], axis=0)
            Vs = Vn
        mesh = mesh_lines(P, edges, cc, 1.0, GREY_B, 2)
        cellar = VGroup(*[Arrow(P3(cn, cc), P3(cn + 0.8 * u_, cc), buff=0, color=C_CONV, stroke_width=3, tip_length=0.1)
                          for cn, u_ in zip(cen, uc)])
        t99 = note("smooth target interior mesh velocity that tracks\nthe bulk fluid motion without tangling", 19, YELLOW)
        t99.move_to([3.2, 1.5, 0])
        self.play(FadeIn(mesh), FadeIn(cellar), FadeIn(t99), run_time=0.9)
        vert = lambda V_, col: VGroup(*[Arrow(P3(P[i], cc), P3(P[i] + 0.8 * V_[i], cc), buff=0, color=col, stroke_width=3,
                                              tip_length=0.1) for i in range(len(P)) if interior[i] and np.linalg.norm(V_[i]) > 1e-6])
        v0 = vert(Vv0, C_MESH)
        s1 = note("1  area-weighted cell velocities → vertices", 18, C_CONV).move_to([3.2, 0.5, 0])
        self.at(100, FadeIn(v0), FadeIn(s1), run_time=0.9)
        v1 = vert(Vs, GREEN)
        s2 = note("2  several Laplace / Winslow-type smoothing sweeps", 18, GREEN).move_to([3.2, -0.2, 0])
        self.frac(100, 0.35, FadeOut(cellar), Transform(v0, v1), FadeIn(s2), run_time=1.6)
        bd = VGroup(*[Dot(P3(P[i], cc), radius=0.06, color=RED) for i in range(len(P)) if not interior[i]])
        s3 = note("3  boundary vertices held on the domain boundary:\n    the computational domain stays invariant", 18, RED)
        s3.move_to([3.2, -1.1, 0])
        self.frac(100, 0.7, FadeIn(bd), FadeIn(s3), run_time=0.8)
        # cue 101: time step governed by relative convective speed and inscribed radius
        self.at(101, *[FadeOut(m) for m in [mesh, v0, bd, t99, s1, s2, s3]], run_time=0.5)
        cfl = mt([r"\Dt\ \le\ C\,\min_c\ \frac{\varrho_c}{|\vu_c-\vV_c|}"], 50, {0: YELLOW}).move_to([0, 0.9, 0])
        cl = note("ϱ_c: local inscribed cell radius    |u − V|: relative convective speed", 21, GREY_B).move_to([0, -0.2, 0])
        nn = VGroup(VGroup(tex(r"c_s", 28, RED), cross()).arrange(RIGHT, buff=0.15),
                    VGroup(tex(r"c_A", 28, RED), cross()).arrange(RIGHT, buff=0.15)).arrange(RIGHT, buff=0.8)
        nn.move_to([0, -1.2, 0])
        nt = note("acoustic and Alfvén waves are implicit: no sound-speed or Alfvén-speed limit", 20, GREEN).move_to([0, -2.0, 0])
        self.play(Write(cfl), FadeIn(cl), run_time=1.3)
        self.frac(101, 0.55, FadeIn(nn), FadeIn(nt), run_time=0.8)
        # cue 102: nearly Lagrangian -> larger time step (schematic)
        self.at(102, FadeOut(nn), FadeOut(cl), cfl.animate.move_to([0, 1.6, 0]).scale(0.8), nt.animate.move_to([0, -3.0, 0]),
                run_time=0.6)
        bars = VGroup(Rectangle(width=1.0, height=0.9, color=C_CONV, fill_color=C_CONV, fill_opacity=0.35),
                      Rectangle(width=1.0, height=2.1, color=C_MESH, fill_color=C_MESH, fill_opacity=0.35))
        bars.arrange(RIGHT, buff=1.8, aligned_edge=DOWN).move_to([0, -0.7, 0])
        bl = VGroup(note("Eulerian semi-implicit\n(V = 0)", 17, C_CONV).next_to(bars[0], DOWN, buff=0.15),
                    note("nearly Lagrangian\n(V ≈ u)", 17, C_MESH).next_to(bars[1], DOWN, buff=0.15))
        bt = note("allowed Δt   (schematic, not measured)", 17, GREY_B).move_to([0, 0.6, 0])
        self.play(FadeIn(bars), FadeIn(bl), FadeIn(bt), run_time=0.9)
        self.snap("target")
        self.finish()


# ==========================================================================
# A8_1 -- local coordinates and the five-mode basis   (cues 103-106)
# ==========================================================================
class A8_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["A8_1"], END["A8_1"]

    def construct(self):
        header = hdr("Moving-Cell Local Basis", kind="subsection")
        c = (-3.8, -0.1)
        Q = np.array([[-1.5, -1.0], [1.5, -0.8], [1.2, 1.1], [-1.2, 0.8]])
        cell = Polygon(*[P3(q, c) for q in Q], color=C_CONV, stroke_width=4, fill_color=C_CONV, fill_opacity=0.08)
        bc = Q.mean(axis=0)
        bar = Dot(P3(bc, c), radius=0.08, color=YELLOW)
        hx = Q[:, 0].max() - Q[:, 0].min()
        hy = Q[:, 1].max() - Q[:, 1].min()
        # cue 103: barycentre and characteristic length scales -> local coordinates
        dx = DoubleArrow(P3([Q[:, 0].min(), Q[:, 1].min() - 0.3], c), P3([Q[:, 0].max(), Q[:, 1].min() - 0.3], c), buff=0,
                         color=GREY_B, stroke_width=2, tip_length=0.12)
        dy = DoubleArrow(P3([Q[:, 0].max() + 0.35, Q[:, 1].min()], c), P3([Q[:, 0].max() + 0.35, Q[:, 1].max()], c), buff=0,
                         color=GREY_B, stroke_width=2, tip_length=0.12)
        dxl = tex(r"h_x", 26, GREY_B).move_to(P3([bc[0], Q[:, 1].min() - 0.62], c))
        dyl = tex(r"h_y", 26, GREY_B).move_to(P3([Q[:, 0].max() + 0.75, bc[1]], c))
        bcl = tex(r"\vx_c", 28, YELLOW).move_to(P3(bc + np.array([0.3, 0.25]), c))
        xi = mt([r"\xi=\frac{x-x_c}{h_x}", r",\qquad", r"\eta=\frac{y-y_c}{h_y}"], 40, {0: C_MESH, 2: C_MESH})
        xi.move_to([3.3, 0.7, 0])
        clamp_width(xi, 6.2)
        xn = note("shifted, dimensionless local coordinates\n(zero mean over the cell)", 19, GREY_B).move_to([3.3, -0.4, 0])
        self.at(103, Write(header), Create(cell), FadeIn(bar), FadeIn(bcl), FadeIn(dx), FadeIn(dy), FadeIn(dxl), FadeIn(dyl),
                run_time=1.3)
        self.frac(103, 0.4, Write(xi), FadeIn(xn), run_time=1.2)
        # cue 104: five-term expansion
        self.at(104, FadeOut(xn), xi.animate.move_to([3.3, 1.9, 0]).scale(0.75), run_time=0.5)
        ex = mt([r"\vB_h(\vx,t)=\sum_{k=1}^{5}a_k(t)\,\vphi_{c,k}(\xi,\eta)"], 38, {0: C_B})
        clamp_width(ex, 6.3)
        ex.move_to([3.3, 0.7, 0])
        exn = note("locally divergence-free polynomial basis", 19, C_B).move_to([3.3, -0.1, 0])
        self.play(Write(ex), FadeIn(exn), run_time=1.3)
        # cue 105: zero divergence pointwise
        fns = [lambda x, y: (1.0, 0.0), lambda x, y: (0.0, 1.0), lambda x, y: (y, 0.0),
               lambda x, y: (0.0, x), lambda x, y: (x, -y)]
        self.at(105, FadeOut(exn), run_time=0.4)
        ph = VGroup(*[field_panel(f, np.array([3.3 + 1.2 * (i - 2), -1.3, 0]), size=1.0, n=3, color=C_B, scale=0.28)
                      for i, f in enumerate(fns)])
        ph.shift(LEFT * 0.0)
        phl = VGroup(*[tex(rf"\vphi_{{{i + 1}}}", 22, C_B).move_to([3.3 + 1.2 * (i - 2), -2.0, 0]) for i in range(5)])
        dvz = tex(r"\nabla\cdot\vphi_{c,k}=0\quad\text{pointwise}", 30, GREEN).move_to([3.3, -2.7, 0])
        self.play(LaggedStart(*[FadeIn(x_) for x_ in ph], lag_ratio=0.15), FadeIn(phl), run_time=1.0)
        self.frac(105, 0.55, Write(dvz), run_time=0.9)
        # cue 106: cell average stored in the first two coefficients
        self.at(106, FadeOut(dvz), run_time=0.3)
        av = mt([r"\bB_c=\frac{1}{|\omega_c|}\int_{\omega_c}\vB_h\,d\vx=", r"\binom{a_1}{a_2}"], 34, {1: YELLOW})
        clamp_width(av, 6.3)
        av.move_to([3.3, -2.7, 0])
        hl = SurroundingRectangle(VGroup(ph[0], ph[1]), color=YELLOW, buff=0.08)
        self.play(Write(av), Create(hl), run_time=1.2)
        self.snap("local")
        self.finish()


# ==========================================================================
# A8_2 -- time derivatives of the basis functions   (cues 107-112)
# ==========================================================================
class A8_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["A8_2"], END["A8_2"]

    def construct(self):
        header = hdr("Time Derivatives of the Basis", kind="subsection")
        # cue 107: why we need them -> geometric volume integral
        w = mt([r"\int_{\omega_c}\vB_h\cdot\partial_t\vphi_{c,k}\,d\vx"], 44, {0: GREEN}).move_to([0, 1.4, 0])
        wn = note("needed for the ALE-DG weak form:\nEulerian time derivative of each basis function by the chain rule", 21, GREY_B)
        wn.move_to([0, 0.0, 0])
        self.at(107, Write(header), Write(w), FadeIn(wn), run_time=1.5)
        # cue 108: differentiating local coordinates at fixed x
        dxi = mt([r"\partial_t\xi=-\frac{\dot{x}_c+\xi\,\dot{h}_x}{h_x}", r",\qquad",
                  r"\partial_t\eta=-\frac{\dot{y}_c+\eta\,\dot{h}_y}{h_y}"], 36, {0: C_MESH, 2: C_MESH})
        clamp_width(dxi, 12.0)
        dxi.move_to([0, -1.5, 0])
        self.at(108, FadeOut(w), wn.animate.move_to([0, 1.6, 0]), Write(dxi), run_time=1.5)
        # cue 109: phi_5 independent of the scaling length
        p5 = mt([r"\vphi_5\propto\binom{\xi}{-\eta}", r"\ \Longrightarrow\ ", r"\vphi_5=\binom{x-x_c}{-(y-y_c)}"], 36,
                {0: C_B, 2: YELLOW})
        clamp_width(p5, 12.0)
        p5.move_to([0, 0.3, 0])
        p5n = note("fifth basis function, once rescaled, no longer depends on the scaling lengths h_x, h_y", 19, YELLOW)
        clamp_width(p5n, 12.0)
        p5n.move_to([0, -0.5, 0])
        self.at(109, Write(p5), FadeIn(p5n), run_time=1.5)
        # cue 110: all five derivatives compact
        self.at(110, *[FadeOut(m) for m in [wn, dxi, p5, p5n]], run_time=0.5)
        rows = [r"\partial_t\vphi_{1}=\partial_t\vphi_{2}=\mathbf{0}",
                r"\partial_t\vphi_{3}=\binom{\partial_t\eta}{0}",
                r"\partial_t\vphi_{4}=\binom{0}{\partial_t\xi}",
                r"\partial_t\vphi_{5}=\binom{-\dot{x}_c}{\ \dot{y}_c}"]
        cols = [GREEN, C_B, C_B, YELLOW]
        grp = VGroup(*[tex(s, 32, c_) for s, c_ in zip(rows, cols)]).arrange_in_grid(rows=2, cols=2, buff=(1.0, 0.5), col_alignments="ll")
        grp.move_to([0, 0.45, 0])
        gn = note("compact closed forms for all five", 20, GREY_B).move_to([0, 2.05, 0])
        self.play(FadeIn(gn), LaggedStart(*[Write(g) for g in grp], lag_ratio=0.35), run_time=2.0)
        # cue 111-112: the two constant modes vanish -> flux form for cell averages -> GCL
        self.at(111, Indicate(grp[0], color=GREEN),
                run_time=0.8)
        fl = mt([r"\frac{d}{dt}\big(|\omega_c|\,\bB_c\big)=-\sum_{f}\int_f\FF_B^{\rm ALE}\vn\,dS"], 36, {0: C_MESH})
        clamp_width(fl, 11.0)
        fl.move_to([0, -2.1, 0])
        fn_ = note("cell-average equations reduce purely to flux-conservation form", 19, GREEN).move_to([0, -1.55, 0])
        self.frac(111, 0.3, FadeIn(fn_), Write(fl), run_time=1.3)
        gcl = chip("exact GCL preservation of uniform magnetic fields", C_KEY, 22, fill=0.1).move_to([0, -3.08, 0])
        self.at(112, FadeIn(gcl, shift=UP * 0.15), run_time=0.7)
        self.snap("dphi")
        self.finish()


# ==========================================================================
# A9 -- the Picard loop   (cues 113-116)
# ==========================================================================
PICARD = ["1  trial geometry  X⁽ᵐ⁾", "2  explicit ALE convection (FV)", "3  implicit magnetic wave (DG)",
          "4  constrained vertex velocity", "5  convergence test"]


class A9(SyncedScene):
    AUDIO_START, AUDIO_END = START["A9"], END["A9"]

    def construct(self):
        header = hdr("Outer Picard Iteration", kind="subsection")
        # cue 113: two-way coupling
        g = card("magnetic field  B^{n+1}\ndepends on the deformed mesh", C_B, 22, 4.6)
        v = card("constrained vertex velocity  V\ndepends on the updated B", C_MESH, 22, 4.6)
        g.move_to([-3.3, 1.0, 0]); v.move_to([3.3, 1.0, 0])
        a1 = CurvedArrow(g.get_right() + UP * 0.2, v.get_left() + UP * 0.2, angle=-0.6, color=WHITE)
        a2 = CurvedArrow(v.get_left() + DOWN * 0.2, g.get_right() + DOWN * 0.2, angle=-0.6, color=WHITE)
        pic = chip("two-way coupling  →  outer Picard fixed-point iteration", C_KEY, 24, fill=0.1).move_to([0, -1.3, 0])
        self.at(113, Write(header), FadeIn(g), FadeIn(v), Create(a1), Create(a2), run_time=1.3)
        self.frac(113, 0.45, FadeIn(pic), run_time=0.7)
        # cue 114: initialise with the target velocity; five steps per iteration
        self.at(114, *[FadeOut(m) for m in [g, v, a1, a2, pic]], run_time=0.5)
        r = rail(PICARD, x=-3.4, y=-0.15, w=5.8, size=20, gap=0.15)
        init = tex(r"\vV^{(0)}=\vV_{\rm target}", 36, C_MESH).move_to([3.5, 1.4, 0])
        loop = CurvedArrow(r.get_right() + DOWN * 1.3 + RIGHT * 0.1, r.get_right() + UP * 1.3 + RIGHT * 0.1, angle=PI * 0.5,
                           color=YELLOW, stroke_width=3)
        lt = note("repeat\nuntil converged", 18, YELLOW).move_to([3.5, -0.2, 0])
        it = note("five tightly integrated steps per iteration", 19, GREY_B).move_to([3.5, 0.5, 0])
        self.play(FadeIn(r), FadeIn(init), FadeIn(it), run_time=0.9)
        self.play(Create(loop), FadeIn(lt), run_time=0.7)
        # cue 115: trial positions
        self.at(115, *rail_set(r, 0), run_time=0.5)
        tp = mt([r"\vX^{(m)}=\vX^n+\Dt\,\vV^{(m)}"], 40, {0: C_MESH}).move_to([3.5, -1.5, 0])
        clamp_width(tp, 5.0)
        self.play(FadeOut(init), FadeOut(it), Write(tp), run_time=1.0)
        # cue 116: positivity checks and geometry recomputation
        chk = VGroup(*[VGroup(tick(), note(s, 17, GREY_B)).arrange(RIGHT, buff=0.15) for s in
                       ["all element volumes > 0", "all corner Jacobians > 0"]]).arrange(DOWN, aligned_edge=LEFT, buff=0.1)
        rec = note("recompute:  cell volumes, barycentres, midpoint faces,\nlengths, normals, trial-face normals, moving basis functions",
                   17, C_MESH)
        blk = VGroup(chk, rec).arrange(DOWN, aligned_edge=LEFT, buff=0.2).move_to([3.5, 1.4, 0])
        clamp_width(blk, 5.2)
        self.at(116, FadeOut(lt), FadeIn(blk), run_time=0.9)
        self.snap("picard")
        self.finish()


# ==========================================================================
# A9_1 -- step 2: explicit ALE convection   (cues 117-119)
# ==========================================================================
class A9_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["A9_1"], END["A9_1"]

    def construct(self):
        header = hdr("Picard Step 2: Explicit ALE Convection", kind="subsection")
        r = rail(PICARD, x=-4.9, y=-0.15, w=3.7, size=16, gap=0.12)
        # cue 117
        fc = tex(r"\FF^{c}_{\rm ALE}(\vq,\vV)=\begin{pmatrix}\rho\,(\vu-\vV)\\ \vm\otimes(\vu-\vV)\\ E\,(\vu-\vV)\end{pmatrix}", 34, C_CONV)
        fc.move_to([1.7, 1.2, 0])
        clamp_width(fc, 7.6)
        fn_ = note("explicit update of ρ, m and the advection of E on the trial mesh;\nthermal-pressure work and magnetic work are omitted here", 18, GREY_B)
        fn_.move_to([1.7, -0.2, 0])
        self.at(117, Write(header), FadeIn(r), run_time=0.6)
        self.play(*rail_set(r, 1), Write(fc), FadeIn(fn_), run_time=1.5)
        # cue 118: MUSCL-Hancock + Rusanov shifted by the midpoint normal mesh velocity
        sm = mt([r"s^{\max}_{f}=\max_k\big|\lambda_k^{c}-\vV_f^{n+1/2}\cdot\vn_{cf}^{n+1/2}\big|"], 32, {0: C_MAG})
        clamp_width(sm, 7.6)
        sm.move_to([1.7, -1.3, 0])
        mh = chip("second-order MUSCL–Hancock slope reconstruction", C_CONV, 20, fill=0.08).move_to([1.7, -2.2, 0])
        clamp_width(mh, 7.6)
        self.at(118, Write(sm), FadeIn(mh), run_time=1.3)
        # cue 119: conservative update, lock rho, pressure-predicted momentum
        self.at(119, *[FadeOut(m) for m in [fc, fn_, sm, mh]], run_time=0.5)
        up = mt([r"|\omega_c^{(m)}|\,\vq_c^{*}=|\omega_c^{n}|\,\vq_c^{n}-\Dt\sum_{f}|f|\,\widehat{\FF}^{c}_{\rm ALE}\cdot\vn_{cf}"], 30, {0: C_CONV})
        clamp_width(up, 7.8)
        up.move_to([1.8, 1.3, 0])
        lk = mt([r"\rho^{(m)}\ \text{locked in}", r"\ \Longrightarrow\ ", r"\widetilde{\vm}^{*}=\vm^*-\Dt\,\nabla p^n"], 32,
                {0: YELLOW, 2: C_PRES})
        clamp_width(lk, 7.8)
        lk.move_to([1.8, -0.2, 0])
        ln = note("pressure-predicted momentum enters the induction step", 19, C_PRES).move_to([1.8, -1.1, 0])
        self.play(Write(up), run_time=1.2)
        self.frac(119, 0.5, Write(lk), FadeIn(ln), run_time=1.1)
        self.snap("conv")
        self.finish()


# ==========================================================================
# A9_2 -- step 3: implicit magnetic wave (DG)   (cues 120-123)
# ==========================================================================
class A9_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["A9_2"], END["A9_2"]

    def construct(self):
        header = hdr("Picard Step 3: Implicit Magnetic Wave", kind="subsection")
        r = rail(PICARD, x=-4.9, y=-0.15, w=3.7, size=16, gap=0.12)
        # cue 120: implicit magnetic momentum / velocity via Lorentz operator
        m1 = tex(r"\vm^{**}=\widetilde{\vm}^{*}-\Dt\,\Div\mathbb{T}_B", 34, C_MAG).move_to([1.8, 1.4, 0])
        m2 = tex(r"\vu^{**}=\vm^{**}/\rho^{(m)}\ =:\ \vg_B\big(\vB^{n+1}\big)", 34, C_B).move_to([1.8, 0.3, 0])
        for q_ in (m1, m2):
            clamp_width(q_, 7.8)
        mn = note("linearised discrete Lorentz-force operator on each trial cell", 18, GREY_B).move_to([1.8, -0.7, 0])
        self.at(120, Write(header), FadeIn(r), *[], run_time=0.6)
        self.play(*rail_set(r, 2), Write(m1), run_time=1.2)
        self.frac(120, 0.5, Write(m2), FadeIn(mn), run_time=1.0)
        # cue 121: moving-cell DG weak form: five linear equations per cell
        self.at(121, *[FadeOut(x_) for x_ in [m1, m2, mn]], run_time=0.4)
        wf = mt([r"\frac{|\omega_c^{n+1}|}{\Dt}", r"\,a_k^{n+1}", r"+\int_{\partial\omega_c}\widehat{\FF}_B\cdot\vphi_{c,k}\,dS",
                 r"-\int_{\omega_c}\FF_B:\nabla\vphi_{c,k}\,d\vx=", r"\ \text{(known)}"], 28, {1: C_B, 2: C_MAG, 3: C_CONV})
        clamp_width(wf, 7.8)
        wf.move_to([1.8, 1.0, 0])
        wn = chip("k = 1,…,5:   five linear algebraic equations per cell", C_B, 20, fill=0.08).move_to([1.8, -0.3, 0])
        clamp_width(wn, 7.8)
        self.play(Write(wf), FadeIn(wn), run_time=1.6)
        # cue 122: numerical flux = centred ALE flux + implicit Rusanov-type dissipation
        self.at(122, FadeOut(wf), FadeOut(wn), run_time=0.4)
        nf = mt([r"\widehat{\FF}_B=", r"\tfrac12\big(\FF_B^{\rm ALE,-}+\FF_B^{\rm ALE,+}\big)\vn", r"-\tfrac12\,s^{\rm mag}\,\big(\vB^{+}-\vB^{-}\big)"],
                30, {1: C_MAG, 2: C_B})
        clamp_width(nf, 7.8)
        nf.move_to([1.8, 1.1, 0])
        nn = VGroup(note("centred average of the exact ALE induction flux", 17, C_MAG),
                    note("Rusanov dissipation, acting implicitly on the jump of the", 17, C_B),
                    note("unknown field, weighted by the blended speed s_mag", 17, C_B)).arrange(DOWN, aligned_edge=LEFT, buff=0.08)
        nn.move_to([1.8, -0.3, 0])
        self.play(Write(nf), FadeIn(nn), run_time=1.5)
        # cue 123: s_mag blend; sparse global linear system; update averages from first two modes
        sm = mt([r"s^{\rm mag}=\theta\,s_{\rm fast}+(1-\theta)\,s_{\rm low}"], 28, {0: YELLOW})
        clamp_width(sm, 7.8)
        sm.move_to([1.8, -1.4, 0])
        sn = note("s_fast: local fast magnetosonic speed;  blending θ trades low dissipation against shock capturing", 16, GREY_B)
        clamp_width(sn, 7.8)
        sn.move_to([1.8, -1.95, 0])
        self.at(123, FadeIn(sm), FadeIn(sn), run_time=0.8)
        # sparse pattern: cell-neighbour graph from a small mesh
        P, tris, edges, interior = make_mesh(3, 2, 2.0, 1.4, jit=0.0, seed=1)
        n = len(tris)
        adj = np.eye(n, dtype=bool)
        sh = {}
        for k, t in enumerate(tris):
            for i in range(3):
                e = tuple(sorted((t[i], t[(i + 1) % 3])))
                sh.setdefault(e, []).append(k)
        for e, ks in sh.items():
            if len(ks) == 2:
                adj[ks[0], ks[1]] = adj[ks[1], ks[0]] = True
        cs = 0.1
        pat = VGroup()
        for i in range(n):
            for j in range(n):
                if adj[i, j]:
                    pat.add(Square(side_length=cs * 0.9, fill_color=C_B, fill_opacity=0.85, stroke_width=0)
                            .move_to([-5.9 + (j - n / 2) * cs, -2.9 - (i - n / 2) * cs, 0]))
        frame = Square(side_length=n * cs, color=GREY_B, stroke_width=2).move_to([-5.9, -2.9, 0])
        pl = note("sparse global system\nfor the modal vector", 14, GREY_B).move_to([-3.9, -2.9, 0])
        pl.shift(UP * 0.0)
        self.frac(123, 0.35, FadeIn(frame), FadeIn(pat), FadeIn(pl), run_time=0.8)
        sol = chip("GMRES / BiCGSTAB  →  a_1, a_2 give the updated cell averages", C_KEY, 18, fill=0.08).move_to([1.8, -2.9, 0])
        clamp_width(sol, 7.8)
        self.frac(123, 0.7, FadeIn(sol), run_time=0.7)
        self.snap("dg")
        self.finish()


# ==========================================================================
# A9_3 -- Picard step 4: constrained vertex velocity (KKT / Schur)   (cues 124-129)
# ==========================================================================
def _toy_draw(d, c, tag_cols=(GREY_B, YELLOW), scale=1.0):
    """Mesh + target / projected velocity arrows + residual dots, all from toy_projection()."""
    P, edges, ids = d["P"], d["edges"], d["ids"]
    mesh = mesh_lines(P, edges, c, 1.0, GREY_B, 1.5, 0.8)
    tgt = VGroup(*[Arrow(P3(P[i], c), P3(P[i] + scale * d["Vt"][i], c), buff=0, color=tag_cols[0], stroke_width=3,
                         tip_length=0.09) for i in ids])
    prj = VGroup(*[Arrow(P3(P[i], c), P3(P[i] + scale * d["Vp"][i], c), buff=0, color=tag_cols[1], stroke_width=3,
                         tip_length=0.09) for i in ids])
    rm = max(np.abs(d["res_t"]).max(), 1e-12)
    before = VGroup(*[Circle(radius=0.03 + 0.12 * abs(r_) / rm, color=RED, stroke_width=2).move_to(P3(P[i], c))
                      for i, r_ in zip(ids, d["res_t"])])
    after = VGroup(*[Dot(P3(P[i], c), radius=0.03, color=GREEN) for i in ids])
    return mesh, tgt, prj, before, after


class A9_3(SyncedScene):
    AUDIO_START, AUDIO_END = START["A9_3"], END["A9_3"]

    def construct(self):
        header = hdr("Picard Step 4: Constrained Vertex Velocity", kind="subsection")
        d = toy_projection()
        c = (3.7, -0.5)
        mesh, tgt, prj, before, after = _toy_draw(d, c)
        tag = note("toy illustration: real projection on a 6×5 mesh", 16, GREY_B).move_to([3.7, 1.7, 0])
        lx = -3.4
        # cue 124: closest velocity to the target that keeps div exactly zero
        t124 = note("find the interior vertex velocity closest to the smooth target\nwhile enforcing discrete solenoidality at every interior vertex",
                    18, YELLOW).move_to([lx, 1.55, 0])
        clamp_width(t124, 6.4)
        self.at(124, Write(header), FadeIn(t124), FadeIn(mesh), FadeIn(tgt), FadeIn(tag), run_time=1.2)
        self.frac(124, 0.55, FadeIn(before), run_time=0.7)
        # cue 125: quadratic energy functional
        self.at(125, FadeOut(t124), run_time=0.3)
        e1 = mt([r"\min_{\vV}\ \tfrac12\,(\vV-\vV_{\rm t})^{\!\top}\,\WW\,(\vV-\vV_{\rm t})"], 32, {0: C_MESH})
        clamp_width(e1, 6.4)
        e1.move_to([lx, 1.6, 0])
        self.play(Write(e1), run_time=1.1)
        # cue 126: W SPD; subject to exact linear constraint at each interior vertex
        e2 = mt([r"\text{s.t.}\quad D_p\big(\bB,\vX^n+\Dt\,\vV\big)=0\quad\forall p\in\text{interior}"], 26, {0: C_B})
        clamp_width(e2, 6.4)
        e2.move_to([lx, 0.8, 0])
        wn = note("W: symmetric positive-definite vertex weighting matrix", 16, GREY_B).move_to([lx, 0.15, 0])
        self.at(126, Write(e2), FadeIn(wn), run_time=1.2)
        # cue 127: matrix form, boundary velocities moved to the right-hand side
        e3 = mt([r"\LL\,\vV_{\rm int}=\mathbf{r}-\LL_{\partial}\vV_{\partial}"], 32, {0: YELLOW})
        clamp_width(e3, 6.4)
        e3.move_to([lx, -0.6, 0])
        e3n = note("known boundary vertex velocities moved to the right-hand side", 16, GREY_B).move_to([lx, -1.2, 0])
        self.at(127, Write(e3), FadeIn(e3n), run_time=1.2)
        # cue 128: Lagrange multipliers -> KKT saddle point
        self.at(128, *[FadeOut(x_) for x_ in [e2, wn, e3n]], e1.animate.scale(0.8).move_to([lx, 1.75, 0]),
                e3.animate.scale(0.8).move_to([lx, 1.05, 0]), run_time=0.5)
        kkt = tex(r"\begin{pmatrix}\WW&\LL^{\top}\\ \LL&0\end{pmatrix}\begin{pmatrix}\vV\\ \vlam\end{pmatrix}="
                  r"\begin{pmatrix}\WW\vV_{\rm t}\\ \mathbf{r}\end{pmatrix}", 32, C_MAG)
        clamp_width(kkt, 6.4)
        kkt.move_to([lx, -0.3, 0])
        kn = note("Lagrange multipliers λ at the interior vertices:\nsymmetric saddle-point (KKT) system", 16, C_MAG)
        clamp_width(kn, 6.4)
        kn.move_to([lx, -1.25, 0])
        self.play(Write(kkt), FadeIn(kn), run_time=1.3)
        # cue 129: eliminate V -> SPD Schur complement + explicit update
        s1 = mt([r"\big(\LL\WW^{-1}\LL^{\top}\big)\,\vlam=\LL\vV_{\rm t}-\mathbf{r}"], 30, {0: YELLOW})
        s2 = mt([r"\vV=\vV_{\rm t}-\WW^{-1}\LL^{\top}\vlam"], 30, {0: C_MESH})
        for q_ in (s1, s2):
            clamp_width(q_, 6.4)
        s1.move_to([lx, -2.0, 0]); s2.move_to([lx, -2.75, 0])
        self.at(129, Write(s1), run_time=1.0)
        self.frac(129, 0.35, Write(s2), run_time=0.9)
        self.frac(129, 0.5, FadeOut(tgt), FadeIn(prj), FadeOut(before), FadeIn(after), run_time=1.0)
        num = VGroup(note(f"max |D_p|   before: {fmt_e(np.abs(d['res_t']).max())}", 16, RED),
                     note(f"max |D_p|   after:  {fmt_e(np.abs(d['res_p']).max())}", 16, GREEN),
                     note(f"max |V_proj − V_target| / max|V_target| = {d['corr'] / d['vmax']:.2f}", 16, GREY_B)
                     ).arrange(DOWN, aligned_edge=LEFT, buff=0.08).move_to([3.7, -3.0, 0])
        self.frac(129, 0.7, FadeIn(num), run_time=0.7)
        self.snap("kkt")
        self.finish()


# ==========================================================================
# A9_4 -- un-magnetised regions: zero rows of L   (cues 130-133)
# ==========================================================================
class A9_4(SyncedScene):
    AUDIO_START, AUDIO_END = START["A9_4"], END["A9_4"]

    def construct(self):
        header = hdr("Un-Magnetized Regions", kind="subsection")
        d = toy_projection(zero_region=True)
        P, tris, edges, ids = d["P"], d["tris"], d["edges"], d["ids"]
        c = (3.7, -0.5)
        zero_cells = np.linalg.norm(d["Bbar"], axis=1) < 1e-12
        shade = VGroup(*[Polygon(*[P3(P[i], c) for i in t], stroke_width=0, fill_color=GREY_B, fill_opacity=0.35)
                         for t, z in zip(tris, zero_cells) if z])
        mesh = mesh_lines(P, edges, c, 1.0, GREY_B, 1.5, 0.8)
        lx = -3.3
        # cue 130: B vanishes locally
        t130 = note("practical simulations contain un-magnetized regions\nwhere the magnetic field vanishes locally", 20, YELLOW)
        t130.move_to([lx, 1.4, 0])
        tag = note("toy mesh: cells with B = 0 shaded", 16, GREY_B).move_to([3.7, 1.7, 0])
        self.at(130, Write(header), FadeIn(t130), FadeIn(mesh), FadeIn(shade), FadeIn(tag), run_time=1.3)
        # cue 131: zero star -> zero row
        active = d["active"]
        dots_in = VGroup(*[Dot(P3(P[i], c), radius=0.07, color=RED) for i, a in zip(ids, active) if not a])
        dots_ac = VGroup(*[Dot(P3(P[i], c), radius=0.06, color=GREEN) for i, a in zip(ids, active) if a])
        row = mt([r"\LL_{p,:}", r"=\big(0,\ 0,\ \ldots,\ 0\big)"], 34, {0: RED})
        clamp_width(row, 6.2)
        row.move_to([lx, 0.2, 0])
        rn = note("star of p carries zero magnetic field  ⇒  zero row in the constraint matrix", 16, GREY_B)
        clamp_width(rn, 6.4)
        rn.move_to([lx, -0.5, 0])
        self.at(131, FadeOut(t130), FadeIn(dots_in), Write(row), FadeIn(rn), run_time=1.3)
        # cue 132: exclude trivial constraints
        act = mt([r"\mathcal{A}=\{\,p\ :\ \LL_{p,:}\neq0\,\}"], 34, {0: GREEN})
        clamp_width(act, 6.2)
        act.move_to([lx, -1.4, 0])
        cnt = note(f"active set on this toy mesh: {d['n_active']} of {d['n_int']} interior vertices", 17, GREEN)
        cnt.move_to([lx, -2.1, 0])
        self.at(132, FadeIn(dots_ac), Write(act), FadeIn(cnt), run_time=1.3)
        # cue 133: Schur complement SPD; PCG / Cholesky
        self.at(133, *[FadeOut(x_) for x_ in [row, rn]], act.animate.move_to([lx, 1.3, 0]), cnt.animate.move_to([lx, 0.65, 0]),
                run_time=0.5)
        sc = mt([r"\LL_{\mathcal A}\WW^{-1}\LL_{\mathcal A}^{\top}\ \succ\ 0"], 34, {0: C_KEY})
        clamp_width(sc, 6.2)
        sc.move_to([lx, -0.4, 0])
        lm = note(f"computed on the toy mesh: smallest eigenvalue = {d['lam_min']:.3f}", 17, C_KEY).move_to([lx, -1.1, 0])
        sv = chip("preconditioned CG  or  sparse Cholesky", C_MESH, 20, fill=0.08).move_to([lx, -2.1, 0])
        self.play(Write(sc), FadeIn(lm), run_time=1.1)
        self.frac(133, 0.55, FadeIn(sv), run_time=0.6)
        self.snap("active")
        self.finish()


# ==========================================================================
# A9_5 -- convergence, lock-in, limiting   (cues 134-138)
# ==========================================================================
class A9_5(SyncedScene):
    AUDIO_START, AUDIO_END = START["A9_5"], END["A9_5"]

    def construct(self):
        header = hdr("Picard Step 5: Convergence and Lock-In", kind="subsection")
        # cue 134: two stopping criteria
        c1 = tex(r"\big\|D_p\big(\bB,\vX^{(m)}\big)\big\|_\infty<\varepsilon_D", 34, C_B)
        c2 = tex(r"\big\|\vV^{(m)}-\vV^{(m-1)}\big\|_\infty<\varepsilon_V", 34, C_MESH)
        g = VGroup(c1, c2).arrange(DOWN, buff=0.5).move_to([0, 0.7, 0])
        gn = note("terminate when both infinity norms fall below tolerance:\nvertex-divergence residual and vertex-velocity increment", 19, YELLOW)
        gn.move_to([0, 1.95, 0])
        self.at(134, Write(header), FadeIn(gn), Write(c1), run_time=1.2)
        self.frac(134, 0.5, Write(c2), run_time=1.0)
        # cue 135: typically 2-4 iterations
        self.at(135, *[FadeOut(x_) for x_ in [g, gn]], run_time=0.4)
        toks = VGroup(*[card(f"iteration {k}", C_MESH if k < 4 else GREY_B, 20, 2.4) for k in (1, 2, 3, 4)])
        toks.arrange(RIGHT, buff=0.35).move_to([0, 0.7, 0])
        toks[3].set_opacity(0.5)
        arr = VGroup(*[Arrow(toks[k].get_right(), toks[k + 1].get_left(), buff=0.03, color=WHITE, stroke_width=2,
                             tip_length=0.12) for k in range(3)])
        tn = note("typically converges in only 2 to 4 Picard iterations", 22, YELLOW).move_to([0, 1.95, 0])
        sn = note("the geometric correction to the target velocity is small and smooth", 19, GREY_B).move_to([0, -0.6, 0])
        self.play(FadeIn(tn), LaggedStart(*[FadeIn(x_) for x_ in toks], lag_ratio=0.2), FadeIn(arr), FadeIn(sn), run_time=1.4)
        # cue 136: lock in
        self.at(136, *[FadeOut(x_) for x_ in [toks, arr, tn, sn]], run_time=0.4)
        lock = VGroup(*[VGroup(tick(), tex(s, 30)).arrange(RIGHT, buff=0.25) for s in
                        [r"\text{vertex velocity}\ \vV^{n+1}", r"\text{vertex coordinates}\ \vX^{n+1}",
                         r"\text{mass density}\ \rho^{n+1}", r"\text{magnetic modal coefficients}\ a_k^{n+1}"]])
        lock.arrange(DOWN, aligned_edge=LEFT, buff=0.3).move_to([0, 0.3, 0])
        ln = note("lock in the converged state", 22, YELLOW).move_to([0, 1.95, 0])
        self.play(FadeIn(ln), LaggedStart(*[FadeIn(x_, shift=RIGHT * 0.15) for x_ in lock], lag_ratio=0.25), run_time=1.5)
        # cue 137: limiting of the three higher-order modes, cell average fixed
        self.at(137, *[FadeOut(x_) for x_ in [lock, ln]], run_time=0.4)
        ch = VGroup()
        for k in range(1, 6):
            fixed = k <= 2
            ch.add(card(f"a{k}\n" + ("cell average\nfixed" if fixed else "limited\nθ_c"), C_MESH if fixed else C_MAG, 20, 2.1))
        ch.arrange(RIGHT, buff=0.3).move_to([0, 0.3, 0])
        lt = note("trouble cells near shocks: energy-bounded slope limiting only on the three higher-order modes", 19, YELLOW)
        clamp_width(lt, 12.0)
        lt.move_to([0, 1.95, 0])
        self.play(FadeIn(lt), LaggedStart(*[FadeIn(x_, shift=UP * 0.1) for x_ in ch], lag_ratio=0.2), run_time=1.4)
        # cue 138: zero perturbation to global solenoidality
        self.at(138, run_time=0.01)
        dp = mt([r"D_p\big(\bB_c,\ \vX^{n+1}\big)", r"\ \text{depends only on cell averages and final coordinates}"], 30, {0: C_B})
        clamp_width(dp, 12.0)
        dp.move_to([0, -1.6, 0])
        z = chip("limiting introduces zero perturbation to global solenoidality;\nlocal solenoidality inside every element is kept", C_MESH, 20, fill=0.08)
        clamp_width(z, 12.0)
        z.move_to([0, -2.6, 0])
        self.play(Write(dp), run_time=1.1)
        self.frac(138, 0.5, FadeIn(z, shift=UP * 0.1), run_time=0.7)
        self.snap("lock")
        self.finish()


# ==========================================================================
# A10 -- acoustic stage: implicit pressure Helmholtz solve   (cues 139-144)
# ==========================================================================
ACOUSTIC = ["1  intermediate momentum\n    (magnetic Lorentz operator)", "2  implicit pressure\n    Helmholtz solve", "3  conservative updates\n    on the new cells"]


class A10(SyncedScene):
    AUDIO_START, AUDIO_END = START["A10"], END["A10"]

    def construct(self):
        header = hdr("Acoustic Stage", kind="subsection")
        r = rail(ACOUSTIC, x=-4.7, y=0.0, w=3.9, size=17, gap=0.3)
        # cue 139: fixed geometry and B; three conservative steps
        t139 = note("new mesh geometry and solenoidal B are now fixed:\nthree conservative steps on the updated cells", 20, YELLOW)
        t139.move_to([1.8, 1.6, 0])
        self.at(139, Write(header), FadeIn(r), FadeIn(t139), run_time=1.2)
        # cue 140: intermediate momentum
        m1 = tex(r"\vm^{**}=\widetilde{\vm}^{*}-\Dt\,\Div\mathbb{T}_B(\vB^{n},\vB^{n+1})", 32, C_MAG)
        clamp_width(m1, 7.8)
        m1.move_to([1.8, 0.3, 0])
        self.at(140, *rail_set(r, 0), FadeOut(t139), run_time=0.5)
        self.play(Write(m1), run_time=1.2)
        # cue 141: pressure into the acoustic energy balance -> Helmholtz
        self.at(141, *rail_set(r, 1), FadeOut(m1), run_time=0.5)
        hz = mt([r"E^{n+1}-\Dt^2\,\Div\big(h^{**}\nabla p^{n+1}\big)", r"=", r"E^{**}-\Dt\,\Div\big(h^{**}\vm^{**}\big)"], 30,
                {0: YELLOW})
        clamp_width(hz, 7.8)
        hz.move_to([1.8, 0.9, 0])
        hn = note("symmetric positive-definite elliptic Helmholtz equation for the new pressure", 18, YELLOW)
        clamp_width(hn, 7.8)
        hn.move_to([1.8, 0.1, 0])
        self.play(Write(hz), FadeIn(hn), run_time=1.5)
        # cue 142: enthalpy positivity
        pos = mt([r"h^{**}>0", r"\quad\text{for thermodynamically admissible states}"], 30, {0: GREEN})
        clamp_width(pos, 7.8)
        pos.move_to([1.8, -0.9, 0])
        pn = note("strictly positive intermediate specific enthalpy ⇒ the operator is SPD", 18, GREEN)
        clamp_width(pn, 7.8)
        pn.move_to([1.8, -1.6, 0])
        self.at(142, Write(pos), FadeIn(pn), run_time=1.1)
        # cue 143: purely acoustic, decoupled from magnetic stiffness; PCG + AMG / IC
        self.at(143, *[FadeOut(x_) for x_ in [pos, pn]], run_time=0.4)
        dec = chip("purely acoustic operator, decoupled from magnetic stiffness", C_PRES, 20, fill=0.08).move_to([1.8, -1.1, 0])
        clamp_width(dec, 7.8)
        sol = chip("preconditioned CG  +  algebraic multigrid  or  incomplete Cholesky", C_KEY, 20, fill=0.08).move_to([1.8, -2.1, 0])
        clamp_width(sol, 7.8)
        self.play(FadeIn(dec), run_time=0.6)
        self.frac(143, 0.5, FadeIn(sol), run_time=0.6)
        # cue 144: M -> 0 -> incompressible Poisson
        self.at(144, FadeOut(dec), FadeOut(sol), hn.animate.set_opacity(0.3), run_time=0.4)
        lim = mt([r"M\to0:\qquad", r"-\Dt^2\,\Div\big(h\nabla p\big)\ \longrightarrow\ \text{Poisson problem}"], 32, {0: C_MESH})
        clamp_width(lim, 7.8)
        lim.move_to([1.8, -1.2, 0])
        ln = note("smooth transition to the incompressible Poisson limit", 19, C_MESH).move_to([1.8, -2.1, 0])
        self.play(Write(lim), FadeIn(ln), run_time=1.1)
        self.snap("helmholtz")
        self.finish()


# ==========================================================================
# A10_1 -- conservative update and the Poynting balance   (cues 145-148)
# ==========================================================================
class A10_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["A10_1"], END["A10_1"]

    def construct(self):
        header = hdr("Acoustic Stage", kind="subsection")
        r = rail(ACOUSTIC, x=-4.7, y=0.0, w=3.9, size=17, gap=0.3)
        self.add(header, r)
        for _k, _it in enumerate(r):
            if _k == 2:
                _it[0].set_stroke(YELLOW, 4).set_fill(YELLOW, 0.12); _it[1].set_color(WHITE)
        # cue 145: conservative momentum and energy updates
        u1 = mt([r"|\omega_c^{n+1}|\,\vm_c^{n+1}=|\omega_c^{n}|\,\vm_c^{n}-\Dt\sum_f|f|\,\widehat{\mathbb{G}}_m\vn_{cf}"], 26, {0: C_CONV})
        u2 = mt([r"|\omega_c^{n+1}|\,E_c^{n+1}=|\omega_c^{n}|\,E_c^{n}-\Dt\sum_f|f|\,\big(\widehat{\mathbb{G}}_E+\vS_B\big)\cdot\vn_{cf}"], 26, {0: C_MAG})
        for q_ in (u1, u2):
            clamp_width(q_, 7.8)
        u1.move_to([1.9, 1.5, 0]); u2.move_to([1.9, 0.5, 0])
        sb = mt([r"\vS_B^{\rm work}=-\frac{(\vu\cdot\vB)\,\vB}{4\pi}+\ldots"], 28, {0: YELLOW})
        clamp_width(sb, 7.8)
        sb.move_to([1.9, -0.7, 0])
        sbn = note("magnetic work flux defined on the new geometry", 18, YELLOW).move_to([1.9, -1.4, 0])
        self.at(145, Write(u1), run_time=1.0)
        self.play(Write(u2), run_time=1.1)
        self.frac(145, 0.6, Write(sb), FadeIn(sbn), run_time=1.0)
        # cue 146: avoid double counting: convection already carried magnetic energy at u
        self.at(146, *[FadeOut(x_) for x_ in [u1, u2, sb, sbn]], run_time=0.5)
        d1 = card("explicit convective step\n(stage 2 of Picard)", C_CONV, 20, 3.6)
        d2 = tex(r"E\ \ni\ m_B=\frac{|\vB|^2}{8\pi}", 34, C_B)
        d3 = note("magnetic energy is advected at the fluid velocity u", 19, C_CONV)
        grp = VGroup(d1, d2, d3).arrange(DOWN, buff=0.4).move_to([1.9, 0.4, 0])
        self.play(FadeIn(d1), Write(d2), FadeIn(d3), run_time=1.3)
        # cue 147: adding the work flux gives Poynting
        self.at(147, grp.animate.shift(UP * 0.9).scale(0.85), run_time=0.5)
        sm = mt([r"\underbrace{\vu\,m_B\ \text{(advected)}}_{\text{convective step}}", r"+", r"\underbrace{\text{magnetic work flux}}_{\text{this step}}",
                 r"=\ \vS_{\rm Poynting}"], 26, {0: C_CONV, 2: C_MAG, 3: YELLOW})
        clamp_width(sm, 7.8)
        sm.move_to([1.9, -1.2, 0])
        self.play(Write(sm), run_time=1.5)
        # cue 148: face fluxes cancel between neighbours
        self.at(148, *[FadeOut(x_) for x_ in [grp, sm, r]], run_time=0.5)
        c0 = (-0.1, 0.0)
        A, Bp = np.array([0.0, -1.2]), np.array([0.0, 1.2])
        aL, aR = np.array([-2.5, 0.0]), np.array([2.5, 0.0])
        tL = Polygon(P3(A, c0), P3(Bp, c0), P3(aL, c0), color=C_CONV, stroke_width=3, fill_color=C_CONV, fill_opacity=0.08)
        tR = Polygon(P3(A, c0), P3(Bp, c0), P3(aR, c0), color=C_MAG, stroke_width=3, fill_color=C_MAG, fill_opacity=0.08)
        ed = Line(P3(A, c0), P3(Bp, c0), color=YELLOW, stroke_width=5)
        out = Arrow(P3([-0.1, 0], c0), P3([1.1, 0], c0), buff=0, color=GREEN, stroke_width=5, tip_length=0.18)
        inn = Arrow(P3([0.1, 0.5], c0), P3([-1.1, 0.5], c0), buff=0, color=RED, stroke_width=5, tip_length=0.18)
        ol = tex(r"+\widehat{\vS}\cdot\vn", 26, GREEN).move_to(P3([-1.4, -0.35], c0))
        il = tex(r"-\widehat{\vS}\cdot\vn", 26, RED).move_to(P3([1.5, 0.85], c0))
        out2 = Arrow(P3([-1.1, -0.45], c0), P3([0.0, -0.45], c0), buff=0, color=GREEN, stroke_width=5, tip_length=0.18)
        out.put_start_and_end_on(P3([-1.1, -0.45], c0), P3([0.0, -0.45], c0))
        inn.put_start_and_end_on(P3([1.1, -0.45], c0), P3([0.0, -0.45], c0))
        ol.move_to(P3([-1.1, -0.85], c0)); il.move_to(P3([1.1, -0.85], c0))
        cons = VGroup(chip("mass", C_CONV, 22, fill=0.1), chip("momentum", C_PRES, 22, fill=0.1),
                      chip("total energy", C_MAG, 22, fill=0.1)).arrange(RIGHT, buff=0.4).move_to([0, -2.2, 0])
        mp = note("every face flux cancels identically between neighbouring cells:  discrete global conservation to machine precision",
                  18, GREEN)
        clamp_width(mp, 12.2)
        mp.move_to([0, 1.9, 0])
        self.play(FadeIn(tL), FadeIn(tR), Create(ed), GrowArrow(out), GrowArrow(inn), FadeIn(ol), FadeIn(il), run_time=1.2)
        self.frac(148, 0.4, FadeIn(mp), FadeIn(cons), run_time=0.9)
        self.snap("poynting")
        self.finish()


# ==========================================================================
# A11 -- synchronised Richardson on the moving mesh   (cues 149-157)
# ==========================================================================
class A11(SyncedScene):
    AUDIO_START, AUDIO_END = START["A11"], END["A11"]

    def construct(self):
        header = hdr("Richardson Extrapolation on a Moving Mesh", kind="subsection")
        Xn, Xh, Xf = np.array([-5.0, -0.8]), np.array([0.0, 0.7]), np.array([5.0, -0.2])
        Xend2 = np.array([5.0, -0.2])               # two half steps end here
        Xend1 = np.array([5.0, -1.15])              # naive full step ends elsewhere (schematic)
        d_n = Dot(P3(Xn), radius=0.1, color=WHITE)
        l_n = tex(r"\vX^n", 30).next_to(d_n, DOWN, buff=0.2)
        # cue 149: Richardson needs one more geometric precaution
        t149 = note("second-order Richardson needs one more geometric precaution on a moving mesh", 21, YELLOW)
        clamp_width(t149, 12.2)
        t149.move_to([0, 1.95, 0])
        self.at(149, Write(header), FadeIn(t149), FadeIn(d_n), FadeIn(l_n), run_time=1.0)
        # cue 150: naive: half-step path and full-step path end at different vertices
        h1 = Arrow(P3(Xn), P3(Xh), buff=0.1, color=C_CONV, stroke_width=4)
        h2 = Arrow(P3(Xh), P3(Xend2), buff=0.1, color=C_CONV, stroke_width=4)
        full = Arrow(P3(Xn), P3(Xend1), buff=0.1, color=C_BAD, stroke_width=4)
        d_h = Dot(P3(Xh), radius=0.08, color=C_CONV)
        d2 = Dot(P3(Xend2), radius=0.1, color=C_CONV)
        d1 = Dot(P3(Xend1), radius=0.1, color=C_BAD)
        gap = DoubleArrow(P3(Xend2 + np.array([0.35, 0])), P3(Xend1 + np.array([0.35, 0])), buff=0, color=YELLOW,
                          stroke_width=3, tip_length=0.12)
        lh = note("two half steps", 18, C_CONV).move_to(P3(Xh + np.array([0, 0.5])))
        lf = note("one full step", 18, C_BAD).move_to(P3(np.array([0.0, -1.35])))
        lg = note("different\nvertex positions", 17, YELLOW).move_to(P3(Xend2 + np.array([0.0, -0.5])) + np.array([-0.2, 0.0, 0]))
        lg.move_to([5.35, -1.55, 0]); lg.shift(LEFT * 0.9 + DOWN * 0.5)
        self.at(150, Create(h1), Create(h2), FadeIn(d_h), FadeIn(d2), Create(full), FadeIn(d1), FadeIn(lh), FadeIn(lf),
                run_time=1.5)
        self.frac(150, 0.5, FadeIn(gap), FadeIn(lg), run_time=0.7)
        bad = note("linear combination of cell averages on different control volumes:\nnot conservative, breaks discrete vertex solenoidality", 18, RED)
        bad.move_to([0, -2.9, 0])
        self.frac(150, 0.75, FadeIn(bad), run_time=0.7)
        # cue 151: synchronise the terminal geometry
        self.at(151, *[FadeOut(x_) for x_ in [full, d1, lf, gap, lg, bad, t149]], run_time=0.5)
        s151 = chip("resolve it by synchronising the terminal geometry", C_MESH, 24, fill=0.1).move_to([0, 1.95, 0])
        self.play(FadeIn(s151, shift=UP * 0.1), run_time=0.6)
        # cue 152: two half steps first -> terminal mesh
        e152 = mt([r"\vX^{n}\ \xrightarrow{\ \text{half step}\ }\ \vX^{n+1/2}\ \xrightarrow{\ \text{half step}\ }\ \vX^{n+1}"], 30, {0: C_CONV})
        clamp_width(e152, 11.5)
        e152.move_to([0, 1.25, 0])
        l_f = tex(r"\vX^{n+1}", 30, C_CONV).next_to(d2, DOWN, buff=0.2)
        l_h = tex(r"\vX^{n+1/2}", 26, C_CONV).next_to(d_h, UP, buff=0.15).shift(UP * 0.25)
        self.at(152, Write(e152), FadeIn(l_f), FadeIn(l_h), FadeOut(lh), run_time=1.5)
        # cue 153-154: effective full-step vertex velocity links initial and terminal grid directly
        vs = mt([r"\vV_{\rm sync}", r"=\frac{\vX^{n+1}-\vX^{n}}{\Dt}"], 40, {0: C_MESH})
        vs.move_to([0, -2.2, 0])
        sync = Arrow(P3(Xn), P3(Xend2), buff=0.1, color=C_MESH, stroke_width=5)
        ln = note("straight line, constant velocity", 18, C_MESH).move_to([-2.3, -0.75, 0])
        self.at(153, Write(vs), run_time=1.2)
        self.at(154, GrowArrow(sync), FadeIn(ln), run_time=1.0)
        fs = note("single full-step operator evaluated along this synchronised trajectory", 19, C_MESH)
        clamp_width(fs, 12.0)
        fs.move_to([0, -2.95, 0])
        self.frac(154, 0.5, FadeIn(fs), run_time=0.6)
        # cue 155: same terminal mesh, same constraint -> same control volumes
        self.at(155, *[FadeOut(x_) for x_ in [e152, ln, s151, h1, h2, d_h, d2, d_n, l_n, l_f, l_h, sync, vs, fs]], run_time=0.5)
        same = VGroup(tick(), note("identical control volumes at t^{n+1}", 20, GREEN)).arrange(RIGHT, buff=0.2)
        same2 = VGroup(tick(), note("same linear divergence constraint  L V = r", 20, GREEN)).arrange(RIGHT, buff=0.2)
        sg = VGroup(same, same2).arrange(DOWN, aligned_edge=LEFT, buff=0.25).move_to([0, 1.6, 0])
        self.play(FadeIn(sg), run_time=0.9)
        # cue 156: Richardson formula, second order
        self.sync(CUES[156].start)
        rf = mt([r"\vq^{n+1}=", r"2\,\vq^{\rm half}", r"-", r"\vq^{\rm full}"], 44, {1: C_CONV, 3: C_MESH})
        rf.move_to([0, 0.0, 0])
        rfn = note("second-order accurate in time", 21, YELLOW).move_to([0, -0.75, 0])
        self.play(Write(rf), FadeIn(rfn), run_time=1.2)
        # cue 157: three properties
        self.at(157, FadeOut(sg), rf.animate.move_to([0, 0.9, 0]).scale(0.8), FadeOut(rfn), run_time=0.5)
        pr = VGroup(card("second-order\naccuracy in time", C_CONV, 20, 3.6),
                    card("exact conservation of cell-volume-\nweighted quantities", C_MAG, 20, 4.2),
                    card("local and global solenoidality\n(linearity of the divergence operator)", C_B, 20, 4.6))
        pr.arrange(RIGHT, buff=0.3).move_to([0, -0.9, 0])
        clamp_width(pr, 12.4)
        self.play(LaggedStart(*[FadeIn(x_, shift=UP * 0.12) for x_ in pr], lag_ratio=0.25), run_time=1.4)
        self.snap("richardson")
        self.finish()


# ==========================================================================
# A12 -- Results / cool animations   (cue 158)
# ==========================================================================
class A12(SyncedScene):
    AUDIO_START, AUDIO_END = START["A12"], END["A12"]

    def construct(self):
        header = hdr("Results", kind="section")
        tiles = [("ALE_DG_IMG_1", "uniform_flow_gcl.png", "uniform flow on a\ndistorting mesh\n(GCL / free-stream)"),
                 ("ALE_DG_IMG_2", "smooth_vortex_alfven.png", "smooth isentropic vortex\nand Alfvén wave\n(convergence)"),
                 ("ALE_DG_IMG_3", "rotor_orszag_tang.png", "MHD rotor and\nOrszag–Tang vortex"),
                 ("ALE_DG_IMG_4", "low_mach_low_beta.png", "low-Mach / low-β\ncontact problems")]
        ims = VGroup(*[maybe_image(env, name, 3.2, txt) for env, name, txt in tiles])
        ims.arrange_in_grid(rows=2, cols=2, buff=(0.5, 0.35)).move_to([0, -0.35, 0])
        tt = note("validation benchmarks (animations to be dropped in here)", 20, YELLOW).move_to([0, 1.95, 0])
        self.at(158, Write(header), FadeIn(tt), run_time=0.8)
        self.play(LaggedStart(*[FadeIn(x_) for x_ in ims], lag_ratio=0.25), run_time=1.6)
        self.snap("results")
        self.finish()