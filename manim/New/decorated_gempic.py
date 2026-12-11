#!/usr/bin/env python3

"""
decorated_gempic.py
================================================================================
Manim animation for "Extending a Structure-Preserving Decorated Particle Method
for the Vlasov-Poisson System (Scovel-Weinstein, k = 1 ... 5)", synchronized to
the narration track (Decorated_GEMPIC.srt).  Built on the same machinery as
metriplectic_integration.py (SyncedScene, cue-driven PLAN, Emacs-buffer chrome).

Render one scene at a time (each clip starts at self.time == 0):

    python3 -m manim -pqh decorated_gempic.py D0
    ...  or all of them (see ALL_SCENES at the bottom of this file):
    for s in $(python3 decorated_gempic.py --list); do python3 -m manim -qh decorated_gempic.py $s; done

Scene map (script section -> scene -> narration cues in the .srt)
    D0     title, disclaimer                                       cues   1-  5
    D1     scope, k = 2 -> k = 5, previous video                   cues   6- 11
    D2     the Vlasov-Poisson system, term by term                 cues  12- 24
    D2_1   the Hamiltonian                                         cues  25- 26
    D3     decorated particles: marker -> blob                     cues  27- 32
    D3_1   Klimontovich form, shape function, PIC operators        cues  33- 42
    D4     observables, Lie-Poisson bracket                        cues  43- 53
    D4_1   Klimontovich Poisson map, particle bracket, H_PIC       cues  54- 60
    D4_2   allowed potentials E, weak Poisson, Coulomb/smoothing   cues  61- 66
    D4_3   PIC equations of motion, collectivization               cues  67- 73
    D5     limitation of markers, g = b + s, Heisenberg group      cues  74- 82
    D5_1   ideal, quotient, dual map (moment dictionary)           cues  83- 93
    D5_2   the ansatz map Gamma, explicit form                     cues  94-101
    D5_3   product Poisson structure, Gamma is a Poisson map       cues 102-109
    D6     decorated particle map Gamma_k, H_SWPIC                 cues 110-121
    D6_1   explicit general-k ansatz, k = 3 chosen                 cues 122-128
    D7     reading the k = 3 ansatz: M, A B C, eight numbers       cues 129-140
    D7_1   what a delta derivative does                            cues 141-148
    D7_2   particle average, moments, centered moments             cues 149-157
    D7_3   m_ij labels, level-k ansatz, counting, hierarchy        cues 158-164
    D7_4   worked example: uniform blob vs a wave                  cues 165-168
    D8     is the ansatz map Poisson?  N_xi, bracket matrix J      cues 169-176
    D8_1   step 0 (linear functionals), step 1 (gradients)         cues 177-185
    D8_2   step 2: what the moments must do                        cues 186-193
    D8_3   step 3: read off J                                      cues 194-206
    D8_4   the k = 3 bracket (result)                              cues 207-209
    D9     reduced Hamiltonian                                     cues 210-219
    D9_1   equations of motion, route 2 derivation                 cues 220-232
    D9_2   the hierarchy; truncation is exact                      cues 233-242
    D9_3   the k = 3 equations read physically                     cues 243-249
    D10    initialization from moments                             cues 250-257
    D10_1  shape of the cells                                      cues 258-262
    D11    space: Fourier-Galerkin field                           cues 263-275
    D11_1  time: RK4, what it keeps                                cues 276-286
    D12    model problem, error measures, DOF                      cues 287-292
    D12_1  code and verification                                   cues 293-304
    D12_2  cluster test, convergence exponents                     cues 305-306
    D13    DOF-accuracy tables                                     cues 307-308
    D13_1  observations 1-5                                        cues 309-320
    D13_2  too coarse is catastrophic                              cues 321-323
    D14    cost: wall time per particle                            cues 324-329
    D14_1  why, time-to-accuracy table, warnings                   cues 330-338
    D15    conclusion, thanks                                      cues 339-352

Audio sync, SNAP debugging, the late-beat report and the emacs_theme fallback
all work exactly as in metriplectic_integration.py:
    SNAP=1 python3 -m manim -ql decorated_gempic.py D8_4          -> snaps/*.png
    DECOR_SRT=/path/to/file.srt                                    -> custom SRT

Optional figure images (shown if present, otherwise the scene draws its own
native version -- no fake data is ever plotted; the native plots use only
numbers that appear in the script's tables):
    fig_hierarchy.png  (D7_3)     fig_pareto.png (D13_1)
    or point at them with DECOR_IMG_HIER=... DECOR_IMG_PARETO=...
================================================================================
"""

import os
import re
import sys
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
# plus short macros for the formulas that recur all through the video.
_TPL = TexTemplate()
_TPL.add_to_preamble(r"\usepackage{amsmath,amssymb}")
_TPL.add_to_preamble(r"\newcommand{\ps}{\psi^{*}}")
_TPL.add_to_preamble(r"\newcommand{\dZ}{\delta_Z}")
_TPL.add_to_preamble(r"\newcommand{\pair}[2]{\langle #1,#2\rangle}")
_TPL.add_to_preamble(r"\newcommand{\can}[2]{\{#1,#2\}_{\mathrm{can}}}")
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
    cands = [os.environ.get("DECOR_SRT")]
    try:
        cands.append(Path(__file__).with_name("Decorated_GEMPIC.srt"))
        cands.append(Path(__file__).with_name("Decorated GEMPIC.srt"))
    except NameError:
        pass
    cands += [Path.cwd() / "Decorated_GEMPIC.srt", Path.cwd() / "Decorated GEMPIC.srt",
              Path("~/Music/Decorated GEMPIC.srt").expanduser(),
              Path("/mnt/user-data/uploads/Decorated_GEMPIC.srt")]
    for c in cands:
        if c and Path(c).exists():
            return Path(c)
    raise FileNotFoundError(
        "'Decorated GEMPIC.srt' not found (set DECOR_SRT=/path/to/file)")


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
# start of the next scene's first cue (D0 starts at t = 0).
PLAN = [("D0", 1), ("D1", 6), ("D2", 12), ("D2_1", 25), ("D3", 27), ("D3_1", 33),
        ("D4", 43), ("D4_1", 54), ("D4_2", 61), ("D4_3", 67),
        ("D5", 74), ("D5_1", 83), ("D5_2", 94), ("D5_3", 102),
        ("D6", 110), ("D6_1", 122),
        ("D7", 129), ("D7_1", 141), ("D7_2", 149), ("D7_3", 158), ("D7_4", 165),
        ("D8", 169), ("D8_1", 177), ("D8_2", 186), ("D8_3", 194), ("D8_4", 207),
        ("D9", 210), ("D9_1", 220), ("D9_2", 233), ("D9_3", 243),
        ("D10", 250), ("D10_1", 258), ("D11", 263), ("D11_1", 276),
        ("D12", 287), ("D12_1", 293), ("D12_2", 305),
        ("D13", 307), ("D13_1", 309), ("D13_2", 321),
        ("D14", 324), ("D14_1", 330), ("D15", 339)]
START, END = {}, {}
for _i, (_n, _c) in enumerate(PLAN):
    START[_n] = 0.0 if _i == 0 else CUES[_c].start
for _i, (_n, _c) in enumerate(PLAN):
    END[_n] = START[PLAN[_i + 1][0]] if _i + 1 < len(PLAN) else TOTAL_DURATION
ALL_SCENES = [n for n, _ in PLAN]


def chrome_for(position, tab="decorated.tex"):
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

    def co_out(self):
        """FadeOut animations for the current callout (and forget it)."""
        old = getattr(self, "_co", [])
        self._co = []
        return [FadeOut(o) for o in old]

    def callout(self, n, target, text, color=YELLOW, pos=None, f=0.0, run_time=0.5, size=22,
                rect=True, also_out=(), also_in=()):
        """Swap the current highlight-rectangle + caption for a new one at cue n (+ fraction f).
        target=None and text=None just clears the old callout."""
        old = getattr(self, "_co", [])
        new = []
        if rect and target is not None:
            new.append(hilite(target, color))
        if text:
            lab = note(text, size, color)
            clamp_width(lab, 12.2)
            if pos is not None:
                lab.move_to(pos)
            else:
                lab.next_to(target, DOWN, buff=0.3)
            new.append(lab)
        c = CUES[n]
        self.sync(c.start + f * (c.end - c.start), tag=f"{n}@{f:g}")
        anims = ([FadeOut(o) for o in old] + [FadeIn(o) for o in new]
                 + [FadeOut(o) for o in also_out] + [FadeIn(o) for o in also_in])
        if anims:
            self.play(*anims, run_time=run_time)
        self._co = new

    def clear_content(self, *keep, run_time=0.4):
        """Fade out everything on screen except chrome, the header and `keep`."""
        objs = [m for m in self.mobjects
                if m not in self._persist and m not in keep and not isinstance(m, ValueTracker)]
        for o in objs:
            for sub in o.get_family():
                sub.clear_updaters()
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
    t = Text(text, font_size=size, color=color, line_spacing=0.9, **kw)
    if t.width > CONTENT_MAX_WIDTH:                 # never wider than the frame
        t.set_width(CONTENT_MAX_WIDTH)
    return t


def tex(s, size=34, color=None, **kw):
    m = MathTex(s, font_size=size, **kw)
    if color is not None:
        m.set_color(color)
    return m


def chip(label, color=BLUE, size=22, dashed=False, fill=0.0):
    t = Text(label, font_size=size)
    if t.width > CONTENT_MAX_WIDTH - 0.5:
        t.set_width(CONTENT_MAX_WIDTH - 0.5)
    box = RoundedRectangle(corner_radius=0.12, width=t.width + 0.5, height=t.height + 0.38,
                           color=color, fill_color=color, fill_opacity=fill)
    if dashed:
        box = DashedVMobject(box, num_dashes=40)
    t.move_to(box.get_center())
    return VGroup(box, t)


def card(lines, color=BLUE, size=20, width=None, line_spacing=0.9):
    t = Text(lines, font_size=size, line_spacing=line_spacing)
    if t.width > CONTENT_MAX_WIDTH - 0.5:           # never wider than the frame
        t.set_width(CONTENT_MAX_WIDTH - 0.5)
    w = max(width or 0.0, t.width + 0.5)            # box always contains its text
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


def bye(*ms):
    """FadeOut list helper:  self.at(n, *bye(a, b, c), run_time=0.5)."""
    return [FadeOut(m) for m in ms]


def maybe_image(env_name, default_name, width, placeholder=None):
    """ImageMobject if the file exists, otherwise None (or a labelled frame)."""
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
    if placeholder is None:
        return None
    box = DashedVMobject(RoundedRectangle(corner_radius=0.12, width=width, height=width * 0.62,
                                          color=GREY_B), num_dashes=60)
    t = note(placeholder, 20, GREY_B)
    clamp_width(t, width - 0.5)
    t.move_to(box.get_center())
    return VGroup(box, t)


# --------------------------------------------------------------------------
# Colour code for the decorated-particle variables (used consistently)
# --------------------------------------------------------------------------
C_BASE = BLUE        # base point Z = (Q, P)
C_W = YELLOW         # weight  psi* = m00
C_DIP = TEAL         # dipole  p*, q*  (m10, m01)
C_QUAD = ORANGE      # second moments A, B, C
C_F = PURPLE_B       # distribution function / delta
C_PHI = GREEN        # potential / field
C_OK, C_BAD = GREEN, RED
KCOL = {1: GREY_B, 3: BLUE, 4: TEAL, 5: ORANGE}   # one colour per level k in the results


# --------------------------------------------------------------------------
# Phase-space pictures
# --------------------------------------------------------------------------
def phase_axes(center, w=5.0, h=3.2, qlab="q", plab="p", xr=3.0, yr=2.0):
    """Bare (q, p) axes with labels; returns the Axes (labels are ax.q_lab / ax.p_lab)."""
    ax = Axes(x_range=[-xr, xr, 1], y_range=[-yr, yr, 1], x_length=w, y_length=h,
              axis_config={"include_tip": True, "include_numbers": False, "stroke_width": 2,
                           "tip_length": 0.18, "color": GREY_B})
    ax.move_to(np.array([center[0], center[1], 0.0]))
    ax.q_lab = Text(qlab, font_size=22, color=GREY_B).next_to(ax.x_axis.get_end(), DOWN, buff=0.12)
    ax.p_lab = Text(plab, font_size=22, color=GREY_B).next_to(ax.y_axis.get_end(), LEFT, buff=0.12)
    return ax


def cov_points(M, n=72):
    """Points on the unit-weight covariance ellipse  z^T M^{-1} z = 1."""
    w, V = np.linalg.eigh(np.asarray(M, float))
    w = np.clip(w, 1e-9, None)
    th = np.linspace(0, 2 * np.pi, n, endpoint=False)
    circ = np.stack([np.cos(th), np.sin(th)])
    return (V @ (np.sqrt(w)[:, None] * circ)).T


def cov_ellipse(ax, M, centre=(0.0, 0.0), scale=1.0, color=C_QUAD, fill=0.25, sw=3):
    pts = cov_points(M) * scale + np.array(centre)
    poly = Polygon(*[ax.c2p(x, y) for x, y in pts], color=color, stroke_width=sw,
                   fill_color=color, fill_opacity=fill)
    return poly


def dot_at(ax, x, y, color=WHITE, r=0.07):
    return Dot(ax.c2p(x, y), radius=r, color=color)


def arrow_ax(ax, a, b, color=WHITE, sw=4, tip=0.16):
    return Arrow(ax.c2p(*a), ax.c2p(*b), buff=0, color=color, stroke_width=sw,
                 max_tip_length_to_length_ratio=0.35, tip_length=tip)


# --------------------------------------------------------------------------
# Tables (text cells; a cell beginning with "$" is typeset as math, "*" = bold)
# --------------------------------------------------------------------------
def make_table(head, rows, col_w, size=20, row_h=0.46, head_color=YELLOW, title=None):
    """Returns VGroup(cells, rules, title); cells[r][c] is addressable via .cells."""
    def cell(s, hd=False):
        bold = s.startswith("*")
        s = s[1:] if bold else s
        if s.startswith("$"):
            m = MathTex(s[1:], font_size=size + 4)
        else:
            m = Text(s, font_size=size, weight=BOLD if bold else NORMAL)
        if hd:
            m.set_color(head_color)
        return m

    xs = np.cumsum([0] + list(col_w))
    xc = [(xs[i] + xs[i + 1]) / 2 for i in range(len(col_w))]
    total_w = xs[-1]
    cells = []
    allr = [head] + rows
    grp = VGroup()
    for r, row in enumerate(allr):
        line = []
        for c, s in enumerate(row):
            m = cell(s, hd=(r == 0))
            m.move_to([xc[c] - total_w / 2, -r * row_h, 0])
            line.append(m)
            grp.add(m)
        cells.append(line)
    y_top = row_h * 0.55
    y_head = -row_h * 0.5
    y_bot = -(len(allr) - 1) * row_h - row_h * 0.55
    rule_t = Line([-total_w / 2, y_top, 0], [total_w / 2, y_top, 0], stroke_width=2, color=GREY_B)
    rule_m = Line([-total_w / 2, y_head, 0], [total_w / 2, y_head, 0], stroke_width=1.5, color=GREY_B)
    rule_b = Line([-total_w / 2, y_bot, 0], [total_w / 2, y_bot, 0], stroke_width=2, color=GREY_B)
    grp.add(rule_t, rule_m, rule_b)
    out = VGroup(grp)
    out.cells = cells
    out.rules = VGroup(rule_t, rule_m, rule_b)
    out.body = grp
    if title:
        t = note(title, 20, GREY_B).next_to(grp, UP, buff=0.18)
        out.add(t)
        out.title = t
    return out


def hilite(m, color=YELLOW, buff=0.08, sw=3):
    return SurroundingRectangle(m, color=color, buff=buff, stroke_width=sw, corner_radius=0.06)


# ==========================================================================
# MAIN-LIST helper:  python3 decorated_gempic.py --list
# ==========================================================================
if __name__ == "__main__" and "--list" in sys.argv:
    print(" ".join(ALL_SCENES))
    sys.exit(0)

# ==========================================================================
# SCENES
# ==========================================================================


# ==========================================================================
# D0 -- title, disclaimer   (cues 1-5)
# ==========================================================================
class D0(SyncedScene):
    AUDIO_START, AUDIO_END = START["D0"], END["D0"]
    STARS = (40, 11)

    def construct(self):
        title = code_line([("* ", FG_DIM),
                           ("Decorated particles for Vlasov-Poisson: from k = 2 to k = 5", FG)],
                          font_size=26)
        fit_width(title)
        title.to_edge(UP, buff=1.0).to_edge(LEFT, buff=0.8)
        # cue 1: hello
        self.at(1, Write(title), run_time=1.4)

        # cue 2: extending the paper (title)   cue 3: authors
        paper = card("A Structure-Preserving Decorated Particle Method\n"
                     "for the Vlasov-Poisson System", TEAL, 32, 11.6).move_to([0, 0.5, 0])
        self.at(2, FadeIn(paper, shift=UP * 0.2), run_time=0.8)
        self.frac(2, 0.5, Indicate(paper, color=YELLOW, scale_factor=1.03), run_time=0.8)
        au = note("Mandela B. Quashie et al.", 30, YELLOW).next_to(paper, DOWN, buff=0.45)
        self.at(3, FadeIn(au, shift=UP * 0.15), run_time=0.6)

        # cue 4: based on the paper, with additions, not peer reviewed
        self.at(4, *bye(paper, au), run_time=0.5)
        c1 = chip("very much based on that paper", BLUE, 28, fill=0.08)
        c2 = chip("plus some additions of my own", GREEN, 28, fill=0.08)
        c3 = chip("not peer reviewed: a hobby video by a non-expert, so errors are possible",
                  RED, 24, dashed=True)
        col = VGroup(c1, c2, c3).arrange(DOWN, buff=0.5).move_to([0, 0.3, 0])
        clamp_width(col)
        self.sync(CUES[4].start + 0.8)
        self.play(FadeIn(c1, shift=UP * 0.2), run_time=0.6)
        self.frac(4, 0.3, FadeIn(c2, shift=UP * 0.2), run_time=0.6)
        self.frac(4, 0.6, FadeIn(c3, shift=UP * 0.2), run_time=0.7)

        # cue 5: the paper plans this exact thing; theirs will be more developed
        self.at(5, *bye(col), run_time=0.5)
        pl = card("the paper notes that they plan to do this exact extension\n"
                  "their work will likely be more involved and developed than what is shown here",
                  GREY_B, 26, 11.8).move_to([0, 0.4, 0])
        self.play(FadeIn(pl, shift=UP * 0.2), run_time=0.7)
        self.snap("title")
        self.finish()


# ==========================================================================
# D1 -- scope  (cues 6-11)
# ==========================================================================
class D1(SyncedScene):
    AUDIO_START, AUDIO_END = START["D1"], END["D1"]

    def construct(self):
        header = hdr("Scope")
        # cue 6: most of the video explains the paper's model
        self.at(6, Write(header), run_time=0.6)
        a = card("most of this video:\nexplain the model of Quashie et al.", BLUE, 30, 9.6)
        a.move_to([0, 0.5, 0])
        self.sync(CUES[6].start + 0.8)
        self.play(FadeIn(a, shift=UP * 0.2), run_time=0.7)

        # cue 7: but also: higher-order moments and extra degrees of freedom -- worth it?
        self.at(7, *bye(a), run_time=0.5)
        m1 = chip("higher-order moments", C_DIP, 28, fill=0.08)
        m2 = chip("more degrees of freedom", C_QUAD, 28, fill=0.08)
        row = VGroup(m1, m2).arrange(RIGHT, buff=1.0).move_to([0, 1.5, 0])
        plus = tex(r"+", 40).move_to(VGroup(m1, m2).get_center())
        self.play(FadeIn(m1, shift=UP * 0.2), run_time=0.5)
        self.frac(7, 0.25, FadeIn(m2, shift=UP * 0.2), run_time=0.5)
        q = card("does the extra accuracy justify the extra complexity?", YELLOW, 30, 11.0)
        q.move_to([0, 0.0, 0])
        arr = Arrow(row.get_bottom(), q.get_top(), buff=0.12, color=WHITE)
        self.frac(7, 0.45, GrowArrow(arr), FadeIn(q, shift=UP * 0.2), run_time=0.8)
        k1 = chip("complexity of implementing", RED, 24, dashed=True)
        k2 = chip("computational cost", RED, 24, dashed=True)
        kk = VGroup(k1, k2).arrange(RIGHT, buff=0.9).move_to([0, -1.6, 0])
        self.frac(7, 0.7, FadeIn(k1, shift=UP * 0.15), run_time=0.5)
        self.frac(7, 0.82, FadeIn(k2, shift=UP * 0.15), run_time=0.5)

        # cue 8: from points to small blobs described by moments of arbitrary order
        self.at(8, *bye(row, arr, q, kk), run_time=0.5)
        rng = np.random.default_rng(3)
        pos = [(-0.9, 0.7), (0.2, -0.5), (1.0, 0.9), (-0.2, 1.4), (0.9, -0.9), (-1.0, -0.9)]
        left = VGroup(*[Dot([x - 3.6, y + 0.2, 0], radius=0.09, color=WHITE) for x, y in pos])
        right = VGroup()
        for i, (x, y) in enumerate(pos):
            ang = rng.uniform(0, PI)
            e = Ellipse(width=rng.uniform(0.55, 0.95), height=rng.uniform(0.3, 0.5),
                        color=C_QUAD, fill_color=C_QUAD, fill_opacity=0.25, stroke_width=3)
            e.rotate(ang).move_to([x + 3.6, y + 0.2, 0])
            right.add(e)
        lt = note("points: marker particles", 24, GREY_B).move_to([-3.6, -2.0, 0])
        rt = note("small blobs, described by moments\nof arbitrary order", 24, C_QUAD).move_to([3.6, -2.15, 0])
        arr2 = Arrow([-1.6, 0.2, 0], [1.6, 0.2, 0], buff=0, color=WHITE, stroke_width=5)
        self.sync(CUES[8].start + 0.8)
        self.play(FadeIn(left), FadeIn(lt), run_time=0.7)
        self.frac(8, 0.35, GrowArrow(arr2), run_time=0.5)
        self.frac(8, 0.5, FadeIn(right), FadeIn(rt), run_time=0.9)

        # cue 9: the paper does k = 2, we go up to k = 5
        self.at(9, *bye(left, right, lt, rt, arr2), run_time=0.5)
        dots = VGroup(*[VGroup(Circle(radius=0.38, color=KCOL.get(k, TEAL), fill_opacity=0.12),
                               Text(f"k={k}", font_size=24)) for k in range(1, 6)])
        for i, d in enumerate(dots):
            d.move_to([-4.4 + 2.2 * i, 0.3, 0])
        ln = Line([-5.4, 0.3, 0], [5.4, 0.3, 0], color=GREY_B, stroke_width=2).set_z_index(-1)
        b1 = Brace(dots[1], DOWN, color=YELLOW)
        b1t = note("the paper", 22, YELLOW).next_to(b1, DOWN, buff=0.1)
        b2 = Brace(VGroup(dots[2], dots[4]), DOWN, color=GREEN)
        b2t = note("this video", 22, GREEN).next_to(b2, DOWN, buff=0.1)
        self.sync(CUES[9].start + 0.1)
        self.play(Create(ln), FadeIn(dots, lag_ratio=0.15), run_time=1.0)
        self.frac(9, 0.35, GrowFromCenter(b1), FadeIn(b1t), run_time=0.5)
        self.frac(9, 0.65, GrowFromCenter(b2), FadeIn(b2t), run_time=0.7)

        # cue 10-11: previous video on GEMPIC, recommended first
        self.at(10, *bye(dots, ln, b1, b1t, b2, b2t), run_time=0.5)
        pv = card("my previous video:\nIntroduction to the Geometric Particle in Cell Method (GEMPIC)",
                  TEAL, 26, 11.6).move_to([0, 0.6, 0])
        self.play(FadeIn(pv, shift=UP * 0.2), run_time=0.7)
        rec = note("recommended first: it provides background I will not repeat here", 24, YELLOW)
        rec.move_to([0, -1.2, 0])
        self.at(11, FadeIn(rec), run_time=0.6)
        self.snap("scope")
        self.finish()


# ==========================================================================
# D2 -- the Vlasov-Poisson system  (cues 12-24)
# ==========================================================================
class D2(SyncedScene):
    AUDIO_START, AUDIO_END = START["D2"], END["D2"]

    def construct(self):
        header = hdr("Vlasov-Poisson")
        self.at(12, Write(header), run_time=0.6)
        e1 = MathTex(r"\partial_t f", r"+", r"\frac{p}{m}\cdot\nabla_q f", r"-",
                     r"e\,\nabla_q\varphi\cdot\nabla_p f", r"=0", font_size=42)
        e2 = MathTex(r"-\epsilon_0\Delta\varphi", r"=", r"e\bigl(", r"\int f(q,p)\,dp",
                     r"-", r"n_0(q)", r"\bigr)", font_size=42)
        for e in (e1, e2):
            clamp_width(e, 11.4)
        e1.move_to([-0.6, 1.5, 0])
        e2.move_to([-0.6, 0.3, 0])
        # cue 13-15: two equations; Vlasov; Poisson; hence the name
        self.at(13, Write(e1), run_time=0.7)
        self.frac(13, 0.5, Write(e2), run_time=0.7)
        t1 = note("Vlasov equation", 24, C_F).next_to(e1, RIGHT, buff=0.5)
        t2 = note("Poisson equation", 24, C_PHI).next_to(e2, RIGHT, buff=0.5)
        self.at(14, FadeIn(t1), run_time=0.5)
        self.frac(14, 0.55, FadeIn(t2), run_time=0.5)
        nm = chip("Vlasov-Poisson system", YELLOW, 26, fill=0.1).move_to([0, -1.1, 0])
        self.at(15, FadeIn(nm, shift=UP * 0.15), run_time=0.5)

        # cue 16: f ;  17: phi ;  18: subscripts ;  19: n0 ;  20: zero average
        self.callout(16, e1[0], "f(q,p): how much plasma sits at each position and momentum",
                     C_F, pos=[0, -1.1, 0], also_out=[nm])
        self.callout(17, e2[0], "phi: the electrostatic potential the charge produces "
                     "(time dependence understood)", C_PHI, pos=[0, -1.1, 0])
        self.callout(18, VGroup(e1[2], e1[4]), "subscripts on the gradients: differentiate in "
                     "position (q) or in momentum (p)", YELLOW, pos=[0, -1.1, 0])
        self.callout(19, e2[5], "n0: a sea of motionless opposite-charge particles "
                     "keeping the plasma neutral overall", ORANGE, pos=[0, -1.1, 0])
        z1 = tex(r"\int\!\Bigl(\int f\,dp-n_0\Bigr)dq=0", 34).move_to([-2.4, -1.3, 0])
        z2 = tex(r"\Rightarrow\ \varphi\ \text{fixed only up to a constant;\ require}\ \int\varphi\,dq=0",
                 30, C_PHI).move_to([0.0, -2.2, 0])
        clamp_width(z2, 12.2)
        self.at(20, *self.co_out(), Write(z1), run_time=1.0)
        self.frac(20, 0.45, Write(z2), run_time=1.2)

        # cue 21: each particle has m, e, q, p
        self.at(21, *bye(z1, z2), run_time=0.5)
        chips = VGroup(chip("mass m", GREY_B, 24), chip("charge e", RED, 24),
                       chip("position q", C_BASE, 24), chip("momentum p", C_BASE, 24))
        chips.arrange(RIGHT, buff=0.35).move_to([0, -1.5, 0])
        self.play(FadeIn(chips, lag_ratio=0.25), run_time=1.2)

        # cue 22-24: reading the equations in words
        self.callout(22, VGroup(*e1[:5]), "the distribution is carried along by the particle motion",
                     C_F, pos=[0, -1.3, 0], also_out=[chips])
        self.callout(23, e1[2], "drift in position at a rate set by momentum / mass", BLUE,
                     pos=[0, -1.3, 0])
        self.callout(23, e1[4], "the electric field pushes in momentum", RED, pos=[0, -1.3, 0],
                     f=0.5)
        self.callout(24, VGroup(*e2[2:]), "the potential is sourced by the net charge", C_PHI,
                     pos=[0, -1.9, 0])
        d3 = note("moving charge", 22, YELLOW).next_to(e2[3], DOWN, buff=0.3).shift(LEFT * 0.8)
        d4 = note("minus the fixed background", 22, ORANGE).next_to(e2[5], DOWN, buff=0.3).shift(RIGHT * 1.1 + DOWN * 0.4)
        self.frac(24, 0.45, FadeIn(d3), run_time=0.5)
        self.frac(24, 0.7, FadeIn(d4), run_time=0.5)
        self.snap("vp")
        self.finish()


# ==========================================================================
# D2_1 -- the Hamiltonian  (cues 25-26)
# ==========================================================================
class D2_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["D2_1"], END["D2_1"]

    def construct(self):
        header = hdr("Vlasov-Poisson")
        self.add(header)
        H = MathTex(r"H(f)", r"=", r"\int\frac{|p|^2}{2m}\,f(q,p)\,dq\,dp", r"+",
                    r"\frac{\epsilon_0}{2}\int|\nabla\varphi(q)|^2\,dq", font_size=42)
        clamp_width(H, 12.0)
        H.move_to([0, 0.8, 0])
        hl = note("the Hamiltonian: the total energy", 24, GREY_B).move_to([0, 2.0, 0])
        self.at(25, FadeIn(hl), Write(H), run_time=1.2)
        self.callout(26, H[2], "kinetic energy of the particles", BLUE, pos=[-2.5, -0.7, 0])
        self.callout(26, H[4], "energy stored in the electric field", GREEN,
                     pos=[3.0, -0.7, 0], f=0.5)
        self.finish()


# ==========================================================================
# D3 -- decorated particles  (cues 27-32)
# ==========================================================================
class D3(SyncedScene):
    AUDIO_START, AUDIO_END = START["D3"], END["D3"]

    def construct(self):
        header = hdr("Decorated Particles")
        # cue 27: Scovel-Weinstein: markers are replaced by decorated particles
        self.at(27, Write(header), run_time=0.6)
        ax = phase_axes([0, -0.2], w=9.0, h=4.2)
        xs = np.linspace(-2.4, 2.4, 6)
        ys = [0.5 * math.sin(1.3 * x) + 0.2 for x in xs]
        dts = VGroup(*[dot_at(ax, x, y, WHITE, 0.09) for x, y in zip(xs, ys)])
        rng = np.random.default_rng(5)
        blobs = VGroup()
        for i, (x, y) in enumerate(zip(xs, ys)):
            M = [[0.10 + 0.04 * (i % 3), 0.04], [0.04, 0.05 + 0.02 * (i % 2)]]
            blobs.add(cov_ellipse(ax, M, (x, y), scale=1.5, color=C_QUAD))
        lt = note("standard PIC: marker particles", 24, GREY_B).move_to([0, 2.2, 0])
        self.sync(CUES[27].start + 0.9)
        self.play(Create(ax), FadeIn(ax.q_lab), FadeIn(ax.p_lab), FadeIn(dts, lag_ratio=0.1),
                  FadeIn(lt), run_time=1.0)
        lt2 = note("Scovel-Weinstein: decorated particles", 24, C_QUAD).move_to([0, 2.2, 0])
        self.frac(27, 0.65, *[ReplacementTransform(d, b) for d, b in zip(dts, blobs)],
                  Transform(lt, lt2), run_time=1.2)

        # cue 28: each carries moment degrees of freedom from a local expansion of f
        e0 = blobs[2]
        lab = note("extra moment degrees of freedom:\na local expansion of the distribution\n"
                   "captures the deformation of phase space", 22, YELLOW).move_to([4.6, -1.7, 0])
        clamp_width(lab, 4.0)
        self.at(28, Indicate(e0, color=YELLOW, scale_factor=1.4), FadeIn(lab), run_time=1.2)

        # cue 29: a marker is a point; a decorated particle is a blob plus extra numbers
        self.at(29, *bye(ax, ax.q_lab, ax.p_lab, blobs, lt, lab), run_time=0.5)
        axl = phase_axes([-3.6, -0.2], w=5.4, h=3.6)
        axr = phase_axes([3.6, -0.2], w=5.4, h=3.6)
        pt = dot_at(axl, 0, 0, WHITE, 0.1)
        bl = cov_ellipse(axr, [[0.9, 0.35], [0.35, 0.5]], (0, 0), color=C_QUAD)
        base = dot_at(axr, 0, 0, C_BASE, 0.08)
        dip = arrow_ax(axr, (0, 0), (-0.3, 0.25), C_DIP)
        lt_ = note("marker: a single point", 24, WHITE).next_to(axl, UP, buff=0.25)
        rt_ = note("decorated particle: a small blob", 24, C_QUAD).next_to(axr, UP, buff=0.25)
        extra = note("+ a few extra numbers (moments)\nsaying how it is spread and deformed", 22,
                     YELLOW).next_to(axr, DOWN, buff=0.2)
        clamp_width(extra, 6.4)
        self.sync(CUES[29].start + 0.6)
        self.play(Create(axl), Create(axr), FadeIn(axl.q_lab), FadeIn(axl.p_lab),
                  FadeIn(axr.q_lab), FadeIn(axr.p_lab), FadeIn(lt_), FadeIn(rt_), run_time=0.9)
        self.play(FadeIn(pt, scale=2.0), run_time=0.4)
        self.frac(29, 0.3, FadeIn(bl), FadeIn(base), run_time=0.7)
        self.frac(29, 0.55, GrowArrow(dip), FadeIn(extra), run_time=0.8)

        # cue 30: only the weight kept -> reduces to a marker
        k1 = chip("only the lowest moment (the weight):  k = 1", C_W, 24, fill=0.08)
        k1.move_to([0, -2.85, 0])
        self.at(30, FadeOut(dip), FadeOut(extra), bl.animate.scale(0.06, about_point=axr.c2p(0, 0)),
                FadeIn(k1), run_time=1.0)
        eqn = note("= a marker particle", 24, WHITE).next_to(k1, RIGHT, buff=0.3)
        self.frac(30, 0.6, FadeIn(eqn), run_time=0.5)

        # cue 31: finite-dimensional Hamiltonian system, no artificial dissipation
        # (the narration says "canonical"; the bracket for k >= 2 is the non-canonical one derived later)
        self.at(31, *bye(axl, axr, axl.q_lab, axl.p_lab, axr.q_lab, axr.p_lab, pt, bl, base,
                         lt_, rt_, k1, eqn), run_time=0.5)
        c1 = chip("finite-dimensional Hamiltonian system", BLUE, 30, fill=0.08)
        c2 = chip("(non-canonical bracket, derived later)", GREY_B, 22)
        c3 = chip("moments evolve without artificial dissipation", GREEN, 30, fill=0.08)
        col = VGroup(c1, c2, c3).arrange(DOWN, buff=0.45).move_to([0, 0.3, 0])
        self.play(FadeIn(c1, shift=UP * 0.2), FadeIn(c2), run_time=0.7)
        self.frac(31, 0.5, FadeIn(c3, shift=UP * 0.2), run_time=0.8)

        # cue 32: unbounded domain first, periodic box later
        self.at(32, *bye(col), run_time=0.5)
        u = chip("first: unbounded spatial domain (all of space)", C_BASE, 28, fill=0.08)
        pbox = chip("later, in the discretization section: a periodic box", C_QUAD, 28, fill=0.08)
        two = VGroup(u, pbox).arrange(DOWN, buff=0.9).move_to([0, 0.3, 0])
        arr = Arrow(u.get_bottom(), pbox.get_top(), buff=0.12, color=WHITE)
        self.play(FadeIn(u, shift=UP * 0.2), run_time=0.6)
        self.frac(32, 0.5, GrowArrow(arr), FadeIn(pbox, shift=UP * 0.2), run_time=0.8)
        self.snap("decorated")
        self.finish()


# ==========================================================================
# D3_1 -- Klimontovich form, shape function, PIC operators  (cues 33-42)
# ==========================================================================
class D3_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["D3_1"], END["D3_1"]

    def construct(self):
        header = hdr("Klimontovich Form")
        # cue 33: write f in Klimontovich form
        self.at(33, Write(header), run_time=0.6)
        fk = MathTex(r"f(q,p)=", r"\sum_{A=1}^{N_{\rm PIC}}", r"\ps_A", r"\,\delta(q-Q_A)\,\delta(p-P_A)",
                     font_size=44)
        fk[2].set_color(C_W)
        fk[3].set_color(C_F)
        fk.move_to([0, 1.5, 0])
        clamp_width(fk, 11.6)
        self.sync(CUES[33].start + 0.9)
        self.play(Write(fk), run_time=1.6)
        # cue 34-35: position, momentum, location in phase space, weight
        self.callout(34, fk[3], "each marker carries a position Q_A and a momentum P_A",
                     C_F, pos=[0, 0.2, 0])
        self.callout(35, fk[3], "together: its location in phase space", C_F, pos=[0, 0.2, 0])
        self.callout(35, fk[2], "as well as a weight", C_W, pos=[0, 0.2, 0], f=0.55)

        # cue 36: the deltas pin each marker to a point -> sum of weighted spikes
        ax = phase_axes([0, -1.45], w=7.4, h=2.5, xr=3.0, yr=1.4)
        pts = [(-2.0, 0.3, 0.07), (-0.8, -0.6, 0.12), (0.4, 0.5, 0.16), (1.4, -0.2, 0.09),
               (2.3, 0.7, 0.13)]
        dts = VGroup(*[dot_at(ax, x, y, C_W, r) for x, y, r in pts])
        stems = VGroup(*[DashedLine(ax.c2p(x, y), ax.c2p(x, -1.4), color=GREY_B, stroke_width=1.5)
                         for x, y, r in pts])
        self.at(36, *self.co_out())
        self.play(Create(ax), FadeIn(ax.q_lab), FadeIn(ax.p_lab), run_time=0.7)
        self.play(FadeIn(dts, lag_ratio=0.15), FadeIn(stems), run_time=0.9)
        sp = note("a sum of weighted spikes, one per marker (dot size = weight)", 22, C_W)
        sp.move_to([0, 0.35, 0])
        self.frac(36, 0.55, FadeIn(sp), run_time=0.5)

        # cue 37-38: charge density of one marker
        self.at(37, *bye(fk, ax, ax.q_lab, ax.p_lab, dts, stems, sp), run_time=0.5)
        rho = MathTex(r"\rho_A(q)=", r"e", r"\,\ps_A", r"\,\delta(q-Q_A)", font_size=44)
        rho[2].set_color(C_W)
        rho[3].set_color(C_F)
        rho.move_to([-2.2, 0.2, 0])
        ax1 = Axes(x_range=[-2, 2, 1], y_range=[0, 2, 1], x_length=4.6, y_length=2.2,
                   axis_config={"include_tip": False, "include_numbers": False, "stroke_width": 2,
                                "color": GREY_B}).move_to([4.0, -0.2, 0])
        spike = Arrow(ax1.c2p(0, 0), ax1.c2p(0, 1.7), buff=0, color=C_W, stroke_width=7)
        sq = tex(r"q", 26, GREY_B).next_to(ax1.x_axis.get_end(), DOWN, buff=0.1)
        sQ = tex(r"Q_A", 26, GREY_B).next_to(ax1.c2p(0, 0), DOWN, buff=0.12)
        self.sync(CUES[37].start + 0.3)
        self.play(Write(rho), Create(ax1), FadeIn(sq), FadeIn(sQ), run_time=1.2)
        self.frac(37, 0.55, GrowArrow(spike), run_time=0.6)
        d = note("the charge times its weight, concentrated at its position", 24, YELLOW)
        d.move_to([0, -2.3, 0])
        self.at(38, FadeIn(d), run_time=0.5)

        # cue 39-40: shape function smooths it; recovers delta when it shrinks
        w = ValueTracker(0.01)
        def bump():
            ww = w.get_value()
            amp = min(1.75, 0.065 / max(ww, 1e-3))
            f = lambda x: amp * (math.cos(math.pi * x / (2 * ww)) ** 2 if abs(x) < ww else 0.0)
            return ax1.plot(f, x_range=[-1.9, 1.9, 0.01], color=C_PHI, stroke_width=5,
                            use_smoothing=False)
        bm = always_redraw(bump)
        rho2 = MathTex(r"\rho_A(q)=", r"e", r"\,\ps_A", r"\,S_h(q-Q_A)", font_size=44)
        rho2[2].set_color(C_W)
        rho2[3].set_color(C_PHI)
        rho2.move_to([-2.2, 0.2, 0])
        self.at(39, FadeOut(spike), FadeOut(d), FadeIn(bm), TransformMatchingTex(rho, rho2),
                w.animate.set_value(1.05), run_time=1.6)
        s1 = note("S_h: a compactly supported shape function: smooths the charge deposition", 22,
                  C_PHI)
        s1.move_to([0, -2.3, 0])
        clamp_width(s1, 12.4)
        self.frac(39, 0.5, FadeIn(s1), run_time=0.5)
        s2 = note("when S_h shrinks to a delta we recover the delta ansatz", 22, YELLOW)
        s2.move_to([0, -2.3, 0])
        self.at(40, FadeOut(s1), FadeIn(s2), w.animate.set_value(0.04), run_time=2.0)

        # cue 41: deposit on a spatial mesh
        self.at(41, *bye(rho2, ax1, sq, sQ, s2), run_time=0.5)
        bm.clear_updaters()
        self.remove(bm)
        nodes = 11
        heights = [max(0.0, math.cos(math.pi * (i - 5.0) / 4.0) ** 2) if abs(i - 5) < 2 else 0.0
                   for i in range(nodes)]
        base_line = Line([-5.5, -0.6, 0], [5.5, -0.6, 0], color=GREY_B, stroke_width=2)
        ticks = VGroup(*[Line([-5.0 + i, -0.7, 0], [-5.0 + i, -0.5, 0], color=GREY_B)
                         for i in range(nodes)])
        bars = VGroup(*[Rectangle(width=0.5, height=max(0.02, 1.6 * h), color=C_PHI,
                                  fill_color=C_PHI, fill_opacity=0.5, stroke_width=2)
                        .move_to([-5.0 + i, -0.6 + max(0.02, 1.6 * h) / 2, 0])
                        for i, h in enumerate(heights)])
        cap = note("the particle charge is deposited onto a spatial mesh", 24, C_PHI).move_to([0, 1.6, 0])
        self.play(Create(base_line), FadeIn(ticks), FadeIn(cap), run_time=0.6)
        self.play(LaggedStart(*[GrowFromEdge(b, DOWN) for b in bars], lag_ratio=0.1), run_time=1.0)

        # cue 42: abstract operators: particles -> data -> field
        self.at(42, *bye(base_line, ticks, bars, cap), run_time=0.5)
        ps = [("particle data\n(positions, momenta,\nweights)", C_F), ("charge\non the mesh", C_PHI),
              ("potential\n(solved numerically)", C_PHI), ("field at\nthe particles", RED)]
        cs = VGroup(*[card(t, c, 20, 2.3) for t, c in ps]).arrange(RIGHT, buff=1.0).move_to([0, 0.4, 0])
        clamp_width(cs, 12.6)
        ar = VGroup(*[Arrow(cs[i].get_right(), cs[i + 1].get_left(), buff=0.06, color=WHITE,
                            stroke_width=4) for i in range(3)])
        al = [note("deposit", 18, YELLOW), note("solve", 18, YELLOW), note("evaluate", 18, YELLOW)]
        for a_, l in zip(ar, al):
            l.move_to([a_.get_center()[0], cs.get_top()[1] + 0.3, 0])
        self.sync(CUES[42].start + 0.7)
        self.play(LaggedStart(*[FadeIn(c, shift=UP * 0.15) for c in cs], lag_ratio=0.4),
                  run_time=1.8)
        self.frac(42, 0.3, *[GrowArrow(a) for a in ar], *[FadeIn(l) for l in al], run_time=0.9)
        ab = note("viewed abstractly as operators: no particular discretization is assumed", 24,
                  YELLOW).move_to([0, -1.6, 0])
        self.frac(42, 0.6, FadeIn(ab), run_time=0.6)
        self.snap("pic")
        self.finish()


# ==========================================================================
# D4 -- observables and the Lie-Poisson bracket  (cues 43-53)
# ==========================================================================
class D4(SyncedScene):
    AUDIO_START, AUDIO_END = START["D4"], END["D4"]

    def construct(self):
        header = hdr("Lie-Poisson Structure")
        # cue 43: the model underlying standard PIC comes from the Hamiltonian formulation
        self.at(43, Write(header), run_time=0.6)
        a = chip("Vlasov-Poisson", C_F, 28, fill=0.08)
        b = chip("Hamiltonian formulation", YELLOW, 28, fill=0.08)
        c = chip("continuous-time model underlying standard PIC", BLUE, 28, fill=0.08)
        col = VGroup(a, b, c).arrange(DOWN, buff=0.6).move_to([0, 0.3, 0])
        ars = VGroup(Arrow(a.get_bottom(), b.get_top(), buff=0.08, color=WHITE),
                     Arrow(b.get_bottom(), c.get_top(), buff=0.08, color=WHITE))
        self.sync(CUES[43].start + 0.8)
        self.play(FadeIn(a, shift=UP * 0.15), run_time=0.5)
        self.frac(43, 0.4, GrowArrow(ars[0]), FadeIn(b, shift=UP * 0.15), run_time=0.7)
        self.frac(43, 0.7, GrowArrow(ars[1]), FadeIn(c, shift=UP * 0.15), run_time=0.7)

        # cue 44: observables are smooth functions of position and momentum
        g = MathTex(r"\mathfrak g=C^\infty(\mathbb R^{2d})", font_size=48).move_to([-3.6, 1.5, 0])
        gl = note("observables: smooth functions of position and momentum", 24, YELLOW)
        gl.next_to(g, RIGHT, buff=0.5)
        self.at(44, *bye(col, ars), run_time=0.4)
        self.play(Write(g), FadeIn(gl), run_time=1.0)
        # cue 45: the canonical bracket says how two observables evolve against each other
        cb = MathTex(r"\can{h_1}{h_2}=\nabla_q h_1\cdot\nabla_p h_2-\nabla_q h_2\cdot\nabla_p h_1",
                     font_size=42)
        clamp_width(cb, 11.8)
        cb.move_to([0, 0.1, 0])
        cl = note("the canonical bracket: how two observables evolve against each other", 22, BLUE)
        cl.move_to([0, -0.8, 0])
        self.at(45, Write(cb), FadeIn(cl), run_time=1.4)
        # cue 46: the Lie-Poisson construction lifts it to functionals of f
        lp = chip("Lie-Poisson construction: lift this bracket to functionals of f", C_F, 26, fill=0.1)
        lp.move_to([0, -1.9, 0])
        self.at(46, FadeIn(lp, shift=UP * 0.15), run_time=0.7)
        # cue 47: g with the canonical bracket is a Lie algebra
        self.callout(47, g, "with the canonical bracket, the observables form a Lie algebra", GREEN,
                     pos=[0, 2.45, 0], size=22)

        # cue 48: the dual of the algebra is the space of distributions; they pair by integration
        self.at(48, *self.co_out(), *bye(g, gl, cb, cl, lp), run_time=0.5)
        L = card("observables  h in g", C_BASE, 26, 4.2).move_to([-4.0, 1.4, 0])
        R = card("distributions  f in g*", C_F, 26, 4.2).move_to([4.0, 1.4, 0])
        dl = Arrow(L.get_right(), R.get_left(), buff=0.12, color=WHITE)
        dll = note("dual", 22, YELLOW).next_to(dl, UP, buff=0.1)
        pr = MathTex(r"\pair{f}{h}=\int f(q,p)\,h(q,p)\,dq\,dp", font_size=44).move_to([0, -0.5, 0])
        prn = note("the integral pairing", 22, YELLOW).move_to([0, -1.5, 0])
        self.sync(CUES[48].start + 0.5)
        self.play(FadeIn(L), FadeIn(R), GrowArrow(dl), FadeIn(dll), run_time=0.9)
        self.frac(48, 0.4, Write(pr), FadeIn(prn), run_time=1.2)

        # cue 49: Lie-Poisson bracket
        self.at(49, *bye(L, R, dl, dll, pr, prn), run_time=0.5)
        LP = MathTex(r"\{F,G\}(f)=", r"\int", r"f", r"\,\Bigl\{\frac{\delta F}{\delta f},\frac{\delta G}{\delta f}\Bigr\}_{\rm can}",
                     r"dq\,dp", font_size=44)
        clamp_width(LP, 11.8)
        LP.move_to([0, 1.5, 0])
        self.sync(CUES[49].start + 0.7)
        self.play(Write(LP), run_time=1.6)
        # cue 50-51: functional derivative
        fd = MathTex(r"\frac{d}{d\epsilon}\Big|_{\epsilon=0}F(f+\epsilon\,\delta f)=\int\frac{\delta F}{\delta f}\,\delta f\;dq\,dp",
                     font_size=40)
        clamp_width(fd, 11.8)
        fd.move_to([0, -0.2, 0])
        fdn = note("functional derivative: how F changes when we nudge f a little", 22, GREEN)
        fdn.move_to([0, -1.1, 0])
        self.at(50, FadeIn(fdn), run_time=0.6)
        self.at(51, Write(fd), run_time=1.0)
        # cue 52: in words: built from the canonical bracket of the functional derivatives, weighted by f
        self.callout(52, LP[3], "the canonical bracket of the functional derivatives ...", BLUE,
                     pos=[0, -2.1, 0])
        self.callout(52, LP[2], "... weighted by the distribution function itself", C_F,
                     pos=[0, -2.1, 0], f=0.55)
        # cue 53: Hamilton's equation recovers weak Vlasov-Poisson
        he = MathTex(r"\dot F=\{F,H\}", r"\ \Longleftrightarrow\ ", r"\text{Vlasov--Poisson (weak form)}",
                     font_size=40)
        he[2].set_color(C_F)
        he.move_to([0, -2.1, 0])
        self.at(53, *self.co_out(), Write(he), run_time=1.2)
        self.snap("lp")
        self.finish()


# ==========================================================================
# D4_1 -- Klimontovich Poisson map, particle bracket, H_PIC  (cues 54-60)
# ==========================================================================
class D4_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["D4_1"], END["D4_1"]

    def construct(self):
        header = hdr("Klimontovich Poisson Map")
        self.add(header)
        # cue 54: collect all marker states: the Klimontovich map
        G0 = MathTex(r"\Gamma_0:\ \zeta\ \longmapsto\ \sum_{A=1}^{N_{\rm PIC}}\ps_A\,\delta(q-Q_A)\,\delta(p-P_A)",
                     font_size=42)
        clamp_width(G0, 11.8)
        G0.move_to([0, 1.7, 0])
        self.at(54, Write(G0), run_time=1.8)
        # cue 55: from weighted multi-particle states to distributions
        L = card("weighted multi-particle\nstates  zeta", C_BASE, 24, 4.0).move_to([-4.3, -0.2, 0])
        R = card("distribution\nfunctions  f", C_F, 24, 4.0).move_to([4.3, -0.2, 0])
        ar = Arrow(L.get_right(), R.get_left(), buff=0.12, color=WHITE, stroke_width=5)
        arl = MathTex(r"\Gamma_0", font_size=38).next_to(ar, UP, buff=0.1)
        self.at(55, FadeIn(L), GrowArrow(ar), FadeIn(arl), FadeIn(R), run_time=1.2)
        # cue 56: a Poisson map carries the bracket of one space onto the other
        bl = tex(r"\{\cdot,\cdot\}_{\rm PIC}", 36, C_BASE).next_to(L, DOWN, buff=0.3)
        br = note("Lie-Poisson bracket", 24, C_F).next_to(R, DOWN, buff=0.35)
        both = Arrow(bl.get_right() + RIGHT * 0.2, br.get_left() + LEFT * 0.2, buff=0, color=YELLOW,
                     stroke_width=4)
        dyn = note("the dynamics of the particles is carried onto the dynamics of the distribution",
                   22, YELLOW).move_to([0, -2.4, 0])
        self.at(56, FadeIn(bl), run_time=0.5)
        self.frac(56, 0.3, GrowArrow(both), run_time=0.6)
        self.frac(56, 0.5, FadeIn(dyn), run_time=0.7)
        # cue 57: the space of distributions carries the Lie-Poisson bracket from before
        self.at(57, Indicate(br, color=YELLOW, scale_factor=1.15), FadeIn(br), run_time=0.8)

        # cue 58: the particle bracket; each weight is a Casimir
        self.at(58, *bye(G0, L, R, ar, arl, bl, br, both, dyn), run_time=0.5)
        pb = MathTex(r"\{\mathcal F,\mathcal G\}_{\rm PIC}=\sum_{A}", r"\frac{1}{\ps_A}",
                     r"\bigl(\nabla_{Q_A}\mathcal F\cdot\nabla_{P_A}\mathcal G-\nabla_{Q_A}\mathcal G\cdot\nabla_{P_A}\mathcal F\bigr)",
                     font_size=40)
        clamp_width(pb, 12.0)
        pb.move_to([0, 1.5, 0])
        pb[1].set_color(C_W)
        cas = MathTex(r"\{\ps_A,\mathcal G\}_{\rm PIC}=0\quad\forall\,\mathcal G\ \Longrightarrow\ \ps_A\ \text{constant in time}",
                      font_size=38)
        cas[0].set_color(C_W)
        clamp_width(cas, 12.0)
        cas.move_to([0, -0.2, 0])
        cn = note("each weight is a Casimir: it commutes with everything", 22, C_W).move_to([0, -1.2, 0])
        self.sync(CUES[58].start + 0.1)
        self.play(Write(pb), run_time=1.5)
        self.frac(58, 0.35, Write(cas), FadeIn(cn), run_time=1.5)
        # cue 59-60: composing H with the map gives the particle Hamiltonian
        self.at(59, *bye(pb, cas, cn), run_time=0.5)
        Hp = MathTex(r"H_{\rm PIC}(\zeta)=", r"\sum_{A}\ps_A\frac{|P_A|^2}{2m}", r"+",
                     r"\frac{\epsilon_0}{2}\int|\nabla\varphi(q)|^2\,dq", font_size=44)
        clamp_width(Hp, 12.0)
        Hp.move_to([0, 1.2, 0])
        hn = note("H composed with the particle map", 22, GREY_B).move_to([0, 2.15, 0])
        self.sync(CUES[59].start + 0.4)
        self.play(FadeIn(hn), Write(Hp), run_time=1.6)
        self.callout(60, Hp[3], "the potential phi is regarded as a function of the particle states",
                     C_PHI, pos=[0, -0.4, 0], f=0.1)
        self.snap("pic_map")
        self.finish()


# ==========================================================================
# D4_2 -- allowed potentials, weak Poisson, Coulomb vs smoothed  (cues 61-66)
# ==========================================================================
class D4_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["D4_2"], END["D4_2"]

    def construct(self):
        header = hdr("The Smoothed Field")
        # cue 61: subspace E of allowed potentials: e.g. a finite element basis
        self.at(61, Write(header), run_time=0.6)
        nodes = 6
        ax = Axes(x_range=[0, nodes - 1, 1], y_range=[0, 1.2, 1], x_length=7.0, y_length=2.4,
                  axis_config={"include_tip": False, "include_numbers": False, "stroke_width": 2,
                               "color": GREY_B}).move_to([0, 0.7, 0])
        cols = [BLUE, TEAL, GREEN, YELLOW, ORANGE, RED]
        hats = VGroup(*[ax.plot(lambda x, i=i: max(0.0, 1 - abs(x - i)), x_range=[max(0, i - 1), min(nodes - 1, i + 1)],
                                color=cols[i], stroke_width=5) for i in range(nodes)])
        E = tex(r"\mathcal E=\mathrm{span}\{\text{basis functions}\}", 38, YELLOW).move_to([0, 2.15, 0])
        self.sync(CUES[61].start + 0.5)
        self.play(Create(ax), LaggedStart(*[Create(h) for h in hats], lag_ratio=0.2), run_time=1.6)
        self.play(Write(E), run_time=0.8)
        eN = note("our choice of discretization of the potential, e.g. a finite element basis:\n"
                  "the set of potentials the solver is allowed to produce", 22, GREY_B).move_to([0, -1.5, 0])
        self.frac(61, 0.45, FadeIn(eN), run_time=0.7)
        # cue 62: the potential is the element of E such that ...
        self.at(62, *bye(ax, hats, E, eN), run_time=0.5)
        wk = MathTex(r"\forall v\in\mathcal E:\quad", r"\epsilon_0\,\pair{\nabla\varphi}{\nabla v}", r"=",
                     r"\Bigl\langle e\Bigl(\sum_{A}\ps_A\,S_h(q-Q_A)-n_0\Bigr),\,v\Bigr\rangle", font_size=38)
        clamp_width(wk, 12.4)
        wk.move_to([0, 1.2, 0])
        self.sync(CUES[62].start + 0.4)
        self.play(Write(wk), run_time=2.2)
        # cue 63: angle brackets = the usual integration pairing
        self.callout(63, wk[1], "angle brackets: the usual integration pairing", YELLOW,
                     pos=[0, -0.3, 0], f=0.0)
        # cue 64: E = everything, S_h = delta -> Coulomb
        self.callout(64, None, None, f=0.0)
        c64 = chip("E = everything,  S_h = delta   =>   the usual Coulomb potential of each particle",
                   C_PHI, 24, fill=0.08).move_to([0, -0.5, 0])
        clamp_width(c64, 12.4)
        self.play(FadeIn(c64, shift=UP * 0.15), run_time=0.6)
        # cue 65: otherwise it smooths the Coulomb potential: projection onto E and smearing by S_h
        self.at(65, *bye(c64), run_time=0.4)
        ax2 = Axes(x_range=[-3, 3, 1], y_range=[0, 3.2, 1], x_length=5.4, y_length=2.4,
                   axis_config={"include_tip": False, "include_numbers": False, "stroke_width": 2,
                                "color": GREY_B}).move_to([-3.4, -1.55, 0])
        sig = 0.9
        coul = ax2.plot(lambda x: abs(x), x_range=[-3, 3, 0.01], color=RED, stroke_width=4)
        smooth = ax2.plot(lambda x: x * math.erf(x / (sig * math.sqrt(2)))
                          + sig * math.sqrt(2 / math.pi) * math.exp(-x * x / (2 * sig * sig)),
                          x_range=[-3, 3, 0.01], color=C_PHI, stroke_width=4)
        l1 = note("1D point-charge potential (cusp)", 18, RED).next_to(ax2, UP, buff=0.05).shift(LEFT * 0.4)
        l2 = note("Gaussian S_h: smoothed", 18, C_PHI).next_to(ax2.c2p(0, 0.2), RIGHT, buff=1.5)
        r1 = chip("projecting onto the subspace E", C_BASE, 22, fill=0.08)
        r2 = chip("smearing the singular charge with S_h", C_F, 22, fill=0.08)
        rr = VGroup(r1, r2).arrange(DOWN, buff=0.3).move_to([3.5, -1.4, 0])
        self.sync(CUES[65].start + 0.4)
        self.play(Create(ax2), Create(coul), FadeIn(l1), run_time=0.9)
        self.frac(65, 0.3, Create(smooth), FadeIn(l2), run_time=0.9)
        self.frac(65, 0.45, FadeIn(r1, shift=LEFT * 0.2), run_time=0.5)
        self.frac(65, 0.65, FadeIn(r2, shift=LEFT * 0.2), run_time=0.5)
        # cue 66: many PIC codes just use a delta
        self.at(66, *bye(ax2, coul, smooth, l1, l2, rr, wk), run_time=0.5)
        m1 = chip("many PIC implementations simply use a delta", GREY_B, 28).move_to([0, 1.0, 0])
        m2 = card("the potential is whatever solves Poisson's equation inside E,\n"
                  "sourced by the possibly smeared charge of the particles", C_PHI, 24, 11.0)
        m2.move_to([0, -0.7, 0])
        self.play(FadeIn(m1, shift=UP * 0.15), run_time=0.6)
        self.frac(66, 0.4, FadeIn(m2, shift=UP * 0.15), run_time=0.8)
        self.snap("smoothed")
        self.finish()


# ==========================================================================
# D4_3 -- PIC equations of motion, collectivization  (cues 67-73)
# ==========================================================================
class D4_3(SyncedScene):
    AUDIO_START, AUDIO_END = START["D4_3"], END["D4_3"]

    def construct(self):
        header = hdr("Collectivization")
        # cue 67-68: Hamilton's equations reduce to N-body-like equations with the smoothed potential
        self.at(67, Write(header), run_time=0.6)
        em = MathTex(r"\dot Q_A=", r"\frac{P_A}{m}", r",\qquad", r"\dot P_A=", r"-e\,\nabla\varphi(Q_A)",
                     font_size=48)
        em.move_to([0, 1.3, 0])
        self.sync(CUES[67].start + 0.8)
        self.play(Write(em), run_time=1.6)
        nb = note("resembles the electrostatic N-body equations of motion ...", 24, GREY_B).move_to([0, 0.0, 0])
        self.frac(67, 0.7, FadeIn(nb), run_time=0.6)
        sm = note("... but with the smoothed potential just described", 24, C_PHI).move_to([0, -0.55, 0])
        self.at(68, FadeIn(sm), run_time=0.6)
        # cue 69: each marker moves with p/m and is pushed by the force from the smooth field
        self.callout(69, em[1], "moves with its velocity: momentum over mass", BLUE, pos=[0, -1.6, 0])
        self.callout(69, em[4], "pushed by the force from the smooth field", RED, pos=[0, -1.6, 0], f=0.5)
        # cue 70-71: Guillemin-Sternberg collectivization
        self.at(70, *self.co_out(), *bye(em, nb, sm), run_time=0.5)
        zt = card("particle trajectory\nzeta(t)", C_BASE, 26, 3.8).move_to([-4.2, 1.2, 0])
        ft = card("image under the\nPoisson map:  f(t)", C_F, 26, 3.8).move_to([0.2, 1.2, 0])
        ex = card("singular but EXACT solution of the\nmodified Vlasov-Poisson system", GREEN, 26, 5.6)
        ex.move_to([0.2, -1, 0])
        a1 = Arrow(zt.get_right(), ft.get_left(), buff=0.1, color=WHITE)
        a1l = MathTex(r"\Gamma_0", font_size=34).next_to(a1, UP, buff=0.08)
        a2 = Arrow(ft.get_bottom(),ex.get_top(),buff=0.1,color=WHITE)
        gs = note("Guillemin-Sternberg collectivization", 24, YELLOW).move_to([0, 2.35, 0])
        self.sync(CUES[70].start + 0.6)
        self.play(FadeIn(zt), FadeIn(gs), run_time=0.7)
        self.frac(70, 0.35, GrowArrow(a1), FadeIn(a1l), FadeIn(ft), run_time=0.8)
        self.frac(70, 0.65, GrowArrow(a2), FadeIn(ex), run_time=0.8)
        mp = MathTex(r"\forall v\in\mathcal E:\ \epsilon_0\pair{\nabla\varphi}{\nabla v}=\pair{\rho}{v},\qquad",
                     r"\rho(q)=e\!\int\!\!\Bigl(\int f(\bar q,p)\,S_h(q-\bar q)\,d\bar q\Bigr)dp-e\,n_0(q)",
                     font_size=34)
        clamp_width(mp, 12.4)
        mp.move_to([0, -2.5, 0])
        self.at(71, Write(mp), run_time=2.0)
        # cue 72-73: the shape function need not shrink; exact, if spiky, solution
        self.at(72, *bye(zt, ft, ex, a1, a1l, a2, gs, mp), run_time=0.5)
        sn = card("S_h need not shrink to a delta, even with infinitely many particles", YELLOW, 26, 11.4)
        sn.move_to([0, 1.2, 0])
        self.play(FadeIn(sn, shift=UP * 0.15), run_time=0.7)
        ap = card("the particles are NOT an approximation to a solution of this smooth system:\n"
                  "they are an exact, if spiky, solution of it", GREEN, 28, 11.8).move_to([0, -1.4, 0])
        self.at(73, FadeIn(ap, shift=UP * 0.15), run_time=0.9)
        self.snap("collectivization")
        self.finish()


# ==========================================================================
# D5 -- limitation of markers, g = b + s, Heisenberg group  (cues 74-82)
# ==========================================================================
class D5(SyncedScene):
    AUDIO_START, AUDIO_END = START["D5"], END["D5"]

    def construct(self):
        header = hdr("Scovel-Weinstein Moments")
        # cue 74-75: the marker ansatz knows nothing about the local phase-space gradient
        self.at(74, Write(header), run_time=0.6)
        ax = phase_axes([-3.2, -0.5], w=5.6, h=3.6)
        rng = np.random.default_rng(2)
        haze = VGroup(*[cov_ellipse(ax, [[0.8 - 0.25 * j, 0.2], [0.2, 0.5 + 0.1 * j]], (0, 0),
                                    scale=1.0 + 0.45 * j, color=C_F, fill=0.06, sw=1.5)
                        for j in range(3)])
        mk = dot_at(ax, 0, 0, WHITE, 0.1)
        q1 = note("local phase-space gradient?", 22, YELLOW).move_to([-3.2, 2.0, 0])
        self.sync(CUES[74].start + 0.6)
        self.play(Create(ax), FadeIn(ax.q_lab), FadeIn(ax.p_lab), FadeIn(haze), FadeIn(mk), run_time=1.0)
        self.frac(74, 0.45, FadeIn(q1), run_time=0.5)
        k = card("a marker is a single point:\nit knows nothing about how the plasma\nvaries in its own neighbourhood",
                 GREY_B, 24, 5.8).move_to([3.7, -0.3, 0])
        self.at(75, FadeIn(k, shift=LEFT * 0.2), run_time=0.8)
        # cue 76: equip each particle with extra moment variables, respecting the Lie-Poisson structure
        blob = cov_ellipse(ax, [[0.9, 0.35], [0.35, 0.5]], (0, 0), color=C_QUAD, fill=0.3)
        dip = arrow_ax(ax, (0, 0), (-0.3, 0.25), C_DIP)
        k2 = card("equip each particle with extra moment variables,\nrespecting the Lie-Poisson structure of Vlasov-Poisson",
                  C_QUAD, 22, 5.8).move_to([3.7, -0.3, 0])
        self.at(76, FadeOut(k), FadeOut(q1), FadeOut(haze), FadeIn(blob), GrowArrow(dip),
                FadeIn(k2, shift=LEFT * 0.2), run_time=1.2)

        # cue 77-79: g = b + s
        self.at(77, *bye(ax, ax.q_lab, ax.p_lab, mk, blob, dip, k2), run_time=0.5)
        gs = MathTex(r"\mathfrak g", r"=", r"\mathfrak b", r"+", r"\mathfrak s", font_size=64)
        gs[2].set_color(C_BASE)
        gs[4].set_color(C_QUAD)
        gs.move_to([0, 1.7, 0])
        bn = card("affine functions of (q, p):\nconstants and linear functions", C_BASE, 24, 5.4).move_to([-3.5, -0.2, 0])
        sn = card("functions whose Taylor expansion about\nthe origin begins at quadratic order", C_QUAD, 24, 6.2)
        sn.move_to([3.6, -0.2, 0])
        self.sync(CUES[77].start + 0.5)
        self.play(Write(gs), run_time=1.0)
        self.frac(77, 0.3, FadeIn(bn, shift=UP * 0.15), run_time=0.7)
        self.frac(77, 0.6, FadeIn(sn, shift=UP * 0.15), run_time=0.7)
        # cue 78: the plus sign = vector-space direct sum; both are Lie subalgebras
        t78 = note("the plus sign is the vector-space direct sum;  both pieces are Lie subalgebras", 22, YELLOW)
        t78.move_to([0, -1.5, 0])
        self.at(78, FadeIn(t78), run_time=0.6)
        # cue 79: b moves the particle around; s describes its shape
        mv = note("moves the particle around", 22, C_BASE).next_to(bn, DOWN, buff=0.25)
        sh = note("describes its shape", 22, C_QUAD).next_to(sn, DOWN, buff=0.25)
        self.at(79, FadeOut(t78), FadeIn(mv), run_time=0.5)
        self.frac(79, 0.5, FadeIn(sh), run_time=0.5)

        # cue 80: b is finite-dimensional; its group is the Heisenberg group
        self.at(80, *bye(gs, bn, sn, mv, sh), run_time=0.5)
        hn = card("b is a finite-dimensional Lie algebra: its Lie group is the Heisenberg group\n"
                  "(a position shift, a momentum shift and a phase)", C_BASE, 24, 11.8).move_to([0, 1.5, 0])
        hp = MathTex(r"(Q_1,P_1,\Psi_1)(Q_2,P_2,\Psi_2)=\bigl(Q_1+Q_2,\ P_1+P_2,\ \Psi_1+\Psi_2+\tfrac12(Q_1P_2-Q_2P_1)\bigr)",
                     font_size=36)
        clamp_width(hp, 12.4)
        hp.move_to([0, 0.2, 0])
        self.sync(CUES[80].start + 0.4)
        self.play(FadeIn(hn, shift=UP * 0.15), run_time=0.7)
        self.play(Write(hp), run_time=2.4)
        # cue 81: position/momentum shifts = a translation of phase space
        ax2 = phase_axes([-3.8, -2.2], w=3.8, h=1.6, xr=3.0, yr=1.4)
        b0 = cov_ellipse(ax2, [[0.45, 0.15], [0.15, 0.25]], (-1.2, -0.4), color=C_QUAD)
        b1 = cov_ellipse(ax2, [[0.45, 0.15], [0.15, 0.25]], (1.2, 0.6), color=C_QUAD)
        tr = Arrow(ax2.c2p(-0.5, -0.1), ax2.c2p(0.5, 0.35), buff=0, color=YELLOW, stroke_width=4)
        tn = note("position and momentum shifts:\na translation of phase space", 22, YELLOW)
        tn.move_to([2.4, -2.2, 0])
        self.at(81, FadeIn(ax2), FadeIn(b0), run_time=0.6)
        self.play(GrowArrow(tr), TransformFromCopy(b0, b1), FadeIn(tn), run_time=1.2)
        # cue 82: the phase is classically unobservable; correspondence with affine functions
        af = MathTex(r"f_{(\delta q,\delta p,\delta\psi)}(q,p)=\delta\psi-\delta p\,q+\delta q\,p",
                     font_size=38, color=C_BASE)
        af.move_to([0, -0.6, 0])
        ph = note("the phase is classically unobservable", 22, GREY_B).move_to([0, -1.1, 0])
        self.at(82, FadeIn(ph), run_time=0.5)
        self.frac(82, 0.2, Write(af), run_time=1.6)
        self.snap("heisenberg")
        self.finish()


# ==========================================================================
# D5_1 -- ideal, quotient, dual map  (cues 83-93)
# ==========================================================================
class D5_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["D5_1"], END["D5_1"]

    def construct(self):
        header = hdr("Truncation: the Moment Dictionary")
        # cue 83: for each k, functions whose Taylor expansion begins at order k or higher
        self.at(83, Write(header), run_time=0.6)
        ik = MathTex(r"\mathfrak s_{\ge k}", r"=\{\ \xi\in\mathfrak s\ :\ \xi=O(|z|^k)\ \}", font_size=46)
        ik.move_to([0, 1.7, 0])
        ch = MathTex(r"\mathfrak s=\mathfrak s_{\ge 2}\ \supset\ \mathfrak s_{\ge 3}\ \supset\ \mathfrak s_{\ge 4}\ \supset\ \cdots",
                     font_size=42, color=C_QUAD).move_to([0, 0.3, 0])
        n83 = note("Taylor expansion about the origin begins at order k or higher", 22, GREY_B).move_to([0, -0.7, 0])
        self.sync(CUES[83].start + 0.6)
        self.play(Write(ik), run_time=1.4)
        self.frac(83, 0.45, FadeIn(n83), Write(ch), run_time=1.4)
        # cue 84: for k >= 2 an ideal in s, but not in the full algebra g
        i1 = chip("an ideal inside the shape piece  s", C_OK, 26, fill=0.08)
        i2 = chip("not an ideal in the full algebra  g", C_BAD, 26, fill=0.08)
        i1.move_to([-3.3, -1.8, 0])
        i2.move_to([3.4, -1.8, 0])
        self.at(84, FadeIn(i1, shift=UP * 0.15), run_time=0.6)
        self.frac(84, 0.5, FadeIn(i2, shift=UP * 0.15), run_time=0.6)
        # cue 85-86: quotient = polynomials of degree 2 .. k-1; inherits the Lie algebra structure
        self.at(85, *bye(i1, i2, ch, n83), run_time=0.5)
        qt = MathTex(r"\mathfrak s_k=\mathfrak s\,/\,\mathfrak s_{\ge k}", font_size=50, color=YELLOW)
        qt.move_to([0, 0.5, 0])
        qn = note("phase-space polynomials of degree greater than 1 and less than k;\n"
                  "the quotient inherits a Lie algebra structure", 24, GREY_B).move_to([0, -0.7, 0])
        self.sync(CUES[85].start + 0.4)
        self.play(Write(qt), run_time=1.0)
        self.frac(85, 0.35, FadeIn(qn), run_time=0.7)
        cv = note("convention:  k = 2  ->  the zero function is the only such polynomial", 22, YELLOW)
        cv.move_to([0, -1.8, 0])
        self.at(86, FadeIn(cv), run_time=0.6)
        # cue 87: keep degree 2 .. k-1, throw away degree >= k   (example k = 4)
        self.at(87, *bye(ik, qt, qn, cv), run_time=0.5)
        cells = VGroup()
        for d in range(0, 7):
            col = C_BASE if d < 2 else (C_QUAD if d < 4 else GREY_B)
            r = RoundedRectangle(corner_radius=0.08, width=1.35, height=0.9, color=col,
                                 fill_color=col, fill_opacity=0.12 if d < 4 else 0.0, stroke_width=3)
            t = Text(f"deg {d}", font_size=22, color=col)
            cells.add(VGroup(r, t))
        cells.arrange(RIGHT, buff=0.15).move_to([0, 0.8, 0])
        lab_b = note("b  (affine)", 22, C_BASE).next_to(VGroup(cells[0], cells[1]), UP, buff=0.2)
        lab_k = note("kept: degree 2 ... k-1", 22, C_QUAD).next_to(VGroup(cells[2], cells[3]), UP, buff=0.2)
        lab_x = note("thrown away: degree k or higher", 22, GREY_B).next_to(VGroup(cells[4], cells[5], cells[6]), UP, buff=0.2)
        kk = note("(shown for k = 4)", 20, GREY_B).move_to([0, -0.4, 0])
        self.sync(CUES[87].start + 0.1)
        self.play(FadeIn(cells, lag_ratio=0.1), FadeIn(kk), run_time=1.0)
        self.frac(87, 0.35, FadeIn(lab_b), FadeIn(lab_k), run_time=0.6)
        self.frac(87, 0.6, FadeIn(lab_x), run_time=0.6)
        # cue 88: the quotient map = Taylor polynomial at the origin up to degree k-1
        tp = card("the quotient map sends each function to its Taylor polynomial\n"
                  "at the origin, up to degree k - 1", YELLOW, 26, 10.6).move_to([0, -1.8, 0])
        self.at(88, FadeIn(tp, shift=UP * 0.15), run_time=0.8)
        # cue 89: the dual realizes centred moments (degree 2..k-1) as singular distributions at the origin
        self.at(89, *bye(cells, lab_b, lab_k, lab_x, kk, tp), run_time=0.5)
        d1 = card("dual: vectors of centred moments of degree 2 ... k-1", C_F, 26, 9.8).move_to([0, 1.7, 0])
        d2 = note("realized as singular distribution functions concentrated at the origin", 24, GREY_B)
        d2.move_to([0, 0.7, 0])
        self.sync(CUES[89].start + 0.3)
        self.play(FadeIn(d1, shift=UP * 0.15), run_time=0.6)
        self.frac(89, 0.45, FadeIn(d2), run_time=0.6)
        # cue 90: the explicit dual map
        pk = MathTex(r"\pi_k^*(s_k^*)=\sum_{\ell=2}^{k-1}\frac{(-1)^\ell}{\ell!}\,M_\ell^{\mu_1\cdots\mu_\ell}\,\partial^{\ell}_{\mu_1\cdots\mu_\ell}\delta",
                     font_size=42)
        clamp_width(pk, 12.0)
        pk.move_to([0, -0.7, 0])
        self.at(90, Write(pk), run_time=2.4)
        # cue 91: the index runs over q and p; repeated indices are summed
        ix = note("the index runs over the phase-space coordinates (q, p);  repeated indices are summed",
                  22, YELLOW).move_to([0, -1.7, 0])
        self.at(91, FadeIn(ix), run_time=0.6)
        # cue 92: the quotient map is a Lie algebra homomorphism; its dual a Poisson map
        self.at(92, *bye(d1, d2, pk, ix), run_time=0.5)
        s1 = tex(r"\mathfrak s", 52, C_QUAD).move_to([-4.0, 1.0, 0])
        s2 = tex(r"\mathfrak s_k", 52, YELLOW).move_to([-0.8, 1.0, 0])
        s3 = tex(r"\mathfrak s_k^*", 52, YELLOW).move_to([2.2, -0.6, 0])
        s4 = tex(r"\mathfrak s^*", 52, C_QUAD).move_to([5.0, -0.6, 0])
        a1 = Arrow(s1.get_right(), s2.get_left(), buff=0.15, color=WHITE)
        a2 = Arrow(s3.get_right(), s4.get_left(), buff=0.15, color=WHITE)
        l1 = note("Lie algebra homomorphism", 22, GREEN).next_to(a1, UP, buff=0.12)
        l2 = note("Poisson map between Lie-Poisson spaces", 22, GREEN).next_to(a2, UP, buff=0.12)
        l2.shift(LEFT * 1.2)
        clamp_width(l2, 6.0)
        self.sync(CUES[92].start + 0.5)
        self.play(FadeIn(s1), FadeIn(s2), GrowArrow(a1), FadeIn(l1), run_time=1.0)
        self.frac(92, 0.45, FadeIn(s3), FadeIn(s4), GrowArrow(a2), FadeIn(l2), run_time=1.0)
        # cue 93: in practice, the dual map is a dictionary: moments -> derivatives of delta
        dd = card("in practice: a dictionary that turns a list of moments\ninto a distribution built from derivatives of delta functions",
                  YELLOW, 26, 11.2).move_to([0, -2.2, 0])
        self.at(93, FadeIn(dd, shift=UP * 0.15), run_time=0.8)
        self.snap("dictionary")
        self.finish()


# ==========================================================================
# D5_2 -- the ansatz map Gamma  (cues 94-101)
# ==========================================================================
class D5_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["D5_2"], END["D5_2"]

    def construct(self):
        header = hdr("The Ansatz Map")
        # cue 94: the most novel technical element
        self.at(94, Write(header), run_time=0.6)
        nv = card("the most novel technical element of the Scovel-Weinstein formulation:\nthe ansatz map",
                  YELLOW, 26, 11.4).move_to([0, 1.0, 0])
        self.sync(CUES[94].start + 0.8)
        self.play(FadeIn(nv, shift=UP * 0.05), run_time=0.8)
        # cue 95: built from the group element and the moments by the co-adjoint action
        self.at(95, nv.animate.move_to([0, 1.9, 0]).scale(0.7), run_time=0.7)
        G = MathTex(r"\Gamma(", r"B", r",", r"\mathfrak b^*", r",", r"\mathfrak s^*", r")=\mathrm{Ad}^*_{B}\bigl(",
                    r"\mathfrak b^*+\mathfrak s^*", r"\bigr)", font_size=50)
        G[1].set_color(C_BASE)
        G[3].set_color(C_DIP)
        G[5].set_color(C_QUAD)
        G[7].set_color(WHITE)
        G.move_to([0, 0.8, 0])
        self.play(Write(G), run_time=1.6)
        cn = note("co-adjoint action of the group on the sum of the moments", 22, GREY_B).move_to([0, -0.2, 0])
        self.frac(95, 0.5, FadeIn(cn), run_time=0.6)
        # cue 96-99: unpacking for Vlasov-Poisson
        b1 = card("B: the usual PIC state, position and momentum,\ntogether with an unobservable phase", C_BASE, 22, 4.2)
        b2 = card("b*: central moments of degree 0 and 1:\nweights and dipoles", C_DIP, 22, 4.2)
        b3 = card("s*: the part of the distribution with\nvanishing centred moments of order 0 and 1", C_QUAD, 22, 4.2)
        bb = VGroup(b1, b2, b3).arrange(RIGHT, buff=0.3).move_to([0, -1.8, 0])
        clamp_width(bb, 12.8)
        self.at(96, FadeOut(cn), run_time=0.4)
        self.at(97, FadeIn(b1, shift=UP * 0.15), run_time=0.6)
        self.at(98, FadeIn(b2, shift=UP * 0.15), run_time=0.6)
        self.at(99, FadeIn(b3, shift=UP * 0.15), run_time=0.6)
        # cue 100-101: the explicit result, read left to right
        self.at(100, *bye(nv, G, b1, b2, b3), run_time=0.5)
        ex = MathTex(r"\Gamma=", r"\ps\,\delta_Z", r"+", r"p^*\!\cdot\!\nabla_q\delta_Z-q^*\!\cdot\!\nabla_p\delta_Z",
                     r"+", r"\sigma(z-Z)", font_size=48)
        ex[1].set_color(C_W)
        ex[3].set_color(C_DIP)
        ex[5].set_color(C_QUAD)
        clamp_width(ex, 12.2)
        ex.move_to([0, 0.9, 0])
        self.sync(CUES[100].start + 0.1)
        self.play(Write(ex), run_time=1.6)
        l1 = note("a weighted point", 22, C_W).next_to(ex[1], DOWN, buff=0.6)
        l2 = note("a dipole", 22, C_DIP).next_to(ex[3], DOWN, buff=0.6)
        l3 = note("everything higher up", 22, C_QUAD).next_to(ex[5], DOWN, buff=0.6)
        self.at(101, FadeIn(l1), run_time=0.5)
        self.frac(101, 0.3, FadeIn(l2), run_time=0.5)
        self.frac(101, 0.55, FadeIn(l3), run_time=0.5)
        cz = note("all centred around the base point Z = (Q, P)", 24, C_BASE).move_to([0, -1.9, 0])
        self.frac(101, 0.75, FadeIn(cz), run_time=0.6)
        self.snap("ansatz")
        self.finish()


# ==========================================================================
# D5_3 -- product Poisson structure; Gamma is a Poisson map  (cues 102-109)
# ==========================================================================
class D5_3(SyncedScene):
    AUDIO_START, AUDIO_END = START["D5_3"], END["D5_3"]

    def construct(self):
        header = hdr("A Poisson Map")
        self.add(header)
        # cue 102: the domain has a natural product Poisson structure
        L1 = card("group element  B  and\nlow-order moments  b*", C_BASE, 24, 4.6).move_to([-4.2, 1.2, 0])
        L2 = card("high-order moments  s*", C_QUAD, 24, 4.6).move_to([-4.2, -0.6, 0])
        times = tex(r"\times", 44).move_to([-4.2, 0.3, 0])
        dom = note("domain of the ansatz map: a product Poisson structure", 22, GREY_B).move_to([-3.6, 2.45, 0])
        self.at(102, FadeIn(dom), FadeIn(L1), FadeIn(times), FadeIn(L2), run_time=1.2)
        # cue 103: canonical bracket on a cotangent bundle (after left trivialization)
        r1 = note("canonical bracket on a cotangent bundle\n(after left trivialization)", 22, C_BASE)
        r1.move_to([2.2, 1.2, 0])
        self.at(103, FadeIn(r1), FadeIn(hilite(L1, C_BASE)), run_time=0.8)
        # cue 104: the high-order factor gets its own Lie-Poisson bracket
        r2 = note("its own Lie-Poisson bracket", 22, C_QUAD).move_to([2.2, -0.6, 0])
        self.at(104, FadeIn(r2), FadeIn(hilite(L2, C_QUAD)), run_time=0.8)
        # cue 105-106: the ansatz map is a Poisson map
        self.at(105, *bye(dom, r1, r2), run_time=0.4)
        dst = card("distributions  g*\nLie-Poisson bracket", C_F, 24, 4.4).move_to([4.2, 0.3, 0])
        ar = Arrow([-1.6, 0.3, 0], dst.get_left() + LEFT * 0.1, buff=0, color=WHITE, stroke_width=6)
        arl = MathTex(r"\Gamma", font_size=44).next_to(ar, UP, buff=0.1)
        self.frac(105, 0.3, GrowArrow(ar), FadeIn(arl), FadeIn(dst), run_time=1.0)
        pm = chip("Scovel-Weinstein: Gamma is a Poisson map", GREEN, 30, fill=0.1).move_to([0, -2.1, 0])
        self.at(106, FadeIn(pm, shift=UP * 0.15), run_time=0.8)
        # cue 107-108: general Lie-theoretic result; applies outside Vlasov-Poisson
        gen = note("a general Lie-theoretic result: it applies outside the context of Vlasov-Poisson", 22, YELLOW)
        gen.move_to([0, -1.2, 0])
        self.at(107, FadeIn(gen), run_time=0.6)
        ex = chip("e.g. the basis of Hamiltonian fluid moment closures", C_PHI, 24, fill=0.08).move_to([0, -2.9, 0])
        self.at(108, FadeIn(ex, shift=UP * 0.15), run_time=0.6)
        # cue 109: consistency with the full distribution
        self.at(109, *bye(gen, ex, pm), run_time=0.4)
        cons = card("evolving the particle variables with this bracket is guaranteed\n"
                    "to be consistent with evolving the full distribution function", GREEN, 26, 11.4)
        cons.move_to([0, -2.0, 0])
        self.play(FadeIn(cons, shift=UP * 0.15), run_time=0.8)
        self.snap("poissonmap")
        self.finish()


# ==========================================================================
# D6 -- the decorated particle map  (cues 110-121)
# ==========================================================================
class D6(SyncedScene):
    AUDIO_START, AUDIO_END = START["D6"], END["D6"]

    def construct(self):
        header = hdr("Decorated Particle Map")
        # cue 110-112: truncation + ansatz combined: many-particle phase space -> distributions
        self.at(110, Write(header), run_time=0.6)
        t1 = card("truncating maps", C_QUAD, 26, 3.4).move_to([-4.2, 1.5, 0])
        t2 = card("ansatz map", C_BASE, 26, 3.4).move_to([-0.2, 1.5, 0])
        self.sync(CUES[110].start + 1.0)
        self.play(FadeIn(t1), FadeIn(t2), run_time=0.6)
        self.at(111, *bye(t1, t2), run_time=0.4)
        dom = card("phase space of many decorated particles\n(evident product structure)", C_BASE, 24, 6.0)
        dom.move_to([-3.6, 0.8, 0])
        img = card("space of distributions", C_F, 24, 4.4).move_to([4.2, 0.8, 0])
        ar = Arrow(dom.get_right(), img.get_left(), buff=0.1, color=WHITE, stroke_width=6)
        arl = MathTex(r"\Gamma_k", font_size=44).next_to(ar, UP, buff=0.1)
        self.frac(111, 0.2, FadeIn(dom), GrowArrow(ar), FadeIn(arl), FadeIn(img), run_time=1.2)
        pmn = chip("a Poisson map", GREEN, 26, fill=0.1).move_to([0, -0.6, 0])
        self.at(112, FadeIn(pmn), run_time=0.5)
        # cue 113-114: for a single particle: a composition of two arrows
        self.at(113, *bye(dom, img, ar, arl, pmn), run_time=0.5)
        s1 = card("(B, b*, s_k*)", C_BASE, 26, 2.9).move_to([-5.0, 0.8, 0])
        s2 = card("(B, b*, s*)", C_QUAD, 26, 2.9).move_to([-0.2, 0.8, 0])
        s3 = card("g*", C_F, 26, 1.6).move_to([4.8, 0.8, 0])
        a1 = Arrow(s1.get_right(), s2.get_left(), buff=0.08, color=WHITE, stroke_width=5)
        a2 = Arrow(s2.get_right(), s3.get_left(), buff=0.08, color=WHITE, stroke_width=5)
        l1 = note("truncate: drop order >= k", 20, C_QUAD).next_to(a1, UP, buff=0.12)
        l2 = note("build the distribution", 20, C_BASE).next_to(a2, UP, buff=0.12)
        self.sync(CUES[113].start + 0.4)
        self.play(FadeIn(s1), FadeIn(s2), FadeIn(s3), run_time=0.7)
        self.frac(113, 0.5, GrowArrow(a1), GrowArrow(a2), run_time=0.6)
        self.at(114, FadeIn(l1), run_time=0.5)
        self.frac(114, 0.5, FadeIn(l2), run_time=0.5)
        # cue 115-116: many particles: the map is the sum of the single-particle contributions
        self.at(115, *bye(s1, s2, s3, a1, a2, l1, l2), run_time=0.5)
        mp = MathTex(r"\Gamma_k(\zeta)=\sum_{a=1}^{N}\Gamma_k(\zeta_a)", font_size=52).move_to([0, 1.7, 0])
        self.sync(CUES[115].start + 0.5)
        self.play(Write(mp), run_time=1.4)
        bl = VGroup()
        for i, (w, h, ang) in enumerate([(0.9, 0.45, 0.4), (0.6, 0.6, 0.0), (1.0, 0.35, -0.5), (0.7, 0.5, 1.0)]):
            e = Ellipse(width=w, height=h, color=C_QUAD, fill_color=C_QUAD, fill_opacity=0.28, stroke_width=3)
            e.rotate(ang).move_to([-3.6 + 2.4 * i, -0.6, 0])
            bl.add(e)
        plus = VGroup(*[tex(r"+", 36).move_to([-2.4 + 2.4 * i, -0.6, 0]) for i in range(3)])
        self.at(116, FadeIn(bl, lag_ratio=0.2), FadeIn(plus), run_time=1.4)
        sn = note("the many-particle map adds up the contribution of every decorated particle: each one a blob",
                  22, YELLOW).move_to([0, -1.8, 0])
        clamp_width(sn, 12.4)
        self.frac(116, 0.5, FadeIn(sn), run_time=0.6)
        # cue 117: phase space of a single decorated particle: tuples
        self.at(117, *bye(mp, bl, plus, sn), run_time=0.5)
        parts = [("Q, P", C_BASE), ("phase", GREY_B), ("psi*", C_W), ("p*, q*", C_DIP), ("M_2 ... M_(k-1)", C_QUAD)]
        row = VGroup(*[chip(t, c, 24, fill=0.08) for t, c in parts]).arrange(RIGHT, buff=0.25).move_to([0, 0.8, 0])
        clamp_width(row, 12.6)
        rl = note("a single decorated particle: a tuple of base point, phase, weight, dipole and higher moments",
                  22, GREY_B).move_to([0, -0.4, 0])
        clamp_width(rl, 12.4)
        self.sync(CUES[117].start + 0.4)
        self.play(FadeIn(row, lag_ratio=0.25), run_time=2.0)
        self.frac(117, 0.7, FadeIn(rl), run_time=0.6)
        # cue 118-119: the Hamiltonian of the decorated-particle phase space
        self.at(118, *bye(row, rl), run_time=0.5)
        Hs = MathTex(r"H_{\rm SW}(\zeta)=H\bigl(\Gamma_k(\zeta)\bigr)", font_size=56).move_to([0, 1.0, 0])
        self.sync(CUES[118].start + 0.5)
        self.play(Write(Hs), run_time=1.4)
        en = note("the energy of the distribution that the particles represent", 24, YELLOW).move_to([0, -0.1, 0])
        self.at(119, FadeIn(en), run_time=0.6)
        # cue 120: equations of motion: Hamilton's equations with this H and the product bracket
        eom = MathTex(r"\dot\zeta=\{\zeta,H_{\rm SW}\}_{\rm product}", font_size=50).move_to([0, -1.3, 0])
        self.at(120, Write(eom), run_time=1.2)
        # cue 121: collectivization again: any solution maps onto an exact solution
        self.at(121, *bye(Hs, en, eom), run_time=0.5)
        cz = card("any solution maps onto an exact solution of the modified Vlasov-Poisson system\n"
                  "(electrostatic potential from the smooth formula, as before)", GREEN, 26, 11.8)
        cz.move_to([0, 0.4, 0])
        self.play(FadeIn(cz, shift=UP * 0.15), run_time=0.8)
        self.snap("sw_map")
        self.finish()


# ==========================================================================
# D6_1 -- explicit ansatz; the k ladder; k = 3  (cues 122-128)
# ==========================================================================
class D6_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["D6_1"], END["D6_1"]

    def construct(self):
        header = hdr("The Explicit Ansatz")
        # cue 122-123: need the explicit map and bracket; the map generalizes the Klimontovich ansatz
        self.at(122, Write(header), run_time=0.6)
        nd = card("finding the equations of motion needs:\nan explicit expression of the map and of the bracket", YELLOW,
                  26, 10.4).move_to([0, 1.2, 0])
        self.sync(CUES[122].start + 0.8)
        self.play(FadeIn(nd, shift=UP * 0.15), run_time=0.8)
        self.at(123, nd.animate.move_to([0, 2., 0]).scale(0.75), run_time=0.6)
        kl = MathTex(r"\text{Klimontovich:}\quad", r"\ps\,\delta_Z", font_size=44)
        kl[1].set_color(C_W)
        kl.move_to([-3.2, 0.9, 0])
        sw = MathTex(r"\text{Scovel--Weinstein:}\quad", r"\Gamma_k", font_size=44)
        sw[1].set_color(C_QUAD)
        sw.move_to([-3.2, -0.2, 0])
        gn = note("the ansatz for the distribution function, generalizing the Klimontovich ansatz", 22, GREY_B)
        gn.move_to([0, -1.2, 0])
        self.sync(CUES[123].start + 0.8)
        self.play(FadeIn(kl), run_time=0.6)
        self.frac(123, 0.35, FadeIn(sw), FadeIn(gn), run_time=0.8)
        # cue 124: the single particle map explicitly: a sum over moments
        self.at(124, *bye(kl, sw, gn, nd), run_time=0.4)
        Gk = MathTex(r"\Gamma_k=", r"\sum_{i+j<k}\frac{(-1)^{i+j}}{i!\,j!}", r"\,m_{ij}", r"\,\partial_q^{\,i}\partial_p^{\,j}",
                     r"\delta_Z", font_size=56)
        Gk[1].set_color(GREY_B)
        Gk[2].set_color(C_QUAD)
        Gk[4].set_color(C_F)
        Gk.move_to([0, 1.2, 0])
        self.sync(CUES[124].start + 0.8)
        self.play(Write(Gk), run_time=2.0)
        sm = note("a sum of single-particle maps, with the single-particle map given by this equation", 22, GREY_B)
        sm.move_to([0, 2.3, 0])
        self.frac(124, 0.5, FadeIn(sm), run_time=0.5)
        # cue 125: delta_Z is the delta function centred at the base point
        dz = MathTex(r"\delta_Z(q,p)=\delta(q-Q)\,\delta(p-P)", font_size=40, color=C_F).move_to([0, -0.3, 0])
        self.at(125, Write(dz), run_time=1.2)
        self.callout(125, Gk[4], "the delta function centred on the base point Z = (Q, P)", C_F,
                     pos=[0, -1.2, 0], f=0.35)
        # cue 126: k = 1 marker, k = 2 paper, k > 2 higher moments
        self.at(126, *self.co_out(), FadeOut(dz), FadeOut(sm), run_time=0.4)
        lad = VGroup(
            VGroup(tex(r"k=1", 34, GREY_B), tex(r"\ps\,\delta_Z", 34, C_W), note("the usual PIC ansatz (dipole vanishes)", 22, GREY_B)),
            VGroup(tex(r"k=2", 34, C_DIP), tex(r"+\ p^*\partial_q\delta_Z-q^*\partial_p\delta_Z", 34, C_DIP), note("the paper's model: weight + dipole", 22, GREY_B)),
            VGroup(tex(r"k>2", 34, C_QUAD), tex(r"+\ \text{second and higher moments}", 34, C_QUAD), note("higher-moment models", 22, GREY_B)),
        )
        for i, r in enumerate(lad):
            r[0].move_to([-5.4, -0.5 - 0.95 * i, 0])
            r[1].move_to([-1.6, -0.5 - 0.95 * i, 0])
            r[2].move_to([3.8, -0.5 - 0.95 * i, 0])
            clamp_width(r[2], 4.6)
        self.sync(CUES[126].start + 0.3)
        self.play(FadeIn(lad[0], shift=UP * 0.12), run_time=0.6)
        self.frac(126, 0.35, FadeIn(lad[1], shift=UP * 0.12), run_time=0.6)
        self.frac(126, 0.65, FadeIn(lad[2], shift=UP * 0.12), run_time=0.6)
        # cue 127: marker simplest; each step up in k adds a layer of detail
        up = Arrow([6.3, -2.2, 0], [6.3, -0.4, 0], buff=0, color=YELLOW, stroke_width=5)
        upl = note("each step up in k:\none more layer of\ndetail about the shape", 20, YELLOW).move_to([6.3, 0.35, 0])
        clamp_width(upl, 2.0)
        self.at(127, GrowArrow(up), FadeIn(upl), run_time=0.8)
        # cue 128: we diverge from the paper: k = 3
        self.at(128, *bye(Gk, lad, up, upl), run_time=0.5)
        k3 = MathTex(r"k=3:\qquad", r"\Gamma_3=", r"\ps\,\dZ+p^*\partial_q\dZ-q^*\partial_p\dZ+\tfrac12M^{\mu\nu}\partial_\mu\partial_\nu\dZ",
                     font_size=44)
        k3[0].set_color(YELLOW)
        clamp_width(k3, 12.4)
        k3.move_to([0, 0.5, 0])
        dv = note("here we diverge from the paper, which develops k = 2: our working example is k = 3", 24, GREY_B)
        dv.move_to([0, 1.8, 0])
        self.sync(CUES[128].start + 0.7)
        self.play(FadeIn(dv), Write(k3), run_time=2.0)
        self.snap("k3")
        self.finish()


# ==========================================================================
# D7 -- reading the k = 3 ansatz  (cues 129-140)
# ==========================================================================
class D7(SyncedScene):
    AUDIO_START, AUDIO_END = START["D7"], END["D7"]

    def construct(self):
        header = hdr("Reading the k = 3 Ansatz")
        # cue 129: define each symbol
        self.at(129, Write(header), run_time=0.6)
        G3 = MathTex(r"\Gamma_3=", r"\ps\,\dZ", r"+", r"p^*\partial_q\dZ", r"-", r"q^*\partial_p\dZ", r"+",
                     r"\tfrac12M^{\mu\nu}\partial_\mu\partial_\nu\dZ", font_size=46)
        G3[1].set_color(C_W)
        G3[3].set_color(C_DIP)
        G3[5].set_color(C_DIP)
        G3[7].set_color(C_QUAD)
        clamp_width(G3, 12.4)
        G3.move_to([0, 2.0, 0])
        self.sync(CUES[129].start + 0.4)
        self.play(Write(G3), run_time=1.8)
        nt = note("the rest of the video is simply consequences of this one equation", 22, GREY_B).move_to([0, 1.2, 0])
        self.frac(129, 0.55, FadeIn(nt), run_time=0.6)
        # cue 130-133: one space and one momentum dimension; z, Z, mu
        ax = phase_axes([-3.6, -1.0], w=4.6, h=2.8)
        z = dot_at(ax, 1.4, 0.9, WHITE, 0.08)
        Z = dot_at(ax, -0.4, -0.2, C_BASE, 0.1)
        zl = tex(r"z=(q,p)", 28).next_to(z, UR, buff=0.08)
        Zl = tex(r"Z=(Q,P)", 28, C_BASE).next_to(Z, DL, buff=0.08)
        self.at(130, FadeOut(nt), Create(ax), FadeIn(ax.q_lab), FadeIn(ax.p_lab), run_time=0.8)
        tx1 = note("one space and one momentum dimension", 22, YELLOW).move_to([3.0, -0.2, 0])
        clamp_width(tx1, 5.6)
        self.frac(130, 0.3, FadeIn(tx1), run_time=0.5)
        self.at(131, FadeIn(z), FadeIn(zl), run_time=0.6)
        self.at(132, FadeIn(Z), FadeIn(Zl), run_time=0.6)
        tx2 = tex(r"\mu\in\{q,\,p\}", 38, YELLOW).move_to([3.0, -1.3, 0])
        self.at(133, FadeIn(tx2), run_time=0.6)
        # cue 134-137: the second-moment matrix M, entries A, B, C; the sum written out
        self.at(134, *bye(ax, ax.q_lab, ax.p_lab, z, Z, zl, Zl, tx1, tx2), run_time=0.5)
        M = MathTex(r"M=\begin{pmatrix}A&B\\B&C\end{pmatrix}", font_size=56, color=C_QUAD).move_to([-3.2, -0.6, 0])
        sy = note("symmetric", 24, GREY_B).next_to(M, DOWN, buff=0.4)
        self.sync(CUES[134].start + 0.4)
        self.play(Write(M), FadeIn(sy), run_time=1.0)
        i3 = note("three independent entries", 24, YELLOW).move_to([3.0, -0.2, 0])
        self.at(135, FadeIn(i3), run_time=0.5)
        abc = VGroup(tex(r"A:\ \text{position spread}", 30, C_QUAD), tex(r"B:\ \text{tilt between position and momentum}", 30, C_QUAD),
                     tex(r"C:\ \text{momentum spread}", 30, C_QUAD)).arrange(DOWN, buff=0.28, aligned_edge=LEFT)
        abc.move_to([3.2, -1.5, 0])
        clamp_width(abc, 6.4)
        self.at(136, FadeOut(i3), FadeIn(abc, lag_ratio=0.3), run_time=1.6)
        sm = MathTex(r"\tfrac12M^{\mu\nu}\partial_\mu\partial_\nu=\tfrac12\bigl(A\,\partial_q^2+2B\,\partial_q\partial_p+C\,\partial_p^2\bigr)",
                     font_size=36)
        clamp_width(sm, 12.2)
        sm.move_to([0, 0.7, 0])
        self.at(137, Write(sm), run_time=1.8)
        # cue 138-140: eight numbers per particle; the two dipole numbers
        self.at(138, *bye(M, sy, abc, sm), run_time=0.5)
        nums = [("Q", C_BASE), ("P", C_BASE), ("psi*", C_W), ("p*", C_DIP), ("q*", C_DIP),
                ("A", C_QUAD), ("B", C_QUAD), ("C", C_QUAD)]
        boxes = VGroup(*[VGroup(RoundedRectangle(corner_radius=0.1, width=1.25, height=0.9, color=c, fill_color=c,
                                                 fill_opacity=0.1), Text(t, font_size=28, color=c))
                         for t, c in nums])
        for b in boxes:
            b[1].move_to(b[0])
        boxes.arrange(RIGHT, buff=0.15).move_to([0, -0.15, 0])
        clamp_width(boxes, 12.6)
        e8 = note("one k = 3 particle stores eight numbers", 28, YELLOW).move_to([0, 0.95, 0])
        self.sync(CUES[138].start + 0.2)
        self.play(FadeIn(e8), run_time=0.5)
        self.at(139, FadeIn(boxes, lag_ratio=0.15), run_time=2.2)
        d1 = note("position, momentum", 20, C_BASE).next_to(boxes[0:2], DOWN, buff=0.25)
        d2 = note("weight", 20, C_W).next_to(boxes[2], DOWN, buff=0.25)
        d3 = note("two dipole numbers", 20, C_DIP).next_to(boxes[3:5], DOWN, buff=0.25)
        d4 = note("three second moments", 20, C_QUAD).next_to(boxes[5:8], DOWN, buff=0.25)
        self.frac(139, 0.4, FadeIn(d1), run_time=0.4)
        self.frac(139, 0.55, FadeIn(d2), run_time=0.4)
        self.frac(139, 0.7, FadeIn(d3), run_time=0.4)
        self.frac(139, 0.85, FadeIn(d4), run_time=0.4)
        dn = note("the dipole numbers: the average offset of the blob's momentum and position from the base point (up to a sign)",
                  22, C_DIP).move_to([0, -2.0, 0])
        clamp_width(dn, 12.4)
        self.at(140, FadeIn(dn), Indicate(boxes[3:5], color=C_DIP), run_time=1.0)
        self.snap("eight")
        self.finish()


# ==========================================================================
# D7_1 -- what a delta derivative does  (cues 141-148)
# ==========================================================================
class D7_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["D7_1"], END["D7_1"]

    def construct(self):
        header = hdr("Delta Derivatives")
        # cue 141-142: a delta is a rule for averaging: pair it with a test function
        self.at(141, Write(header), run_time=0.6)
        nf = note("a delta function is not really a function:  it is a rule for averaging", 26, GREY_B)
        nf.move_to([0, 1.7, 0])
        self.sync(CUES[141].start + 0.8)
        self.play(FadeIn(nf), run_time=0.7)
        r0 = MathTex(r"\pair{\delta_Z}{\xi}=\xi(Z)", font_size=60).move_to([0, 0.3, 0])
        self.at(142, Write(r0), run_time=1.2)
        rn = note("pair it with any smooth test function xi and it hands back the value of xi at the point",
                  22, YELLOW).move_to([0, -0.8, 0])
        clamp_width(rn, 12.4)
        self.frac(142, 0.5, FadeIn(rn), run_time=0.6)
        # cue 143: derivative of delta by integration by parts
        self.at(143, *bye(nf, rn), r0.animate.move_to([0, 2.0, 0]).scale(0.6), run_time=0.6)
        ip = MathTex(r"\pair{\partial_q\delta_Z}{\xi}", r"=", r"-\pair{\delta_Z}{\partial_q\xi}", r"=",
                     r"-\,\partial_q\xi(Z)", font_size=48)
        ip.move_to([0, 0.6, 0])
        self.sync(CUES[143].start + 0.9)
        self.play(Write(ip), run_time=2.4)
        bt = note("the boundary term vanishes: delta is zero away from the point", 22, GREY_B).move_to([0, -0.5, 0])
        self.frac(143, 0.75, FadeIn(bt), run_time=0.6)
        # cue 144: every derivative flips a sign
        fl = card("every derivative flips a sign,\nand this is the only source of signs in the video", RED, 28, 9.6)
        fl.move_to([0, -1.9, 0])
        self.at(144, FadeIn(fl, shift=UP * 0.15), run_time=0.8)
        # cue 145-148: apply to each term of the ansatz
        self.at(145, *bye(r0, ip, bt, fl), run_time=0.5)
        rows = [
            (r"\ps\,\delta_Z", r"\longmapsto\ \ \ps\,\xi(Z)", "no derivative: no sign", C_W),
            (r"p^*\partial_q\delta_Z", r"\longmapsto\ -\,p^*\,\partial_q\xi(Z)", "one derivative: one minus sign", C_DIP),
            (r"-q^*\partial_p\delta_Z", r"\longmapsto\ +\,q^*\,\partial_p\xi(Z)", "already carries a minus: the two cancel", C_DIP),
            (r"\tfrac12M^{\mu\nu}\partial_\mu\partial_\nu\delta_Z",
             r"\longmapsto\ +\,\tfrac12\bigl(A\xi_{qq}+2B\xi_{qp}+C\xi_{pp}\bigr)(Z)", "flips twice: stays positive", C_QUAD),
        ]
        grp = []
        for i, (a, b, nn, c) in enumerate(rows):
            y = 1.7 - 1.15 * i
            ta = tex(a, 36, c).move_to([-4.6, y, 0], aligned_edge=LEFT)
            tb = tex(b, 36, c).move_to([-1.5, y, 0], aligned_edge=LEFT)
            tn = note(nn, 20, GREY_B).move_to([-1.5, y - 0.55, 0], aligned_edge=LEFT)
            clamp_width(tb, 7.6)
            grp.append(VGroup(ta, tb, tn))
        self.sync(CUES[145].start + 0.5)
        self.play(FadeIn(grp[0], shift=UP * 0.12), run_time=0.7)
        self.at(146, FadeIn(grp[1], shift=UP * 0.12), run_time=0.8)
        self.at(147, FadeIn(grp[2], shift=UP * 0.12), run_time=0.8)
        self.at(148, FadeIn(grp[3], shift=UP * 0.12), run_time=0.8)
        self.snap("signs")
        self.finish()


# ==========================================================================
# D7_2 -- particle average, moments, centred moments  (cues 149-157)
# ==========================================================================
class D7_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["D7_2"], END["D7_2"]

    def construct(self):
        header = hdr("What the Eight Numbers Mean")
        # cue 149-151: the particle average = value, slope, curvature = Taylor expansion
        self.at(149, Write(header), run_time=0.6)
        av = MathTex(r"\pair{\Gamma_3}{\xi}=", r"\ps\,\xi", r"-p^*\xi_q+q^*\xi_p", r"+\tfrac12\bigl(A\xi_{qq}+2B\xi_{qp}+C\xi_{pp}\bigr)",
                     r"\Big|_{Z}", font_size=44)
        av[1].set_color(C_W)
        av[2].set_color(C_DIP)
        av[3].set_color(C_QUAD)
        clamp_width(av, 12.4)
        av.move_to([0, 1.6, 0])
        self.sync(CUES[149].start + 0.5)
        self.play(Write(av), run_time=2.0)
        self.callout(149, av[1], "the value of the test function at the base point", C_W, pos=[0, 0.4, 0], f=0.5)
        self.callout(149, av[2], "its slope there ...", C_DIP, pos=[0, 0.4, 0], f=0.85)
        self.callout(150, av[3], "... and its curvature there", C_QUAD, pos=[0, 0.4, 0])
        tay = card("exactly the Taylor expansion of the test function to second order", GREEN, 26, 10.4)
        tay.move_to([0, -0.8, 0])
        self.at(151, FadeIn(tay, shift=UP * 0.15), run_time=0.8)
        # cue 152-154: the numbers in front are the moments of the small blob of plasma about the base point
        self.at(152, *self.co_out(), *bye(av, tay), run_time=0.5)
        lst = [
            (r"\ps=\int f\,dq\,dp", C_W, "total weight"),
            (r"-p^*=\int (q-Q)\,f\,dq\,dp", C_DIP, "average offset in position"),
            (r"q^*=\int (p-P)\,f\,dq\,dp", C_DIP, "average offset in momentum"),
            (r"A=\int (q-Q)^2 f\,dq\,dp", C_QUAD, "average squared position offset"),
            (r"B=\int (q-Q)(p-P)\,f\,dq\,dp", C_QUAD, "average product of the offsets"),
            (r"C=\int (p-P)^2 f\,dq\,dp", C_QUAD, "average squared momentum offset"),
        ]
        rows = VGroup()
        for i, (s, c, d) in enumerate(lst):
            tl = tex(s, 28, c)
            tl.move_to([-6.2, 1.45 - 0.68 * i, 0], aligned_edge=LEFT)
            tn = note(d, 18, GREY_B).move_to([-1.9, 1.45 - 0.68 * i, 0], aligned_edge=LEFT)
            rows.add(VGroup(tl, tn))
        hd = note("the numbers in front are the moments of the small blob of plasma, taken about the base point",
                  22, YELLOW).move_to([0, 2.2, 0])
        clamp_width(hd, 12.4)
        self.sync(CUES[152].start + 0.4)
        self.play(FadeIn(hd), run_time=0.6)
        self.at(153, *[FadeIn(r, shift=RIGHT * 0.15) for r in rows[:3]], run_time=1.4)
        self.at(154, *[FadeIn(r, shift=RIGHT * 0.15) for r in rows[3:]], run_time=1.4)
        # cue 155-156: centred moments: centred on the base point, not the centre of mass
        ax = phase_axes([4.3, 0.1], w=4.2, h=3.2, xr=3.0, yr=2.0)
        blob = cov_ellipse(ax, [[0.9, 0.3], [0.3, 0.45]], (0.4, 0.3), color=C_QUAD, fill=0.22)
        com = Dot(ax.c2p(0.4, 0.3), radius=0.07, color=WHITE)
        base = dot_at(ax, -0.5, -0.3, C_BASE, 0.1)
        dp = arrow_ax(ax, (-0.5, -0.3), (0.4, 0.3), C_DIP, 4)
        cm = note("centre of mass", 20, WHITE).next_to(com, UP, buff=0.5)
        bs = note("base point Z", 20, C_BASE).next_to(base, DOWN, buff=0.1).shift(RIGHT * 0.35)
        self.at(155, FadeIn(ax), FadeIn(ax.q_lab), FadeIn(ax.p_lab), FadeIn(blob), FadeIn(base), FadeIn(bs),
                run_time=0.9)
        self.at(156, FadeIn(com), FadeIn(cm), GrowArrow(dp), run_time=0.8)
        cn = note("centred at the base point,\nnot at the centre of mass", 18, YELLOW).move_to([4.8, -1.9, 0])
        self.frac(156, 0.5, FadeIn(cn), run_time=0.5)
        # cue 157: the alternating signs and factorials make the honest moments come out with a plus sign
        sg = card("the alternating signs and the factorials in the ansatz are exactly\nwhat makes the honest moments come out with a plus sign",
                  YELLOW, 20, 8.0).move_to([0, -2.8, 0])
        self.at(157, FadeIn(sg, shift=UP * 0.12), run_time=0.8)
        self.snap("moments")
        self.finish()


# ==========================================================================
# D7_3 -- m_ij labels, level-k ansatz, counting, hierarchy  (cues 158-164)
# ==========================================================================
class D7_3(SyncedScene):
    AUDIO_START, AUDIO_END = START["D7_3"], END["D7_3"]

    def construct(self):
        header = hdr("Labelling by Powers: m_ij")
        # cue 158-159: label by how many factors of position and momentum offsets
        self.at(158, Write(header), run_time=0.6)
        mij = MathTex(r"m_{ij}=\int (q-Q)^{i}\,(p-P)^{j}\,f\,dq\,dp", font_size=52, color=C_QUAD).move_to([0, 1.8, 0])
        ex = note("i = number of position-offset factors,  j = number of momentum-offset factors", 22, GREY_B)
        ex.move_to([0, 0.9, 0])
        self.sync(CUES[158].start + 0.8)
        self.play(Write(mij), run_time=1.6)
        self.frac(158, 0.6, FadeIn(ex), run_time=0.6)
        mp = [(r"m_{00}=\ps", C_W, "weight: none of either"),
              (r"m_{10}=-p^*,\ \ m_{01}=q^*", C_DIP, "dipole: one factor"),
              (r"m_{20}=A,\ m_{11}=B,\ m_{02}=C", C_QUAD, "second moments: two factors")]
        cols = VGroup(*[VGroup(tex(a, 34, c), note(b, 20, c)).arrange(DOWN, buff=0.15) for a, c, b in mp])
        cols.arrange(RIGHT, buff=0.7).move_to([0, -0.7, 0])
        clamp_width(cols, 12.4)
        self.at(159, FadeIn(cols[0]), run_time=0.5)
        self.frac(159, 0.35, FadeIn(cols[1]), run_time=0.5)
        self.frac(159, 0.65, FadeIn(cols[2]), run_time=0.5)
        # cue 160: the ansatz for any level k
        self.at(160, *bye(mij, ex, cols), run_time=0.5)
        Gk = MathTex(r"\Gamma_k=\sum_{i+j<k}\frac{(-1)^{i+j}}{i!\,j!}\,m_{ij}\,\partial_q^{\,i}\partial_p^{\,j}\delta_Z",
                     font_size=56).move_to([0, 1.6, 0])
        self.sync(CUES[160].start + 0.3)
        self.play(Write(Gk), run_time=1.8)
        # cue 161-162: counting the numbers
        cnt = MathTex(r"\underbrace{2}_{Q,\,P}\ +\ \underbrace{\tfrac{k(k+1)}{2}}_{\text{one per moment of order}<k}", font_size=46)
        cnt.move_to([0, 0.0, 0])
        self.at(161, Write(cnt), run_time=2.0)
        ks = VGroup(*[VGroup(tex(rf"k={k}", 30, KCOL.get(k, TEAL) if k != 2 else GREY_B),
                             tex(str(n), 40, WHITE)).arrange(DOWN, buff=0.15)
                      for k, n in zip(range(1, 6), [3, 5, 8, 12, 17])])
        ks.arrange(RIGHT, buff=1.0).move_to([0, -1.9, 0])
        self.at(162, FadeIn(ks, lag_ratio=0.25), run_time=2.4)
        # cue 163-164: three space and three momentum dimensions; keep it in mind for the conclusion
        d3 = VGroup(*[tex(str(n), 40, YELLOW) for n in [7, 13, 34, 90, 216]])
        for kk, n in zip(ks, d3):
            n.move_to([kk[1].get_center()[0], -2.95, 0])
        d3l = note("3 space + 3 momentum dimensions:", 20, YELLOW).move_to([-4.6, -2.95, 0])
        self.at(163, FadeIn(d3, lag_ratio=0.2), FadeIn(d3l), run_time=2.2)
        self.at(164, Indicate(d3, color=ORANGE, scale_factor=1.2), run_time=1.0)
        # gap before cue 165: the hierarchy picture k = 1, 2, 3 (own image if you have one)
        self.sync(CUES[164].end + 0.15)
        self.play(*bye(Gk, cnt, ks, d3, d3l), run_time=0.5)
        im = maybe_image("DECOR_IMG_HIER", "fig_hierarchy.png", 11.5)
        if im is not None:
            self.play(FadeIn(im), run_time=0.6)
        else:
            panels = VGroup()
            specs = [("k = 1: marker", 0), ("k = 2: + dipole", 1), ("k = 3: + second moments", 2)]
            for i, (lab, lvl) in enumerate(specs):
                ax = phase_axes([-4.4 + 4.4 * i, -0.3], w=3.5, h=2.6, xr=3.0, yr=2.0)
                items = VGroup(ax, ax.q_lab, ax.p_lab)
                if lvl == 0:
                    items.add(dot_at(ax, 0, 0, C_W, 0.1))
                elif lvl == 1:
                    items.add(Circle(radius=0.45, color=C_DIP, fill_opacity=0.2).move_to(ax.c2p(0.5, 0.35)),
                              dot_at(ax, 0, 0, C_BASE, 0.08), arrow_ax(ax, (0, 0), (0.5, 0.35), C_DIP, 3))
                else:
                    items.add(cov_ellipse(ax, [[1.2, 0.5], [0.5, 0.6]], (0.5, 0.35), color=C_QUAD, fill=0.22),
                              dot_at(ax, 0, 0, C_BASE, 0.08), arrow_ax(ax, (0, 0), (0.5, 0.35), C_DIP, 3))
                items.add(note(lab, 22, WHITE).next_to(ax, UP, buff=0.3))
                panels.add(items)
            self.play(LaggedStart(*[FadeIn(p) for p in panels], lag_ratio=0.3), run_time=1.4)
        self.snap("hierarchy")
        self.finish()


# ==========================================================================
# D7_4 -- worked example: a uniform blob against a wave  (cues 165-168)
# ==========================================================================
class D7_4(SyncedScene):
    AUDIO_START, AUDIO_END = START["D7_4"], END["D7_4"]

    def construct(self):
        header = hdr("Example: a Uniform Blob")
        # cue 165: 1D uniform blob of width h, weight 1, centred at the origin
        self.at(165, Write(header), run_time=0.6)
        nl = NumberLine(x_range=[-2, 2, 1], length=7.0, include_numbers=False, color=GREY_B).move_to([-3.0, 0.9, 0])
        bar = Rectangle(width=2.6, height=0.55, color=C_QUAD, fill_color=C_QUAD, fill_opacity=0.35).move_to(nl.n2p(0))
        hb = Brace(bar, UP, color=YELLOW)
        hl = tex(r"h", 34, YELLOW).next_to(hb, UP, buff=0.05)
        self.sync(CUES[165].start + 1.0)
        self.play(Create(nl), FadeIn(bar), run_time=0.8)
        self.play(GrowFromCenter(hb), FadeIn(hl), run_time=0.5)
        mm = MathTex(r"m_{00}=1,\qquad m_{10}=0,\qquad m_{20}=\frac{h^2}{12}", font_size=44).move_to([3.0, 1.0, 0])
        clamp_width(mm, 6.2)
        self.frac(165, 0.6, Write(mm), run_time=1.6)
        # cue 166: test against a wave with wave number k: the exact average
        self.at(166, *bye(nl, bar, hb, hl), mm.animate.move_to([0, 2.0, 0]).scale(0.8), run_time=0.6)
        ex = MathTex(r"\bigl\langle f,\ e^{ikq}\bigr\rangle_{\rm exact}=\frac{\sin(kh/2)}{kh/2}", font_size=44,
                     color=WHITE).move_to([-3.4, 0.9, 0])
        clamp_width(ex, 6.4)
        self.play(Write(ex), run_time=1.4)
        ax = Axes(x_range=[0, 6, 1], y_range=[-0.4, 1.2, 0.4], x_length=6.0, y_length=3.6,
                  axis_config={"include_tip": False, "include_numbers": False, "stroke_width": 2, "color": GREY_B})
        ax.move_to([3.4, -0.8, 0])
        xl = tex(r"kh", 28, GREY_B).next_to(ax.x_axis.get_end(), DOWN, buff=0.1)
        zero = DashedLine(ax.c2p(0, 0), ax.c2p(6, 0), color=GREY_D, stroke_width=1.5)
        c_ex = ax.plot(lambda x: 1.0 if x < 1e-6 else math.sin(x / 2) / (x / 2), x_range=[0, 6, 0.02],
                       color=WHITE, stroke_width=5)
        self.frac(166, 0.45, Create(ax), FadeIn(xl), FadeIn(zero), run_time=0.8)
        self.frac(166, 0.65, Create(c_ex), run_time=1.5)
        # cue 167: level 1 (point particle) just says 1
        c1 = ax.plot(lambda x: 1.0, x_range=[0, 6, 0.1], color=GREY_B, stroke_width=5)
        t1 = note("k = 1 (point particle): just 1", 22, GREY_B).move_to([-3.4, -0.3, 0])
        self.at(167, Create(c1), FadeIn(t1), run_time=1.0)
        # cue 168: level 3 reproduces the exact answer through second order
        c3 = ax.plot(lambda x: 1 - x * x / 24, x_range=[0, 3.2, 0.02], color=C_DIP, stroke_width=5)
        t3 = MathTex(r"k=3:\ \ \ps\,\xi+\tfrac12A\,\xi_{qq}\ =\ 1-\frac{(kh)^2}{24}", font_size=36, color=C_DIP)
        clamp_width(t3, 6.4)
        t3.move_to([-3.4, -1.5, 0])
        self.at(168, Create(c3), FadeIn(t3), run_time=1.2)
        ok = note("matches the exact answer through second order", 20, GREEN).move_to([-3.4, -2.4, 0])
        clamp_width(ok, 6.4)
        self.frac(168, 0.6, FadeIn(ok), run_time=0.6)
        self.snap("uniform")
        self.finish()


# ==========================================================================
# D8 -- is the ansatz map Poisson?  N_xi and the bracket matrix  (cues 169-176)
# ==========================================================================
class D8(SyncedScene):
    AUDIO_START, AUDIO_END = START["D8"], END["D8"]

    def construct(self):
        header = hdr("Is the Ansatz Map Poisson?")
        # cue 169: the real content of the construction: the ansatz map is a Poisson map
        self.at(169, Write(header), run_time=0.6)
        c1 = card("the real content of the Scovel-Weinstein construction:\nthe ansatz map is a Poisson map",
                  YELLOW, 28, 10.6).move_to([0, 0.8, 0])
        self.sync(CUES[169].start + 1.0)
        self.play(FadeIn(c1, shift=UP * 0.15), run_time=0.8)
        # cue 170: push the Lie-Poisson bracket down onto the eight numbers
        self.at(170, *bye(c1), run_time=0.4)
        a = card("Lie-Poisson bracket\non distributions", C_F, 24, 4.4).move_to([-4.2, 1.3, 0])
        b = card("a bracket on the\neight numbers of a particle", C_BASE, 24, 4.4).move_to([2.0, 1.3, 0])
        ar = Arrow(a.get_right(), b.get_left(), buff=0.1, color=WHITE, stroke_width=5)
        arl = note("push down through the ansatz", 20, YELLOW).next_to(ar, UP, buff=0.32)
        clamp_width(arl, 3.4)
        self.sync(CUES[170].start + 0.6)
        self.play(FadeIn(a), run_time=0.5)
        self.frac(170, 0.3, GrowArrow(ar), FadeIn(arl), FadeIn(b), run_time=0.9)
        res = card("a legitimate Poisson bracket whose Hamilton equations\nare exact solutions of the smooth Vlasov-Poisson system",
                   GREEN, 26, 10.8).move_to([0, -1.1, 0])
        self.frac(170, 0.65, FadeIn(res, shift=UP * 0.15), run_time=0.8)
        # cue 171-172: the paper does k = 2; for k = 3 we have to compute it
        self.at(171, *bye(a, b, ar, arl, res), run_time=0.4)
        k2 = chip("k = 2: stated abstractly in the paper, with the explicit bracket worked out", C_OK, 24, fill=0.08)
        k3 = chip("k = 3: we have to actually compute it", ORANGE, 28, fill=0.08)
        kk = VGroup(k2, k3).arrange(DOWN, buff=0.8).move_to([0, 0.4, 0])
        self.sync(CUES[171].start + 0.5)
        self.play(FadeIn(k2, shift=UP * 0.12), run_time=0.6)
        self.at(172, FadeIn(k3, shift=UP * 0.12), run_time=0.6)
        # cue 173-174: notation: the particle average of a test function
        self.at(173, *bye(kk), run_time=0.4)
        Nx = MathTex(r"N_\xi(x)", r":=", r"\pair{\Gamma_3(x)}{\xi}", font_size=56)
        Nx.move_to([0, 1.5, 0])
        self.sync(CUES[173].start + 0.4)
        self.play(Write(Nx), run_time=1.4)
        nn = note("the particle average of the test function xi(q, p)", 24, GREY_B).move_to([0, 0.5, 0])
        self.frac(173, 0.55, FadeIn(nn), run_time=0.5)
        vf = note("viewed as a function of the eight particle variables  x = (Q, P, psi*, p*, q*, A, B, C)", 22, YELLOW)
        vf.move_to([0, -0.5, 0])
        self.at(174, FadeIn(vf), run_time=0.6)
        # cue 175-176: the bracket matrix J
        self.at(175, *bye(Nx, nn, vf), run_time=0.4)
        grid = VGroup()
        labs = ["Q", "P", "psi*", "p*", "q*", "A", "B", "C"]
        for i in range(8):
            for j in range(8):
                c = Square(0.36, stroke_width=1.5, color=GREY_B)
                if i == j:
                    c.set_fill(GREY_D, 0.8)
                c.move_to([j * 0.36, -i * 0.36, 0])
                grid.add(c)
        grid.move_to([3.9, 0.0, 0])
        cl = VGroup(*[Text(l, font_size=14, color=GREY_B).next_to(grid[j], UP, buff=0.05) for j, l in enumerate(labs)])
        rl = VGroup(*[Text(l, font_size=14, color=GREY_B).next_to(grid[8 * i], LEFT, buff=0.06) for i, l in enumerate(labs)])
        Jn = note("J: an 8 x 8 antisymmetric matrix", 22, YELLOW).move_to([3.9, -2.0, 0])
        Fb = MathTex(r"\{F,G\}=\sum_{a,b}\partial_aF\ J_{ab}\ \partial_bG", font_size=44).move_to([-3.2, 0.8, 0])
        clamp_width(Fb, 7.0)
        self.sync(CUES[175].start + 0.3)
        self.play(FadeIn(grid), FadeIn(cl), FadeIn(rl), FadeIn(Jn), run_time=1.0)
        self.at(176, Write(Fb), run_time=1.6)
        wd = note("sum over pairs of variables:\nderivative of the first x matrix entry x derivative of the second", 20, GREY_B)
        wd.move_to([-3.2, -0.6, 0])
        clamp_width(wd, 6.4)
        self.frac(176, 0.5, FadeIn(wd), run_time=0.6)
        self.snap("jmatrix")
        self.finish()


# ==========================================================================
# D8_1 -- step 0 (linear functionals), step 1 (gradients)  (cues 177-185)
# ==========================================================================
class D8_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["D8_1"], END["D8_1"]

    def construct(self):
        header = hdr("Steps 0 and 1: Test Functions")
        # cue 177: enough to check the particle averages of test functions
        self.at(177, Write(header), run_time=0.6)
        c0 = card("Step 0: it is enough to check the simplest functionals:\nthe particle averages  N_xi  of test functions",
                  YELLOW, 26, 10.8).move_to([0, 1.0, 0])
        self.sync(CUES[177].start + 1.0)
        self.play(FadeIn(c0, shift=UP * 0.15), run_time=0.8)
        # cue 178-180: chain rule for general functionals; the Lie-Poisson bracket is the average of the canonical bracket
        self.at(178, c0.animate.scale(0.7).move_to([0, -3.0, 0]), run_time=0.6)
        l1 = MathTex(r"\partial_a\mathcal F=\partial_a N_{\xi},\qquad \xi=\frac{\delta\mathcal F}{\delta f}\ \text{(frozen at the current distribution)}",
                     font_size=36)
        l2 = MathTex(r"\partial_b\mathcal G=\partial_b N_{\eta},\qquad \eta=\frac{\delta\mathcal G}{\delta f}", font_size=36)
        l3 = MathTex(r"\{\mathcal F,\mathcal G\}_{\rm LP}=N_{\{\xi,\eta\}_{\rm can}}", font_size=40)
        for l in (l1, l2, l3):
            clamp_width(l, 12.0)
        l1.move_to([0, 1.2, 0])
        l2.move_to([0, 0.1, 0])
        l3.move_to([0, -1.1, 0])
        n1 = note("chain rule", 20, GREY_B).next_to(l1, UP, buff=0.12)
        self.sync(CUES[178].start + 1.0)
        self.play(Write(l1), FadeIn(n1), run_time=2.4)
        self.at(179, Write(l2), run_time=1.4)
        n3 = note("the Lie-Poisson bracket of the two is the average of the canonical bracket of the two test functions",
                  20, GREY_B).next_to(l3, DOWN, buff=0.2)
        self.at(180, Write(l3), FadeIn(n3), run_time=1.6)
        # cue 181-182: being a Poisson map = a single condition for all pairs of test functions
        self.at(181, *bye(c0, l1, l2, l3, n1, n3), run_time=0.5)
        R = MathTex(r"\sum_{a,b}\partial_aN_\xi\ J_{ab}\ \partial_bN_\eta", r"=", r"N_{\{\xi,\eta\}_{\rm can}}",
                    font_size=56)
        R.move_to([0, 1.2, 0])
        self.sync(CUES[181].start + 0.5)
        self.play(Write(R), run_time=1.8)
        pn = note("being a Poisson map is the same as this single condition, for every pair of smooth test functions",
                  22, YELLOW).move_to([0, -0.2, 0])
        self.frac(181, 0.5, FadeIn(pn), run_time=0.6)
        self.callout(182, R[0], "bracketing in the particle variables (through J)  ...", C_BASE,
                     pos=[0, -1.4, 0], f=0.0)
        self.callout(182, R[2], "...  must equal bracketing the test functions, then averaging", C_F,
                     pos=[0, -1.4, 0], f=0.5)
        # cue 183-184: mixed derivatives of the test function; derivative with respect to a moment
        self.at(183, *self.co_out(), *bye(R, pn), run_time=0.5)
        xab = MathTex(r"\xi_{ab}=\partial_q^{\,a}\partial_p^{\,b}\,\xi\,\Big|_{Z}", font_size=52).move_to([0, 1.7, 0])
        xn = note("the mixed derivative of the test function: a times in position, b times in momentum, at the base point",
                  20, GREY_B).move_to([0, 0.8, 0])
        self.sync(CUES[183].start + 0.3)
        self.play(Write(xab), FadeIn(xn), run_time=1.4)
        dm = MathTex(r"\partial_{m_{ab}}N_\xi=\frac{\xi_{ab}}{a!\,b!}", font_size=56, color=C_QUAD).move_to([0, -0.5, 0])
        dn = MathTex(r"\partial_{m_{00}}N_\xi=\xi,\quad\partial_{m_{01}}N_\xi=\xi_{01},\quad\partial_{B}N_\xi=\xi_{11},\quad\partial_{C}N_\xi=\tfrac12\xi_{02},\ \dots",
                     font_size=32)
        clamp_width(dn, 12.4)
        dn.move_to([0, -1.6, 0])
        self.at(184, Write(dm), run_time=1.4)
        self.frac(184, 0.5, Write(dn), run_time=1.8)
        # cue 185: derivative with respect to the base point raises the derivative order by one
        self.at(185, *bye(xab, xn, dm, dn), run_time=0.5)
        bq = MathTex(r"\partial_Q N_\xi=\sum_{i+j\le2}\frac{m_{ij}}{i!\,j!}\,\xi_{i+1,\,j}", font_size=48).move_to([0, 1.2, 0])
        bp = MathTex(r"\partial_P N_\xi=\sum_{i+j\le2}\frac{m_{ij}}{i!\,j!}\,\xi_{i,\,j+1}", font_size=48).move_to([0, -0.2, 0])
        self.sync(CUES[185].start + 0.4)
        self.play(Write(bq), run_time=1.6)
        self.play(Write(bp), run_time=1.6)
        up = note("moving the base point raises the order of every derivative of the test function by one", 22, YELLOW)
        up.move_to([0, -1.5, 0])
        self.frac(185, 0.7, FadeIn(up), run_time=0.6)
        self.snap("steps01")
        self.finish()


# ==========================================================================
# D8_2 -- step 2: what the moments must do  (cues 186-193)
# ==========================================================================
class D8_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["D8_2"], END["D8_2"]

    def construct(self):
        header = hdr("Step 2: What the Moments Must Do")
        # cue 186-187: how must each moment change?  test function = the single-particle energy h
        self.at(186, Write(header), run_time=0.6)
        q = card("how does each moment have to change in time?", YELLOW, 28, 9.6).move_to([0, 1.0, 0])
        self.sync(CUES[186].start + 1.2)
        self.play(FadeIn(q, shift=UP * 0.15), run_time=0.7)
        self.at(187, q.animate.scale(0.6).move_to([0, 2.0, 0]), run_time=0.6)
        hh = MathTex(r"\xi=h(q,p)\quad\text{the single-particle energy}", font_size=44, color=C_PHI).move_to([0, 1.4, 0])
        self.play(Write(hh), run_time=1.0)
        # cue 188-189: weak Vlasov: fixed test function; but here it also moves with the base point
        wv = MathTex(r"\frac{d}{dt}\pair{f}{\xi}=\pair{f}{\{\xi,h\}_{\rm can}}", font_size=44).move_to([0, 0.2, 0])
        self.at(188, Write(wv), run_time=1.6)
        mv = note("here the test function also moves, because the base point moves", 22, YELLOW).move_to([0, -0.9, 0])
        self.at(189, FadeIn(mv), run_time=0.6)
        # cue 190: Taylor-expand h about the base point, keep the moments that exist at k = 3
        self.at(190, *bye(hh, wv, mv, q), run_time=0.5)
        tay = MathTex(r"h(z)=\sum_{a+b\le2}\frac{h_{ab}}{a!\,b!}(q-Q)^a(p-P)^b+\cdots", font_size=44).move_to([0, 1.5, 0])
        self.sync(CUES[190].start + 0.4)
        self.play(Write(tay), run_time=1.8)
        ex = note("keeping only the moments that exist at k = 3 is exact:\nmoments of order three and higher are not driven by lower ones",
                  22, GREEN).move_to([0, 0.2, 0])
        self.frac(190, 0.5, FadeIn(ex), run_time=0.7)
        # cue 191: the base point obeys the usual Hamilton equations
        be = MathTex(r"\dot Q=h_{01},\qquad \dot P=-h_{10}", font_size=52, color=C_BASE).move_to([0, -1.2, 0])
        self.at(191, Write(be), run_time=1.2)
        # cue 192: h_ab = derivatives of the energy at the base point
        self.at(192, *bye(tay, ex), run_time=0.4)
        hab = MathTex(r"h_{ab}=\partial_q^{\,a}\partial_p^{\,b}h\,\Big|_{Z}", font_size=44).move_to([0, 1.5, 0])
        hn = note("labelled by how many times we differentiate in position and in momentum", 22, GREY_B).move_to([0, 0.5, 0])
        self.play(Write(hab), FadeIn(hn), run_time=1.2)
        # cue 193: the moment equations
        self.at(193, *bye(hab, hn, be), run_time=0.5)
        e1 = MathTex(r"\dot m_{10}=\partial_PN_h-m_{00}h_{01},\qquad \dot m_{01}=-\partial_QN_h+m_{00}h_{10}",
                     font_size=38, color=C_DIP)
        e2 = MathTex(r"\dot A=2h_{11}A+2h_{02}B,\quad \dot B=h_{02}C-h_{20}A,\quad \dot C=-2h_{20}B-2h_{11}C",
                     font_size=38, color=C_QUAD)
        for e in (e1, e2):
            clamp_width(e, 12.4)
        e1.move_to([0, 1.3, 0])
        e2.move_to([0, -0.3, 0])
        d1 = note("the dipole is pushed by the force on the blob", 22, C_DIP).next_to(e1, DOWN, buff=0.3)
        d2 = note("the three second moments are sheared and squeezed by the curvature of the energy", 22, C_QUAD)
        d2.next_to(e2, DOWN, buff=0.3)
        self.sync(CUES[193].start + 0.1)
        self.play(Write(e1), run_time=1.6)
        self.frac(193, 0.3, FadeIn(d1), run_time=0.5)
        self.frac(193, 0.45, Write(e2), run_time=1.8)
        self.frac(193, 0.8, FadeIn(d2), run_time=0.5)
        self.snap("step2")
        self.finish()


# ==========================================================================
# D8_3 -- step 3: read off the matrix  (cues 194-206)
# ==========================================================================
class D8_3(SyncedScene):
    AUDIO_START, AUDIO_END = START["D8_3"], END["D8_3"]

    def construct(self):
        header = hdr("Step 3: Read Off the Matrix")
        # cue 194-196: bookkeeping: xdot = {x, H} = J grad H, with H = N_h; match coefficients
        self.at(194, Write(header), run_time=0.6)
        df = MathTex(r"\dot x_b=\{x_b,H\}=\sum_aJ_{ba}\,\partial_aH,\qquad H=N_h", font_size=46).move_to([0, 1.2, 0])
        self.at(195, Write(df), run_time=1.6)
        mc = chip("so we just match coefficients", YELLOW, 28, fill=0.08).move_to([0, -0.2, 0])
        self.at(196, FadeIn(mc, shift=UP * 0.12), run_time=0.6)
        # cue 197-198: each right-hand side as a combination of derivatives of N_h, with energy-independent coefficients
        t1 = note("write each right-hand side as a combination of derivatives of N_h,\nwith coefficients that do not depend on the energy",
                  22, GREY_B).move_to([0, -1.5, 0])
        self.at(197, FadeIn(t1), run_time=0.6)
        t2 = note("everything has to work for every energy at once: that is what forces the coefficients", 22, GREEN)
        t2.move_to([0, -2.5, 0])
        self.at(198, FadeIn(t2), run_time=0.6)
        # cue 199-201: read off rows
        self.at(199, *bye(mc, t1, t2), df.animate.scale(0.6).move_to([0, 2.15, 0]), run_time=0.6)
        rows = [
            (r"\dot Q=h_{01}=\partial_{m_{01}}N_h", r"\{Q,m_{01}\}=1", BLUE),
            (r"\dot m_{10}=\partial_PN_h-m_{00}\,\partial_{m_{01}}N_h", r"\{m_{10},P\}=1,\ \{m_{10},m_{01}\}=-m_{00}", C_DIP),
            (r"\dot A=2A\,\partial_BN_h+4B\,\partial_CN_h", r"\{A,B\}=2A,\ \{A,C\}=4B", C_QUAD),
            (r"\dot B=2C\,\partial_CN_h-2A\,\partial_AN_h", r"\{B,A\}=-2A,\ \{B,C\}=2C", C_QUAD),
        ]
        grp = []
        for i, (l, r, c) in enumerate(rows):
            y = 1.15 - 0.95 * i
            tl = tex(l, 32, c)
            clamp_width(tl, 7.4)
            tl.move_to([-6.4, y, 0], aligned_edge=LEFT)
            ar = tex(r"\Rightarrow", 32).move_to([1.5, y, 0])
            tr = tex(r, 32, c)
            clamp_width(tr, 4.7)
            tr.move_to([2.1, y, 0], aligned_edge=LEFT)
            grp.append(VGroup(tl, ar, tr))
        self.sync(CUES[199].start + 0.3)
        self.play(FadeIn(grp[0], shift=UP * 0.1), run_time=0.9)
        c199 = note("the base point position changes at the rate of the momentum-dipole derivative", 20, GREY_B)
        c199.move_to([0, -2.9, 0])
        self.frac(199, 0.5, FadeIn(c199), run_time=0.5)
        self.at(200, FadeOut(c199), FadeIn(grp[1], shift=UP * 0.1), run_time=0.9)
        c201 = note("with  dN_h/dA = h20/2,  dN_h/dB = h11,  dN_h/dC = h02/2", 20, GREY_B).move_to([0, -2.9, 0])
        self.at(201, FadeIn(grp[2], shift=UP * 0.1), FadeIn(c201), run_time=0.9)
        self.frac(201, 0.5, FadeIn(grp[3], shift=UP * 0.1), run_time=0.9)
        # cue 202-204: each bracket read off twice, opposite signs: antisymmetry falls out
        self.at(202, FadeOut(c201), run_time=0.3)
        r1 = hilite(grp[2][2], YELLOW)
        r2 = hilite(grp[3][2], YELLOW)
        self.play(Create(r1), Create(r2), run_time=0.7)
        t3 = note("each bracket gets read off twice: once from each of its two variables", 22, YELLOW)
        t3.move_to([0, -2.9, 0])
        self.at(203, FadeIn(t3), run_time=0.5)
        t4 = note("the two readings always come out with opposite signs: antisymmetry is not imposed, it falls out",
                  22, GREEN).move_to([0, -2.9, 0])
        self.at(204, FadeOut(t3), FadeIn(t4), run_time=0.6)
        # cue 205-206: the gradients of N_xi span all eight directions: nothing left free
        self.at(205, *bye(r1, r2, t4), run_time=0.4)
        t5 = note("the gradients of N_xi, as xi runs over all monomials up to degree 3, span all eight directions",
                  22, YELLOW).move_to([0, -2.9, 0])
        self.play(FadeIn(t5), run_time=0.6)
        t6 = card("no freedom is left: this matrix is the only one that can satisfy the condition", GREEN, 26, 11.0)
        t6.move_to([0, -2.9, 0])
        self.at(206, FadeOut(t5), FadeIn(t6, shift=UP * 0.1), run_time=0.7)
        self.snap("readoff")
        self.finish()


# ==========================================================================
# D8_4 -- the k = 3 bracket (the result)  (cues 207-209)
# ==========================================================================
class D8_4(SyncedScene):
    AUDIO_START, AUDIO_END = START["D8_4"], END["D8_4"]

    def construct(self):
        header = hdr("The k = 3 Bracket")
        self.add(header)
        top = MathTex(r"\{Q,m_{01}\}=1,\qquad\{P,m_{10}\}=-1,\qquad\{m_{10},m_{01}\}=-m_{00}",
                      font_size=46, color=C_BASE)
        bot = MathTex(r"\{A,B\}=2A,\qquad\{A,C\}=4B,\qquad\{B,C\}=2C", font_size=46, color=C_QUAD)
        clamp_width(top, 12.0)
        clamp_width(bot, 12.0)
        top.move_to([0, 0.8, 0])
        bot.move_to([0, -0.6, 0])
        box = SurroundingRectangle(VGroup(top, bot), color=YELLOW, buff=0.35, corner_radius=0.12)
        lead = note("the only nonzero brackets, up to antisymmetry:", 24, GREY_B).move_to([0, 1.9, 0])
        self.at(207, FadeIn(lead), Write(top), Write(bot), Create(box), run_time=2.4)
        k2 = note("k = 2: unchanged", 24, C_BASE).move_to([0, -2.0, 0])
        self.callout(208, top, None, C_BASE, rect=True, f=0.0)
        self.play(FadeIn(k2), run_time=0.5)
        k3 = note("new at k = 3: how the size and tilt of the blob mix together", 24, C_QUAD).move_to([0, -2.0, 0])
        self.at(209, *self.co_out(), FadeOut(k2), run_time=0.3)
        self.play(FadeIn(hilite(bot, C_QUAD)), FadeIn(k3), run_time=0.7)
        self.snap("bracket3")
        self.finish()


# ==========================================================================
# D9 -- the reduced Hamiltonian  (cues 210-219)
# ==========================================================================
class D9(SyncedScene):
    AUDIO_START, AUDIO_END = START["D9"], END["D9"]

    def construct(self):
        header = hdr("The Reduced Hamiltonian")
        # cue 210: equations of motion: put the ansatz into the Hamiltonian from the start
        self.at(210, Write(header), run_time=0.6)
        c = card("equations of motion:\nput the ansatz into the Hamiltonian from the start", YELLOW, 28, 10.0)
        c.move_to([0, 0.8, 0])
        self.sync(CUES[210].start + 1.0)
        self.play(FadeIn(c, shift=UP * 0.15), run_time=0.8)
        # cue 211-212: smooth potential; the functional derivative of the energy = single particle energy
        self.at(211, *bye(c), run_time=0.4)
        hs = MathTex(r"h(q,p)=\frac{p^2}{2m}+\varphi_s(q)", font_size=60).move_to([0, 1.2, 0])
        sn = note("the field is smoothed with the shape function: phi_s is the smooth potential", 22, C_PHI)
        sn.move_to([0, 2.3, 0])
        self.sync(CUES[211].start + 0.5)
        self.play(FadeIn(sn), run_time=0.5)
        self.frac(211, 0.4, Write(hs), run_time=1.6)
        fn = note("the functional derivative of the energy becomes the energy of a single particle in the field", 22,
                  GREY_B).move_to([0, 0.0, 0])
        self.frac(211, 0.75, FadeIn(fn), run_time=0.6)
        self.callout(212, hs, "its kinetic energy plus the smooth potential", YELLOW, pos=[0, -1.1, 0])
        t213 = card("total energy = kinetic energy of the blobs + energy of the fields they create", GREEN, 26, 11.4)
        t213.move_to([0, -2.1, 0])
        self.at(213, FadeIn(t213, shift=UP * 0.12), run_time=0.7)
        # cue 214: H(x) explicitly; charge density only sees pure-position moments
        self.at(214, *self.co_out(), *bye(hs, sn, fn, t213), run_time=0.5)
        Hx = MathTex(r"H(x)=\sum_a\Bigl[", r"\frac{m_{00}P^2}{2m}+\frac{m_{01}P}{m}+\frac{m_{02}}{2m}", r"\Bigr]",
                     r"+\frac12\int\rho_s\,\varphi_s\,dq", font_size=44)
        clamp_width(Hx, 12.2)
        Hx.move_to([0, 1.5, 0])
        self.sync(CUES[214].start + 0.4)
        self.play(Write(Hx), run_time=2.0)
        self.callout(214, Hx[1], "the particle average of the kinetic energy: its value, slope and curvature in momentum",
                     BLUE, pos=[0, 0.3, 0], f=0.25)
        rho = MathTex(r"\rho=\sum_{a=0}^{k-1}\frac{(-1)^a}{a!}\,m_{a0}\,\delta^{(a)}(q-Q)", font_size=44,
                      color=C_PHI).move_to([0, -1.0, 0])
        rn = note("the charge density the field sees: integrate the ansatz over momentum,\nwhich kills every term with a momentum derivative",
                  22, C_PHI).move_to([0, -2.1, 0])
        self.frac(214, 0.55, Write(rho), run_time=1.6)
        self.frac(214, 0.8, FadeIn(rn), run_time=0.6)
        # cue 215-217: the field only sees pure-position moments; the tilt never appears
        self.at(215, *self.co_out(), *bye(Hx, rho, rn), run_time=0.5)
        cellspec = [(0, 0, "m00", C_PHI), (1, 0, "m10", C_PHI), (2, 0, "m20", C_PHI),
                    (0, 1, "m01", C_BASE), (1, 1, "m11", GREY_B), (0, 2, "m02", C_BASE)]
        cells = {}
        gcell = VGroup()
        for i, j, lab, col in cellspec:
            sq_ = RoundedRectangle(corner_radius=0.08, width=1.2, height=0.8, color=col, fill_color=col,
                                   fill_opacity=0.12 if col != GREY_B else 0.0, stroke_width=3)
            t = Text(lab, font_size=24, color=col)
            g = VGroup(sq_, t)
            t.move_to(sq_)
            g.move_to([-2.6 + 1.4 * i, 0.9 - 1.0 * j, 0])
            cells[(i, j)] = g
            gcell.add(g)
        ax_i = note("powers of the position offset i  ->", 18, GREY_B).move_to([-1.2, 1.6, 0])
        ax_j = note("powers of the momentum offset j", 18, GREY_B).rotate(PI / 2).move_to([-4.6, -0.1, 0])
        self.sync(CUES[215].start + 0.4)
        self.play(FadeIn(gcell, lag_ratio=0.1), FadeIn(ax_i), FadeIn(ax_j), run_time=1.0)
        lab1 = note("pure-position moments: seen by the field", 22, C_PHI).move_to([3.9, 0.9, 0])
        clamp_width(lab1, 4.8)
        self.frac(215, 0.4, FadeIn(lab1), *[Indicate(cells[(i, 0)], color=C_PHI) for i in range(3)], run_time=1.0)
        lab2 = note("anything with a momentum factor, like the tilt m11:\nnever appears in the Hamiltonian at all", 22, GREY_B)
        lab2.move_to([3.9, -0.3, 0])
        clamp_width(lab2, 4.8)
        self.at(216, FadeIn(lab2), Indicate(cells[(1, 1)], color=RED), run_time=1.0)
        lab3 = note("only m01 and m02 appear,\nthrough the kinetic energy", 22, C_BASE).move_to([3.9, -1.5, 0])
        clamp_width(lab3, 4.8)
        self.at(217, FadeIn(lab3), Indicate(cells[(0, 1)], color=C_BASE), Indicate(cells[(0, 2)], color=C_BASE),
                run_time=1.0)
        self.snap("cells")
        # cue 218-219: gradient of H = particle average of the single-particle energy
        self.at(218, *bye(gcell, ax_i, ax_j, lab1, lab2, lab3), run_time=0.5)
        gr = MathTex(r"\frac{\partial H}{\partial m_{ij}}=\frac{\partial_q^{\,i}\partial_p^{\,j}\,h(Z)}{i!\,j!}", font_size=64,
                     color=YELLOW).move_to([0, 0.8, 0])
        gn = note("the gradient of the Hamiltonian is the particle average of the single-particle energy", 22, GREY_B)
        gn.move_to([0, -0.7, 0])
        self.sync(CUES[218].start + 0.4)
        self.play(FadeIn(gn), run_time=0.6)
        self.at(219, Write(gr), run_time=1.6)
        gm = note("the derivative with respect to a moment: the matching derivative of the energy at the base point, over the factorials",
                  20, YELLOW).move_to([0, -1.6, 0])
        self.frac(219, 0.5, FadeIn(gm), run_time=0.6)
        self.snap("reducedH")
        self.finish()


# ==========================================================================
# D9_1 -- equations of motion, route 2 derivation  (cues 220-232)
# ==========================================================================
class D9_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["D9_1"], END["D9_1"]

    def construct(self):
        header = hdr("Equations of Motion: Two Routes")
        # cue 220-222: two routes
        self.at(220, Write(header), run_time=0.6)
        r1 = card("Route 1", C_BASE, 28, 5.2)
        r2 = card("Route 2", C_QUAD, 28, 5.2)
        r1.move_to([-3.4, 1.4, 0])
        r2.move_to([3.4, 1.4, 0])
        self.sync(CUES[220].start + 0.5)
        self.play(FadeIn(r1), FadeIn(r2), run_time=0.6)
        e1 = MathTex(r"\dot x=J\,\nabla H", font_size=48, color=C_BASE).move_to([-3.4, 0.2, 0])
        n1 = note("time derivative of the bracket matrix times the gradient of the Hamiltonian", 20, GREY_B)
        n1.move_to([-3.4, -0.7, 0])
        clamp_width(n1, 5.6)
        self.at(221, Write(e1), FadeIn(n1), run_time=1.2)
        n2 = note("does not touch the matrix at all:\nthe more illuminating of the two", 22, C_QUAD).move_to([3.4, 0.2, 0])
        self.at(222, FadeIn(n2), run_time=0.7)
        # cue 223-224: pick a test function, ask how its average changes, Taylor-expand the force
        self.at(223, *bye(r1, e1, n1, r2, n2), run_time=0.5)
        st = [("pick a simple test function", C_BASE), ("ask how its average changes in time", C_BASE),
              ("Taylor-expand the force about the base point", C_QUAD)]
        sc = VGroup(*[chip(t, c, 26, fill=0.08) for t, c in st]).arrange(RIGHT, buff=0.35).move_to([0, 1.3, 0])
        clamp_width(sc, 12.6)
        self.sync(CUES[223].start + 0.4)
        self.play(FadeIn(sc, lag_ratio=0.4), run_time=2.4)
        cn = card("the terms that just move the base point cancel;\nwhat is left are the moment equations", GREEN, 26, 9.6)
        cn.move_to([0, -0.8, 0])
        self.at(224, FadeIn(cn, shift=UP * 0.12), run_time=0.8)
        # cue 225: the test function u^i v^j; weak Vlasov
        self.at(225, *bye(sc, cn), run_time=0.5)
        uv = MathTex(r"\xi=u^i\,v^j,\qquad u=q-Q,\quad v=p-P", font_size=48).move_to([0, 1.6, 0])
        self.sync(CUES[225].start + 0.4)
        self.play(Write(uv), run_time=1.4)
        wk = MathTex(r"\dot m_{ij}=\frac{d}{dt}\pair{f}{u^iv^j}", font_size=44).move_to([0, 0.4, 0])
        wn = note("use the weak form of Vlasov", 22, GREY_B).move_to([0, -0.5, 0])
        self.frac(225, 0.5, Write(wk), FadeIn(wn), run_time=1.4)
        # cue 226-228: rate along particle paths + two correction terms from the moving base point
        self.at(226, *bye(wn), wk.animate.become(
            MathTex(r"\dot m_{ij}=\pair{f}{\{u^iv^j,h\}_{\rm can}}", font_size=44).move_to([0, 0.4, 0])), run_time=0.8)
        cor = MathTex(r"-\ i\,\dot Q\,m_{i-1,j}\ -\ j\,\dot P\,m_{i,j-1}", font_size=44, color=YELLOW).move_to([0, -0.8, 0])
        self.at(227, FadeIn(cor), run_time=0.8)
        cn2 = note("the extra dependence on the moving base point: one correction from the position motion,\none from the momentum motion",
                   20, YELLOW).move_to([0, -1.9, 0])
        clamp_width(cn2, 12.2)
        self.at(228, FadeIn(cn2), run_time=0.6)
        # cue 229: the bracket of the test function with the energy
        self.at(229, *bye(uv, wk, cor, cn2), run_time=0.5)
        br = MathTex(r"\{u^iv^j,h\}_{\rm can}=i\,u^{i-1}v^{j}\,\partial_ph\ -\ j\,u^{i}v^{j-1}\,\partial_qh", font_size=44)
        clamp_width(br, 12.2)
        br.move_to([0, 1.4, 0])
        self.sync(CUES[229].start + 0.4)
        self.play(Write(br), run_time=2.0)
        bn = note("position-offset power times the momentum derivative of the energy,\nminus momentum-offset power times the position derivative",
                  20, GREY_B).move_to([0, 0.2, 0])
        clamp_width(bn, 12.2)
        self.frac(229, 0.6, FadeIn(bn), run_time=0.6)
        # cue 230: Taylor expand the force; velocity = P/m + v/m
        tx = MathTex(r"\partial_ph=\frac{P+v}{m},\qquad \partial_qh=\varphi_s'(Q)+\sum_{a\ge1}\frac{\varphi_s^{(a+1)}(Q)}{a!}\,u^a",
                     font_size=40)
        clamp_width(tx, 12.4)
        tx.move_to([0, -1.2, 0])
        self.at(230, Write(tx), run_time=2.4)
        # cue 231: base velocity and base force terms cancel; what is left is the hierarchy
        self.at(231, *bye(br, bn, tx), run_time=0.5)
        cc = note("the base-velocity and base-force terms cancel against the base point's own equations of motion;\nwhat is left:",
                  22, GREEN).move_to([0, 1.8, 0])
        clamp_width(cc, 12.2)
        hi = MathTex(r"\dot m_{ij}=\frac im\,m_{i-1,j+1}\;-\;j\sum_{a\ge1}\frac{\varphi_s^{(a+1)}(Q)}{a!}\,m_{i+a,\,j-1}",
                     font_size=48)
        clamp_width(hi, 12.2)
        hi.move_to([0, 0.2, 0])
        self.sync(CUES[231].start + 0.3)
        self.play(FadeIn(cc), run_time=0.5)
        self.frac(231, 0.35, Write(hi), run_time=2.4)
        # cue 232: every moment of order >= k set to zero
        tz = card("with every moment of order k or higher equal to zero", YELLOW, 26, 9.6).move_to([0, -1.5, 0])
        self.at(232, FadeIn(tz, shift=UP * 0.12), run_time=0.7)
        self.snap("route2")
        self.finish()


# ==========================================================================
# D9_2 -- the hierarchy; the truncation is exact  (cues 233-242)
# ==========================================================================
class D9_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["D9_2"], END["D9_2"]

    def construct(self):
        header = hdr("The Moment Hierarchy")
        self.add(header)
        bp = MathTex(r"\dot Q=\frac Pm,\qquad \dot P=-\varphi_s'(Q)", font_size=44).move_to([0, 1.5, 0])
        hi = MathTex(r"\dot m_{ij}=", r"\frac im\,m_{i-1,j+1}", r"-", r"j\sum_{a\ge1}\frac{\varphi_s^{(a+1)}(Q)}{a!}\,m_{i+a,\,j-1}",
                     font_size=48)
        hi[1].set_color(C_BASE)
        hi[3].set_color(C_PHI)
        clamp_width(hi, 12.2)
        hi.move_to([0, 0.1, 0])
        box = SurroundingRectangle(VGroup(bp, hi), color=GREY_B, buff=0.3, corner_radius=0.1)
        self.add(bp, hi, box)
        # cue 233-234: drift
        self.callout(233, hi[1], "the first term in each moment equation is the drift", C_BASE, pos=[0, -1.5, 0])
        self.callout(234, hi[1], "motion in position at a speed set by momentum turns a position moment into a momentum moment",
                     C_BASE, pos=[0, -1.5, 0])
        # cue 235-236: force
        self.callout(235, hi[3], "the second is the force", C_PHI, pos=[0, -1.5, 0])
        self.callout(236, hi[3], "the field, expanded about the base point through its derivatives, couples each moment\n"
                     "to ones with more position factors and one fewer momentum factor", C_PHI, pos=[0, -1.5, 0])
        # cue 237-240: the truncation is exact: higher drive lower, never the reverse
        self.at(237, *self.co_out(), *bye(bp, box, hi), run_time=0.5)
        names = ["order 0", "order 1", "order 2", "order >= k"]
        cols = [GREY_B, C_DIP, C_QUAD, GREY_D]
        bx = VGroup(*[VGroup(RoundedRectangle(corner_radius=0.1, width=2.3, height=1.0, color=c, fill_color=c,
                                              fill_opacity=0.12 if i < 3 else 0.0, stroke_width=3),
                             Text(n, font_size=26, color=c)) for i, (n, c) in enumerate(zip(names, cols))])
        for b in bx:
            b[1].move_to(b[0])
        bx.arrange(RIGHT, buff=1.0).move_to([0, 0.5, 0])
        ars = VGroup(*[Arrow(bx[i + 1].get_left(), bx[i].get_right(), buff=0.08, color=YELLOW, stroke_width=5)
                       for i in range(3)])
        self.sync(CUES[237].start + 0.2)
        self.play(FadeIn(bx), run_time=0.6)
        self.play(*[GrowArrow(a) for a in ars], run_time=0.8)
        tn = note("the truncation is exact for this ansatz: it is not a closure assumption", 24, GREEN).move_to([0, -1.0, 0])
        self.at(238, FadeIn(tn), run_time=0.6)
        t239 = note("a moment of order k or higher is driven only by moments of order k or higher", 22, YELLOW)
        t239.move_to([0, -1.8, 0])
        self.at(239, FadeIn(t239), run_time=0.6)
        z0 = tex(r"=0", 36, GREEN).next_to(bx[3], DOWN, buff=0.15)
        self.at(240, FadeIn(z0), run_time=0.5)
        t240 = note("if they start at zero, they stay at zero", 22, GREEN).move_to([0, -2.6, 0])
        self.frac(240, 0.4, FadeIn(t240), run_time=0.5)
        # cue 241-242: route 1 gives the same; agreement to ~1e-16
        self.at(241, *bye(bx, ars, tn, t239, z0, t240), run_time=0.5)
        a = chip("Route 1:  J grad H", C_BASE, 28, fill=0.08).move_to([-3.9, 0.8, 0])
        b = chip("Route 2:  moment hierarchy", C_QUAD, 28, fill=0.08).move_to([3.9, 0.8, 0])
        eqs = tex(r"=", 50).move_to([0, 0.8, 0])
        self.sync(CUES[241].start + 0.3)
        self.play(FadeIn(a), FadeIn(eqs), FadeIn(b), run_time=0.8)
        ag = card("the two routes agree to about 1e-16 in the code", GREEN, 28, 9.4).move_to([0, -1.0, 0])
        self.at(242, FadeIn(ag, shift=UP * 0.12), run_time=0.8)
        self.snap("hierarchy_eq")
        self.finish()


# ==========================================================================
# D9_3 -- the k = 3 equations, read physically  (cues 243-249)
# ==========================================================================
class D9_3(SyncedScene):
    AUDIO_START, AUDIO_END = START["D9_3"], END["D9_3"]

    def construct(self):
        header = hdr("The k = 3 Equations")
        self.at(243, Write(header), run_time=0.6)
        l1 = MathTex(r"\dot Q=\frac Pm,\qquad \dot P=-\varphi_s'(Q),\qquad \dot m_{00}=0", font_size=38, color=C_BASE)
        l2 = MathTex(r"\dot m_{10}=\frac{m_{01}}m,\qquad \dot m_{01}=-\varphi_s''(Q)\,m_{10}", r"-\tfrac12\varphi_s'''(Q)\,A",
                     font_size=38, color=C_DIP)
        l3 = MathTex(r"\dot A=\frac{2B}m,\qquad \dot B=\frac Cm-\varphi_s''(Q)\,A,\qquad \dot C=-2\varphi_s''(Q)\,B",
                     font_size=38, color=C_QUAD)
        l2[1].set_color(ORANGE)
        for l in (l1, l2, l3):
            clamp_width(l, 7.6)
        l1.move_to([-2.6, 1.6, 0])
        l2.move_to([-2.6, 0.5, 0])
        l3.move_to([-2.6, -0.6, 0])
        self.sync(CUES[243].start + 0.6)
        self.play(Write(l1), run_time=1.0)
        self.play(Write(l2), run_time=1.2)
        self.play(Write(l3), run_time=1.2)
        # cue 244: base point is an ordinary particle; the weight never changes
        self.callout(244, l1, "the base point is an ordinary\nparticle, and the weight\nnever changes", C_BASE,
                     pos=[4.3, 1.6, 0], size=20)
        # cue 245: the dipole: linearized equation with the tidal force
        self.callout(245, l2, "the dipole: a displacement and a\nmomentum offset obeying the linearized\nequation, with tidal force phi''",
                     C_DIP, pos=[4.3, 0.2, 0], size=20)
        # cue 246-247: the second moments evolve like a covariance matrix; sheared and squeezed
        ax = phase_axes([3.9, -1.9], w=4.2, h=1.9, xr=3.0, yr=1.4)
        t = ValueTracker(0.0)
        M0 = np.array([[0.30, 0.0], [0.0, 0.30]])

        def blob():
            tt = t.get_value()
            r = 0.55
            Phi = np.array([[math.cosh(r * tt), math.sinh(r * tt) / r], [r * math.sinh(r * tt), math.cosh(r * tt)]])
            M = Phi @ M0 @ Phi.T
            return cov_ellipse(ax, M, (0, 0), scale=1.0, color=C_QUAD, fill=0.3)
        bl = always_redraw(blob)
        cov = MathTex(r"\dot M=DX\,M+M\,DX^{\top}", font_size=44, color=C_QUAD).move_to([-2.6, -1.9, 0])
        self.callout(246, l3, "second moments evolve like a\ncovariance matrix; DX = Jacobian\nof the phase-space flow",
                     C_QUAD, pos=[4.3, 0.2, 0], size=20)
        self.play(Write(cov), FadeIn(ax), FadeIn(ax.q_lab), FadeIn(ax.p_lab), FadeIn(bl), run_time=1.0)
        self.at(247, t.animate.set_value(2.2), run_time=7.0, rate_func=smooth)
        self.callout(247, l2[1], "the one term that couples levels:\nthe curvature of the force acting\non the size of the blob",
                     ORANGE, pos=[4.3, 0.2, 0], f=0.55, size=20)
        # cue 248-249: higher moments drive lower ones, never the reverse
        self.snap("k3mid")
        bl.clear_updaters()
        self.at(248, *self.co_out(), *bye(l1, l2, l3, cov, ax, ax.q_lab, ax.p_lab, bl), run_time=0.5)
        gen = MathTex(r"\dot m_{ij}\ \text{contains only moments of order}\ \ge i+j", font_size=48).move_to([0, 1.2, 0])
        self.sync(CUES[248].start + 0.5)
        self.play(Write(gen), run_time=1.6)
        ow = card("higher moments drive lower ones, never the reverse:\nthis one-way structure is the key to everything that follows",
                  YELLOW, 28, 10.6).move_to([0, -0.9, 0])
        self.at(249, FadeIn(ow, shift=UP * 0.12), run_time=0.8)
        self.snap("k3eqs")
        self.finish()


# ==========================================================================
# shared helpers for the numerics scenes (D10 ... D15)
# ==========================================================================
def f0_fun(q, p):
    """Initial condition of the model problem (script): Maxwellian x (1 + 0.5 cos 0.5 q)."""
    return np.exp(-p ** 2 / 2) / np.sqrt(2 * np.pi) * (1 + 0.5 * np.cos(0.5 * q))


F0_MAX = 1.5 / np.sqrt(2 * np.pi)


def heat_cells(ax, nq, npp, xr, yr, gamma=1.0, stroke=1.2):
    """A grid of rectangles over the (q, p) axes, shaded by f0 at the cell centre."""
    cells = {}
    grp = VGroup()
    dq, dp = 2 * xr / nq, 2 * yr / npp
    for i in range(nq):
        for j in range(npp):
            q0, p0 = -xr + i * dq, -yr + j * dp
            a, b = ax.c2p(q0, p0), ax.c2p(q0 + dq, p0 + dp)
            w = f0_fun(q0 + dq / 2, p0 + dp / 2) / F0_MAX
            r = Rectangle(width=abs(b[0] - a[0]), height=abs(b[1] - a[1]), stroke_width=stroke,
                          stroke_color=GREY_B, fill_color=C_BASE, fill_opacity=min(0.9, 0.05 + 0.8 * w ** gamma))
            r.move_to((a + b) / 2)
            cells[(i, j)] = r
            grp.add(r)
    return grp, cells


def cell_centroid(q0, q1, p0, p1):
    """Weighted centroid of f0 over a cell (10-point Gauss-Legendre, as in the video)."""
    x, w = np.polynomial.legendre.leggauss(10)
    qs = (q1 - q0) / 2 * x + (q1 + q0) / 2
    ps = (p1 - p0) / 2 * x + (p1 + p0) / 2
    Q, P = np.meshgrid(qs, ps, indexing="ij")
    W = np.outer(w, w) * f0_fun(Q, P)
    return (W * Q).sum() / W.sum(), (W * P).sum() / W.sum()


# ==========================================================================
# D10 -- from distribution to decorated particles  (cues 250-257)
# ==========================================================================
class D10(SyncedScene):
    AUDIO_START, AUDIO_END = START["D10"], END["D10"]

    def construct(self):
        header = hdr("From Distributions to Particles")
        self.at(250, Write(header), run_time=0.6)
        c = card("how do we turn an initial distribution\ninto decorated particles?", YELLOW, 30, 10.0)
        c.move_to([0, 0.6, 0])
        self.sync(CUES[250].start + 1.0)
        self.play(FadeIn(c, shift=UP * 0.15), run_time=0.8)
        # cue 251: the moments are defined: just compute them
        xr, yr = 2 * PI, 3.0
        ax = phase_axes([-3.3, -0.5], w=6.0, h=3.4, xr=xr, yr=yr)
        grid, cells = heat_cells(ax, 8, 6, xr, yr)
        sch = note("schematic grid; shading = f0", 18, GREY_B).next_to(ax, DOWN, buff=0.15)
        self.at(251, *bye(c), run_time=0.4)
        self.play(FadeIn(ax), FadeIn(ax.q_lab), FadeIn(ax.p_lab), FadeIn(grid), FadeIn(sch), run_time=0.9)
        # cue 252: chop phase space into cells; base point; the moment integrals
        sel = cells[(4, 3)]
        selbox = hilite(sel, YELLOW, buff=0.0, sw=5)
        q0, q1 = 0.0, 2 * xr / 8
        p0, p1 = 0.0, 1.0
        qc, pc = cell_centroid(q0, q1, p0, p1)
        base = Dot(ax.c2p(qc, pc), radius=0.07, color=C_BASE)
        mt = MathTex(r"m_{ij}=\int_{\rm cell}f\,(q-Q)^i(p-P)^j\,dq\,dp", font_size=40, color=YELLOW)
        clamp_width(mt, 6.0)
        mt.move_to([3.7, 1.5, 0])
        mn = note("one integral per moment of order below k,\nfor each cell, about its base point (Q, P)", 20, GREY_B)
        mn.move_to([3.7, 0.5, 0])
        self.at(252, Create(selbox), FadeIn(base), Write(mt), FadeIn(mn), run_time=1.6)
        # cue 253: ten-point Gauss-Legendre quadrature
        self.at(253, *bye(mt, mn), run_time=0.4)
        W, H_ = 3.6, 2.4
        inset = Rectangle(width=W, height=H_, color=YELLOW, stroke_width=3).move_to([3.7, 0.4, 0])
        gx, _ = np.polynomial.legendre.leggauss(10)
        dots = VGroup(*[Dot(inset.get_center() + np.array([x * W / 2 * 0.97, y * H_ / 2 * 0.97, 0]), radius=0.028,
                            color=C_QUAD) for x in gx for y in gx])
        gn = note("10 x 10 Gauss-Legendre nodes in the cell:\naccurate to roundoff for this smooth f", 20, C_QUAD)
        gn.move_to([3.7, -1.3, 0])
        self.sync(CUES[253].start + 0.5)
        self.play(FadeIn(inset), run_time=0.4)
        self.play(FadeIn(dots, lag_ratio=0.02), FadeIn(gn), run_time=1.6)
        # cue 254-256: centroid vs cell centre
        self.at(254, *bye(dots, gn), run_time=0.4)
        cen = Square(0.2, color=WHITE, stroke_width=3).move_to(inset.get_center())
        fx = ((qc - q0) / (q1 - q0) - 0.5) * W
        fy = ((pc - p0) / (p1 - p0) - 0.5) * H_
        cro = Dot(inset.get_center() + np.array([fx, fy, 0]), radius=0.09, color=C_BASE)
        t_c = note("cell centre", 20, WHITE).next_to(cen, UP, buff=0.12)
        self.sync(CUES[254].start + 0.8)
        self.play(FadeIn(cen), FadeIn(t_c), run_time=0.5)
        t_g = note("centroid (weighted by f)", 20, C_BASE).next_to(cro, DOWN, buff=0.15)
        self.at(255, FadeIn(cro), FadeIn(t_g), run_time=0.6)
        t_n = note("with the centroid as base point, the dipole moments of the cell vanish", 20, GREY_B)
        t_n.move_to([3.7, -1.9, 0])
        clamp_width(t_n, 5.4)
        self.frac(255, 0.6, FadeIn(t_n), run_time=0.5)
        t_e = card("everything below uses a centroid", C_BASE, 24, 5.2).move_to([3.7, 2.1, 0])
        self.at(256, FadeIn(t_e, shift=DOWN * 0.1), run_time=0.6)
        # cue 257: drop cells below 1e-9 of the largest weight
        self.at(257, *bye(inset, cen, cro, t_c, t_g, t_n, t_e, selbox, base), run_time=0.5)
        far = VGroup(*[cells[(i, j)] for i in range(8) for j in (0, 5)])
        fr = VGroup(*[Rectangle(width=r.width, height=r.height, color=C_BAD, stroke_width=2).move_to(r) for r in far])
        dn = card("cells with weight below 1e-9\nof the largest are dropped;\nthe discarded mass is negligible", C_BAD, 22, 5.0)
        dn.move_to([3.7, 0.4, 0])
        self.sync(CUES[257].start + 0.5)
        self.play(Create(fr), FadeIn(dn, shift=UP * 0.1), run_time=1.0)
        self.play(far.animate.set_fill(opacity=0.0), run_time=0.8)
        self.snap("cells")
        self.finish()


# ==========================================================================
# D10_1 -- the cell does not need to be square  (cues 258-262)
# ==========================================================================
class D10_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["D10_1"], END["D10_1"]

    def construct(self):
        header = hdr("Cell Shape Matters")
        self.at(258, Write(header), run_time=0.6)
        c = card("a point I got wrong at first, and want to flag:\nthe cell does not need to be square", YELLOW, 28, 10.4)
        c.move_to([0, 0.5, 0])
        self.sync(CUES[258].start + 1.0)
        self.play(FadeIn(c, shift=UP * 0.15), run_time=0.8)
        # cue 259: Landau damping makes filaments, fine in momentum and smooth in position
        self.at(259, *bye(c), run_time=0.4)
        xr, yr = 2 * PI, 3.0
        axA = phase_axes([-3.4, -0.2], w=5.6, h=3.2, xr=xr, yr=yr)
        axB = phase_axes([3.4, -0.2], w=5.6, h=3.2, xr=xr, yr=yr)

        def filaments(ax):
            g = VGroup()
            for n in range(-10, 11):
                pts = []
                for q in np.linspace(-xr, xr, 60):
                    p = 0.12 * q + n * 0.32
                    if abs(p) <= yr:
                        pts.append(ax.c2p(q, p))
                if len(pts) > 2:
                    m = VMobject(color=C_PHI, stroke_width=1.8, stroke_opacity=0.8)
                    m.set_points_as_corners(pts)
                    g.add(m)
            return g
        fA, fB = filaments(axA), filaments(axB)
        sch = note("schematic: phase-mixed filaments", 18, GREY_B).move_to([0, -2.45, 0])
        self.sync(CUES[259].start + 0.3)
        self.play(FadeIn(axA), FadeIn(axB), FadeIn(axA.q_lab), FadeIn(axB.q_lab), FadeIn(axA.p_lab),
                  FadeIn(axB.p_lab), FadeIn(fA), FadeIn(fB), FadeIn(sch), run_time=1.0)
        fn = note("fine in momentum, smooth in position", 22, C_PHI).move_to([0, 2.15, 0])
        self.frac(259, 0.5, FadeIn(fn), run_time=0.5)

        def grid_over(ax, nq, npp, color):
            g = VGroup()
            for i in range(nq + 1):
                a, b = ax.c2p(-xr + 2 * xr * i / nq, -yr), ax.c2p(-xr + 2 * xr * i / nq, yr)
                g.add(Line(a, b, color=color, stroke_width=2))
            for j in range(npp + 1):
                a, b = ax.c2p(-xr, -yr + 2 * yr * j / npp), ax.c2p(xr, -yr + 2 * yr * j / npp)
                g.add(Line(a, b, color=color, stroke_width=2))
            return g
        gA = grid_over(axA, 5, 3, C_BAD)
        gB = grid_over(axB, 5, 12, C_OK)
        tA = note("square-ish cells", 22, C_BAD).next_to(axA, UP, buff=0.35)
        tB = note("long in position, thin in momentum", 22, C_OK).next_to(axB, UP, buff=0.35)
        # cue 260-261
        self.at(260, FadeOut(fn), FadeIn(gA), FadeIn(tA), run_time=0.7)
        self.at(261, FadeIn(gB), FadeIn(tB), run_time=0.8)
        self.snap("shape_mid")
        # cue 262: first experiment fixed a 1:2 shape
        self.at(262, *bye(axA, axB, axA.q_lab, axB.q_lab, axA.p_lab, axB.p_lab, fA, fB, gA, gB, tA, tB, sch),
                run_time=0.5)
        r = card("my first experiment used cells with a fixed 1 : 2 shape,\nand made k = 3 look much worse than it is", C_BAD, 28, 11.0)
        r.move_to([0, 0.4, 0])
        self.sync(CUES[262].start + 0.5)
        self.play(FadeIn(r, shift=UP * 0.12), run_time=0.8)
        self.snap("shape")
        self.finish()


# ==========================================================================
# D11 -- the field: Fourier-Galerkin, and the grid choices  (cues 263-275)
# ==========================================================================
class D11(SyncedScene):
    AUDIO_START, AUDIO_END = START["D11"], END["D11"]

    def construct(self):
        header = hdr("Space: the Field")
        # cue 263: Fourier-Galerkin, Gaussian shape function, modes n = 1 .. K
        self.at(263, Write(header), run_time=0.6)
        ch = [chip("periodic box: Fourier-Galerkin solve", C_BASE, 24, fill=0.08),
              chip("Gaussian shape function of a given width", C_PHI, 24, fill=0.08),
              chip("modes labelled by whole numbers n = 1 ... K", C_QUAD, 24, fill=0.08)]
        chs = VGroup(*ch).arrange(DOWN, buff=0.35).move_to([0, 0.5, 0])
        self.sync(CUES[263].start + 0.8)
        self.play(FadeIn(ch[0], shift=UP * 0.1), run_time=0.5)
        self.frac(263, 0.5, FadeIn(ch[1], shift=UP * 0.1), run_time=0.5)
        self.frac(263, 0.8, FadeIn(ch[2], shift=UP * 0.1), run_time=0.5)
        # cue 264-266: the Fourier coefficient of the charge density
        self.at(264, *bye(chs), run_time=0.4)
        rho = MathTex(r"\hat\rho_n=\frac1L\sum_{a\in\text{particles}}e^{-ik_nQ_a}\sum_{b=0}^{k-1}",
                      r"\frac{(-ik_n)^b}{b!}", r"\,m_{b0}^{(a)}", font_size=42)
        clamp_width(rho, 11.6)
        rho.move_to([0, 1.5, 0])
        n264 = note("the particle average of a plane wave", 22, GREY_B).move_to([0, 0.5, 0])
        self.sync(CUES[264].start + 0.4)
        self.play(Write(rho), run_time=2.4)
        self.frac(264, 0.7, FadeIn(n264), run_time=0.5)
        self.callout(265, rho[1], "each derivative of the delta just brings down a factor of -i times the wave number",
                     YELLOW, pos=[0, -0.6, 0])
        # cue 266: each particle contributes a wave at every mode
        waves = VGroup()
        for n in (1, 2, 3):
            w = FunctionGraph(lambda x, n=n: 0.25 * np.sin(2.7 * n * x + 0.6 * n), x_range=[0, 2.3],
                              color=[C_BASE, C_PHI, C_QUAD][n - 1], stroke_width=3)
            waves.add(w)
        waves.arrange(RIGHT, buff=0.6).move_to([-2.6, -2.0, 0])
        wl = VGroup(*[note(f"mode n = {n}", 18, GREY_B).next_to(w, DOWN, buff=0.1) for n, w in zip((1, 2, 3), waves)])
        wn = note("each particle\ncontributes a wave\nat every mode,\nweighted by its moments", 22, YELLOW).move_to([4.7, -2.0, 0])
        clamp_width(wn, 3.6)
        self.at(266, *self.co_out(), FadeIn(waves), FadeIn(wl), FadeIn(wn), run_time=0.8)
        self.snap("waves")
        # cue 267: field energy is a weighted sum of squared amplitudes
        self.at(267, *bye(n264, waves, wl, wn), rho.animate.scale(0.75).move_to([0, 1.85, 0]), run_time=0.6)
        Hf = MathTex(r"H_{\rm field}=L\sum_{n=1}^{K}w_n\,|\hat\rho_n|^2,\qquad w_n=\frac{e^{-k_n^2\sigma^2}}{k_n^2}", font_size=44)
        clamp_width(Hf, 11.0)
        Hf.move_to([0, 0.5, 0])
        self.sync(CUES[267].start + 0.4)
        self.play(Write(Hf), run_time=2.0)
        hn = note("a weighted sum of the squared amplitudes of those waves", 22, GREY_B).move_to([0, -0.6, 0])
        self.frac(267, 0.7, FadeIn(hn), run_time=0.5)
        # cue 268: the potential and its derivatives from the same sum
        ph = MathTex(r"\varphi_s^{(j)}(q)=2\,\mathrm{Re}\sum_n(ik_n)^j\,w_n\,\hat\rho_n\,e^{ik_nq}", font_size=44, color=C_PHI)
        clamp_width(ph, 11.0)
        ph.move_to([0, -1.5, 0])
        pn = note("the potential and its derivatives at any point follow from the same sum", 22, C_PHI)
        pn.move_to([0, -2.4, 0])
        self.at(268, Write(ph), run_time=1.8)
        self.frac(268, 0.7, FadeIn(pn), run_time=0.5)
        self.snap("potential")
        # cue 269: parameters
        self.at(269, *bye(rho, Hf, hn, ph, pn), run_time=0.5)
        pc = [chip("L = 4 pi", C_BASE, 30, fill=0.08), chip("K = 31 modes", C_PHI, 30, fill=0.08),
              chip("shape width 0.4", C_QUAD, 30, fill=0.08)]
        pcs = VGroup(*pc).arrange(RIGHT, buff=0.5).move_to([0, 0.8, 0])
        mn = note("(modes beyond about the tenth are suppressed below 10^-6 anyway)", 20, GREY_B).move_to([0, -0.4, 0])
        self.sync(CUES[269].start + 0.4)
        self.play(FadeIn(pcs, lag_ratio=0.3), run_time=1.6)
        self.frac(269, 0.7, FadeIn(mn), run_time=0.5)
        # cue 270-271: gradient check
        self.at(270, *bye(pcs, mn), run_time=0.5)
        gc = MathTex(r"\nabla H_{\rm analytic}\ \ \text{vs}\ \ \nabla H_{\rm finite\ difference}", font_size=44).move_to([0, 1.2, 0])
        self.sync(CUES[270].start + 0.5)
        self.play(Write(gc), run_time=1.6)
        g4 = chip("k = 4:  relative agreement 5e-10", C_OK, 28, fill=0.08)
        g5 = chip("k = 5:  relative agreement 7e-10", C_OK, 28, fill=0.08)
        gg = VGroup(g4, g5).arrange(RIGHT, buff=0.5).move_to([0, -0.4, 0])
        self.at(271, FadeIn(g4, shift=UP * 0.1), FadeIn(g5, shift=UP * 0.1), run_time=0.9)
        # cue 272-275: finite elements need k derivatives of the potential
        self.at(272, *bye(gc, gg), run_time=0.5)
        fe = card("for a finite-element code like the paper's:\nthe equations need the k-th derivative of the potential\nat the particle position", C_BASE, 26, 10.6)
        fe.move_to([0, 0.9, 0])
        self.sync(CUES[272].start + 0.5)
        self.play(FadeIn(fe, shift=UP * 0.12), run_time=0.8)
        e273 = MathTex(r"\varphi\in C^{k}", r"\qquad\text{and}\qquad", r"\text{degree }p\ \Rightarrow\ \varphi\in C^{p-1}", font_size=40)
        clamp_width(e273, 11.0)
        e273.move_to([0, -0.9, 0])
        self.at(273, Write(e273), run_time=1.8)
        e274 = MathTex(r"\Rightarrow\ \text{expect}\ \ p\ \ge\ k+1", font_size=46, color=YELLOW).move_to([0, -1.9, 0])
        self.at(274, Write(e274), run_time=1.0)
        e275 = chip("not tested", C_BAD, 26, fill=0.08, dashed=True).next_to(e274, RIGHT, buff=0.5)
        self.at(275, FadeIn(e275, shift=UP * 0.1), run_time=0.6)
        self.snap("field")
        self.finish()


# ==========================================================================
# D11_1 -- time integration: what RK4 keeps  (cues 276-286)
# ==========================================================================
class D11_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["D11_1"], END["D11_1"]

    def construct(self):
        header = hdr("Time: What RK4 Keeps")
        # cue 276: not canonical -> no off-the-shelf symplectic integrator
        self.at(276, Write(header), run_time=0.6)
        c1 = card("the reduced system is not canonical:\na symplectic integrator is not available off the shelf",
                  YELLOW, 28, 11.0).move_to([0, 0.6, 0])
        self.sync(CUES[276].start + 1.0)
        self.play(FadeIn(c1, shift=UP * 0.15), run_time=0.8)
        # cue 277: classical fourth-order Runge-Kutta, dt = 0.05
        self.at(277, *bye(c1), run_time=0.4)
        rk = chip("classical fourth-order Runge-Kutta,   time step 0.05", C_BASE, 30, fill=0.08).move_to([0, 1.0, 0])
        self.sync(CUES[277].start + 0.5)
        self.play(FadeIn(rk, shift=UP * 0.1), run_time=0.6)
        ns = note("not structure-preserving: worth saying exactly what it does and does not keep", 24, GREY_B).move_to([0, -0.2, 0])
        self.at(278, FadeIn(ns), run_time=0.6)
        # cue 279-283: the table
        self.at(279, *bye(rk, ns), run_time=0.4)
        tbl = make_table(["quantity", "status", "relative drift"],
                         [["*mass", "exactly constant", "0"],
                          ["*total momentum", "conserved at roundoff", r"$\approx10^{-15}"],
                          ["*energy", "not exact (T=4, dt=0.025; k=3,4,5)", r"$1\times10^{-9}"],
                          ["*Casimir: det, k=3", "not exact", r"$5\times10^{-8}"],
                          ["*Casimir: cubic discr., k=4", "not exact", r"$4\times10^{-7}"],
                          ["*Casimirs: two quartics, k=5", "not exact", r"$4.5\times10^{-7},\ 5.8\times10^{-6}"]],
                         [3.4, 4.6, 3.8], size=20, row_h=0.5)
        tbl.move_to([0, -0.1, 0])
        clamp_width(tbl, 12.4)
        row = lambda r: VGroup(*tbl.cells[r])
        self.sync(CUES[279].start + 0.3)
        self.play(FadeIn(tbl.rules), FadeIn(row(0)), run_time=0.6)
        self.play(FadeIn(row(1), shift=UP * 0.08), run_time=0.5)
        mom_n = note("the sum over particles of weight x momentum, plus the momentum dipole", 18, GREY_B).move_to([0, -2.7, 0])
        self.at(280, FadeIn(row(2), shift=UP * 0.08), FadeIn(mom_n), run_time=0.7)
        self.at(281, FadeOut(mom_n), FadeIn(row(3), shift=UP * 0.08), run_time=0.7)
        self.at(282, *[Indicate(tbl.cells[3][2], color=YELLOW)], run_time=0.8)
        self.at(283, FadeIn(row(4), shift=UP * 0.08), FadeIn(row(5), shift=UP * 0.08), FadeIn(row(6), shift=UP * 0.08), run_time=0.9)
        cn = note("Casimir drifts shrink as the time step shrinks", 20, GREY_B).move_to([0, -2.7, 0])
        self.frac(283, 0.6, FadeIn(cn), run_time=0.5)
        self.snap("table")
        # cue 284-285: implicit midpoint keeps quadratic invariants
        self.at(284, *bye(tbl, cn), run_time=0.5)
        im = card("the implicit midpoint rule conserves quadratic invariants exactly", C_OK, 28, 11.0).move_to([0, 1.7, 0])
        self.sync(CUES[284].start + 0.5)
        self.play(FadeIn(im, shift=UP * 0.12), run_time=0.7)
        yes = VGroup(tex(r"\det\ (k=3)", 32, C_OK), tex(r"\text{first quartic invariant}\ (k=5)", 32, C_OK))
        no = VGroup(tex(r"\text{cubic invariant}\ (k=4)", 32, C_BAD), tex(r"\text{second quartic}\ (k=5)", 32, C_BAD))
        yes.arrange(DOWN, buff=0.35, aligned_edge=LEFT).move_to([-3.0, -0.2, 0])
        no.arrange(DOWN, buff=0.35, aligned_edge=LEFT).move_to([3.2, -0.2, 0])
        ty = VGroup(*[tick().scale(0.7).next_to(m, LEFT, buff=0.2) for m in yes])
        tn = VGroup(*[cross().scale(0.7).next_to(m, LEFT, buff=0.2) for m in no])
        ly = note("conserved to solver tolerance", 22, C_OK).move_to([-3.0, -1.6, 0])
        ln = note("not conserved", 22, C_BAD).move_to([3.2, -1.6, 0])
        self.snap("dummy_skip") if False else None
        self.at(285, FadeIn(yes), FadeIn(ty), FadeIn(ly), FadeIn(no), FadeIn(tn), FadeIn(ln), run_time=1.2)
        # cue 286: open item
        self.at(286, *bye(yes, ty, ly, no, tn, ln, im), run_time=0.5)
        oi = card("a truly structure-preserving integrator\nfor these brackets is an open item", C_QUAD, 30, 10.0).move_to([0, 0.6, 0])
        self.sync(CUES[286].start + 0.5)
        self.play(FadeIn(oi, shift=UP * 0.12), run_time=0.8)
        self.snap("integrator")
        self.finish()


# ==========================================================================
# D12 -- the test problem and how it is measured  (cues 287-292)
# ==========================================================================
class D12(SyncedScene):
    AUDIO_START, AUDIO_END = START["D12"], END["D12"]

    def construct(self):
        header = hdr("Model Problem: Strong Landau Damping")
        self.at(287, Write(header), run_time=0.6)
        xr, yr = 2 * PI, 3.0
        ax = phase_axes([-3.4, -0.4], w=5.8, h=3.4, xr=xr, yr=yr)
        grid, _ = heat_cells(ax, 30, 20, xr, yr, stroke=0.0)
        f0 = MathTex(r"f_0=\frac{e^{-p^2/2}}{\sqrt{2\pi}}\big(1+0.5\cos0.5\,q\big)", font_size=44)
        clamp_width(f0, 6.0)
        f0.move_to([3.6, 1.3, 0])
        pn = note("a Maxwellian in momentum with a large cosine ripple in space", 20, GREY_B)
        pn.move_to([3.6, 0.3, 0])
        clamp_width(pn, 5.6)
        pc = VGroup(chip("box length 4 pi", C_BASE, 22, fill=0.08), chip("unit mass", C_PHI, 22, fill=0.08),
                    chip("run to T = 10", C_QUAD, 22, fill=0.08)).arrange(RIGHT, buff=0.2).move_to([3.6, -0.9, 0])
        clamp_width(pc, 6.0)
        self.sync(CUES[287].start + 0.5)
        self.play(FadeIn(ax), FadeIn(ax.q_lab), FadeIn(ax.p_lab), FadeIn(grid), run_time=0.9)
        self.frac(287, 0.3, Write(f0), run_time=1.8)
        self.frac(287, 0.6, FadeIn(pn), run_time=0.5)
        self.frac(287, 0.8, FadeIn(pc, lag_ratio=0.3), run_time=1.2)
        # cue 288: the two error measures, relative to a reference
        self.at(288, *bye(ax, ax.q_lab, ax.p_lab, grid, f0, pn, pc), run_time=0.5)
        e1 = MathTex(r"\text{space-time:}\quad \frac{\|E-E_{\rm ref}\|_{L^2(x,\,t\le T)}}{\|E_{\rm ref}\|_{L^2(x,\,t\le T)}}",
                     font_size=40, color=C_BASE)
        e2 = MathTex(r"\text{final-time:}\quad \frac{\|E(T)-E_{\rm ref}(T)\|_{L^2(x)}}{\|E_{\rm ref}(T)\|_{L^2(x)}}",
                     font_size=40, color=C_QUAD)
        for e in (e1, e2):
            clamp_width(e, 9.4)
        e1.move_to([0, 1.6, 0])
        e2.move_to([0, 0.0, 0])
        rf = note("reference: the identical smoothed system solved by a spectral Vlasov code,\n96 x 768 grid, Yoshida-4, dt = 0.0125; its own error ~1e-8", 20, GREY_B)
        rf.move_to([0, -1.7, 0])
        self.sync(CUES[288].start + 0.5)
        self.play(Write(e1), run_time=1.6)
        self.frac(288, 0.4, Write(e2), run_time=1.6)
        self.frac(288, 0.75, FadeIn(rf), run_time=0.6)
        self.snap("measures")
        # cue 289: final-time error is harsher: the field has damped but the error has not
        self.at(289, *bye(e1, rf), e2.animate.scale(0.8).move_to([0, 2.1, 0]), run_time=0.6)
        ax2 = Axes(x_range=[0, 10, 2], y_range=[-5, 0.5, 1], x_length=7.0, y_length=2.8,
                   axis_config={"include_tip": False, "stroke_width": 2, "color": GREY_B}).move_to([-1.0, -0.6, 0])
        tt = Text("t", font_size=20, color=GREY_B).next_to(ax2.x_axis.get_end(), DOWN, buff=0.1)
        yl = Text("log |E|", font_size=20, color=GREY_B).next_to(ax2.y_axis.get_end(), LEFT, buff=0.1)
        dec = ax2.plot(lambda t: -0.42 * t, x_range=[0, 10], color=C_BASE, stroke_width=4)
        er = DashedLine(ax2.c2p(0, -3.2), ax2.c2p(10, -3.2), color=C_BAD, stroke_width=3)
        l1 = note("field amplitude (damped)", 20, C_BASE).move_to(ax2.c2p(6.6, -2.2) + UP * 0.1)
        l2 = note("error: has not damped", 20, C_BAD).next_to(er, UP, buff=0.1).shift(LEFT * 1.3)
        l1.move_to(ax2.c2p(7.0, -1.1))
        sc = note("schematic", 18, GREY_B).next_to(ax2, DOWN, buff=0.12)
        self.sync(CUES[289].start + 0.8)
        self.play(FadeIn(ax2), FadeIn(tt), FadeIn(yl), FadeIn(sc), Create(dec), FadeIn(l1), run_time=1.4)
        self.frac(289, 0.6, Create(er), FadeIn(l2), run_time=1.0)
        hn = note("by T = 10 the field is\na small fraction of its\ninitial size, so the\nfinal-time error is\nmuch harsher", 22, YELLOW)
        hn.move_to([5.0, -0.6, 0])
        self.frac(289, 0.8, FadeIn(hn), run_time=0.6)
        self.snap("harsh")
        # cue 290-291: degrees of freedom
        self.at(290, *bye(ax2, tt, yl, dec, er, l1, l2, sc, hn, e2), run_time=0.5)
        dof = card("degrees of freedom = the total number of stored numbers", YELLOW, 28, 11.0).move_to([0, 1.8, 0])
        self.sync(CUES[290].start + 0.4)
        self.play(FadeIn(dof, shift=UP * 0.1), run_time=0.7)
        cols = [(1, "3N", GREY_B), (3, "8N", C_BASE), (4, "12N", C_DIP), (5, "17N", C_QUAD)]
        bx = VGroup(*[VGroup(RoundedRectangle(corner_radius=0.1, width=2.3, height=1.3, color=c, stroke_width=3,
                                              fill_color=c, fill_opacity=0.1),
                             VGroup(Text(f"k = {k}", font_size=24, color=c), MathTex(lab, font_size=40, color=c)).arrange(DOWN, buff=0.12))
                      for k, lab, c in cols])
        for b in bx:
            b[1].move_to(b[0])
        bx.arrange(RIGHT, buff=0.5).move_to([0, -0.4, 0])
        self.at(291, FadeIn(bx, lag_ratio=0.25), run_time=1.6)
        bn = note("for N particles", 22, GREY_B).move_to([0, -1.7, 0])
        self.frac(291, 0.8, FadeIn(bn), run_time=0.4)
        self.snap("dof")
        # cue 292: scan many cell grids; keep the best at each DOF
        self.at(292, *bye(dof, bx, bn), run_time=0.5)
        fig = maybe_image("DECOR_IMG_PARETO", "fig_pareto.png", 7.6,
                          placeholder="fig_pareto.png (run analyze_pareto.py)")
        s1 = note("for each k, scan many cell grids", 24, GREY_B).move_to([4.3, 0.6, 0])
        s2 = note("keep the best one at\neach total number of\nstored numbers", 24, YELLOW).move_to([4.3, -0.6, 0])
        clamp_width(s1, 3.9)
        clamp_width(s2, 3.9)
        if isinstance(fig, ImageMobject):
            fig.move_to([-2.2, -0.45, 0])
            src = note("real data (all grids + lower envelope)", 18, GREY_B).next_to(fig, DOWN, buff=0.1)
            self.sync(CUES[292].start + 0.3)
            self.play(FadeIn(fig), FadeIn(src), FadeIn(s1), run_time=1.4)
        else:
            # fallback: schematic pseudo plot
            ax3 = Axes(x_range=[0, 5, 1], y_range=[0, 5, 1], x_length=6.4, y_length=3.0,
                       axis_config={"include_tip": False, "stroke_width": 2, "color": GREY_B}).move_to([-2.4, -0.3, 0])
            xl = Text("stored numbers (DOF)", font_size=20, color=GREY_B).next_to(ax3, DOWN, buff=0.12)
            yl3 = Text("error", font_size=20, color=GREY_B).next_to(ax3, LEFT, buff=0.12).rotate(PI / 2)
            rng = np.random.default_rng(3)
            xs = rng.uniform(0.2, 4.8, 60)
            env = lambda x: 4.4 * np.exp(-0.45 * x) + 0.2
            ys = np.array([env(x) + rng.uniform(0.1, 1.4) for x in xs])
            cloud = VGroup(*[Dot(ax3.c2p(x, min(y, 4.9)), radius=0.04, color=GREY_B, fill_opacity=0.6) for x, y in zip(xs, ys)])
            best = ax3.plot(env, x_range=[0.2, 4.8], color=YELLOW, stroke_width=4)
            sc3 = note("schematic", 18, GREY_B).next_to(ax3, UP, buff=0.12).align_to(ax3, RIGHT)
            self.sync(CUES[292].start + 0.3)
            self.play(FadeIn(ax3), FadeIn(xl), FadeIn(yl3), FadeIn(sc3), FadeIn(cloud, lag_ratio=0.02), FadeIn(s1), run_time=1.4)
            self.frac(292, 0.5, Create(best), run_time=1.2)
        self.frac(292, 0.5, FadeIn(s2), run_time=1.2)
        self.snap("scan")
        self.finish()


# ==========================================================================
# D12_1 -- the code and the tests  (cues 293-304)
# ==========================================================================
class D12_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["D12_1"], END["D12_1"]

    def construct(self):
        header = hdr("The Code and Its Tests")
        # cue 293-295: one small general class; layout; precomputed bracket entries
        self.at(293, Write(header), run_time=0.6)
        c1 = card("the implementation is small and general:\none class describes a level-k particle", C_BASE, 28, 10.0)
        c1.move_to([0, 1.2, 0])
        self.sync(CUES[293].start + 0.8)
        self.play(FadeIn(c1, shift=UP * 0.12), run_time=0.7)
        e1 = MathTex(r"\text{numbers per particle}=2+\frac{k(k+1)}2", font_size=44, color=YELLOW).move_to([0, -0.3, 0])
        self.at(294, Write(e1), run_time=1.2)
        e1b = note("and it precomputes the list of nonzero entries of the general bracket", 22, GREY_B).move_to([0, -1.1, 0])
        self.frac(294, 0.6, FadeIn(e1b), run_time=0.5)
        self.snap("class")
        self.at(295, *bye(c1, e1, e1b), run_time=0.4)
        tbl = make_table(["k", "1", "2", "3", "4", "5"],
                         [["*numbers per particle", "3", "5", "8", "12", "17"],
                          ["*nonzero bracket entries", "0", "0", "6", "26", "62"]],
                         [4.2, 1.3, 1.3, 1.3, 1.3, 1.3], size=26, row_h=0.8)
        tbl.move_to([0, 0.5, 0])
        self.sync(CUES[295].start + 0.3)
        self.play(FadeIn(tbl), run_time=1.0)
        # cue 296-297: two independent right-hand sides
        self.at(296, *bye(tbl), run_time=0.4)
        a = chip("bracket matrix x gradient of H", C_BASE, 24, fill=0.08).move_to([-3.6, 1.6, 0])
        b = chip("moment hierarchy", C_QUAD, 24, fill=0.08).move_to([3.8, 1.6, 0])
        eq_ = tex(r"=\ ?", 40).move_to([0.1, 1.6, 0])
        clamp_width(VGroup(a, b), 12.4)
        self.sync(CUES[296].start + 0.5)
        self.play(FadeIn(a), FadeIn(b), FadeIn(eq_), run_time=0.8)
        sub = note("every unit test requires the two right-hand sides to agree", 22, YELLOW).move_to([0, 0.8, 0])
        self.frac(296, 0.6, FadeIn(sub), run_time=0.5)
        # cue 298-303: the checklist
        rows = [
            (r"\text{two right-hand sides agree: }\sim10^{-16}\ \ (\text{harmonic, quartic, self-consistent; mass}\neq1)", C_OK),
            (r"\text{finite-difference Jacobiator of the bracket: }10^{-9}\ \ (k\le5)", C_OK),
            (r"\text{exact linear flow, harmonic oscillator, all }k:\ \le6\times10^{-14}", C_OK),
            (r"\text{cluster vs exact characteristics, quartic potential}", YELLOW),
            (r"k=3\ \text{reproduces my earlier separate code to }2\times10^{-16}", C_OK),
        ]
        grp = []
        for i, (s, col) in enumerate(rows):
            m = MathTex(s, font_size=30, color=col)
            clamp_width(m, 11.0)
            m.move_to([0.4, 0.0 - 0.62 * i, 0], aligned_edge=ORIGIN)
            m.align_to([-5.4, 0, 0], LEFT)
            t = tick().scale(0.75).next_to(m, LEFT, buff=0.25)
            grp.append(VGroup(t, m))
        ok = note("all of the tests pass", 22, C_OK).move_to([0, 0.8, 0])
        self.at(297, FadeOut(sub), FadeIn(ok), run_time=0.5)
        self.at(298, FadeIn(grp[0], shift=RIGHT * 0.15), run_time=0.7)
        self.at(299, FadeIn(grp[1], shift=RIGHT * 0.15), run_time=0.7)
        self.at(301, FadeIn(grp[2], shift=RIGHT * 0.15), run_time=0.7)
        self.at(302, FadeIn(grp[3], shift=RIGHT * 0.15), run_time=0.7)
        self.at(303, FadeIn(grp[4], shift=RIGHT * 0.15), run_time=0.7)
        # cue 304: the cluster test is the strongest
        box = hilite(grp[3], YELLOW)
        sn = note("the strongest test: it does not rely on any of the derivations", 22, YELLOW).move_to([0, -3.0, 0])
        self.at(304, Create(box), FadeIn(sn), run_time=0.8)
        self.snap("tests")
        self.finish()


# ==========================================================================
# D12_2 -- cluster-test exponents  (cues 305-306)
# ==========================================================================
class D12_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["D12_2"], END["D12_2"]

    def construct(self):
        header = hdr("Cluster Test: Error Exponents")
        self.at(305, Write(header), run_time=0.6)
        tbl = make_table([r"$\varepsilon", r"$k=1,2", r"$k=3,4", r"$k=5"],
                         [[r"$0.20", r"$1.3\times10^{-1}", r"$5.6\times10^{-2}", r"$1.8\times10^{-2}"],
                          [r"$0.10", r"$4.4\times10^{-2}", r"$2.8\times10^{-3}", r"$4.6\times10^{-4}"],
                          [r"$0.05", r"$1.2\times10^{-2}", r"$1.6\times10^{-4}", r"$6.2\times10^{-6}"]],
                         [2.0, 3.2, 3.2, 3.2], size=24, row_h=0.62,
                         title="cluster test: error against cluster size epsilon")
        tbl.move_to([0, 0.5, 0])
        self.sync(CUES[305].start + 0.5)
        self.play(FadeIn(tbl), run_time=1.2)
        pr = MathTex(r"\text{Taylor argument:}\quad \text{error}\ \sim\ \varepsilon^{2}\ (k=1,2),\ \ \varepsilon^{4}\ (k=3,4),\ \ \varepsilon^{6}\ (k=5)",
                     font_size=34, color=C_BASE)
        clamp_width(pr, 12.0)
        pr.move_to([0, -1.9, 0])
        self.frac(305, 0.5, Write(pr), run_time=2.0)
        ms = MathTex(r"\text{measured exponents:}\quad 1.77,\ \ 4.26,\ \ 5.80", font_size=38, color=C_OK)
        ms.move_to([0, -2.8, 0])
        self.at(306, Write(ms), run_time=1.6)
        self.snap("exponents")
        self.finish()


# ==========================================================================
# data transcribed from the script's tables (used by D13 / D13_1 / D14_1)
# ==========================================================================
DOF_SPACETIME = {  # k -> [(stored numbers, target space-time error)]
    1: [(5.6e3, 1e-2), (34e3, 1e-3), (268e3, 1e-4)],
    3: [(22e3, 1e-2), (45e3, 1e-3), (60e3, 1e-4), (89e3, 1e-5)],
    4: [(34e3, 1e-2), (67e3, 1e-3), (89e3, 1e-4)],
    5: [(63e3, 1e-2), (95e3, 1e-3), (127e3, 1e-4), (127e3, 1e-5), (190e3, 1e-6)],
}


# ==========================================================================
# D13 -- the DOF-accuracy table  (cues 307-308)
# ==========================================================================
class D13(SyncedScene):
    AUDIO_START, AUDIO_END = START["D13"], END["D13"]

    def construct(self):
        header = hdr("Degrees of Freedom vs Accuracy")
        self.at(307, Write(header), run_time=0.6)
        tbl = make_table(["target", "k = 1", "k = 3", "k = 4", "k = 5"],
                         [["$10^{-2}", "5.6k", "22k", "34k", "63k"],
                          ["$10^{-3}", "34k", "45k", "67k", "95k"],
                          ["$10^{-4}", "268k", "*60k", "89k", "127k"],
                          ["$10^{-5}", "-", "*89k", "-", "127k"],
                          ["$10^{-6}", "-", "-", "-", "*190k"]],
                         [2.2, 2.2, 2.2, 2.2, 2.2], size=26, row_h=0.62,
                         title="T = 10, space-time error of E: stored numbers needed to reach the target")
        tbl.move_to([0, -0.2, 0])
        self.sync(CUES[307].start + 0.5)
        self.play(FadeIn(tbl.rules), FadeIn(tbl.title), *[FadeIn(m) for m in tbl.cells[0]], run_time=0.8)
        for r in range(1, 6):
            self.play(FadeIn(VGroup(*tbl.cells[r]), shift=UP * 0.06), run_time=0.45)
        # cue 308: dash = no tested grid reached it
        d = tbl.cells[4][1]
        ring = hilite(d, C_BAD)
        dn = note("a dash means no tested grid reached that target", 24, C_BAD).move_to([0, -2.9, 0])
        self.at(308, Create(ring), FadeIn(dn), run_time=0.8)
        self.snap("table")
        self.finish()


# ==========================================================================
# D13_1 -- reading the data (real Pareto figure + cue-synced annotations)  (cues 309-320)
# ==========================================================================
class D13_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["D13_1"], END["D13_1"]

    def construct(self):
        header = hdr("What the Data Say")
        self.at(309, Write(header), run_time=0.6)

        # Real figure (generated from results by analyze_pareto.py) replaces the
        # hand-drawn pseudo plot.  Fallback: the original manual plot.
        fig = maybe_image("DECOR_IMG_PARETO", "fig_pareto.png", 8.8,
                          placeholder="fig_pareto.png (run analyze_pareto.py)")
        right = [4.9, 0.7, 0]

        if isinstance(fig, ImageMobject):
            fig.move_to([-2.2, -0.45, 0])
            src = note("real data: all tested grids (faint) + lower envelope (solid)", 16, GREY_B)
            src.next_to(fig, DOWN, buff=0.12)
            self.sync(CUES[309].start + 0.4)
            self.play(FadeIn(fig), FadeIn(src), run_time=1.0)
            plot_marks = VGroup()  # no manual marks to animate
        else:
            # fallback: manual plot built from the table (original pseudo figure)
            ax = Axes(x_range=[0, 2.3, 0.5], y_range=[0, 5, 1], x_length=6.2, y_length=3.6,
                      axis_config={"include_tip": False, "stroke_width": 2, "color": GREY_B}).move_to([-2.55, -0.55, 0])
            C = lambda lx, ly: ax.c2p(lx - 3.5, ly + 6.5)
            xt = VGroup(*[MathTex(rf"10^{{{e}}}", font_size=24, color=GREY_B).move_to(C(e, -6.5) + DOWN * 0.3) for e in (4, 5)])
            yt = VGroup(*[MathTex(rf"10^{{{e}}}", font_size=24, color=GREY_B).move_to(C(3.5, e) + LEFT * 0.45) for e in (-2, -3, -4, -5, -6)])
            xl = note("stored numbers", 20, GREY_B).next_to(ax, DOWN, buff=0.5)
            yl = note("space-time error", 20, GREY_B).rotate(PI / 2).next_to(ax, LEFT, buff=0.8)
            src = note("points drawn from the table's entries", 16, GREY_B).next_to(xl, DOWN, buff=0.1)
            leg = VGroup(*[VGroup(Dot(color=KCOL[k], radius=0.08), Text(f"k = {k}", font_size=20, color=KCOL[k])).arrange(RIGHT, buff=0.1)
                           for k in (1, 3, 4, 5)]).arrange(RIGHT, buff=0.45).move_to([-2.55, 1.7, 0])
            P = {k: [C(np.log10(x), np.log10(y)) for x, y in v] for k, v in DOF_SPACETIME.items()}
            dots = {k: [Dot(p, radius=0.07, color=KCOL[k]) for p in pts] for k, pts in P.items()}
            segs = {k: [Line(P[k][i], P[k][i + 1], color=KCOL[k], stroke_width=3) for i in range(len(P[k]) - 1)] for k in P}

            def add(k, *idx):
                out = []
                for i in idx:
                    if i > 0:
                        out.append(Create(segs[k][i - 1]))
                    out.append(FadeIn(dots[k][i]))
                return out
            self.sync(CUES[309].start + 0.4)
            self.play(FadeIn(ax), FadeIn(xt), FadeIn(yt), FadeIn(xl), FadeIn(yl), FadeIn(src), FadeIn(leg), run_time=0.9)
            self.play(*add(1, 0, 1), *add(3, 0, 1), *add(4, 0, 1), *add(5, 0, 1), run_time=1.2)
            plot_marks = VGroup(ax, xt, yt, xl, yl, src, leg, *[d for v in dots.values() for d in v], *[s for v in segs.values() for s in v])

        # cue 309: loose tolerances: plain particles win
        t309 = card("loose tolerances\n(about 1e-3 and above):\nplain particles win", C_BAD, 20, 4.4).move_to(right)
        self.frac(309, 0.7, FadeIn(t309), run_time=0.8)
        t310 = note("they need fewer stored numbers;\nthe extra numbers of a decorated\nparticle are not repaid", 20, GREY_B).move_to([4.9, -1.0, 0])
        self.at(310, FadeIn(t310), run_time=0.6)
        # cue 311: k = 1 stalls
        self.at(311, FadeOut(t309), FadeOut(t310), run_time=0.7)
        t311 = card("k = 1 stalls:\nerror falls like cell size squared", C_BASE, 20, 4.4).move_to(right)
        t311b = note("never below 5e-5 (space-time)\nor 1e-4 (final time) in my scan", 20, GREY_B).move_to([4.9, -0.8, 0])
        self.frac(311, 0.3, FadeIn(t311), FadeIn(t311b), run_time=0.7)
        # cue 312: k = 3 gets there with far fewer numbers
        self.at(312, FadeOut(t311), FadeOut(t311b), run_time=0.8)
        t312 = card("k = 3:  4e-5 with 60,000\n1e-5 with 89,000\n(k = 1 needs 268,000 for 1e-4)", C_BASE, 20, 4.4).move_to(right)
        self.frac(312, 0.4, FadeIn(t312), run_time=0.6)
        # cue 313: factor of four in memory, twelve in particles
        self.at(313, FadeOut(t312), run_time=0.8)
        t313 = card("at 1e-4: about 4x less memory,\nand about 12x fewer particles", YELLOW, 20, 4.4).move_to(right)
        self.frac(313, 0.4, FadeIn(t313), run_time=0.6)
        # cue 314-317: k = 4 is never better than k = 3 per stored number
        self.at(314, FadeOut(t313), run_time=0.7)
        t314 = card("k = 4 is never better than\nk = 3 per stored number", C_DIP, 20, 4.4).move_to(right)
        self.frac(314, 0.4, FadeIn(t314), run_time=0.6)
        t315 = note("on the same grid it is a few times\nmore accurate  ...", 20, GREY_B).move_to([4.9, -0.7, 0])
        self.at(315, FadeIn(t315), run_time=0.5)
        t316 = note("...  but it costs 12/8 as much,\nand the extra accuracy does not repay it", 20, GREY_B).move_to([4.9, -0.7, 0])
        self.at(316, FadeOut(t315), FadeIn(t316), run_time=0.5)
        t317 = note("all k = 4 adds over k = 3 is the\nskewness of each cell: small for a\nsmooth initial distribution", 20, YELLOW)
        t317.move_to([4.9, -1.9, 0])
        clamp_width(t317, 5.2)
        self.at(317, FadeIn(t317), run_time=0.5)
        # cue 318-320: k = 5 only pays at the tightest tolerance
        self.at(318, FadeOut(t314), FadeOut(t316), FadeOut(t317), run_time=0.8)
        t318 = card("k = 5 only pays below\nabout 1e-5, where k = 3\nruns out", C_QUAD, 20, 4.4).move_to(right)
        self.frac(318, 0.4, FadeIn(t318), run_time=0.6)
        t319 = note("best at T = 10:\nk = 3 reaches 2.7e-6\nk = 5 reaches 1.1e-7", 22, C_QUAD).move_to([4.9, -0.8, 0])
        self.at(319, FadeIn(t319), run_time=0.6)
        t320 = note("near 1e-7 I cannot separate the\nparticle error from the reference\nsolver's own error", 20, GREY_B).move_to([4.9, -2.1, 0])
        self.at(320, FadeIn(t320), run_time=0.6)
        self.snap("pareto")
        self.finish()


# ==========================================================================
# D13_2 -- too coarse is catastrophic for high k  (cues 321-323)
# ==========================================================================
class D13_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["D13_2"], END["D13_2"]

    def construct(self):
        header = hdr("Too Coarse Is Catastrophic")
        self.at(321, Write(header), run_time=0.6)
        c = card("on the coarsest grids, k = 5 runs blow up before the end", C_BAD, 28, 11.0).move_to([0, 1.8, 0])
        self.sync(CUES[321].start + 0.6)
        self.play(FadeIn(c, shift=UP * 0.1), run_time=0.7)

        def bars(vals, center, color):
            g = VGroup()
            for i, v in enumerate(vals):
                r = Rectangle(width=0.5, height=v * 0.9, stroke_width=2, color=color, fill_color=color, fill_opacity=0.35)
                r.move_to([center[0] - 1.2 + i * 0.62, center[1] - 1.0 + v * 0.45, 0])
                g.add(r)
            return g
        small = bars([1.0, 0.3, 0.09, 0.03, 0.01], [-3.3, -0.4], C_OK)
        large = bars([1.0, 1.0, 1.4, 2.0, 3.0], [3.3, -0.4], C_BAD)
        ls = note("cell small enough:\nhigher moments are corrections", 22, C_OK).move_to([-3.3, -2.35, 0])
        ll = note("cell too large for its Taylor series:\nhigher moments are not a correction", 22, C_BAD).move_to([3.3, -2.35, 0])
        clamp_width(ll, 5.8)
        lab = note("size of the term at each order (schematic)", 18, GREY_B).move_to([0, 0.5, 0])
        self.frac(321, 0.5, FadeIn(small), FadeIn(ls), FadeIn(large), FadeIn(ll), FadeIn(lab), run_time=1.2)
        # cue 322-323: instability; mechanism not diagnosed; could be my own code
        t322 = note("an instability waiting to happen; I do not diagnose the mechanism beyond that", 22, YELLOW).move_to([0, -3.1, 0])
        clamp_width(t322, 12.0)
        self.at(322, FadeIn(t322), run_time=0.6)
        t323 = note("it could simply be a problem in my own code", 22, GREY_B).move_to([0, -3.1, 0])
        self.at(323, FadeOut(t322), FadeIn(t323), run_time=0.6)
        self.snap("blowup")
        self.finish()


# ==========================================================================
# D14 -- cost per particle  (cues 324-329)
# ==========================================================================
class D14(SyncedScene):
    AUDIO_START, AUDIO_END = START["D14"], END["D14"]

    def construct(self):
        header = hdr("Computational Cost")
        # cue 324-325
        self.at(324, Write(header), run_time=0.6)
        a = chip("memory = stored numbers", C_BASE, 28, fill=0.08).move_to([-3.4, 0.8, 0])
        b = chip("time = a different question", C_QUAD, 28, fill=0.08).move_to([3.4, 0.8, 0])
        self.sync(CUES[324].start + 0.5)
        self.play(FadeIn(a), run_time=0.5)
        self.at(325, FadeIn(b), run_time=0.6)
        sur = note("and here my code gives a surprise", 26, YELLOW).move_to([0, -0.5, 0])
        self.frac(325, 0.6, FadeIn(sur), run_time=0.5)
        # cue 326: wall time of the whole simulation, 200 RK steps
        self.at(326, *bye(a, b, sur), run_time=0.4)
        w = card("for each run: the wall time of the whole simulation,\n200 Runge-Kutta steps", C_BASE, 28, 10.6).move_to([0, 0.8, 0])
        self.sync(CUES[326].start + 0.5)
        self.play(FadeIn(w, shift=UP * 0.1), run_time=0.7)
        # cue 327-328: milliseconds per particle
        self.at(327, *bye(w), run_time=0.4)
        base_y = -2.0
        data = [(1, 1.8), (3, 2.5), (4, 2.1), (5, 2.9)]
        base = Line([-4.6, base_y, 0], [4.6, base_y, 0], color=GREY_B, stroke_width=2)
        bars, vals, labs = VGroup(), VGroup(), VGroup()
        for i, (k, v) in enumerate(data):
            x = -3.3 + i * 2.2
            h = v * 0.8
            r = Rectangle(width=1.2, height=h, stroke_width=3, color=KCOL[k], fill_color=KCOL[k], fill_opacity=0.35)
            r.move_to([x, base_y + h / 2, 0])
            bars.add(r)
            vals.add(Text(f"{v} ms", font_size=26, color=KCOL[k]).next_to(r, UP, buff=0.12))
            labs.add(Text(f"k = {k}", font_size=24, color=KCOL[k]).next_to(r, DOWN, buff=0.6).shift(UP * 0.35 - UP * 0.0))
        lab_y = note("wall time per particle per run", 20, GREY_B).move_to([0, 1.2, 0])
        self.sync(CUES[327].start + 0.5)
        self.play(Create(base), FadeIn(lab_y), run_time=0.5)
        self.play(FadeIn(bars[0], shift=UP * 0.1), FadeIn(vals[0]), FadeIn(labs[0]), run_time=0.8)
        self.at(328, *[FadeIn(bars[i], shift=UP * 0.1) for i in (1, 2, 3)], *[FadeIn(vals[i]) for i in (1, 2, 3)],
                *[FadeIn(labs[i]) for i in (1, 2, 3)], run_time=1.4)
        # cue 329: k=5 costs only about 1.7x k=1 though it stores 5.7x as many numbers
        self.at(329, *bye(lab_y), run_time=0.3)
        r1 = chip("time per particle:  k = 5 is about 1.7x k = 1", C_QUAD, 26, fill=0.08).move_to([0, 1.95, 0])
        r2 = chip("stored numbers per particle:  17 / 3, about 5.7x", C_BASE, 26, fill=0.08).move_to([0, 1.15, 0])
        self.play(FadeIn(r1, shift=DOWN * 0.1), run_time=0.6)
        self.frac(329, 0.55, FadeIn(r2, shift=DOWN * 0.1), run_time=0.6)
        self.snap("cost")
        self.finish()


# ==========================================================================
# D14_1 -- why, and what the table says; honest warnings  (cues 330-338)
# ==========================================================================
class D14_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["D14_1"], END["D14_1"]

    def construct(self):
        header = hdr("Why Time Follows Particles")
        # cue 330: dominant cost: Fourier sums over 31 modes, paid by every particle
        self.at(330, Write(header), run_time=0.6)
        big = Rectangle(width=7.2, height=0.9, stroke_width=3, color=C_PHI, fill_color=C_PHI, fill_opacity=0.3).move_to([-0.8, 0.9, 0])
        sml = Rectangle(width=0.8, height=0.9, stroke_width=3, color=C_QUAD, fill_color=C_QUAD, fill_opacity=0.3)
        sml.next_to(big, RIGHT, buff=0)
        bl = note("Fourier sums over the 31 modes: every particle pays, whatever k", 22, C_PHI).next_to(big, UP, buff=0.15)
        clamp_width(bl, 8.0)
        sl = note("moment algebra", 20, C_QUAD).next_to(sml, DOWN, buff=0.15)
        sc = note("cost of one particle (schematic proportions)", 18, GREY_B).move_to([0, -0.5, 0])
        self.sync(CUES[330].start + 0.5)
        self.play(FadeIn(big), FadeIn(bl), run_time=0.8)
        self.frac(330, 0.6, FadeIn(sml), FadeIn(sl), FadeIn(sc), run_time=0.8)
        # cue 331: cost ~ number of particles; fewer particles wins on time by more than memory
        c331 = card("cost is nearly proportional to the number of particles:\na method that needs far fewer particles wins on time\nby more than it wins on memory", YELLOW, 26, 11.0)
        c331.move_to([0, -1.8, 0])
        self.at(331, FadeIn(c331, shift=UP * 0.1), run_time=0.8)
        # cue 332: the wall-time table; factor of 12 at 1e-4
        self.at(332, *bye(big, sml, bl, sl, sc, c331), run_time=0.5)
        tbl = make_table(["target", "k = 1", "k = 3", "k = 4", "k = 5"],
                         [["$10^{-2}", "3", "6", "6", "10"],
                          ["$10^{-3}", "18", "13", "11", "16"],
                          ["$10^{-4}", "186", "16", "16", "19"],
                          ["$10^{-5}", "-", "28", "-", "19"],
                          ["$10^{-6}", "-", "-", "-", "31"]],
                         [2.0, 2.0, 2.0, 2.0, 2.0], size=24, row_h=0.56,
                         title="wall time (s) of the cheapest tested run reaching the target (T = 10, space-time)")
        tbl.move_to([0, 0.15, 0])
        self.sync(CUES[332].start + 0.3)
        self.play(FadeIn(tbl), run_time=1.0)
        self.snap("walltime")
        r1, r2 = hilite(tbl.cells[3][1], C_BASE), hilite(tbl.cells[3][2], C_BASE)
        t332 = note("at 1e-4: roughly a factor of 12 in time between k = 1 and k = 3", 24, YELLOW).move_to([0, -2.4, 0])
        self.frac(332, 0.5, Create(r1), Create(r2), FadeIn(t332), run_time=0.8)
        # cue 333-334: three honest warnings (1)
        self.at(333, *bye(tbl, r1, r2, t332), run_time=0.5)
        w1 = card("1.  timings are single runs of unoptimized NumPy, with two jobs\n     sharing two cores: differences below about 30% are noise", C_BAD, 24, 12.0)
        w1.move_to([0, 1.7, 0])
        self.sync(CUES[333].start + 0.8)
        self.play(FadeIn(w1, shift=UP * 0.1), run_time=0.8)
        w1b = note("for example, k = 5 vs k = 3 at 1e-5 is within that noise", 22, GREY_B).move_to([0, 0.6, 0])
        self.at(334, FadeIn(w1b), run_time=0.6)
        # cue 335-336 (2)
        w2 = card("2.  a mesh-based code like the paper's spends more per particle at higher k:\n     depositing and gathering involve derivatives of the shape function", C_BAD, 24, 12.0)
        w2.move_to([0, -0.7, 0])
        self.at(335, FadeIn(w2, shift=UP * 0.1), run_time=0.8)
        w2b = note("so the per-particle penalty here is probably optimistic", 22, GREY_B).move_to([0, -1.7, 0])
        self.at(336, FadeIn(w2b), run_time=0.6)
        # cue 337-338 (3)
        self.at(337, *bye(w1, w1b, w2, w2b), run_time=0.5)
        w3 = card("3.  all of this is the cost of the simulation", C_BAD, 26, 10.0).move_to([0, 1.2, 0])
        self.sync(CUES[337].start + 0.3)
        self.play(FadeIn(w3, shift=UP * 0.1), run_time=0.7)
        w3b = note("the cost of implementing and verifying k = 5, with its 62 bracket terms\nand fifth derivatives of the potential, is not zero", 24, GREY_B)
        w3b.move_to([0, -0.4, 0])
        self.at(338, FadeIn(w3b), run_time=0.7)
        self.snap("warnings")
        self.finish()


# ==========================================================================
# D15 -- conclusion and caveats  (cues 339-352)
# ==========================================================================
class D15(SyncedScene):
    AUDIO_START, AUDIO_END = START["D15"], END["D15"]

    def construct(self):
        header = hdr("Conclusion")
        # cue 339-340: the answer, and its scope
        self.at(339, Write(header), run_time=0.6)
        c = card("the answer to the question I opened with,\nas plainly as I can put it", YELLOW, 30, 10.0).move_to([0, 0.8, 0])
        self.sync(CUES[339].start + 0.6)
        self.play(FadeIn(c, shift=UP * 0.12), run_time=0.8)
        sc = VGroup(chip("strong Landau damping", C_BASE, 26, fill=0.08), chip("to time 10", C_PHI, 26, fill=0.08),
                    chip("noise-free cells", C_QUAD, 26, fill=0.08)).arrange(RIGHT, buff=0.35).move_to([0, 0.5, 0])
        self.at(340, c.animate.move_to([0, 2.1, 0]).scale(0.7), run_time=0.6)
        self.play(FadeIn(sc, lag_ratio=0.3), run_time=1.2)
        # cue 341-342: mathematically clean: one formula for all k
        self.at(341, *bye(c, sc), run_time=0.4)
        cl = card("the extension is mathematically clean", C_OK, 28, 8.4).move_to([0, 1.9, 0])
        self.sync(CUES[341].start + 0.4)
        self.play(FadeIn(cl, shift=UP * 0.1), run_time=0.6)
        gb = MathTex(r"\{m_{ij},m_{rs}\}=(is-jr)\,m_{i+r-1,\ j+s-1}", font_size=48, color=YELLOW).move_to([0, 0.5, 0])
        gn = note("one formula for every k (moments of order two and up; the dipole block is separate)", 20, GREY_B).move_to([0, -0.5, 0])
        clamp_width(gn, 12.0)
        self.at(342, Write(gb), run_time=1.6)
        self.frac(342, 0.6, FadeIn(gn), run_time=0.5)
        self.snap("clean")
        vf = note("verified for k = 3, 4, 5 with computer algebra and against exact particle trajectories;\nmeasured convergence orders match the Taylor argument", 22, C_OK)
        vf.move_to([0, -1.7, 0])
        clamp_width(vf, 12.0)
        self.frac(342, 0.8, FadeIn(vf), run_time=0.6)
        # cue 343-344: the useful ladder is k = 1, 3, 5
        self.at(343, *bye(cl, gb, gn, vf), run_time=0.5)
        bx = []
        for k in (1, 2, 3, 4, 5):
            on = k in (1, 3, 5)
            col = KCOL.get(k, GREY_D) if on else GREY_D
            b = VGroup(RoundedRectangle(corner_radius=0.1, width=1.7, height=1.0, color=col, stroke_width=3,
                                        fill_color=col, fill_opacity=0.15 if on else 0.0),
                       Text(f"k = {k}", font_size=28, color=col if on else GREY_B))
            b[1].move_to(b[0])
            bx.append(b)
        row = VGroup(*bx).arrange(RIGHT, buff=0.55).move_to([0, 0.7, 0])
        self.sync(CUES[343].start + 0.4)
        self.play(FadeIn(row, lag_ratio=0.15), run_time=1.2)
        eqn = note("for symmetric blobs, an even level adds nothing to the odd level below it:  k = 2 is k = 1,  k = 4 is k = 3",
                   20, GREY_B).move_to([0, -0.6, 0])
        clamp_width(eqn, 12.2)
        self.frac(343, 0.6, FadeIn(eqn), run_time=0.5)
        lad = card("in practice, the useful ladder is  k = 1, 3, 5", YELLOW, 28, 9.6).move_to([0, -1.9, 0])
        self.at(344, FadeIn(lad, shift=UP * 0.1), run_time=0.7)
        self.snap("ladder")
        # cue 345-346: not better across the board; lose at loose tolerance, win at tight
        self.at(345, *bye(row, eqn, lad), run_time=0.5)
        X = lambda e: -5.8 + (e - 1) * 1.93            # log axis: x position of 10^-e
        ax_ = Line([X(1), -0.2, 0], [X(7), -0.2, 0], color=GREY_B, stroke_width=3)

        def reg(e0, e1, col):
            return Rectangle(width=X(e1) - X(e0), height=1.0, stroke_width=3, color=col, fill_color=col,
                             fill_opacity=0.2).move_to([(X(e0) + X(e1)) / 2, 0.4, 0])
        loose, mid, tight = reg(1, 3.5, C_BAD), reg(3.5, 5, C_BASE), reg(5, 7, C_QUAD)
        lt = Text("plain particles win", font_size=22, color=C_BAD).move_to(loose)
        mt = Text("k = 3: sweet spot", font_size=22, color=C_BASE).move_to(mid)
        tt = Text("k = 5 takes over", font_size=22, color=C_QUAD).move_to(tight)
        ticks = VGroup(*[tex(rf"10^{{-{e}}}", 24, GREY_B).move_to([X(e), -0.7, 0]) for e in range(1, 8)])
        tl = note("target error", 20, GREY_B).move_to([0, -1.3, 0])
        self.sync(CUES[345].start + 0.4)
        self.play(Create(ax_), FadeIn(ticks), FadeIn(tl), run_time=0.8)
        self.play(FadeIn(loose), FadeIn(lt), run_time=0.7)
        self.at(346, FadeIn(mid), FadeIn(mt), FadeIn(tight), FadeIn(tt), run_time=1.0)
        bd = note("approximate boundaries: about 1e-3 to 1e-4, and about 1e-5 (schematic positions)", 18, GREY_B).move_to([0, -2.1, 0])
        self.frac(346, 0.6, FadeIn(bd), run_time=0.5)
        self.snap("regions")
        # cue 347: layout of cells matters more than k
        self.at(347, *bye(ax_, loose, mid, tight, lt, mt, tt, ticks, tl, bd), run_time=0.5)
        cm = card("at moderate accuracy, the way you lay out the cells\nmatters more than the choice of k", YELLOW, 30, 10.6)
        cm.move_to([0, 0.8, 0])
        self.sync(CUES[347].start + 0.5)
        self.play(FadeIn(cm, shift=UP * 0.12), run_time=0.8)
        # cue 348-351: the caveats
        self.at(348, *bye(cm), run_time=0.4)
        ch = ["noise-free cells are not the paper's random markers",
              "the paper's main advantage, less sampling noise, is untested here",
              "one problem, one time horizon, a Fourier field rather than finite elements,\nsingle timings in NumPy",
              "energy is not exactly conserved by my integrator"]
        cv = []
        ys = [1.5, 0.4, -0.7, -1.9]
        for i, s_ in enumerate(ch):
            g = VGroup(cross().scale(0.7), note(s_, 24, WHITE)).arrange(RIGHT, buff=0.3, aligned_edge=UP if "\n" in s_ else ORIGIN)
            clamp_width(g, 12.0)
            g.move_to([0, ys[i], 0])
            g.align_to([-5.6, 0, 0], LEFT)
            cv.append(g)
        cap = note("caveats", 26, YELLOW).move_to([-5.0, 2.3, 0])
        self.sync(CUES[348].start + 0.3)
        self.play(FadeIn(cap), FadeIn(cv[0], shift=RIGHT * 0.12), run_time=0.7)
        self.at(349, FadeIn(cv[1], shift=RIGHT * 0.12), run_time=0.6)
        self.at(350, FadeIn(cv[2], shift=RIGHT * 0.12), run_time=0.6)
        self.at(351, FadeIn(cv[3], shift=RIGHT * 0.12), run_time=0.6)
        self.snap("caveats")
        # cue 352: goodbye
        self.at(352, *bye(cap, *cv), run_time=0.5)
        bye_ = card("Bye, and thank you for watching", YELLOW, 34, 9.0).move_to([0, 0.6, 0])
        self.sync(CUES[352].start + 0.4)
        self.play(FadeIn(bye_, shift=UP * 0.12), run_time=0.8)
        self.snap("end")
        self.finish()