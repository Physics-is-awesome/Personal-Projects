#!/usr/bin/env python3

"""
gempic_scenes.py
================================================================================
Manim animation for "An Introduction to Geometric ElectroMagnetic Particle-In-Cell
Methods (GEMPIC)" (Kraus, Kormann, Morrison, Sonnendrucker), synchronized to the
narration track (GEMPIC.srt).

Render one scene at a time (each clip starts at self.time == 0):

    python3 -m manim -pqh gempic_scenes.py G0
    ...                       or render them all:  for s in G0 G1 ...; do ...; done

Scene map (script section -> scene -> narration cues in GEMPIC.srt)
    G0     title, the geometric idea, the paper           cues   1-  7
    G1     roadmap: five stages                          cues   8- 15
    G2     Vlasov equation and Maxwell's equations       cues  16- 23
    G2_1   sources, two-way coupling                     cues  24- 27
    G3     constraints propagate (continuity)            cues  28- 37
    G3_1   the problem for numerical methods             cues  38- 45
    G3_2   the Lagrange-multiplier route, and GEMPIC's   cues  46- 49
    G4     motivation: patches vs structure, 3 goals     cues  50- 61
    G5     canonical -> noncanonical Poisson bracket     cues  62- 68
    G5_1   the Vlasov-Maxwell bracket and Hamiltonian    cues  69- 72
    G5_2   recovering the Vlasov equation                cues  73- 80
    G5_3   recovering Ampere and Faraday                 cues  81- 84
    G6     Casimir invariants                            cues  85- 95
    G7     differential forms, exterior derivative       cues  96-106
    G7_1   Sobolev spaces of forms, the de Rham complex  cues 107-116
    G7_2   discrete complex, commuting diagram, elements cues 117-130
    G8     discrete Maxwell by projection                cues 131-139
    G8_1   twisted forms, dual complex, weak forms       cues 140-150
    G9     bases, dual bases, degrees of freedom         cues 151-167
    G9_1   the matrices G, C, D and the complex          cues 168-178
    G9_2   mass matrices, matrix Maxwell, continuity     cues 179-191
    G10    from f to markers, fields to coefficients     cues 192-199
    G10_1  functional derivatives w.r.t. the fields      cues 200-210
    G10_2  functional derivatives w.r.t. the particles   cues 211-219
    G10_3  matrices, the Poisson matrix J(u)             cues 220-236
    G11    the Jacobi identity: two conditions           cues 237-257
    G12    discrete Hamiltonian, equations of motion     cues 258-268
    G12_1  charge conservation (Gauss's law)             cues 269-279
    G12_2  discrete Casimirs                             cues 280-290
    G13    1D2V: reduction, 1D complex, B-splines        cues 291-308
    G13_1  1D2V equations and the splitting              cues 309-321
    G14    code: four layers                             cues 322-326
    G14_1  layer 1: B-splines as exact polynomials       cues 327-341
    G14_2  layer 2: de Rham FEM, G and mass matrices     cues 342-360
    G14_3  layer 3: solver state, Poisson init           cues 361-372
    G14_4  exact deposit, J2, Maxwell block              cues 373-384
    G14_5  the time step, goodbye                        cues 385-390

--------------------------------------------------------------------------
NOTE ON AUDIO vs. SCRIPT DRAFT
--------------------------------------------------------------------------
The recorded narration differs from the LaTeX draft, and this file follows the
AUDIO.  In particular the audio contains NO separate section on the general 3D
Hamiltonian splitting / Lie-Trotter / Strang / backward error analysis, and it
ends (cue 390) at the time-step loop WITHOUT the Weibel-instability numerical
result that cue 15 promises.  Those parts of the draft are therefore not
animated.  The exact-sub-flow splitting is shown only in its 1D2V form
(cues 313-321, 385-390), which is what the narration actually says.

--------------------------------------------------------------------------
AUDIO SYNC (same machinery as the kinetic-fluid / metriplectic projects)
--------------------------------------------------------------------------
* Every scene has AUDIO_START / AUDIO_END = the absolute narration time at
  which the clip begins / ends in the final video.  Clips are laid end to end.
* self.sync(t)       waits until the clip's own clock equals narration time t.
* self.at(n, *anims) = "sync to the START of cue n, then play".
* self.frac(n, f, *anims) = "sync to a fraction f (0..1) of cue n's duration,
  then play"  -- for the long cues that contain several beats.
* self.finish() fades the scene out *before* AUDIO_END and then syncs to it.
* If an animation overruns its slot, sync() cannot rewind; it records the beat
  and tear_down() prints a "late beats" report, e.g.
      [sync] G5_1: clip 52.10s / audio 52.10s | late beats: cue 71 (+0.35s)
  Fix a late beat by shortening a run_time or moving the cue earlier.

Debug aid: set SNAP=1 and every self.snap("name") call writes
snaps/<scene>_<name>.png so layouts can be checked without watching.

Theme: uses your emacs_theme module when importable (BG, FG, FG_DIM,
code_line, fit_width, starfield, BufferChrome).  If it is missing, a small
look-alike fallback is defined so the file still renders.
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

# Our own TeX template (independent of the theme module): amsmath + amssymb, plus the
# few physics-package-style macros the script uses (\va, \pdv, \dv, \pb).
_TPL = TexTemplate()
_TPL.add_to_preamble(
    r"\usepackage{amsmath,amssymb}"
    r"\newcommand{\va}[1]{\mathbf{#1}}"
    r"\newcommand{\pdv}[2]{\frac{\partial #1}{\partial #2}}"
    r"\newcommand{\dv}[2]{\frac{d #1}{d #2}}"
    r"\newcommand{\pb}[2]{\{#1,#2\}}"
    r"\newcommand{\dd}{\mathrm{d}}"
    r"\newcommand{\fd}[2]{\frac{\delta #1}{\delta #2}}"
    r"\newcommand{\bb}[1]{\mathbb{#1}}"
)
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

# physics colour code, reused through the whole video
C_STREAM, C_EFORCE, C_BFORCE, C_CURL = BLUE_C, RED_C, GREEN_C, PURPLE_B

# --------------------------------------------------------------------------
# Narration timing
# --------------------------------------------------------------------------
Cue = namedtuple("Cue", "start end text")


def _find_srt():
    cands = [os.environ.get("GEMPIC_SRT")]
    try:
        cands.append(Path(__file__).with_name("GEMPIC.srt"))
    except NameError:
        pass
    cands += [Path.cwd() / "GEMPIC.srt", Path.cwd() / "gempic.srt",
              Path("~/Music/GEMPIC.srt").expanduser(),
              Path("/mnt/user-data/uploads/GEMPIC.srt")]
    for c in cands:
        if c and Path(c).exists():
            return Path(c)
    raise FileNotFoundError("GEMPIC.srt not found (set GEMPIC_SRT=/path/to/file)")


def _load_cues(path):
    block = re.compile(
        r"(\d+)\s*\n(\d\d):(\d\d):(\d\d),(\d\d\d)\s*-->\s*(\d\d):(\d\d):(\d\d),(\d\d\d)"
        r"\s*\n(.*?)(?=\n\s*\n|\Z)", re.S)
    sec = lambda h, m, s, ms: int(h) * 3600 + int(m) * 60 + int(s) + int(ms) / 1000
    cues = {}
    text = Path(path).read_text(encoding="utf-8")
    for m in block.finditer(text.strip() + "\n\n"):
        g = m.groups()
        cues[int(g[0])] = Cue(sec(*g[1:5]), sec(*g[5:9]), " ".join(g[9].split()))
    return cues


CUES = _load_cues(_find_srt())
TOTAL_DURATION = max(c.end for c in CUES.values())

# scene name -> first cue.  A scene runs from the start of its first cue to the
# start of the next scene's first cue (G0 starts at t = 0).
PLAN = [("G0", 1), ("G1", 8), ("G2", 16), ("G2_1", 24), ("G3", 28), ("G3_1", 38),
        ("G3_2", 46), ("G4", 50), ("G5", 62), ("G5_1", 69), ("G5_2", 73), ("G5_3", 81),
        ("G6", 85), ("G7", 96), ("G7_1", 107), ("G7_2", 117), ("G8", 131), ("G8_1", 140),
        ("G9", 151), ("G9_1", 168), ("G9_2", 179), ("G10", 192), ("G10_1", 200),
        ("G10_2", 211), ("G10_3", 220), ("G11", 237), ("G12", 258), ("G12_1", 269),
        ("G12_2", 280), ("G13", 291), ("G13_1", 309), ("G14", 322), ("G14_1", 327),
        ("G14_2", 342), ("G14_3", 361), ("G14_4", 373), ("G14_5", 385)]
START, END = {}, {}
for _i, (_n, _c) in enumerate(PLAN):
    START[_n] = 0.0 if _i == 0 else CUES[_c].start
for _i, (_n, _c) in enumerate(PLAN):
    END[_n] = START[PLAN[_i + 1][0]] if _i + 1 < len(PLAN) else TOTAL_DURATION
ALL_SCENES = [n for n, _ in PLAN]


def chrome_for(position, tab="gempic.tex"):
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
        """Fade everything out except persistent chrome and `keep` (e.g. the
        section header, so the next clip of the same section can start with it
        already on screen)."""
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

    def wipe(self, keep=(), **kw):
        """FadeOut everything except chrome/stars and `keep` (list of mobjects)."""
        objs = [m for m in self.mobjects
                if m not in self._persist and m not in keep and not isinstance(m, ValueTracker)]
        return [FadeOut(m) for m in objs]

    def snap(self, label):
        if os.environ.get("SNAP"):
            os.makedirs("snaps", exist_ok=True)
            self.renderer.update_frame(self)
            self.renderer.camera.get_image().save(f"snaps/{type(self).__name__}_{label}.png")


# --------------------------------------------------------------------------
# Small building blocks
# --------------------------------------------------------------------------
def hdr(text, size=34, kind="subsection"):
    h = code_line([("\\" + kind, BLUE), ("{", FG_DIM), (text, PURPLE), ("}", FG_DIM)],
                  font_size=size)
    return place_header(h)


_SUB = dict(zip("0123456789aehijklmnoprstuvx", "₀₁₂₃₄₅₆₇₈₉ₐₑₕᵢⱼₖₗₘₙₒₚᵣₛₜᵤᵥₓ"))


def usub(s):
    """Unicode sub/superscripts for plain Text labels (Text is not TeX): x_a -> xₐ, G^T -> Gᵀ."""
    s = re.sub(r"_([0-9aehijklmnoprstuvx])", lambda m: _SUB[m.group(1)], s)
    return s.replace("^T", "ᵀ")


def note(text, size=20, color=GREY_B, **kw):
    return Text(usub(text), font_size=size, color=color, line_spacing=0.9, **kw)


def tex(s, size=34, color=None, **kw):
    m = MathTex(s, font_size=size, **kw)
    if color is not None:
        m.set_color(color)
    return m


def chip(label, color=BLUE, size=22, dashed=False, fill=0.0):
    t = Text(usub(label), font_size=size)
    box = RoundedRectangle(corner_radius=0.12, width=t.width + 0.5, height=t.height + 0.38,
                           color=color, fill_color=color, fill_opacity=fill)
    if dashed:
        box = DashedVMobject(box, num_dashes=40)
    t.move_to(box.get_center())
    return VGroup(box, t)


def card(lines, color=BLUE, size=20, width=None, line_spacing=0.9):
    t = Text(usub(lines), font_size=size, line_spacing=line_spacing)
    w = max(width or 0, t.width + 0.5)
    box = RoundedRectangle(corner_radius=0.12, width=w, height=t.height + 0.4, color=color)
    t.move_to(box.get_center())
    return VGroup(box, t)


def at_left(m, y, x=LEFT_X):
    """Place m with its left edge at x and its centre line at y."""
    m.move_to([x, y, 0], aligned_edge=LEFT)
    return m


def fit_box(m, max_w, max_h=None):
    """Shrink m (never enlarge) to fit inside max_w x max_h."""
    if m.width > max_w:
        m.set_width(max_w)
    if max_h is not None and m.height > max_h:
        m.set_height(max_h)
    return m


def out(*mobs):
    """FadeOut a bunch of mobjects (skipping None)."""
    return [FadeOut(m) for m in mobs if m is not None]


def mono(s, size=20, color=GREY_A):
    """Monospace text for code snippets and identifiers."""
    return Text(s, font="Monospace", font_size=size, color=color)


def tick_axes(center, w, h, xr, yr, xl=None, yl=None, size=22):
    """Axes of physical size w x h centred at `center` with optional labels."""
    ax = Axes(x_range=xr, y_range=yr, x_length=w, y_length=h,
              axis_config={"include_tip": False, "stroke_width": 2}).move_to(center)
    g = VGroup(ax)
    if xl:
        g.add(tex(xl, size, GREY_B).next_to(ax, DOWN, buff=0.08).align_to(ax, RIGHT))
    if yl:
        g.add(tex(yl, size, GREY_B).next_to(ax, UP, buff=0.08).align_to(ax, LEFT))
    return ax, g


def bspline(p, t):
    """Cardinal B-spline N_p(t) of degree p (support [0, p+1], unit integral);
    Cox-de Boor recursion, vectorised."""
    t = np.asarray(t, float)
    if p == 0:
        return np.where((t >= 0) & (t < 1), 1.0, 0.0)
    return (t * bspline(p - 1, t) + (p + 1 - t) * bspline(p - 1, t - 1)) / p


def bspline_anti(p, t, n=4000):
    """F_p(t) = integral of N_p from -inf to t (numerical, for plotting)."""
    s = np.linspace(-0.01, p + 1.01, n)
    c = np.cumsum(bspline(p, s)) * (s[1] - s[0])
    return np.interp(t, s, c / c[-1])


def stage_row(num, text, color, y, width=10.6, x=LEFT_X):
    """One numbered roadmap row: [num] text."""
    n = Text(str(num), font_size=26, color=color)
    dot = Circle(radius=0.27, color=color, stroke_width=3).move_to([x + 0.3, y, 0])
    n.move_to(dot)
    t = Text(text, font_size=24, color=FG)
    fit_box(t, width - 0.9)
    t.move_to([x + 0.8, y, 0], aligned_edge=LEFT)
    return VGroup(dot, n, t)


# ==========================================================================
# G0 -- title, the geometric idea, the paper   (cues 1-7)
# ==========================================================================
class G0(SyncedScene):
    AUDIO_START, AUDIO_END = START["G0"], END["G0"]
    STARS = (40, 5)

    def construct(self):
        title = code_line([("* ", FG_DIM), ("GEMPIC: Geometric ElectroMagnetic Particle-In-Cell", FG)],
                          font_size=30)
        fit_width(title)
        title.to_edge(UP, buff=1.0).to_edge(LEFT, buff=0.8)
        # cue 1-2: welcome; a different way of building a PIC method
        self.at(1, Write(title), run_time=1.4)
        pic = card("Particle-in-cell\nmethod for plasma", TEAL, 26, 4.4).move_to([0, 0.5, 0])
        self.at(2, FadeIn(pic, shift=UP * 0.2), run_time=0.8)
        # cue 3: the usual method: write a scheme that looks sensible, then check conservation laws
        U = VGroup(chip("write down a scheme", BLUE, 22), chip("check which conservation\nlaws it happens to respect", ORANGE, 20))
        U.arrange(RIGHT, buff=1.2).move_to([0, 1.2, 0])
        fit_box(U, 11.5)
        ua = Arrow(U[0].get_right(), U[1].get_left(), buff=0.1, color=GREY_B)
        ul = note("the usual method", 22, YELLOW).next_to(U, UP, buff=0.25)
        self.at(3, FadeOut(pic), FadeIn(U[0], shift=RIGHT * 0.2), FadeIn(ul), run_time=0.8)
        self.frac(3, 0.5, GrowArrow(ua), FadeIn(U[1], shift=RIGHT * 0.2), run_time=0.8)
        # cue 4: the geometric approach turns us around
        self.sync(CUES[4].start, tag=4)
        tr = CurvedArrow(U[1].get_bottom() + DOWN * 0.1, U[0].get_bottom() + DOWN * 0.1,
                         angle=TAU / 5, color=RED)
        self.wait(1.2)
        # cue 5: structure first, then a discretization forced to keep it
        Gm = VGroup(chip("identify the mathematical\nstructure of Vlasov-Maxwell", GREEN, 20),
                    chip("build a discretization forced\nto keep that structure", TEAL, 20))
        Gm.arrange(RIGHT, buff=1.2).move_to([0, -1.5, 0])
        fit_box(Gm, 11.5)
        ga = Arrow(Gm[0].get_right(), Gm[1].get_left(), buff=0.1, color=GREY_B)
        gl = note("the geometric approach", 22, GREEN).next_to(Gm, UP, buff=0.25)
        self.at(5, FadeOut(tr), FadeIn(Gm[0], shift=RIGHT * 0.2), FadeIn(gl), run_time=1.0)
        self.frac(5, 0.55, GrowArrow(ga), FadeIn(Gm[1], shift=RIGHT * 0.2), run_time=1.0)
        # cue 6: GEMPIC for short
        gem = Text("GEMPIC", font_size=64, color=YELLOW, weight=BOLD).move_to([0, 0.0, 0])
        long = Text("Geometric  ElectroMagnetic  Particle-In-Cell", font_size=26, color=GREY_B)
        long.next_to(gem, DOWN, buff=0.25)
        self.at(6, *self.wipe(keep=[title]), run_time=0.6)
        self.play(FadeIn(gem, scale=0.9), run_time=0.8)
        self.frac(6, 0.5, FadeIn(long, shift=UP * 0.1), run_time=0.8)
        # cue 7: the paper and its authors
        paper = VGroup(Text("M. Kraus, K. Kormann, P. J. Morrison, E. Sonnendrucker", font_size=24, color=FG),
                       Text("GEMPIC: Geometric ElectroMagnetic Particle-In-Cell Methods", font_size=24, color=ORANGE))
        paper.arrange(DOWN, buff=0.2)
        pb = SurroundingRectangle(paper, color=ORANGE, buff=0.3, corner_radius=0.12)
        pg = VGroup(pb, paper)
        fit_box(pg, 11.5).move_to([0, -2.5, 0])
        self.at(7, FadeIn(pg, shift=UP * 0.2), gem.animate.shift(UP * 0.8), long.animate.shift(UP * 0.8), run_time=1.0)
        self.snap("title")
        self.finish()


# ==========================================================================
# G1 -- roadmap: five stages   (cues 8-15)
# ==========================================================================
class G1(SyncedScene):
    AUDIO_START, AUDIO_END = START["G1"], END["G1"]

    def construct(self):
        header = hdr("Scope and roadmap")
        self.at(8, Write(header), run_time=0.7)
        rows = [("Review the Vlasov equations and the constraints a numerical method must respect", BLUE_C),
                ("Write Vlasov-Maxwell as a non-canonical Hamiltonian system; find its Casimir invariants", GREEN_C),
                ("Discretize the fields with finite element exterior calculus: a discrete de Rham complex", ORANGE),
                ("Discretize the Poisson bracket: particles for f, finite elements for the fields", PURPLE_B),
                ("Integrate in time by Hamiltonian splitting: every step an exact Poisson map", RED_C)]
        ys = [1.75, 0.8, -0.15, -1.1, -2.05]
        R = []
        for k, ((txt, col), y) in enumerate(zip(rows, ys)):
            r = stage_row(k + 1, txt, col, y, width=11.0)
            R.append(r)
        # cue 8: "we will follow their path closely, five stages ... one, review ..."
        self.frac(8, 0.45, FadeIn(R[0], shift=RIGHT * 0.2), run_time=0.7)
        # cue 9 ("2.") is a quarter-second blip: the second row arrives with cue 10
        self.at(10, FadeIn(R[1], shift=RIGHT * 0.2), run_time=0.7)
        self.at(12, FadeIn(R[2], shift=RIGHT * 0.2), run_time=0.7)
        self.at(13, FadeIn(R[3], shift=RIGHT * 0.2), run_time=0.7)
        self.at(14, FadeIn(R[4], shift=RIGHT * 0.2), run_time=0.7)
        # cue 15: concrete example 1D2V Vlasov-Maxwell; finish with a numerical test (Weibel)
        ex = chip("concrete example:  1D2V Vlasov-Maxwell", YELLOW, 24, fill=0.1)
        wb = chip("numerical test:  Weibel instability", TEAL, 24, fill=0.1)
        both = VGroup(ex, wb).arrange(RIGHT, buff=0.6).move_to([0, -3.0, 0])
        fit_box(both, 12.0)
        self.at(15, FadeIn(ex, shift=UP * 0.15), run_time=0.7)
        self.frac(15, 0.6, FadeIn(wb, shift=UP * 0.15), run_time=0.7)
        self.snap("roadmap")
        self.finish()


# ==========================================================================
# G2 -- Vlasov equation and Maxwell's equations   (cues 16-23)
# ==========================================================================
class G2(SyncedScene):
    AUDIO_START, AUDIO_END = START["G2"], END["G2"]

    def construct(self):
        header = hdr("Vlasov-Maxwell Review")
        self.add(header)
        # cue 16: non-relativistic Vlasov equation, normalised units, species s with q_s, m_s
        V = MathTex(r"\pdv{f_s}{t}+", r"\va v\cdot\nabla_{\va x}f_s", r"+", r"\frac{q_s}{m_s}\big(\va E+\va v\times\va B\big)\cdot\nabla_{\va v}f_s",
                    r"=0", font_size=42)
        V[1].set_color(C_STREAM)
        V[3].set_color(C_EFORCE)
        fit_box(V, 11.6).move_to([0, 1.75, 0])
        sp = note("species s: charge q_s, mass m_s;   f_s(t, x, v) on phase space", 20, GREY_B).move_to([0, 2.35, 0])
        self.at(16, FadeIn(sp, shift=DOWN * 0.1), run_time=0.6)
        self.frac(16, 0.2, Write(V), run_time=2.4)
        # cue 17: f_s is constant along particle trajectories
        c17 = chip("f_s is constant along particle trajectories", YELLOW, 22, fill=0.08).move_to([0, 0.75, 0])
        self.at(17, FadeIn(c17, shift=UP * 0.1), run_time=0.6)
        # cue 18: streaming in space; accelerated in velocity space by the Lorentz force
        b1 = Brace(V[1], DOWN, buff=0.1, color=C_STREAM)
        l1 = note("stream in space", 18, C_STREAM).next_to(b1, DOWN, buff=0.08)
        b2 = Brace(V[3], DOWN, buff=0.1, color=C_EFORCE)
        l2 = note("accelerated in velocity space\nby the Lorentz force", 18, C_EFORCE).next_to(b2, DOWN, buff=0.08)
        self.at(18, FadeOut(c17), GrowFromCenter(b1), FadeIn(l1), run_time=0.8)
        self.frac(18, 0.5, GrowFromCenter(b2), FadeIn(l2), run_time=0.8)
        # cue 19: Maxwell's equations in these units
        M = MathTex(r"\pdv{\va E}{t}-\nabla\times\va B&=-\va J\\",
                    r"\pdv{\va B}{t}+\nabla\times\va E&=0\\",
                    r"\nabla\cdot\va E&=\rho\\",
                    r"\nabla\cdot\va B&=0", font_size=38)
        M[0].set_color(C_CURL); M[1].set_color(C_CURL)
        M[2].set_color(ORANGE); M[3].set_color(ORANGE)
        fit_box(M, 6.0).move_to([-3.4, -1.4, 0])
        self.at(19, *out(b1, l1, b2, l2), run_time=0.4)
        self.play(V.animate.scale(0.8).move_to([0, 2.0, 0]), FadeOut(sp), LaggedStart(*[Write(m) for m in M], lag_ratio=0.35), run_time=3.0)
        # cue 20: c and permeability scaled to 1; keep m_s and the signed charge q_s
        n20 = VGroup(note("speed of light and vacuum permeability scaled to 1", 19, GREY_B),
                     note("but keep m_s and the signed charge q_s: species stay distinguishable", 19, YELLOW)).arrange(DOWN, buff=0.15, aligned_edge=LEFT)
        n20.move_to([3.2, -0.6, 0])
        fit_box(n20, 6.4)
        self.at(20, FadeIn(n20, shift=LEFT * 0.2), run_time=0.7)
        # cue 21: first two evolution equations; second two constraints
        bE = Brace(VGroup(M[0], M[1]), RIGHT, buff=0.1, color=C_CURL)
        lE = note("evolution", 20, C_CURL).next_to(bE, RIGHT, buff=0.1)
        bC = Brace(VGroup(M[2], M[3]), RIGHT, buff=0.1, color=ORANGE)
        lC = note("constraints", 20, ORANGE).next_to(bC, RIGHT, buff=0.1)
        self.at(21, FadeOut(n20), GrowFromCenter(bE), FadeIn(lE), run_time=0.7)
        self.frac(21, 0.55, GrowFromCenter(bC), FadeIn(lC), run_time=0.7)
        # cue 22: solved with appropriate initial and boundary conditions; cue 23: periodic
        n22 = note("solved with appropriate initial and boundary conditions", 20, GREY_B).move_to([3.4, -2.8, 0])
        self.at(22, FadeIn(n22, shift=UP * 0.1), run_time=0.6)
        # periodic tile: the domain repeated in every direction
        tile = VGroup(*[Square(side_length=0.7, color=TEAL if (i == 0 and j == 0) else GREY_D, stroke_width=2).move_to([i * 0.7, j * 0.7, 0])
                        for i in range(-1, 2) for j in range(-1, 2)])
        tile.move_to([4.7, 1.1, 0])
        pn = note("periodic boundaries:\nno boundary terms", 19, TEAL).next_to(tile, DOWN, buff=0.15)
        self.at(23, FadeOut(n22), FadeIn(tile), FadeIn(pn), run_time=0.8)
        self.snap("VM")
        self.finish()


# ==========================================================================
# G2_1 -- sources: two-way coupling   (cues 24-27)
# ==========================================================================
class G2_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["G2_1"], END["G2_1"]

    def construct(self):
        header = hdr("Vlasov-Maxwell Review")
        self.add(header)
        # cue 24: the two systems are coupled through the sources
        P = card("Vlasov\nparticles  f_s", BLUE, 26, 3.6).move_to([-4.4, 0.8, 0])
        F = card("Maxwell\nfields  E, B", PURPLE_B, 26, 3.6).move_to([4.4, 0.8, 0])
        self.at(24, FadeIn(P, shift=RIGHT * 0.2), FadeIn(F, shift=LEFT * 0.2), run_time=0.9)
        # cue 25: charge and current density are velocity-space moments of f_s
        S = MathTex(r"\rho=\sum_s q_s\!\int f_s\,\dd^3v,\qquad \va J=\sum_s q_s\!\int f_s\,\va v\,\dd^3v", font_size=40)
        fit_box(S, 11.5).move_to([0, -1.1, 0])
        sc = note("moments of the distribution function", 21, YELLOW).next_to(S, DOWN, buff=0.25)
        self.at(25, Write(S), run_time=2.4)
        self.play(FadeIn(sc), run_time=0.5)
        # cue 26: particles move in the field
        a_pf = Arrow(F.get_left() + DOWN * 0.35, P.get_right() + DOWN * 0.35, buff=0.15, color=PURPLE_B)
        l_pf = note("particles move in the fields", 20, PURPLE_B).next_to(a_pf, DOWN, buff=0.1).shift(UP * 0.0)
        self.at(26, GrowArrow(a_pf), FadeIn(l_pf), run_time=0.8)
        # cue 27: fields are driven by the particles
        a_fp = Arrow(P.get_right() + UP * 0.35, F.get_left() + UP * 0.35, buff=0.15, color=BLUE)
        l_fp = note("fields are driven by the particles", 20, BLUE).next_to(a_fp, UP, buff=0.1)
        self.at(27, GrowArrow(a_fp), FadeIn(l_fp), run_time=0.8)
        self.snap("coupling")
        self.finish()


# ==========================================================================
# G3 -- constraints propagate   (cues 28-37)
# ==========================================================================
class G3(SyncedScene):
    AUDIO_START, AUDIO_END = START["G3"], END["G3"]

    def construct(self):
        header = hdr("Charge Conservation and Constraint Propagation", size=30, kind="subsubsection")
        # cue 28: constraints are not independent of the evolution equations
        self.at(28, Write(header), run_time=0.7)
        ch = chip("the constraints are not independent of the evolution equations", YELLOW, 22, fill=0.08)
        fit_box(ch, 11.5).move_to([0, 2.1, 0])
        self.frac(28, 0.3, FadeIn(ch, shift=UP * 0.1), run_time=0.6)
        # cue 29: divergence of Ampere; Gauss replaces div E with rho
        a1 = tex(r"\nabla\cdot\Big(\pdv{\va E}{t}-\nabla\times\va B\Big)=-\nabla\cdot\va J", 34)
        a2 = tex(r"\pdv{}{t}\big(\nabla\cdot\va E\big)-\nabla\cdot\nabla\times\va B=-\nabla\cdot\va J", 34)
        a1.move_to([-3.1, 0.9, 0]); a2.move_to([-3.1, 0.0, 0])
        fit_box(a1, 6.6); fit_box(a2, 6.6)
        self.at(29, Write(a1), run_time=1.8)
        gs = tex(r"\nabla\cdot\va E=\rho", 30, ORANGE).move_to([-3.1, 1.5, 0])
        self.play(FadeIn(gs), run_time=0.4)
        self.frac(29, 0.6, TransformFromCopy(a1, a2), run_time=1.5)
        # cue 30: div of curl vanishes -> continuity
        cont = MathTex(r"\pdv{\rho}{t}+\nabla\cdot\va J=0", font_size=46, color=YELLOW).move_to([-3.1, -1.25, 0])
        cb = SurroundingRectangle(cont, color=YELLOW, buff=0.2)
        self.at(30, Write(cont), Create(cb), run_time=1.4)
        # cue 31: Maxwell's equations are only consistent when this holds
        n31 = note("Maxwell's equations are only consistent when continuity holds", 19, ORANGE).move_to([-3.1, -2.25, 0])
        fit_box(n31, 6.6)
        self.at(31, FadeIn(n31, shift=UP * 0.1), run_time=0.5)
        # cue 32: continuity follows from the Vlasov equation: integrate over velocity space
        r1 = MathTex(r"\int\!\Big[\pdv{f_s}{t}+\va v\!\cdot\!\nabla_{\va x}f_s+\frac{q_s}{m_s}\nabla_{\va v}\!\cdot\!\big((\va E+\va v\times\va B)f_s\big)\Big]\dd^3v=0", font_size=30)
        fit_box(r1, 6.6).move_to([3.5, 0.9, 0])
        rl = note("integrate Vlasov over all of velocity space", 18, GREY_B).next_to(r1, UP, buff=0.15)
        self.at(32, FadeIn(rl), Write(r1), run_time=2.6)
        # cue 33: the force term is a total v-derivative -> zero, since div_v (v x B) = 0
        r2 = tex(r"\nabla_{\va v}\!\cdot(\va v\times\va B)=0\ \Rightarrow\ \text{force term}=\!\int\!\nabla_{\va v}\!\cdot(\cdots)\,\dd^3v=0", 26, GREEN)
        fit_box(r2, 6.6).move_to([3.5, -0.2, 0])
        r3 = tex(r"\Rightarrow\ \pdv{\rho}{t}+\nabla\cdot\va J=0", 34, YELLOW).move_to([3.5, -1.25, 0])
        self.at(33, Write(r2), run_time=2.2)
        self.play(Write(r3), run_time=1.0)
        # cue 34: this gives new information -> clear and keep continuity
        self.at(34, *self.wipe(keep=[header, cont, cb]), run_time=0.5)
        self.play(VGroup(cont, cb).animate.move_to([0, 1.8, 0]), run_time=0.6)
        # cue 35: define the residual of Gauss's law
        RE = tex(r"R_E\equiv\nabla\cdot\va E-\rho", 36, ORANGE).move_to([-3.8, 0.75, 0])
        self.at(35, Write(RE), run_time=1.2)
        # cue 36: and of div B; differentiate in time
        RB = tex(r"R_B\equiv\nabla\cdot\va B", 36, ORANGE).move_to([-3.8, -0.65, 0])
        dRE = MathTex(r"\pdv{R_E}{t}=\nabla\cdot\big(\nabla\times\va B-\va J\big)-\pdv{\rho}{t}=-\Big(\pdv{\rho}{t}+\nabla\cdot\va J\Big)=0", font_size=30)
        fit_box(dRE, 7.4).move_to([2.2, 0.75, 0])
        dRB = tex(r"\pdv{R_B}{t}=-\nabla\cdot\nabla\times\va E=0", 32).move_to([2.2, -0.65, 0])
        self.at(36, Write(RB), run_time=1.0)
        self.play(Write(dRE), run_time=2.2)
        self.play(Write(dRB), run_time=1.2)
        # cue 37: constraints hold at t=0 -> Ampere and Faraday keep them satisfied, provided continuity holds
        res = chip("constraints hold at t = 0   ⇒   Ampère and Faraday keep them satisfied,\nprovided continuity holds", YELLOW, 22, fill=0.1)
        fit_box(res, 11.5).move_to([0, -2.2, 0])
        self.at(37, FadeIn(res, shift=UP * 0.15), run_time=0.8)
        self.snap("propagation")
        self.finish()


# ==========================================================================
# G3_1 -- the problem for numerical methods   (cues 38-45)
# ==========================================================================
class G3_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["G3_1"], END["G3_1"]

    def construct(self):
        header = hdr("The Problem for Numerical Methods", size=30, kind="subsubsection")
        self.add(header)
        # cue 38: the argument rests on two exact identities
        i1 = tex(r"\nabla\cdot\nabla\times=0", 40, BLUE_C)
        i2 = tex(r"\pdv{\rho}{t}+\nabla\cdot\va J=0", 40, GREEN_C)
        i1.move_to([-3.6, 1.9, 0]); i2.move_to([3.6, 1.9, 0])
        self.at(38, Write(i1), run_time=1.4)
        self.frac(38, 0.45, Write(i2), run_time=1.4)
        # cue 39: neither is automatically inherited when we approximate
        x1 = Cross(i1, stroke_color=RED, stroke_width=6).scale(0.8)
        x2 = Cross(i2, stroke_color=RED, stroke_width=6).scale(0.8)
        n39 = note("neither is automatically inherited by an approximation", 21, RED).move_to([0, 1.0, 0])
        self.at(39, Create(x1), Create(x2), FadeIn(n39), run_time=0.9)
        # cue 40-41: incompatible discrete curl and div -> div B_h drifts from zero
        axL, gL = tick_axes([-3.6, -0.9, 0], 5.0, 2.2, [0, 10, 5], [0, 1.2, 1], r"t", r"|\nabla\!\cdot\!\va B_h|", 22)
        drift = axL.plot(lambda x: 0.12 * x ** 0.9, x_range=[0, 10], color=RED, stroke_width=4)
        l1 = note("discrete curl and div not compatible:\ndiv B_h drifts away from zero", 18, RED).next_to(axL, DOWN, buff=0.45)
        self.at(40, FadeIn(gL), FadeIn(l1), run_time=0.6)
        self.at(41, Create(drift), run_time=2.0, rate_func=linear)
        # cue 42: deposit not satisfying discrete continuity -> Gauss violated, grows
        axR, gR = tick_axes([3.6, -0.9, 0], 5.0, 2.2, [0, 10, 5], [0, 1.2, 1], r"t", r"|\nabla\!\cdot\!\va E_h-\rho_h|", 22)
        grow = axR.plot(lambda x: 0.014 * x ** 2 + 0.03, x_range=[0, 10], color=RED, stroke_width=4)
        l2 = note("deposit breaks discrete continuity:\nGauss's law violated, and it grows", 18, RED).next_to(axR, DOWN, buff=0.45)
        self.at(42, FadeIn(gR), FadeIn(l2), run_time=0.6)
        self.play(Create(grow), run_time=3.5, rate_func=linear)
        # cue 43-45: the task is clear: two requirements
        self.at(43, *self.wipe(keep=[header]), run_time=0.5)
        t43 = Text("the task of a numerical method is clear", font_size=34, color=YELLOW).move_to([0, 1.9, 0])
        self.play(FadeIn(t43, shift=UP * 0.15), run_time=0.6)
        q1 = tex(r"\mathbb{D}\,\mathbb{C}=0", 52, BLUE_C)
        q1l = note("discrete divergence of the\ndiscrete curl vanishes", 22, BLUE_C)
        g1 = VGroup(q1, q1l).arrange(DOWN, buff=0.25).move_to([-3.4, 0.0, 0])
        q2 = tex(r"\dot{\boldsymbol\rho}=\mathbb{G}^{\!\top}\mathsf{j}", 52, GREEN_C)
        q2l = note("sources satisfy a discrete\ncontinuity equation compatible\nwith those operators", 22, GREEN_C)
        g2 = VGroup(q2, q2l).arrange(DOWN, buff=0.25).move_to([3.4, 0.0, 0])
        self.at(44, FadeIn(g1, shift=UP * 0.15), run_time=0.8)
        self.at(45, FadeIn(g2, shift=UP * 0.15), run_time=0.8)
        self.snap("task")
        self.finish()


# ==========================================================================
# G3_2 -- the other route (Lagrange multipliers) vs GEMPIC's   (cues 46-49)
# ==========================================================================
class G3_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["G3_2"], END["G3_2"]

    def construct(self):
        header = hdr("The Problem for Numerical Methods", size=30, kind="subsubsection")
        self.add(header)
        # cue 46: another route: modify Maxwell with two scalar Lagrange multipliers
        mod = MathTex(r"\pdv{\va E}{t}-\nabla\times\va B+\nabla\psi=-\va J,\qquad"
                      r"\pdv{\va B}{t}+\nabla\times\va E+\nabla\phi=0", font_size=34)
        fit_box(mod, 11.0).move_to([0, 1.5, 0])
        lab = note("modified Maxwell (schematic): two extra scalar unknowns ψ, φ, Lagrange multipliers for the divergence constraints", 18, GREY_B)
        fit_box(lab, 11.5).move_to([0, 2.25, 0])
        wp = note("well posed even when continuity fails", 22, YELLOW).move_to([0, 0.65, 0])
        self.at(46, FadeIn(lab), Write(mod), run_time=2.6)
        self.frac(46, 0.7, FadeIn(wp, shift=UP * 0.1), run_time=0.7)
        # cue 47: multipliers become small only when continuity is nearly satisfied
        mp = tex(r"\psi,\ \phi\ \text{small}\ \Longleftrightarrow\ \pdv{\rho}{t}+\nabla\cdot\va J\approx0", 34, ORANGE).move_to([0, -0.2, 0])
        self.at(47, Write(mp), run_time=1.8)
        # cue 48: cleans up errors but does not prevent them
        cl = chip("cleans up errors   —   does not prevent them", RED, 24, fill=0.08).move_to([0, -1.1, 0])
        self.at(48, FadeIn(cl, shift=UP * 0.15), run_time=0.7)
        # cue 49: GEMPIC takes the first route
        r1 = card("Route 1  (GEMPIC):  build the compatibility into\nthe discretization from the beginning", GREEN, 22, 6.4).move_to([-2.7, -2.55, 0])
        r2 = card("Route 2:  clean up afterwards", GREY_B, 22, 4.4).move_to([4.3, -2.55, 0])
        self.at(49, FadeIn(r2), FadeIn(r1, shift=RIGHT * 0.2), r2.animate.set_opacity(0.4), run_time=1.0)
        self.snap("routes")
        self.finish()


# ==========================================================================
# G4 -- motivation: why a geometric approach?   (cues 50-61)
# ==========================================================================
class G4(SyncedScene):
    AUDIO_START, AUDIO_END = START["G4"], END["G4"]

    def construct(self):
        header = hdr("Motivation: Why a Geometric Approach?", size=32)
        self.at(50, Write(header), run_time=0.7)
        # cue 50: a traditional recipe does not guarantee that the deposited current satisfies continuity
        rec = card("traditional PIC recipe\n(interpolate, push, deposit)", BLUE, 22, 5.0).move_to([-3.6, 1.2, 0])
        q = tex(r"\pdv{\rho_h}{t}+\nabla\cdot\va J_h\overset{?}{=}0", 38, YELLOW).move_to([3.6, 1.2, 0])
        a = Arrow(rec.get_right(), q.get_left(), buff=0.2, color=GREY_B)
        self.frac(50, 0.1, FadeIn(rec, shift=RIGHT * 0.2), run_time=0.7)
        self.frac(50, 0.45, GrowArrow(a), Write(q), run_time=1.4)
        # cue 51: many fixes exist, but they are added after the scheme is designed
        fix = chip("many fixes (current correction, divergence cleaning...)\nadded AFTER the scheme is designed", RED, 20, fill=0.08)
        fit_box(fix, 11.0).move_to([0, -0.5, 0])
        self.at(51, FadeIn(fix, shift=UP * 0.15), run_time=0.8)
        # cue 52: over long runs: not local accuracy, but qualitative structure of the discrete flow
        self.at(52, *self.wipe(keep=[header]), run_time=0.5)
        ax, g = tick_axes([-3.2, -0.3, 0], 6.2, 3.4, [0, 10, 5], [0, 2, 1], r"t", r"\text{energy error}", 24)
        self.play(FadeIn(g), run_time=0.5)
        t52 = VGroup(note("long simulations:", 22, YELLOW),
                     note("local accuracy is not the whole story", 22, GREY_B),
                     note("does the discrete flow have the\nright qualitative structure?", 22, GREEN)).arrange(DOWN, buff=0.2, aligned_edge=LEFT)
        t52.move_to([3.9, 0.3, 0])
        self.play(FadeIn(t52, shift=LEFT * 0.2), run_time=0.7)
        # cue 53: symplectic integrators: the classic example
        drift = ax.plot(lambda x: 0.1 + 0.16 * x + 0.08 * math.sin(4 * x), x_range=[0, 10], color=RED, stroke_width=4)
        bnd = ax.plot(lambda x: 0.55 + 0.12 * math.sin(4 * x), x_range=[0, 10], color=GREEN, stroke_width=4)
        ld = note("generic integrator: drift", 18, RED).next_to(ax.c2p(7.0, 1.75), UP, buff=0.05).shift(LEFT * 0.4)
        lb = note("symplectic integrator", 18, GREEN).next_to(ax.c2p(5.0, 0.8), UP, buff=0.12)
        self.at(53, FadeOut(t52), run_time=0.4)
        self.play(Create(drift), FadeIn(ld), run_time=1.6, rate_func=linear)
        self.play(Create(bnd), FadeIn(lb), run_time=1.6, rate_func=linear)
        # cue 54: not exactly energy conserving, but they conserve a nearby modified Hamiltonian
        mh = tex(r"\tilde H=H+\Delta t^{p}H_p+\cdots\ \ \text{is conserved (nearly)}", 28, TEAL).move_to([3.7, -2.2, 0])
        fit_box(mh, 6.2)
        mh.move_to([3.7, 1.6, 0])
        self.at(54, FadeIn(mh, shift=DOWN * 0.1), run_time=0.8)
        # cue 55: so the energy error stays bounded instead of drifting
        bd = chip("energy error stays bounded\ninstead of drifting", GREEN, 22, fill=0.08).move_to([3.7, 0.0, 0])
        self.at(55, FadeIn(bd, shift=UP * 0.1), run_time=0.7)
        # cue 56: goal: carry this idea over to Vlasov-Maxwell and kinetic systems
        self.at(56, *self.wipe(keep=[header]), run_time=0.5)
        goal = card("goal: carry this idea over to\nVlasov-Maxwell and broader kinetic systems", YELLOW, 28, 9.0).move_to([0, 1.5, 0])
        self.play(FadeIn(goal, scale=0.95), run_time=0.8)
        # cue 57-61: three properties
        p1 = card("1  Gauss's law and  ∇·B = 0\nto machine precision,\nat every single step\n(Casimirs of the discrete bracket)", BLUE, 20, 3.9)
        p2 = card("2  time integrator preserves\nthe discrete Poisson structure\nexactly: good long-time\nbehaviour, modified energy", GREEN, 20, 3.9)
        p3 = card("3  deposition is not an add-on:\nit comes out of the derivation\nand the geometric structure", ORANGE, 20, 3.9)
        row = VGroup(p1, p2, p3).arrange(RIGHT, buff=0.25).move_to([0, -0.9, 0])
        fit_box(row, 12.0)
        self.at(57, goal.animate.scale(0.8).move_to([0, 1.6, 0]), run_time=0.6)
        self.at(58, FadeIn(p1, shift=UP * 0.2), run_time=0.8)
        self.at(59, FadeIn(p2, shift=UP * 0.2), run_time=0.8)
        self.at(60, FadeIn(p3, shift=UP * 0.2), run_time=0.8)
        self.at(61, Indicate(p3, color=ORANGE, scale_factor=1.05), run_time=0.9)
        self.snap("three")
        self.finish()


# ==========================================================================
# G5 -- canonical -> noncanonical Poisson bracket   (cues 62-68)
# ==========================================================================
class G5(SyncedScene):
    AUDIO_START, AUDIO_END = START["G5"], END["G5"]

    def construct(self):
        header = hdr("Hamiltonian Structure of Vlasov-Maxwell", size=32)
        self.add(header)
        sub = note("What is a noncanonical Poisson bracket?", 24, YELLOW).next_to(header, DOWN, buff=0.25).align_to(header, LEFT)
        self.add(sub)
        # cue 62: canonical Hamiltonian system (q, p); dF/dt = {F, H}
        ev = tex(r"\dv{F}{t}=\{F,H\}", 50).move_to([-3.4, 0.2, 0])
        qp = note("canonical coordinates:  positions q,  momenta p", 20, GREY_B).next_to(sub, DOWN, buff=0.35)
        self.at(62, FadeIn(qp), Write(ev), run_time=1.6)
        # cue 63: with the canonical bracket
        cb = tex(r"\{F,G\}=\pdv{F}{q}\pdv{G}{p}-\pdv{F}{p}\pdv{G}{q}", 40).next_to(ev, DOWN, buff=0.5)
        fit_box(cb, 6.4)
        cm = tex(r"=\nabla F\cdot J_c\,\nabla G,\qquad J_c=\begin{pmatrix}0&1\\-1&0\end{pmatrix}\ \text{constant}", 30, GREY_B).next_to(cb, DOWN, buff=0.35)
        fit_box(cm, 6.4)
        self.at(63, Write(cb), run_time=1.8)
        self.play(FadeIn(cm, shift=UP * 0.1), run_time=0.8)
        # cue 64-65: the generalisation keeps only four properties
        props = VGroup(
            VGroup(Text("bilinear", font_size=24, color=BLUE_C)),
            VGroup(Text("antisymmetric", font_size=24, color=BLUE_C), tex(r"\{F,G\}=-\{G,F\}", 26, GREY_B)),
            VGroup(Text("Leibniz rule", font_size=24, color=GREEN_C), tex(r"\{FG,K\}=F\{G,K\}+G\{F,K\}", 26, GREY_B)),
            VGroup(Text("Jacobi identity", font_size=24, color=ORANGE), tex(r"\{F,\{G,K\}\}+\text{cyc.}=0", 26, GREY_B)),
        )
        for p_ in props:
            p_.arrange(RIGHT, buff=0.3)
        props.arrange(DOWN, buff=0.3, aligned_edge=LEFT).move_to([3.7, 0.7, 0])
        fit_box(props, 6.2)
        ttl = note("the bracket generalises: all we ask for is", 21, YELLOW).next_to(props, UP, buff=0.3).align_to(props, LEFT)
        self.at(64, FadeIn(ttl), FadeIn(props[0], shift=LEFT * 0.2), run_time=0.7)
        self.frac(64, 0.55, FadeIn(props[1], shift=LEFT * 0.2), run_time=0.7)
        self.at(65, FadeIn(props[2], shift=LEFT * 0.2), run_time=0.7)
        self.frac(65, 0.5, FadeIn(props[3], shift=LEFT * 0.2), run_time=0.7)
        # cue 66: noncanonical: the bracket depends on the state, so J is not constant
        nc = tex(r"\{F,G\}=\nabla F\cdot J(\va u)\,\nabla G", 38, ORANGE).move_to([0, -2.1, 0])
        nb = note("noncanonical: the Poisson matrix depends on the state itself", 21, ORANGE).next_to(nc, DOWN, buff=0.2)
        self.at(66, FadeOut(cm), Write(nc), run_time=1.5)
        self.play(FadeIn(nb), run_time=0.5)
        # cue 67-68: Vlasov-Maxwell is like this: brackets involve f_s and B explicitly
        vm = card("Vlasov-Maxwell:  J depends on  f_s  and  B  explicitly", RED, 24, 8.4).move_to([0, -3.15, 0])
        self.at(67, FadeIn(vm, shift=UP * 0.1), run_time=0.7)
        self.at(68, Indicate(vm, color=RED, scale_factor=1.04), run_time=0.9)
        self.finish()


# ==========================================================================
# G5_1 -- the Vlasov-Maxwell bracket and the Hamiltonian   (cues 69-72)
# ==========================================================================
BRACKET_LINES = [
    (r"\{F,G\}=\sum_s\int f_s\Big[\fd{F}{f_s},\fd{G}{f_s}\Big]\dd^3x\,\dd^3v", C_STREAM),
    (r"-\sum_s\frac{q_s}{m_s}\int f_s\Big(\fd{F}{\va E}\cdot\nabla_{\va v}\fd{G}{f_s}-\fd{G}{\va E}\cdot\nabla_{\va v}\fd{F}{f_s}\Big)\dd^3x\,\dd^3v", C_EFORCE),
    (r"+\sum_s\frac{q_s}{m_s^2}\int f_s\,\va B\cdot\Big(\nabla_{\va v}\fd{F}{f_s}\times\nabla_{\va v}\fd{G}{f_s}\Big)\dd^3x\,\dd^3v", C_BFORCE),
    (r"+\int\Big(\fd{F}{\va E}\cdot\nabla\times\fd{G}{\va B}-\fd{G}{\va E}\cdot\nabla\times\fd{F}{\va B}\Big)\dd^3x", C_CURL),
]


def bracket_group(size=26, width=11.6):
    rows = VGroup()
    for s, c in BRACKET_LINES:
        m = MathTex(s, font_size=size, color=c)
        rows.add(fit_box(m, width))
    rows.arrange(DOWN, buff=0.54, aligned_edge=LEFT)
    return rows


class G5_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["G5_1"], END["G5_1"]

    def construct(self):
        header = hdr("Hamiltonian Structure of Vlasov-Maxwell", size=32)
        self.add(header)
        rows = bracket_group().move_to([0, 0.35, 0])
        # NOTE on signs: with dF/dt = {F,H}, the minus in line 2 is what makes
        # d_t E = curl B - J and the E.grad_v f term of Vlasov come out with the right sign.
        inner = tex(r"[g,h]_s=\frac1{m_s}\big(\nabla_{\va x}g\cdot\nabla_{\va v}h-\nabla_{\va v}g\cdot\nabla_{\va x}h\big)", 28, GREY_B)
        inner.move_to([0, -2.6, 0])
        fit_box(inner, 10.5)
        # cue 69: bracket for functionals of f_s, E, B; inner bracket; line 1 = free streaming; line 2 couples to E
        self.at(69, Write(rows[0]), run_time=2.2)
        self.frac(69, 0.4, FadeIn(inner, shift=UP * 0.1), run_time=0.8)
        l1 = note("free streaming of a particle", 19, C_STREAM).next_to(rows[0], RIGHT, buff=0.25)
        if l1.get_right()[0] > RIGHT_X:
            l1.next_to(rows[0], DOWN, buff=0.08).align_to(rows[0], LEFT)
        self.frac(69, 0.62, FadeIn(l1), run_time=0.4)
        self.frac(69, 0.72, Write(rows[1]), run_time=2.4)
        l2 = note("couples the particles to the electric field", 19, C_EFORCE).next_to(rows[1], DOWN, buff=0.06).align_to(rows[1], LEFT)
        self.play(FadeIn(l2), run_time=0.4)
        # cue 70: third line = Lorentz force from B; B inside the bracket makes it noncanonical
        self.at(70, Write(rows[2]), run_time=2.0)
        l3 = note("Lorentz force from the magnetic field  -  B sits INSIDE the bracket: noncanonical", 19, C_BFORCE)
        fit_box(l3, 11.5).next_to(rows[2], DOWN, buff=0.06).align_to(rows[2], LEFT)
        self.play(FadeIn(l3), run_time=0.5)
        box3 = SurroundingRectangle(rows[2], color=C_BFORCE, buff=0.06)
        self.play(Create(box3), run_time=0.6)
        # cue 71: last line = field-only part, produces the curl terms of Maxwell
        self.at(71, FadeOut(box3), Write(rows[3]), run_time=1.8)
        l4 = note("field-only part: produces the curl terms of Maxwell's equations", 19, C_CURL)
        fit_box(l4, 11.5).next_to(rows[3], DOWN, buff=0.06).align_to(rows[3], LEFT)
        self.play(FadeIn(l4), run_time=0.5)
        # cue 72: Hamiltonian = kinetic + field energy; functional derivatives are simple
        self.at(72, *out(inner, l1, l2, l3, l4, rows), run_time=0.7)
        H = tex(r"H=\sum_s\frac{m_s}{2}\int|\va v|^2f_s\,\dd^3x\,\dd^3v+\frac12\int\big(|\va E|^2+|\va B|^2\big)\dd^3x", 34, YELLOW)
        fit_box(H, 11.5).move_to([0, 1.0, 0])
        Hd = tex(r"\fd{H}{f_s}=\frac{m_s|\va v|^2}{2},\qquad\fd{H}{\va E}=\va E,\qquad\fd{H}{\va B}=\va B", 34, GREY_A)
        fit_box(Hd, 11.0).move_to([0, -1.5, 0])
        self.play(Write(H), run_time=2.0)
        self.play(FadeIn(Hd, shift=UP * 0.1), run_time=0.8)
        self.snap("bracket")
        self.finish()


# ==========================================================================
# G5_2 -- recovering the Vlasov equation   (cues 73-80)
# ==========================================================================
class G5_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["G5_2"], END["G5_2"]

    def construct(self):
        header = hdr("Hamiltonian Structure of Vlasov-Maxwell", size=32)
        self.add(header)
        # cue 73-74: do the brackets reproduce the equations we started with? choose F = point evaluation of f_s
        goal = note("do these brackets reproduce the equations we started with?   F = point evaluation of f_s", 21, YELLOW)
        fit_box(goal, 11.5).move_to([0, 2.45, 0])
        self.at(73, FadeIn(goal, shift=DOWN * 0.1), run_time=0.7)
        F = tex(r"F_{\va x_0,\va v_0}=\int f_s(\va x,\va v)\,\delta(\va x-\va x_0)\,\delta(\va v-\va v_0)\,\dd^3x\,\dd^3v=f_s(\va x_0,\va v_0)", 32)
        fit_box(F, 11.4).move_to([0, 1.65, 0])
        self.at(74, Write(F), run_time=2.4)
        # cue 75: its functional derivative is a product of delta functions
        Fd = tex(r"\fd{F}{f_s}=\delta(\va x-\va x_0)\,\delta(\va v-\va v_0)\equiv\delta_0", 32, TEAL).move_to([0, 0.8, 0])
        self.at(75, Write(Fd), run_time=1.6)
        # cue 76: insert F and H; integrate by parts, line 1 gives streaming
        r1 = tex(r"\{F,H\}_1=\int f_s\Big[\delta_0,\tfrac{m_s|\va v|^2}{2}\Big]=-\,\va v\cdot\nabla_{\va x}f_s", 30, C_STREAM)
        r2 = tex(r"\{F,H\}_2=+\frac{q_s}{m_s}\int f_s\,\va E\cdot\nabla_{\va v}\delta_0=-\frac{q_s}{m_s}\va E\cdot\nabla_{\va v}f_s", 30, C_EFORCE)
        r3 = tex(r"\{F,H\}_3=\frac{q_s}{m_s}\int f_s\,\va B\cdot\big(\nabla_{\va v}\delta_0\times\va v\big)=-\frac{q_s}{m_s}(\va v\times\va B)\cdot\nabla_{\va v}f_s", 30, C_BFORCE)
        R = VGroup(*[fit_box(r, 11.4) for r in (r1, r2, r3)]).arrange(DOWN, buff=0.4, aligned_edge=LEFT).move_to([0, -1.2, 0])
        self.at(76, Write(r1), run_time=2.6)
        # cue 77-78: second line: F does not depend on E, and dH/dE = E
        self.at(77, Indicate(r1, color=C_STREAM, scale_factor=1.0), run_time=0.5)
        why2 = note("F does not depend on E,  δH/δE = E", 18, GREY_B).next_to(r2, RIGHT, buff=0.2)
        self.at(78, Write(r2), run_time=2.6)
        # cue 79: third line: the triple product rearranges (cyclic) -> final term
        self.at(79, Write(r3), run_time=2.8)
        cyc = note("triple product:  B·(a×v) = a·(v×B),   and  ∇_v·(v×B) = 0", 18, GREY_B)
        fit_box(cyc, 9).next_to(r3, DOWN, buff=0.3).align_to(r3, LEFT)
        self.play(FadeIn(cyc), run_time=0.4)
        # cue 80: adding up recovers the Vlasov equation
        self.at(80, *out(goal, F, Fd, cyc), R.animate.scale(0.8).move_to([0, 0.9, 0]), run_time=0.8)
        V = tex(r"\pdv{f_s}{t}=\{F,H\}\ \Longrightarrow\ \pdv{f_s}{t}+\va v\cdot\nabla_{\va x}f_s+\frac{q_s}{m_s}\big(\va E+\va v\times\va B\big)\cdot\nabla_{\va v}f_s=0", 34, YELLOW)
        fit_box(V, 11.4).move_to([0, -1.5, 0])
        vb = SurroundingRectangle(V, color=YELLOW, buff=0.2)
        self.play(Write(V), run_time=2.2)
        self.play(Create(vb), run_time=0.6)
        self.snap("vlasov")
        self.finish()


# ==========================================================================
# G5_3 -- recovering Ampere and Faraday   (cues 81-84)
# ==========================================================================
class G5_3(SyncedScene):
    AUDIO_START, AUDIO_END = START["G5_3"], END["G5_3"]

    def construct(self):
        header = hdr("Hamiltonian Structure of Vlasov-Maxwell", size=32)
        self.add(header)
        # cue 81: electric field: F = integral of a . E, componentwise
        F = tex(r"F_{\va a}=\int\va a\cdot\va E\,\dd^3x\ \Rightarrow\ \fd{F}{\va E}=\va a,\quad\fd{F}{f_s}=0,\quad\fd{F}{\va B}=0", 32).move_to([0, 2.0, 0])
        fit_box(F, 11.4)
        self.at(81, Write(F), run_time=2.6)
        # cue 82: second line pairs with grad_v dH/df = m_s v
        s2 = tex(r"\text{line 2:}\ -\sum_s\frac{q_s}{m_s}\int f_s\,\va a\cdot\nabla_{\va v}\Big(\frac{m_s|\va v|^2}{2}\Big)=-\int\va a\cdot\va J\,\dd^3x", 30, C_EFORCE)
        fit_box(s2, 11.4).move_to([0, 0.8, 0])
        self.frac(81, 0.6, Write(s2), run_time=1.3)
        self.at(82, Indicate(s2, color=C_EFORCE, scale_factor=1.03), run_time=1.0)
        # cue 83: together with curl B -> Ampere's law
        s4 = tex(r"\text{line 4:}\ \int\va a\cdot\nabla\times\va B\,\dd^3x", 30, C_CURL).move_to([-3.0, -0.3, 0])
        am = tex(r"\pdv{\va E}{t}=\nabla\times\va B-\va J", 44, YELLOW).move_to([0, -1.5, 0])
        ab = SurroundingRectangle(am, color=YELLOW, buff=0.2)
        self.at(83, Write(s4), run_time=1.4)
        self.play(Write(am), Create(ab), run_time=1.6)
        # cue 84: Faraday from line 4 only; the full system, the Poisson structure to conserve
        self.at(84, *out(F, s2, s4), am.animate.move_to([-3.4, 1.3, 0]), ab.animate.move_to([-3.4, 1.3, 0]), run_time=0.8)
        fa = tex(r"\pdv{\va B}{t}=-\nabla\times\va E", 44, C_CURL).move_to([3.2, 1.3, 0])
        fl = note("F = ∫ b·B : only line 4 contributes   ->   Faraday's law", 19, GREY_B).next_to(fa, DOWN, buff=0.25)
        fit_box(fl, 6.2)
        self.play(Write(fa), FadeIn(fl), run_time=1.4)
        full = card("Vlasov + Ampere + Faraday  =  { · , H } with the Vlasov-Maxwell bracket\nthis is the Poisson structure we want to preserve", GREEN, 24, 10.5).move_to([0, -1.2, 0])
        self.frac(84, 0.55, FadeIn(full, shift=UP * 0.15), run_time=0.9)
        self.snap("full")
        self.finish()


# ==========================================================================
# G6 -- Casimir invariants   (cues 85-95)
# ==========================================================================
class G6(SyncedScene):
    AUDIO_START, AUDIO_END = START["G6"], END["G6"]

    def construct(self):
        header = hdr("Casimir Invariants", size=34)
        self.add(header)
        # cue 85: definition  {C, G} = 0 for every functional G
        d = tex(r"\{C,G\}=0\qquad\text{for every functional }G", 46, YELLOW).move_to([0, 2.0, 0])
        self.at(85, Write(d), run_time=2.0)
        # cue 86-87: C conserved whatever Hamiltonian; a property of the bracket, not the dynamics
        c86 = tex(r"\dv{C}{t}=\{C,H\}=0\quad\text{for ANY Hamiltonian }H", 36, GREEN).move_to([0, 0.95, 0])
        self.at(86, Write(c86), run_time=1.8)
        c87 = note("Casimirs are properties of the bracket, not of the dynamics", 22, GREY_B).move_to([0, 0.15, 0])
        self.at(87, FadeIn(c87, shift=UP * 0.1), run_time=0.7)
        # cue 88-: three families
        self.at(88, *out(d, c86, c87), run_time=0.5)
        t88 = note("Vlasov-Maxwell: three families", 26, YELLOW).move_to([0, 2.1, 0])
        self.play(FadeIn(t88), run_time=0.5)
        # cue 89-90: Liouville
        k1 = tex(r"C_1=\sum_s\int h_s(f_s)\,\dd^3x\,\dd^3v", 36, BLUE_C)
        k1l = VGroup(Text("Liouville:", font_size=22, color=BLUE_C), note("phase-space volume is preserved; every ∫h(f) is conserved", 19)).arrange(RIGHT, buff=0.2)
        k1x = note("examples: particle number, entropy-like quantities", 19, GREY_B)
        g1 = VGroup(k1, k1l, k1x).arrange(DOWN, buff=0.18, aligned_edge=LEFT)
        fit_box(g1, 11.4).move_to([0, 0.75, 0])
        self.at(89, FadeIn(k1, shift=UP * 0.1), FadeIn(k1l), run_time=0.9)
        self.at(90, FadeIn(k1x, shift=UP * 0.1), run_time=0.6)
        # cue 91-92: Gauss's law
        k2 = tex(r"C_2=\int h(\va x)\Big(\nabla\cdot\va E-\sum_sq_s\!\int f_s\,\dd^3v\Big)\dd^3x", 36, ORANGE)
        k2l = note("h arbitrary and C_2 conserved for every h   ->   ∇·E − ρ is conserved pointwise: Gauss's law", 19, ORANGE)
        g2 = VGroup(k2, k2l).arrange(DOWN, buff=0.18, aligned_edge=LEFT)
        fit_box(g2, 11.4).move_to([0, -1.0, 0])
        self.at(91, FadeIn(g2, shift=UP * 0.1), run_time=1.0)
        # cue 92-93: for any function h of B
        k3 = tex(r"C_3=\int h(\va x)\,\nabla\cdot\va B\,\dd^3x", 36, C_CURL)
        k3l = note("a pseudo-Casimir: commutes with everything, but ...", 19, C_CURL)
        g3 = VGroup(k3, k3l).arrange(DOWN, buff=0.18, aligned_edge=LEFT)
        fit_box(g3, 11.4).move_to([0, -2.6, 0])
        self.at(92, FadeIn(g3, shift=UP * 0.1), run_time=0.9)
        # cue 94-95: Jacobi identity only holds on the set where div B = 0 ; reappears in the discrete setting
        jb = chip("the Jacobi identity itself holds only where  ∇·B = 0", RED, 22, fill=0.08)
        fit_box(jb, 11.0).move_to([0, -3.35, 0])
        self.at(93, *out(g1, g2), g3.animate.move_to([0, 0.5, 0]), run_time=0.8)
        jb.move_to([0, -0.6, 0])
        self.at(94, FadeIn(jb, shift=UP * 0.15), run_time=0.7)
        nx = chip("discrete setting: the Jacobi identity will FORCE the discrete B to be divergence free", GREEN, 20, fill=0.08)
        fit_box(nx, 11.4).move_to([0, -1.9, 0])
        self.at(95, FadeIn(nx, shift=UP * 0.15), run_time=0.8)
        self.snap("casimirs")
        self.finish()


# --------------------------------------------------------------------------
# helpers for the FEEC / de Rham diagrams
# --------------------------------------------------------------------------
def lab_arrow(a, b, label, color=GREY_B, size=22, side=UP, buff=0.12, label_buff=0.08):
    """Arrow a -> b with a TeX label beside it."""
    ar = Arrow(a, b, buff=buff, color=color, stroke_width=3, max_tip_length_to_length_ratio=0.2)
    lb = MathTex(label, font_size=size, color=color).next_to(ar, side, buff=label_buff)
    return VGroup(ar, lb)


def mini_cube(center, s=0.8, color=ORANGE):
    """Isometric cube: front square, offset back square, connecting edges."""
    f = Square(side_length=s, color=color, stroke_width=3, fill_color=color, fill_opacity=0.18)
    b = Square(side_length=s, color=color, stroke_width=2).shift(RIGHT * 0.3 + UP * 0.28)
    ed = VGroup(*[Line(f.get_corner(c), b.get_corner(c), color=color, stroke_width=2)
                  for c in (UL, UR, DR)])
    g = VGroup(b, ed, f)
    return g.move_to(center)


def chain_nodes(labels, xs, y, colors=None, size=40):
    nodes = VGroup()
    for k, (s, x) in enumerate(zip(labels, xs)):
        c = colors[k] if colors else FG
        nodes.add(MathTex(s, font_size=size, color=c).move_to([x, y, 0]))
    return nodes


# ==========================================================================
# G7 -- differential forms: what lives where   (cues 96-106)
# ==========================================================================
class G7(SyncedScene):
    AUDIO_START, AUDIO_END = START["G7"], END["G7"]

    def construct(self):
        header = hdr("Finite Element Exterior Calculus", size=32)
        # cue 96: discretize the fields so the discrete bracket has the right structure:
        # need a discretization that respects  curl grad = 0, div curl = 0
        idn = tex(r"\nabla\times\nabla\phi=0,\qquad\nabla\cdot\nabla\times\va A=0", 42, YELLOW).move_to([0, 1.2, 0])
        n96 = note("the discrete Maxwell equations must respect these identities", 22, GREY_B).next_to(idn, DOWN, buff=0.3)
        self.at(96, Write(header), Write(idn), FadeIn(n96), run_time=1.8)
        # cue 97: FEEC, Arnold, Falk, Winther
        fe = card("Finite Element Exterior Calculus  (FEEC)\nArnold, Falk, Winther", GREEN, 28, 8.6).move_to([0, -1.6, 0])
        self.at(97, FadeIn(fe, shift=UP * 0.2), run_time=0.9)
        # cue 98: elements known for decades; FEEC explained why they fit together
        old = note("individual element spaces were known for decades", 21, GREY_B).move_to([-3.4, -3.05, 0])
        why = note("FEEC explains why they fit together", 21, GREEN).move_to([3.4, -3.05, 0])
        self.at(98, FadeIn(old), run_time=0.6)
        self.frac(98, 0.55, FadeIn(why), run_time=0.6)
        # cue 99-100: different quantities = different kinds of objects, hidden by vectors
        self.at(99, *self.wipe(keep=[header]), run_time=0.5)
        vE = tex(r"\va E=(E_x,E_y,E_z)", 34, RED_C).move_to([-3.6, 1.4, 0])
        vB = tex(r"\va B=(B_x,B_y,B_z)", 34, GREEN_C).move_to([3.6, 1.4, 0])
        vv = note("as vectors they look alike ...", 22, GREY_B).move_to([0, 2.3, 0])
        self.play(FadeIn(vv), Write(vE), Write(vB), run_time=1.2)
        dk = note("... but they are different kinds of objects", 24, YELLOW).move_to([0, 0.5, 0])
        self.at(100, FadeIn(dk, shift=UP * 0.1), run_time=0.7)
        # cue 101-103: k-forms and what they integrate over
        self.at(101, *out(vE, vB, vv, dk), run_time=0.5)
        t101 = note("a k-form is something you integrate over a k-dimensional region", 24, YELLOW).move_to([0, 2.35, 0])
        self.play(FadeIn(t101), run_time=0.5)
        xs = [-4.8, -1.6, 1.6, 4.8]
        pt = Dot([xs[0], 0.7, 0], radius=0.12, color=BLUE_C)
        cv = ParametricFunction(lambda t: np.array([xs[1] - 0.6 + 1.2 * t, 0.7 + 0.35 * math.sin(2.6 * t * math.pi / 1.0), 0]),
                                t_range=[0, 1], color=TEAL, stroke_width=5)
        sf = Polygon([-0.6, -0.35, 0], [0.5, -0.35, 0], [0.7, 0.4, 0], [-0.4, 0.4, 0], color=GREEN_C,
                     fill_color=GREEN_C, fill_opacity=0.25, stroke_width=3).move_to([xs[2], 0.7, 0])
        vo = mini_cube([xs[3], 0.7, 0], 0.8, ORANGE)
        shapes = [pt, cv, sf, vo]
        names = [("0-form", "point", BLUE_C), ("1-form", "curve", TEAL), ("2-form", "surface", GREEN_C), ("3-form", "volume", ORANGE)]
        labs = VGroup()
        for x, (a, b, c) in zip(xs, names):
            l = VGroup(Text(a, font_size=26, color=c), Text(b, font_size=20, color=GREY_B)).arrange(DOWN, buff=0.08).move_to([x, -0.45, 0])
            labs.add(l)
        self.at(102, *[FadeIn(s_, scale=0.7) for s_ in shapes], run_time=0.9)
        self.play(*[FadeIn(l_) for l_ in labs], run_time=0.7)
        # cue 103: they match the electromagnetic objects used in PIC
        em = VGroup(tex(r"\phi", 34, BLUE_C), tex(r"\va E,\ \va A", 34, TEAL), tex(r"\va B", 34, GREEN_C), tex(r"\rho",34, ORANGE))
        for e_, x in zip(em, xs):
            e_.move_to([x, -1.6, 0])
        self.at(103, *[FadeIn(e_, shift=UP * 0.15) for e_ in em], run_time=0.9)
        # cue 104: voltage = line integral of E ; magnetic flux = surface integral of B
        v = tex(r"V=\int_{\gamma}\va E\cdot\dd\va l", 28, TEAL).move_to([xs[1], -2.6, 0])
        fl = tex(r"\Phi=\int_{S}\va B\cdot\dd\va S", 28, GREEN_C).move_to([xs[2], -2.6, 0])
        vl = note("voltage", 18, TEAL).next_to(v, DOWN, buff=0.1)
        fll = note("magnetic flux", 18, GREEN_C).next_to(fl, DOWN, buff=0.1)
        self.at(104, Write(v), Write(fl), FadeIn(vl), FadeIn(fll), run_time=1.4)
        # cue 105-106: exterior derivative d : k -> k+1 = grad, curl, div; d d = 0
        self.at(105, *self.wipe(keep=[header]), run_time=0.5)
        nodes = chain_nodes([r"\Lambda^0", r"\Lambda^1", r"\Lambda^2", r"\Lambda^3"], xs, 0.9, [BLUE_C, TEAL, GREEN_C, ORANGE], 52)
        names2 = [r"\nabla", r"\nabla\times", r"\nabla\cdot"]
        cols = [BLUE_C, TEAL, GREEN_C]
        arrs = VGroup(*[lab_arrow([xs[k] + 0.6, 0.9, 0], [xs[k + 1] - 0.6, 0.9, 0], r"\dd\ =\ " + names2[k], cols[k], 24) for k in range(3)])
        t105 = note("exterior derivative d : k-forms -> (k+1)-forms", 24, YELLOW).move_to([0, 2.3, 0])
        self.play(FadeIn(t105), FadeIn(nodes), run_time=0.8)
        self.play(LaggedStart(*[FadeIn(a_) for a_ in arrs], lag_ratio=0.3), run_time=1.6)
        dd = tex(r"\dd\,\dd=0\ \Longleftrightarrow\ \nabla\times\nabla=0\ \text{ and }\ \nabla\cdot\nabla\times=0", 38, YELLOW).move_to([0, -1.1, 0])
        fit_box(dd, 11.4)
        self.at(106, Write(dd), run_time=2.0)
        self.snap("forms")
        self.finish()


# ==========================================================================
# G7_1 -- Sobolev spaces of forms, the de Rham complex   (cues 107-116)
# ==========================================================================
class G7_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["G7_1"], END["G7_1"]

    def construct(self):
        header = hdr("The de Rham Complex", size=32)
        self.add(header)
        # cue 107: forms on Omega in R^3, L2 inner product with the Hodge star, Sobolev space of forms
        ip = tex(r"(\omega,\eta)=\int_\Omega\omega\wedge\star\eta\,,\qquad L^2\Lambda^k(\Omega)", 38).move_to([0, 2.2, 0])
        fit_box(ip, 11.0)
        self.at(107, Write(ip), run_time=2.2)
        H = tex(r"H\Lambda^k(\Omega)=\big\{\omega\in L^2\Lambda^k(\Omega):\ \dd\omega\in L^2\Lambda^{k+1}(\Omega)\big\}", 38, YELLOW).move_to([0, 0.9, 0])
        fit_box(H, 11.4)
        self.frac(107, 0.45, Write(H), run_time=2.2)
        # cue 108: in words
        w = note("square-integrable forms whose exterior derivatives are also square-integrable", 22, GREY_B).move_to([0, -0.1, 0])
        fit_box(w, 11.4)
        self.at(108, FadeIn(w, shift=UP * 0.1), run_time=0.7)
        # cue 109: in 3D, d of a 3-form vanishes: H Lambda^3 = L2
        t109 = tex(r"\dd(\text{3-form})=0\ \Longrightarrow\ H\Lambda^3(\Omega)=L^2(\Omega)", 36, ORANGE).move_to([0, -1.2, 0])
        fit_box(t109, 11.0)
        self.at(109, Write(t109), run_time=1.8)
        # cue 110: vector-calculus language: the familiar spaces
        self.at(110, *out(ip, H, w, t109), run_time=0.5)
        xs = [-4.8, -1.6, 1.6, 4.8]
        spaces = chain_nodes([r"H^1", r"H(\mathrm{curl})", r"H(\mathrm{div})", r"L^2"], xs, 0.8, [BLUE_C, TEAL, GREEN_C, ORANGE], 44)
        ops = VGroup(*[lab_arrow([xs[k] + 0.85, 0.8, 0], [xs[k + 1] - 0.85, 0.8, 0], o, c, 22)
                       for k, (o, c) in enumerate(zip([r"\nabla", r"\nabla\times", r"\nabla\cdot"], [BLUE_C, TEAL, GREEN_C]))])
        self.play(LaggedStart(*[FadeIn(s_) for s_ in spaces], lag_ratio=0.2), run_time=1.2)
        self.play(LaggedStart(*[FadeIn(o_) for o_ in ops], lag_ratio=0.3), run_time=1.2)
        # cue 111: this is the sequence in Maxwell's equations
        mx = note("the sequence of function spaces that appears in Maxwell's equations", 22, YELLOW).move_to([0, 2.1, 0])
        self.at(111, FadeIn(mx), run_time=0.6)
        # cue 112: complex: image of each operator sits inside the kernel of the next
        cx = tex(r"\operatorname{im}(\nabla)\subseteq\ker(\nabla\times),\qquad\operatorname{im}(\nabla\times)\subseteq\ker(\nabla\cdot)", 32, GREEN).move_to([0, -0.7, 0])
        fit_box(cx, 11.4)
        self.at(112, Write(cx), run_time=2.2)
        # cue 113: restatement; if the inclusions are equalities the sequence is exact
        ex = tex(r"\operatorname{im}=\ker\ \text{(equalities)}\ \Longrightarrow\ \text{the sequence is \emph{exact}}", 34, YELLOW).move_to([0, -1.7, 0])
        fit_box(ex, 11.0)
        self.at(113, Write(ex), run_time=1.8)
        # cue 114: curl-free is a gradient; div-free is a curl
        ch = VGroup(tex(r"\nabla\times\va F=0\ \Rightarrow\ \va F=\nabla\phi", 30, TEAL),
                    tex(r"\nabla\cdot\va G=0\ \Rightarrow\ \va G=\nabla\times\va A", 30, GREEN_C)).arrange(RIGHT, buff=0.9).move_to([0, -2.55, 0])
        fit_box(ch, 11.4)
        self.at(114, *out(cx), FadeIn(ch, shift=UP * 0.1), run_time=0.8)
        # cue 115-116: periodic -> harmonic fields; exact only up to these
        hm = chip("periodic domain: constants are curl-free without being gradients  (harmonic fields)", RED, 20, fill=0.08)
        fit_box(hm, 11.4).move_to([0, -3.15, 0])
        self.at(115, FadeIn(hm, shift=UP * 0.1), run_time=0.8)
        self.at(116, Indicate(hm, color=RED, scale_factor=1.03), run_time=0.8)
        self.snap("derham")
        self.finish()


# ==========================================================================
# G7_2 -- discrete complex, commuting diagram, elements   (cues 117-130)
# ==========================================================================
def commuting_diagram(xs=(-4.4, -1.5, 1.4, 4.3), ytop=1.0, ybot=-1.3):
    top = chain_nodes([r"H^1", r"H(\mathrm{curl})", r"H(\mathrm{div})", r"L^2"], xs, ytop, [BLUE_C, TEAL, GREEN_C, ORANGE], 40)
    bot = chain_nodes([r"V_0", r"V_1", r"V_2", r"V_3"], xs, ybot, [BLUE_C, TEAL, GREEN_C, ORANGE], 44)
    names = [r"\nabla", r"\nabla\times", r"\nabla\cdot"]
    cols = [BLUE_C, TEAL, GREEN_C]
    ta = VGroup(*[lab_arrow([xs[k] + 0.85, ytop, 0], [xs[k + 1] - 0.85, ytop, 0], names[k], cols[k], 22) for k in range(3)])
    ba = VGroup(*[lab_arrow([xs[k] + 0.5, ybot, 0], [xs[k + 1] - 0.5, ybot, 0], names[k], cols[k], 22, side=DOWN) for k in range(3)])
    va = VGroup(*[lab_arrow([xs[k], ytop - 0.45, 0], [xs[k], ybot + 0.45, 0], r"\Pi^%d" % k, GREY_B, 24, side=LEFT if k % 2 == 0 else RIGHT)
                  for k in range(4)])
    return top, bot, ta, ba, va


class G7_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["G7_2"], END["G7_2"]

    def construct(self):
        header = hdr("The Discrete Complex and the Commuting Diagram", size=28, kind="subsubsection")
        self.add(header)
        top, bot, ta, ba, va = commuting_diagram()
        # cue 117: useful: reproduce this complex exactly at the discrete level
        n117 = note("we can reproduce this complex EXACTLY at the discrete level", 24, YELLOW).move_to([0, 2.35, 0])
        self.at(117, FadeIn(n117), FadeIn(top), FadeIn(ta), run_time=1.0)
        # cue 118: finite-dimensional subspaces V_k of the function spaces
        sub = tex(r"V_0\subset H^1,\ \ V_1\subset H(\mathrm{curl}),\ \ V_2\subset H(\mathrm{div}),\ \ V_3\subset L^2", 28, GREY_A).move_to([0, -2.6, 0])
        fit_box(sub, 11.4)
        self.at(118, FadeIn(bot, shift=UP * 0.2), FadeIn(sub), run_time=1.0)
        # cue 119: same operators map each space ONTO the next
        self.at(119, FadeIn(ba), run_time=0.9)
        n119 = note("the very same operators map each V_k into V_{k+1}", 20, GREEN).move_to([0, -3.2, 0])
        self.play(FadeIn(n119), run_time=0.5)
        # cue 120: interpolation / projection operators Pi
        self.at(120, FadeOut(sub), FadeIn(va), run_time=1.0)
        # cue 121-122: the central diagram of FEEC; commuting = go around either way
        box = SurroundingRectangle(VGroup(top, bot, va), color=YELLOW, buff=0.3, corner_radius=0.15)
        cm = tex(r"\dd\,\Pi^k=\Pi^{k+1}\,\dd", 40, YELLOW).move_to([0, -2.55, 0])
        self.at(121, Create(box), FadeOut(n119), run_time=0.8)
        self.at(122, Write(cm), run_time=1.2)
        # cue 123: example: grad then project into V1 == project into V0 then grad
        p1 = ba[0][0].copy().set_color(RED).set_stroke(width=6)
        p2 = va[0][0].copy().set_color(RED).set_stroke(width=6)
        ex = tex(r"\Pi^1\,\nabla\phi=\nabla\,\Pi^0\phi", 32, RED).move_to([0, -3.2, 0])
        self.at(123, FadeOut(box), Create(p2), Write(ex), run_time=1.4)
        self.play(Create(p1), run_time=0.6)
        # cue 124: the single most important property
        self.at(124, Indicate(cm, color=YELLOW, scale_factor=1.1), run_time=1.0)
        # cue 125-127: several element families; tetrahedron
        self.at(125, *self.wipe(keep=[header]), run_time=0.5)
        t125 = note("several families of elements satisfy this", 24, YELLOW).move_to([0, 2.2, 0])
        self.play(FadeIn(t125), run_time=0.5)
        rows = [(r"V_0", "Lagrange  (H^1-conforming)", BLUE_C),
                (r"V_1", "Nedelec  (H(curl)-conforming)", TEAL),
                (r"V_2", "Raviart-Thomas  (H(div)-conforming)", GREEN_C),
                (r"V_3", "discontinuous elements", ORANGE)]
        R = VGroup()
        for k, (a, b, c) in enumerate(rows):
            R.add(VGroup(tex(a, 34, c), Text(b, font_size=24, color=FG)).arrange(RIGHT, buff=0.4))
        R.arrange(DOWN, buff=0.3, aligned_edge=LEFT).move_to([-1.6, 0.4, 0])
        tet = Text("on a tetrahedron (Arnold-Falk-Winther):", font_size=20, color=GREY_B).next_to(R, UP, buff=0.3).align_to(R, LEFT)
        self.at(126, FadeIn(tet), run_time=0.5)
        for k in range(4):
            self.frac(126 if k < 3 else 127, [0.1, 0.45, 0.8, 0.2][k], FadeIn(R[k], shift=RIGHT * 0.2), run_time=0.6)
        # cue 128: a similar sequence on a hexahedron
        hx = mini_cube([4.4, 0.6, 0], 1.3, GREEN_C)
        hxl = note("hexahedron: a similar sequence", 20, GREEN_C).next_to(hx, DOWN, buff=0.35)
        self.at(128, FadeIn(hx, scale=0.8), FadeIn(hxl), run_time=0.9)
        # cue 129-130: GEMPIC uses tensor-product B-splines; degree lowered by one in the differentiated direction
        self.at(129, *out(R, tet, t125, hx, hxl), run_time=0.5)
        sp = card("GEMPIC: tensor-product B-splines\nthe derivative lowers the degree by one\nin the differentiated direction", GREEN, 26, 8.4).move_to([0, 1.2, 0])
        self.play(FadeIn(sp, shift=UP * 0.15), run_time=0.9)
        xs_ = np.linspace(0, 4, 400)
        ax, g = tick_axes([0, -1.8, 0], 6.0, 1.9, [0, 4, 1], [0, 1, 1])
        s3 = ax.plot(lambda x: float(bspline(2, x) if x < 3 else 0), x_range=[0, 3, 0.02], color=BLUE_C, stroke_width=4, use_smoothing=False)
        s2 = ax.plot(lambda x: float(bspline(1, x) if x < 2 else 0), x_range=[0, 2, 0.02], color=TEAL, stroke_width=4, use_smoothing=False)
        s3l = tex(r"N_2\ (V_0)", 22, BLUE_C).move_to(ax.c2p(2.5, 0.85))
        s2l = tex(r"N_1\ (V_1)", 22, TEAL).move_to(ax.c2p(0.5, 0.95))
        self.at(130, FadeIn(g), Create(s3), Create(s2), FadeIn(s3l), FadeIn(s2l), run_time=1.6)
        sn = note("you will see this in one dimension in a few minutes", 19, GREY_B).move_to([0, -3.35, 0])
        self.play(FadeIn(sn), run_time=0.5)
        self.finish()


# ==========================================================================
# G8 -- discrete Maxwell by projection   (cues 131-139)
# ==========================================================================
class G8(SyncedScene):
    AUDIO_START, AUDIO_END = START["G8"], END["G8"]

    def construct(self):
        header = hdr("Discrete Maxwell by Projection", size=32)
        self.add(header)
        # cue 131-132: project Faraday's law onto V2
        n131 = note("with this construction we can project Faraday's law onto V_2", 22, YELLOW).move_to([0, 2.3, 0])
        far = tex(r"\pdv{\va B}{t}=-\nabla\times\va E", 44, GREEN_C).move_to([0, 1.3, 0])
        self.at(131, FadeIn(n131), run_time=0.6)
        self.at(132, Write(far), run_time=1.2)
        step1 = tex(r"\Pi^2\pdv{\va B}{t}=-\,\Pi^2\,\nabla\times\va E", 40).move_to([0, 0.2, 0])
        self.play(Write(step1), run_time=1.4)
        # cue 133: commutativity lets us rearrange: B_h = Pi2 B
        step2 = tex(r"\pdv{}{t}\,\underbrace{\Pi^2\va B}_{\va B_h}=-\,\nabla\times\,\Pi^1\va E", 40).move_to([0, -0.9, 0])
        fit_box(step2, 11.0)
        self.at(133, Write(step2), run_time=2.0)
        c133 = note("commutativity:  Π² (∇×) = (∇×) Π¹", 20, YELLOW).next_to(step2, DOWN, buff=0.15)
        self.play(FadeIn(c133), run_time=0.5)
        # cue 134: E_h = Pi1 E; discrete Faraday has exactly the same form
        res = tex(r"\pdv{\va B_h}{t}=-\nabla\times\va E_h", 48, YELLOW).next_to(c133, DOWN, buff=0.5)
        rb = SurroundingRectangle(res, color=YELLOW, buff=0.2)
        self.at(134, Write(res), Create(rb), run_time=1.6)
        # cue 135: no approximation to the curl
        na = chip("no approximation to the curl", GREEN, 24, fill=0.1).move_to([4.2, -2.3, 0])
        self.at(135, FadeIn(na, shift=LEFT * 0.2), run_time=0.7)
        # cue 136-137: same trick for potentials: B_h = curl A_h; identity holds in the discrete complex
        self.at(136, *self.wipe(keep=[header]), run_time=0.5)
        pot = tex(r"\va B_h=\nabla\times\va A_h,\qquad\va A_h\in V_1", 44, TEAL).move_to([0, 1.6, 0])
        self.play(Write(pot), run_time=1.3)
        n137 = note("the identity ∇·∇× = 0 holds on the DISCRETE complex", 22, GREY_B).move_to([0, 0.5, 0])
        self.at(137, FadeIn(n137, shift=UP * 0.1), run_time=0.7)
        d = tex(r"\nabla\cdot\va B_h=\nabla\cdot\nabla\times\va A_h=0", 48, ORANGE).move_to([0, -0.7, 0])
        self.play(Write(d), run_time=1.6)
        # cue 138-139
        db = SurroundingRectangle(d, color=ORANGE, buff=0.2)
        self.at(138, Create(db), run_time=0.8)
        st = chip("satisfied exactly, in the strong sense:\nat every point, at every time", GREEN, 26, fill=0.1).move_to([0, -2.4, 0])
        self.at(139, FadeIn(st, shift=UP * 0.15), run_time=0.9)
        self.snap("divB")
        self.finish()


# ==========================================================================
# G8_1 -- twisted forms, dual complex, weak forms   (cues 140-150)
# ==========================================================================
class G8_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["G8_1"], END["G8_1"]

    def construct(self):
        header = hdr("Weak Forms for Ampere's Law and Gauss's Law", size=30, kind="subsubsection")
        self.add(header)
        # cue 140-142: sources are twisted forms; rho twisted 3-form, J twisted 2-form
        n140 = note("Ampere's and Gauss's laws involve the sources  J  and  ρ", 22, YELLOW).move_to([0, 2.3, 0])
        self.at(140, FadeIn(n140), run_time=0.6)
        tw = VGroup(card("ρ :  twisted 3-form", ORANGE, 24, 4.4), card("J :  twisted 2-form", GREEN_C, 24, 4.4)).arrange(RIGHT, buff=0.7).move_to([0, 1.2, 0])
        tnote = note("geometrically, these are twisted forms", 20, GREY_B).next_to(tw, UP, buff=0.12)
        self.at(141, FadeIn(tnote), run_time=0.5)
        self.at(142, FadeIn(tw, shift=UP * 0.15), run_time=0.9)
        # cue 143-146: they live on the dual complex; adjoints in L2; dual spaces identified
        xs = [-4.8, -1.6, 1.6, 4.8]
        pri = chain_nodes([r"V_0", r"V_1", r"V_2", r"V_3"], xs, -0.4, [BLUE_C, TEAL, GREEN_C, ORANGE], 40)
        pa = VGroup(*[lab_arrow([xs[k] + 0.5, -0.4, 0], [xs[k + 1] - 0.5, -0.4, 0], o, c, 20)
                      for k, (o, c) in enumerate(zip([r"\nabla", r"\nabla\times", r"\nabla\cdot"], [BLUE_C, TEAL, GREEN_C]))])
        dua = chain_nodes([r"V_0^*", r"V_1^*", r"V_2^*", r"V_3^*"], xs, -1.9, [BLUE_C, TEAL, GREEN_C, ORANGE], 40)
        da = VGroup(*[lab_arrow([xs[k + 1] - 0.5, -1.9, 0], [xs[k] + 0.5, -1.9, 0], o, c, 20, side=DOWN)
                      for k, (o, c) in enumerate(zip([r"-\nabla\cdot", r"\nabla\times", r"-\nabla"], [BLUE_C, TEAL, GREEN_C]))])
        self.at(143, FadeIn(pri), FadeIn(pa), run_time=0.9)
        self.at(144, FadeIn(dua), FadeIn(da), run_time=1.0)
        adj = note("no need to build the dual complex: the dual of an operator in L² is its adjoint", 20, GREEN)
        fit_box(adj, 11.4).move_to([0, -3.1, 0])
        self.frac(144, 0.45, FadeIn(adj), run_time=0.6)
        # cue 146: weak forms use the dual complex implicitly
        self.at(146, *out(tw, tnote, n140, pri, pa, dua, da, adj), run_time=0.5)
        wk = note("work with weak forms: they use the dual complex implicitly", 22, YELLOW).move_to([0, 2.3, 0])
        self.play(FadeIn(wk), run_time=0.5)
        # cue 147-148: weak Ampere: multiply by test function, integrate, move curl by Green's identity
        a1 = tex(r"\Big(\pdv{\va E}{t},\va F\Big)-\big(\nabla\times\va B,\va F\big)=-(\va J,\va F)", 34).move_to([0, 1.3, 0])
        a2 = tex(r"\Big(\pdv{\va E}{t},\va F\Big)-\big(\va B,\nabla\times\va F\big)=-(\va J,\va F)", 34, TEAL).move_to([0, 0.2, 0])
        for a_ in (a1, a2):
            fit_box(a_, 10.6)
        self.at(147, Write(a1), run_time=1.8)
        self.play(TransformFromCopy(a1, a2), run_time=1.4)
        # cue 148: periodic: no boundary terms
        pn = note("periodic boundaries: no boundary terms from Green's identity", 19, GREY_B).next_to(a2, DOWN, buff=0.15)
        self.at(148, FadeIn(pn), run_time=0.5)
        # cue 149: Gauss: multiply by test function, integrate by parts
        g1 = tex(r"(\nabla\cdot\va E,\psi)=(\rho,\psi)\ \Longrightarrow\ (\va E,\nabla\psi)=-(\rho,\psi)", 34, ORANGE).move_to([0, -1.5, 0])
        fit_box(g1, 10.6)
        self.at(149, Write(g1), run_time=2.0)
        # cue 150: discrete versions: test functions in V1 for Ampere, V0 for Gauss
        dsc = VGroup(chip("Ampere:  test functions  F ∈ V_1", TEAL, 22, fill=0.08),
                     chip("Gauss:  test functions  ψ ∈ V_0", BLUE_C, 22, fill=0.08)).arrange(RIGHT, buff=0.6).move_to([0, -2.9, 0])
        fit_box(dsc, 11.6)
        self.at(150, FadeIn(dsc, shift=UP * 0.15), run_time=0.9)
        self.snap("weak")
        self.finish()


# ==========================================================================
# G9 -- bases, dual bases, degrees of freedom   (cues 151-167)
# ==========================================================================
class G9(SyncedScene):
    AUDIO_START, AUDIO_END = START["G9"], END["G9"]

    def construct(self):
        header = hdr("Bases, Degrees of Freedom, and the Matrices G, C, D", size=28, kind="subsubsection")
        self.add(header)
        # cue 151-154: to get linear algebra we need a basis; scalar bases for V0 and V3
        n151 = note("to turn all of this into linear algebra, we need a basis", 24, YELLOW).move_to([0, 2.3, 0])
        self.at(151, FadeIn(n151), run_time=0.6)
        b0 = tex(r"\{\Lambda^0_i\}_{i=1}^{N_0}\ \text{for }V_0", 34, BLUE_C).move_to([-3.4, 1.2, 0])
        b3 = tex(r"\{\Lambda^3_i\}_{i=1}^{N_3}\ \text{for }V_3", 34, ORANGE).move_to([3.4, 1.2, 0])
        self.at(152, Write(b0), run_time=1.2)
        self.at(153, Write(b3), run_time=1.2)
        sc = note("these are scalar functions", 20, GREY_B).move_to([0, 0.3, 0])
        self.at(154, FadeIn(sc), run_time=0.5)
        # cue 155-157: vector-valued bases for V1, V2; one nonzero component each (didactic)
        b1 = tex(r"\{\va\Lambda^1_i\}\ \text{for }V_1", 34, TEAL).move_to([-3.4, -0.7, 0])
        b2 = tex(r"\{\va\Lambda^2_i\}\ \text{for }V_2", 34, GREEN_C).move_to([3.4, -0.7, 0])
        self.at(155, Write(b1), Write(b2), run_time=1.4)
        one = tex(r"\va\Lambda_i^{k}=\Lambda_i^{k}\,\va e_\nu\quad\text{(only one nonzero component)}", 30, GREY_A).move_to([0, -1.6, 0])
        fit_box(one, 10.5)
        self.at(156, FadeIn(one, shift=UP * 0.1), run_time=0.8)
        gen = note("not necessary: generalising to arbitrary bases is straightforward", 18, GREY_B).move_to([0, -2.25, 0])
        self.at(157, FadeIn(gen), run_time=0.5)
        # cue 158-161: one list with a single index: i = 1..3N_k for k=1,2;  i = 1..N_k for k=0,3
        idx = tex(r"i=1,\dots,3N_k\ \ (k=1,2),\qquad i=1,\dots,N_k\ \ (k=0,3)", 32, YELLOW).move_to([0, -3.1, 0])
        fit_box(idx, 11.0)
        self.at(158, Write(idx), run_time=2.2)
        # cue 162-164: dual basis = degrees of freedom: linear functionals extract the coefficients
        self.at(162, *self.wipe(keep=[header]), run_time=0.5)
        dual = tex(r"\ell^k_i(\Lambda^k_j)=\delta_{ij}", 52, YELLOW).move_to([0, 1.7, 0])
        self.play(Write(dual), run_time=1.2)
        dn = note("dual basis  =  the degrees of freedom of finite element practitioners", 22, GREY_B).move_to([0, 0.8, 0])
        self.play(FadeIn(dn), run_time=0.6)
        ex = tex(r"\omega_h=\sum_i\ell^k_i(\omega_h)\,\Lambda^k_i", 38, TEAL).move_to([0, -0.2, 0])
        self.at(164, Write(ex), run_time=1.6)
        # picture: coefficients extract bump amplitudes
        ax, g = tick_axes([0, -2.2, 0], 8.0, 1.8, [0, 8, 1], [-0.3, 1.2, 1])
        coef = [0.3, 0.8, 0.5, 1.0, 0.4]
        curves = VGroup(*[ax.plot((lambda x, k=k: float(coef[k] * bspline(2, x - k) * 1.5)), x_range=[k, k + 3, 0.02], color=TEAL, stroke_width=2, use_smoothing=False)
                          for k in range(5)])
        tot = ax.plot(lambda x: float(sum(coef[k] * bspline(2, x - k) * 1.5 for k in range(5))), x_range=[0, 8, 0.02], color=YELLOW, stroke_width=5, use_smoothing=False)
        dots = VGroup(*[Dot(ax.c2p(k + 1.5, coef[k] * 1.5 * 0.75), radius=0.07, color=RED) for k in range(5)])
        self.play(FadeIn(g), Create(curves), run_time=1.0)
        self.play(Create(tot), FadeIn(dots), run_time=1.0)
        # cue 165-167: E_h in V1 and B_h in V2 expanded; coefficient vectors; unknowns e(t), b(t)
        self.at(165, *out(dual, dn, ex, g, curves, tot, dots), run_time=0.5)
        Eh = tex(r"\va E_h(t,\va x)=\sum_{i=1}^{3N_1}e_i(t)\,\va\Lambda^1_i(\va x)", 40, RED_C).move_to([0, 1.75, 0])
        Bh = tex(r"\va B_h(t,\va x)=\sum_{i=1}^{3N_2}b_i(t)\,\va\Lambda^2_i(\va x)", 40, GREEN_C).move_to([0, 0.2, 0])
        self.play(Write(Eh), Write(Bh), run_time=2.0)
        vec = tex(r"\mathsf e\in\mathbb R^{3N_1},\qquad\mathsf b\in\mathbb R^{3N_2}", 38, GREY_A).move_to([0, -1.2, 0])
        self.at(166, Write(vec), run_time=1.4)
        unk = chip("from now on, the time-dependent unknowns of the field problem are  e(t)  and  b(t)", YELLOW, 22, fill=0.08)
        fit_box(unk, 11.4).move_to([0, -2.3, 0])
        self.frac(166, 0.7, FadeIn(unk, shift=UP * 0.15), run_time=0.8)
        self.snap("dofs")
        self.finish()


# ==========================================================================
# G9_1 -- the matrices G, C, D and the complex   (cues 168-178)
# ==========================================================================
class G9_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["G9_1"], END["G9_1"]

    def construct(self):
        header = hdr("Bases, Degrees of Freedom, and the Matrices G, C, D", size=28, kind="subsubsection")
        self.add(header)
        # cue 168-170: curl of a V1 basis function lies in V2: expand it -> the discrete curl matrix
        n168 = note("because of the complex property, derivatives of basis functions stay inside the next space", 20, GREY_B)
        fit_box(n168, 11.4).move_to([0, 2.35, 0])
        self.at(168, FadeIn(n168), run_time=0.6)
        cj = tex(r"\nabla\times\va\Lambda^1_j=\sum_i\mathbb C_{ij}\,\va\Lambda^2_i", 44, TEAL).move_to([0, 1.25, 0])
        self.at(169, Write(cj), run_time=1.8)
        cb = chip("the discrete curl matrix  C", TEAL, 24, fill=0.1).move_to([0, 0.25, 0])
        self.at(170, FadeIn(cb, shift=UP * 0.1), run_time=0.6)
        # cue 171: coefficients of curl E_h are C e ; same for gradient and divergence
        ce = tex(r"\va E_h\leftrightarrow\mathsf e\ \ \Longrightarrow\ \ \nabla\times\va E_h\leftrightarrow\mathbb C\,\mathsf e", 38).move_to([0, -0.8, 0])
        fit_box(ce, 11.0)
        self.at(171, Write(ce), run_time=1.8)
        gd = tex(r"\mathbb G:\ V_0\to V_1,\qquad\mathbb C:\ V_1\to V_2,\qquad\mathbb D:\ V_2\to V_3", 34, YELLOW).move_to([0, -1.8, 0])
        fit_box(gd, 11.0)
        self.frac(171, 0.55, Write(gd), run_time=1.6)
        # cue 172-174: not approximations: they ARE the derivative operators; sparse difference stencils
        self.at(172, *out(cj, cb, ce), gd.animate.move_to([0, 1.5, 0]), run_time=0.7)
        ex = chip("not approximations of the derivative operators:\nthey are the derivative operators, represented exactly on the finite element space", GREEN, 22, fill=0.08)
        fit_box(ex, 11.4).move_to([0, 0.2, 0])
        self.play(FadeIn(ex, shift=UP * 0.1), run_time=0.8)
        # stencil picture for 174
        sp = VGroup(*[VGroup(*[Square(side_length=0.42, stroke_width=1.5, color=GREY_D).move_to([x * 0.42, -y * 0.42, 0])
                               for x in range(9)]) for y in range(5)])
        for y in range(5):
            for dx, val in ((y, "-1"), (y + 1, "+1")):
                t_ = Text(val, font_size=16, color=GREEN if val == "+1" else RED).move_to(sp[y][dx])
                sp[y][dx].set_fill(GREY_E, 0.6)
                sp.add(t_)
        sp.move_to([-3.0, -2.2, 0]).scale(0.8)
        spl = note("sparse:  every entry 0 or ±1,  a difference stencil", 20, GREY_B).move_to([3.4, -2.2, 0])
        fit_box(spl, 5.2)
        self.at(174, FadeIn(sp), FadeIn(spl), run_time=0.9)
        # cue 175: potentials in coefficients: e = G phi,  b = C a
        self.at(175, *out(ex, sp, spl, gd), run_time=0.5)
        pt = tex(r"\nabla\phi_h\leftrightarrow\mathbb G\,\boldsymbol\varphi,\qquad\nabla\times\va A_h\leftrightarrow\mathbb C\,\mathsf a", 40, BLUE_C).move_to([0, 1.7, 0])
        fit_box(pt, 11.0)
        self.play(Write(pt), run_time=1.6)
        # cue 176: complex property as statements about matrices: primal sequence
        ch = chain_nodes([r"\mathbb R^{N_0}", r"\mathbb R^{3N_1}", r"\mathbb R^{3N_2}", r"\mathbb R^{N_3}"], [-4.8, -1.6, 1.6, 4.8], 0.3, [BLUE_C, TEAL, GREEN_C, ORANGE], 38)
        ca = VGroup(*[lab_arrow([x + 0.95, 0.3, 0], [x + 3.2 - 0.95, 0.3, 0], o, c, 26)
                      for x, o, c in zip([-4.8, -1.6, 1.6], [r"\mathbb G", r"\mathbb C", r"\mathbb D"], [BLUE_C, TEAL, GREEN_C])])
        pr = tex(r"\mathbb C\,\mathbb G=0,\qquad\mathbb D\,\mathbb C=0", 42, YELLOW).move_to([0, -0.9, 0])
        self.at(176, FadeIn(ch), FadeIn(ca), run_time=0.9)
        self.play(Write(pr), run_time=1.2)
        # cue 177: dual (transposed) sequences
        du = tex(r"\mathbb G^{\top}\mathbb C^{\top}=0,\qquad\mathbb C^{\top}\mathbb D^{\top}=0", 42, GREEN).move_to([0, -2.0, 0])
        self.at(177, Write(du), run_time=1.6)
        # cue 178: these dual matrices keep Gauss and div B from drifting
        nt = chip("the dual matrices are what keep Gauss's law and ∇·B = 0 from drifting", RED, 22, fill=0.08)
        fit_box(nt, 11.4).move_to([0, -3.1, 0])
        self.at(178, FadeIn(nt, shift=UP * 0.15), run_time=0.8)
        self.snap("matrices")
        self.finish()


# ==========================================================================
# G9_2 -- mass matrices, matrix Maxwell, discrete continuity   (cues 179-191)
# ==========================================================================
class G9_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["G9_2"], END["G9_2"]

    def construct(self):
        header = hdr("The Matrix Form of Maxwell's Equations", size=32)
        self.add(header)
        # cue 179-181: mass matrices = L2 inner products of basis functions = discrete Hodge stars
        m1 = tex(r"(\mathbb M_1)_{ij}=\big(\va\Lambda^1_i,\va\Lambda^1_j\big)_{L^2}", 40, TEAL).move_to([0, 1.9, 0])
        self.at(179, Write(m1), run_time=1.6)
        m2 = tex(r"(\mathbb M_2)_{ij}=\big(\va\Lambda^2_i,\va\Lambda^2_j\big),\quad\text{and similarly }\mathbb M_0,\ \mathbb M_3", 34, GREEN_C).move_to([0, 0.95, 0])
        fit_box(m2, 11.0)
        self.at(180, Write(m2), run_time=1.4)
        hd = chip("discrete Hodge stars: they link a primal quantity to its corresponding dual one", YELLOW, 21, fill=0.08)
        fit_box(hd, 11.4).move_to([0, 0.0, 0])
        self.at(181, FadeIn(hd, shift=UP * 0.1), run_time=0.7)
        # cue 182-183: source moments = what a particle can deposit
        mo = tex(r"\rho_i=(\rho,\Lambda^0_i),\qquad\mathsf j_i=(\va J,\va\Lambda^1_i)", 40, ORANGE).move_to([0, -1.3, 0])
        self.at(182, Write(mo), run_time=1.6)
        dp = note("exactly the quantities that a particle can deposit", 21, ORANGE).move_to([0, -2.1, 0])
        self.at(183, FadeIn(dp, shift=UP * 0.1), run_time=0.7)
        # cue 184-185: test = basis -> closed system for coefficients; the minus sign is integration by parts
        self.at(184, *self.wipe(keep=[header]), run_time=0.5)
        eq1 = tex(r"\mathbb M_1\,\dot{\mathsf e}=\mathbb C^{\top}\mathbb M_2\,\mathsf b-\mathsf j", 44, C_CURL)
        eq2 = tex(r"\dot{\mathsf b}=-\,\mathbb C\,\mathsf e", 44, C_CURL)
        eq3 = tex(r"\mathbb G^{\top}\mathbb M_1\,\mathsf e=-\,\boldsymbol\rho", 44, ORANGE)
        E = VGroup(eq1, eq2, eq3).arrange(DOWN, buff=0.5, aligned_edge=LEFT).move_to([0, 0.7, 0])
        lbl = VGroup(note("Ampere", 22, C_CURL), note("Faraday", 22, C_CURL), note("Gauss", 22, ORANGE))
        for l_, e_ in zip(lbl, E):
            l_.next_to(e_, RIGHT, buff=0.5).set_x(4.4)
        self.play(LaggedStart(*[Write(e_) for e_ in E], lag_ratio=0.5), run_time=3.5)
        self.play(FadeIn(lbl), run_time=0.5)
        sg = note("the minus sign in Gauss's law is just the integration by parts", 20, GREY_B).move_to([0, -1.5, 0])
        self.at(185, FadeIn(sg), run_time=0.5)
        # cue 186-190: continuity comes out automatically
        self.at(186, *out(sg, lbl), run_time=0.4)
        n186 = note("discrete continuity comes out automatically, as in the continuous case", 22, YELLOW).move_to([0, -1.4, 0])
        self.play(FadeIn(n186), run_time=0.5)
        s1 = tex(r"\mathbb G^{\top}\ \times\ \text{Ampere}:\quad\mathbb G^{\top}\mathbb M_1\dot{\mathsf e}=\underbrace{\mathbb G^{\top}\mathbb C^{\top}}_{(\mathbb C\mathbb G)^{\top}=0}\mathbb M_2\mathsf b-\mathbb G^{\top}\mathsf j", 32)
        fit_box(s1, 11.4).move_to([0, -2.4, 0])
        self.at(187, Write(s1), run_time=2.4)
        s2 = tex(r"\Longrightarrow\ \ \dot{\boldsymbol\rho}=\mathbb G^{\top}\mathsf j", 44, YELLOW).move_to([0, -3.15, 0])
        self.at(188, Write(s2), run_time=1.4)
        # cue 189-191: weak form of rho_t + div J = 0; satisfied if the particle deposit provides sources that satisfy it
        self.at(189, *out(E, n186, s1), s2.animate.move_to([0, 1.8, 0]), run_time=0.8)
        wk = tex(r"(\dot\rho,\psi)=-(\nabla\cdot\va J,\psi)=(\va J,\nabla\psi)\ \Longleftrightarrow\ \dot{\boldsymbol\rho}=\mathbb G^{\top}\mathsf j", 36, GREY_A).move_to([0, 0.6, 0])
        fit_box(wk, 11.4)
        self.play(Write(wk), run_time=2.0)
        wl = note("this is the weak form of  ∂ρ/∂t + ∇·J = 0", 22, YELLOW).move_to([0, -0.4, 0])
        self.play(FadeIn(wl), run_time=0.5)
        ok = chip("the Maxwell solver is automatically consistent with discrete continuity ...", GREEN, 22, fill=0.1).move_to([0, -1.6, 0])
        fit_box(ok, 11.4)
        self.at(190, FadeIn(ok, shift=UP * 0.1), run_time=0.8)
        q = chip("... if the particle deposit provides sources that satisfy it.  Can particles do this?", ORANGE, 22, fill=0.1).move_to([0, -2.6, 0])
        fit_box(q, 11.4)
        self.at(191, FadeIn(q, shift=UP * 0.1), run_time=0.8)
        self.snap("matrixMaxwell")
        self.finish()


# ==========================================================================
# G10 -- from f to markers, fields to coefficients   (cues 192-199)
# ==========================================================================
class G10(SyncedScene):
    AUDIO_START, AUDIO_END = START["G10"], END["G10"]

    def construct(self):
        header = hdr("Discretizing the Hamiltonian Structure", size=32)
        self.add(header)
        # cue 192-193: with a discrete field space, discretize the bracket itself; two things change
        n192 = note("the remaining step: discretize the bracket itself (written in the Eulerian description via f_s)", 20, GREY_B)
        fit_box(n192, 11.4).move_to([0, 2.35, 0])
        self.at(192, FadeIn(n192), run_time=0.6)
        ch = VGroup(chip("1   f_s  ->  finite number of particles (markers)", BLUE_C, 22, fill=0.08),
                    chip("2   E, B  ->  finite elements in  V_1,  V_2", GREEN_C, 22, fill=0.08)).arrange(DOWN, buff=0.4, aligned_edge=LEFT).move_to([-2.4, 1.1, 0])
        self.at(193, FadeIn(ch[0], shift=RIGHT * 0.2), run_time=0.6)
        # cue 194: markers drawn from phase space; picture
        ax, g = tick_axes([-3.6, -1.5, 0], 4.6, 2.6, [-3, 3, 1], [-3, 3, 1], r"x", r"v", 22)
        blob = VGroup(*[Ellipse(width=0.9 * k * 1.1, height=0.55 * k * 1.1, color=BLUE_C, stroke_width=2, stroke_opacity=0.9 - 0.15 * k)
                        for k in range(1, 5)]).move_to(ax.c2p(0, 0))
        rng = np.random.default_rng(3)
        pts = rng.normal(size=(70, 2)) * [0.7, 0.55]
        mk = VGroup(*[Dot(ax.c2p(*p), radius=0.045, color=YELLOW) for p in pts])
        ar = Arrow([-1.0, -1.5, 0], [0.4, -1.5, 0], buff=0.0, color=GREY_B)
        axr, gr = tick_axes([3.3, -1.5, 0], 4.6, 2.6, [-3, 3, 1], [-3, 3, 1], r"x", r"v", 22)
        mk2 = VGroup(*[Dot(axr.c2p(*p), radius=0.05, color=YELLOW) for p in pts])
        fl = tex(r"f_s(\va x,\va v)", 30, BLUE_C).next_to(blob, UP, buff=0.0).shift(UP * 0.0)
        self.at(194, FadeIn(g), FadeIn(blob), FadeIn(fl), run_time=0.8)
        self.play(GrowArrow(ar), FadeIn(gr), run_time=0.6)
        self.play(LaggedStart(*[FadeIn(d, scale=0.3) for d in mk2], lag_ratio=0.02), run_time=1.4)
        fh = tex(r"f_h=\sum_a w_a\,\delta(\va x-\va x_a)\,\delta(\va v-\va v_a)", 30, YELLOW).next_to(gr, UP, buff=0.12)
        fit_box(fh, 6.0)
        self.play(FadeIn(fh), run_time=0.5)
        # cue 195: random initial phase-space positions -> Monte Carlo discretization of the first three integrals
        mc = note("drawn randomly: a Monte Carlo discretization of the first three integrals", 19, ORANGE)
        fit_box(mc, 11.4).move_to([0, -3.35, 0])
        self.at(195, FadeIn(mc), run_time=0.6)
        # cue 196: fields restricted to finite element spaces
        self.at(196, FadeIn(ch[1], shift=RIGHT * 0.2), run_time=0.6)
        # cue 197: finite-dimensional bracket on the degrees of freedom
        self.at(197, *out(g, blob, fl, ar, gr, mk2, fh, mc, n192), ch.animate.move_to([0, 1.5, 0]), run_time=0.8)
        res = tex(r"\{F,G\}\ \longrightarrow\ \text{a finite-dimensional bracket on the degrees of freedom}", 34, YELLOW).move_to([0, 0.1, 0])
        fit_box(res, 11.4)
        self.play(Write(res), run_time=1.6)
        # cue 198-199: collect x, v over all species; N_p particles each with m_a, q_a
        xv = tex(r"\mathsf x=(\va x_1,\dots,\va x_{N_p}),\qquad\mathsf v=(\va v_1,\dots,\va v_{N_p})", 34, BLUE_C).move_to([0, -0.8, 0])
        fit_box(xv, 11.0)
        self.at(198, Write(xv), run_time=1.8)
        mq = tex(r"\text{particle }a:\quad\text{mass }m_a,\ \ \text{signed charge }q_a,\ \ \text{weight }w_a", 32, GREY_A).move_to([0, -1.9, 0])
        fit_box(mq, 11.0)
        self.at(199, Write(mq), run_time=1.6)
        ns = note("N_p counts the particles of ALL species", 20, GREY_B).move_to([0, -2.7, 0])
        self.play(FadeIn(ns), run_time=0.5)
        self.snap("markers")
        self.finish()


# ==========================================================================
# G10_1 -- functional derivatives with respect to the fields   (cues 200-210)
# ==========================================================================
class G10_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["G10_1"], END["G10_1"]

    def construct(self):
        header = hdr("Functional Derivatives with Respect to the Fields", size=30, kind="subsubsection")
        self.add(header)
        # cue 200-201: restricted to V1, F(E_h) becomes an ordinary function F(e); first variation
        f1 = tex(r"F[\va E_h]\ \longrightarrow\ F(\mathsf e),\qquad\delta F=\Big(\fd{F}{\va E},\bar{\va E}_h\Big)=\pdv{F}{\mathsf e}\cdot\bar{\mathsf e}", 36).move_to([0, 2.0, 0])
        fit_box(f1, 11.4)
        self.at(200, Write(f1), run_time=2.4)
        # cue 202: expand the functional derivative; test with unit vectors
        ex = tex(r"\fd{F}{\va E}=\sum_j a_j\,\va\Lambda^1_j,\qquad\text{test with }\bar{\mathsf e}=\text{i-th unit vector}\ \Rightarrow\ \big(\fd{F}{\va E},\va\Lambda^1_i\big)=\pdv{F}{e_i}", 30, TEAL).move_to([0, 0.8, 0])
        fit_box(ex, 11.4)
        self.at(202, Write(ex), run_time=2.4)
        # cue 203-205: dual basis in terms of the original basis -> inverse mass matrix
        mm = tex(r"\mathbb M_1\,\mathsf a=\pdv{F}{\mathsf e}\ \ \Longrightarrow\ \ \mathsf a=\mathbb M_1^{-1}\pdv{F}{\mathsf e}", 40, YELLOW).move_to([0, -0.5, 0])
        fit_box(mm, 11.0)
        self.at(203, Write(mm), run_time=2.0)
        why = note("the inverse mass matrix appears: a gradient on coefficient space is not the L² gradient", 20, GREY_B)
        fit_box(why, 11.4).move_to([0, -1.4, 0])
        self.at(205, FadeIn(why, shift=UP * 0.1), run_time=0.7)
        # cue 206: same factor as converting Euclidean to Riemannian gradients
        rg = chip("same factor as converting a Euclidean gradient to a Riemannian one", ORANGE, 21, fill=0.08)
        fit_box(rg, 11.0).move_to([0, -2.3, 0])
        self.at(206, FadeIn(rg, shift=UP * 0.1), run_time=0.7)
        # cue 207: B: the curl matrix couples the fields in the bracket
        self.at(207, *out(f1, ex, why, rg, mm), run_time=0.4)
        fb = tex(r"\fd{F}{\va B}=\sum_j c_j\,\va\Lambda^2_j,\qquad\mathsf c=\mathbb M_2^{-1}\pdv{F}{\mathsf b}", 38, GREEN_C).move_to([0, 1.85, 0])
        self.play(Write(fb), run_time=0.9)
        t1 = tex(r"\int\fd{F}{\va E}\cdot\nabla\times\fd{G}{\va B}\,\dd^3x=\int\Big(\nabla\times\fd{F}{\va E}\Big)\cdot\fd{G}{\va B}\,\dd^3x", 32).move_to([0, 0.75, 0])
        fit_box(t1, 11.4)
        self.play(Write(t1), run_time=1.3)
        t2 = tex(r"=(\mathbb C\,\mathsf a_F)^{\top}\,\mathbb M_2\,\mathsf c_G=\pdv{F}{\mathsf e}^{\!\top}\mathbb M_1^{-1}\mathbb C^{\top}\,\mathbb M_2\,\mathbb M_2^{-1}\pdv{G}{\mathsf b}", 32).move_to([0, -0.3, 0])
        fit_box(t2, 11.4)
        self.frac(207, 0.55, Write(t2), run_time=2.0)
        # cue 208-209: M2 cancels against its inverse
        t3 = tex(r"=\ \pdv{F}{\mathsf e}^{\!\top}\mathbb M_1^{-1}\mathbb C^{\top}\pdv{G}{\mathsf b}", 38, YELLOW).move_to([-1.2, -1.5, 0])
        self.at(208, Write(t3), run_time=1.8)
        c208 = note("M₂ cancels against its inverse", 21, ORANGE).next_to(t3, RIGHT, buff=0.5)
        self.play(FadeIn(c208), run_time=0.5)
        # cue 210: the other field terms in the exact same way
        full = tex(r"\{F,G\}_{\text{fields}}=\pdv{F}{\mathsf e}^{\!\top}\mathbb M_1^{-1}\mathbb C^{\top}\pdv{G}{\mathsf b}-\pdv{G}{\mathsf e}^{\!\top}\mathbb M_1^{-1}\mathbb C^{\top}\pdv{F}{\mathsf b}", 32, C_CURL).move_to([0, -2.75, 0])
        fit_box(full, 11.4)
        self.at(210, Write(full), run_time=2.0)
        self.snap("fieldderiv")
        self.finish()


# ==========================================================================
# G10_2 -- functional derivatives with respect to the particles   (cues 211-219)
# ==========================================================================
class G10_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["G10_2"], END["G10_2"]

    def construct(self):
        header = hdr("Functional Derivatives with Respect to the Particles", size=28, kind="subsubsection")
        self.add(header)
        # cue 211-212: f = sum of deltas; inserting into a functional gives a function of trajectories
        fh = tex(r"f_h=\sum_a w_a\,\delta(\va x-\va x_a)\,\delta(\va v-\va v_a)\quad\Longrightarrow\quad F[f_h]=F(\mathsf x,\mathsf v)", 34, YELLOW).move_to([0, 2.1, 0])
        fit_box(fh, 11.4)
        self.at(211, Write(fh), run_time=2.6)
        # cue 213: vary both sides; left-hand side
        lhs = tex(r"\text{left:}\quad\delta F=\sum_a\Big(\pdv{F}{\va x_a}\cdot\delta\va x_a+\pdv{F}{\va v_a}\cdot\delta\va v_a\Big)", 32, BLUE_C).move_to([0, 0.9, 0])
        fit_box(lhs, 11.4)
        self.at(213, Write(lhs), run_time=2.2)
        # cue 214: right-hand side by parts
        rhs = tex(r"\text{right:}\quad\delta F=\int\fd{F}{f}\,\delta f_h=\sum_a w_a\Big(\nabla_{\va x}\fd{F}{f}\cdot\delta\va x_a+\nabla_{\va v}\fd{F}{f}\cdot\delta\va v_a\Big)\Big|_{(\va x_a,\va v_a)}", 30, GREEN_C).move_to([0, -0.3, 0])
        fit_box(rhs, 11.6)
        self.at(214, Write(rhs), run_time=2.6)
        # cue 215: equate: particle derivatives are phase-space gradients of the functional derivative, times the weight
        eq = tex(r"\pdv{F}{\va x_a}=w_a\,\nabla_{\va x}\fd{F}{f}\Big|_a,\qquad\pdv{F}{\va v_a}=w_a\,\nabla_{\va v}\fd{F}{f}\Big|_a", 38, YELLOW).move_to([0, -1.6, 0])
        fit_box(eq, 11.4)
        self.at(215, Write(eq), run_time=2.0)
        nt = note("phase-space gradients of the functional derivative, evaluated at the marker and multiplied by the weight", 19, GREY_B)
        fit_box(nt, 11.4).move_to([0, -2.4, 0])
        self.play(FadeIn(nt), run_time=0.5)
        # cue 216-217: kinetic part: delta functions collapse the integral to a sum over markers
        kin = tex(r"\sum_s\int f_s\Big[\fd{F}{f_s},\fd{G}{f_s}\Big]\dd^3x\,\dd^3v\ \longrightarrow\ \sum_a w_a\,\frac1{m_a}\Big(\nabla_{\va x}\fd{F}{f}\cdot\nabla_{\va v}\fd{G}{f}-\nabla_{\va v}\fd{F}{f}\cdot\nabla_{\va x}\fd{G}{f}\Big)\Big|_a", 30, C_STREAM).move_to([0, 1.5, 0])
        fit_box(kin, 11.6)
        self.at(216, *self.wipe(keep=[header]), Write(kin), run_time=3.0)
        sub = tex(r"=\sum_a\frac1{m_aw_a}\Big(\pdv{F}{\va x_a}\cdot\pdv{G}{\va v_a}-\pdv{F}{\va v_a}\cdot\pdv{G}{\va x_a}\Big)", 38, C_STREAM).move_to([0, -0.2, 0])
        fit_box(sub, 11.0)
        self.at(217, Write(sub), run_time=2.4)
        # cue 218-219: insert all derivatives -> semi-discrete bracket; exercise: match each line
        lines = VGroup(
            note("streaming  ->  particle part", 20, C_STREAM),
            note("electric force  ->  particle-field coupling through the interpolation of E_h at x_a", 20, C_EFORCE),
            note("magnetic force  ->  B_h evaluated at the particles", 20, C_BFORCE),
            note("field curl terms  ->  C and the mass matrices", 20, C_CURL))
        lines.arrange(DOWN, buff=0.18, aligned_edge=LEFT).move_to([0, -2.0, 0])
        fit_box(lines, 11.4)
        self.at(218, FadeIn(lines, shift=UP * 0.15), run_time=1.0)
        ex = chip("good exercise: match each line to the corresponding line of the continuous bracket", YELLOW, 20, fill=0.08)
        fit_box(ex, 11.4).move_to([0, -3.35, 0])
        self.at(219, FadeIn(ex, shift=UP * 0.1), run_time=0.7)
        self.snap("particlederiv")
        self.finish()


# ==========================================================================
# G10_3 -- matrices and the Poisson matrix J(u)   (cues 220-236)
# ==========================================================================
class G10_3(SyncedScene):
    AUDIO_START, AUDIO_END = START["G10_3"], END["G10_3"]

    def construct(self):
        header = hdr("The Discrete Poisson Bracket", size=32)
        self.add(header)
        # cue 220-223: compact notation: mass and charge matrices
        n220 = note("to write the bracket compactly we introduce some matrices", 22, YELLOW).move_to([0, 2.3, 0])
        self.at(220, FadeIn(n220), run_time=0.6)
        mp = tex(r"\mathbb M_p=\mathrm{diag}(m_aw_a),\qquad\mathbb M_q=\mathrm{diag}(q_aw_a)", 38, BLUE_C).move_to([0, 1.4, 0])
        self.at(221, Write(mp), run_time=1.6)
        sz = note("3N_p × 3N_p, each entry repeated three times (one per component);  N_p × N_p versions with the same entries, one per particle", 18, GREY_B)
        fit_box(sz, 11.4).next_to(mp, DOWN, buff=0.2)
        self.at(223, FadeIn(sz), run_time=0.6)
        # cue 224: Lambda^0(x): N_p x N_0 matrix
        l0 = tex(r"\Lambda^0(\mathsf x)_{ai}=\Lambda^0_i(\va x_a)\qquad(N_p\times N_0)", 36, BLUE_C).move_to([0, -0.5, 0])
        fit_box(l0, 11.0)
        self.at(224, Write(l0), run_time=1.6)
        # cue 225-228: Lambda^1(x): 3N_p x 3N_1; row (a,nu), column i
        l1 = tex(r"\Lambda^1(\mathsf x)_{(a,\nu),\,i}=\big[\va\Lambda^1_i(\va x_a)\big]_\nu\qquad(3N_p\times3N_1)", 36, TEAL).move_to([0, -1.5, 0])
        fit_box(l1, 11.4)
        self.at(225, Write(l1), run_time=2.4)
        self.at(227, Indicate(l1, color=TEAL, scale_factor=1.02), run_time=0.8)
        # cue 228-230: interpolation operator, and its transpose is the deposit
        ip = chip("Λ¹(x) e  =  E_h evaluated at every particle   (grid -> particles: interpolation)", GREEN, 21, fill=0.08)
        fit_box(ip, 11.4).move_to([0, -2.5, 0])
        self.at(228, FadeIn(ip, shift=UP * 0.1), run_time=0.8)
        dp = chip("Λ¹(x)ᵀ  =  deposit   (particles -> grid)", ORANGE, 21, fill=0.08)
        fit_box(dp, 11.4).move_to([0, -3.3, 0])
        self.at(230, FadeIn(dp, shift=UP * 0.1), run_time=0.8)
        # cue 231: B-hat block-diagonal skew matrices
        self.at(231, *self.wipe(keep=[header]), run_time=0.5)
        bh = tex(r"\widehat{\mathbb B}(\mathsf x,\mathsf b)=\mathrm{blockdiag}\big(\widehat{\va B}_h(\va x_1),\dots,\widehat{\va B}_h(\va x_{N_p})\big),\qquad\widehat{\va B}\,\va y=\va B\times\va y", 32, C_BFORCE).move_to([0, 2.0, 0])
        fit_box(bh, 11.6)
        self.play(Write(bh), run_time=2.4)
        # cue 232-233: bracket in matrix form
        mb = tex(r"\{F,G\}=\Big(\pdv{F}{\mathsf u}\Big)^{\!\top}\mathbb J(\mathsf u)\,\pdv{G}{\mathsf u},\qquad\mathsf u=(\mathsf x,\mathsf v,\mathsf e,\mathsf b)", 36, YELLOW).move_to([0, 0.95, 0])
        fit_box(mb, 11.4)
        self.at(232, Write(mb), run_time=2.0)
        # cue 234: the Poisson matrix
        J = MathTex(r"\mathbb J(\mathsf u)=\begin{pmatrix}"
                    r"0&\mathbb M_p^{-1}&0&0\\"
                    r"-\mathbb M_p^{-1}&-\mathbb M_p^{-1}\mathbb M_q\widehat{\mathbb B}\mathbb M_p^{-1}&\mathbb M_p^{-1}\mathbb M_q\Lambda^1(\mathsf x)\mathbb M_1^{-1}&0\\"
                    r"0&-\mathbb M_1^{-1}\Lambda^1(\mathsf x)^{\!\top}\mathbb M_q\mathbb M_p^{-1}&0&\mathbb M_1^{-1}\mathbb C^{\top}\\"
                    r"0&0&-\mathbb C\,\mathbb M_1^{-1}&0\end{pmatrix}", font_size=28)
        fit_box(J, 11.6, 3.0).move_to([0, -1.55, 0])
        self.at(234, Write(J), run_time=3.2)
        # cue 235: antisymmetry is immediately visible; what matters is the Jacobi identity
        anti = chip("antisymmetry is immediately visible", GREEN, 22, fill=0.08).move_to([-3.4, -3.1, 0])
        jac = chip("what matters:  the Jacobi identity", RED, 22, fill=0.08).move_to([3.4, -3.1, 0])
        self.at(235, FadeIn(anti, shift=UP * 0.1), run_time=0.7)
        self.at(236, FadeIn(jac, shift=UP * 0.1), run_time=0.7)
        self.snap("J")
        self.finish()


# ==========================================================================
# G11 -- the Jacobi identity: two conditions   (cues 237-257)
# ==========================================================================
def block_grid(center, side=0.62, state_dep=((1, 1), (1, 2), (2, 1))):
    """4x4 schematic of the Poisson matrix J(u): orange blocks depend on the state."""
    names = ["x", "v", "e", "b"]
    g = VGroup()
    for r in range(4):
        for c in range(4):
            sq = Square(side_length=side, stroke_width=2, color=GREY_B)
            sq.move_to([c * side, -r * side, 0])
            if (r, c) in state_dep:
                sq.set_fill(ORANGE, 0.55).set_stroke(ORANGE)
            else:
                sq.set_fill(GREY_E, 0.5)
            g.add(sq)
    g.move_to(center)
    labs = VGroup()
    for k, n in enumerate(names):
        lc = Text(n, font_size=20, color=GREY_B).move_to(g[k].get_center() + UP * (side * 0.95))
        lr = Text(n, font_size=20, color=GREY_B).move_to(g[4 * k].get_center() + LEFT * (side * 0.95))
        labs.add(lc, lr)
    return g, labs


class G11(SyncedScene):
    AUDIO_START, AUDIO_END = START["G11"], END["G11"]

    def construct(self):
        header = hdr("The Jacobi Identity", size=34)
        self.add(header)
        # cue 237: Jacobi holds iff  sum_l ( J_il d_l J_jk + cyc ) = 0
        jc = tex(r"\sum_{l}\Big(\mathbb J_{il}\,\pdv{\mathbb J_{jk}}{\mathsf u_l}+\mathbb J_{jl}\,\pdv{\mathbb J_{ki}}{\mathsf u_l}+\mathbb J_{kl}\,\pdv{\mathbb J_{ij}}{\mathsf u_l}\Big)=0", 38, YELLOW).move_to([3, 1.6, 0])
        fit_box(jc, 11.4)
        jn = note("a bracket of the form  {F,G} = ∇F·J(u)∇G  satisfies Jacobi if and only if ...", 20, GREY_B).move_to([0, 2.4, 0])
        self.at(237, FadeIn(jn), Write(jc), run_time=2.2)
        # cue 238-241: looks like a lot, but the structure of J makes it short
        g, labs = block_grid([-3.8, -0.3, 0])
        self.at(238, FadeIn(g), FadeIn(labs), run_time=0.9)
        lg = VGroup(note("orange: depends on the state u", 19, ORANGE), note("grey: constant (or zero)", 19, GREY_B)).arrange(DOWN, buff=0.12, aligned_edge=LEFT).move_to([-3.8, -2.3, 0])
        self.at(239, FadeIn(lg), run_time=0.6)
        st = tex(r"\mathbb J_{22},\ \mathbb J_{23},\ \mathbb J_{32}\ \text{depend on the state: only on }\mathsf x\text{ and }\mathsf b", 28, ORANGE)
        fit_box(st, 6.6).move_to([2.9, -0.2, 0])
        self.frac(239, 0.35, FadeIn(st, shift=LEFT * 0.2), run_time=0.7)
        # cue 240-241: so in the sum over l only derivatives w.r.t. x and b survive, contracted with constant blocks
        sm = tex(r"\Rightarrow\ \ l\in\{\mathsf x,\mathsf b\}\ \text{only; the other factors are constant blocks}", 26, GREY_A)
        fit_box(sm, 6.6).move_to([2.9, -1.2, 0])
        self.at(240, FadeIn(sm, shift=LEFT * 0.2), run_time=0.7)
        # cue 242: after removing the constant matrices, two conditions remain
        self.at(242, *out(jc, jn, st, sm, lg, g, labs), run_time=0.6)
        two = note("after removing the constant matrices, two conditions remain", 24, YELLOW).move_to([0, 2.3, 0])
        self.play(FadeIn(two), run_time=0.5)
        # cue 243-246: condition 1 : div B_h = 0
        c1h = chip("condition 1:  the magnetic field is divergence free", C_BFORCE, 24, fill=0.08).move_to([0, 1.4, 0])
        self.at(243, FadeIn(c1h, shift=UP * 0.1), run_time=0.7)
        c1 = tex(r"\sum_{\text{cyc}(\mu,\nu,\sigma)}\pdv{}{x_a^{\sigma}}\Big[\widehat{\va B}_h(\va x_a)\Big]_{\mu\nu}\ \propto\ \epsilon_{\mu\nu\sigma}\,\nabla\cdot\va B_h(\va x_a)", 34).move_to([0, 0.35, 0])
        fit_box(c1, 11.4)
        self.at(244, Write(c1), run_time=2.6)
        c1b = note("two indices equal -> vanishes by skew-symmetry of  B̂;   all three different -> the sum is  ∇·B_h  at the particles", 19, GREY_B)
        fit_box(c1b, 11.4).move_to([0, -0.55, 0])
        self.at(246, FadeIn(c1b), run_time=0.6)
        c1c = tex(r"\text{Jacobi}\ \Longrightarrow\ \nabla\cdot\va B_h=0", 42, YELLOW).move_to([0, -1.5, 0])
        self.frac(246, 0.55, Write(c1c), run_time=1.4)
        # cue 247-250: discrete pseudo-Casimir; holds for all times; B_h only needs to be closed
        ps = note("the discrete analogue of the pseudo-Casimir seen earlier", 21, ORANGE).move_to([0, -2.3, 0])
        self.at(247, FadeIn(ps, shift=UP * 0.1), run_time=0.6)
        ok = chip("B_h ∈ V_2 obeys  ḃ = −C e ,  and D C = 0 keeps it divergence free for all times", GREEN, 20, fill=0.08)
        fit_box(ok, 11.4).move_to([0, -3.05, 0])
        self.at(248, FadeIn(ok, shift=UP * 0.1), run_time=0.8)
        cl = note("B_h only has to be closed; it need not be the curl of a potential", 20, GREY_B).move_to([0, -3.7 + 0.3, 0])
        self.at(249, FadeOut(ps), FadeOut(c1b), run_time=0.4)
        self.at(250, FadeIn(cl.move_to([0, -2.3, 0])), run_time=0.6)
        # cue 251-255: condition 2 : the curl of a 1-form basis function is a 2-form (curl matrix)
        self.at(251, *self.wipe(keep=[header]), run_time=0.5)
        c2h = chip("condition 2:  the curl of the 1-form basis is a 2-form", C_CURL, 24, fill=0.08).move_to([0, 2.0, 0])
        self.play(FadeIn(c2h, shift=UP * 0.1), run_time=0.6)
        c2 = tex(r"\pdv{}{x^{\nu}_a}\big[\va\Lambda^1_i(\va x_a)\big]_{\mu}-\pdv{}{x^{\mu}_a}\big[\va\Lambda^1_i(\va x_a)\big]_{\nu}=\sum_j\mathbb C_{ji}\,\big[\widehat{\va\Lambda}^2_j(\va x_a)\big]_{\mu\nu}", 32).move_to([0, 0.7, 0])
        fit_box(c2, 11.6)
        self.at(252, Write(c2), run_time=3.0)
        c2b = note("Λ̂²_j is the skew matrix built from Λ²_j exactly as B̂_h is built from B_h", 20, GREY_B).move_to([0, -0.4, 0])
        self.at(253, FadeIn(c2b), run_time=0.6)
        c2c = tex(r"\text{left side}=\big(\nabla\times\va\Lambda^1_i\big)(\va x_a)\ \ \text{component}\ \Longrightarrow\ \text{statement:}\ \ \nabla\times\va\Lambda^1_i=\sum_j\mathbb C_{ji}\va\Lambda^2_j", 30, TEAL).move_to([0, -1.4, 0])
        fit_box(c2c, 11.6)
        self.frac(253, 0.5, Write(c2c), run_time=2.0)
        df = chip("that is the DEFINITION of the curl matrix", GREEN, 24, fill=0.1).move_to([0, -2.4, 0])
        self.at(254, FadeIn(df, shift=UP * 0.1), run_time=0.7)
        au = chip("holds automatically for any space that forms a de Rham complex", GREEN, 22, fill=0.1).move_to([0, -3.2, 0])
        self.at(255, FadeIn(au, shift=UP * 0.1), run_time=0.7)
        # cue 256-257: both conditions are satisfied precisely because we used a discrete de Rham complex: why FEEC
        self.at(256, *self.wipe(keep=[header]), run_time=0.5)
        fin = card("both conditions hold precisely because\nthe fields live in a discrete de Rham complex", YELLOW, 30, 9.6).move_to([0, 0.6, 0])
        self.play(FadeIn(fin, scale=0.95), run_time=0.9)
        why = note("this is the technical reason why FEEC is necessary", 26, GREEN).move_to([0, -1.5, 0])
        self.at(257, FadeIn(why, shift=UP * 0.15), run_time=0.8)
        self.snap("jacobi")
        self.finish()


# ==========================================================================
# G12 -- discrete Hamiltonian and equations of motion   (cues 258-268)
# ==========================================================================
class G12(SyncedScene):
    AUDIO_START, AUDIO_END = START["G12"], END["G12"]

    def construct(self):
        header = hdr("The Discrete Hamiltonian and Equations of Motion", size=30)
        self.add(header)
        # cue 258: insert particles and fields into H: kinetic = sum over markers; field energies = quadratic forms with mass matrices
        H = tex(r"H_h=\underbrace{\frac12\sum_am_aw_a|\va v_a|^2}_{\text{kinetic energy}}+\underbrace{\frac12\,\mathsf e^{\top}\mathbb M_1\mathsf e}_{\text{electric}}+\underbrace{\frac12\,\mathsf b^{\top}\mathbb M_2\mathsf b}_{\text{magnetic}}", 40, YELLOW).move_to([0, 1.75, 0])
        fit_box(H, 11.6)
        self.at(258, Write(H), run_time=3.0)
        # cue 259-261: equations of motion  u' = J grad H
        eom = tex(r"\dot{\mathsf u}=\mathbb J(\mathsf u)\,\pdv{H_h}{\mathsf u}", 44).move_to([0, 0.0, 0])
        self.at(259, Write(eom), run_time=1.4)
        # cue 260-261: multiplying out
        E = VGroup(
            tex(r"\dot{\va x}_a=\va v_a", 38, C_STREAM),
            tex(r"\dot{\va v}_a=\frac{q_a}{m_a}\Big(\va E_h(\va x_a)+\va v_a\times\va B_h(\va x_a)\Big)", 38, C_EFORCE),
            tex(r"\mathbb M_1\,\dot{\mathsf e}=\mathbb C^{\top}\mathbb M_2\,\mathsf b-\Lambda^1(\mathsf x)^{\top}\mathbb M_q\,\mathsf v", 38, C_CURL),
            tex(r"\dot{\mathsf b}=-\,\mathbb C\,\mathsf e", 38, C_CURL),
        )
        E.arrange(DOWN, buff=0.32, aligned_edge=LEFT)
        fit_box(E, 7.2, 3.1)
        E.move_to([-2.4, -0.85, 0])
        self.at(260, *out(eom), run_time=0.4)
        self.play(LaggedStart(*[FadeIn(e_, shift=RIGHT * 0.2) for e_ in E], lag_ratio=0.25), run_time=1.6)
        # cue 262-263: particle equations
        pb = Brace(VGroup(E[0], E[1]), RIGHT, buff=0.15, color=BLUE_C)
        pl = note("particles: each marker moves\nwith its velocity and feels the\nLorentz force of the interpolated fields", 19, BLUE_C)
        fit_box(pl, 3.9).next_to(pb, RIGHT, buff=0.15)
        self.at(262, GrowFromCenter(pb), FadeIn(pl), run_time=0.9)
        # cue 264: M_p^{-1} M_q = diag(q_a/m_a); last two equations Ampere and Faraday on the grid
        qm = tex(r"\mathbb M_p^{-1}\mathbb M_q=\mathrm{diag}\Big(\frac{q_a}{m_a}\Big)", 30, GREY_A).move_to([4.0, 0.85, 0])
        fb = Brace(VGroup(E[2], E[3]), RIGHT, buff=0.15, color=C_CURL)
        fl = note("fields: Ampere and Faraday\non the grid, driven by the\ndeposited current", 19, C_CURL)
        fit_box(fl, 3.9).next_to(fb, RIGHT, buff=0.15)
        self.at(264, FadeIn(qm), GrowFromCenter(fb), FadeIn(fl), run_time=0.9)
        # cue 265-266: interpolation and deposition use the same matrix (transposes) -> consistent
        cp = tex(r"\text{interpolation: }\Lambda^1(\mathsf x)\qquad\text{deposition: }\Lambda^1(\mathsf x)^{\top}", 32, TEAL).move_to([0, -2.8, 0])
        fit_box(cp, 11.0)
        self.at(265, Write(cp), run_time=1.6)
        cn = note("the same matrix, one the transpose of the other: that is why they are consistent", 20, YELLOW).move_to([0, -3.3, 0])
        fit_box(cn, 11.4)
        self.at(266, FadeIn(cn), run_time=0.6)
        # cue 267-268: in practice none of the matrices are built or inverted; M_p, M_q diagonal
        self.at(267, *out(cp, cn, qm), run_time=0.4)
        pr = chip("in practice, none of these matrices is built or inverted explicitly", ORANGE, 22, fill=0.08).move_to([0, -2.72, 0])
        self.play(FadeIn(pr, shift=UP * 0.1), run_time=0.7)
        dg = note("the particle mass and charge matrices are diagonal: used only to display the structure", 17, GREY_B)
        fit_box(dg, 10.4).move_to([0, -3.3, 0])
        self.at(268, FadeIn(dg), run_time=0.6)
        self.snap("eom")
        self.finish()


# ==========================================================================
# G12_1 -- charge conservation (Gauss's law)   (cues 269-279)
# ==========================================================================
class G12_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["G12_1"], END["G12_1"]

    def construct(self):
        header = hdr("Gauss's Law and the Continuity Equation", size=30, kind="subsubsection")
        self.add(header)
        # cue 269-271: do the particles supply sources satisfying discrete continuity? deposited moments
        q = note("do the particles supply sources that satisfy discrete continuity?", 24, YELLOW).move_to([0, 2.3, 0])
        self.at(269, FadeIn(q), run_time=0.6)
        dep = tex(r"\boldsymbol\rho=\Lambda^0(\mathsf x)^{\top}\mathbb M_q\,\mathbb 1_{N_p},\qquad\mathsf j=\Lambda^1(\mathsf x)^{\top}\mathbb M_q\,\mathsf v", 38, ORANGE).move_to([0, 1.3, 0])
        fit_box(dep, 11.4)
        self.at(270, Write(dep), run_time=2.0)
        n271 = note("charge and current deposition with the finite element basis as the shape function  (1: vector of ones)", 19, GREY_B)
        fit_box(n271, 11.4).move_to([0, 0.5, 0])
        self.at(271, FadeIn(n271), run_time=0.6)
        # cue 272-273: time derivative of rho; d/dt Lambda^0_i(x_a(t)) = grad Lambda^0_i . v_a
        d1 = tex(r"\dot\rho_i=\sum_aq_aw_a\,\dv{}{t}\Lambda^0_i\big(\va x_a(t)\big)=\sum_aq_aw_a\,\nabla\Lambda^0_i(\va x_a)\cdot\va v_a", 34).move_to([0, -0.5, 0])
        fit_box(d1, 11.4)
        self.at(272, Write(d1), run_time=2.6)
        d2 = tex(r"\dot{\boldsymbol\rho}=\nabla\Lambda^0(\mathsf x)^{\top}\mathbb M_q\,\mathsf v", 38, TEAL).move_to([0, -1.55, 0])
        self.at(273, Write(d2), run_time=1.5)
        # cue 274: compatibility: the gradient of a V0 function is the V1 function with coefficient G phi
        cm = tex(r"\nabla\Lambda^0(\mathsf x)=\Lambda^1(\mathsf x)\,\mathbb G", 42, GREEN).move_to([0, -2.55, 0])
        cmn = note("compatibility of the spaces: grad of a V_0 function is the V_1 function with coefficients  G φ", 19, GREY_B)
        fit_box(cmn, 11.4).next_to(cm, DOWN, buff=0.15)
        self.at(274, Write(cm), FadeIn(cmn), run_time=1.6)
        # cue 275-276: hence rho_dot = G^T j
        self.frac(274, 0.8, *out(dep, d1, d2, cmn, q, n271), cm.animate.move_to([0, 1.8, 0]), run_time=0.7)
        h = tex(r"\dot{\boldsymbol\rho}=\mathbb G^{\top}\Lambda^1(\mathsf x)^{\top}\mathbb M_q\,\mathsf v=\mathbb G^{\top}\mathsf j", 46, YELLOW).move_to([0, 0.7, 0])
        hb = SurroundingRectangle(h, color=YELLOW, buff=0.2)
        self.at(275, Write(h), Create(hb), run_time=1.5)
        # cue 276: with the field equations: d/dt (G^T M1 e + rho) = 0
        fe = tex(r"\dv{}{t}\Big(\mathbb G^{\top}\mathbb M_1\mathsf e+\boldsymbol\rho\Big)=\mathbb G^{\top}\big(\mathbb C^{\top}\mathbb M_2\mathsf b-\mathsf j\big)+\mathbb G^{\top}\mathsf j=0", 36).move_to([0, -0.7, 0])
        fit_box(fe, 11.4)
        self.at(276, Write(fe), run_time=2.6)
        ft = note("using  G^T C^T = (C G)^T = 0", 20, GREY_B).next_to(fe, DOWN, buff=0.2)
        self.play(FadeIn(ft), run_time=0.4)
        # cue 277: discrete Gauss's law is conserved exactly by the semi-discrete system
        ga = chip("discrete Gauss's law  G^T M_1 e + ρ = const  is conserved EXACTLY by the semi-discrete system", GREEN, 21, fill=0.1)
        fit_box(ga, 11.6).move_to([0, -2.25, 0])
        self.at(277, FadeIn(ga, shift=UP * 0.15), run_time=0.8)
        # cue 278-279: not engineered ad hoc: consequence of the same FE complex for fields and for deposition
        nh = chip("not engineered ad hoc", RED, 24, fill=0.08).move_to([-3.2, -3.0, 0])
        sm = chip("consequence of using the same finite element complex\nfor the fields and for the particle deposition", TEAL, 20, fill=0.08).move_to([2.7, -3.0, 0])
        fit_box(sm, 6.6)
        self.at(278, FadeIn(nh, shift=UP * 0.1), run_time=0.6)
        self.at(279, FadeIn(sm, shift=UP * 0.1), run_time=0.8)
        self.snap("charge")
        self.finish()


# ==========================================================================
# G12_2 -- discrete Casimirs   (cues 280-290)
# ==========================================================================
class G12_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["G12_2"], END["G12_2"]

    def construct(self):
        header = hdr("Discrete Casimir Invariants", size=32)
        self.add(header)
        # cue 280: find the Casimirs of the discrete bracket directly by solving J grad C = 0 row by row
        s = tex(r"\mathbb J(\mathsf u)\,\pdv{C}{\mathsf u}=0\qquad\text{solved row by row}", 42, YELLOW).move_to([0, 2.2, 0])
        self.at(280, Write(s), run_time=1.8)
        # cue 281-282: for the identification assume an exact sequence; resulting functionals are Casimirs even without exactness
        n281 = note("for the identification we assume the discrete spaces form an exact sequence", 21, GREY_B).move_to([0, 1.45, 0])
        self.at(281, FadeIn(n281), run_time=0.6)
        n282 = note("... the resulting functionals turn out to be Casimirs even without exactness", 21, GREEN).move_to([0, 0.9, 0])
        self.at(282, FadeIn(n282), run_time=0.6)
        # cue 283: row 1 -> no dependence on v; row 3 -> d_b C in ker C^T -> divergence of B
        self.at(283, *out(n281, n282, s), run_time=0.6)
        r1 = tex(r"\text{row }\mathsf x:\quad\mathbb M_p^{-1}\pdv{C}{\mathsf v}=0\ \Rightarrow\ \pdv{C}{\mathsf v}=0\quad(C\text{ independent of }\mathsf v)", 30, BLUE_C)
        r3 = tex(r"\text{row }\mathsf e:\quad\mathbb M_1^{-1}\mathbb C^{\top}\pdv{C}{\mathsf b}=0\ \Rightarrow\ \pdv{C}{\mathsf b}=\mathbb D^{\top}\bar{\mathsf b}\ \ \text{(exactness)}", 30, GREEN_C)
        r3b = tex(r"\Rightarrow\ C=\bar{\mathsf b}^{\top}\mathbb D\,\mathsf b:\qquad\mathbb D\,\mathsf b\ \ \text{(divergence of }\va B_h\text{) is conserved}", 30, GREEN_C)
        r4 = tex(r"\text{row }\mathsf b:\quad-\mathbb C\,\mathbb M_1^{-1}\pdv{C}{\mathsf e}=0\ \Rightarrow\ \pdv{C}{\mathsf e}=\mathbb M_1\mathbb G\,\bar{\mathsf e}\ \ \text{(exactness)}", 30, ORANGE)
        r2 = tex(r"\text{row }\mathsf v:\quad\text{couples }\mathsf e\text{ to }\mathsf x\ \Rightarrow\ \pdv{C}{\mathsf x}=\mathbb M_q\,\nabla\Lambda^0(\mathsf x)\,\bar{\mathsf e}=\pdv{}{\mathsf x}\big(\bar{\mathsf e}^{\top}\boldsymbol\rho\big)", 30, ORANGE)
        for r_ in (r1, r3, r3b, r4, r2):
            fit_box(r_, 11.6)
        rows = VGroup(r1, r3, r3b).arrange(DOWN, buff=0.28, aligned_edge=LEFT).move_to([0, 1.0, 0])
        self.play(Write(r1), run_time=2.2)
        self.play(Write(r3), run_time=2.4)
        self.at(284, Write(r3b), run_time=2.4)
        # cue 285-287: row 4 and row 2 give the discrete Gauss's law
        self.at(285, *out(r1, r3, r3b), run_time=0.5)
        rows2 = VGroup(r4, r2).arrange(DOWN, buff=0.4, aligned_edge=LEFT).move_to([0, 1.0, 0])
        self.play(Write(r4), run_time=2.4)
        self.at(286, Write(r2), run_time=2.8)
        gs = tex(r"C=\bar{\mathsf e}^{\top}\Big(\mathbb G^{\top}\mathbb M_1\mathsf e+\boldsymbol\rho\Big)\ \ \Longrightarrow\ \ \text{discrete Gauss's law}", 38, YELLOW).move_to([0, -1.2, 0])
        fit_box(gs, 11.4)
        self.at(287, Write(gs), run_time=2.0)
        # cue 288-289: plugging back into the bracket: Casimirs even without a truly exact complex
        self.at(288, *out(r4, r2), gs.animate.move_to([0, 1.7, 0]), run_time=0.7)
        pg = note("plug these back into the bracket to check:", 22, GREY_B).move_to([0, 0.6, 0])
        self.play(FadeIn(pg), run_time=0.5)
        ne = chip("they are Casimirs even if the complex is not truly exact", GREEN, 24, fill=0.1).move_to([0, -0.5, 0])
        self.at(289, FadeIn(ne, shift=UP * 0.1), run_time=0.8)
        nd = note("all that is needed:  the complex properties  C G = 0, D C = 0  and the compatibility relations", 21, GREY_A)
        fit_box(nd, 11.4).move_to([0, -1.4, 0])
        self.play(FadeIn(nd), run_time=0.6)
        # cue 290: as in the continuous case, Gauss's law and div-free are Casimirs of the discrete bracket
        cc = VGroup(card("Gauss's law\nG^T M_1 e + ρ", ORANGE, 26, 4.8), card("divergence of B\nD b = 0", GREEN_C, 26, 4.8)).arrange(RIGHT, buff=0.7).move_to([0, -2.9, 0])
        self.at(290, FadeIn(cc, shift=UP * 0.2), run_time=0.9)
        self.snap("dcasimirs")
        self.finish()


# ==========================================================================
# G13 -- 1D2V: reduction, the 1D complex, B-splines   (cues 291-308)
# ==========================================================================
def periodic_G(n=6, side=0.42):
    """Small picture of the periodic matrix  G_ij = delta_ij - delta_{i,j+1}."""
    g = VGroup()
    for r in range(n):
        for c in range(n):
            sq = Square(side_length=side, stroke_width=1.5, color=GREY_D).move_to([c * side, -r * side, 0])
            val = None
            if r == c:
                val = "1"
            elif r == (c + 1) % n:
                val = "-1"
            if val is not None:
                sq.set_fill(GREEN if val == "1" else RED, 0.25)
                g.add(sq, Text(val, font_size=15, color=GREEN if val == "1" else RED).move_to(sq))
            else:
                g.add(sq)
    return g


class G13(SyncedScene):
    AUDIO_START, AUDIO_END = START["G13"], END["G13"]

    def construct(self):
        header = hdr("Example: Vlasov-Maxwell in 1D2V", size=34)
        self.add(header)
        # cue 291-293: the math is abstract: a concrete, simplest non-trivial case: 1 space dim, 2 velocity dims
        n291 = note("this mathematics is very abstract: here is the simplest non-trivial concrete case", 22, GREY_B).move_to([0, 2.3, 0])
        self.at(291, FadeIn(n291), run_time=0.6)
        dm = VGroup(chip("1 spatial dimension  x", BLUE_C, 28, fill=0.08), chip("2 velocity dimensions  v₁, v₂", GREEN_C, 28, fill=0.08)).arrange(RIGHT, buff=0.7).move_to([0, 1.0, 0])
        self.at(293, FadeIn(dm, shift=UP * 0.15), run_time=0.9)
        # cue 294: single species; f(x,v1,v2,t); Vlasov and Maxwell reduced; neutralising ion background
        self.at(294, *out(n291, dm), run_time=0.5)
        V = tex(r"\pdv{f}{t}+v_1\pdv{f}{x}+\frac{q}{m}\big(E_1+v_2B_3\big)\pdv{f}{v_1}+\frac{q}{m}\big(E_2-v_1B_3\big)\pdv{f}{v_2}=0", 34, YELLOW).move_to([0, 2.0, 0])
        fit_box(V, 11.6)
        self.play(Write(V), run_time=3.0)
        Mx = VGroup(tex(r"\pdv{E_1}{t}=-J_1", 34), tex(r"\pdv{E_2}{t}=-\pdv{B_3}{x}-J_2", 34),
                    tex(r"\pdv{B_3}{t}=-\pdv{E_2}{x}", 34), tex(r"\pdv{E_1}{x}=\rho+\rho_{\rm bg}", 34, ORANGE))
        Mx.arrange_in_grid(2, 2, buff=(1.6, 0.4)).move_to([0, 0.3, 0])
        fit_box(Mx, 9.6)
        self.frac(294, 0.55, LaggedStart(*[Write(m) for m in Mx], lag_ratio=0.3), run_time=3.0)
        bg = note("ρ_bg: uniform, neutralising ion background", 19, ORANGE).move_to([0, -1.1, 0])
        self.play(FadeIn(bg), run_time=0.5)
        # cue 295: B depends only on x and points along z
        bz = chip("B = (0, 0, B₃(x,t))   -   depends only on x, points along z", GREEN_C, 22, fill=0.08).move_to([0, -2.0, 0])
        fit_box(bz, 11.4)
        self.at(295, FadeIn(bz, shift=UP * 0.15), run_time=0.8)
        # cue 296-298: reduced bracket has the same structure; does Jacobi still hold? check directly
        self.at(296, *out(V, Mx, bg, bz), run_time=0.5)
        rb = VGroup(
            note("the reduced 1D2V bracket has the same structure as before:", 22, YELLOW),
            note("•  the (x, v₁) Poisson bracket", 21, C_STREAM),
            note("•  electric coupling through both v₁ and v₂", 21, C_EFORCE),
            note("•  a magnetic-field term", 21, C_BFORCE),
            note("•  a field part involving E₂ and B₃", 21, C_CURL)).arrange(DOWN, buff=0.22, aligned_edge=LEFT)
        self.play(FadeIn(rb[0]), run_time=0.5)
        for k, f_ in zip(range(1, 5), [0.2, 0.45, 0.7, 0.9]):
            self.frac(296, f_, FadeIn(rb[k], shift=RIGHT * 0.2), run_time=0.5)
        wr = chip("does the reduced bracket still satisfy the Jacobi identity?", RED, 22, fill=0.08).move_to([0, -1.5, 0])
        self.at(297, FadeIn(wr, shift=UP * 0.1), run_time=0.7)
        ck = note("one can check directly by computation", 22, GREEN).move_to([0, -2.4, 0])
        self.at(298, FadeIn(ck), run_time=0.6)
        # cue 299-301: the 1D complex has two spaces; E2 is a 0-form, E1 and B3 are 1-forms
        self.at(299, *self.wipe(keep=[header]), run_time=0.5)
        cx = VGroup(tex(r"H^1", 52, BLUE_C), tex(r"L^2", 52, ORANGE)).arrange(RIGHT, buff=3.2).move_to([0, 1.7, 0])
        ca = lab_arrow(cx[0].get_right() + RIGHT * 0.1, cx[1].get_left() + LEFT * 0.1, r"\partial_x", YELLOW, 30)
        self.play(FadeIn(cx), FadeIn(ca), run_time=0.9)
        two = note("in one dimension the complex has only two spaces", 22, GREY_B).move_to([0, 0.5, 0])
        self.play(FadeIn(two), run_time=0.5)
        self.at(300, FadeIn(note("V₀ ⊂ H¹  and  V₁ ⊂ L²,   assigned to the components accordingly", 22, GREY_A).move_to([0, -0.2, 0])), run_time=0.6)
        fm = VGroup(chip("E₂ : 0-form  (V₀)", BLUE_C, 24, fill=0.08), chip("E₁, B₃ : 1-forms  (V₁)", ORANGE, 24, fill=0.08)).arrange(RIGHT, buff=0.7).move_to([0, -1.3, 0])
        self.at(301, FadeIn(fm, shift=UP * 0.15), run_time=0.8)
        # cue 302-304: equidistant grid, B-splines N^p_i; derivative identity
        self.at(302, *self.wipe(keep=[header]), run_time=0.5)
        ax, g = tick_axes([-3.3, 0.2, 0], 6.2, 2.6, [0, 8, 1], [0, 0.8, 0.5], r"x/\Delta x", None)
        self.play(FadeIn(g), run_time=0.5)
        cols = [BLUE_C, TEAL, GREEN_C, YELLOW]
        sp = VGroup(*[ax.plot((lambda x, k=k: float(bspline(3, x - k))), x_range=[k, k + 4, 0.02], color=cols[k % 4], stroke_width=3, use_smoothing=False) for k in range(5)])
        lb = tex(r"N^p_i(x),\ \ p=3,\ \ \text{support starts at }x_i", 28, GREY_A).next_to(ax, UP, buff=0.25)
        gs = note("equidistant periodic grid, spacing Δx", 20, GREY_B).next_to(ax, DOWN, buff=0.5)
        self.at(303, Create(sp), FadeIn(lb), FadeIn(gs), run_time=1.6)
        di = tex(r"\pdv{}{x}N^p_i=\frac{1}{\Delta x}\Big(N^{p-1}_i-N^{p-1}_{i+1}\Big)", 38, YELLOW).move_to([3.4, 1.1, 0])
        fit_box(di, 6.2)
        self.at(304, Write(di), run_time=2.0)
        dn = note("the derivative of a degree-p spline lies EXACTLY in the span of degree p-1 splines", 19, GREEN)
        fit_box(dn, 6.2).move_to([3.4, 0.0, 0])
        self.frac(304, 0.6, FadeIn(dn), run_time=0.6)
        # cue 305-308: so d/dx : V0 -> V1 with no approximation; matrix G is periodic bi-diagonal: an exact finite difference
        nrm = tex(r"\Lambda^0_i=N^p_i,\qquad\Lambda^1_i=\frac{1}{\Delta x}N^{p-1}_i\ \Rightarrow\ \partial_x\Lambda^0_i=\Lambda^1_i-\Lambda^1_{i+1}", 28, TEAL)
        fit_box(nrm, 6.2).move_to([3.4, -1.0, 0])
        self.at(305, Write(nrm), run_time=2.0)
        PG = periodic_G(6).scale(0.8).move_to([3.7, -2.4, 0])
        gl = tex(r"\mathbb G=\mathbb C", 34, YELLOW).next_to(PG, LEFT, buff=0.3)
        self.at(306, *out(dn, di), FadeIn(PG), FadeIn(gl), run_time=0.9)
        bd = chip("a periodic bi-diagonal finite-difference matrix", GREEN, 20, fill=0.08).move_to([-3.3, -2.3, 0])
        self.at(307, FadeIn(bd, shift=UP * 0.1), run_time=0.7)
        ex = note("exactly a finite difference - but an exact operator\non a function space, not an approximation", 18, YELLOW)
        fit_box(ex, 6.4).move_to([-3.3, -3.1, 0])
        self.at(308, FadeIn(ex), run_time=0.7)
        self.snap("1D")
        self.finish()


# ==========================================================================
# G13_1 -- 1D2V equations and the splitting   (cues 309-321)
# ==========================================================================
def hcard(title_tex, body, color, w=2.3):
    """Sub-flow card: TeX title + plain-text body."""
    a = MathTex(title_tex, font_size=30, color=color)
    b = Text(usub(body), font_size=18, line_spacing=0.9)
    t = VGroup(a, b).arrange(DOWN, buff=0.12, aligned_edge=LEFT)
    box = RoundedRectangle(corner_radius=0.12, width=max(w, t.width + 0.4), height=t.height + 0.35, color=color)
    t.move_to(box)
    return VGroup(box, t)


class G13_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["G13_1"], END["G13_1"]

    def construct(self):
        header = hdr("Example: Vlasov-Maxwell in 1D2V", size=34)
        self.add(header)
        # cue 309: collect the unknowns u and the discrete Hamiltonian
        u = tex(r"\mathsf u=(\mathsf x,\mathsf v_1,\mathsf v_2,\mathsf e_1,\mathsf e_2,\mathsf b)", 40, YELLOW).move_to([0, 2.1, 0])
        self.at(309, Write(u), run_time=1.6)
        H = tex(r"H_h=\frac12\sum_am_aw_a\big(v_{1a}^2+v_{2a}^2\big)+\frac12\,\mathsf e_1^{\top}\mathbb M_1\mathsf e_1+\frac12\,\mathsf e_2^{\top}\mathbb M_0\mathsf e_2+\frac12\,\mathsf b^{\top}\mathbb M_1\mathsf b", 34).move_to([0, 1.1, 0])
        fit_box(H, 11.6)
        self.frac(309, 0.5, Write(H), run_time=2.4)
        # cue 310: same procedure; Jacobi follows as in 3D; equations of motion
        n310 = note("same procedure as before, and the Jacobi identity follows exactly as in 3D", 21, GREEN).move_to([0, 0.3, 0])
        self.at(310, FadeIn(n310), run_time=0.6)
        E = VGroup(
            tex(r"\dot{\mathsf x}=\mathsf v_1", 32, C_STREAM),
            tex(r"\dot{\mathsf v}_1=\mathbb M_p^{-1}\mathbb M_q\Big(\Lambda^1\mathsf e_1+\mathbb B\,\mathsf v_2\Big)", 32, C_EFORCE),
            tex(r"\dot{\mathsf v}_2=\mathbb M_p^{-1}\mathbb M_q\Big(\Lambda^0\mathsf e_2-\mathbb B\,\mathsf v_1\Big)", 32, C_EFORCE),
            tex(r"\mathbb M_1\dot{\mathsf e}_1=-\Lambda^1(\mathsf x)^{\top}\mathbb M_q\mathsf v_1", 32, C_CURL),
            tex(r"\mathbb M_0\dot{\mathsf e}_2=\mathbb G^{\top}\mathbb M_1\mathsf b-\Lambda^0(\mathsf x)^{\top}\mathbb M_q\mathsf v_2", 32, C_CURL),
            tex(r"\dot{\mathsf b}=-\mathbb G\,\mathsf e_2", 32, C_CURL))
        E.arrange_in_grid(3, 2, buff=(0.6, 0.35), col_alignments="ll")
        fit_box(E, 11.8, 3.0).move_to([0, -1.2, 0])
        self.at(311, LaggedStart(*[FadeIn(e_, shift=UP * 0.1) for e_ in E], lag_ratio=0.15), run_time=2.0)
        bb = tex(r"\mathbb B(\mathsf x,\mathsf b)=\mathrm{diag}\big(B_{3,h}(x_a)\big),\ \ N_p\times N_p", 26, GREY_A).move_to([0, -3.3, 0])
        self.frac(311, 0.5, FadeIn(bb), run_time=0.5)
        # cue 312: compare with the continuous equations term by term
        cm = chip("compare term by term with the continuous 1D2V system: E₁ driven only by J₁, E₂ by ∂ₓB₃ and J₂, B₃ by ∂ₓE₂", YELLOW, 18, fill=0.08)
        fit_box(cm, 11.8).move_to([0, -3.3, 0])
        self.at(312, FadeOut(bb), FadeIn(cm, shift=UP * 0.1), run_time=0.8)
        # cue 313-314: split the Hamiltonian into five pieces
        self.at(313, *self.wipe(keep=[header]), run_time=0.5)
        sp = tex(r"H_h=H_{E_1}+H_{E_2}+H_B+H_{p_1}+H_{p_2}", 46, YELLOW).move_to([0, 2.0, 0])
        self.play(Write(sp), run_time=1.6)
        # cue 315-317: exact subflows
        cards = VGroup(
            hcard(r"H_{E_1}", "kick of v₁ by E₁", RED_C, 2.1), hcard(r"H_{E_2}", "kick of v₂ by E₂\nand  ḃ = −G e₂", RED_C, 2.3),
            hcard(r"H_{B}", "ė₂ = M₀⁻¹Gᵀ M₁ b\n(curl of B)", PURPLE_B, 2.3),
            hcard(r"H_{p_1}", "x streams with v₁,\nv₂ rotates, ė₁ = −j₁", BLUE_C, 2.5), hcard(r"H_{p_2}", "v₁ rotates,\nė₂ = −j₂  (x fixed)", GREEN_C, 2.1))
        cards.arrange(RIGHT, buff=0.15).move_to([0, 0.0, 0])
        fit_box(cards, 12.0)
        ex = note("each piece is an exactly solvable sub-flow", 22, GREEN).move_to([0, 1.1, 0])
        self.at(315, FadeIn(ex), run_time=0.5)
        self.at(316, LaggedStart(*[FadeIn(c_, shift=UP * 0.15) for c_ in cards[:3]], lag_ratio=0.3), run_time=1.4)
        self.at(317, LaggedStart(*[FadeIn(c_, shift=UP * 0.15) for c_ in cards[3:]], lag_ratio=0.3), run_time=1.2)
        # cue 318-320: the line integral in H_p1 is exact, cell by cell, no nonlinear solvers
        li = tex(r"\int_{x_a}^{x_a+\Delta t\,v_{1a}}\Lambda^1_i(y)\,\dd y\ =\ F_i(x_a')-F_i(x_a)", 38, TEAL).move_to([0, -1.5, 0])
        fit_box(li, 11.0)
        self.at(318, Write(li), run_time=1.8)
        nt = note("particles move in only one spatial direction: a 1D integral of a piecewise polynomial along the segment", 19, GREY_B)
        fit_box(nt, 11.4).move_to([0, -2.3, 0])
        self.at(319, FadeIn(nt), run_time=0.6)
        ex2 = chip("done exactly, cell by cell:  everything explicit, no nonlinear solvers\n(apart from applying M₀⁻¹ and M₁⁻¹)", GREEN, 22, fill=0.1)
        fit_box(ex2, 11.4).move_to([0, -3.1, 0])
        self.at(320, FadeIn(ex2, shift=UP * 0.1), run_time=0.7)
        # cue 321: apart from applying M0^-1 and M1^-1
        self.at(321, Indicate(ex2, color=ORANGE, scale_factor=1.04), run_time=0.9)
        self.snap("split1D2V")
        self.finish()


# --------------------------------------------------------------------------
# code-walkthrough helpers
# --------------------------------------------------------------------------
def code_block(lines, size=17, color=GREY_A, edge=GREY_D):
    """Monospace snippet in a dark rounded box (schematic code, not a verbatim listing)."""
    t = VGroup(*[Text(l, font="Monospace", font_size=size, color=color) for l in lines])
    t.arrange(DOWN, buff=0.09, aligned_edge=LEFT)
    box = RoundedRectangle(corner_radius=0.1, width=t.width + 0.5, height=t.height + 0.4,
                           color=edge, stroke_width=2, fill_color="#0d0f13", fill_opacity=0.95)
    t.move_to(box)
    return VGroup(box, t)


def layer_stack(active=None):
    """The four-layer picture used by G14 and echoed by the other code scenes."""
    spec = [("1  math objects", "B-splines N_p  and  antiderivatives F_p", BLUE_C),
            ("2  spaces", "matrices G, M₀, M₁;  local basis evaluations", TEAL),
            ("3  solver state", "initial conditions, diagnostics, plots", GREEN_C),
            ("4  time step", "Hamiltonian splitting, exact sub-flows", ORANGE)]
    rows = VGroup()
    for k, (a, b, c) in enumerate(spec):
        ta = Text(a, font_size=24, color=c, weight=BOLD)
        tb = Text(usub(b), font_size=19, color=GREY_A)
        txt = VGroup(ta, tb).arrange(DOWN, buff=0.08, aligned_edge=LEFT)
        box = RoundedRectangle(corner_radius=0.12, width=7.4, height=txt.height + 0.35, color=c,
                               stroke_width=4 if active == k else 2, fill_color=c,
                               fill_opacity=0.18 if active == k else 0.04)
        txt.move_to(box).align_to(box, LEFT).shift(RIGHT * 0.3)
        rows.add(VGroup(box, txt))
    rows.arrange(UP, buff=0.18)      # layer 1 at the bottom, layer 4 on top
    return rows


# ==========================================================================
# G14 -- code: four layers   (cues 322-326)
# ==========================================================================
class G14(SyncedScene):
    AUDIO_START, AUDIO_END = START["G14"], END["G14"]

    def construct(self):
        header = hdr("Implementation: Building the Code", size=34, kind="section")
        self.add(header)
        # cue 322-323: now apply the construction in a working program: Python and NumPy
        py = VGroup(Text("Python", font_size=40, color=YELLOW, weight=BOLD), Text("+", font_size=34, color=GREY_B),
                    Text("NumPy", font_size=40, color=BLUE_C, weight=BOLD)).arrange(RIGHT, buff=0.3).move_to([0, 1.6, 0])
        n322 = note("now we turn the construction into a working program", 24, GREY_B).move_to([0, 2.5, 0])
        self.at(322, FadeIn(n322), run_time=0.6)
        self.at(323, FadeIn(py, shift=UP * 0.15), run_time=0.8)
        # cue 324-325: four layers, built up one at a time
        st = layer_stack().move_to([-2.2, -0.45, 0])
        self.at(324, py.animate.scale(0.6).move_to([0, 2.25, 0]), FadeOut(n322), run_time=0.6)
        self.play(FadeIn(st[0], shift=UP * 0.2), run_time=0.6)
        self.at(325, FadeIn(st[1], shift=UP * 0.2), run_time=0.6)
        self.frac(325, 0.5, FadeIn(st[2], shift=UP * 0.2), run_time=0.6)
        self.frac(325, 0.85, FadeIn(st[3], shift=UP * 0.2), run_time=0.6)
        # cue 326: the objects are defined through their equivalent code
        cl = VGroup(mono("CardinalSpline", 18, BLUE_C), mono("DeRhamFEM1D", 18, TEAL), mono("VlasovMaxwell1D2V", 18, GREEN_C))
        cl.arrange(DOWN, buff=0.35, aligned_edge=LEFT).move_to([4.4, -0.45, 0])
        arr = VGroup(*[Arrow([c.get_left()[0] - 0.1, c.get_center()[1], 0], [-0.3, c.get_center()[1], 0], buff=0.05, color=GREY_D, stroke_width=2) for c in cl])
        self.at(326, FadeIn(cl, shift=LEFT * 0.2), run_time=0.9)
        self.snap("layers")
        self.finish()


# ==========================================================================
# G14_1 -- layer 1: B-splines as exact polynomials   (cues 327-341)
# ==========================================================================
class G14_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["G14_1"], END["G14_1"]

    def construct(self):
        header = hdr("Layer 1: B-splines as Exact Piecewise Polynomials", size=28)
        self.add(header)
        # cue 327: everything in the 1D complex is built from the cardinal B-spline N_p: support, unit integral, Cox-de Boor
        ax, g = tick_axes([-3.3, 0.4, 0], 6.0, 2.8, [0, 4, 1], [0, 0.8, 0.5], r"t", None)
        N = ax.plot(lambda t: float(bspline(2, t)), x_range=[0, 3, 0.02], color=BLUE_C, stroke_width=5, use_smoothing=False)
        nl = tex(r"N_p(t),\ \ p=2", 30, BLUE_C).move_to(ax.c2p(1.5, 0.82))
        self.at(327, FadeIn(g), Create(N), FadeIn(nl), run_time=1.6)
        props = VGroup(tex(r"\operatorname{supp}N_p=[0,p+1]", 28), tex(r"\int N_p\,\dd t=1", 28),
                       tex(r"N_p(t)=\frac{t\,N_{p-1}(t)+(p+1-t)\,N_{p-1}(t-1)}{p}", 28, YELLOW)).arrange(DOWN, buff=0.28, aligned_edge=LEFT)
        fit_box(props, 5.6).move_to([3.5, 1.0, 0])
        self.frac(327, 0.3, FadeIn(props[0]), run_time=0.5)
        self.frac(327, 0.5, FadeIn(props[1]), run_time=0.5)
        self.frac(327, 0.7, Write(props[2]), run_time=1.6)
        cdb = note("Cox-de Boor recursion", 19, GREY_B).next_to(props[2], DOWN, buff=0.1)
        self.play(FadeIn(cdb), run_time=0.4)
        # cue 328-329: naive recursion at every evaluation is extremely slow: shared sub-results recomputed per particle per step
        slow = chip("recursion at every evaluation:  EXTREMELY slow", RED, 22, fill=0.08).move_to([0, -2.1, 0])
        self.at(328, FadeIn(slow, shift=UP * 0.1), run_time=0.7)
        sl2 = note("shared sub-results are recomputed for every particle at every time step", 20, GREY_B).move_to([0, -2.8, 0])
        self.at(329, FadeIn(sl2), run_time=0.6)
        # cue 330-331: run the recursion once, symbolically with numpy poly1d objects: p+1 exact polynomials, one per unit interval
        self.at(330, *out(slow, sl2, props, cdb), run_time=0.5)
        ok = chip("run the recursion ONCE, symbolically:  numpy.poly1d  objects instead of numbers", GREEN, 22, fill=0.1)
        fit_box(ok, 11.4).move_to([0, -2.2, 0])
        self.play(FadeIn(ok, shift=UP * 0.1), run_time=0.7)
        cols = [BLUE_C, TEAL, GREEN_C]
        pieces = [(0, 1, cols[0]), (1, 2, cols[1]), (2, 3, cols[2])]
        pl = VGroup(tex(r"\tfrac12t^2", 30, cols[0]), tex(r"-t^2+3t-\tfrac32", 30, cols[1]), tex(r"\tfrac12(3-t)^2", 30, cols[2]))
        pcs = VGroup(*[ax.plot((lambda t: float(bspline(2, t))), x_range=[a, b, 0.02], color=c, stroke_width=6, use_smoothing=False) for a, b, c in pieces])
        for l_, (a, b, c) in zip(pl, pieces):
            l_.move_to(ax.c2p((a + b) / 2, 0.0)).shift(DOWN * 0.55)
        self.at(331, FadeOut(N), Create(pcs), run_time=0.9)
        self.play(LaggedStart(*[FadeIn(l_) for l_ in pl], lag_ratio=0.3), run_time=1.0)
        lst = tex(r"p+1\ \text{exact polynomials, one per unit interval}", 26, YELLOW).move_to([3.5, 1.0, 0])
        fit_box(lst, 5.6)
        self.play(FadeIn(lst), run_time=0.5)
        # cue 332-333: evaluating at a point = select the right polynomial and apply Horner's rule
        pt = Dot(ax.c2p(1.4, float(bspline(2, 1.4))), color=RED, radius=0.09)
        hr = code_block(["k = floor(t)", "return pieces[k](t - k)   # Horner"], 17)
        hr.move_to([3.5, -0.9, 0])
        self.at(332, FadeIn(pt, scale=0.5), FadeIn(hr), run_time=0.8)
        self.at(333, Indicate(hr, color=GREEN, scale_factor=1.04), run_time=0.9)
        # cue 334-337: the antiderivative F_p: integrate piece by piece, fix constants so F_p is continuous; ends at exactly 1
        self.at(334, *out(lst, hr, pt, pl, pcs, ok), run_time=0.5)
        F = ax.plot(lambda t: float(bspline_anti(2, t)), x_range=[0, 4, 0.02], color=ORANGE, stroke_width=5, use_smoothing=False)
        fl = tex(r"F_p(t)=\int_{-\infty}^{t}N_p", 30, ORANGE).move_to([-3.5, -1.8, 0])
        Np2 = ax.plot(lambda t: float(bspline(2, t)), x_range=[0, 3, 0.02], color=BLUE_C, stroke_width=3, use_smoothing=False)
        self.play(FadeIn(Np2), run_time=0.4)
        self.play(Create(F), FadeIn(fl), run_time=1.6)
        c335 = note("integrate each polynomial piece, then fix the constants so that F_p is continuous", 19, GREY_B)
        fit_box(c335, 5.6).move_to([3.5, 1.4, 0])
        self.at(335, FadeIn(c335), run_time=0.5)
        e335 = tex(r"F_p(t)=0\ \ (t\le0)", 28, ORANGE).move_to([3.5, 0.5, 0])
        self.play(FadeIn(e335), run_time=0.4)
        e336 = tex(r"\int N_p=1\ \Rightarrow\ F_p(p+1)=1,\ \ F_p(t)=1\ \ (t\ge p+1)", 26, ORANGE)
        fit_box(e336, 5.6).move_to([3.5, -0.4, 0])
        self.at(336, Write(e336), run_time=1.8)
        cb337 = code_block(["F = antiderivative(pieces)", "# continuous, ends exactly at 1"], 16).move_to([3.5, -1.8, 0])
        self.at(337, FadeIn(cb337), run_time=0.7)
        # cue 338-340: H_p1 needs the line integral of a basis function along the particle path; with F_p exact, no quadrature
        self.at(338, *out(Np2, F, fl, c335, e335, e336, g, cb337), run_time=0.5)
        a_, b_ = 0.9, 2.3
        ax2, g2 = tick_axes([-3.3, 0.2, 0], 6.0, 2.6, [0, 4, 1], [0, 0.8, 0.5], r"x", None)
        N2 = ax2.plot(lambda t: float(bspline(2, t)), x_range=[0, 3, 0.02], color=BLUE_C, stroke_width=4, use_smoothing=False)
        area = ax2.get_area(ax2.plot(lambda t: float(bspline(2, t)), x_range=[a_, b_]), x_range=[a_, b_], color=TEAL, opacity=0.5)
        segl = Line(ax2.c2p(a_, -0.12), ax2.c2p(b_, -0.12), color=RED, stroke_width=5)
        sx = VGroup(tex(r"x_a", 22, RED).next_to(segl.get_start(), DOWN, buff=0.1), tex(r"x_a'", 22, RED).next_to(segl.get_end(), DOWN, buff=0.1))
        self.play(FadeIn(g2), Create(N2), run_time=0.6)
        self.play(FadeIn(area), Create(segl), FadeIn(sx), run_time=0.8)
        lf = tex(r"\int_{x_a}^{x_a'}N_p\,\dd y=F_p(x_a')-F_p(x_a)", 34, YELLOW).move_to([3.5, 1.0, 0])
        fit_box(lf, 5.8)
        self.play(Write(lf), run_time=1.6)
        nq = chip("no numerical quadrature:  exact to rounding error", GREEN, 22, fill=0.1)
        fit_box(nq, 5.8).move_to([3.5, -0.3, 0])
        self.at(339, FadeIn(nq, shift=UP * 0.1), run_time=0.7)
        cc = chip("this one identity makes the current deposit exactly charge conserving", ORANGE, 21, fill=0.1)
        fit_box(cc, 11.4).move_to([0, -2.6, 0])
        self.at(340, FadeIn(cc, shift=UP * 0.1), run_time=0.8)
        # cue 341: class CardinalSpline wraps both families, vectorised with masks
        self.at(341, *self.wipe(keep=[header]), run_time=0.5)
        cs = code_block(["class CardinalSpline:", "    N(t, p)   # B-spline,        vectorised with masks",
                         "    F(t, p)   # antiderivative, vectorised with masks"], 20).move_to([0, 0.4, 0])
        self.play(FadeIn(cs, shift=UP * 0.15), run_time=0.8)
        mk = note("masks select, for every point, the unit interval it falls into", 21, GREY_B).move_to([0, -1.5, 0])
        self.play(FadeIn(mk), run_time=0.5)
        self.snap("splines")
        self.finish()


# ==========================================================================
# G14_2 -- layer 2: de Rham FEM, G and mass matrices   (cues 342-360)
# ==========================================================================
class G14_2(SyncedScene):
    AUDIO_START, AUDIO_END = START["G14_2"], END["G14_2"]

    def construct(self):
        header = hdr("Layer 2: The Discrete de Rham Complex in 1D", size=30)
        self.add(header)
        # cue 342: periodic grid of n_x cells of width h; V0 = degree p, V1 = degree p-1; everything lives in DeRhamFEM1D
        grid = VGroup(*[Line([-5.5 + k, 2.0, 0], [-5.5 + k, 2.3, 0], color=GREY_B) for k in range(12)], Line([-5.5, 2.05, 0], [5.5, 2.05, 0], color=GREY_B))
        gl = note("periodic grid: n_x cells of width h", 20, GREY_B).move_to([0, 2.45, 0])
        self.at(342, FadeIn(grid), FadeIn(gl), run_time=0.7)
        sp = VGroup(VGroup(tex(r"V_0", 34, BLUE_C), note("degree p splines", 21)).arrange(RIGHT, buff=0.3),
                    VGroup(tex(r"V_1", 34, TEAL), note("degree p-1 splines", 21)).arrange(RIGHT, buff=0.3)).arrange(DOWN, buff=0.3, aligned_edge=LEFT).move_to([-3.6, 0.6, 0])
        cl = code_block(["class DeRhamFEM1D:", "    # spaces, G, M0, M1, local evaluations"], 17).move_to([3.4, 0.6, 0])
        fit_box(cl, 5.6)
        self.frac(342, 0.4, FadeIn(sp), FadeIn(cl), run_time=0.9)
        # cue 343-344: derivative matrix G by the identity; normalise the one-form splines
        self.at(343, *out(grid, gl, sp, cl), run_time=0.5)
        idn = tex(r"\partial_x\Lambda^0_i=\Lambda^1_i-\Lambda^1_{i+1}", 44, YELLOW).move_to([0, 2.0, 0])
        self.play(Write(idn), run_time=1.4)
        n343 = note("differentiating a V₀ spline gives a difference of two neighbours (with the one-form splines normalised)", 19, GREY_B)
        fit_box(n343, 11.4).move_to([0, 1.2, 0])
        self.play(FadeIn(n343), run_time=0.5)
        # cue 344-347: periodic matrix: pure, sparse, every entry 0 or +-1, no mesh size
        PG = periodic_G(7, 0.5).move_to([-3.3, -1.3, 0])
        gtx = tex(r"\mathbb G=", 40, YELLOW).next_to(PG, LEFT, buff=0.3)
        self.at(344, FadeIn(PG), FadeIn(gtx), run_time=1.0)
        pr = VGroup(chip("pure integer matrix", GREEN, 20, fill=0.08), chip("every entry is 0 or ±1", GREEN, 20, fill=0.08),
                    chip("no mesh size, no approximation", GREEN, 20, fill=0.08)).arrange(DOWN, buff=0.25, aligned_edge=LEFT).move_to([3.2, -1.1, 0])
        self.at(346, FadeIn(pr[0], shift=LEFT * 0.2), FadeIn(pr[1], shift=LEFT * 0.2), run_time=0.8)
        self.at(347, FadeIn(pr[2], shift=LEFT * 0.2), run_time=0.7)
        # cue 348-350: in 1D, gradient and curl are the same matrix; complex property G 1 = 0; one-line unit test
        one = chip("in 1D  G = C:  one array serves both Gauss's law and Faraday's law", YELLOW, 21, fill=0.08)
        fit_box(one, 11.4).move_to([0, 2.0, 0])
        self.at(348, FadeOut(idn), FadeOut(n343), FadeIn(one, shift=UP * 0.1), run_time=0.8)
        cp = tex(r"\mathbb G\,\mathbf 1=0\qquad(\text{the derivative of a constant is zero})", 34, ORANGE).move_to([0, 1.0, 0])
        fit_box(cp, 8.0)
        self.at(349, Write(cp), run_time=1.6)
        ut = code_block(["assert np.allclose(G @ np.ones(n), 0)"], 20).move_to([3.4, -2.8, 0])
        self.at(350, FadeIn(ut, shift=UP * 0.1), run_time=0.7)
        # cue 351-354: mass matrices = Gram matrices; translation invariance -> circulant, banded
        self.at(351, *out(PG, gtx, pr, one, cp, ut), run_time=0.5)
        gm = tex(r"(\mathbb M_0)_{ij}=\int\Lambda^0_i\,\Lambda^0_j\,\dd x\qquad(\mathbb M_1\ \text{likewise})", 36, TEAL).move_to([0, 2.2, 0])
        fit_box(gm, 11.0)
        self.play(Write(gm), run_time=1.6)
        tr = note("on a uniform periodic grid every basis function is a translate of the same one", 21, GREY_B).move_to([0, 1.4, 0])
        self.at(352, FadeIn(tr), run_time=0.6)
        dep = tex(r"\text{entries depend only on the offset }(j-i)\bmod n_x", 28, YELLOW).move_to([0, 0.7, 0])
        self.at(353, FadeIn(dep, shift=UP * 0.1), run_time=0.6)
        # circulant banded picture
        nn = 8
        circ = VGroup()
        for r in range(nn):
            for c in range(nn):
                off = (c - r) % nn
                inband = off <= 2 or off >= nn - 2
                circ.add(Square(side_length=0.36, stroke_width=1.2, color=GREY_D, fill_color=TEAL if inband else GREY_E,
                                fill_opacity=0.45 if inband else 0.15).move_to([c * 0.36, -r * 0.36, 0]))
        circ.move_to([-3.9, -1.7, 0])
        cb = note("circulant and banded", 20, TEAL).next_to(circ, DOWN, buff=0.15)
        self.at(354, FadeIn(circ), FadeIn(cb), run_time=0.8)
        # cue 355: one row = autocorrelation of the spline
        ac = tex(r"m_k=\int N_p(t)\,N_p(t-k)\,\dd t", 34, YELLOW).move_to([2.6, -0.2, 0])
        fit_box(ac, 6.0)
        self.at(355, Write(ac), run_time=1.6)
        # cue 356: integer offset delta with d = p for M0, d = p-1 for M1, times the normalisation scale
        ts = np.linspace(-0.01, 8.0, 8000)
        rowvals = []
        for k in range(-3, 4):
            rowvals.append(float(np.sum(bspline(3, ts) * bspline(3, ts - k)) * (ts[1] - ts[0])))
        axb, gb = tick_axes([2.6, -2.0, 0], 4.8, 1.8, [-3.5, 3.5, 1], [0, 0.8, 1], None, None)
        bars = VGroup()
        for k, v in zip(range(-3, 4), rowvals):
            bars.add(Line(axb.c2p(k, 0), axb.c2p(k, v), color=ORANGE, stroke_width=8))
        rl = note("one row  (p = 3):  m_k  for  k = -3 ... 3", 18, GREY_B).next_to(axb, DOWN, buff=0.1)
        self.play(FadeIn(gb), Create(bars), FadeIn(rl), run_time=1.2)
        dd = tex(r"|k|\le d,\quad d=p\ (\mathbb M_0),\quad d=p-1\ (\mathbb M_1),\quad\times\text{ normalisation scale}", 24, GREY_A)
        fit_box(dd, 6.0).move_to([2.6, 0.25, 0])
        self.at(356, FadeIn(dd), run_time=0.6)
        # cue 357-358: integrand is piecewise polynomial of degree <= 2d: Gauss-Legendre per unit interval is exact
        self.at(357, *out(circ, cb, ac, gb, bars, rl, dd, gm, tr, dep), run_time=0.5)
        ig = tex(r"N_p(t)\,N_p(t-k)\ \ \text{is a piecewise polynomial of degree}\le 2d", 36, YELLOW).move_to([0, 2.0, 0])
        fit_box(ig, 11.4)
        self.play(Write(ig), run_time=1.6)
        gl2 = chip("Gauss-Legendre quadrature on each unit interval, with enough points, integrates it EXACTLY", GREEN, 21, fill=0.1)
        fit_box(gl2, 11.4).move_to([0, 0.9, 0])
        self.frac(357, 0.5, FadeIn(gl2, shift=UP * 0.1), run_time=0.7)
        ex = note("once again an exact entry, with no approximation error", 22, ORANGE).move_to([0, -0.1, 0])
        self.at(358, FadeIn(ex), run_time=0.6)
        # cue 359-360: mass_matrix builds both; circulant -> cheap M^-1: banded solvers or FFT diagonalisation
        mm = code_block(["M0, M1 = fem.mass_matrix()      # both, built this way"], 19).move_to([0, -1.1, 0])
        self.at(359, FadeIn(mm, shift=UP * 0.1), run_time=0.7)
        inv = VGroup(chip("banded solver", TEAL, 22, fill=0.08), chip("FFT: circulant matrices are diagonalised by the DFT", GREEN_C, 20, fill=0.08)).arrange(RIGHT, buff=0.5).move_to([0, -2.3, 0])
        fit_box(inv, 11.6)
        ic = note("circulant, so applying M⁻¹ is cheap:", 21, YELLOW).move_to([0, -1.75, 0])
        self.at(360, FadeIn(ic), FadeIn(inv, shift=UP * 0.1), run_time=0.9)
        self.snap("mass")
        self.finish()


# ==========================================================================
# G14_3 -- layer 3: solver state, Poisson initialisation   (cues 361-372)
# ==========================================================================
class G14_3(SyncedScene):
    AUDIO_START, AUDIO_END = START["G14_3"], END["G14_3"]

    def construct(self):
        header = hdr("Layer 3: The Solver", size=34)
        self.add(header)
        # cue 361-363: class VlasovMaxwell1D2V holds the full state: particles and three coefficient vectors
        cl = code_block(["class VlasovMaxwell1D2V:"], 20, BLUE_C).move_to([-3.6, 2.2, 0])
        pa =VGroup(mono("x", 22, BLUE_C), mono("v1", 22, BLUE_C), mono("v2", 22, BLUE_C), mono("w", 22, BLUE_C)).arrange(RIGHT, buff=0.5)
        pbox = VGroup(RoundedRectangle(corner_radius=0.1, width=pa.width + 0.6, height=0.8, color=BLUE_C), pa)
        pa.move_to(pbox[0])
        pbox.move_to([-3.6, 0.9, 0])
        pl = note("particle arrays", 19, BLUE_C).next_to(pbox, DOWN, buff=0.1)
        self.at(361, FadeIn(cl), FadeIn(pbox), FadeIn(pl), run_time=0.8)
        fb = VGroup(chip("e1  ∈  V₁", RED_C, 22), chip("e2  ∈  V₀", RED_C, 22), chip("b  ∈  V₁", GREEN_C, 22)).arrange(RIGHT, buff=0.3).move_to([3.0, 0.9, 0])
        fit_box(fb, 6.4)
        fl = note("three field coefficient vectors", 19, RED_C).next_to(fb, DOWN, buff=0.1)
        self.at(362, FadeIn(fb, shift=LEFT * 0.2), FadeIn(fl), run_time=0.9)
        # cue 364: initial e1 satisfies the weak Gauss's law: project particle charge onto V0, subtract uniform background
        ga = tex(r"\mathbb G^{\top}\mathbb M_1\,\mathsf e_1=-\big(\boldsymbol\rho-\bar{\boldsymbol\rho}\big)", 42, ORANGE).move_to([0, -0.9, 0])
        self.at(364, Write(ga), run_time=2.0)
        gn = note("particle charge projected onto the V₀ test functions;  the uniform neutralising background is subtracted", 19, GREY_B)
        fit_box(gn, 11.4).move_to([0, -1.7, 0])
        self.play(FadeIn(gn), run_time=0.5)
        # cue 365-367: G^T M1 is singular: e1 fixed only up to a constant -> zero-mean gauge, least squares, minimum norm
        sg = chip("Gᵀ M₁ is singular:  e₁ is fixed only up to a constant", RED, 22, fill=0.08).move_to([-3.3, -2.6, 0])
        fit_box(sg, 6.0)
        self.at(365, FadeIn(sg, shift=UP * 0.1), run_time=0.7)
        gg = note("a uniform field has zero divergence", 19, GREY_B).next_to(sg, DOWN, buff=0.15)
        self.play(FadeIn(gg), run_time=0.4)
        zm = chip("zero-mean gauge:  solve in the least-squares sense,\nreturn the minimum-norm solution", GREEN, 20, fill=0.08)
        fit_box(zm, 6.0).move_to([3.3, -2.6, 0])
        self.at(366, FadeIn(zm, shift=UP * 0.1), run_time=0.8)
        # cue 368-369: gauss_residual recomputes the same quantity later, with the current particle positions
        self.at(368, *out(pbox, pl, fb, fl, ga, gn, sg, gg, zm, cl), run_time=0.5)
        gr = code_block(["res = G.T @ M1 @ e1 + rho(x_now) - rho_background"], 20).move_to([0, 2.0, 0])
        self.play(FadeIn(gr, shift=UP * 0.1), run_time=0.7)
        n368 = note("gauss_residual: the same quantity, recomputed with the current particle positions", 20, GREY_B)
        fit_box(n368, 11.4).move_to([0, 1.1, 0])
        self.play(FadeIn(n368), run_time=0.5)
        ax, g = tick_axes([-2.6, -1.3, 0], 5.2, 2.0, [0, 10, 5], [0, 1, 1], r"t", r"\text{Gauss residual}", 22)
        flat = ax.plot(lambda t: 0.06, x_range=[0, 10], color=GREEN, stroke_width=5)
        sc = note("schematic", 16, GREY_B).next_to(ax, DOWN, buff=0.1)
        self.at(369, FadeIn(g), Create(flat), FadeIn(sc), run_time=1.4)
        rd = chip("charge conservation check:\nmust stay at the round-off level\nfor the whole run", GREEN, 22, fill=0.1).move_to([3.6, -1.3, 0])
        self.play(FadeIn(rd, shift=LEFT * 0.2), run_time=0.7)
        # cue 370: gather E1, B3, E2 to the particles with the sparse local evaluation
        self.at(370, *out(gr, n368, g, flat, sc, rd), run_time=0.5)
        gt = code_block(["E1_p, E2_p, B3_p = gather(x)     # sparse, local B-spline evaluation"], 19).move_to([0, 2.0, 0])
        self.play(FadeIn(gt, shift=UP * 0.1), run_time=0.7)
        # cue 371: substep: straight-line motion -> change of variable -> closed-form space integral with F_i
        dp = tex(r"\Delta t\,j_{1,i}=\sum_aq_aw_a\int_0^{\Delta t}\Lambda^1_i\big(x_a+v_{1a}s\big)\,v_{1a}\,\dd s=\sum_aq_aw_a\Big[F_i(x_a')-F_i(x_a)\Big]", 32, TEAL).move_to([0, 0.6, 0])
        fit_box(dp, 11.6)
        self.at(371, Write(dp), run_time=3.2)
        n371 = note("each particle moves along a straight line:  a change of variable turns the time integral into a space integral,  done in closed form", 18, GREY_B)
        fit_box(n371, 11.6).move_to([0, -0.4, 0])
        self.play(FadeIn(n371), run_time=0.5)
        fi = note("F_i = antiderivative of the i-th one-form spline (unit-integral normalisation)", 19, ORANGE).move_to([0, -1.2, 0])
        self.play(FadeIn(fi), run_time=0.5)
        # cue 372: normalise the 1-form spline without 1/h and the same formula needs an explicit factor of h: a convention issue
        cv = chip("normalise the one-form spline WITHOUT 1/h  ->  the same formula needs an explicit factor h", YELLOW, 20, fill=0.08)
        fit_box(cv, 11.6).move_to([0, -2.2, 0])
        self.at(372, FadeIn(cv, shift=UP * 0.1), run_time=0.8)
        cv2 = note("just a convention issue: check which one your code uses", 20, GREY_B).move_to([0, -3.0, 0])
        self.play(FadeIn(cv2), run_time=0.5)
        self.snap("solver")
        self.finish()


# ==========================================================================
# G14_4 -- exact deposit, J2, the Maxwell block   (cues 373-384)
# ==========================================================================
class G14_4(SyncedScene):
    AUDIO_START, AUDIO_END = START["G14_4"], END["G14_4"]

    def construct(self):
        header = hdr("Layer 3: The Solver (Maxwell Updates)", size=32)
        self.add(header)
        # cue 373-375: E1 is updated from the weak Ampere law; only a solve with M1 is needed
        a1 = tex(r"\mathbb M_1\,\mathsf e_1^{\,n+1}=\mathbb M_1\,\mathsf e_1^{\,n}-\Delta t\,\mathsf j_1", 44, RED_C).move_to([0, 1.8, 0])
        n373 = note("the electric field is updated from the weak form of Ampere's law", 21, GREY_B).move_to([0, 2.4, 0])
        self.at(373, FadeIn(n373), Write(a1), run_time=2.0)
        sv = code_block(["e1 -= solve(M1, dt * j1)     # deposit_E1_update"], 20).move_to([0, 0.9, 0])
        self.at(375, FadeIn(sv, shift=UP * 0.1), run_time=0.7)
        n375 = note("we only need to solve with M₁", 20, ORANGE).next_to(sv, DOWN, buff=0.15)
        self.play(FadeIn(n375), run_time=0.4)
        # cue 376: apply G^T to the deposit: G turns a difference of one-splines into a zero-form spline; telescopes
        tl = tex(r"\mathbb G^{\top}\mathsf j\ \Rightarrow\ \Big(\mathbb G^{\top}\mathsf j\Big)_k\,\Delta t=\sum_aq_aw_a\Big[\underbrace{F_k-F_{k+1}}_{\Lambda^0_k}\Big]_{x_a}^{x_a'}=\Delta\rho_k", 34, TEAL).move_to([0, -0.7, 0])
        fit_box(tl, 11.4)
        self.at(376, Write(tl), run_time=3.0)
        n376 = note("the combination telescopes: precisely the change of the deposited charge", 20, GREY_B).move_to([0, -1.6, 0])
        self.play(FadeIn(n376), run_time=0.5)
        # cue 377: discrete continuity satisfied by construction for any particle displacement
        ct = chip("discrete continuity holds BY CONSTRUCTION, for any particle displacement", GREEN, 24, fill=0.1)
        fit_box(ct, 11.4).move_to([0, -2.6, 0])
        self.at(377, FadeIn(ct, shift=UP * 0.15), run_time=0.8)
        # cue 378-379: deposit J2 as an ordinary moment on V0 at the midpoint position; no continuity constraint
        self.at(378, *out(a1, n373, sv, n375, tl, n376, ct), run_time=0.5)
        j2 = tex(r"(j_2)_i=\sum_aq_aw_a\,v_{2a}\,\Lambda^0_i\big(x_a^{\rm mid}\big)", 44, GREEN_C).move_to([0, 1.8, 0])
        self.play(Write(j2), run_time=1.8)
        jn = note("a perfectly ordinary moment deposition of J₂ onto V₀, at the midpoint position", 21, GREY_B).move_to([0, 0.8, 0])
        self.play(FadeIn(jn), run_time=0.5)
        nc = chip("no continuity constraint applies here:  v₂ is not the time derivative of a position coordinate,\nso evaluating at a position is enough", ORANGE, 20, fill=0.08)
        fit_box(nc, 11.4).move_to([0, -0.4, 0])
        self.at(379, FadeIn(nc, shift=UP * 0.1), run_time=0.8)
        # cue 380: the remaining fields E2 and B obey the same pair of equations as in the 1D2V section
        self.at(380, *out(j2, jn, nc), run_time=0.5)
        sys_ = VGroup(tex(r"\mathbb M_0\,\dot{\mathsf e}_2=\mathbb G^{\top}\mathbb M_1\,\mathsf b-\mathsf j_2", 40, C_CURL),
                      tex(r"\dot{\mathsf b}=-\mathbb G\,\mathsf e_2", 40, C_CURL)).arrange(DOWN, buff=0.4).move_to([0, 1.7, 0])
        self.play(LaggedStart(*[Write(s_) for s_ in sys_], lag_ratio=0.4), run_time=2.4)
        # cue 381-382: advance with the implicit midpoint rule: a linear block system, assembled once, solved every step
        im = tex(r"\begin{pmatrix}\mathbb M_0&-\tfrac{\Delta t}{2}\mathbb G^{\top}\mathbb M_1\\ \tfrac{\Delta t}{2}\mathbb G&\mathbb I\end{pmatrix}\begin{pmatrix}\mathsf e_2^{n+1}\\ \mathsf b^{n+1}\end{pmatrix}=\begin{pmatrix}\mathbb M_0&\tfrac{\Delta t}{2}\mathbb G^{\top}\mathbb M_1\\ -\tfrac{\Delta t}{2}\mathbb G&\mathbb I\end{pmatrix}\begin{pmatrix}\mathsf e_2^{n}\\ \mathsf b^{n}\end{pmatrix}-\Delta t\begin{pmatrix}\mathsf j_2\\ 0\end{pmatrix}", 24)
        fit_box(im, 11.8).move_to([0, -0.2, 0])
        self.at(381, Write(im), run_time=3.0)
        asm = chip("assemble the matrix once;  solve at every step", ORANGE, 22, fill=0.1).move_to([0, -1.9, 0])
        self.at(382, FadeIn(asm, shift=UP * 0.1), run_time=0.7)
        # cue 383: unconditionally stable; the homogeneous part conserves field energy exactly
        st = VGroup(chip("unconditionally stable", GREEN, 22, fill=0.1), chip("homogeneous part: conserves the field energy EXACTLY", GREEN, 22, fill=0.1)).arrange(RIGHT, buff=0.4).move_to([0, -2.9, 0])
        fit_box(st, 11.8)
        self.at(383, FadeIn(st, shift=UP * 0.1), run_time=0.9)
        # cue 384: A skew-symmetric w.r.t. the energy inner product; midpoint maps skew operators to norm-preserving ones
        self.at(384, *out(sys_, im, asm, st), run_time=0.5)
        sk = tex(r"\dot{\mathsf y}=\mathbb A\,\mathsf y,\qquad\mathbb A\ \text{skew-symmetric w.r.t. the energy inner product}", 34, YELLOW).move_to([0, 1.7, 0])
        fit_box(sk, 11.4)
        self.play(Write(sk), run_time=1.6)
        ca = tex(r"\mathsf y^{n+1}=\Big(\mathbb I-\tfrac{\Delta t}{2}\mathbb A\Big)^{-1}\Big(\mathbb I+\tfrac{\Delta t}{2}\mathbb A\Big)\mathsf y^{n}", 38, TEAL).move_to([0, 0.4, 0])
        fit_box(ca, 11.0)
        self.play(Write(ca), run_time=1.8)
        np_ = chip("the midpoint rule maps a skew operator to a norm-preserving one  ->  the field energy is conserved", GREEN, 20, fill=0.1)
        fit_box(np_, 11.6).move_to([0, -1.1, 0])
        self.play(FadeIn(np_, shift=UP * 0.1), run_time=0.8)
        self.snap("maxwellblock")
        self.finish()


# ==========================================================================
# G14_5 -- layer 4: the time step, goodbye   (cues 385-390)
# ==========================================================================
class G14_5(SyncedScene):
    AUDIO_START, AUDIO_END = START["G14_5"], END["G14_5"]

    def construct(self):
        header = hdr("Layer 4: The Time Step", size=34)
        self.add(header)
        # cue 385: Hamiltonian splitting organises the time step
        n385 = note("a Hamiltonian splitting organises one time step:  every stage is an exact sub-flow", 22, YELLOW)
        fit_box(n385, 11.4).move_to([0, 2.35, 0])
        self.at(385, FadeIn(n385), run_time=0.7)
        steps = [
            ("1", "gather  E₁, E₂, B₃  at the particles", BLUE_C),
            ("2", "push  v₁, v₂  with a Boris step:  half electric kick,  exact magnetic rotation,  half kick", RED_C),
            ("3", "advance the positions linearly", GREEN_C),
            ("4", "update  E₁  with the exact line-integral deposit", TEAL),
            ("5", "deposit  J₂  at the midpoint position", ORANGE),
            ("6", "advance  E₂  and  B  with the Crank-Nicolson Maxwell solver", PURPLE_B),
        ]
        rows = VGroup()
        for k, (n_, t_, c_) in enumerate(steps):
            dot = Circle(radius=0.25, color=c_, stroke_width=3)
            nn = Text(n_, font_size=22, color=c_).move_to(dot)
            tt = Text(t_, font_size=21, color=FG)
            fit_box(tt, 10.0)
            rows.add(VGroup(VGroup(dot, nn), tt).arrange(RIGHT, buff=0.3))
        rows.arrange(DOWN, buff=0.34, aligned_edge=LEFT).move_to([-0.3, -0.2, 0])
        # cue 386: gather and push velocities with a Boris step
        self.at(386, FadeIn(rows[0], shift=RIGHT * 0.2), run_time=0.6)
        self.frac(386, 0.35, FadeIn(rows[1], shift=RIGHT * 0.2), run_time=0.6)
        # cue 387: it solves dv1/dt and dv2/dt
        eq = tex(r"\dot v_1=\tfrac{q}{m}\big(E_1+v_2B_3\big),\qquad\dot v_2=\tfrac{q}{m}\big(E_2-v_1B_3\big)", 30, GREY_A)
        fit_box(eq, 9.6).next_to(rows[1], DOWN, buff=0.12).align_to(rows[1], LEFT).shift(RIGHT * 0.6)
        self.at(387, FadeIn(eq, shift=UP * 0.1), run_time=0.7)
        # cue 388: advance x linearly
        self.at(388, FadeOut(eq), FadeIn(rows[2], shift=RIGHT * 0.2), run_time=0.6)
        # cue 389: E1 exact deposit, J2 at midpoint, E2 and B Crank-Nicolson
        self.at(389, FadeIn(rows[3], shift=RIGHT * 0.2), run_time=0.6)
        self.frac(389, 0.4, FadeIn(rows[4], shift=RIGHT * 0.2), run_time=0.6)
        self.frac(389, 0.7, FadeIn(rows[5], shift=RIGHT * 0.2), run_time=0.6)
        lp = CurvedArrow(rows[5].get_right() + RIGHT * 0.2, rows[0].get_right() + RIGHT * 0.2, angle=TAU / 3.2, color=YELLOW)
        lt = note("repeat", 20, YELLOW).next_to(lp, RIGHT, buff=0.1)
        self.play(Create(lp), FadeIn(lt), run_time=0.9)
        gl = chip("Gauss's law and ∇·B = 0 hold to machine precision at every step", GREEN, 22, fill=0.1)
        fit_box(gl, 11.4).move_to([0, -2.9, 0])
        self.play(FadeIn(gl, shift=UP * 0.1), run_time=0.8)
        # cue 390: thank you
        ty = Text("Thank you all for watching", font_size=44, color=YELLOW).move_to([0, 0.7, 0])
        sb = note("GEMPIC:  Geometric ElectroMagnetic Particle-In-Cell Methods\nKraus, Kormann, Morrison, Sonnendrucker", 22, GREY_B).move_to([0, -0.5, 0])
        self.at(390, *self.wipe(keep=[header]), FadeIn(ty, shift=UP * 0.15), run_time=0.6)
        self.play(FadeIn(sb), run_time=0.4)
        self.snap("end")
        self.finish()


# --------------------------------------------------------------------------
# Convenience: `python3 gempic_scenes.py` lists the scenes and their audio slices
# --------------------------------------------------------------------------
if __name__ == "__main__":
    print(f"theme: {THEME}   cues: {len(CUES)}   narration: {TOTAL_DURATION:.1f}s")
    for n in ALL_SCENES:
        print(f"{n:6s} {START[n]:8.2f} -> {END[n]:8.2f}   ({END[n]-START[n]:6.2f}s)")