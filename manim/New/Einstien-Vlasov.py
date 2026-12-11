"""
einstein_vlasov_scenes.py
================================================================================
Manim animation for "Introduction to 3+1 Einstein-Vlasov Systems: Derivation and
Numerics", synchronized to the narration track (Einstein-Vlasov.srt).

Render one scene at a time (each clip starts at self.time == 0):

    python3 -m manim -pqh einstein_vlasov_scenes.py S0
    ...   or render everything:   for s in $(python3 einstein_vlasov_scenes.py); do
                                      python3 -m manim -qh einstein_vlasov_scenes.py $s; done

Scene map (script section -> scene -> narration cues in Einstein-Vlasov.srt)
    S0     title, collisionless matter in astrophysics     cues   1-  3
    S1     fluids fail -> kinetic -> Vlasov -> Einstein-V   cues   4- 15
    S2     Scope (what is / is not included, m = 0)         cues  16- 23
    S3     numerical side, prerequisites, GECo, torus joke  cues  24- 28
    S4     Notation                                         cues  29- 40
    S5     particles and the mass shell                     cues  41- 51
    S6     Hamiltonian view                                 cues  52- 56
    S7     coordinates on the shell (p_i)                   cues  57- 62
    S8     the distribution function                        cues  63- 67
    S9     Liouville vector field                           cues  68- 75
    S10    the 3+1 form (x-dot, p-dot)                      cues  76- 87
    S11    conserved quantities, Killing vectors            cues  88- 90
    S12    Vlasov equation, conservative form               cues  91- 97
    S13    method of characteristics, invariants, Jeans     cues  98-106
    S14    stress-energy tensor as a moment of f            cues 107-115
    S15    3+1 projections: rho, j_i, S_ij                  cues 116-124
    S16    positivity, conservation, consistency            cues 125-136
    S17    the complete Einstein-Vlasov system              cues 137-144
    S18    anatomy of a time step                           cues 145-149
    S19    counting: N^3 versus N^6                         cues 150-155
    S20    well-posedness and initial data                  cues 156-163
    S21    symmetry reduction                               cues 164-172
    S22    particle methods                                 cues 173-180
    S22_1  Eulerian and semi-Lagrangian methods             cues 181-185
    S23    facts that constrain the numerics                cues 186-193
    S24    the torus                                        cues 194-196

--------------------------------------------------------------------------
AUDIO SYNC  (identical machinery to kerr_bssn_scenes.py)
--------------------------------------------------------------------------
* Every scene has AUDIO_START / AUDIO_END = the absolute narration time at which
  the clip begins / ends in the final video.  Clips are laid end to end.
* self.sync(t) waits until the clip's own clock equals narration time t.
  self.at(n, *anims) = "sync to the START of cue n, then play".
* self.finish() fades the scene out before AUDIO_END and syncs to AUDIO_END, so
  every rendered clip is exactly as long as its slice of audio.
* If an animation overruns its slot, tear_down() prints a "late beats" report:
      [sync] S3: clip 116.97s / audio 116.96s | late beats: cue 48 (+0.35s)
  Fix a late beat by shortening a run_time or moving the cue earlier.

Debug aid: SNAP=1 makes every self.snap("name") write snaps/<scene>_<name>.png.

Theme: uses your emacs_theme module when importable; otherwise a small
look-alike fallback is defined so the file still renders.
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

    class Packages:
        def __init__(self):
            t = TexTemplate()
            t.add_to_preamble(r"\usepackage{amsmath,amssymb}")
            self.tex_template = t

# --------------------------------------------------------------------------
# Layout constants (clear of the chrome bars)
# --------------------------------------------------------------------------
TOP_Y = config.frame_height / 2 - 0.9
BOT_Y = -config.frame_height / 2 + 0.75
LEFT_X = -config.frame_width / 2 + 0.8
RIGHT_X = config.frame_width / 2 - 0.8
CONTENT_MAX_WIDTH = RIGHT_X - LEFT_X - 0.4

pack = Packages()
MathTex.set_default(tex_template=pack.tex_template)
Tex.set_default(tex_template=pack.tex_template)

# --------------------------------------------------------------------------
# Narration timing
# --------------------------------------------------------------------------
Cue = namedtuple("Cue", "start end text")
SRT_NAME = "Einstein-Vlasov.srt"


def _find_srt():
    cands = [os.environ.get("EV_SRT")]
    try:
        cands.append(Path(__file__).with_name(SRT_NAME))
    except NameError:
        pass
    cands += [Path.cwd() / SRT_NAME, Path("~/Music/" + SRT_NAME).expanduser(),
              Path("/mnt/user-data/uploads/" + SRT_NAME)]
    for c in cands:
        if c and Path(c).exists():
            return Path(c)
    raise FileNotFoundError(f"{SRT_NAME} not found (set EV_SRT=/path/to/file)")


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
# start of the next scene's first cue (S0 starts at t = 0).
PLAN = [("S0", 1), ("S1", 4), ("S2", 16), ("S3", 24), ("S4", 29), ("S5", 41),
        ("S6", 52), ("S7", 57), ("S8", 63), ("S9", 68), ("S10", 76), ("S11", 88),
        ("S12", 91), ("S13", 98), ("S14", 107), ("S15", 116), ("S16", 125),
        ("S17", 137), ("S18", 145), ("S19", 150), ("S20", 156), ("S21", 164),
        ("S22", 173), ("S22_1", 181), ("S23", 186), ("S24", 194)]
START, END = {}, {}
for _i, (_n, _c) in enumerate(PLAN):
    START[_n] = 0.0 if _i == 0 else CUES[_c].start
for _i, (_n, _c) in enumerate(PLAN):
    END[_n] = START[PLAN[_i + 1][0]] if _i + 1 < len(PLAN) else TOTAL_DURATION
ALL_SCENES = [n for n, _ in PLAN]


def chrome_for(position, tab="einstein_vlasov.tex"):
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

    def finish(self, fade=0.4, keep=()):
        """Fade everything out except persistent chrome and `keep`."""
        t_end = self.AUDIO_END
        self.sync(t_end - fade - 0.05)
        objs = [m for m in self.mobjects if m not in self._persist and m not in keep]
        if objs:
            self.play(FadeOut(*objs), run_time=fade)
        self.sync(t_end)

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


def note(text, size=20, color=GREY_B, **kw):
    return Text(text, font_size=size, color=color, line_spacing=0.9, **kw)


def tex(s, size=34, color=None, **kw):
    m = MathTex(s, font_size=size, **kw)
    if color is not None:
        m.set_color(color)
    return m


def texm(*parts, size=34, color=None):
    """Multi-part MathTex: each part becomes a submobject (for per-term highlighting)."""
    m = MathTex(*parts, font_size=size)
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


def make_colormap(stops):
    """stops: list of hex colours -> function f(x in [0,1]) -> uint8 RGB."""
    rgb = [np.array(color_to_rgb(s)) for s in stops]

    def f(x):
        x = float(np.clip(x, 0, 1)) * (len(rgb) - 1)
        i = min(int(x), len(rgb) - 2)
        return (255 * ((1 - (x - i)) * rgb[i] + (x - i) * rgb[i + 1])).astype(np.uint8)
    return f


CMAP = make_colormap(["#1b2a6b", "#2a7fb8", "#2fc4a7", "#f3e04a", "#fff6c8"])


def cmap_color(x):
    r, g, b = (CMAP(x) / 255.0).tolist()
    return ManimColor.from_rgb((r, g, b))


def mark(kind="ok", size=34):
    return tex(r"\checkmark", size, TEAL) if kind == "ok" else tex(r"\times", size, RED)


def row(tex_str, label, size=28, lab_size=18, color=None, lab_color=GREY_B):
    t = tex(tex_str, size, color)
    l = note(label, lab_size, lab_color)
    return VGroup(t, l).arrange(RIGHT, buff=0.4, aligned_edge=DOWN)


# --------------------------------------------------------------------------
# Phase-space / geometry helpers shared by several scenes
# --------------------------------------------------------------------------
def phase_axes(w=4.2, h=3.2, xl="x", pl="p", xr=(-2, 2), yr=(-2, 2)):
    ax = Axes(x_range=[xr[0], xr[1], 1], y_range=[yr[0], yr[1], 1], x_length=w,
              y_length=h, tips=False, axis_config={"stroke_width": 2, "color": GREY_B,
                                                   "include_ticks": False})
    lx = tex(xl, 26, GREY_B).next_to(ax.x_axis, RIGHT, buff=0.1)
    lp = tex(pl, 26, GREY_B).next_to(ax.y_axis, UP, buff=0.1)
    return VGroup(ax, lx, lp)


def blob_points(n=70, seed=1, center=(0.0, 0.0), sx=0.45, sp=0.45):
    """Gaussian blob of (x, p) points + their f values (higher in the core)."""
    rng = np.random.default_rng(seed)
    pts = rng.normal(size=(n, 2)) * [sx, sp] + np.array(center)
    f = np.exp(-0.5 * (((pts[:, 0] - center[0]) / sx) ** 2
                       + ((pts[:, 1] - center[1]) / sp) ** 2))
    return pts, f


def torus_wire(R=1.6, r=0.6, tilt=1.0, nu=14, nv=8, color=TEAL, stroke=1.6):
    """Wireframe of a torus projected to the screen (rotate about x by `tilt`)."""
    def proj(u, v):
        X = (R + r * math.cos(v)) * math.cos(u)
        Y = (R + r * math.cos(v)) * math.sin(u)
        Z = r * math.sin(v)
        return np.array([X, Y * math.sin(tilt) + Z * math.cos(tilt), 0.0])
    g = VGroup()
    for k in range(nv):
        v = TAU * k / nv
        g.add(ParametricFunction(lambda u, v=v: proj(u, v), t_range=[0, TAU],
                                 color=color, stroke_width=stroke))
    for k in range(nu):
        u = TAU * k / nu
        g.add(ParametricFunction(lambda v, u=u: proj(u, v), t_range=[0, TAU],
                                 color=color, stroke_width=stroke, stroke_opacity=0.6))
    return g


def ev_system_cov():
    return VGroup(
        tex(r"G_{\mu\nu}=8\pi\,T_{\mu\nu}", 38),
        tex(r"\mathbf{L}[f]=0", 38),
        tex(r"T^{\mu\nu}=\int f\,p^\mu p^\nu\,d\mu_p", 38),
    ).arrange(DOWN, buff=0.4, aligned_edge=LEFT)



def table(rows, x0, y0, colw, gap=0.55, size=24, lsize=16, lab_color=GREY_B):
    """Rows of (latex, label): latex left-aligned at x0, label at x0 + colw."""
    out = []
    for k, (s, lab) in enumerate(rows):
        t = tex(s, size)
        l = note(lab, lsize, lab_color)
        t.move_to([x0, y0 - k * gap, 0], aligned_edge=LEFT)
        l.move_to([x0 + colw, y0 - k * gap, 0], aligned_edge=LEFT)
        out.append(VGroup(t, l))
    return out


# ==========================================================================
# S0 -- title + collisionless matter in astrophysics  (cues 1-3)
# ==========================================================================
class S0(SyncedScene):
    AUDIO_START, AUDIO_END = START["S0"], END["S0"]
    STARS = (60, 2)

    def construct(self):
        title = code_line([("* ", FG_DIM),
                           ("Introduction to 3+1 Einstein-Vlasov Systems", FG)], font_size=28)
        fit_width(title)
        title.to_edge(UP, buff=1.0).to_edge(LEFT, buff=0.8)
        sub = code_line([("** ", FG_DIM), ("Derivation and Numerics", FG_DIM)], font_size=24)
        sub.next_to(title, DOWN, buff=0.25, aligned_edge=LEFT).shift(RIGHT * 0.35)
        # cue 1: "In astrophysics a great deal of the gravitating matter ... can be
        # approximated as collisionless"
        self.at(1, Write(title), run_time=1.0)
        self.play(FadeIn(sub), run_time=0.5)

        c = np.array([3.4, -0.8, 0.0])
        rng = np.random.default_rng(4)
        cloud = VGroup()
        for _ in range(80):
            r = abs(rng.normal(0, 1.15)) + 0.25
            t = rng.uniform(0, TAU)
            d = Dot(c + r * np.array([math.cos(t), math.sin(t), 0]), radius=0.035,
                    color=interpolate_color(BLUE_C, WHITE, float(rng.uniform(0, 0.5))))
            d.omega = 1.3 / r
            d.add_updater(lambda m, dt: m.rotate(dt * m.omega, about_point=c))
            cloud.add(d)
        self.sync(CUES[1].start + 3.0)
        self.play(FadeIn(cloud), run_time=1.2)
        coll = note("collisionless: particles never bump into each other", 22, TEAL)
        coll.next_to(sub, DOWN, buff=0.7, aligned_edge=LEFT)
        self.play(FadeIn(coll), run_time=0.6)

        # cue 2: examples; mean free path longer than the system
        ex = VGroup(chip("dark matter halos", BLUE, 22),
                    chip("globular clusters", TEAL, 22),
                    chip("stars orbiting a supermassive black hole", ORANGE, 22)
                    ).arrange(DOWN, aligned_edge=LEFT, buff=0.3)
        ex.next_to(coll, DOWN, buff=0.5, aligned_edge=LEFT)
        self.at(2, FadeIn(ex[0], shift=RIGHT * 0.2), run_time=0.5)
        self.sync(CUES[2].start + 3.6)
        self.play(FadeIn(ex[1], shift=RIGHT * 0.2), run_time=0.5)
        self.sync(CUES[2].start + 7.0)
        smbh = Dot(c, radius=0.16, color=WHITE).set_fill(BLACK, 1)
        self.play(FadeIn(ex[2], shift=RIGHT * 0.2), FadeIn(smbh), run_time=0.5)
        mfp = tex(r"\ell_{\rm mfp}\;>\;L_{\rm system}", 40, YELLOW)
        mfp.next_to(ex, DOWN, buff=0.6, aligned_edge=LEFT)
        self.sync(CUES[2].start + 10.5)
        self.play(Write(mfp), run_time=1.0)
        self.snap("examples")

        # cue 3: stream along geodesics, pulled by the field they generate
        orbits = VGroup(*[Circle(radius=r, color=GREY_B, stroke_width=1, stroke_opacity=0.4)
                          .move_to(c) for r in (0.7, 1.3, 1.9, 2.5)])
        pull = VGroup(*[Arrow(c + 2.9 * np.array([math.cos(t), math.sin(t), 0]),
                              c + 2.35 * np.array([math.cos(t), math.sin(t), 0]),
                              buff=0, color=ORANGE, stroke_width=3,
                              max_tip_length_to_length_ratio=0.5)
                        for t in np.linspace(0, TAU, 8, endpoint=False)])
        gl = note("each particle follows a geodesic", 20, WHITE).move_to(c + [0, 3.15, 0])
        gf = note("pulled by the field they generate collectively", 20, ORANGE).move_to(c + [0, -3.05, 0])
        self.at(3, Create(orbits), FadeIn(gl), run_time=1.0)
        self.play(LaggedStart(*[GrowArrow(a) for a in pull], lag_ratio=0.08), FadeIn(gf),
                  run_time=1.4)
        self.snap("geodesics")
        self.finish()


# ==========================================================================
# S1 -- fluids fail, kinetic theory, Vlasov, Einstein-Vlasov   (cues 4-15)
# ==========================================================================
class S1(SyncedScene):
    AUDIO_START, AUDIO_END = START["S1"], END["S1"]
    STARS = (50, 5)

    def construct(self):
        header = hdr("Introduction")
        # cue 4: fluid descriptions throw away exactly the information that matters
        c = np.array([-3.4, -0.5, 0.0])
        rng = np.random.default_rng(11)
        angs = np.linspace(0.2, TAU + 0.2, 9, endpoint=False)
        arrs = VGroup(*[Arrow(c, c + float(rng.uniform(0.8, 1.9)) * np.array([math.cos(a), math.sin(a), 0]),
                              buff=0.05, color=[BLUE_C, TEAL, ORANGE][i % 3], stroke_width=3,
                              max_tip_length_to_length_ratio=0.22) for i, a in enumerate(angs)])
        pt = Dot(c, radius=0.09, color=WHITE)
        lab = note("one point in space,\nmany different momenta", 20, WHITE).move_to(c + [0, -2.4, 0])
        self.at(4, Write(header), run_time=0.6)
        self.play(FadeIn(pt), LaggedStart(*[GrowArrow(a) for a in arrs], lag_ratio=0.1),
                  FadeIn(lab), run_time=1.6)
        fl = note("a fluid keeps only a few fields per point\n(ρ, v, P)  -  this information is thrown away", 20, RED)
        fl.next_to(header, DOWN, buff=0.5, aligned_edge=LEFT)
        self.sync(CUES[4].start + 5.0)
        self.play(FadeIn(fl), run_time=0.6)

        # cue 5: anisotropic pressure, no equation of state closes it
        el = Ellipse(width=3.4, height=1.3, color=ORANGE, stroke_width=4).move_to([3.4, 0.2, 0])
        el_ar = VGroup(Arrow(el.get_center(), el.get_center() + RIGHT * 1.7, buff=0, color=ORANGE, stroke_width=3),
                       Arrow(el.get_center(), el.get_center() + UP * 0.65, buff=0, color=ORANGE, stroke_width=3))
        pij = tex(r"P_{ij}\neq P\,\delta_{ij}", 38, ORANGE).next_to(el, DOWN, buff=0.4)
        eos = tex(r"P=P(\rho)\;?", 38, GREY_B).next_to(pij, DOWN, buff=0.4)
        cross = Cross(eos, stroke_color=RED, stroke_width=5)
        self.at(5, Create(el), FadeIn(el_ar), Write(pij), run_time=1.0)
        self.play(FadeIn(eos), run_time=0.4)
        self.play(Create(cross), run_time=0.5)
        note5 = note("anisotropic pressure cannot be closed by an equation of state", 18, RED)
        note5.next_to(cross, DOWN, buff=0.3)
        self.play(FadeIn(note5), run_time=0.4)
        self.snap("fluid")

        # cue 6-7: kinetic = distributions on phase space
        stage = VGroup(pt, arrs, lab, fl, el, el_ar, pij, eos, cross, note5)
        k = chip("the right description is kinetic", TEAL, 28)
        k.next_to(header, DOWN, buff=0.5, aligned_edge=LEFT)
        self.at(6, FadeOut(stage), FadeIn(k), run_time=0.6)
        pa = phase_axes(4.6, 3.2, "x", "p").move_to([-3.4, -0.9, 0])
        pts, fv = blob_points(90, 3, sx=0.5, sp=0.45)
        ax = pa[0]
        blob = VGroup(*[Dot(ax.c2p(*p), radius=0.04, color=cmap_color(v)) for p, v in zip(pts, fv)])
        fdef = tex(r"f(t,\,x,\,p)", 42, YELLOW).move_to([3.4, -0.2, 0])
        fcap = note("a distribution on phase space", 22, WHITE).next_to(fdef, DOWN, buff=0.4)
        trk = note("track f, not a few fluid fields", 20, GREY_B).next_to(fcap, DOWN, buff=0.3)
        self.at(7, Create(pa), FadeIn(blob), run_time=0.8)
        self.play(Write(fdef), FadeIn(fcap), FadeIn(trk), run_time=0.9)

        # cue 8-10: Boltzmann -> Vlasov -> Einstein-Vlasov
        self.at(8, FadeOut(trk), FadeOut(fcap), FadeOut(fdef), FadeOut(pa), FadeOut(blob), run_time=0.4)
        boltz = tex(r"\partial_t f+\dot x^i\,\partial_{x^i}f+\dot p_i\,\partial_{p_i}f=\mathcal{C}[f]", 40)
        boltz.move_to([0, 0.5, 0])
        bl = note("Boltzmann equation, with a collision term on the right", 20, GREY_B).next_to(boltz, DOWN, buff=0.4)
        self.play(Write(boltz), FadeIn(bl), run_time=1.4)
        vlas = tex(r"\partial_t f+\dot x^i\,\partial_{x^i}f+\dot p_i\,\partial_{p_i}f=0", 40).move_to(boltz)
        vl = note("collision term = 0, gravity the only interaction:  Vlasov equation", 20, TEAL).move_to(bl)
        self.at(9, ReplacementTransform(boltz, vlas), ReplacementTransform(bl, vl), run_time=0.9)
        ein = tex(r"G_{\mu\nu}=8\pi\,T_{\mu\nu}[f]", 40, YELLOW).next_to(vlas, DOWN, buff=1.0)
        evc = chip("Einstein-Vlasov system", YELLOW, 28).next_to(ein, DOWN, buff=0.4)
        self.at(10, Write(ein), run_time=0.9)
        self.play(FadeIn(evc), run_time=0.5)
        self.snap("system")

        # cue 11-15: mathematical relativity
        self.at(11, FadeOut(vlas), FadeOut(vl), FadeOut(ein), FadeOut(evc), FadeOut(k), run_time=0.5)
        mr = note("a probe of questions in mathematical relativity", 26, FG)
        mr.next_to(header, DOWN, buff=0.6, aligned_edge=LEFT)
        c1 = card("Shapiro and Teukolsky\n\ncosmic censorship in\nhighly non-spherical\ncollapse", ORANGE, 20)
        c2 = card("Rein and Rendall\n\nglobal existence for\nsmall data in\nspherical symmetry", BLUE, 20)
        c3 = card("Olabarrieta and Choptuik\n\ncritical phenomena at the\nthreshold of black-hole\nformation", TEAL, 20)
        cs = VGroup(c1, c2, c3).arrange(RIGHT, buff=0.45).shift(DOWN * 0.7)
        fit_width(cs, CONTENT_MAX_WIDTH)
        self.play(FadeIn(mr), run_time=0.5)
        self.at(12, FadeIn(c1, shift=UP * 0.2), run_time=0.6)
        self.at(13, FadeIn(c2, shift=UP * 0.2), run_time=0.6)
        self.at(14, FadeIn(c3, shift=UP * 0.2), run_time=0.6)
        self.snap("cards")
        self.finish()


# ==========================================================================
# S2 -- Scope  (cues 16-23)
# ==========================================================================
class S2(SyncedScene):
    AUDIO_START, AUDIO_END = START["S2"], END["S2"]
    STARS = (50, 8)

    def construct(self):
        header = hdr("Scope")
        inc_t = note("included", 24, TEAL).move_to([-3.6, 1.95, 0])
        exc_t = note("not included", 24, RED).move_to([3.4, 1.95, 0])

        def entry(label, kind, x, y, size=20):
            m = mark(kind, 30)
            t = note(label, size, WHITE)
            g = VGroup(m, t).arrange(RIGHT, buff=0.3)
            g.move_to([x, y, 0], aligned_edge=LEFT)
            return g

        X1, X2 = -6.2, 0.4
        inc = [entry("identical particles, rest mass m", "ok", X1, 1.2),
               entry("gravity only:  collision term = 0", "ok", X1, 0.4),
               entry("no other forces: neutral,\nevery particle on a geodesic", "ok", X1, -0.5),
               entry("one species, one mass\n(more species: just a sum)", "ok", X1, -1.55)]
        exc = [entry("quantum statistics,\nPauli blocking", "no", X2, 1.1),
               entry("cosmological constant", "no", X2, 0.0),
               entry("other matter fields\n(easy to couple in later)", "no", X2, -0.9)]
        self.at(16, Write(header), FadeIn(inc_t), FadeIn(exc_t), FadeIn(inc[0], shift=RIGHT * 0.2), run_time=0.6)
        self.at(17, FadeIn(inc[1], shift=RIGHT * 0.2), run_time=0.5)
        self.at(18, FadeIn(inc[2], shift=RIGHT * 0.2), run_time=0.5)
        self.at(19, FadeIn(inc[3], shift=RIGHT * 0.2), run_time=0.5)
        self.at(20, FadeIn(exc[0], shift=RIGHT * 0.2), run_time=0.5)
        self.sync(CUES[20].start + 4.5)
        self.play(FadeIn(exc[1], shift=RIGHT * 0.2), run_time=0.5)
        self.sync(CUES[20].start + 7.0)
        self.play(FadeIn(exc[2], shift=RIGHT * 0.2), run_time=0.5)
        self.snap("checklist")

        # cue 21-23: massless particles
        m0 = chip("massless particles, m = 0, are included", YELLOW, 26)
        m0.move_to([-1.6, -2.75, 0])
        self.at(21, FadeIn(m0, shift=UP * 0.2), run_time=0.6)
        eq = tex(r"E=\sqrt{\gamma^{ij}p_ip_j}", 38, YELLOW).next_to(m0, RIGHT, buff=0.6)
        self.at(22, Write(eq), run_time=1.0)
        flag = note("one place needs care - we will flag it", 20, ORANGE)
        flag.next_to(m0, DOWN, buff=0.2)
        self.at(23, FadeIn(flag), Indicate(eq, color=ORANGE), run_time=1.0)
        self.finish()


# ==========================================================================
# S3 -- numerical side, prerequisites, GECo, torus joke  (cues 24-28)
# ==========================================================================
class S3(SyncedScene):
    AUDIO_START, AUDIO_END = START["S3"], END["S3"]
    STARS = (50, 9)

    def construct(self):
        header = hdr("Scope")
        self.add(header)
        lead = note("this video is about the formulation:", 24, FG)
        lead.next_to(header, DOWN, buff=0.6, aligned_edge=LEFT)
        ch = VGroup(chip("choice of phase-space variables", BLUE, 24),
                    chip("structure of the equations", TEAL, 24),
                    chip("options to discretize them", ORANGE, 24)
                    ).arrange(DOWN, aligned_edge=LEFT, buff=0.35)
        ch.next_to(lead, DOWN, buff=0.5, aligned_edge=LEFT).shift(RIGHT * 0.4)
        self.at(24, FadeIn(lead), run_time=0.5)
        self.sync(CUES[24].start + 2.0)
        self.play(FadeIn(ch[0], shift=RIGHT * 0.2), run_time=0.5)
        self.sync(CUES[24].start + 4.8)
        self.play(FadeIn(ch[1], shift=RIGHT * 0.2), run_time=0.5)
        self.sync(CUES[24].start + 7.4)
        self.play(FadeIn(ch[2], shift=RIGHT * 0.2), run_time=0.5)

        # cue 25: no code yet, initial data only the essential issue
        self.at(25, FadeOut(ch), FadeOut(lead), run_time=0.4)
        nc = chip("no code yet", RED, 28).move_to([-3.6, 1.2, 0])
        idt = chip("initial data: only the essential issue", GREY_B, 24, dashed=True)
        idt.next_to(nc, DOWN, buff=0.4, aligned_edge=LEFT)
        self.play(FadeIn(nc, shift=RIGHT * 0.2), run_time=0.5)
        self.play(FadeIn(idt, shift=RIGHT * 0.2), run_time=0.5)

        # cue 26: assumed from the previous video
        pre = card("assumed from the previous video:\n3+1 split\nBSSN formulation\ngauge conditions\n(watch it first!)",
                   PURPLE, 22, 5.6)
        pre.next_to(idt, DOWN, buff=0.6, aligned_edge=LEFT)
        self.at(26, FadeIn(pre, shift=UP * 0.2), run_time=0.7)
        self.snap("assumed")

        # cue 27-28: GECo and the galactic fusion reactor
        self.at(27, FadeOut(nc), FadeOut(idt), FadeOut(pre), run_time=0.5)
        geco = code_line([("GECo", YELLOW), (" = Gothenburg Einstein-solver Collection", FG)], font_size=26)
        geco.move_to([-2.4, 1.6, 0])
        tor = torus_wire(1.5, 0.55, 1.0).move_to([3.9, -0.5, 0])
        fus = note("a galactic fusion reactor", 26, ORANGE).next_to(tor, UP, buff=0.5)
        self.play(FadeIn(geco), Create(tor), run_time=1.6)
        self.play(FadeIn(fus), run_time=0.6)
        x = Cross(fus, stroke_color=RED, stroke_width=5)
        kid = note("just kidding", 22, GREY_B).next_to(fus, UP, buff=0.2)
        galaxy = note("a toroidal galaxy", 28, TEAL).move_to(fus)
        self.at(28, Create(x), FadeIn(kid), run_time=0.6)
        self.play(FadeOut(fus), FadeOut(x), FadeIn(galaxy), run_time=0.7)
        self.snap("torus")
        self.finish()


# ==========================================================================
# S4 -- Notation  (cues 29-40)
# ==========================================================================
class S4(SyncedScene):
    AUDIO_START, AUDIO_END = START["S4"], END["S4"]
    STARS = (40, 10)

    def construct(self):
        header = hdr("Notation")
        self.at(29, Write(header), run_time=0.5)
        L = table([(r"G=c=1,\quad(-,+,+,+)", "geometrized units, signature"),
                   (r"\mu,\nu\in\{0,..,3\},\ \ i,j\in\{1,2,3\}", "Greek / Latin indices"),
                   (r"g_{\mu\nu},\quad \sqrt{-g}=\alpha\sqrt{\gamma}", "spacetime metric"),
                   (r"\Gamma^\mu{}_{\alpha\beta}", "Christoffel symbols"),
                   (r"\alpha,\ \beta^i,\ \gamma_{ij},\ K_{ij}", "lapse, shift, 3-metric, ext. curv."),
                   (r"K=\gamma^{ij}K_{ij}", "trace of K_ij"),
                   (r"n^\mu=(1/\alpha,\,-\beta^i/\alpha)", "unit normal of the slices"),
                   (r"x^\mu=(t,x^i)", "spacetime coordinates"),
                   (r"p^\mu,\quad p_\mu=g_{\mu\nu}p^\nu", "four-momentum")],
                  x0=LEFT_X, y0=TOP_Y - 1.0, colw=3.5, gap=0.52)
        R = table([(r"g_{\mu\nu}p^\mu p^\nu=-m^2", "rest mass m"),
                   (r"E\equiv-n_\mu p^\mu", "Eulerian energy"),
                   (r"f", "distribution function"),
                   (r"\mathcal{P},\ \mathcal{P}_m", "phase space, shell"),
                   (r"\mathcal{L}_\beta", "Lie derivative, shift"),
                   (r"\rho,\ j_i,\ S_{ij},\ S=\gamma^{ij}S_{ij}", "matter sources")],
                  x0=0.9, y0=TOP_Y - 1.0, colw=2.6, gap=0.52)
        plan = [(L[0], 29, 0.55), (L[1], 30, 0), (L[2], 31, 0), (L[3], 31, 17.0),
                (L[4], 32, 0), (L[5], 32, 14.0), (L[6], 33, 0), (L[7], 34, 0), (L[8], 35, 0),
                (R[0], 36, 0), (R[1], 37, 0), (R[2], 38, 0), (R[3], 39, 0), (R[4], 40, 0),
                (R[5], 40, 9.5)]
        for g, n, off in plan:
            self.sync(CUES[n].start + off, tag=n)
            self.play(FadeIn(g, shift=RIGHT * 0.15), run_time=0.45)
        self.snap("table")
        self.finish()


def texchip(s, color=BLUE, size=30):
    t = tex(s, size)
    box = SurroundingRectangle(t, color=color, corner_radius=0.12, buff=0.2)
    return VGroup(box, t)


def left_at(m, y, x=None):
    m.move_to([LEFT_X if x is None else x, y, 0], aligned_edge=LEFT)
    return m


# ==========================================================================
# S5 -- particles and the mass shell  (cues 41-51)
# ==========================================================================
class S5(SyncedScene):
    AUDIO_START, AUDIO_END = START["S5"], END["S5"]
    STARS = (40, 12)

    def construct(self):
        header = hdr("Spacetime in Phase-Space")
        self.add(header)
        # cue 41: a single particle on a timelike geodesic
        e1 = left_at(tex(r"p^\mu=m\,\frac{dx^\mu}{d\tau}", 34), 1.85)
        e2 = left_at(clamp_width(tex(r"\frac{dx^\mu}{d\lambda}=p^\mu,\qquad"
                                     r"\frac{dp^\mu}{d\lambda}=-\Gamma^\mu{}_{\alpha\beta}\,p^\alpha p^\beta", 30), 7.4), 0.95)
        e3 = left_at(tex(r"\lambda=\tau/m", 34), 0.1)
        e3n = note("affine parameter - also makes sense for m = 0", 18, GREY_B).next_to(e3, RIGHT, buff=0.4)
        curve = ParametricFunction(lambda t: np.array([4.3 + 0.8 * math.sin(1.2 * t), -0.3 + 1.1 * t, 0]),
                                   t_range=[-1.9, 1.9], color=WHITE, stroke_width=3)
        cl = note("timelike geodesic", 18, WHITE).next_to(curve, DOWN, buff=0.15)
        tp = curve.point_from_proportion(0.62)
        tan = Arrow(tp, tp + normalize(curve.point_from_proportion(0.64) - curve.point_from_proportion(0.6)) * 1.3,
                    buff=0, color=ORANGE, stroke_width=4)
        tl = tex(r"p^\mu", 30, ORANGE).next_to(tan.get_end(), RIGHT, buff=0.1)
        self.at(41, FadeIn(e1), Create(curve), FadeIn(cl), run_time=1.0)
        self.sync(CUES[41].start + 4.0)
        self.play(FadeIn(e2), GrowArrow(tan), FadeIn(tl), run_time=1.0)
        self.sync(CUES[41].start + 10.5)
        self.play(FadeIn(e3), FadeIn(e3n), run_time=0.6)

        # cue 42-43: state = (x, p); tangent bundle, eight-dimensional
        dot = Dot(tp, radius=0.09, color=YELLOW)
        e4 = left_at(tex(r"(x^\mu,p^\mu)\in T\mathcal{M}:\ \dim=8", 34, YELLOW), -0.8)
        self.at(42, FadeIn(dot), run_time=0.4)
        self.at(43, Write(e4), run_time=1.0)

        # cue 44-45: not every point is physical -> mass shell
        e5 = left_at(tex(r"g_{\mu\nu}(x)\,p^\mu p^\nu=-m^2,\qquad p^0>0", 34), -1.65)
        pa = phase_axes(4.4, 3.2, r"p^1", r"p^0", xr=(-3, 3), yr=(0, 3.5)).move_to([4.3, -0.4, 0])
        ax = pa[0]
        hyp = ax.plot(lambda p: math.sqrt(1 + p * p), x_range=[-2.8, 2.8], color=YELLOW, stroke_width=4)
        cone = VGroup(*[DashedVMobject(ax.plot(lambda p, s=s: s * p, x_range=[0, 2.8] if s > 0 else [-2.8, 0],
                                                  color=GREY_B, stroke_width=2), num_dashes=16)
                        for s in (1, -1)])
        self.at(44, FadeOut(curve), FadeOut(cl), FadeOut(tan), FadeOut(tl), FadeOut(dot), run_time=0.5)
        self.at(45, Write(e5), Create(pa), run_time=1.0)
        self.play(Create(hyp), FadeIn(cone), run_time=1.0)
        hl = note("allowed momenta", 18, YELLOW).next_to(hyp, RIGHT, buff=-1.9).shift(UP * 0.9)

        # cue 46-48: 7-dimensional future mass shell, preserved by geodesic motion
        e6 = left_at(tex(r"\mathcal{P}_m:\ \dim=7", 34, TEAL), -2.5)
        self.at(46, Write(e6), run_time=0.8)
        mv = Dot(ax.c2p(0, 1), radius=0.09, color=WHITE)
        clk = [0.0]

        def slide(m, dt):
            clk[0] += dt
            p = 1.7 * math.sin(0.9 * clk[0])
            m.move_to(ax.c2p(p, math.sqrt(1 + p * p)))
        self.at(47, FadeIn(mv), run_time=0.3)
        mv.add_updater(slide)
        pres = note("geodesic motion never leaves the shell", 18, WHITE).next_to(pa, DOWN, buff=0.15)
        self.play(FadeIn(pres), run_time=0.5)
        self.at(48, Indicate(e6, color=TEAL), run_time=0.8)

        # cue 49: 4 + 3
        e7 = tex(r"=4\ (x^\mu)+3\ (p_i)", 30, GREY_B).next_to(e6, RIGHT, buff=0.3)
        self.at(49, FadeIn(e7), run_time=0.6)

        # cue 50-51: the fourth component is not free
        e8 = tex(r"p^0=p^0(g_{\mu\nu},p^i)", 30, ORANGE)
        e8.next_to(pa, UP, buff=0.15)
        vl = DashedLine(ax.c2p(1.2, 0), ax.c2p(1.2, math.sqrt(1 + 1.44)), color=ORANGE)
        self.at(50, Create(vl), run_time=0.6)
        self.at(51, FadeIn(e8), run_time=0.6)
        self.snap("shell")
        self.finish()


# ==========================================================================
# S6 -- Hamiltonian view  (cues 52-56)
# ==========================================================================
class S6(SyncedScene):
    AUDIO_START, AUDIO_END = START["S6"], END["S6"]
    STARS = (40, 13)

    def construct(self):
        header = hdr("Hamiltonian view", 32, "subsubsection*")
        self.at(52, Write(header), run_time=0.5)
        # cue 52: rewrite in Hamiltonian language
        hl = note("a Hamiltonian language will control everything that follows", 20, GREY_B)
        hl.next_to(header, DOWN, buff=0.35, aligned_edge=LEFT)
        self.play(FadeIn(hl), run_time=0.5)

        # cue 53: covariant momenta, cotangent bundle, H, Hamilton's equations
        l1 = left_at(tex(r"(x^\mu,\,p_\mu)\ \ \text{on}\ \ T^{*}\mathcal{M},\qquad \omega=dp_\mu\wedge dx^\mu", 30), 1.1)
        l2 = left_at(tex(r"H(x,p)=\tfrac12\,g^{\mu\nu}(x)\,p_\mu p_\nu", 38, YELLOW), 0.1)
        l3 = left_at(clamp_width(tex(r"\frac{dx^\mu}{d\lambda}=\frac{\partial H}{\partial p_\mu}=g^{\mu\nu}p_\nu=p^\mu,\qquad"
                                     r"\frac{dp_\mu}{d\lambda}=-\frac{\partial H}{\partial x^\mu}"
                                     r"=-\tfrac12\,\partial_\mu g^{\alpha\beta}\,p_\alpha p_\beta", 28), 8.4), -1.0)
        self.at(53, FadeIn(l1), run_time=0.6)
        self.sync(CUES[53].start + 5.0)
        self.play(Write(l2), run_time=1.0)
        self.sync(CUES[53].start + 10.5)
        self.play(Write(l3), run_time=1.6)

        # cue 54: precisely the geodesic equations
        box = SurroundingRectangle(l3, color=TEAL, buff=0.15)
        geo = note("precisely the geodesic equations", 22, TEAL).next_to(box, DOWN, buff=0.25, aligned_edge=LEFT)
        self.at(54, Create(box), FadeIn(geo), run_time=0.7)

        # cue 55: mass shell is a level set of H, conserved along the flow
        c = np.array([4.5, 0.6, 0.0])
        levels = VGroup(*[Ellipse(width=0.9 * k, height=0.6 * k, color=GREY_B, stroke_width=1.5,
                                  stroke_opacity=0.7).move_to(c) for k in (1.0, 1.7, 2.5, 3.4)])
        shell = Ellipse(width=0.9 * 2.5, height=0.6 * 2.5, color=YELLOW, stroke_width=5).move_to(c)
        lvl = tex(r"H=-\tfrac{m^2}{2}", 32, YELLOW).next_to(shell, UP, buff=0.35)
        mv = Dot(c + [1.125, 0, 0], radius=0.09, color=WHITE)
        clk = [0.0]

        def orbit(m, dt):
            clk[0] += dt
            m.move_to(c + [1.125 * math.cos(0.9 * clk[0]), 0.75 * math.sin(0.9 * clk[0]), 0])
        self.at(55, Create(levels), run_time=0.8)
        self.play(Create(shell), FadeIn(lvl), FadeIn(mv), run_time=0.8)
        mv.add_updater(orbit)
        cons = note("H is conserved along the flow", 20, WHITE).next_to(levels, DOWN, buff=0.3)
        self.sync(CUES[55].start + 5.0)
        self.play(FadeIn(cons), run_time=0.5)

        # cue 56: geodesic motion is a Hamiltonian flow, shell = energy surface
        fin = chip("geodesic motion = Hamiltonian flow;  mass shell = energy surface", YELLOW, 22)
        fin.to_edge(DOWN, buff=0.9)
        self.at(56, FadeIn(fin, shift=UP * 0.2), run_time=0.6)
        self.snap("levelset")
        self.finish()


# ==========================================================================
# S7 -- coordinates on the shell  (cues 57-62)
# ==========================================================================
class S7(SyncedScene):
    AUDIO_START, AUDIO_END = START["S7"], END["S7"]
    STARS = (40, 14)

    def construct(self):
        header = hdr("Choosing coordinates on the shell", 32, "subsubsection*")
        self.at(57, Write(header), run_time=0.5)
        ask = note("need three momentum coordinates on the shell", 22, FG)
        ask.next_to(header, DOWN, buff=0.35, aligned_edge=LEFT)
        self.play(FadeIn(ask), run_time=0.4)

        # cue 58: best choice -- the covariant spatial components p_i
        best = chip("best choice:  p_i, the covariant spatial components", YELLOW, 24)
        best.next_to(ask, DOWN, buff=0.3, aligned_edge=LEFT)
        A = tex(r"g^{\mu\nu}=-n^\mu n^\nu+\gamma^{\mu\nu}", 34).move_to([0, 0.55, 0])
        B = tex(r"-\frac{(p_0-\beta^ip_i)^2}{\alpha^2}+\gamma^{ij}p_ip_j=-m^2", 34).move_to([0, -0.5, 0])
        bl = note("mass-shell condition after the 3+1 split", 18, GREY_B).next_to(B, DOWN, buff=0.25)
        self.at(58, FadeIn(best), run_time=0.5)
        self.sync(CUES[58].start + 3.0)
        self.play(Write(A), run_time=1.0)
        self.sync(CUES[58].start + 7.5)
        self.play(Write(B), FadeIn(bl), run_time=1.4)

        # cue 59: Eulerian energy
        self.at(59, FadeOut(A), FadeOut(B), FadeOut(bl), FadeOut(best), FadeOut(ask), run_time=0.4)
        C = tex(r"E=\sqrt{m^2+\gamma^{ij}p_ip_j},\qquad p_0=-\alpha E+\beta^ip_i", 36, YELLOW)
        C.move_to([0, 0.9, 0])
        Cl = tex(r"E=-n^\mu p_\mu=\frac{-p_0+\beta^ip_i}{\alpha}", 28, GREY_B).move_to([0, 1.95, 0])
        self.play(Write(C), FadeIn(Cl), run_time=1.3)

        # cue 60: remaining contravariant components
        D = tex(r"p^0=\frac{E}{\alpha},\qquad p^i=\gamma^{ij}p_j-\frac{\beta^i}{\alpha}E", 34).move_to([0, -0.25, 0])
        D2 = tex(r"\frac{p^i}{p^0}=\frac{\alpha\,\gamma^{ij}p_j}{E}-\beta^i", 34).move_to([0, -1.35, 0])
        self.at(60, Write(D), run_time=1.2)
        self.sync(CUES[60].start + 3.0)
        self.play(Write(D2), run_time=1.0)

        # cue 61: everything in (x^mu, p_i) and the metric
        box = SurroundingRectangle(VGroup(C, D, D2), color=TEAL, buff=0.25)
        ev = tex(r"\text{everything is a function of }(x^\mu,\,p_i)\text{ and the metric}", 28, TEAL)
        ev.next_to(box, DOWN, buff=0.25)
        self.at(61, Create(box), FadeIn(ev), run_time=0.8)

        # cue 62: covariant components are canonically conjugate to x^i
        pb = tex(r"\{x^i,\,p_j\}=\delta^i{}_j", 34, YELLOW).move_to([-3.4, -3.1, 0])
        nf = chip("phase-space volumes without metric factors", YELLOW, 22).move_to([3.0, -3.1, 0])
        self.at(62, Write(pb), run_time=0.8)
        self.play(FadeIn(nf), run_time=0.5)
        self.snap("coords")
        self.finish()


# ==========================================================================
# S8 -- the distribution function  (cues 63-67)
# ==========================================================================
class S8(SyncedScene):
    AUDIO_START, AUDIO_END = START["S8"], END["S8"]
    STARS = (40, 15)

    def construct(self):
        header = hdr("The distribution function", 32, "subsubsection*")
        pa = phase_axes(4.8, 3.4, r"x^i", r"p_i", xr=(-2.5, 2.5), yr=(-2, 2)).move_to([-3.6, -0.7, 0])
        ax = pa[0]
        e1 = tex(r"f=f(t,\,x^i,\,p_i)", 40, YELLOW).move_to([3.2, 1.4, 0])
        cap = note("a function on the mass shell", 20, GREY_B).next_to(e1, DOWN, buff=0.25)
        self.at(63, Write(header), Create(pa), FadeIn(e1), FadeIn(cap), run_time=0.9)

        # cue 64: counts particles in a phase-space cell
        cx, cy, w, h = 0.5, 0.4, 0.7, 0.6
        cell = Polygon(ax.c2p(cx, cy), ax.c2p(cx + w, cy), ax.c2p(cx + w, cy + h), ax.c2p(cx, cy + h),
                       color=TEAL, fill_color=TEAL, fill_opacity=0.25, stroke_width=3)
        rng = np.random.default_rng(5)
        inside = VGroup(*[Dot(ax.c2p(cx + rng.uniform(0.05, w - 0.05), cy + rng.uniform(0.05, h - 0.05)),
                              radius=0.035, color=WHITE) for _ in range(14)])
        dn = tex(r"dN=f(t,x^i,p_i)\,d^3x\,d^3p", 36, TEAL).move_to([3.2, -0.3, 0])
        dl = note("number of particles with position in d³x\nand covariant momentum in d³p", 18, GREY_B)
        dl.next_to(dn, DOWN, buff=0.25)
        self.at(64, Create(cell), FadeIn(inside), run_time=0.8)
        self.sync(CUES[64].start + 2.5)
        self.play(Write(dn), FadeIn(dl), run_time=1.2)

        # cue 65: no additional metric factors
        nm = chip("no additional metric factors", YELLOW, 22).move_to([3.2, -2.1, 0])
        self.at(65, FadeIn(nm), run_time=0.5)
        self.play(Indicate(dn, color=YELLOW), run_time=0.8)

        # cue 66-67: f is a scalar
        self.at(66, FadeOut(inside), FadeOut(cell), FadeOut(nm), FadeOut(dl), run_time=0.4)
        P = ax.c2p(0.7, 0.55)
        pt = Dot(P, radius=0.1, color=YELLOW)
        l1 = tex(r"(x,\,p)", 28, WHITE).next_to(pt, UP + RIGHT, buff=0.1)
        l2 = tex(r"(x',\,p')", 28, ORANGE).next_to(pt, DOWN + LEFT, buff=0.1)
        sc = chip("f is a scalar", YELLOW, 28).move_to([3.2, -1.3, 0])
        eq = tex(r"f'(x',p')=f(x,p)", 34).next_to(sc, DOWN, buff=0.35)
        self.play(FadeIn(pt), FadeIn(l1), FadeIn(l2), FadeIn(sc), run_time=0.7)
        self.at(67, Write(eq), run_time=0.9)
        cp = note("same value, whatever coordinates label the point", 18, GREY_B).next_to(eq, DOWN, buff=0.25)
        self.play(FadeIn(cp), run_time=0.4)
        self.snap("scalar")
        self.finish()


# ==========================================================================
# S9 -- Liouville vector field  (cues 68-75)
# ==========================================================================
class S9(SyncedScene):
    AUDIO_START, AUDIO_END = START["S9"], END["S9"]
    STARS = (40, 16)

    def construct(self):
        header = hdr("Liouville Vector Field", 34)
        self.at(68, Write(header), run_time=0.5)
        # cue 68: integral curves are geodesics
        d = note("the vector field on phase space whose integral curves are the geodesics:\n"
                 "the Liouville vector field, or geodesic spray", 22, WHITE)
        d.next_to(header, DOWN, buff=0.4, aligned_edge=LEFT)
        self.play(FadeIn(d), run_time=0.6)

        # cue 69: Hamiltonian vector field of H
        e2 = tex(r"\mathbf{L}=g^{\mu\nu}p_\nu\,\partial_{x^\mu}-\tfrac12\,\partial_\mu g^{\alpha\beta}\,p_\alpha p_\beta\,\partial_{p_\mu}", 32)
        clamp_width(e2, 11.5)
        e2.move_to([0, 0.75, 0])
        e2n = note("the Hamiltonian vector field of H  (covariant momenta)", 18, TEAL).next_to(e2, DOWN, buff=0.2)
        self.at(69, Write(e2), FadeIn(e2n), run_time=1.6)

        # cue 70: equivalently in (x^mu, p^i)
        e3 = tex(r"\mathbf{L}=p^\mu\,\partial_{x^\mu}-\Gamma^i{}_{\alpha\beta}\,p^\alpha p^\beta\,\partial_{p^i}", 32)
        e3.move_to([0, -0.55, 0])
        e3n = note("equivalently, in (x^μ, p^i) on the shell, with p⁰ fixed by the mass shell", 18, TEAL).next_to(e3, DOWN, buff=0.2)
        self.at(70, Write(e3), FadeIn(e3n), run_time=1.3)

        # cue 71: most common in the mathematical literature; three properties
        lit = note("the form most common in the mathematical literature  -  three properties we rely on", 20, YELLOW)
        lit.to_edge(DOWN, buff=1.6)
        self.at(71, FadeIn(lit), run_time=0.5)

        # cue 72-75: the properties
        p1 = VGroup(mark("ok", 30), tex(r"\mathbf{L}H=0", 34), note("tangent to the mass shell", 20, GREY_B)).arrange(RIGHT, buff=0.35)
        p2 = VGroup(mark("ok", 30), tex(r"\mathcal{L}_{\mathbf L}\,\omega=0", 34), note("preserves the symplectic form", 20, GREY_B)).arrange(RIGHT, buff=0.35)
        p3 = VGroup(mark("ok", 30), tex(r"\partial_{x^\mu}\frac{\partial H}{\partial p_\mu}-\partial_{p_\mu}\frac{\partial H}{\partial x^\mu}=0", 30),
                    note("preserves phase-space volume", 20, GREY_B)).arrange(RIGHT, buff=0.35)
        props = VGroup(p1, p2, p3).arrange(DOWN, buff=0.55, aligned_edge=LEFT)
        props.move_to([-2.6, 0.4, 0])
        clamp_width(props, 8.4)
        props.move_to([-2.4, 0.4, 0])
        sq = Square(side_length=1.5, color=TEAL, fill_color=TEAL, fill_opacity=0.3, stroke_width=3).move_to([4.6, 0.0, 0])
        grid = VGroup(*[Line(sq.get_corner(DL) + RIGHT * 1.5 * k / 3, sq.get_corner(UL) + RIGHT * 1.5 * k / 3,
                             stroke_width=1, color=WHITE, stroke_opacity=0.5) for k in range(1, 3)],
                      *[Line(sq.get_corner(DL) + UP * 1.5 * k / 3, sq.get_corner(DR) + UP * 1.5 * k / 3,
                             stroke_width=1, color=WHITE, stroke_opacity=0.5) for k in range(1, 3)])
        cell = VGroup(sq, grid)
        area = tex(r"\text{area}=\text{const}", 28, TEAL).move_to([4.6, -1.9, 0])
        self.at(72, FadeOut(d), FadeOut(e2), FadeOut(e2n), FadeOut(e3), FadeOut(e3n), FadeOut(lit),
                FadeIn(p1, shift=RIGHT * 0.2), run_time=0.5)
        self.at(73, FadeIn(p2, shift=RIGHT * 0.2), run_time=0.5)
        self.at(74, FadeIn(p3, shift=RIGHT * 0.2), FadeIn(cell), FadeIn(area), run_time=0.6)
        self.play(ApplyMatrix([[1, 0.9], [0, 1]], cell, about_point=cell.get_center()), run_time=1.5)
        self.play(ApplyMatrix([[1, 0], [-0.7, 1]], cell, about_point=cell.get_center()), run_time=1.5)
        th = chip("Liouville's theorem", YELLOW, 28).to_edge(DOWN, buff=1.1)
        self.at(75, FadeIn(th, shift=UP * 0.2), run_time=0.6)
        self.snap("theorem")
        self.finish()


# ==========================================================================
# S10 -- the 3+1 form: x-dot and p-dot  (cues 76-87)
# ==========================================================================
class S10(SyncedScene):
    AUDIO_START, AUDIO_END = START["S10"], END["S10"]
    STARS = (40, 17)

    def construct(self):
        header = hdr("The 3+1 form", 32, "subsubsection*")
        self.at(76, Write(header), run_time=0.5)
        n1 = note("a numerical code evolves in the coordinate time t, not in the affine parameter λ", 20, FG)
        n1.next_to(header, DOWN, buff=0.35, aligned_edge=LEFT)
        self.play(FadeIn(n1), run_time=0.5)

        # cue 77: divide L by p^0; time-dependent Hamiltonian on the 6D phase space
        d = tex(r"\mathbf{L}\;\to\;\mathbf{L}/p^0,\qquad \lambda\;\to\;t", 34).move_to([0, 1.1, 0])
        H = tex(r"\mathcal{H}(t,x^i,p_i)=-p_0=\alpha\sqrt{m^2+\gamma^{ij}p_ip_j}-\beta^ip_i", 34, YELLOW)
        H.move_to([0, 0.0, 0])
        hn = note("time-dependent Hamiltonian on the six-dimensional reduced phase space (x^i, p_i)", 18, GREY_B)
        hn.next_to(H, DOWN, buff=0.25)
        self.at(77, Write(d), run_time=1.0)
        self.sync(CUES[77].start + 5.5)
        self.play(Write(H), run_time=1.6)
        self.play(FadeIn(hn), run_time=0.5)

        # cue 78: Hamilton's equations
        hm = tex(r"\frac{dx^i}{dt}=\frac{\partial\mathcal H}{\partial p_i},\qquad"
                 r"\frac{dp_i}{dt}=-\frac{\partial\mathcal H}{\partial x^i}", 34).move_to([0, -1.6, 0])
        self.at(78, Write(hm), run_time=1.2)

        # cue 79-81: the first equation -- velocity, dragging, subluminal
        self.at(79, FadeOut(d), FadeOut(hn), FadeOut(hm), FadeOut(n1),
                H.animate.scale(0.8).move_to([0, 2.05, 0]), run_time=0.7)
        xd = texm(r"\frac{dx^i}{dt}=", r"\frac{\alpha\,\gamma^{ij}p_j}{E}", r"-\beta^i", size=38)
        xd.move_to([-3.0, 0.75, 0])
        a1 = note("velocity relative to the\nEulerian observers", 16, TEAL).next_to(xd[1], DOWN, buff=0.15)
        a2 = note("dragged along by minus the shift", 16, ORANGE).next_to(xd[2], UP, buff=0.35)
        self.play(Write(xd), run_time=1.0)
        self.play(FadeIn(a1), FadeIn(a2), run_time=0.5)
        sub = texchip(r"\gamma^{ij}p_ip_j/E^2<1\ \Rightarrow\ |v|<c\quad(m>0)", TEAL, 24).move_to([3.6, 0.75, 0])
        self.at(80, FadeIn(sub), run_time=0.6)

        # cue 82-84: the second equation is the force; lapse term
        pd = texm(r"\frac{dp_i}{dt}=", r"-E\,\partial_i\alpha", r"+p_j\,\partial_i\beta^j",
                  r"+\frac{\alpha}{2E}\,p^jp^k\,\partial_i\gamma_{jk}", size=36)
        clamp_width(pd, 11.4)
        pd.move_to([0, -0.85, 0])
        self.at(82, Write(pd), run_time=1.4)
        b1 = note("lapse:\nNewtonian pull", 16, TEAL).next_to(pd[1], DOWN, buff=0.15)
        self.at(83, Indicate(pd[1], color=TEAL), FadeIn(b1), run_time=0.8)
        newt = texchip(r"\alpha\approx1+\Phi\ \Rightarrow\ \frac{dp_i}{dt}\approx-m\,\partial_i\Phi", TEAL, 28)
        newt.move_to([0, -2.55, 0])
        self.at(84, FadeIn(newt, shift=UP * 0.2), run_time=0.6)

        # cue 85: shift term; cue 86: spatial-metric term
        b2 = note("spatial variation\nof the shift", 16, ORANGE).next_to(pd[2], DOWN, buff=0.15).shift(RIGHT * 0.2 + DOWN * 0.55)
        self.sync(CUES[85].start + 6.2)
        self.play(Indicate(pd[2], color=ORANGE), FadeIn(b2), run_time=0.8)
        b3 = note("spatial variation of\nthe spatial metric", 16, PURPLE).next_to(pd[3], DOWN, buff=0.15)
        self.at(86, Indicate(pd[3], color=PURPLE), FadeIn(b3), run_time=0.8)

        # cue 87: all derivatives of the metric, already on the grid
        fin = chip("every term is a derivative of the metric - already on our grid", YELLOW, 22)
        fin.move_to([0, -3.15, 0])
        self.at(87, FadeOut(newt), run_time=0.3)
        self.play(FadeIn(fin, shift=UP * 0.2), run_time=0.5)
        self.snap("pdot")
        self.finish()


# ==========================================================================
# S11 -- conserved quantities  (cues 88-90)
# ==========================================================================
class S11(SyncedScene):
    AUDIO_START, AUDIO_END = START["S11"], END["S11"]
    STARS = (40, 18)

    def construct(self):
        header = hdr("Conserved quantities", 32, "subsubsection*")
        self.add(header)
        # cue 88: H depends on time through the metric
        nc = tex(r"\frac{\partial\mathcal H}{\partial t}\neq0\ \ \Rightarrow\ \ \mathcal H\ \text{is not conserved in general}", 36, RED)
        nc.move_to([0, 1.7, 0])
        why = note("it depends on time through the metric", 20, GREY_B).next_to(nc, DOWN, buff=0.25)
        self.at(88, Write(nc), run_time=1.4)
        self.play(FadeIn(why), run_time=0.5)

        # cue 89: a Killing vector gives a conserved momentum
        kv = tex(r"\xi^\mu\ \text{Killing}\ \Rightarrow\ \xi^\mu p_\mu=\text{const along each geodesic}", 34, YELLOW)
        kv.move_to([0, 0.15, 0])
        self.at(89, Write(kv), run_time=1.4)
        c1 = VGroup(tex(r"\text{stationary}:\ \xi=\partial_t", 28), tex(r"\Rightarrow\ p_0", 36, TEAL)).arrange(DOWN, buff=0.25)
        c2 = VGroup(tex(r"\text{axisymmetric}:\ \xi=\partial_\varphi", 28), tex(r"\Rightarrow\ p_\varphi\ \text{(angular momentum)}", 32, TEAL)).arrange(DOWN, buff=0.25)
        b1 = SurroundingRectangle(c1, color=TEAL, buff=0.3, corner_radius=0.12)
        b2 = SurroundingRectangle(c2, color=TEAL, buff=0.3, corner_radius=0.12)
        g1, g2 = VGroup(b1, c1), VGroup(b2, c2)
        VGroup(g1, g2).arrange(RIGHT, buff=0.8).move_to([0, -1.55, 0])
        self.sync(CUES[89].start + 6.5)
        self.play(FadeIn(g1, shift=UP * 0.2), run_time=0.6)
        self.sync(CUES[89].start + 11.5)
        self.play(FadeIn(g2, shift=UP * 0.2), run_time=0.6)
        # cue 90
        fin = chip("this will matter when we use symmetries", YELLOW, 22).move_to([0, -3.1, 0])
        self.at(90, FadeIn(fin), run_time=0.5)
        self.snap("killing")
        self.finish()


# ==========================================================================
# S12 -- the Vlasov equation  (cues 91-97)
# ==========================================================================
class S12(SyncedScene):
    AUDIO_START, AUDIO_END = START["S12"], END["S12"]
    STARS = (40, 19)

    def construct(self):
        header = hdr("Vlasov Equation", 34)
        # cue 91: collisionless -> comoving cell never changes its particle number
        pa = phase_axes(4.8, 3.4, r"x^i", r"p_i", xr=(-2.5, 2.5), yr=(-2, 2)).move_to([-3.6, -0.7, 0])
        ax = pa[0]
        c0 = ax.c2p(0, 0)
        rng = np.random.default_rng(8)
        cell = VGroup(*[Dot(ax.c2p(1.0 + 0.32 * math.cos(t) * r, 0.3 + 0.32 * math.sin(t) * r), radius=0.04,
                            color=TEAL) for t, r in zip(rng.uniform(0, TAU, 40), np.sqrt(rng.uniform(0, 1, 40)))])
        for dd in cell:
            dd.add_updater(lambda m, dt: m.rotate(dt * 0.6, about_point=c0))
        nconst = note("same particles, always:  N = const", 20, TEAL).next_to(pa, DOWN, buff=0.15)
        self.at(91, Write(header), Create(pa), FadeIn(cell), run_time=1.0)
        self.play(FadeIn(nconst), run_time=0.5)

        # cue 92: f constant along integral curves
        e1 = tex(r"\mathbf{L}[f]=0", 52, YELLOW).move_to([3.4, 0.6, 0])
        e1n = note("f is constant along the integral curves of L", 20, GREY_B).next_to(e1, DOWN, buff=0.3)
        self.at(92, Write(e1), FadeIn(e1n), run_time=1.0)

        # cue 93: in our variables -- the Vlasov equation
        self.at(93, FadeOut(pa), FadeOut(cell), FadeOut(nconst), FadeOut(e1), FadeOut(e1n), run_time=0.4)
        V = tex(r"\partial_tf&+\left(\frac{\alpha\,\gamma^{ij}p_j}{E}-\beta^i\right)\partial_{x^i}f\\"
                r"&+\left(-E\,\partial_i\alpha+p_j\,\partial_i\beta^j+\frac{\alpha}{2E}\,p^jp^k\,\partial_i\gamma_{jk}\right)\partial_{p_i}f=0", 30)
        clamp_width(V, 11.8)
        V.move_to([0, 1.55, 0])
        self.play(Write(V), run_time=2.0)

        # cue 94: first-order linear advection in 6D; coefficients involve the Einstein equations
        k1 = chip("first-order linear advection in six dimensions", TEAL, 22).move_to([-3.2, -0.15, 0])
        k2 = chip("linear in f ...", BLUE, 22).move_to([3.4, -0.15, 0])
        self.at(94, FadeIn(k1, shift=UP * 0.15), run_time=0.5)
        self.sync(CUES[94].start + 5.0)
        self.play(FadeIn(k2, shift=UP * 0.15), run_time=0.5)
        loop = VGroup(texchip(r"f", YELLOW, 30), texchip(r"T^{\mu\nu}[f]", BLUE, 30),
                      texchip(r"g_{\mu\nu}", TEAL, 30), texchip(r"\text{coefficients}", ORANGE, 24)
                      ).arrange(RIGHT, buff=1.0).move_to([0, -1.75, 0])
        arr = VGroup(*[Arrow(loop[i].get_right(), loop[i + 1].get_left(), buff=0.08, stroke_width=3)
                       for i in range(3)])
        back = CurvedArrow(loop[3].get_bottom(), loop[0].get_bottom(), angle=-TAU / 5, color=RED, stroke_width=3)
        nl = note("... but the coefficients are evolved by Einstein's equations sourced by f:  the full system is nonlinear", 18, RED)
        nl.move_to([0, -3.15, 0])
        self.sync(CUES[94].start + 11.0)
        self.play(FadeIn(loop), FadeIn(arr), run_time=1.0)
        self.sync(CUES[94].start + 15.0)
        self.play(Create(back), FadeIn(nl), run_time=1.0)

        # cue 95: Hamiltonian flow => divergence-free phase-space velocity
        self.at(95, FadeOut(k1), FadeOut(k2), FadeOut(loop), FadeOut(arr), FadeOut(back), FadeOut(nl), run_time=0.4)
        dv = tex(r"\frac{\partial}{\partial x^i}\frac{dx^i}{dt}+\frac{\partial}{\partial p_i}\frac{dp_i}{dt}=0", 34, TEAL)
        dv.move_to([0, -0.15, 0])
        dvn = note("Hamiltonian flow:  the advection velocity in phase space is divergence-free", 18, GREY_B)
        dvn.next_to(dv, DOWN, buff=0.2)
        self.play(Write(dv), FadeIn(dvn), run_time=1.2)

        # cue 96: conservation form
        cf = tex(r"\partial_tf+\partial_{x^i}\!\left(\frac{dx^i}{dt}\,f\right)+\partial_{p_i}\!\left(\frac{dp_i}{dt}\,f\right)=0", 34, YELLOW)
        cf.move_to([0, -1.85, 0])
        self.at(96, Write(cf), run_time=1.4)

        # cue 97: what finite-volume / DG methods want
        w = chip("the form finite-volume and discontinuous Galerkin methods want", YELLOW, 20)
        w.move_to([0, -2.95, 0])
        self.at(97, FadeIn(w, shift=UP * 0.15), run_time=0.6)
        self.sync(CUES[97].start + 4.5)
        self.play(Indicate(w, color=YELLOW), run_time=0.8)
        self.snap("cons")
        self.finish()


# ==========================================================================
# S13 -- method of characteristics, invariants, Jeans  (cues 98-106)
# ==========================================================================
class S13(SyncedScene):
    AUDIO_START, AUDIO_END = START["S13"], END["S13"]
    STARS = (40, 20)

    def construct(self):
        header = hdr("Method of characteristics", 32, "subsubsection*")
        self.at(98, Write(header), run_time=0.5)
        # left: phase plane, dots coloured by f and carried along the flow
        pa = phase_axes(4.8, 3.6, r"x^i", r"p_i", xr=(-2.5, 2.5), yr=(-2, 2)).move_to([-3.7, -0.5, 0])
        ax = pa[0]
        c0 = ax.c2p(0, 0)
        pts, fv = blob_points(110, 6, center=(0.7, 0.2), sx=0.42, sp=0.38)
        dots = VGroup()
        for p, v in zip(pts, fv):
            dd = Dot(ax.c2p(*p), radius=0.045, color=cmap_color(0.15 + 0.85 * v))
            rr = np.linalg.norm(np.array(p))
            dd.omega = 0.9 / (0.5 + rr)
            dd.add_updater(lambda m, dt: m.rotate(dt * m.omega, about_point=c0))
            dots.add(dd)
        self.sync(CUES[98].start + 0.6)
        self.play(Create(pa), FadeIn(dots), run_time=0.8)
        cap = note("each point keeps its value of f\nwhile it is carried along", 18, GREY_B).next_to(pa, DOWN, buff=0.15)

        # cue 99: formal solution
        sol = tex(r"f(t,x,p)=f_0\big(\Phi_t^{-1}(x,p)\big)", 34, YELLOW).move_to([3.0, 2.05, 0])
        soln = note("Φ_t: flow of the geodesic equations from the initial time", 17, GREY_B).next_to(sol, DOWN, buff=0.15)
        self.at(99, Write(sol), FadeIn(soln), FadeIn(cap), run_time=1.3)

        # cue 100-102: consequences used to diagnose the code
        cq = note("consequences - useful for diagnosing the code:", 20, WHITE).move_to([2.6, 1.0, 0])
        self.at(100, FadeIn(cq), run_time=0.5)
        r1 = tex(r"\min f,\ \max f\ \text{conserved},\quad f\ge0", 30).move_to([3.0, 0.3, 0])
        self.at(101, FadeIn(r1, shift=RIGHT * 0.2), run_time=0.6)
        r2 = tex(r"N=\int f\,d^3x\,d^3p", 30).move_to([3.0, -0.4, 0])
        r3 = tex(r"\int C(f)\,d^3x\,d^3p,\quad C(0)=0", 30).move_to([3.0, -1.1, 0])
        r3n = note("an infinite family of Casimir-type invariants", 17, TEAL).next_to(r3, DOWN, buff=0.12)
        self.at(102, FadeIn(r2, shift=RIGHT * 0.2), run_time=0.5)
        self.sync(CUES[102].start + 5.0)
        self.play(FadeIn(r3, shift=RIGHT * 0.2), FadeIn(r3n), run_time=0.6)

        # cue 103-104: stationary solutions -- Jeans theorem
        jt = tex(r"f=f(E_{\rm tot},L),\quad E_{\rm tot}=-p_0", 30, YELLOW).move_to([3.0, -2.15, 0])
        jn = note("Jeans theorem, spherical static spacetime; L: total angular momentum", 16, GREY_B).next_to(jt, DOWN, buff=0.12)
        self.at(103, FadeIn(jt, shift=RIGHT * 0.2), run_time=0.6)
        self.at(104, FadeIn(jn), run_time=0.5)

        # cue 105-106: macro-particles
        self.at(105, FadeOut(cq), FadeOut(r1), FadeOut(r2), FadeOut(r3), FadeOut(r3n), FadeOut(jt), FadeOut(jn),
                FadeOut(soln), run_time=0.4)
        mp = chip("simplest numerical method:\nsample f_0 with many macro-particles\nand integrate their geodesics", YELLOW, 22)
        mp.move_to([3.0, 0.3, 0])
        self.play(FadeIn(mp), run_time=0.6)
        self.play(Indicate(dots, color=YELLOW, scale_factor=1.05), run_time=1.0)
        rl = note("we will return to this", 18, GREY_B).next_to(mp, DOWN, buff=0.3)
        self.at(106, FadeIn(rl), run_time=0.4)
        self.snap("chars")
        self.finish()


# ==========================================================================
# S14 -- the stress-energy tensor as a moment of f  (cues 107-115)
# ==========================================================================
class S14(SyncedScene):
    AUDIO_START, AUDIO_END = START["S14"], END["S14"]
    STARS = (40, 21)

    def construct(self):
        header = hdr("The Stress-Energy Tensor", 34)
        self.at(107, Write(header), run_time=0.5)
        # cue 107: to involve the gravitational field, f must source gravity
        n = note("to involve the gravitational field, f has to source gravity:", 22, FG)
        n.next_to(header, DOWN, buff=0.35, aligned_edge=LEFT)
        self.play(FadeIn(n), run_time=0.5)

        # cue 108: moments of f over the momentum part of the mass shell
        e1 = tex(r"N^\mu=\int f\,p^\mu\,d\mu_p,\qquad T^{\mu\nu}=\int f\,p^\mu p^\nu\,d\mu_p", 36, YELLOW)
        e1.move_to([0, 1.0, 0])
        e1n = note("moments of f over the momentum part of the mass shell;  dμ_p is the Lorentz-invariant volume element", 17, GREY_B)
        e1n.next_to(e1, DOWN, buff=0.2)
        self.at(108, Write(e1), run_time=1.4)
        self.sync(CUES[108].start + 7.0)
        self.play(FadeIn(e1n), run_time=0.5)

        # cue 109-110: in the coordinates p_i
        e2 = tex(r"d\mu_p=\frac{d^3p}{\sqrt{-g}\,p^0}=\frac{d^3p}{\sqrt{\gamma}\,E}", 36).move_to([0, -0.5, 0])
        self.at(109, Write(e2), run_time=1.1)
        e2n = note("with √(−g) = α√γ  and  p⁰ = E/α  from before", 17, GREY_B).next_to(e2, DOWN, buff=0.2)
        self.at(110, FadeIn(e2n), run_time=0.5)

        # cue 111-112: flat-space limit and explicit form
        fl = chip("flat space, Cartesian coordinates:  d³p / E", TEAL, 20).move_to([-3.4, -1.7, 0])
        self.at(111, FadeIn(fl, shift=UP * 0.15), run_time=0.5)
        e3 = tex(r"T^{\mu\nu}(t,x)=\frac{1}{\sqrt{\gamma}}\int f\,\frac{p^\mu p^\nu}{E}\,d^3p", 36, YELLOW)
        e3.move_to([2.6, -1.7, 0])
        self.at(112, Write(e3), run_time=1.2)

        # cue 113-115: where the particle counting came from
        self.at(113, FadeOut(n), FadeOut(e1n), FadeOut(e2n), FadeOut(fl), FadeOut(e3), run_time=0.4)
        c1 = tex(r"-n_\mu N^\mu=\alpha N^0=\frac{1}{\sqrt{\gamma}}\int f\,d^3p", 34).move_to([0, -2.1, 0])
        cn = note("number density measured by the Eulerian observers", 17, GREY_B).next_to(c1, UP, buff=0.12)
        self.play(Write(c1), FadeIn(cn), run_time=1.0)
        c2 = tex(r"\times\ \sqrt{\gamma}\,d^3x\ \Rightarrow\ dN=f\,d^3x\,d^3p", 34, TEAL).next_to(c1, DOWN, buff=0.25)
        self.at(114, Write(c2), run_time=1.0)
        self.at(115, Indicate(c2, color=TEAL), run_time=0.6)
        self.snap("moments")
        self.finish()


# ==========================================================================
# S15 -- 3+1 projections  (cues 116-124)
# ==========================================================================
class S15(SyncedScene):
    AUDIO_START, AUDIO_END = START["S15"], END["S15"]
    STARS = (40, 22)

    def construct(self):
        header = hdr("The 3+1 projections", 32, "subsubsection*")
        self.at(116, Write(header), run_time=0.5)
        n = note("project T onto, and orthogonal to, the slices", 22, FG)
        n.next_to(header, DOWN, buff=0.3, aligned_edge=LEFT)
        self.play(FadeIn(n), run_time=0.5)
        u = tex(r"-n_\mu p^\mu=E,\qquad \gamma^\mu{}_i\,p_\mu=p_i", 28, GREY_B).move_to([3.0, 2.0, 0])

        rows = [tex(r"\rho=n_\mu n_\nu T^{\mu\nu}=\frac{1}{\sqrt\gamma}\int f\,E\,d^3p", 28),
                tex(r"j_i=-\gamma^\mu{}_i\,n^\nu T_{\mu\nu}=\frac{1}{\sqrt\gamma}\int f\,p_i\,d^3p", 28),
                tex(r"S_{ij}=\gamma^\mu{}_i\gamma^\nu{}_jT_{\mu\nu}=\frac{1}{\sqrt\gamma}\int f\,\frac{p_ip_j}{E}\,d^3p", 26),
                tex(r"S=\gamma^{ij}S_{ij}=\frac{1}{\sqrt\gamma}\int f\,\frac{E^2-m^2}{E}\,d^3p", 28)]
        ys = [1.05, 0.0, -1.05, -2.1]
        for r, y in zip(rows, ys):
            left_at(r, y)
        # cue 117: the four projections
        self.at(117, FadeIn(u), run_time=0.4)
        for r in rows:
            self.play(FadeIn(r, shift=RIGHT * 0.2), run_time=0.7)
        self.snap("rows")

        # cue 118: massless => traceless
        ml = chip("m = 0:  S = ρ,  T is traceless", YELLOW, 22).move_to([-2.4, -3.1, 0])
        self.at(118, FadeIn(ml, shift=UP * 0.15), run_time=0.5)

        # cue 119-122: transparent meaning
        mean = [note("energy density = average energy", 17, TEAL).move_to([2.2, 1.05, 0], aligned_edge=LEFT),
                note("momentum density = average momentum", 17, TEAL).move_to([2.2, 0.0, 0], aligned_edge=LEFT),
                note("stress = average of momentum × velocity", 17, TEAL).move_to([2.2, -1.05, 0], aligned_edge=LEFT)]
        self.at(120, FadeIn(mean[0]), Indicate(rows[0], color=TEAL), run_time=0.8)
        self.at(121, FadeIn(mean[1]), Indicate(rows[1], color=TEAL), run_time=0.8)
        self.at(122, FadeIn(mean[2]), Indicate(rows[2], color=TEAL), run_time=0.8)

        # cue 123: S_ij is not diagonal, pressure is not isotropic
        self.at(123, FadeOut(*rows), FadeOut(*mean), FadeOut(u), FadeOut(ml), FadeOut(n), run_time=0.5)
        el = Ellipse(width=3.2, height=1.4, color=ORANGE, stroke_width=4).move_to([-3.6, 0.5, 0])
        elr = VGroup(Arrow(el.get_center(), el.get_center() + RIGHT * 1.6, buff=0, color=ORANGE, stroke_width=3),
                     Arrow(el.get_center(), el.get_center() + UP * 0.7, buff=0, color=ORANGE, stroke_width=3))
        l1 = tex(r"S_{ij}\ \text{not diagonal in general}", 30, ORANGE).next_to(el, DOWN, buff=0.4)
        l2 = note("pressure is not isotropic", 20, ORANGE).next_to(l1, DOWN, buff=0.2)
        self.play(Create(el), FadeIn(elr), Write(l1), FadeIn(l2), run_time=1.2)

        # cue 124: perfect fluid only for a boosted Maxwell-Juttner f (collisional limit)
        ci = Circle(radius=0.95, color=TEAL, stroke_width=4).move_to([3.6, 0.5, 0])
        cir = VGroup(*[Arrow(ci.get_center(), ci.get_center() + 0.95 * np.array([math.cos(t), math.sin(t), 0]),
                             buff=0, color=TEAL, stroke_width=3) for t in np.linspace(0, TAU, 6, endpoint=False)])
        pf = tex(r"T^{\mu\nu}=(\rho+P)u^\mu u^\nu+P\,g^{\mu\nu}", 30, TEAL).next_to(ci, DOWN, buff=0.4)
        pn = note("recovered only for a boosted Maxwell-Jüttner f\n(the collisional limit)", 18, TEAL).next_to(pf, DOWN, buff=0.2)
        self.at(124, Create(ci), FadeIn(cir), Write(pf), FadeIn(pn), run_time=1.4)
        self.snap("aniso")
        self.finish()


# ==========================================================================
# S16 -- positivity, conservation, consistency  (cues 125-136)
# ==========================================================================
class S16(SyncedScene):
    AUDIO_START, AUDIO_END = START["S16"], END["S16"]
    STARS = (40, 23)

    def construct(self):
        header = hdr("Positivity and consistency", 32, "subsubsection*")
        self.add(header)
        # cue 125: f >= 0 and every particle timelike or null
        o = np.array([-4.2, -1.4, 0.0])
        cone = VGroup(Line(o, o + [2.6, 2.6, 0], color=GREY_B, stroke_width=2),
                      Line(o, o + [-2.6, 2.6, 0], color=GREY_B, stroke_width=2))
        rng = np.random.default_rng(3)
        moms = VGroup(*[Arrow(o, o + L * np.array([math.sin(a), math.cos(a), 0]), buff=0, stroke_width=3,
                              color=interpolate_color(BLUE_C, TEAL, abs(a) / 0.78), max_tip_length_to_length_ratio=0.2)
                        for a, L in zip(np.linspace(-0.7, 0.7, 7), rng.uniform(1.4, 2.4, 7))])
        cl = note("every particle: timelike or null momentum", 18, GREY_B).move_to(o + [0.6, -0.55, 0])
        fge = tex(r"f\ge0", 40, YELLOW).move_to([2.4, 1.9, 0])
        self.at(125, Create(cone), LaggedStart(*[GrowArrow(a) for a in moms], lag_ratio=0.1), FadeIn(cl), Write(fge),
                run_time=1.6)

        # cue 126-127: dominant energy condition, cannot be violated
        dec = tex(r"\rho\ \ge\ \sqrt{\gamma^{ij}j_ij_j}", 40, TEAL).move_to([2.4, 0.5, 0])
        decn = note("dominant energy condition", 20, TEAL).next_to(dec, DOWN, buff=0.2)
        self.at(126, Write(dec), FadeIn(decn), run_time=1.0)
        wb = chip("cannot be violated by this matter:\none reason the system is well behaved", YELLOW, 20)
        wb.move_to([2.4, -1.4, 0])
        self.at(127, FadeIn(wb, shift=UP * 0.15), run_time=0.6)
        self.snap("dec")

        # cue 128: Bianchi identity
        self.at(128, FadeOut(cone), FadeOut(moms), FadeOut(cl), FadeOut(fge), FadeOut(dec), FadeOut(decn),
                FadeOut(wb), run_time=0.5)
        bi = tex(r"G_{\mu\nu}=8\pi T_{\mu\nu}\ \Rightarrow\ \nabla_\mu T^{\mu\nu}=0", 38).move_to([0, 1.9, 0])
        bn = note("through the Bianchi identity", 18, GREY_B).next_to(bi, DOWN, buff=0.15)
        self.play(Write(bi), FadeIn(bn), run_time=1.2)
        # cue 129-130: the matter model had better satisfy it on its own -- it does
        it = chip("the matter model had better satisfy this on its own ...  it simply does", YELLOW, 20)
        it.move_to([0, 0.75, 0])
        self.at(129, FadeIn(it), run_time=0.5)

        # cue 131-133: divergence of T
        dv = texm(r"\nabla_\mu T^{\mu\nu}=", r"\int p^\nu\,\mathbf{L}[f]\,d\mu_p", r"+",
                  r"\big(\text{total }p\text{-derivative}\big)", size=34)
        clamp_width(dv, 11.6)
        dv.move_to([0, -0.55, 0])
        self.at(131, Write(dv), run_time=1.5)
        d2 = note("compact support in momentum\n→ vanishes", 17, ORANGE).next_to(dv[3], DOWN, buff=0.2)
        self.at(132, FadeIn(d2), Indicate(dv[3], color=ORANGE), run_time=0.8)
        d1 = note("Vlasov equation\n→ vanishes", 17, TEAL).next_to(dv[1], DOWN, buff=0.2)
        self.at(133, FadeIn(d1), Indicate(dv[1], color=TEAL), run_time=0.8)
        nn = tex(r"\nabla_\mu N^\mu=0\ \ \text{in the same way}", 28, GREY_B).move_to([0, -2.05, 0])
        self.sync(CUES[133].start + 5.0)
        self.play(FadeIn(nn), run_time=0.5)

        # cue 134-136: the Vlasov equation makes Einstein consistent; numerical test
        cons = chip("the Vlasov equation is exactly what makes the Einstein equations consistent", TEAL, 20)
        cons.move_to([0, -2.75, 0])
        self.at(134, FadeIn(cons, shift=UP * 0.15), run_time=0.6)
        self.at(135, FadeOut(nn), FadeOut(it), run_time=0.4)
        test = chip("numerical test: the discrete residual of the conservation law\nmeasures how well we evolve f", YELLOW, 20)
        test.move_to([0, 0.75, 0])
        self.play(FadeIn(test, shift=UP * 0.15), run_time=0.6)
        self.snap("consistency")
        self.finish()


# ==========================================================================
# S17 -- the complete Einstein-Vlasov system  (cues 137-144)
# ==========================================================================
class S17(SyncedScene):
    AUDIO_START, AUDIO_END = START["S17"], END["S17"]
    STARS = (40, 24)

    def construct(self):
        header = hdr("Complete Einstein-Vlasov system", 32)
        self.at(137, Write(header), run_time=0.6)

        # cue 138: the covariant system, then the ADM form
        cov = ev_system_cov().move_to([-3.2, 0.3, 0])
        brace = Brace(cov, RIGHT, color=GREY_B)
        unk = VGroup(tex(r"g_{\mu\nu}(x)", 34, YELLOW), tex(r"f(x,p)", 34, YELLOW)).arrange(DOWN, buff=0.35)
        unk.next_to(brace, RIGHT, buff=0.3)
        ut = note("the unknowns", 18, GREY_B).next_to(unk, UP, buff=0.25)
        self.at(138, FadeIn(cov, shift=RIGHT * 0.2), run_time=0.8)
        self.sync(CUES[138].start + 4.5)
        self.play(GrowFromCenter(brace), FadeIn(unk), FadeIn(ut), run_time=0.8)

        adm1 = tex(r"(\partial_t-\mathcal{L}_\beta)\gamma_{ij}=-2\alpha K_{ij}", 30)
        adm2 = tex(r"(\partial_t-\mathcal{L}_\beta)K_{ij}&=-D_iD_j\alpha+\alpha\left(R_{ij}+KK_{ij}-2K_{ik}K^k{}_j\right)\\"
                   r"&\quad-8\pi\alpha\left[S_{ij}-\tfrac12\gamma_{ij}(S-\rho)\right]", 28)
        adm = VGroup(adm1, adm2).arrange(DOWN, buff=0.35, aligned_edge=LEFT)
        clamp_width(adm, 11.4)
        adm.move_to([0, 0.9, 0])
        adn = note("3+1: the ADM evolution equations", 18, TEAL).next_to(adm, UP, buff=0.25)
        self.sync(CUES[138].start + 8.5)
        self.play(FadeOut(cov), FadeOut(brace), FadeOut(unk), FadeOut(ut), run_time=0.4)
        self.play(FadeIn(adm), FadeIn(adn), run_time=1.0)

        # cue 139: constraints
        cs1 = tex(r"R+K^2-K_{ij}K^{ij}=16\pi\rho", 30, YELLOW)
        cs2 = tex(r"D_j\left(K^j{}_i-\delta^j{}_iK\right)=8\pi j_i", 30, YELLOW)
        cs = VGroup(cs1, cs2).arrange(RIGHT, buff=0.9).move_to([0, -1.5, 0])
        csn = note("and the constraints", 18, YELLOW).next_to(cs, UP, buff=0.2)
        self.at(139, FadeIn(cs, shift=UP * 0.15), FadeIn(csn), run_time=0.7)
        self.snap("adm")

        # cue 140-142: BSSN -- the same three combinations
        self.at(140, FadeOut(adm), FadeOut(adn), FadeOut(cs), FadeOut(csn), run_time=0.4)
        bn = note("in the BSSN variables the matter enters through the same three combinations", 20, TEAL)
        bn.next_to(header, DOWN, buff=0.4, aligned_edge=LEFT)
        b1 = tex(r"\partial_t K\ \ni\ 4\pi\alpha\,(\rho+S)", 34)
        b2 = tex(r"\partial_t\tilde A_{ij}\ \ni\ -8\pi\alpha\,e^{-4\phi}\left[S_{ij}\right]^{\rm TF}", 34)
        b3 = tex(r"\partial_t\tilde\Gamma^i\ \ni\ -16\pi\alpha\,\tilde\gamma^{ij}j_j", 34)
        bs = VGroup(b1, b2, b3).arrange(DOWN, buff=0.55, aligned_edge=LEFT).move_to([-1.2, 0.0, 0])
        self.play(FadeIn(bn), FadeIn(b1, shift=RIGHT * 0.2), run_time=0.8)
        self.at(141, FadeIn(b2, shift=RIGHT * 0.2), run_time=0.6)
        self.play(FadeIn(b3, shift=RIGHT * 0.2), run_time=0.6)
        tf = note("TF: trace-free part;  the rest of each equation is the vacuum right-hand side", 18, GREY_B)
        tf.move_to([0, -2.1, 0])
        self.at(142, FadeIn(tf), Indicate(b2, color=YELLOW), run_time=0.8)

        # cue 143: constraints get source terms
        self.at(143, FadeOut(bn), FadeOut(tf), run_time=0.4)
        c1 = texchip(r"\text{Hamiltonian constraint}:\ \text{source}\ 16\pi\rho", YELLOW, 26)
        c2 = texchip(r"\text{momentum constraint}:\ \text{source}\ 8\pi j_i", YELLOW, 26)
        cc = VGroup(c1, c2).arrange(DOWN, buff=0.3).move_to([0, -2.45, 0])
        self.play(FadeIn(cc, shift=UP * 0.15), run_time=0.6)

        # cue 144: complete system
        fin = chip("together with the Vlasov equation: a complete system", TEAL, 26, fill=0.12)
        fin.move_to([0, 2.0, 0])
        self.at(144, FadeIn(fin, scale=0.9), run_time=0.6)
        self.snap("bssn")
        self.finish()


# ==========================================================================
# S18 -- anatomy of a time step  (cues 145-149)
# ==========================================================================
class S18(SyncedScene):
    AUDIO_START, AUDIO_END = START["S18"], END["S18"]
    STARS = (40, 25)

    def construct(self):
        header = hdr("Anatomy of a time step", 32, "subsubsection*")
        self.at(145, Write(header), run_time=0.5)
        b1 = card("1.  moments\nρ, j_i, S_ij  =  ∫ f ... d³p\nat every spatial point", BLUE, 20).move_to([-4.0, 1.3, 0])
        b2 = card("2.  evolve the metric\nBSSN equations with these\nsources, same gauge as before", TEAL, 20).move_to([4.0, 1.3, 0])
        b3 = card("3.  evolve f\nVlasov equation; needs the metric\nand its first derivatives", ORANGE, 20).move_to([0, -2.45, 0])
        a12 = Arrow(b1.get_right(), b2.get_left(), buff=0.12, stroke_width=4)
        a23 = Arrow(b2.get_bottom(), b3.get_right(), buff=0.12, stroke_width=4, path_arc=0.0)
        a31 = Arrow(b3.get_left(), b1.get_bottom(), buff=0.12, stroke_width=4)
        # cue 146: given the metric and f at t, compute the moments
        giv = note("given the metric variables and f at time t", 20, GREY_B).move_to([0, 2.15, 0]).shift(RIGHT * 0.0)
        self.at(146, FadeIn(giv), FadeIn(b1, shift=DOWN * 0.2), run_time=0.7)
        # cue 147: evolve the metric with sources
        self.at(147, GrowArrow(a12), FadeIn(b2, shift=DOWN * 0.2), run_time=0.7)
        # cue 148: evolve f
        self.at(148, GrowArrow(a23), FadeIn(b3, shift=UP * 0.2), run_time=0.7)
        self.play(GrowArrow(a31), run_time=0.5)
        # cue 149: method of lines -- one large ODE system, RK4
        ode = tex(r"\partial_t\,u=\mathcal{F}(u),\quad u=(\text{metric},\,f)", 28, YELLOW).move_to([0, 0.25, 0])
        mol = note("method of lines: the three pieces are the right-hand\nside of one large ODE system", 17, YELLOW)
        mol.move_to([0, -0.5, 0])
        rk = chip("integrate with RK4, as for vacuum", YELLOW, 18).move_to([0, -1.2, 0])
        self.at(149, Write(ode), run_time=1.0)
        self.play(FadeIn(mol), FadeIn(rk), run_time=0.6)
        self.snap("loop")
        self.finish()


# ==========================================================================
# S19 -- counting: N^3 versus N^6  (cues 150-155)
# ==========================================================================
class S19(SyncedScene):
    AUDIO_START, AUDIO_END = START["S19"], END["S19"]
    STARS = (40, 26)

    def construct(self):
        header = hdr("Counting", 32, "subsubsection*")
        self.add(header)
        # cue 150: the metric lives on a 3D grid
        n = 4
        lat = VGroup(*[Dot(np.array([-5.1 + 0.55 * i + 0.3 * k, 0.2 + 0.55 * j + 0.2 * k, 0]), radius=0.045,
                           color=BLUE_C) for i in range(n) for j in range(n) for k in range(n)])
        lat.move_to([-3.9, 0.7, 0])
        lt = tex(r"\gamma_{ij},\,K_{ij},\dots:\ \ N^3", 32, BLUE_C).next_to(lat, DOWN, buff=0.4)
        l3 = note("the metric lives on a three-dimensional grid", 18, GREY_B).next_to(lt, DOWN, buff=0.15)
        self.at(150, FadeIn(lat), FadeIn(lt), FadeIn(l3), run_time=1.0)

        # cue 151: f lives in six dimensions plus time
        ft = tex(r"f(t,\,x^1,x^2,x^3,\,p_1,p_2,p_3)", 30, ORANGE).move_to([3.0, 2.0, 0])
        fn = note("six dimensions, plus time", 18, GREY_B).next_to(ft, DOWN, buff=0.15)
        self.at(151, Write(ft), FadeIn(fn), run_time=1.1)

        # cue 152: N points per dimension -> N^3 versus N^6
        base = -1.9
        sc = 0.2
        h3, h6 = 6.32 * sc, 12.64 * sc
        bar3 = Rectangle(width=1.1, height=h3, color=BLUE_C, fill_color=BLUE_C, fill_opacity=0.5, stroke_width=2)
        bar6 = Rectangle(width=1.1, height=h6, color=ORANGE, fill_color=ORANGE, fill_opacity=0.5, stroke_width=2)
        bar3.move_to([2.0, base + h3 / 2, 0])
        bar6.move_to([4.4, base + h6 / 2, 0])
        t3 = tex(r"N^3\approx2\times10^{6}", 26, BLUE_C).next_to(bar3, UP, buff=0.12)
        t6 = tex(r"N^6\approx4\times10^{12}", 26, ORANGE).next_to(bar6, UP, buff=0.12)
        axis = Line([1.0, base, 0], [5.4, base, 0], color=GREY_B)
        nn = note("N = 128 points per dimension:  f alone is\n≈ 35 TB in double precision", 16, GREY_B)
        nn.move_to([3.2, base - 0.45, 0])
        self.at(152, Create(axis), GrowFromEdge(bar3, DOWN), GrowFromEdge(bar6, DOWN), run_time=1.2)
        self.play(FadeIn(t3), FadeIn(t6), FadeIn(nn), run_time=0.6)
        self.snap("counting")

        # cue 153-155
        c1 = chip("no way around it", RED, 24).move_to([-3.9, -2.05, 0])
        self.at(153, FadeIn(c1, shift=UP * 0.15), run_time=0.5)
        c2 = chip("the reason numerical Einstein-Vlasov is so much harder than fluids", ORANGE, 20)
        c2.move_to([0, -3.1, 0])
        self.at(154, FadeIn(c2, shift=UP * 0.15), run_time=0.6)
        c3 = chip("... and the reason symmetries are so valuable", TEAL, 22, fill=0.1).move_to([0, -3.1, 0])
        self.at(155, FadeOut(c2), FadeIn(c3, shift=UP * 0.15), run_time=0.6)
        self.finish()


# ==========================================================================
# S20 -- well-posedness and initial data  (cues 156-163)
# ==========================================================================
class S20(SyncedScene):
    AUDIO_START, AUDIO_END = START["S20"], END["S20"]
    STARS = (40, 27)

    def construct(self):
        header = hdr("Well-posedness and initial data", 32, "subsubsection*")
        self.add(header)
        # cue 156-158: what is known
        c = np.array([-3.6, -0.5, 0.0])
        o_out = Circle(radius=2.3, color=RED, stroke_width=3).move_to(c)
        o_mid = Circle(radius=1.55, color=BLUE, stroke_width=3, fill_color=BLUE, fill_opacity=0.12).move_to(c + [0, -0.35, 0])
        o_in = Circle(radius=0.8, color=TEAL, stroke_width=3, fill_color=TEAL, fill_opacity=0.2).move_to(c + [0, -0.8, 0])
        t1 = chip("smooth data: local-in-time existence\nand uniqueness (Choquet-Bruhat)", BLUE, 20).move_to([3.0, 1.5, 0])
        t2 = chip("small data, spherical symmetry:\nglobal existence (Rein and Rendall)", TEAL, 20).move_to([3.0, 0.1, 0])
        t3 = chip("beyond that: the theory is mostly open", RED, 20, dashed=True).move_to([3.0, -1.3, 0])
        l1 = Line(o_mid.get_right(), t1.get_left(), color=BLUE, stroke_width=2)
        l2 = Line(o_in.get_right(), t2.get_left(), color=TEAL, stroke_width=2)
        l3 = Line(o_out.point_at_angle(-0.3), t3.get_left(), color=RED, stroke_width=2)
        self.at(156, Create(o_mid), FadeIn(t1, shift=LEFT * 0.2), Create(l1), run_time=0.8)
        self.at(157, Create(o_in), FadeIn(t2, shift=LEFT * 0.2), Create(l2), run_time=0.8)
        self.at(158, Create(o_out), FadeIn(t3, shift=LEFT * 0.2), Create(l3), run_time=0.8)
        fun = note("part of what makes numerical experiments interesting", 18, YELLOW).move_to([3.0, -2.4, 0])
        self.sync(CUES[158].start + 4.5)
        self.play(FadeIn(fun), run_time=0.5)

        # cue 159: initial data = f_0 + a solution of the constraints
        self.at(159, FadeOut(o_out), FadeOut(o_mid), FadeOut(o_in), FadeOut(t1), FadeOut(t2), FadeOut(t3),
                FadeOut(l1), FadeOut(l2), FadeOut(l3), FadeOut(fun), run_time=0.5)
        idat = tex(r"\text{initial data} = f_0\ +\ \text{a solution of the constraints}", 34, YELLOW).move_to([0, 1.9, 0])
        self.play(Write(idat), run_time=1.0)

        # cue 160-161: subtlety -- sources depend on the metric
        src = tex(r"\rho=\frac{1}{\sqrt{\gamma}}\int f_0\,E\,d^3p,\qquad E=\sqrt{m^2+\gamma^{ij}p_ip_j}", 32).move_to([0, 0.8, 0])
        self.at(160, FadeIn(src), run_time=0.7)
        loop = VGroup(texchip(r"f_0", YELLOW, 30), texchip(r"\rho,\ j_i", BLUE, 30),
                      texchip(r"\text{constraints}", TEAL, 24), texchip(r"\gamma_{ij}", ORANGE, 30)
                      ).arrange(RIGHT, buff=1.0).move_to([0, -0.6, 0])
        arr = VGroup(*[Arrow(loop[i].get_right(), loop[i + 1].get_left(), buff=0.08, stroke_width=3) for i in range(3)])
        back = CurvedArrow(loop[3].get_bottom(), loop[1].get_bottom(), angle=-TAU / 4, color=RED, stroke_width=3)
        bn = note("through E and √γ the sources depend on the unknown metric", 18, RED).next_to(back, DOWN, buff=0.1)
        self.at(161, FadeIn(loop), FadeIn(arr), run_time=1.0)
        self.sync(CUES[161].start + 4.0)
        self.play(Create(back), FadeIn(bn), run_time=1.0)
        self.snap("coupled")

        # cue 162: conformally rescaled momenta
        self.at(162, FadeOut(loop), FadeOut(arr), FadeOut(back), FadeOut(bn), FadeOut(src), run_time=0.4)
        fix = tex(r"\gamma_{ij}=\psi^4\,\tilde\gamma_{ij}", 36).move_to([0, 0.7, 0])
        fx2 = tex(r"f_0\ \text{specified in conformally rescaled momenta }\tilde p_i", 32, TEAL).move_to([0, -0.3, 0])
        fx3 = note("the dependence on the unknown conformal factor ψ becomes explicit", 20, GREY_B).move_to([0, -1.1, 0])
        self.play(Write(fix), run_time=0.8)
        self.play(Write(fx2), FadeIn(fx3), run_time=1.2)
        # cue 163
        lv = chip("details: left for the initial-data video", GREY_B, 22, dashed=True).move_to([0, -2.4, 0])
        self.at(163, FadeIn(lv), run_time=0.5)
        self.finish()


# ==========================================================================
# S21 -- symmetry reduction  (cues 164-172)
# ==========================================================================
class S21(SyncedScene):
    AUDIO_START, AUDIO_END = START["S21"], END["S21"]
    STARS = (40, 28)

    def construct(self):
        header = hdr("Symmetry reduction", 34)
        self.at(164, Write(header), run_time=0.5)
        ch = tex(r"\text{symmetry}\ \Rightarrow\ \text{conserved momenta}\ \Rightarrow\ \text{lower-dimensional phase space}", 30, YELLOW)
        clamp_width(ch, 11.6)
        ch.move_to([0, 1.9, 0])
        self.play(FadeIn(ch), run_time=0.7)

        # ---- spherical symmetry (left) ---------------------------------------
        XL = -3.5
        t1 = chip("spherical symmetry", BLUE, 22).move_to([XL, 1.0, 0])
        sph = VGroup(*[Circle(radius=0.85 * (1 - k / 5), stroke_width=0,
                              fill_color=interpolate_color(ManimColor("#1b2a6b"), ManimColor("#9ad0ff"), k / 5),
                              fill_opacity=0.5) for k in range(5)])
        sph.move_to([XL, -0.35, 0])
        rr = Arrow(sph.get_center(), sph.get_center() + [0.85, 0.0, 0], buff=0, color=YELLOW, stroke_width=4)
        rl = tex(r"r", 28, YELLOW).next_to(rr, UP, buff=0.05)
        self.at(165, FadeIn(t1), FadeIn(sph), GrowArrow(rr), FadeIn(rl), run_time=0.8)
        f1 = tex(r"f(t,\,r,\,p_r,\,L^2)", 34, BLUE_C).move_to([XL, -1.55, 0])
        f1n = note("tangential momentum enters only through L²", 16, GREY_B).next_to(f1, DOWN, buff=0.12)
        self.at(166, Write(f1), FadeIn(f1n), run_time=1.0)
        d1 = tex(r"6\ \to\ 3", 40, YELLOW).move_to([XL, -2.55, 0])
        d1n = note("sources: 1D radial integrals over\ntwo momentum variables", 15, GREY_B).move_to([XL, -3.15, 0])
        self.at(167, Write(d1), FadeIn(d1n), run_time=0.9)
        tb = note("natural test bed:  Rein-Rendall, Olabarrieta-Choptuik", 16, TEAL).move_to([XL, 0.45, 0])
        self.at(168, FadeIn(tb), run_time=0.6)

        # ---- axisymmetry (right) ---------------------------------------------
        XR = 3.5
        t2 = chip("axisymmetry", ORANGE, 22).move_to([XR, 1.0, 0])
        axis = Line([XR, -1.2, 0], [XR, 0.55, 0], color=GREY_B, stroke_width=3)
        ring = Ellipse(width=1.8, height=0.5, color=ORANGE, stroke_width=3).move_to([XR, -0.3, 0])
        ar = Arrow(ring.point_at_angle(-0.9), ring.point_at_angle(-0.3), buff=0, color=ORANGE, stroke_width=4,
                   max_tip_length_to_length_ratio=0.5)
        pl = tex(r"p_\varphi", 28, ORANGE).next_to(ring, RIGHT, buff=0.2)
        self.at(169, FadeIn(t2), Create(axis), Create(ring), FadeIn(ar), FadeIn(pl), run_time=0.9)
        pc = note("exactly conserved along every geodesic", 16, GREY_B).move_to([XR, 0.45, 0])
        self.play(FadeIn(pc), run_time=0.4)
        par = note("a parameter of the particle, not a dynamical variable", 16, ORANGE).move_to([XR, -1.45, 0])
        self.at(170, FadeIn(par), run_time=0.5)
        f2 = tex(r"f(t,\varrho,z,p_\varrho,p_z;\ p_\varphi)", 28, ORANGE).move_to([XR, -2.1, 0])
        f2n = note("four-dimensional phase space for each p_φ", 16, GREY_B).next_to(f2, DOWN, buff=0.12)
        self.at(171, Write(f2), FadeIn(f2n), run_time=0.9)
        ct = note("fits the cartoon method; ∫ dp_φ is one\nmore quadrature in the moments", 15, TEAL).move_to([XR, -3.15, 0])
        self.at(172, FadeIn(ct), run_time=0.6)
        self.snap("sym")
        self.finish()


# ==========================================================================
# S22 -- particle methods  (cues 173-180)
# ==========================================================================
def noisy_hist(n, seed, w=4.6, h=1.4, nb=26):
    rng = np.random.default_rng(seed)
    x = rng.normal(size=n)
    cnt, edges = np.histogram(x, bins=nb, range=(-3.2, 3.2))
    dens = cnt / (n * (edges[1] - edges[0]))
    bw = w / nb
    bars = VGroup()
    for i, d in enumerate(dens):
        hh = max(d / 0.42 * h, 0.012)
        r = Rectangle(width=bw * 0.92, height=hh, stroke_width=0, fill_color=TEAL, fill_opacity=0.75)
        r.move_to([-w / 2 + bw * (i + 0.5), hh / 2, 0])
        bars.add(r)
    xs = np.linspace(-3.2, 3.2, 80)
    curve = VMobject(color=YELLOW, stroke_width=2.5)
    curve.set_points_smoothly([np.array([-w / 2 + (v + 3.2) / 6.4 * w, math.exp(-v * v / 2) / math.sqrt(TAU) / 0.42 * h, 0])
                               for v in xs])
    base = Line([-w / 2, 0, 0], [w / 2, 0, 0], color=GREY_B, stroke_width=1.5)
    return VGroup(bars, curve, base)


def family_chips(active):
    names = ["particle methods", "grid-based Eulerian", "semi-Lagrangian"]
    cols = [ORANGE, TEAL, BLUE]
    g = VGroup(*[chip(n, c, 20, fill=0.18 if i == active else 0.0) for i, (n, c) in enumerate(zip(names, cols))])
    g.arrange(RIGHT, buff=0.5)
    for i, m in enumerate(g):
        if i != active:
            m.set_opacity(0.45)
    return g


class S22(SyncedScene):
    AUDIO_START, AUDIO_END = START["S22"], END["S22"]
    STARS = (40, 29)

    def construct(self):
        header = hdr("Numerical Strategy", 34)
        self.at(173, Write(header), run_time=0.5)
        fam = family_chips(0).next_to(header, DOWN, buff=0.35, aligned_edge=LEFT)
        self.play(FadeIn(fam), run_time=0.7)

        # cue 174: macro-particles with position, momentum, weight; interpolation from the grid
        W, H = 4.8, 3.2
        c = np.array([-3.6, -1.2, 0.0])
        gl = VGroup(*[Line(c + [-W / 2 + W * i / 6, -H / 2, 0], c + [-W / 2 + W * i / 6, H / 2, 0],
                           stroke_width=1, color=GREY_B, stroke_opacity=0.5) for i in range(7)],
                    *[Line(c + [-W / 2, -H / 2 + H * j / 5, 0], c + [W / 2, -H / 2 + H * j / 5, 0],
                           stroke_width=1, color=GREY_B, stroke_opacity=0.5) for j in range(6)])
        rng = np.random.default_rng(12)
        P = c + np.column_stack([rng.uniform(-W / 2 + 0.2, W / 2 - 0.2, 26), rng.uniform(-H / 2 + 0.2, H / 2 - 0.2, 26),
                                 np.zeros(26)])
        mp = VGroup(*[VGroup(Dot(p, radius=0.05, color=ORANGE),
                             Arrow(p, p + 0.35 * np.array([math.cos(a), math.sin(a), 0]), buff=0, stroke_width=2,
                                   color=ORANGE, max_tip_length_to_length_ratio=0.4))
                      for p, a in zip(P, rng.uniform(0, TAU, 26))])
        gn = note("metric grid", 16, GREY_B).next_to(gl, UP, buff=0.1)
        st = tex(r"(x_a,\ p_a,\ w_a)", 30, ORANGE).move_to([2.6, 0.6, 0])
        stn = note("macro-particles: position, momentum, weight", 17, GREY_B).next_to(st, DOWN, buff=0.15)
        self.at(174, FadeIn(gl), FadeIn(gn), LaggedStart(*[FadeIn(m) for m in mp], lag_ratio=0.03), run_time=1.6)
        self.play(Write(st), FadeIn(stn), run_time=0.8)
        # interpolation: grid corners -> one particle
        a = 7
        pa = P[a]
        ix = int((pa[0] - (c[0] - W / 2)) / (W / 6))
        iy = int((pa[1] - (c[1] - H / 2)) / (H / 5))
        corners = [c + [-W / 2 + W * (ix + dx) / 6, -H / 2 + H * (iy + dy) / 5, 0] for dx in (0, 1) for dy in (0, 1)]
        nodes = VGroup(*[Dot(q, radius=0.06, color=TEAL) for q in corners])
        ints = VGroup(*[DashedLine(q, pa, color=TEAL, stroke_width=2) for q in corners])
        itn = note("interpolate the metric and its\nderivatives from the grid", 17, TEAL).move_to([2.6, -0.9, 0])
        self.sync(CUES[174].start + 9.5)
        self.play(FadeIn(nodes), Create(ints), FadeIn(itn), Indicate(mp[a], color=YELLOW), run_time=1.2)

        # cue 175-176: deposit the sources onto the grid
        self.at(175, FadeOut(ints), FadeOut(itn), run_time=0.3)
        dep = VGroup(*[Arrow(pa, q, buff=0.08, color=YELLOW, stroke_width=3, max_tip_length_to_length_ratio=0.25)
                       for q in corners])
        dn = note("deposit each particle's ρ, j_i, S_ij\nonto the grid", 17, YELLOW).move_to([2.6, -0.9, 0])
        self.at(176, LaggedStart(*[GrowArrow(x) for x in dep], lag_ratio=0.1), FadeIn(dn), run_time=1.0)

        # cue 177-178: standard and cheap
        std = chip("the standard method in the literature", GREY_B, 18).move_to([2.6, -2.0, 0])
        self.at(177, FadeIn(std), run_time=0.4)
        chp = chip("cheap: the momentum space is never discretized", TEAL, 18).move_to([2.6, -2.75, 0])
        self.at(178, FadeIn(chp), run_time=0.4)

        # cue 179-180: statistical noise
        self.at(179, FadeOut(dn), FadeOut(std), FadeOut(chp), FadeOut(st), FadeOut(stn), FadeOut(dep), run_time=0.4)
        h1 = noisy_hist(200, 2, 4.4, 1.0).move_to([3.2, 0.5, 0])
        h2 = noisy_hist(20000, 2, 4.4, 1.0).move_to([3.2, -1.3, 0])
        l1 = tex(r"N_p=200", 24, ORANGE).next_to(h1, LEFT, buff=0.25).shift(UP * 0.3)
        l2 = tex(r"N_p=20000", 24, ORANGE).next_to(h2, LEFT, buff=0.25).shift(UP * 0.3)
        nz = tex(r"\text{noise}\ \propto\ 1/\sqrt{N_p}", 34, YELLOW).move_to([3.2, -2.35, 0])
        self.play(FadeIn(h1), FadeIn(h2), FadeIn(l1), FadeIn(l2), Write(nz), run_time=1.4)
        lo = note("worst where the density is low", 17, RED).move_to([3.2, -3.05, 0])
        self.at(180, FadeIn(lo), run_time=0.5)
        self.snap("noise")
        self.finish()


# ==========================================================================
# S22_1 -- Eulerian grid methods and semi-Lagrangian methods  (cues 181-185)
# ==========================================================================
class S22_1(SyncedScene):
    AUDIO_START, AUDIO_END = START["S22_1"], END["S22_1"]
    STARS = (40, 30)

    def construct(self):
        header = hdr("Numerical Strategy", 34)
        self.add(header)
        fam = family_chips(1).next_to(header, DOWN, buff=0.35, aligned_edge=LEFT)
        self.add(fam)
        # cue 181: f on a phase-space grid, conservation form
        W, H = 4.6, 3.0
        c = np.array([-3.7, -1.3, 0.0])
        nx, ny = 9, 6
        gl = VGroup(*[Line(c + [-W / 2 + W * i / nx, -H / 2, 0], c + [-W / 2 + W * i / nx, H / 2, 0],
                           stroke_width=1, color=GREY_B, stroke_opacity=0.45) for i in range(nx + 1)],
                    *[Line(c + [-W / 2, -H / 2 + H * j / ny, 0], c + [W / 2, -H / 2 + H * j / ny, 0],
                           stroke_width=1, color=GREY_B, stroke_opacity=0.45) for j in range(ny + 1)])
        # filled cells = discretized f
        cells = VGroup()
        for i in range(nx):
            for j in range(ny):
                v = math.exp(-(((i - 3.5) / 1.8) ** 2 + ((j - 2.5) / 1.4) ** 2))
                if v > 0.08:
                    r = Rectangle(width=W / nx, height=H / ny, stroke_width=0, fill_color=cmap_color(0.1 + 0.9 * v),
                                  fill_opacity=0.85).move_to(c + [-W / 2 + W * (i + 0.5) / nx, -H / 2 + H * (j + 0.5) / ny, 0])
                    cells.add(r)
        xl = tex(r"x", 24, GREY_B).next_to(gl, DOWN, buff=0.1)
        pl = tex(r"p", 24, GREY_B).next_to(gl, LEFT, buff=0.1)
        cf = tex(r"\partial_tf+\partial_{x}(\dot x f)+\partial_{p}(\dot p f)=0", 28).move_to([2.6, 1.0, 0])
        cfn = note("discretize f directly on the phase-space grid,\nusing the conservation form", 17, GREY_B).next_to(cf, DOWN, buff=0.2)
        self.at(181, FadeIn(gl), FadeIn(cells), FadeIn(xl), FadeIn(pl), run_time=1.0)
        self.play(Write(cf), FadeIn(cfn), run_time=1.0)

        # cue 182: FV, FD, spectral, DG; no noise; exact conservation
        meth = VGroup(chip("finite volume", TEAL, 17), chip("finite difference", TEAL, 17),
                      chip("spectral", TEAL, 17), chip("discontinuous Galerkin", TEAL, 17)).arrange_in_grid(2, 2, buff=0.25)
        meth.move_to([2.6, -0.95, 0])
        self.at(182, LaggedStart(*[FadeIn(m) for m in meth], lag_ratio=0.2), run_time=1.2)
        nn = note("no noise;  exact conservation can be designed in", 17, TEAL).move_to([2.6, -2.1, 0])
        self.sync(CUES[182].start + 6.0)
        self.play(FadeIn(nn), run_time=0.5)

        # cue 183: cost N^6; momentum boundaries must contain supp f
        self.at(183, FadeOut(meth), FadeOut(nn), run_time=0.4)
        cost = tex(r"\text{cost:}\ N^6", 36, RED).move_to([2.6, -0.9, 0])
        bx = DashedVMobject(Rectangle(width=W + 0.1, height=H + 0.1, color=ORANGE, stroke_width=3).move_to(c), num_dashes=60)
        bn = note("the momentum domain must contain\nthe support of f for all time", 17, ORANGE).move_to([3.2, -2.1, 0])
        self.play(Write(cost), Create(bx), FadeIn(bn), run_time=1.2)
        self.play(cells.animate.shift(UP * 0.55), run_time=2.5)
        self.snap("eulerian")

        # cue 184: semi-Lagrangian
        self.at(184, FadeOut(cf), FadeOut(cfn), FadeOut(cost), FadeOut(bn), FadeOut(gl), FadeOut(cells), FadeOut(bx),
                FadeOut(xl), FadeOut(pl), run_time=0.5)
        self.play(fam.animate.become(family_chips(2).next_to(header, DOWN, buff=0.35, aligned_edge=LEFT)), run_time=0.4)
        nodes = VGroup(*[Dot([-2.9 + 0.8 * i, -2.3 + 0.8 * j, 0], radius=0.05, color=GREY_B) for i in range(6) for j in range(5)])
        nodes.move_to([-0.6, -0.9, 0])
        tgt = nodes[3 * 5 + 3].get_center()
        foot = tgt + np.array([-1.05, -0.62, 0])
        tg = Dot(tgt, radius=0.1, color=TEAL)
        ft = Dot(foot, radius=0.1, color=YELLOW)
        back = Arrow(tgt, foot, buff=0.1, color=YELLOW, stroke_width=4)
        tl = tex(r"(x_j,p_k)\ \text{at}\ t^{n+1}", 24, TEAL).next_to(tg, UP, buff=0.12)
        fl = tex(r"\text{foot at}\ t^n", 24, YELLOW).next_to(ft, DOWN, buff=0.12)
        bk = note("follow the characteristic backwards\nfor one time step", 18, YELLOW).move_to([4.2, 1.1, 0])
        self.play(FadeIn(nodes), FadeIn(tg), FadeIn(tl), run_time=0.7)
        self.play(GrowArrow(back), FadeIn(ft), FadeIn(fl), FadeIn(bk), run_time=1.0)

        # cue 185: interpolate; no CFL limit; interpolation errors
        nb = sorted(nodes, key=lambda d: np.linalg.norm(d.get_center() - foot))[:4]
        ints = VGroup(*[DashedLine(foot, d.get_center(), color=TEAL, stroke_width=2) for d in nb])
        ip = note("interpolate f from the\nprevious time level", 18, TEAL).move_to([4.2, 0.1, 0])
        self.at(185, Create(ints), FadeIn(ip), run_time=0.8)
        pros = chip("not limited by a CFL condition", TEAL, 18).move_to([4.0, -1.0, 0])
        cons = chip("price: interpolation errors", RED, 18).move_to([4.0, -1.8, 0])
        self.sync(CUES[185].start + 4.0)
        self.play(FadeIn(pros), run_time=0.4)
        self.sync(CUES[185].start + 7.0)
        self.play(FadeIn(cons), run_time=0.4)
        self.snap("semilag")
        self.finish()


# ==========================================================================
# S23 -- facts from the derivation that constrain the numerics  (cues 186-193)
# ==========================================================================
class S23(SyncedScene):
    AUDIO_START, AUDIO_END = START["S23"], END["S23"]
    STARS = (40, 31)

    def construct(self):
        header = hdr("Numerical Strategy", 34)
        self.at(186, Write(header), run_time=0.5)
        lead = note("a few facts from the derivation constrain every one of these methods", 22, FG)
        lead.next_to(header, DOWN, buff=0.3, aligned_edge=LEFT)
        self.play(FadeIn(lead), run_time=0.5)
        XI, XT = -5.4, -3.6          # icon column, text column (left edge)

        def txt(l1, l2, c2, y):
            a = note(l1, 17, WHITE)
            b = note(l2, 17, c2)
            g = VGroup(a, b).arrange(DOWN, aligned_edge=LEFT, buff=0.1)
            g.move_to([XT, y, 0], aligned_edge=LEFT)
            return a, b

        # row A: velocities in x are bounded by c  ->  CFL
        yA = 1.0
        o = np.array([XI, yA - 0.45, 0])
        cone = VGroup(Line(o, o + [0.8, 0.8, 0], color=GREY_B, stroke_width=2),
                      Line(o, o + [-0.8, 0.8, 0], color=GREY_B, stroke_width=2))
        vs = VGroup(*[Arrow(o, o + 0.7 * np.array([math.sin(a), math.cos(a), 0]), buff=0, stroke_width=3, color=TEAL,
                            max_tip_length_to_length_ratio=0.3) for a in (-0.45, -0.15, 0.15, 0.45)])
        a1, a2 = txt("particle velocities in space are bounded by the speed of light",
                     "so the CFL condition in x is no worse than for the metric", TEAL, yA)
        self.at(187, FadeIn(cone), FadeIn(vs), FadeIn(a1), run_time=0.8)
        self.at(188, FadeIn(a2), run_time=0.5)

        # row B: no bound in momentum
        yB = -0.3
        axp = Arrow([XI - 0.6, yB, 0], [XI + 0.8, yB, 0], buff=0, color=ORANGE, stroke_width=3)
        pb = tex(r"p_i", 24, ORANGE).next_to(axp, RIGHT, buff=0.08)
        b1, b2 = txt("there is no such bound in momentum",
                     "it is the force terms dp_i/dt that control the time step there", ORANGE, yB)
        self.at(189, Create(axp), FadeIn(pb), FadeIn(b1), run_time=0.8)
        self.at(190, FadeIn(b2), run_time=0.5)

        # row C: structure-preserving integrators
        yC = -1.6
        sq = Square(side_length=0.6, color=TEAL, fill_color=TEAL, fill_opacity=0.3, stroke_width=3).move_to([XI, yC, 0])
        sq2 = Square(side_length=0.6, color=TEAL, stroke_width=2, stroke_opacity=0.6).move_to(sq)
        c1, c2 = txt("Hamiltonian flow: symplectic or variational integrators for the particle push",
                     "but H depends on t and the metric evolves: symplectic only approximately", RED, yC)
        self.at(191, FadeIn(sq), FadeIn(sq2), FadeIn(c1), run_time=0.8)
        self.play(ApplyMatrix([[1, 0.7], [0, 1]], sq, about_point=sq.get_center()), run_time=1.5)
        self.at(192, FadeIn(c2), run_time=0.5)

        # row D: diagnostics
        yD = -2.8
        dk = tex(r"N,\ f_{\max},\ \dots", 24, YELLOW).move_to([XI, yD, 0])
        d1, d2 = txt("the conserved quantities give concrete diagnostics:",
                     "particle number, min/max of f, Casimirs, and the residual of the conservation law", YELLOW, yD)
        self.at(193, FadeIn(dk), FadeIn(d1), run_time=0.6)
        self.play(FadeIn(d2), run_time=0.5)
        self.snap("facts")
        self.finish()


# ==========================================================================
# S24 -- the torus  (cues 194-196)
# ==========================================================================
class S24(SyncedScene):
    AUDIO_START, AUDIO_END = START["S24"], END["S24"]
    STARS = (60, 32)

    def construct(self):
        header = hdr("Numerical problem", 34)
        # cue 194: GECo, a stable rotating torus
        R, r, tilt = 1.5, 0.55, 1.0
        c = np.array([-3.3, -0.4, 0.0])
        tor = torus_wire(R, r, tilt, 16, 8, TEAL, 1.4).move_to(c)

        def proj(u, v):
            X = (R + r * math.cos(v)) * math.cos(u)
            Y = (R + r * math.cos(v)) * math.sin(u)
            Z = r * math.sin(v)
            return c + np.array([X, Y * math.sin(tilt) + Z * math.cos(tilt), 0.0])
        rng = np.random.default_rng(6)
        orb = VGroup()
        for _ in range(70):
            u0, v0 = rng.uniform(0, TAU), rng.uniform(0, TAU)
            rv = rng.uniform(0.0, 0.9)
            d = Dot(proj(u0, v0), radius=0.03, color=interpolate_color(YELLOW, WHITE, float(rng.uniform(0, 0.5))))
            d.state = [u0, v0, rv]
            orb.add(d)
        clk = [0.0]

        def spin(group, dt):
            clk[0] += dt
            for d in group:
                u0, v0, rv = d.state
                d.move_to(proj(u0 + 0.9 * clk[0], v0 + 0.4 * clk[0]) if False else proj(u0 + 0.9 * clk[0], v0))
        orb.add_updater(spin)
        geco = code_line([("GECo", YELLOW), (": a stable rotating torus galaxy", FG)], font_size=24)
        geco.next_to(header, DOWN, buff=0.4, aligned_edge=LEFT)
        self.at(194, Write(header), FadeIn(geco), Create(tor), FadeIn(orb), run_time=1.6)

        # cue 195: you are not going to believe it
        nb = note("you are not going to believe it ...", 30, ORANGE).move_to([3.4, 1.6, 0])
        self.at(195, FadeIn(nb, shift=UP * 0.15), run_time=0.5)

        # cue 196: the result is a torus
        n = 160
        xs = np.linspace(-3.2, 3.2, n)
        zs = np.linspace(1.4, -1.4, 70)
        X, Z = np.meshgrid(xs, zs)
        rho = np.exp(-(((np.abs(X) - 1.6) ** 2 + Z ** 2) / (2 * 0.38 ** 2)))
        img = np.zeros((70, n, 4), dtype=np.uint8)
        for i in range(70):
            for j in range(n):
                img[i, j, :3] = CMAP(float(rho[i, j]))
                img[i, j, 3] = 255
        im = ImageMobject(img)
        im.set_height(1.9).move_to([3.4, -0.4, 0])
        cap = note("density in a meridional slice:  a torus,\nexactly what it is meant to be", 20, TEAL).next_to(im, DOWN, buff=0.25)
        self.at(196, FadeIn(im), FadeIn(cap), run_time=0.8)
        self.snap("torus")
        self.finish()


if __name__ == "__main__":
    print("\n".join(ALL_SCENES))