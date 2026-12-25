# RMHD Variational Integrator -- Manim Video

A Manim Community Edition animation covering the YouTube lecture script
on Kraus, Tassi & Grasso, "Variational Integrators for Reduced
Magnetohydrodynamics" (arXiv:1511.09314v2).

## IMPORTANT -- read this first

This script was written and **syntax-checked** (`python -m py_compile`,
plus an AST-based scan for a couple of known failure modes -- LaTeX
macros accidentally placed inside plain-text mobjects, non-raw strings
containing backslashes) in a sandbox that had **no network access** and
did not have `manim` or `dvisvgm` installed, so it could not actually be
rendered before being handed to you. The system libraries Manim needs
(cairo, pango, texlive) were present, just not the `manim` package or
`dvisvgm` itself, and neither could be installed offline.

In short: this is believed-correct, careful Manim code, but you are the
first to actually render it end to end. If a specific scene errors out,
Manim's traceback will point you at the exact `MathTex(...)` string or
line that failed -- see the troubleshooting notes at the bottom of
`rmhd_manim.py` for the most likely culprits.

## Setup

```bash
pip install -r requirements.txt
# system dependencies (Ubuntu/Debian):
sudo apt install libcairo2-dev libpango1.0-dev ffmpeg \
                  texlive texlive-latex-extra dvisvgm
```

(macOS: `brew install cairo pango ffmpeg mactex dvisvgm`, then
`pip install manim`. Windows: see the official Manim install guide --
the LaTeX + dvisvgm step is the part people usually trip on.)

## Render one scene (fast preview)

```bash
manim -pql rmhd_manim.py OpeningScene
```

Scene names (in narration order): `OpeningScene`, `IntroductionScene`,
`VariationalIntegratorsScene`, `RMHDScene`, `FormalLagrangianScene`,
`ConservationLawsScene`, `ElectronInertiaScene`, `SymmetrisationScene`,
`DiscreteActionPrincipleScene`, `DiscreteConservationLawsScene`,
`NumericalMethodsScene`, `ValidationScene`, `RandomTestScene`.

## Render everything and stitch into one video

```bash
bash render_all.sh l   # low quality, fast preview (480p15)
bash render_all.sh h   # final quality (1080p60)
```

This renders each scene with `manim`, then concatenates them in order
with `ffmpeg` into `full_video_<quality>.mp4`. If your installed Manim
version names its output-quality folder differently than expected
(`media/videos/rmhd_manim/<height>p<fps>/`), the script will tell you
exactly which file it couldn't find -- adjust the `QUALITY_DIR` mapping
near the top of `render_all.sh` to match.

## What's in `assets/`

- `assets/validation/*.png` -- real output from an actual, independently
  validated Python implementation of this paper's variational integrator
  (Newton-GMRES solve of the implicit Arakawa/Crank-Nicolson scheme).
  These are genuine simulation results, not mockups: Orszag-Tang vortex
  current density + conservation-error plot, and current-sheet
  ideal-vs-electron-inertia psi contours + conservation-error plot.
- `assets/turbulence/frame_*.png` -- 51 frames from a short reduced-MHD
  turbulence run with the same solver, used as an illustrative flipbook
  in `RandomTestScene`. As the on-screen caption in that scene says:
  this is plain RMHD turbulence for visual interest, **not** a validated
  Kinetic-Alfven-wave / gyrofluid simulation (that would need a different,
  more complete model than the one in this paper).

## Known things to double check once you can actually render

See the `TROUBLESHOOTING NOTES` docstring at the very bottom of
`rmhd_manim.py`. The short version: a checkmark glyph that might not be
in your font, and the `ImageMobject` flipbook technique in
`RandomTestScene` (a standard community workaround for "playing a
video" in Manim, since there's no first-class video-embedding mobject
in core Manim).
