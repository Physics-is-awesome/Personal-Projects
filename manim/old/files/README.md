# "Can You Destroy a Universe With a Force?" -- Manim source

Two files turn your script into a Manim Community Edition video, staged as a
dark "Doom Emacs"-style buffer editing `universe-force.tex`: a tab bar, a
mode-line, a blinking cursor, syntax-highlighted fake-LaTeX section headers,
org-mode checklists, a terminal-style output block, and a faint starfield on
the more atmospheric scenes.

- **`emacs_theme.py`** -- the shared palette, fonts, and reusable widgets
  (`BufferChrome`, `Cursor`, `code_line`, `checklist_item`, `scale_bar`,
  `starfield`, etc). Import everything from here.
- **`universe_force.py`** -- the 11 scenes, one per section of the script
  (plus a title card and an org-mode table of contents).
- **`render_all.sh`** -- renders every scene and can stitch them into one
  file.

## Requirements

```
pip install manim
# system deps (Ubuntu/Debian): a LaTeX distribution, dvisvgm, ffmpeg
sudo apt-get install texlive-latex-base texlive-latex-extra \
    texlive-fonts-recommended dvisvgm ffmpeg
```

Every scene in this project has already been rendered end-to-end at low
quality as part of building it, so the pipeline is known to work with this
dependency set.

## Rendering

Render one scene while you're iterating (fast, with a live preview window):

```
manim -pql universe_force.py S02_PlanckForce
```

Render everything:

```
./render_all.sh              # draft quality, 480p15
./render_all.sh -qh          # final quality, 1080p60
./render_all.sh -qh concat   # final quality + stitch into final_video.mp4
```

Manim writes output to `media/videos/universe_force/<resolution>/`.

## Scene map

| Scene              | Script section                              |
|---------------------|----------------------------------------------|
| `S00_Title`          | Cold open / title card                        |
| `S00b_Outline`        | Org-mode table of contents (not in the script -- added as a viewer map) |
| `S01_Introduction`    | Introduction                                  |
| `S02_PlanckForce`     | Planck Force                                  |
| `S03_StrikingEarth`   | Striking the Earth with a Planck Force        |
| `S04_Assumptions`     | Assumptions about a Universe                  |
| `S05_Modeling`        | Modeling a Universe                           |
| `S06_Results`         | Results                                       |
| `S07_Interpreting`    | Interpreting the Results                      |
| `S08_Questions`       | General Questions                             |
| `S09_Outro`           | Thank-you / sign-off                          |

## Timing and voiceover

Every `self.wait(...)` call is a placeholder for narration pacing, not a
locked timing track. The easiest workflow:

1. Record (or draft) your voiceover for a section.
2. Render that scene, watch it against the audio.
3. Adjust the `self.wait()` calls (and, if needed, animation `run_time`s) to
   match, then re-render just that scene.
4. Once every scene lines up, mux audio onto each clip (or the concatenated
   `final_video.mp4`) in your video editor of choice, or with ffmpeg.

## Customizing

- **Font** -- change `FONT` at the top of `emacs_theme.py`. It defaults to
  `"DejaVu Sans Mono"` because it's essentially guaranteed to be installed;
  swap in `"JetBrains Mono"`, `"Fira Code"`, or `"Iosevka"` if you have one
  of those available for a more authentic look.
- **Palette** -- also in `emacs_theme.py` (`BG`, `FG`, `BLUE`, `GREEN`, etc).
  It's currently a "Doom One" flavored dark theme.
- **Width safety** -- `place_header()` and `fit_width()` in
  `universe_force.py` / `emacs_theme.py` auto-shrink any text block that
  would otherwise overflow the frame. If you add new text, prefer wiring it
  through `prose()` / `code_line()` and calling `fit_width()` on the result
  rather than hand-placing raw `Text` objects.

## Notes on content fidelity

- The script's own placeholders -- `(Insert movie)` for the simulation
  footage and `(results)` for the Monte Carlo output -- are kept as visible
  placeholders in `S03_StrikingEarth` (a labeled empty panel) and
  `S06_Results` (a terminal block), so it's obvious where to drop in your
  real simulation renders and numeric results.
- The script's own shorthand `\pdv{}{}`  notation (from LaTeX's `physics`
  package) is rendered as plain `\frac{\partial ...}{\partial ...}` in
  `S07_Interpreting` so the video doesn't depend on that extra LaTeX
  package being installed.
- The energy/force numbers used in `S06_Results` and `S07_Interpreting`
  (3.6x10^71) are the figures your script itself states -- this is a
  visualization of your script's own numbers, not independently derived
  physics.
- A couple of names in the "Assumptions" section were normalized for
  readability: the script's "Shoe's" estimates are rendered as "SH0ES"
  (the astronomical survey that name is presumably referring to).
