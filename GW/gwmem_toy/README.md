# Toy model: "Detecting GW Memory in the Next Galactic CCSN"

A compact, from-scratch reimplementation of the **method** in:

> C. J. Richardson, H. Andresen, A. Mezzacappa, M. Zanolin, M. G. Benjamin,
> P. Marronetti, E. J. Lentz, M. J. Szczepańczyk (2024),
> *"Detecting Gravitational Wave Memory in the Next Galactic Core-Collapse
> Supernova,"* Phys. Rev. Lett. **133**, 231401.
> [arXiv:2404.02131](https://arxiv.org/abs/2404.02131)

The paper's idea in one sentence: the slow, secular rise of GW memory from a
core-collapse supernova (CCSN) is smooth and repeatable enough that you can
**matched-filter** for it, even though the usual CCSN GW search strategy
(excess power) can't be used because the >50 Hz emission is stochastic.

## What this toy does and does not reproduce

This is a **pedagogical reimplementation of the pipeline**, not a
reproduction of the paper's results. Three real ingredients are replaced
with synthetic stand-ins:

| Paper uses | This toy uses | Why |
|---|---|---|
| 3D CHIMERA CCSN simulations (D9.6/D15/D25) | The paper's own **analytic fit** (Eq. 1) with the **exact Table I parameters** | We don't have the simulation output, but the paper already reduces each simulation to this fit, so re-using it is not a simplification of the *signal model*, only of its *origin*. |
| Real O3b strain from GWOSC (Hanford + Livingston) | Synthetic stationary Gaussian noise colored to a phenomenological aLIGO-like ASD | No network access to gwosc.org in this environment; real detector noise also has non-Gaussian glitches and spectral lines that the paper's FAP study explicitly has to contend with (e.g. their D15 "glitch" degeneracy) — this toy's noise has none of that. |
| 16384-tap LPF, 2048 s training, 4096 s search | 500-tap LPF, 150 s training, 400 s search | Keeps runtime to about a minute; the AR/Levinson-Durbin math is identical, just at smaller scale. |

Because of the last two simplifications, **absolute detectability numbers
here are not the paper's numbers** — this toy's matched filter is
meaningfully weaker (shorter LPF, shorter background). What *does* carry
over is the pipeline logic and, reassuringly, the qualitative physics:
D25 is confidently detected at 10 kpc, D15 is marginal, D9.6 only
stands out at ~1 kpc and needs a high match threshold to beat its own
false-alarm rate there — all of which mirrors the paper's own conclusions.

## Pipeline map (paper → code)

| Stage | Paper reference | Function |
|---|---|---|
| Synthetic detector noise | stand-in for GWOSC O3b data | `aligo_asd`, `generate_noise` |
| Memory waveform | Eq. 1, Table I | `memory_template`, `MODELS` |
| Distance scaling (D·h → h) | "strains ... at a source distance" | `strain_at_distance` |
| Injection | Fig. 2 flowchart | `inject_signal` |
| 8 Hz high-pass conditioning | "8 Hz high-pass Butterworth filter" | `highpass` |
| Linear Prediction Filter | Eq. 2, Fig. 2/3 | `levinson_durbin`, `train_lpf`, `apply_lpf` |
| Matched-filter correlation | Eq. 3 | `discrete_correlation`, `make_compact_template` |
| Two-detector network statistic | Eq. 4 | `network_statistic` |
| On-source segmentation + FAP | "2 s on-source window", Fig. 5 | `segment_max`, `false_alarm_probability` |

`injection_only_correlation` is a toy-specific speed trick, not something
in the paper: because every stage (high-pass, LPF, correlation) is
*linear*, `corr(noise + signal) = corr(noise) + corr(signal)` exactly.
That lets the whole 3-model × 3-distance grid reuse a single trained LPF
and a single noise realization instead of re-running the expensive
training nine times.

## Files

- `gwmem_toy.py` — the pipeline itself (well-commented, importable).
- `make_figures.py` — runs the full 3×3 grid and writes `figures/*.png`.
- `figures/fig1_templates.png` — analog of Fig. 1 (waveform + high-pass).
- `figures/fig3_asd.png` — analog of Fig. 3 (ASD before/after LPF).
- `figures/fig4_correlation.png` — analog of Fig. 4 (network statistic
  vs. time, at 1 kpc and 10 kpc, with the true injection starred).
- `figures/fig5_fap.png` — analog of Fig. 5 (FAP vs. match threshold).

Run with: `python3 make_figures.py` (needs numpy, scipy, matplotlib;
takes about a minute, dominated by the two LPF training calls).

## Toy results summary

```
Model  Dist [kpc]   ref/bg_std    FAP@0.5
D9.6          1.0         6.95      0.965
D9.6         10.0         0.20      0.995
D9.6        100.0         0.19      0.995
D15           1.0        12.89      0.080
D15          10.0         0.28      1.000
D15         100.0         0.04      1.000
D25           1.0      1281.72      0.000
D25          10.0        13.23      0.065
D25         100.0         0.18      0.995
```

`ref/bg_std` is the network statistic at the injection divided by the
background's standard deviation — a crude SNR proxy. Reading across:

- **D25** is essentially a slam-dunk at 1 kpc, solidly recovered at
  10 kpc (FAP ≈ 6.5% at threshold 0.5), and lost in the noise by 100 kpc.
  This matches the paper's headline claim of memory detection out to
  ~10 kpc for the more energetic models.
- **D15** is comfortably detected at 1 kpc but, with this toy's weaker
  (500- vs. 16384-tap) LPF, falls below the paper's reported 10 kpc
  performance — a fidelity gap, not a physics disagreement.
- **D9.6** never gets fully clean even at 1 kpc (FAP only drops at
  threshold → 1), and its FAP is essentially distance-independent by
  10 kpc because the signal is already noise-dominated — exactly the
  behavior the paper calls out explicitly for this model.

## Honest caveats

- The high-pass + LPF combination removes most of the signal's
  low-frequency power by construction (that's the physics — LVK-band
  detectors have negligible sensitivity below ~10 Hz); what survives is
  mostly the sharp rise/taper edges, so the "template" that's actually
  being matched is more like a pair of short transients than the smooth
  ramp in Fig. 1's top panel. The paper faces the same effect (see their
  Fig. 1 bottom panel) but their much longer LPF training recovers more
  of the signal than this toy's does.
- The synthetic noise is exactly stationary Gaussian by construction, so
  there is nothing here resembling the real "glitch" that the paper
  found sitting suspiciously close to their D15 template — real-data
  non-Gaussianity is the single biggest thing this toy cannot speak to.
- FAP curves use only one background realization per model (a few
  hundred effective 2 s segments), versus the paper's 2048; the curves
  here are correspondingly noisier and shouldn't be read at the
  percent level.
