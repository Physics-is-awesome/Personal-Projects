# Axisymmetric Navier–Stokes "collapsing vortex" in Fortran

A Fortran 90 solver for the 3D incompressible Navier–Stokes equations in axisymmetric form
(with swirl), driven by a smooth force so that a collapsing "spinning-top" vortex with the
scalings of OpenAI's Sept 2026 finite-time blow-up flow is an exact solution.

## What this is, and what it is not

OpenAI's claim (*Finite Time Blowup for Navier–Stokes*, 8 Sep 2026; not yet independently
refereed) is: for every ν > 0 there is a smooth, compactly supported force f and a smooth
solution that starts at rest, has bounded kinetic energy, and has sup|u| → ∞ as t ↑ 1.
The flow is axisymmetric: a vortex whose core radius shrinks like ℓ_r ~ τ^{1/2} and whose
core height shrinks more slowly, ℓ_z ~ τ^{1/2-h} (τ = 1 − t, 0 < h < 1/100), with
|u_θ|, |u_z| ~ τ^{-1/2-h} and |u_r| ~ τ^{-1/2}.

The proof defines the force as the momentum residual of the flow, f := R(u,p), and then
spends ~150 pages (self-similar profile construction, oscillatory pulses that supply the
missing momentum flux, an infinite correction cycle) making that residual smooth through
τ = 0. The flow is defined implicitly, so **it cannot be dropped into a time stepper**.

What this code does instead:

* uses the same leading-order scalings with simple Gaussian profiles
  (`gen_forcing.py`: ψ₁ ∝ τ^{-1/2-h} ζ e^{-ρ²-ζ²}, u₁ = u_θ/r ∝ τ^{-1-h} e^{-ρ²-ζ²},
  ρ = r/τ^{1/2}, ζ = z/τ^{1/2-h});
* defines f as the exact residual of that flow (sympy), switched on smoothly from rest;
* integrates the full axisymmetric NS equations numerically and compares with the exact flow.

So the solver is a genuine NS solver and the geometry/scalings are those of the claimed
flow, **but the force of this toy construction is singular as τ → 0** (it grows like
τ^{-3/2-h}; see the force panel). That divergence is exactly what the proof's pulses and
corrections are designed to remove. The runs stop at τ = 0.02. Nothing here demonstrates
or tests a blow-up under a smooth force.

## Files

| file | purpose |
|---|---|
| `gen_forcing.py` | sympy: exact fields and force → writes `forcing_gen.f90` |
| `forcing_gen.f90` | generated Fortran (`case_params`, `eval_exact`, `eval_force`) |
| `ns_axi_blowup.f90` | the solver |
| `verify_forcing.py` | checks the axisymmetric equations and the force against the Cartesian 3D NS residual |
| `plot_results.py` | scaling + snapshot figures (numpy, matplotlib) |
| `plot_balance.py` | term balance of the θ-momentum equation → `balance.png` |
| `plot_forceoff.py` | forced run vs runs where the force is switched off → `forceoff.png` |
| `plot_tracers.py` | tracer-particle paths → `tracers.png` |
| `compare_res.py` | resolution check (80×160, 120×240, 160×320) of the force-off and tracer results → `resolution.png` |
| `render3d.py` | 3D cutaway isosurface stills + MP4 (numpy, scipy, scikit-image, matplotlib, ffmpeg) |

## Build and run

```
python3 gen_forcing.py                    # only needed if you change the profiles
gfortran -O3 -march=native forcing_gen.f90 ns_axi_blowup.f90 -o ns_axi_blowup
./ns_axi_blowup                           # default: 120 x 240 cells, ~4 min on one core
./ns_axi_blowup in.nml                    # or give a namelist file (omit the brackets: they mean "optional")
python3 plot_results.py . 0.01            # second argument = h used in the run
```

Namelist `&input`: `nr nz rmax zmax hh p0 f0 t0 t1 tau_end cfl ndiag tau_snap(:)` plus
`tau_off woff` (force switched off smoothly at τ = tau_off over a time window woff; tau_end < 0 runs past t = 1),
`nframes frame_t0 frame_t1 frame_log` (binary movie frames), and
`ntr_r ntr_z ntr_th tr_rmax tr_zmax t_release` (tracer grid and release time).
Outputs: `history.dat` (columns in its header), `balance.dat`, `snap_NN.dat`, `frames.bin`, `tracers.bin`.

Experiments (the `in.nml` files used are in `examples/<run>/`; copy them next to the binary or `cd` into a run folder):

```
# main run with movie frames and tracers
cd run_base && ../ns_axi_blowup in.nml && cd ..
python3 plot_balance.py run_base 0.01 ; python3 plot_tracers.py run_base 0.01 ; python3 render3d.py run_base 0.01
# force-off runs: run_off_0.30 run_off_0.10 run_off_0.04 (each in.nml has tau_off = X, tau_end = -0.30)
python3 plot_forceoff.py                  # compares them with run_base
```

## Method

Hou–Li variables u₁ = u_θ/r, ω₁ = ω_θ/r, ψ₁ = ψ/r² (regular on the axis), ν = 1:

```
u1_t  + u_r u1_r  + u_z u1_z  − 2 u1 ψ1_z = L5 u1  + F1
ω1_t  + u_r ω1_r  + u_z ω1_z − (u1²)_z    = L5 ω1  + F2          −L5 ψ1 = ω1
u_r = −r ψ1_z,  u_z = 2ψ1 + r ψ1_r,  L5 = ∂rr + (3/r)∂r + ∂zz
```

Cell-centred uniform grid, flux-form r³-weighted Laplacian (no singularity at r = 0),
2nd-order central differences, classical RK4 (dt from the explicit viscous limit and CFL),
banded Cholesky for the Poisson problem, Dirichlet 0 on r = R and z = ±Z. Any viscosity ν
follows from scaling: u_ν = √ν u(x/√ν), f_ν = √ν f(x/√ν) (lengths in units of √ν).

## Checks performed

* `verify_forcing.py`: relative difference between the axisymmetric force and the Cartesian
  residual is ~1e-13 (so the equations above and the generated force are consistent with 3D NS).
* Second-order convergence against the exact flow: relative L² error in u_θ at τ = 0.02 is
  1.7e-2 (80×160) → 6.8e-3 (120×240).
* Fitted exponents over τ < 0.15 (120×240; expected in brackets, h = 0.01):
  u_θ −0.508 (−0.51), u_z −0.490 (−0.51), u_r −0.486 (−0.50), ℓ_r +0.500 (+0.50),
  ℓ_z +0.494 (+0.49), energy +0.470 (+0.47). The u_z, u_r slopes move toward the
  expected values with resolution (80×160: −0.472, −0.469); the core is only ~5 cells wide at the end.
  Because the manufactured flow has these scalings by construction, this checks the solver, not the physics.


## Experiments with the toy flow (what the figures show, 120×240, h = 0.01)

These describe **this toy construction**, not OpenAI's flow.

* **Term balance** (`balance.png`). All terms of the θ-momentum equation scale like τ^{-3/2-h}
  (fitted slopes −1.49 to −1.51). Their sizes, read from the compensated panel: acceleration ∂ₜu_θ ≈ 2.4,
  nonlinear ≈ 19.5, viscous ≈ 28.5, force ≈ 19.5 (units of τ^{-3/2-h}). So the force is about 0.69 of the largest
  term, constant in time: here the force is *not* small compared with the individual terms, and ∂ₜu_θ is about
  10× smaller than they are, i.e. the equation is a balance of large terms. In the proof, by contrast,
  the force must be made smooth, which requires large cancellations that this toy does not have.
* **Force off** (`forceoff.png`). If the force is switched off at τ = 0.30 / 0.10 / 0.04, max|u_θ| peaks at
  6.4 / 11.2 / 18.3 and then decays (to 0.27 / 0.48 / 0.80 at t = 1, and 0.079 / 0.038 / 0.013 at t = 1.3);
  the core radius turns around and grows. This is viscous decay of a vortex that has lost its driving, in a
  finite box with ν = 1. It says nothing about the *unforced* Navier–Stokes problem, which is open.
* **Tracers** (`tracers.png`, 147 particles released at t = 0.4 on a 7 × 7 × 3 grid in (r, z, θ)). Only the 21
  particles released on the equatorial plane z = 0 are carried into the collapsing core: they are drawn
  inward along the plane to the axis and spin up to 3.2–4.3 turns around it by t = 0.98, the count growing
  rapidly as t → 1. The rest circulate on closed meridional loops or are carried along the axis away from the
  equator, and in similarity coordinates they are left behind as the core shrinks (median similarity radius
  of the non-equatorial particles at t = 0.98: 5.3). The seed grid includes z = 0 because 7 is odd.
* **3D render** (`render3d_stills.png`, `render3d.mp4`). Isosurface u_θ = 0.45 max u_θ with a quarter cut away,
  coloured by u_z. In physical space it shrinks to a few cells across; in similarity coordinates the shape stays
  essentially fixed (as designed: the profile is self-similar by construction).

## Resolution check (`compare_res.py`, `resolution.png`)

Force-off runs and the tracer run were repeated at 80×160, 120×240 and 160×320 (same namelists plus `nr, nz`).

* Peak max|u_θ| after removal at τ = 0.10: 11.163 / 11.212 / 11.228 (differences 0.049, then 0.016); at τ = 0.04:
  18.253 / 18.255 / 18.221 (all within 0.2%). max|u_θ| at t = 1 and t = 1.3, the energy, and the core radius at t = 1.3 agree
  to about 0.1% between the two finer grids; the τ = 0.04 energy at 1.3 is 0.000710 / 0.000703 / 0.000702.
* Equatorial tracers: maximum turns at t = 0.98 are 4.18 / 4.30 / 4.33; the differences shrink by about 4× (0.12, then 0.03).
  The median similarity radius of the other tracers is 5.30 / 5.30 / 5.31. Final positions between 120×240 and 160×320 differ by a median
  of 3e-4, but 10% of tracers differ by more than 0.015 and the worst by 0.13, so individual non-equatorial paths
  are less well converged than the statistics above.
* max|u_z| at late times is the least converged quantity: at t = 1.3 it is 2.4e-3 / 2.1e-3 / 1.9e-3 (τ_off = 0.10) and
  1.9e-3 / 1.4e-3 / 1.2e-3 (τ_off = 0.04), still changing by ~10–15% between the two finer grids. These are tiny (≈1e-3 vs peaks of 10–20).
  The kink in the max|u_z| curves is present at all three resolutions, so it is not a numerical artefact;
  its cause (probably the maximum moving between two regions of the flow) has not been checked.
