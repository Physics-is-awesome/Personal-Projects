# zeitlin-sphere

A Fortran 2008 implementation of the **Zeitlin su(N) model of 2D incompressible Euler flow on the sphere**
(finite-mode "matrix hydrodynamics"), advanced with a fixed-step **isospectral Lie–Poisson integrator**
(the isospectral midpoint method of Modin & Viviani), with an optional **adaptive time-step layer** (§4a).
It is intended as a verified baseline for later research on structure-preserving integrators.

**In scope:** the model, one geometric integrator (+ an optional non-geometric RK4 *reference*), two step-size
controllers around it (§4a), five initial conditions, diagnostics, a verification framework, output and plotting tools.
**Out of scope (deliberately not implemented):** rank reduction, metriplectic dynamics, viscosity/forcing, MHD,
new Lie–Poisson discretisations, Newton–Krylov solver.

All conventions and derivations are in [`docs/CONVENTIONS.md`](docs/CONVENTIONS.md); this README states
what the code does and what it does *not* guarantee.

## 1. What is (and is not) preserved — read this first

| property | status for `isospectral_midpoint` |
|---|---|
| spectrum of `W` (hence all Casimirs `Tr Ω^k`), skew-Hermiticity, trace | preserved to **round-off** (unitary similarity `W_{n+1} = Q W_n Q†`), **independently of the nonlinear-solver tolerance** |
| Hamiltonian `H` | **not** exactly conserved: bounded `O(h²)` oscillation. (Exact conservation of `H` would need an exact Lie–Poisson map **and** an energy-preserving scheme; this method is neither claimed nor provided.) |
| Lie–Poisson (Poisson-map) property | holds only if the implicit stage equation is solved exactly; in practice to the configured solver tolerance |
| time reversibility, order 2 | yes for fixed steps (verified numerically, see below). Adaptive `error_control` is **not** reversible; `reversible_density` is (§4a) |
| variable step sizes | spectrum/Casimirs are still preserved to round-off for **any** step sequence (the step is `Q W Qᵀ` with unitary `Q`); `H` stays only near-conserved |
| nonlinear solver | plain **Picard** fixed-point iteration (Modin & Viviani use Newton). It converges only for `h N ω_max/4 ≲ 1` (CFL-like). Failure to converge is detected, reported, and by default aborts the run |

The RK4 option is the usual non-geometric method for comparison; it does **not** preserve Casimirs
(measured max Casimir error `3.3e-5` vs `1.6e-13` for the isospectral midpoint method on the same long `N=16` run in `test_integrator`).

## 2. Model summary

`dW/dt = (1/ħ)[Δ_N^{-1}W, W]`, `W ∈ su(N)`, `N = lmax+1`, `ħ = 2/√(N²−1)`; `Ω = −iW` Hermitian,
`T_lm` matrix spherical harmonics with `(4π/N)Tr(T_lm†T_l'm') = δ`; `H = ½Σ|ω_lm|²/(l(l+1))`;
`C_k = Tr Ω^k`, `C_2 = N ω_rms²`. Derivations: [`docs/CONVENTIONS.md`](docs/CONVENTIONS.md).
The Laplacian is applied and inverted in **O(N²)** via per-diagonal tridiagonal solves
(`dpttrf/dpttrs`), the commutator uses two `zgemm` calls (O(N³)), the nonlinear solve one LU
factorisation (`zgetrf`) per Picard iteration.

Literature:
* V. Zeitlin, *Finite-mode analogs of 2D ideal hydrodynamics: coadjoint orbits and local canonical structure*, Physica D **49** (1991) 353–362.
* J. Hoppe, PhD thesis, MIT (1982) (origin of the matrix harmonics / membrane–matrix correspondence).
* J. Hoppe & S.-T. Yau, *Some properties of matrix harmonics on S²*, Commun. Math. Phys. **195** (1998).
  *Citation caveat:* the existence and title of these two references were confirmed, but the thesis title and the
  volume/pages of the Hoppe–Yau paper were not independently verified in this project — check them before citing.
* K. Modin & M. Viviani, *Lie–Poisson methods for isospectral flows*, Found. Comput. Math. **20** (2020) 889–921, arXiv:1808.02827.
* K. Modin & M. Viviani, *A Casimir preserving scheme for long-time simulation of spherical ideal hydrodynamics*, J. Fluid Mech. **884** (2020) A22, doi:10.1017/jfm.2019.944.

## 3. Requirements and build

* Fortran 2008 compiler (developed with gfortran), **BLAS and LAPACK** (any implementation; the reference
  libraries `-lblas -llapack` suffice; results below were obtained with reference BLAS/LAPACK).
  Used routines: `zgemm`, `zheev`, `zgetrf/zgetrs`, `dstev`, `dpttrf/dpttrs`, `dpotrf/dpotrs`.
* Optional **HDF5 with Fortran bindings** (`libhdf5_fortran`, `libhdf5hl_fortran`) for snapshots. Without
  it the code writes a documented raw-binary/CSV fallback (§6); nothing is dropped.
* Optional: Python 3 with `numpy`, `matplotlib`, `h5py` for the scripts in `scripts/`.

```sh
make                  # build/zeitlin, build/zeitlin_verify, build/test_*   (HDF5 autodetected)
make HDF5=0           # force the binary fallback
make test             # unit + regression tests
# or with CMake:
cmake -S . -B build-cmake && cmake --build build-cmake && ctest --test-dir build-cmake
```

Compiler flags (Makefile): `-std=f2008 -Wall -Wextra -fimplicit-none -fcheck=all -ffpe-trap=invalid,zero,overflow -O2 -g`.
Floating-point traps are **on**: NaN/Inf production aborts the run instead of propagating.

## 4. Running

```sh
./build/zeitlin config/sample.toml [output_dir]     # exit code 0 ok, 3 = run aborted (see message)
```

The configuration is a strict TOML subset (quoted strings; arrays on one line). **Every physical and
numerical key is required — there are no hidden defaults — and unknown keys are an error.** See
[`config/sample.toml`](config/sample.toml), annotated key by key. Sections: `[model]` (`lmax`),
`[initial_condition]`, `[time]` (`dt`, `t_final` must be an integer multiple of `dt` unless `[adaptive]` is used), `[integrator]`
(`isospectral_midpoint` | `rk4`), `[nonlinear_solver]` (`tol_abs`, `tol_rel`, `max_iter`, `on_failure`,
`euler_predictor`), `[output]`, `[diagnostics]`, optional `[adaptive]` (§4a).

Initial conditions (`[initial_condition].type`):

| type | description | normalisation |
|---|---|---|
| `single_mode` | `ω ∝ Y_lm + c.c.` (`l`, `m`) | RMS = `amplitude` |
| `smooth_modes` | modes `1 ≤ l ≤ lcut` with Gaussian envelope `exp(−l²/2σ²)` and **deterministic** golden-ratio pseudo-phases (no RNG) | RMS = `amplitude` |
| `vortices` | superposition of smooth vortices at (lon, lat, circulation, κ); kernel `κe^{κ(cosγ−1)}/(2π(1−e^{−2κ}))` | RMS = `amplitude` |
| `random_spectrum` | Gaussian-random coefficients for `lmin ≤ l ≤ lcut` with expected shell enstrophy `Σ_m|ω_lm|² ∝ l^{-slope}`; **deterministic seed** (portable Park–Miller generator: same seed ⇒ identical field with any compiler) | RMS = `amplitude` |
| `coefficients` | spherical-harmonic coefficients from a text file (`l m Re Im`, `m ≥ 0`; reality fixes `m < 0`) | **verbatim** |

Each run writes `config_used.toml` (every value actually used, plus compiler version/options).

## 4a. Adaptive time stepping (optional `[adaptive]` section)

Without an `[adaptive]` section (or with `mode = "fixed"`) the code is the fixed-step code described above, unchanged
(`t_final` must be an integer multiple of `dt`). With it, `[time].dt` is the **initial** step and the multiple-of-`dt` check is dropped.
Two controllers (module `step_controller`, derivations in [`docs/CONVENTIONS.md`](docs/CONVENTIONS.md) §10; sample configs
[`config/adaptive_error.toml`](config/adaptive_error.toml), [`config/adaptive_reversible.toml`](config/adaptive_reversible.toml)):

| `mode` | what it does | keys (all required, no defaults) |
|---|---|---|
| `error_control` | local-error control by **step doubling** (one step `h` vs two of `h/2`), scaled error `‖W_{h/2,h/2}−W_h‖/(2^p−1) / (tol_abs + tol_rel‖W‖)`, accept if ≤ 1, `h ← h·clamp(safety·err^{−1/(p+1)}, factor_min, factor_max)`. The two-half-step result is propagated (no extrapolation: that would destroy isospectrality). Not reversible. | `tol_abs`, `tol_rel`, `error_norm` (`frobenius`\|`streamfunction`), `safety`, `factor_min`, `factor_max`, `dt_min`, `dt_max`, `max_steps`, `max_rejections`, `on_solver_failure` (`shrink`\|`abort`), `output_dt` |
| `reversible_density` | explicit **time-reversible** step-density control of Hairer & Söderlind (SIAM J. Sci. Comput. 2005, doi:10.1137/040606995, eq. 3.1) around the symmetric midpoint step; `h ≈ ε (Q₀/Q)^gain` for a monitor `Q`. **No error estimate**: accuracy is set by `dt = ε` and must be checked a posteriori. Requires `method = "isospectral_midpoint"`. | `gain`, `monitor` (`rate`\|`stream_norm`), `dt_min`, `dt_max`, `max_steps` |

Behaviour that is deliberate:
* Steps are shortened to land **exactly** on `t_final` and (error control, `output_dt > 0`) on every multiple of `output_dt`; with `output_dt > 0` the
  `*_every` keys in `[output]`/`[diagnostics]` count output events, not steps. A step clipped for landing does not shrink the next proposal.
* Failure is loud: `dt < dt_min`, more than `max_rejections` consecutive rejections, a non-finite estimate, or `max_steps` reached before
  `t_final` abort the run (exit code 3). An unconverged Picard solve is a counted rejection (`shrink`) or an abort. In `reversible_density` a solver
  failure cannot be repaired by shrinking (it would break the symmetry), so it is handled by `[nonlinear_solver].on_failure` as in fixed-step runs.
* The run summary reports rejected steps (error / solver) and the range of step sizes used; `diagnostics.csv` has an `error_estimate` column (last accepted step; 0 outside `error_control`).
* The monitor is a modelling choice. `stream_norm` was found to be **nearly inert** on every flow tested (`dt` varies by ~0.1 %); `rate` is recommended.

**What was measured (and what was not).** On the vortex problem (`N = 24`) and the other flows tried, the optimal step is nearly constant in time, so adaptivity
does **not** pay: at equal error, error control needs 1.3–3× more Picard iterations than fixed steps (table below). Its value is robustness against a badly
chosen `dt` and a quantitative local-error knob, not speed on these flows. No drift of `H` was observed in any mode, which is an observation on these runs, not a guarantee.
The Picard stability limit (§1) is **not** removed by adaptivity: the controllers do not know about it, they only react to a failed solve.

## 5. Verification — one command

```sh
scripts/run_tests.sh
```

runs, and exits non-zero if any of them fails: (1) build; (2) unit/regression tests (`test_basis`,
`test_laplacian`, `test_commutator`, `test_invariants`, `test_integrator`, `test_regression`, `test_adaptive`);
(3) `zeitlin_verify config/verify.toml`; (4) an end-to-end run whose output is re-checked by an
**independent NumPy implementation** (`scripts/verify_output.py`: dense double-commutator Laplacian,
`H`, Casimirs and spectrum recomputed from the stored snapshots); (5) the no-HDF5 fallback build and its
output; (6) negative tests (unknown/missing config key, non-converging solver, `t_final` not a multiple
of `dt`, invalid `[adaptive]` settings must all fail loudly); (7) end-to-end adaptive runs (both controllers) re-checked by the NumPy script.

`zeitlin_verify` writes, to `output/verification/`: `temporal_convergence.csv`, `spatial_convergence.csv`,
`reference_rossby_haurwitz.csv`, `adaptive_tolerance_sweep.csv`, `work_precision.csv`, `adaptive_long_run.csv`,
`adaptive_history_{fixed,error_control,reversible_density}.csv`, `verification_summary.txt` (PASS/FAIL per criterion). All tolerances are
in `config/verify.toml`, nothing is hard-coded. Criteria:

1. **Conservation.** Spectrum (Hermitian eigensolver), Casimirs `Tr Ω^{2,3,4,6}`, `|Tr W|`, `‖W+W†‖_F`
   at round-off tolerances; the Hamiltonian is checked against a *looser* bound reflecting its `O(h²)`
   behaviour (it is not claimed to be exact).
2. **Temporal convergence** at `h, h/2, h/4, h/8`; `p_obs = log2(E(h)/E(h/2))` against a documented
   reference (classical RK4 at `h0/2^3/4`, with its own self-error estimate checked to be ≪ the finest
   error). Required: `|p_obs − 2| ≤ order_tolerance` for the isospectral midpoint method, and `≈ 4` for RK4.
3. **Spatial convergence.** One initial vorticity (identical spherical-harmonic coefficients, truncated)
   evolved at several `lmax` and compared with `lmax = 63` on a common grid and in common coefficients.
   Both reference and coarse runs use RK4 with small `dt` so that time error does not contaminate the
   spatial error — *this was necessary*: with the isospectral midpoint method the time error depends on
   `N` (`~(hNω)²`) and distorted the first version of this study. The study also verifies that halving
   `dt` changes the spatial error by `< tol_spatial_dt_consistency`.
4. **Exact solution.** The Rossby–Haurwitz wave (CONVENTIONS §7), which solves the matrix equations exactly.
5. **Adaptive stepping** (`[verification_adaptive]`, optional). (a) Tolerance sweeps `1e-3 … 1e-7` against the exact Rossby–Haurwitz solution and the RK4 vortex
   reference: eigenvalue error at round-off, monotone error decrease, and fitted slope `d log err/d log tol` at the finest tolerance within `slope_tolerance` of
   `p/(p+1) = 2/3` (the vortex check is skipped if the reference limits the error). (b) Work–precision table. (c) Long runs (`T = 30`) in `fixed`,
   `error_control` and `reversible_density` modes: no abort, round-off spectrum/Casimir errors, and an upper bound on the Hamiltonian error; the drift slope is reported but **not** asserted.

### Results from the runs recorded in this repository (gfortran, reference BLAS/LAPACK)

Values below were copied from `output/verification/verification_summary.txt` and the test logs produced by
`scripts/run_tests.sh`; re-run to reproduce. They are not a guarantee on other platforms.

| quantity | measured |
|---|---|
| isospectral midpoint, observed temporal order vs RK4 reference (levels 2→4) | 1.91, 1.98, 1.99 |
| isospectral midpoint, observed order vs **exact** Rossby–Haurwitz solution | 1.93, 1.98, 1.995 |
| RK4, observed order (reference run / exact solution) | 4.00 / 4.00 |
| conservation run (`N=24`, 64 steps, vortices): max spectrum error / Casimir errors | 2e-15 / 4e-15 … 1e-14 |
| same run, `|Tr W|` / `‖W+W†‖_F` | 2e-15 / 0 |
| same run, max Hamiltonian relative error | 1e-5 (bounded; *not* round-off) |
| long run `N=16` (`test_integrator`): max Casimir error IsoMP / RK4 | 1.6e-13 / 3.3e-5 (max Hamiltonian error IsoMP 2.4e-4, RK4 1.2e-7) |
| one step with a deliberately loose solver tolerance (final residual 6e-4, 2 iterations): eigenvalue error | 7.7e-15 (isospectrality is structural) |
| spatial study (sharp vortices, `t=1.28`): L² vorticity error, `lmax = 11 → 35` | `8.9e-2 → 9.3e-3` |
| spatial study: observed algebraic order between the two finest resolutions | 2.5 (rising: 1.7, 1.9, 2.1, 2.5) |
| spatial study: change of error when `dt` is halved | 5e-8 |
| Picard iterations per step, `config/sample.toml` (recorded every 10th step) | 6 |
| adaptive, error control: fitted slope of error vs `tol` (expected 2/3), exact Rossby–Haurwitz / vortex vs RK4 | 0.669, 0.661, 0.667, 0.665 / 0.689, 0.671, 0.666, 0.667 |
| adaptive, `test_adaptive`: spectrum / Casimir error with variable steps | 6.9e-15 / 4.0e-14 |
| adaptive, `test_adaptive`: reversibility of the `(W,ρ)` scheme (`stream_norm` / `rate`) | 6.0e-15 / 4.6e-15 |
| long run `T = 30`, vortices, `N = 24`: fixed `dt = 0.01` — steps / max `H` error / spectrum error | 3000 / 3.3e-5 / 8.7e-15 |
| same, `error_control` `tol = 1e-6` (dt 5.7e-3…6.3e-3) | 5063 / 3.0e-6 / 2.5e-14 |
| same, `reversible_density` (`rate`, `ε = 0.01`, dt 9.2e-3…1.1e-2) | 2978 / 3.6e-5 / 1.1e-14 |
| work–precision, vortices (error vs RK4 reference / Picard iterations): fixed `dt = 0.02` | 8.0e-3 / 448 |
| same, error control `tol = 1e-4` | 3.6e-3 / 972 |
| same, fixed `dt = 0.005` vs error control `tol = 1e-5` | 5.1e-4 / 1280 vs 7.6e-4 / 1677 |
| performance, `config/sample.toml` (`N=32`, 500 steps) | 0.66 s total, 1.05 ms/step (this sandbox) |

**Interpretation.** The spatial convergence for sharp vortices is algebraic (order ≈ 2–2.5 in `N` at the
resolutions tested), not spectral; smooth fields converge faster. The pass criterion
(`spatial_min_order`, a sanity bound, not a theorem) is documented in `config/verify.toml`. The
commutator-to-Poisson-bracket error is `O(ħ²) = O(N⁻²)` (observed ratio 4 per doubling of `N`).

## 6. Outputs

In `[output].directory` (or the directory given on the command line):

| file | content |
|---|---|
| `config_used.toml` | the exact configuration used + provenance |
| `diagnostics.csv` | per output step: `H`, relative error; `C_k`, relative errors; eigenvalue error (abs, rel); `|Tr W|`; `‖W+W†‖_F`; `‖W‖_F`; Picard iterations, final residual, converged flag; cumulative iterations/failures; accepted/rejected steps; wall time per step and cumulative; **last column `error_estimate`** (scaled step-doubling error of the last accepted step; 0 for fixed and reversible runs). In adaptive runs `dt` is the size of the last step (a step clipped to land on an output time can be much smaller than the controller's choice) |
| `snapshots.h5` | `/snapshots/<step>/W` (shape `[N,N,2]` in NumPy: `data[i,j,:] = (Re W_ij, Im W_ij)`), `eigenvalues`, attributes `step`, `time`; complex data are kept complete |
| `fields.h5` | `/theta`, `/phi`, `/fields/<step>/omega`, `psi` stored `[i_θ, j_φ]` |
| `outputs_index.csv` | list of snapshots/fields written |
| `performance.toml` | per-timer seconds, call counts, fractions. Timers are **inclusive** (do not sum) |

**Fallback without HDF5:** `snapshots/snapshot_<step>.bin` (little-endian `complex128`, column-major:
`np.fromfile(f, '<c16').reshape(N, N, order='F')`) + `.meta` (step, time, `N`, eigenvalues), and
`fields_<step>.csv` (`theta,phi,omega,psi`). `scripts/zeitlin_io.py` reads either format.
`fields_format` in `[output]` selects `hdf5`, `csv`, `both` or `none`.

Grid: `θ_i = (i−½)π/ntheta` (colatitude, never exactly at the poles), `φ_j = 2π(j−1)/nphi`.

## 7. Plotting

```sh
scripts/plot_all.sh output/sample output/verification
python3 scripts/plot_diagnostics.py output/sample     # H, Casimir, spectrum errors, solver iterations
python3 scripts/plot_vorticity.py   output/sample     # vorticity maps (--field psi for the streamfunction)
python3 scripts/plot_performance.py output/sample     # inclusive timers
python3 scripts/plot_convergence.py output/verification
python3 scripts/plot_adaptive.py    output/verification   # tolerance sweep, work-precision, long-run H error, dt history
```
`plot_diagnostics.py` adds `dt(t)` and error-estimate panels automatically for adaptive runs.

Log-scale error plots draw exact zeros at a floor of `1e-17` (stated on the axis).

## 8. Source layout

`src/`: `precision`, `constants`, `timing`, `lie_algebra` (generators, projections, tridiagonal Laplacian
formula), `matrix_operations` (LAPACK wrappers, commutator), `spherical_harmonics` (continuum reference),
`zeitlin_basis`, `discrete_laplacian`, `zeitlin_model` (RHS), `hamiltonian`, `casimirs`, `integrator_types`
(abstract integrator + step statistics), **`isospectral_integrator`** (the only module containing the
geometric integrator), `rk4_reference`, `configuration`, `initial_conditions`, `field_reconstruction`,
`step_controller` (the two adaptive controllers), `diagnostics`, `data_output`, `simulation` (driver), `error_analysis` (convergence studies),
`main.f90`, `verify_main.f90`. `tests/`: one program per topic (incl. `test_adaptive`) plus `test_utils`. `scripts/`: Python and shell tools.

Adding an integrator: extend `time_integrator_t` (`integrator_types.f90`), implement `step`, register it in
`make_integrator` (`simulation.f90`). The adaptive layer drives any `time_integrator_t` through `step_stats_t`
(`accepted`, `n_rejected`, `error_estimate`); `reversible_density` is restricted to the symmetric `isospectral_midpoint` method.

## 9. Known limitations

* The Picard iteration limits the step to roughly `h N ω_max / 4 ≲ 1`; a Newton–Krylov solver can replace it
  inside `isomp_step` without changing the interface (not implemented).
* `H` is not conserved to round-off by this integrator (§1), with or without adaptive stepping.
* Adaptive stepping gave no efficiency gain on the flows tested (§4a); `reversible_density` has no error estimate; `error_control` is not time-reversible and costs ≥ 3 solves per trial step (one full, two half).
* The `stream_norm` monitor is nearly inactive; other monitors (and `gain` values) were not explored systematically.
* Adaptive results above come from `N = 24–32`, `T ≤ 40` on a handful of initial conditions; they are not a general statement about long-time behaviour.
* Cost is `O(N³)` per step (dense matrix products); no parallelism beyond what the BLAS provides.
* Regression baselines in `test_regression` are **self-generated** (they detect unintended changes, they are not
  independent validation); independent validation is provided by the exact solution, the continuum
  correspondence, and the NumPy re-implementation.
* Only reference BLAS/LAPACK was exercised; tolerances in the regression test allow for different summation order, not different algorithms.
