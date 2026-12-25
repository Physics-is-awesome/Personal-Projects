# Conventions and derivations

This file fixes every normalisation, sign and index convention used by the code and derives the
formulas the code relies on. Section numbers are referenced from the source comments
(§4 Hamiltonian/Casimirs, §5 Laplacian, §7 Rossby–Haurwitz, §8 integrator, §10 adaptive stepping). Every claim marked
**[verified]** is checked by an automated test or by `zeitlin_verify`; claims marked **[derived]**
are derived here and are exercised only indirectly.

## 1. Notation and overview

| symbol | meaning |
|---|---|
| `N = 2j+1`, `lmax = N-1` | matrix dimension; spherical-harmonic truncation (resolved `l <= lmax`) |
| `L_x, L_y, L_z` | Hermitian spin-`j` generators, `[L_a,L_b] = i ε_abc L_c` |
| `ħ = 1/sqrt(j(j+1)) = 2/sqrt(N²-1)` | deformation parameter ("Planck constant" of the quantisation of S²) |
| `W` | vorticity matrix, an element of `su(N)`: skew-Hermitian and traceless |
| `Ω = -i W` | Hermitian partner (`W = iΩ`); `Ω` is the matrix analogue of the vorticity `ω` |
| `Δ_N` | discrete Laplacian, `Δ_N W = -Σ_a [L_a,[L_a,W]]` |
| `B = Δ_N^{-1} W` | matrix streamfunction (mean-free); analogue of `ψ = Δ^{-1}ω` |
| `T_lm` | matrix spherical harmonics, `l = 0..N-1`, `|m| <= l` |

The model is (Zeitlin 1991; Modin & Viviani 2020, JFM 884 A22)

```
dW/dt = (1/ħ) [ Δ_N^{-1} W , W ] .                                          (1.1)
```

It is a finite-dimensional Lie–Poisson system on `su(N)*` and an *isospectral flow*: `W(t)` stays
unitarily similar to `W(0)`, so every Casimir `Tr Ω^k` is exactly conserved by the continuous
system. The Hamiltonian is `H = -(2π/N) Tr(B† W)` (§4).

## 2. Spin-`j` generators

Basis index `i = 1..N` has spin projection `s_i = -j + (i-1)` (ascending), `L_z = diag(s_i)`.
`L_+` has entries `(L_+)_{i+1,i} = a_{i-1}` with `a_k = sqrt((k+1)(N-1-k))`
(0-based `k`, `a_k = 0` for `k < 0` or `k > N-2`), `L_- = L_+†`,
`L_x = (L_+ + L_-)/2`, `L_y = (L_+ - L_-)/(2i)`. Then `[L_a,L_b] = i ε_abc L_c` and
`Σ L_a² = j(j+1) 1`. **[verified]** (`test_basis`: su(2) algebra for several N; N=2 gives the Pauli
matrices).

Row − column of a matrix entry is its **diagonal index** `m` (row index larger than column index
means positive `m`). Since `[L_z, E_{ik}] = (s_i - s_k) E_{ik}`, a matrix supported on diagonal `m`
satisfies `[L_z, X] = m X`.

## 3. Matrix spherical harmonics

`T_lm` (`0 <= l <= N-1`, `-l <= m <= l`) is the rank-`l`, component-`m` tensor operator of the spin-`j`
representation, i.e. the matrix counterpart of `Y_lm`:

* `[L_z, T_lm] = m T_lm`, hence `T_lm` is supported on diagonal `m`; `T_lm` are **real** matrices.
* Condon–Shortley phases: `[L_-, T_lm] = sqrt(l(l+1) - m(m-1)) T_{l,m-1}`, mirroring
  `L_- Y_lm = sqrt(l(l+1) - m(m-1)) Y_{l,m-1}`; `T_ll ∝ (-1)^l (L_+)^l` with positive scale.
* Normalisation `(4π/N) Tr(T_lm† T_l'm') = δ_ll' δ_mm'`. The factor `4π/N` makes the trace pairing
  reproduce the `L²(S²)` pairing (`Tr 1 = N ↔ ∫ dA = 4π`).
* `T_lm† = (-1)^m T_{l,-m}`, the same reality relation as `Y_lm* = (-1)^m Y_{l,-m}`.

Every matrix `Ω ∈ ℂ^{N×N}` has the unique expansion `Ω = Σ_{l=0}^{N-1} Σ_m ω_lm T_lm`; `Ω` is Hermitian
iff `ω_{l,-m} = (-1)^m conj(ω_lm)`, and `Tr Ω = 0` iff `ω_00 = 0` (`T_00 = sqrt(N/4π)·1`).
`W = iΩ` therefore lies in `su(N)` for Hermitian, traceless `Ω`.

**Numerical construction.** Because `Δ_N T_lm = -l(l+1) T_lm`, the `N-|m|` basis matrices `T_lm`,
`l = |m|..N-1`, are the eigenvectors of the real symmetric tridiagonal matrix of §5 on diagonal `m`.
They are computed with `dstev` and stored as an orthogonal matrix `Q^(m)` (rows = eigenvectors),
`T_lm(p) = sqrt(N/4π) Q^(m)(r,p)`, `r = l-|m|+1`, `p` = position along the diagonal. Only the *sign* of
each eigenvector is not fixed by the eigenproblem; it is fixed by the ladder overlap with
`[L_-, T_lm]/sqrt(l(l+1) - m(m-1))`. (Building `T_lm` by repeated `ad(L_-)` from `T_ll` is
exponentially unstable and is **not** used.) At setup the computed eigenvalues are checked against
`l(l+1)`. **[verified]** (`test_basis`: orthonormality, Hermiticity relation, ladder relations on dense
commutators for N = 7 and larger N).

**Correspondence with the sphere.** With `{x_a, x_b} = ε_abc x_c` on the unit sphere,
`[F,G] ↔ iħ {f,g}`, where `F, G` are the matrices with coefficients equal to those of `f, g`. The
commutator therefore converges to the Poisson bracket as `N → ∞`; the error is `O(ħ²) = O(N⁻²)`.
**[verified]** (`test_commutator`: relative error of `[T_l1m1, T_l2m2]` vs `iħ{Y,Y}` for N = 16, 32, 64,
128 decreases by factor 4 per doubling in every tested case — see its `[info]` lines.)

## 4. Hamiltonian, Casimirs, and normalisation

With `ω = Σ ω_lm Y_lm`, `ψ = Δ^{-1}ω`, the continuum energy and its matrix analogue are

```
H = ½ ∫ |∇ψ|² dA = ½ Σ |ω_lm|² / (l(l+1))
H_N = -(2π/N) Re Tr(B† W)   ( = ½ Σ_{l>=1} |ω_lm|² / (l(l+1)) ) .
```

*Derivation.* `B = Δ_N^{-1}W` and `W† = -W`; `Δ_N` is real-symmetric in the `T_lm` basis, so
`B† = -Δ_N^{-1}W`. Then `Tr(B†W) = Tr(Δ_N^{-1}Ω · Ω)` with `W = iΩ`, which equals
`-(N/4π) Σ |ω_lm|²/(l(l+1))` by the normalisation of §3. **[verified]** (`test_invariants`; and
independently in NumPy by `scripts/verify_output.py`, which recomputes `H` from the stored snapshots.)

Casimirs: `C_k = Tr(Ω^k)` (real because `Ω` is Hermitian), for `k = 2, 3, 4, 6` by default; any
power can be requested in the config. Normalisation: `C_2 = Tr(Ω²) = (N/4π) Σ|ω_lm|² = N ω_rms²`, where
`ω_rms² = (1/4π)∫ω² dA`. Hence an initial condition with RMS vorticity 1 has `C_2 = N` exactly
(e.g. `C_2 = 32` for `N = 32`). **[verified]**

**RMS normalisation of initial conditions.** Every built-in initial condition is rescaled so that its RMS
vorticity equals the configured `amplitude`; the `coefficients` type is used verbatim.

## 5. The discrete Laplacian and its inversion

`Δ_N W = -Σ_a [L_a,[L_a,W]]`. The operator `Σ_a ad_{L_a}²` is the quadratic Casimir of the adjoint
action; on the rank-`l` multiplet it equals `l(l+1)`. Hence `Δ_N T_lm = -l(l+1) T_lm` **[verified]**
(`test_laplacian`, also against dense double commutators).

`Σ ad² = ad_z² + ½(ad_+ ad_- + ad_- ad_+)` maps each matrix diagonal into itself and, along diagonal `m`
(`N-|m|` entries, position `p = 1..N-|m|`, column `k = max(0,-m) + p - 1`, 0-based), is the real
symmetric tridiagonal matrix

```
d_p = m² + ½ ( a²_{k+m-1} + a²_k + a²_{k+m} + a²_{k-1} ),      e_p = - a_k a_{k+m}   (couples p and p+1) .
```

This formula has a single implementation (`laplacian_tridiag` in `lie_algebra.f90`), used for
both the basis construction and the solves. Application is O(N²) per matrix. **Inversion** solves the
tridiagonal system on each diagonal with `dpttrf/dpttrs`, O(N²) total (a dense solve would be
O(N⁶) in the Kronecker form). The `m = 0` diagonal is singular (`l = 0` mode: the identity); it is
treated by factorising `-Δ_0 + 11ᵀ/N` (Cholesky) with the identity component removed before and after
the solve, so `B` is traceless. **[verified]** (`test_laplacian`: `Δ_N Δ_N^{-1} W = W` for traceless `W`,
eigenvalue checks, comparison with dense double commutator.)

## 6. The Zeitlin equations and their continuum limit

Write `W = iΩ`, `B = iΨ` (`Ψ = Δ_N^{-1}Ω`, the matrix streamfunction). Then
`[B,W] = -[Ψ,Ω]`, and with `[F,G] ↔ iħ{f,g}` equation (1.1) becomes
`i Ω̇ = (1/ħ)(-iħ{ψ,ω})`, i.e. `ω_t = -{ψ, ω}` with the bracket `{x_a,x_b} = ε_abc x_c`: the
factor `1/ħ` exactly cancels the `ħ` of the commutator–bracket correspondence, so the matrix equation
converges to the continuum Euler equation **with unit time scale**. The scale `1/ħ` is not a free choice,
and the relative orientation of the bracket (the overall sign of the time direction) is fixed by the
check below rather than assumed. **[verified]** `test_invariants`, "RHS vs analytic Rossby–Haurwitz wave
(continuous Euler)": the matrix right-hand side reproduces the continuum Rossby–Haurwitz frequency;
§7 shows that the exact matrix solution has that frequency for every `N`.

## 7. Exact solution: Rossby–Haurwitz wave

Take `ω = a Y_10 + b Y_{l,m} + c.c.` (`a` real, `l >= 2`, `m >= 1`). Write `W_a = iaT_10` and
`W_b = i(b T_lm + c.c.)`. Since `T_10 = c_N L_z` with `(4π/N) Tr(T_10²) = 1` and
`Tr L_z² = j(j+1)N/3`, `c_N = ħ sqrt(3/4π)`. Because `T_10 ∝ L_z`, `ad_{W_a}` acts on diagonal `m` as multiplication by `i a c_N m`:

```
[W_a, T_lm] = i a c_N m T_lm .
```

`B_a = Δ_N^{-1}W_a = -W_a/2` (`l = 1`) and `B_b = -W_b/(l(l+1))` (the `T_lm` modes are `l`-eigenvectors).
Therefore the only non-vanishing terms of (1.1) are

```
dW/dt = (1/ħ) ( [B_a,W_b] + [B_b,W_a] ) = (1/ħ) (1/(l(l+1)) - 1/2) [W_a,W_b] ,
```

(`[B_a,W_a] = [B_b,W_b] = 0` because each `B` is a multiple of its own `W`; `[W_a,W_b]` involves
`T_10` with `T_{l,±m}` only). Inserting `[W_a,T_lm]` gives
`db/dt = -i m α (1/2 - 1/(l(l+1))) b`, i.e.

```
b(t) = b(0) exp( -i m α (1/2 - 1/(l(l+1))) t ),      α = a sqrt(3/4π) ,   a(t) = a .          (7.1)
```

The same frequency holds for the continuum equation on the sphere (the Rossby–Haurwitz wave on a
solid-body rotation `a Y_10`), so (7.1) is an exact solution of *both* the continuum equation and the
matrix model (for every `N > l`). **[verified]** (`error_analysis::rossby_exact_matrix`; the
isospectral midpoint method reaches observed order 1.99–2.00 against it, RK4 4.00.)

## 8. The isospectral midpoint method

Reference: Modin & Viviani, *Lie–Poisson methods for isospectral flows*, Found. Comput. Math. 20
(2020) 889–921, Theorem 4, applied with the one-stage Gauss tableau (`a_11 = 1/2`, `b_1 = 1`). For
`dW/dt = [B(W),W]` with `B(W) = (1/ħ) Δ_N^{-1} W`, step `h`:

```
X = -h (W_n + X/2) B(W~),   Y = h B(W~) (W_n + Y/2),   K = h B(W~) (X/2 + K/2),
W~ = W_n + (X + Y + K)/2,   W_{n+1} = W_n + h [B(W~), W~] .
```

**Simplification used in the code.** Let `Bh = h B(W~)` and `A = I - Bh/2`. Eliminating `X, Y, K`:

```
W~ = A^{-1} W_n A^{-†}     (implicit: Bh depends on W~),
W_{n+1} = A† W~ A = Q W_n Q†,   Q = A† A^{-1} .
```

For the Zeitlin model `B(W)` is skew-Hermitian whenever `W~` is, so `A† = I + Bh/2` and
`Q = (I + Bh/2)(I - Bh/2)^{-1}` is a **Cayley transform, hence unitary**. Consequences:

* `W_{n+1}` is unitarily similar to `W_n` *for any* `W~`: the spectrum, all Casimirs, skew-Hermiticity
  are preserved **to round-off, irrespective of the nonlinear-solver tolerance**.
* Tracelessness: `W_{n+1}` has `Tr W_{n+1} = Tr W_n` (similar matrices); the stage matrix `W~` is skew-Hermitian but
  **not traceless** — it must only be projected onto skew-Hermitian matrices (`skew_project`), never onto `su(N)`.
  (Projecting `W~` onto `su(N)` was a bug in an earlier version of this code that destroyed the Cayley identity;
  `test_integrator` now verifies the stage equations of Theorem 4 against the Cayley form to 1e-15.)
* Order 2, symmetric (time-reversible): `test_integrator` verifies that forward then backward steps return
  the initial state to 1.4e-14.
* The map is a Lie–Poisson map only if the implicit equation is solved *exactly*. The Hamiltonian is therefore
  **not exactly conserved**; it oscillates with a bounded `O(h²)` amplitude (and the deviation depends on the solver tolerance).

**Nonlinear solve.** Picard fixed-point iteration `W~_{k+1} = A_k^{-1} W_n A_k^{-†}` (Modin & Viviani use
Newton). The iteration contracts when `h · ||B|| < 1`-ish; empirically `h N ω_max / 4 ≲ 1` (CFL-like). Convergence
is judged by `||W~_{k+1} - W~_k||_F <= tol_abs + tol_rel ||W_n||_F`; an optional explicit Euler predictor provides
the initial guess. Non-convergence within `max_iter` is reported in `step_stats_t`, flagged in the CSV, and
either aborts the run (`on_failure = "abort"`, exit code 3) or continues with a loud warning
(`"continue"`). It is never silently accepted.

## 9. Output conventions

* Colatitude `θ_i = (i - ½)π/ntheta`, longitude `φ_j = 2π(j-1)/nphi`; fields are stored `[i_θ, j_φ]`.
* HDF5: `W` has shape `[N,N,2]` as seen from NumPy (`data[i,j,:] = (Re W_ij, Im W_ij)`), plus eigenvalues,
  step, time. Raw-binary fallback: `complex128`, little-endian, column-major;
  `np.fromfile(f, '<c16').reshape(N, N, order='F')`. Complex data are never discarded.
* All timers are **inclusive** (the integrator timer contains the nonlinear-solve timer, which contains
  linear-algebra time); they must not be summed.

## 10. Adaptive time stepping

Two controllers wrap the **unchanged** isospectral midpoint step `Φ_h` (module `step_controller`). They share one
structural fact (§8): the step is `W_{n+1} = Q W_n Q†` with `Q` unitary for *any* `h` and any stage matrix, so the spectrum
and all Casimirs are preserved to round-off **for every step-size sequence and every controller tolerance**
**[verified]** (`test_adaptive`: eigenvalue error 7e-15, Casimir error 4e-14 with `dt` varying between rejected and accepted steps;
`zeitlin_verify` long runs ≤ 2.5e-14 / 1.6e-13). The Hamiltonian is still only near-conserved (§8).
Neither controller is claimed to preserve the Lie–Poisson property beyond the solver tolerance.

### 10.1 `error_control`: step doubling

Let `p = 2` be the order of `Φ_h`. For a smooth solution the local error of one step is `C h^{p+1} + O(h^{p+2})`. Taking one step of
size `h` (`W_h`) and two of size `h/2` (`W_{h/2,h/2}`):

```
error(W_h)         = C h^{p+1},
error(W_{h/2,h/2}) = 2 C (h/2)^{p+1} = C h^{p+1} / 2^p,
‖W_{h/2,h/2} − W_h‖ ≈ C h^{p+1} (1 − 2^{-p})   ⇒   est := ‖W_{h/2,h/2} − W_h‖ / (2^p − 1) ≈ error of W_{h/2,h/2}.
```

The scaled error is `err = est / (atol + rtol ‖W_n‖)` with `‖·‖` either the Frobenius norm (`error_norm = "frobenius"`) or the
stream-function norm `‖Δ_N^{-1}(·)‖_F` (`"streamfunction"`, which down-weights small scales by `1/(l(l+1))`). A step is accepted iff
`err ≤ 1`. Because `err ∝ h^{p+1}`, the new step is

```
h_new = h · clamp( safety · err^{-1/(p+1)}, factor_min, factor_max ),
```

with the factor additionally capped at 1 right after a rejection, and with a step that was shortened only to land on an output time or on
`t_final` *not* reducing the next proposal.

* **The propagated state is the two-half-step result, not a Richardson extrapolation.** Extrapolation `(2^p W_{h/2,h/2} − W_h)/(2^p−1)`
  would be order 3 but is a linear combination of two similar matrices and destroys isospectrality, which is the point of the method.
* **Global error.** With a per-step *relative* tolerance `tol` and `h ∝ tol^{1/(p+1)}`, the number of steps is `T/h`, so the global error is
  `(T/h)·tol ∝ tol / tol^{1/(p+1)} = tol^{p/(p+1)} = tol^{2/3}` for `p = 2` (not `tol^1`: the tolerance controls the local error per step, not per unit time).
  **[verified]** `zeitlin_verify` §5a: fitted slopes 0.669 / 0.661 / 0.667 / 0.665 against the exact Rossby–Haurwitz solution and
  0.689 / 0.671 / 0.666 / 0.667 against the RK4 reference for the vortex problem (expected 0.667).
* **Not time-reversible.** The accept/reject logic and the error estimate depend on the direction of travel.
* **Solver failure.** A non-converged Picard solve inside a trial step is treated as a rejection (`on_solver_failure = "shrink"`, factor 0.5,
  counted separately in the statistics) or as a fatal error (`"abort"`). Falling below `dt_min`, more than `max_rejections` consecutive
  rejections, a non-finite estimate, or exceeding `max_steps` before `t_final` are all fatal; nothing is ever accepted silently.

### 10.2 `reversible_density`: explicit symmetric step-density control

Hairer & Söderlind, *Explicit, time reversible, adaptive step size control*, SIAM J. Sci. Comput. (2005),
doi:10.1137/040606995, eq. (3.1). With the step *density* `ρ`, a monitor function `Q(W)` and `G = d ln Q/dt`
(evaluated along the solution, `G = Re⟨∇ln Q, F(W)⟩`), one step is

```
ρ_{n+1/2} = ρ_n + (ε α / 2) G(W_n),     h_n = ε / ρ_{n+1/2},
W_{n+1}   = Φ_{h_n}(W_n),
ρ_{n+1}   = ρ_{n+1/2} + (ε α / 2) G(W_{n+1}),
```

with `ε = time.dt`, `ρ_0 = 1` and `α = gain`. In the continuous limit (`dt = dτ/ρ`, `dρ/dτ = α G`) this is `d ln ρ/dt = α d ln Q/dt`, i.e. `ρ = (Q/Q_0)^α`, so the step is `h ≈ ε (Q_0/Q)^α`:
small steps where the monitor is large.

**Why the augmented scheme is reversible.** The Euler right-hand side is quadratic, `F(−W) = F(W)`. Hence `S(W) = −W` is a reversing
symmetry of (1.1): if `W(t)` solves it, so does `−W(−t)`. The symmetric method `Φ_h` inherits this: `Φ_h(−W) = −Φ_h^{-1}(W)`. If the monitor `Q` is
even in `W`, then `G` is odd, `G(−W) = −G(W)`. Start the scheme from `(−W_{n+1}, ρ_{n+1})`: `ρ'_{n+1/2} = ρ_{n+1} + (εα/2)G(−W_{n+1}) = ρ_{n+1/2}`,
so the same `h_n` is used, `Φ_{h_n}(−W_{n+1}) = −W_n`, and `ρ' = ρ_{n+1/2} + (εα/2) G(−W_n) = ρ_n`. The map on `(W, ρ)` is therefore reversible with
respect to `(W,ρ) → (−W, ρ)` (up to the stored value of `G`, which flips sign) **[verified]** `test_adaptive`: forward `n` steps, flip, `n` steps back,
return error 6.0e-15 (`stream_norm`) and 4.6e-15 (`rate`).

**Monitors** (`monitor`, required; the choice is a modelling decision, not a numerical detail):

| key | `Q` | `G` |
|---|---|---|
| `stream_norm` | `‖Δ_N^{-1}W‖_F` | `Re⟨B, Δ_N^{-1}F⟩ / ‖B‖²`, `B = Δ_N^{-1}W` |
| `rate` | `‖F(W)‖_F` | `Re⟨F, DF(W)[F]⟩ / ‖F‖²`, `DF(W)[V] = (1/ħ)([Δ_N^{-1}V, W] + [B, V])` |

`stream_norm` is nearly inert on the flows tested (it is constant for a single mode and varies `dt` by ~0.1 % otherwise); `rate` varies `ρ` by ~1 % and is
the recommended monitor. Both are even in `W`, as required.

**Limitations.** There is **no local-error estimate** in this mode: accuracy is set by `ε` and has to be checked a posteriori (e.g. by halving `ε`).
Clipping a step or shrinking it after a solver failure would break the symmetry, so neither is done: only the final step is shortened to land on `t_final`,
leaving `[dt_min, dt_max]` is fatal, and an unconverged solve is handled as in fixed-step runs (`[nonlinear_solver].on_failure`).

### 10.3 Exact structural properties used as tests

* **Scale covariance** (`atol = 0`): if `W → λW` then the trajectory scales as `t → t/λ` and the step sequence as `h → h/λ`; checked bitwise for both controllers.
* Exact landing on `t_final` and on every output time (`output_dt`); the output times are exact multiples of `output_dt`.
* Reversibility of the augmented `(W, ρ)` scheme as above.

### 10.4 What was and was not observed

On the flows tested (vortices, random spectrum, merging vortices, `N` = 24–32, `T` = 5–40) the optimal step varies little in time (the CFL-like
restriction of the Picard solver and the smoothness of the solution both depend weakly on time), so adaptivity brings **no efficiency gain**: error control costs 1.3–3×
more Picard iterations than fixed steps at equal error (`work_precision.csv`). No secular drift of `H` was observed in any mode (long runs to `T = 30` and `T = 40`);
the drift slopes written by `zeitlin_verify` are informational and **not** asserted, and this is an absence of observed drift on these runs, not a proof.
