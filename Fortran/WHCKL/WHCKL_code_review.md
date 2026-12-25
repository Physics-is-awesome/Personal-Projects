# Review of WHCKL (Wisdom-Holman Jacobi integrator)

I compiled this module-by-module with gfortran to get real compiler diagnostics, and
worked through the Jacobi-coordinate algebra by hand against the standard
Wisdom-Holman / WHFast formulation. Two classes of problems: **it does not compile**,
and **several of the physics/math routines are wrong even once the syntax is fixed**.
There's also no interaction Hamiltonian actually being computed, and `mu`/`M` — the
two arrays the whole Kepler solver depends on — are allocated, zeroed, and never
filled in anywhere.

---

## 1. Build-breaking errors (confirmed by compiling)

| File | Problem |
|---|---|
| `main.F90` | `use corrector` — but `corrector.F90` declares `module symplectic_corrector`. No module named `corrector` exists. |
| `main.F90` | `call init(state, n)` — the `init` module exports a subroutine called `initialize`, not `init`. `init` is only the *module* name. |
| `main.F90` | `state`, `n`, `dt`, `h`, `i` are all used but **never declared**. `IMPLICIT NONE` is set, so this is a hard error, not sloppy style. |
| `main.F90` | `call initial_fundemental_values(state)` passes 1 argument; the subroutine signature takes `(state, dt)`. |
| `init_val.F90` | `real(real_64), intent(out) :: dt = 0.25` — two problems in one line: (a) `real_64` is misspelled (should be `real64`), and (b) **Fortran dummy arguments cannot have default initializers** — that syntax is C++, not Fortran. This alone kills the module. |
| `jacobi.F90` | Declares `module transform` — the *same name* already used by `transform.F90`. Duplicate module definition. On top of that, line 8 is just the bare token `j`, which is a syntax error. This file looks like an abandoned stub; nothing in it is used, and `jacobi_half` actually lives in `interaction.F90` instead. |
| `interaction.F90` | `use transform` will not resolve until `transform.F90` builds cleanly (fine once `jacobi.F90` is removed/fixed), but note `corrector.F90` calls `interaction_step(state, ±b)` — **no such subroutine exists**. `interaction.F90` only defines `jacobi_half` and `cartesian_half`. |
| `kepler.F90` | `kepler_step` calls `kepler_drift(state%qj(:,i), state%pj(:,i), state%mu(i), state%M(i-1), state%G, dt)` — **6 actual arguments**. But `kepler_drift`'s signature is `kepler_drift(state, mu_red, Mcentral, G, dt)` — **5 dummy arguments**, and the first one is declared `type(nbody_state)`, not a real array. gfortran reports rank mismatches, a `REAL(8)` vs `TYPE(nbody_state)` type mismatch, and "more actual than formal arguments." This call cannot work as written. |
| `kepler.F90` | Inside `kepler_drift`, `dot_product(Q0, Q0)`, `dot_product(v0, v0)`, `dot_product(state%qj, state%qj)` are all called on **rank-2 arrays** (`Q0(3,state%n)` etc.). `dot_product` requires rank-1 arguments — this is a compile error, not just a style issue (see next section for why the rank is wrong to begin with). |
| `kepler.F90` | The final position/velocity update uses undeclared variables `f` and `g` (`state%qj = f*Q0 + g*v0`) — the coefficients that were actually computed are named `f_cof` and `g_cof`. |

Net effect: as delivered, **none of the seven source modules successfully build together**. I've listed the exact gfortran errors above so you can check them off as you fix things, but be aware that fixing the syntax will just expose the deeper problems below.

---

## 2. `kepler_drift` is written for the wrong data shape

This is the most structural issue in the file. The docstring says "Solves a SINGLE
KEPLER ORBIT," but the subroutine's `state` dummy argument is declared as the full
`type(nbody_state)`, and `Q0`, `P0`, `v0` are sized `(3, state%n)` — i.e. it's set up
to operate on **the entire Jacobi position array at once**, not on one Jacobi vector.

That's why `dot_product` on `Q0` fails to compile (it's rank-2), and it's why, even if
you forced it to compile with a manual sum over both axes, the physics would be wrong:
`r0 = sqrt(dot_product(Q0,Q0))` would give you a single scalar "radius" mixing every
body's Jacobi vector together, and `state%qj = f*Q0 + g*v0` would apply *one* set of
Lagrange `f`/`g` coefficients to *every* orbit simultaneously. Each Jacobi orbit has
its own semi-major axis, its own `alpha`, its own `f` and `g` — they must be advanced
independently.

**Fix:** `kepler_drift` should take a single 3-vector position, a single 3-vector
momentum, and the two scalars `mu_red` and `Mcentral` (plus `G`, `dt`), operate on
those, and return the updated 3-vectors. `kepler_step` should then loop over
`i = 2, state%n` (see next point) calling it once per Jacobi orbit and writing the
result back into `state%qj(:,i)` / `state%pj(:,i)`.

## 3. `mu` and `M` are never populated

```
init.F90:  state%mu = 0.0_real64
init.F90:  state%M  = 0.0_real64
```

Grepping the whole codebase, that's the *only* place either array is ever written.
Nothing computes the cumulative interior mass `M_i = Σ_{k≤i} m_k` or the Jacobi
reduced mass `mu_i = m_i · M_{i-1} / M_i`. `kepler_drift` divides by `mu_red`
(`v0 = P0/mu_red`), so as soon as it's called, you divide by zero.

The natural place to compute these is inside `cartesian_to_jacobi`, which already
walks `i = 2, n` accumulating `M_total` and could just as easily write
`state%M(i) = M_total` (the value *after* adding body `i`) and
`state%mu(i) = m_current*M_total_before/M_total_after` into the state on each pass.

## 4. Off-by-one indexing into `M`

```fortran
do i = 1, state%n - 1
    call kepler_drift(..., state%M(i-1), ...)
```

For `i = 1` this reads `state%M(0)`, which is out of bounds for a default
lower-bound-1 array — and conceptually it's also the wrong quantity. Jacobi orbit `i`
(the relative vector between body `i` and the COM of bodies `1..i-1`) needs the
*interior mass through body i*, i.e. `M_i`, not `M_{i-1}`. Once `M` is actually being
computed per point 3, this should be `state%M(i)`.

Related: `kepler_step`'s loop bound (`i = 1, state%n-1`) and `jacobi_half`'s loop bound
(`i = 3, state%n`) disagree with each other on what a "Jacobi orbit index" even is.
By this code's own layout, index 1 is the star/COM and indices `2..n` are the real
Jacobi vectors, so **both loops should run `i = 2, state%n`**. As written,
`jacobi_half` silently skips the first planet's Jacobi coordinate (index 2) entirely.

## 5. `jacobi_to_cartesian` does not correctly invert `cartesian_to_jacobi`

I want to flag that `cartesian_to_jacobi` itself is actually **correct** — I checked
its momentum formula against the reduced-mass definition
`P_i = μ_i·dQ_i/dt` by hand and it matches:

```fortran
state%pj(:,i) = (M_total/(M_total+m_current))*state%p(:,i) &
              - (m_current/(M_total+m_current))*Psum
```

is exactly `P_i = (M_{i-1}/M_i)·p_i − (m_i/M_i)·Σp_{k<i}`, which is the standard
Jacobi canonical momentum. Good.

But the reverse transform has two real algebra errors. Solving the forward relations
for the inverse (I did this by hand, and verified it against gfortran-run 2-body
arithmetic) gives:

```
q_i = Q_i · (M_{i-1}/M_i)  +  Rsum/M_i          <-- note the scaling factor on Q_i
p_i = P_i + (m_i/M_i) · Psum                     <-- note: divide by M_i, not M_{i-1}
```

The code has:

```fortran
state%q(:,i) = state%qj(:,i) + Rsum / M_total          ! missing the (M_inner/M_total) factor
state%p(:,i) = state%pj(:,i) + (m_current/M_inner)*Psum ! divides by M_inner instead of M_total
```

Both lines are missing/misusing the `M_inner` vs `M_total` distinction. I confirmed
with a hand-worked 2-body case that the code's formulas do **not** round-trip back to
the original `q`, `p` — the corrected versions above do. This matters a lot here
because `corrector_Z` calls `kepler_step` and `interaction_step` interleaved with
sign-flipped time steps, so any non-involution in the coordinate transform will
accumulate error (and break symplecticity) every single sub-step of the corrector,
not just once per timestep.

## 6. The interaction ("kick") step isn't actually an interaction

```fortran
force = state%G * state%mass(i) * state%M * state%qj(:,i) / (qj2*qjmag)
```

`state%M` is the whole array (size `n`), not a scalar — multiplying a 3-vector by an
`n`-length array is a shape error (and would only silently "work," and only with
wrong numbers, if `n` happened to equal 3). But the deeper issue is conceptual: this
formula is just another central 1/r² pull toward the origin, i.e. it's a second,
redundant, wrong copy of a Kepler force. The actual WH interaction Hamiltonian is the
**planet-planet perturbation term** — it depends on the *pairwise* separations
between the actual (Cartesian/heliocentric) bodies, not on a single body's Jacobi
vector times an array. `kepler_step` already handles the exact two-body piece; this
routine's whole job is to supply the *correction* from mutual planet gravity, and
right now it supplies nothing resembling that.

`cartesian_half` is closer to a real pairwise force calculation, but it has its own
bug and an unexplained hack:

```fortran
dr = state%p(:,i) - state%p(:,j)   ! comment says "displacement vector between objects"
...
if (i == 2 .or. j == 2) cycle      ! silently drops every interaction touching body 2
```

`dr` is built from **momenta**, not positions — despite the comment explicitly
calling it a displacement vector. It needs to be `state%q(:,i) - state%q(:,j)`. And
the hard-coded exclusion of body index 2 from all pairwise forces looks like leftover
debugging code; as it stands your first planet never gravitationally interacts with
anything in this routine.

Also worth flagging structurally: standard WHFast has *one* interaction kick between
the two half Kepler drifts (K(dt/2) → Interaction(dt) → K(dt/2)). This code instead
does Jacobi-kick(dt/2) → convert → Cartesian-kick(dt) → convert → Jacobi-kick(dt/2)
sandwiched inside the two Kepler half-steps — two different, non-equivalent
force routines contributing separately. Even with both fixed individually, splitting
the interaction Hamiltonian into "Jacobi part" and "Cartesian part" evaluated in two
different coordinate frames isn't how WHFast (or any WH variant I'm aware of) is
constructed, and it isn't obviously a valid symplectic splitting on its own. If this
is intentional (a specific scheme from a paper you're implementing), it's worth
double-checking the source derivation, because as written the two kicks look like
duplicated/conflicting force evaluations rather than complementary half-steps of one
consistent Hamiltonian split.

## 7. Units / initial conditions

```fortran
state%mass(1) = 1.0_real64       ! looks like solar masses
state%q(:,2)  = [1.0, 0.0, 0.0]  ! looks like AU
state%G       = 1.16e-11
```

Masses in solar-mass-like units and positions in AU-like units only form a consistent
system with a particular value of `G` — either `G = 1` (if you also rescale time into
"Gaussian" units) or `G ≈ 4π²` (AU³ / (M_sun·yr²)) if time is in years. `1.16e-11` is
neither of those, and it's also not quite SI (`G_SI ≈ 6.674e-11`). Whatever unit
system you intend, `G` needs to match it or every orbit will have the wrong period
and the wrong energy scale from step one.

---

## Summary of what to fix, roughly in dependency order

1. Fix module-name mismatches (`corrector` vs `symplectic_corrector`, `init` vs
   `initialize`) and delete/rewrite the stray `jacobi.F90` (duplicate `transform`
   module + syntax error).
2. Declare `state`, `n`, `dt`, `h`, `i` in `main.F90`; fix the
   `initial_fundemental_values` call/signature; remove the invalid default-value
   dummy-argument syntax in `init_val.F90`.
3. Compute `state%M(i)` and `state%mu(i)` inside `cartesian_to_jacobi` (or right
   after it) instead of leaving them zeroed.
4. Rewrite `kepler_drift` to operate on one Jacobi vector (3-components) at a time,
   with a matching call signature from `kepler_step`; fix the `M(i-1)`→`M(i)`
   indexing; fix the `f`/`g`→`f_cof`/`g_cof` typo.
5. Fix the two algebra errors in `jacobi_to_cartesian` (missing `M_inner/M_total`
   factor on position; wrong denominator on momentum) — verify by checking that
   `cartesian_to_jacobi` → `jacobi_to_cartesian` returns the original `q`, `p`
   exactly, for a 2- and 3-body test case.
6. Replace the `jacobi_half` force law with an actual interaction-Hamiltonian
   gradient (pairwise planet-planet terms transformed into the Jacobi frame), fix
   `cartesian_half`'s `dr` (positions, not momenta) and remove the body-2 exclusion
   unless you can justify it, and rationalize why there are two separate
   interaction routines rather than one.
7. Fix `G`/mass/length unit consistency in `init_val.F90`.
8. Add a convergence check on the Newton iteration in `kepler_drift` (currently
   silently uses whatever `chi` it has after 100 iterations even if it never
   converged).

Once (1)-(5) are in place, I'd suggest a quick sanity test before trusting any
orbits out of it: initialize a 2-body Kepler problem with known analytic period and
energy, integrate a few orbits, and check energy/angular-momentum conservation and
that the period matches — that will catch most remaining sign/unit errors fast.
