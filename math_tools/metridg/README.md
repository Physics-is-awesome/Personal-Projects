# metridg — symbolic derivation of DG weak forms (prototype)

Takes a continuous PDE written in conservation form, derives its discontinuous
Galerkin weak form step by step (element partition → integration by parts →
numerical-flux placeholders → face sums → user-selected fluxes), records every
assumption, and checks what can be checked. Built as the foundation for a
metriplectic-bracket → DG generator; see `docs/`.

## Quick start

```bash
pip install sympy numpy scipy pytest
cd metridg
python examples/advection_diffusion.py      # derivation report + LaTeX
python -m pytest tests -q                   # 119 tests, ~15 s
```

```python
from metridg import *

s = System("advection-diffusion", dim=2, periodic=True)
u   = s.field("u")
a   = s.coefficient("a", rank=1, constant=True)
M   = s.coefficient("M", rank=2, symmetric=True, constant=True)
eta = s.coefficient("eta", constant=True)
s.evolve(u, -div(a*u) + div(dot(M, grad(u))))

s.derive()                      # no flux chosen -> open_decisions, never a guess
res = s.derive(flux={"hyperbolic": Upwind(),
                     "parabolic": InteriorPenalty(eta, epsilon=1)})   # SIPG
print(res.report())             # every step, assumption, term + provenance tag
print(res.latex())              # LaTeX (see latex.LATEX_PREAMBLE)
res.verify_certificates()       # re-check IBP / face-sum identities in d = 1,2,3
res.flux_properties             # symbolic consistency + conservation per flux
```

Mixed (auxiliary-variable) systems:

```python
sg = s.field("sigma", rank=1, role="aux")
s.evolve(u, div(sg));  s.define(sg, dot(M, grad(u)))
s.derive(flux={"mixed": LDG(beta=Coeff("beta", 1, constant=True))})
```

## What is verified, and how

* `tests/test_advection.py`, `test_diffusion.py`: generated volume/face/boundary integrands equal weak forms **derived by hand in plain SymPy** (d = 1, 2, 3) for central, upwind, LLF, Rusanov, alternating, SIPG/NIPG/IIPG, LDG; strong vs weak forms; Dirichlet/outflow boundaries.
* Same files, numerical oracle (`numerics1d.py` interprets the *generated* AST on a periodic 1D modal-Legendre mesh): conservation to machine precision, energy conserved (central) / dissipated (upwind), symmetric PSD SIPG matrix, non-symmetric NIPG/IIPG, optimal convergence against exact solutions, under-penalised SIPG correctly reported as non-dissipative.
* `test_ibp_certificates.py`: rank-2 fluxes, gradient terms, refusal to guess for non-conservative products and discontinuous coefficients, term audit through all stages.
* `test_variational_metriplectic.py`: Euler operator, bracket (anti)symmetry, degeneracy, metriplectic heat conduction (hierarchy tests 3–4 at the continuous level).
* `test_vlasov_dg.py`, `test_vlasov_maxwell_landau.py`, `kinetic.py`: phase-space (`x`/`v`) domain tags, curl IBP for Maxwell with central/alternating vector traces, regularized Landau kernel, nonlocal `MetricBracket`/`DiscreteLandauBracket` with matrix-level conservation/H-theorem/steady-state checks, and discrete entropy-gradient helpers.
* `test_phase_space_oracle.py`, `numerics1d1v.py`: a periodic 1D1V tensor-product modal DG oracle that interprets the generated phase-space AST (conservation, central vs upwind energy, convergence for Vlasov free-streaming with and without acceleration).

## Layout

```
src/metridg/  symbolic_core  interface  fluxes  dg_transform  latex
              variational  metriplectic  kinetic  verification
              numerics1d  numerics1d1v
docs/         01_architecture  02_math_spec  03_framework_comparison  04_roadmap
tests/  examples/
```

Not implemented yet: characteristic Maxwell/kinetic Riemann solvers and divergence
constraints, a production discrete Landau collision operator, fully discrete
metriplectic brackets, four-bracket, code generation for Julia/Fortran/C++. See
`docs/04_roadmap.md`.
