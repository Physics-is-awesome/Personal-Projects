"""End-to-end demo: derive, inspect, verify.

    python examples/advection_diffusion.py            (from the repo root)
"""
import pathlib
import sys

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parents[1] / "src"))

import numpy as np

from metridg import *  # noqa
from metridg.numerics1d import Evaluator1D
from metridg.verification import discrete_structure_report, interface_energy_production

# ---------------------------------------------------------------- 1. input
sys_ = System("advection-diffusion", dim=2, periodic=True)
u = sys_.field("u")
a = sys_.coefficient("a", rank=1, constant=True)
M = sys_.coefficient("M", rank=2, symmetric=True, constant=True)
eta = sys_.coefficient("eta", rank=0, constant=True)
sys_.evolve(u, -div(a * u) + div(dot(M, grad(u))))

# --------------------------------------------- 2. nothing is chosen silently
template = sys_.derive()
print("== Without flux choices the derivation stops at placeholders ==")
for d in template.open_decisions:
    print(f"* {d.subject}: {d.question}")
    for opt, why in d.options:
        print(f"    - {opt}: {why}")

# --------------------------------------------------------- 3. choose fluxes
res = sys_.derive(flux={"hyperbolic": Upwind(),
                        "parabolic": InteriorPenalty(eta, epsilon=1)})
print("\n== Derivation report ==")
print(res.report())
print("\nflux properties :", res.flux_properties)
print("certificates ok :", all(res.verify_certificates().values()))

# --------------------------------------------------------- 4. structure
adv = System("adv", dim=2, periodic=True)
ua = adv.field("u")
aa = adv.coefficient("a", rank=1, constant=True)
adv.evolve(ua, -div(aa * ua))
for flux in (Central(), Upwind()):
    r = adv.derive(flux={"hyperbolic": flux})
    _, kappa, verdict = interface_energy_production(r, r.records[0].sym.name)
    print(f"\n{flux.family}: {verdict}")

# ------------------------------------------------------------- 5. LaTeX
out = pathlib.Path(__file__).with_name("advection_diffusion_derivation.tex")
from metridg.latex import LATEX_PREAMBLE
out.write_text("\\documentclass{article}\\usepackage{amsmath,amssymb}\n"
               + LATEX_PREAMBLE + "\\begin{document}\n" + res.latex()
               + "\n\\end{document}\n")
print("\nLaTeX written to", out)
