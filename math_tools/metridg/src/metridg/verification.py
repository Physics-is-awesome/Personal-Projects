"""StructureVerification (Phase IV seed).

Every result is a ``Verdict`` carrying one of four honest statuses:

  proven (conditional)  -- a derivation whose every step is a checked identity,
                           valid under the *listed* assumptions
  formally verified     -- a single symbolic identity checked by SymPy
  numerical observation -- true for the concrete mesh/parameters tested
  literature theorem    -- cited, not re-derived

Nothing here claims that a scheme is structure-preserving because its
continuous parent is.
"""
from __future__ import annotations

from typing import Dict, List

import numpy as np
import sympy as sp

from . import fluxes as fx
from .dg_transform import DGResult, FluxRecord
from .metriplectic import CITED, FAILED, IDENTITY, NUMERICAL, PROVEN, Verdict
from .symbolic_core import (
    Normal, Trace, components, dot, expand_face_ops, mul, Const,
)

N = Normal("F")


# --------------------------------------------------------------------------
# interface energy production for a scalar conservation law, eta(u)=u^2/2
# --------------------------------------------------------------------------
def interface_energy_production(res: DGResult, sym_name: str, dim: int = 2):
    """Face density of d/dt (1/2)||u_h||^2 for  u_t + div(a u) = 0.

    With v = u_h in the generated form and div(a)=0 (so that
    int_K u a.grad u = 1/2 int_dK a.n u^2) one finds, per interior face,

        P_F = [[u]] ( F_hat_n - a.n {{u}} ).

    Returns (P_F, kappa, verdict) with P_F = kappa [[u]]^2.
    """
    rec = next(r for r in res.records if r.sym.name == sym_name)
    nf = next(f for f in res.fluxes.values() if sym_name in f.targets)
    u = fx.state_fields(rec.phi)[0]
    a = fx.linear_jacobian(rec.phi, u)
    Fhat = nf.expression(sym_name)
    up, um = Trace(u, "+"), Trace(u, "-")
    lam = dot(a, N)
    # P = [[u]] F_hat - [[psi.n]],  psi = a u^2 / 2
    P_expr = sp.expand(
        components(expand_face_ops(Fhat), dim)
        * (components(up, dim) - components(um, dim))
        - components(lam, dim) * (components(up, dim) ** 2 - components(um, dim) ** 2) / 2)
    jump2 = (components(up, dim) - components(um, dim)) ** 2
    kappa = sp.simplify(P_expr / jump2)
    kappa = sp.simplify(kappa)
    assum = ["div(a) = 0 and a single-valued (so the volume term is a pure "
             "boundary term)", "v = u_h is an admissible test function",
             "exact integration, continuous time"]
    if kappa == 0:
        v = Verdict("L2 energy conserved by interface terms (P_F = 0)", PROVEN, assum,
                    "-> energy-conservative flux")
    elif kappa.is_extended_nonpositive:
        v = Verdict(f"interface energy production P_F = ({kappa}) [[u]]^2 <= 0 "
                    "(L2-dissipative)", PROVEN, assum)
    else:
        v = Verdict(f"interface energy production P_F = ({kappa}) [[u]]^2 has NO "
                    "definite sign: L2 stability NOT established; it requires "
                    "this coefficient to be <= 0 on every face", FAILED, assum)
    return P_expr, kappa, v


# --------------------------------------------------------------------------
# discrete (matrix) structure report
# --------------------------------------------------------------------------
def discrete_structure_report(Mass: np.ndarray, A: np.ndarray, p: int,
                              tol: float = 1e-10,
                              const_indices=None) -> Dict[str, Verdict]:
    """Analyse  Mass u_t + A u = 0  on a periodic uniform modal mesh.

    ``const_indices`` optionally overrides the default 1D layout (element-wise
    consecutive mode-0 entries, stride ``p+1``) with arbitrary indices of the
    element-constant modes (used by the tensor-product 1D1V oracle).

    Quantities (all NUMERICAL observations):
      * conservation of int u: left null vector (mode-0 indicator)
      * constants in the kernel of A (degeneracy-like: dissipation operator
        annihilates the 'energy' variational derivative H = int u)
      * decomposition A = A_skew + A_sym; E=(1/2)u^T Mass u has
        dE/dt = -u^T A_sym u
    """
    n = A.shape[0]
    nb = p + 1
    if const_indices is None:
        const_indices = np.arange(0, n, nb)
    const_indices = np.asarray(const_indices, dtype=int)
    ind0 = np.zeros(n)
    ind0[const_indices] = 1.0
    out: Dict[str, Verdict] = {}
    scale = np.linalg.norm(A) + 1e-300

    r = np.linalg.norm(ind0 @ A) / scale
    out["conservation"] = Verdict(
        "d/dt int u = 0", NUMERICAL if r < tol else FAILED,
        [f"mesh with {n // nb} elements, p={p}"], f"(||1^T A||/||A|| = {r:.2e})")

    one = np.zeros(n)
    one[const_indices] = 1.0
    r2 = np.linalg.norm(A @ one) / scale
    out["constants_in_kernel"] = Verdict(
        "A 1 = 0 (constants are steady)", NUMERICAL if r2 < tol else FAILED,
        [], f"(||A 1||/||A|| = {r2:.2e})")

    sym = 0.5 * (A + A.T)
    skew = 0.5 * (A - A.T)
    ratio = np.linalg.norm(sym) / scale
    w = np.linalg.eigvalsh(sym)
    if np.linalg.norm(sym) / scale < tol:
        status = "energy-conservative (A skew-symmetric)"
    elif w.min() > -tol * scale:
        status = "energy-dissipative (sym(A) positive semi-definite)"
    else:
        status = "energy-NONDISSIPATIVE (sym(A) has negative eigenvalue)"
    out["energy"] = Verdict(
        f"E=1/2 u^T M u : {status}", NUMERICAL,
        [], f"(||sym A||/||A|| = {ratio:.2e}, min eig = {w.min():.3e}, "
            f"max eig = {w.max():.3e})")
    sym_asym = np.linalg.norm(skew) / scale
    is_sym = np.linalg.norm(skew) / scale < tol
    out["symmetry"] = Verdict(
        f"A is {'symmetric' if is_sym else 'NOT symmetric'} "
        "(a discrete symmetric dissipative bracket needs symmetry)",
        NUMERICAL, [], f"(||skew A||/||A|| = {sym_asym:.2e})")
    return out
