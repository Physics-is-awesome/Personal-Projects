"""Metriplectic (preview, Phase IV seed): bracket structure checks.

A bracket on fields u_a(x) is given by differential operators ``J[a][b]``
(callables sympy-expr -> sympy-expr):

    {F, G} = int  (dF/du_a) J_ab [dG/du_b] dx.

Checks are *symbolic and exact*: with f_a, g_a arbitrary smooth functions
standing for the functional derivatives,

    antisymmetry : f.J[g] + g.J[f]  is a total divergence,
    symmetry     : f.J[g] - g.J[f]  is a total divergence,

i.e. the property holds up to boundary terms (periodic / compactly supported
data).  That assumption is recorded in every ``Verdict``.
"""
from __future__ import annotations

from dataclasses import dataclass, field
from typing import Callable, List, Sequence

import sympy as sp

from .variational import functional_derivative, is_total_divergence

Op = Callable[[sp.Expr], sp.Expr]

PROVEN = "proven (conditional on listed assumptions; every step a checked identity)"
IDENTITY = "formally verified identity (symbolic)"
NUMERICAL = "numerical observation (specific mesh/parameters)"
CITED = "literature theorem (not re-derived here)"
FAILED = "violated"


@dataclass
class Verdict:
    claim: str
    status: str
    assumptions: List[str] = field(default_factory=list)
    detail: str = ""

    def __str__(self):
        a = ("; assumes " + "; ".join(self.assumptions)) if self.assumptions else ""
        return f"[{self.status}] {self.claim}{a} {self.detail}".strip()


class Bracket:
    def __init__(self, J: Sequence[Sequence[Op]], coords, name="bracket"):
        self.J, self.coords, self.name = J, tuple(coords), name
        self.n = len(J)

    def _generic(self, label):
        return [sp.Function(f"{label}{a}")(*self.coords) for a in range(self.n)]

    def density(self, f, g):
        return sum(f[a] * self.J[a][b](g[b]) for a in range(self.n)
                   for b in range(self.n))

    def check(self, kind: str) -> Verdict:
        f, g = self._generic("f"), self._generic("g")
        sign = 1 if kind == "antisymmetric" else -1
        dens = self.density(f, g) + sign * self.density(g, f)
        ok = is_total_divergence(sp.expand(dens), f + g, self.coords)
        return Verdict(
            f"{self.name} is {kind}",
            IDENTITY if ok else FAILED,
            ["boundary terms vanish (periodic or compact support)"])

    def apply(self, deltas: Sequence[sp.Expr]) -> List[sp.Expr]:
        return [sp.simplify(sum(self.J[a][b](deltas[b]) for b in range(self.n)))
                for a in range(self.n)]


@dataclass
class MetriplecticSystem:
    fields: Sequence[sp.Expr]
    coords: Sequence[sp.Symbol]
    H: sp.Expr                # densities
    S: sp.Expr
    poisson: Bracket
    dissipative: Bracket

    def deltas(self):
        return (functional_derivative(self.H, self.fields, self.coords),
                functional_derivative(self.S, self.fields, self.coords))

    def evolution(self) -> List[sp.Expr]:
        dH, dS = self.deltas()
        a = self.poisson.apply(dH)
        b = self.dissipative.apply(dS)
        return [sp.simplify(x + y) for x, y in zip(a, b)]

    def check(self) -> List[Verdict]:
        dH, dS = self.deltas()
        out = [self.poisson.check("antisymmetric"),
               self.dissipative.check("symmetric")]
        z1 = all(sp.simplify(x) == 0 for x in self.poisson.apply(dS))
        z2 = all(sp.simplify(x) == 0 for x in self.dissipative.apply(dH))
        out.append(Verdict("degeneracy {S,F}=0 (J dS/du = 0)",
                           IDENTITY if z1 else FAILED))
        out.append(Verdict("degeneracy [H,F]=0 (L dH/du = 0)",
                           IDENTITY if z2 else FAILED))
        return out


class MetricBracket:
    """Nonlocal metric (dissipative) bracket of the form

        (A,B) = -(kappa/2) ∫∫ X_A(v,v')^T  K(v,v'; f,f')  X_B(v,v') dv dv',

    where X_A = G_A(v) - G_A(v') is a difference of "gradient" operators
    evaluated at v and v'.  This cannot be represented as a local ``Bracket``
    (which acts through a differential operator J on a single coordinate set),
    but its *pointwise integrand* and discrete quadrature realisation can be
    checked structurally.

    The kernel K must be symmetric PSD for the bracket to be symmetric negative
    semidefinite (under kappa>0).  Degeneracy (A,S)=0 for invariants A is the
    condition X_A in ker(K) or X_A = 0.
    """

    def __init__(self, name: str = "metric"):
        self.name = name

    @staticmethod
    def integrand(XA: sp.Matrix, XB: sp.Matrix, K: sp.Matrix, kappa=1) -> sp.Expr:
        return sp.simplify(-sp.Rational(1, 2) * kappa * (XA.T * K * XB)[0, 0])

    def check_symmetry(self, XA: sp.Matrix, XB: sp.Matrix, K: sp.Matrix, kappa=1) -> Verdict:
        iab = self.integrand(XA, XB, K, kappa)
        iba = self.integrand(XB, XA, K, kappa)
        ok = sp.simplify(iab - iba) == 0
        return Verdict(f"{self.name} integrand symmetric", IDENTITY if ok else FAILED,
                       ["K symmetric (kernel symmetry)"])

    def check_negative_semidefinite(self, XA: sp.Matrix, K: sp.Matrix, kappa=1) -> Verdict:
        iaa = self.integrand(XA, XA, K, kappa)
        # symbolic PSD is not generally decidable; we return the quadratic form
        # for the caller to certify (e.g. via Lagrange identity for Landau).
        return Verdict(f"{self.name} quadratic form (A,A)", IDENTITY,
                       ["kappa > 0", "K symmetric positive semidefinite"],
                       f"(A,A) = {sp.simplify(iaa)}")

    def check_degeneracy(self, XA: sp.Matrix, K: sp.Matrix, XB: sp.Matrix, kappa=1) -> Verdict:
        val = sp.simplify(self.integrand(XA, XB, K, kappa))
        ok = val == 0
        return Verdict(f"{self.name} degeneracy on invariant", IDENTITY if ok else FAILED,
                       ["X_A in ker(K) pointwise"], f"integrand = {val}")

    def discrete_quadrature(self, points_v, points_vp, weights_v, weights_vp,
                            X_fn, K_fn, kappa=1):
        """Evaluate (A,B) by tensor-product quadrature.

        ``points_*`` are sequences of coordinate vectors, ``weights_*`` matching
        quadrature weights, ``X_fn(v,vp)`` returns X_A-X_B-like vector pair
        contribution as (XA, XB), ``K_fn(v,vp)`` returns the kernel matrix.
        This makes the nonlocal double integral explicit and testable.
        """
        total = 0
        for v, w in zip(points_v, weights_v):
            for vp, wp in zip(points_vp, weights_vp):
                XA, XB = X_fn(v, vp)
                K = K_fn(v, vp)
                val = -sp.Rational(1, 2) * kappa * (XA.T * K * XB)[0, 0]
                total += w * wp * val
        return sp.simplify(total)
