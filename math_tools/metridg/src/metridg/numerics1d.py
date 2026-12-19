"""Reference 1D evaluator ("oracle") for generated DG forms.

This is NOT a production backend.  It interprets the *generated* weak forms
(volume/face integrands, as AST) on a uniform periodic 1D mesh with a modal
Legendre basis, assembles the semi-discrete operator and lets the tests check
conservation, energy identities and convergence against analytical solutions.
Because it interprets the same AST that the generator emits, any error in the
generator's symbolic output shows up here as a wrong discrete operator.

Limitations (documented, enforced): scalar fields (rank collapses in 1D),
constant coefficients, linear forms (multilinear in trial/test), periodic mesh.
"""
from __future__ import annotations

from dataclasses import dataclass
from typing import Dict, List, Optional, Tuple

import numpy as np
import sympy as sp
from numpy.polynomial import legendre as npleg

from .symbolic_core import (
    Abs, Add, Avg, Coeff, Const, Div, Dot, Dt, Expr, Field, FluxSym, Grad, Inner,
    Jump, Mul, Normal, Trace, Transpose, expand_face_ops, walk,
)

KMAX = 3  # highest derivative order carried by a Jet


class Jet:
    """Truncated derivative jet: vals[k] = d^k/dx^k of the quantity."""

    def __init__(self, vals: List[np.ndarray]):
        self.v = vals

    @staticmethod
    def const(c, nq):
        return Jet([np.full(nq, float(c))] + [np.zeros(nq) for _ in range(KMAX)])

    def __add__(self, o):
        return Jet([a + b for a, b in zip(self.v, o.v)])

    def __neg__(self):
        return Jet([-a for a in self.v])

    def __mul__(self, o):
        out = []
        for k in range(KMAX + 1):
            s = 0
            for j in range(k + 1):
                s = s + _binom(k, j) * self.v[j] * o.v[k - j]
            out.append(s)
        return Jet(out)

    def shift(self):
        return Jet(self.v[1:] + [np.full_like(self.v[0], np.nan)])


def _binom(n, k):
    from math import comb
    return comb(n, k)


@dataclass
class Ctx:
    mode: str                      # 'vol' | 'face'
    h: float
    nq: int
    e: int = 0                     # element (vol)
    xi: Optional[np.ndarray] = None
    eL: int = 0                    # face: left ('-') and right ('+') elements
    eR: int = 0
    trial: Optional[Tuple[str, int, int]] = None
    test: Optional[Tuple[str, int, int]] = None


class Evaluator1D:
    def __init__(self, N: int, p: int, params: Dict[str, float], L: float = 1.0):
        self.N, self.p, self.L = N, p, L
        self.h = L / N
        self.params = dict(params)
        self.ndof = N * (p + 1)
        self.xq, self.wq = npleg.leggauss(p + 3)

    # basis -----------------------------------------------------------
    def _basis_jet(self, j: int, xi: np.ndarray) -> Jet:
        c = np.zeros(j + 1)
        c[j] = 1.0
        vals = []
        for k in range(KMAX + 1):
            ck = npleg.legder(c, k) if k > 0 else c
            vals.append((2.0 / self.h) ** k * npleg.legval(xi, ck))
        return Jet(vals)

    def _onehot(self, spec, elem: int, xi: np.ndarray, nq: int) -> Jet:
        if spec is None or spec[1] != elem:
            return Jet.const(0.0, nq)
        return self._basis_jet(spec[2], xi)

    # evaluation ------------------------------------------------------
    def _const_value(self, c: Const) -> float:
        val = c.value
        sub = {}
        for s in val.free_symbols:
            if s.name not in self.params:
                raise KeyError(f"numeric value for parameter '{s.name}' missing")
            sub[s] = self.params[s.name]
        return float(val.subs(sub))

    def ev(self, e: Expr, c: Ctx) -> Jet:
        nq = c.nq
        if isinstance(e, Const):
            return Jet.const(self._const_value(e), nq)
        if isinstance(e, Coeff):
            return Jet.const(self.params[e.name], nq)
        if isinstance(e, Normal):
            if e.kind == "F":
                return Jet.const(1.0, nq)
            raise NotImplementedError("Normal('K') outside of faces")
        if isinstance(e, Field):
            if c.mode != "vol":
                raise ValueError(f"field {e.name} used on a face without a trace")
            spec = c.test if e.role == "test" else c.trial
            if e.role != "test" and (spec is None or spec[0] != e.name):
                spec = None
            return self._onehot(spec, c.e, c.xi, nq)
        if isinstance(e, Dt):
            if c.mode != "vol":
                raise ValueError("Dt on a face")
            name = "dt:" + e.f.name
            spec = c.trial if (c.trial and c.trial[0] == name) else None
            return self._onehot(spec, c.e, c.xi, nq)
        if isinstance(e, Trace):
            f = e.f
            if isinstance(f, Coeff):
                return Jet.const(self.params[f.name], nq)
            elem = c.eL if e.side == "-" else c.eR
            xi = np.array([1.0 if e.side == "-" else -1.0])
            spec = c.test if f.role == "test" else c.trial
            if f.role != "test" and (spec is None or spec[0] != f.name):
                spec = None
            return self._onehot(spec, elem, xi, 1)
        if isinstance(e, Add):
            out = self.ev(e.terms[0], c)
            for t in e.terms[1:]:
                out = out + self.ev(t, c)
            return out
        if isinstance(e, (Mul, Dot, Inner)):
            return self.ev(e.a, c) * self.ev(e.b, c)
        if isinstance(e, (Grad, Div)):
            return self.ev(e.f, c).shift()
        if isinstance(e, Transpose):
            return self.ev(e.f, c)
        if isinstance(e, Abs):
            j = self.ev(e.f, c)
            z = [np.abs(j.v[0])] + [np.zeros_like(j.v[0]) for _ in range(KMAX)]
            return Jet(z)
        if isinstance(e, FluxSym):
            raise ValueError(f"unresolved numerical flux placeholder {e.name}: "
                             "select a flux before assembling")
        raise TypeError(type(e))

    # assembly --------------------------------------------------------
    def assemble(self, result) -> Dict[str, Dict[str, np.ndarray]]:
        """blocks[equation][trial_variable] -> (ndof x ndof) matrix."""
        sysm = result.system
        if not sysm.periodic:
            raise NotImplementedError("1D oracle supports periodic meshes only")
        N, p, h = self.N, self.p, self.h
        nb = p + 1
        blocks: Dict[str, Dict[str, np.ndarray]] = {}
        for eq in sysm.equations:
            wf = result.forms[eq.name]
            tname = wf.test.name
            trials = {eq.unknown.name}
            if eq.kind == "evolution":
                trials.add("dt:" + eq.unknown.name)
            for other in sysm.equations:
                trials.add(other.unknown.name)
            blk = {t: np.zeros((self.ndof, self.ndof)) for t in trials}
            for t in wf.terms:
                if t.domain == "dOmega":
                    raise NotImplementedError("boundary faces on periodic mesh")
                names = set()
                for x in walk(t.integrand):
                    if isinstance(x, Field) and x.role != "test":
                        names.add(x.name)
                    if isinstance(x, Dt):
                        names.add("dt:" + x.f.name)
                integrand = (expand_face_ops(t.integrand) if t.domain == "F"
                             else t.integrand)
                for tv in names:
                    if tv not in blk:
                        continue
                    if t.domain == "K":
                        for e in range(N):
                            ctx = Ctx("vol", h, len(self.xq), e=e, xi=self.xq)
                            for j in range(nb):
                                ctx.trial = (tv, e, j)
                                for i in range(nb):
                                    ctx.test = (tname, e, i)
                                    val = self.ev(integrand, ctx).v[0]
                                    blk[tv][e * nb + i, e * nb + j] += \
                                        np.sum(self.wq * val) * h / 2.0
                    elif t.domain == "F":
                        for f in range(N):  # face between element f and f+1
                            eL, eR = f, (f + 1) % N
                            ctx = Ctx("face", h, 1, eL=eL, eR=eR)
                            for ej in (eL, eR):
                                for j in range(nb):
                                    ctx.trial = (tv, ej, j)
                                    for ei in (eL, eR):
                                        for i in range(nb):
                                            ctx.test = (tname, ei, i)
                                            val = self.ev(integrand, ctx).v[0][0]
                                            blk[tv][ei * nb + i, ej * nb + j] += val
                    else:
                        raise NotImplementedError(t.domain)
            blocks[eq.name] = blk
        return blocks

    def semidiscrete(self, result):
        """Return (Mass, A, layout) with  Mass u_t + A u = 0  for the state
        vector (auxiliary variables eliminated by Schur complement)."""
        sysm = result.system
        blocks = self.assemble(result)
        states = [e.unknown.name for e in sysm.equations if e.kind == "evolution"]
        auxes = [e.unknown.name for e in sysm.equations if e.kind == "algebraic"]
        nd = self.ndof
        ns, na = len(states), len(auxes)
        Mfull = np.zeros((ns * nd, ns * nd))
        A = np.zeros((ns * nd, ns * nd))
        Bas = np.zeros((na * nd, ns * nd))
        Baa = np.zeros((na * nd, na * nd))
        Aa = np.zeros((ns * nd, na * nd))
        for r, s in enumerate(states):
            b = blocks[f"d{s}/dt"]
            Mfull[r * nd:(r + 1) * nd, r * nd:(r + 1) * nd] = b["dt:" + s]
            for c, s2 in enumerate(states):
                A[r * nd:(r + 1) * nd, c * nd:(c + 1) * nd] = b.get(s2, 0)
            for c, a2 in enumerate(auxes):
                Aa[r * nd:(r + 1) * nd, c * nd:(c + 1) * nd] = b.get(a2, 0)
        for r, a in enumerate(auxes):
            b = blocks[f"{a}=def"]
            for c, s2 in enumerate(states):
                Bas[r * nd:(r + 1) * nd, c * nd:(c + 1) * nd] = b.get(s2, 0)
            for c, a2 in enumerate(auxes):
                Baa[r * nd:(r + 1) * nd, c * nd:(c + 1) * nd] = b.get(a2, 0)
        if na:
            A = A - Aa @ np.linalg.solve(Baa, Bas)
        return Mfull, A, {"states": states, "aux": auxes, "ndof": nd}

    # projection / error ------------------------------------------------
    def project(self, f) -> np.ndarray:
        nb = self.p + 1
        xq, wq = npleg.leggauss(self.p + 12)
        c = np.zeros(self.ndof)
        for e in range(self.N):
            x = (e + 0.5) * self.h + xq * self.h / 2
            fx = f(x)
            for j in range(nb):
                Pj = npleg.legval(xq, np.eye(nb)[j])
                c[e * nb + j] = np.sum(wq * fx * Pj) * (2 * j + 1) / 2.0
        return c

    def l2_error(self, c: np.ndarray, f) -> float:
        nb = self.p + 1
        xq, wq = npleg.leggauss(self.p + 12)
        err = 0.0
        for e in range(self.N):
            x = (e + 0.5) * self.h + xq * self.h / 2
            uh = sum(c[e * nb + j] * npleg.legval(xq, np.eye(nb)[j])
                     for j in range(nb))
            err += np.sum(wq * (uh - f(x)) ** 2) * self.h / 2
        return float(np.sqrt(err))


def rk4(rhs, u0: np.ndarray, dt: float, nsteps: int) -> np.ndarray:
    u = u0.copy()
    for _ in range(nsteps):
        k1 = rhs(u)
        k2 = rhs(u + 0.5 * dt * k1)
        k3 = rhs(u + 0.5 * dt * k2)
        k4 = rhs(u + dt * k3)
        u = u + dt / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
    return u
