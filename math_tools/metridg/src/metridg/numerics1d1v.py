"""Reference 1D1V phase-space evaluator ("oracle") for generated DG forms.

Like :mod:`metridg.numerics1d`, this is NOT a production backend: it interprets
the *generated* weak forms (AST) on a uniform periodic tensor-product mesh
``(x, v)`` with a modal Legendre basis in each direction, assembles the
semi-discrete operator, and lets tests check conservation, energy dissipation,
and convergence against analytical solutions.

The generator tags every term with a phase-space domain (``K``, ``F[x]``,
``F[v]``, ``dOmega[x]``, ``dOmega[v]``); this evaluator uses those tags to pick
the right integration measure (2D volume vs. face integral in one direction)
and the right axis for ``Grad``/``Div``/``Normal``.

Limitations (documented, enforced): periodic in both ``x`` and ``v`` (boundary
faces raise), scalar state fields, rank-1 vectors collapse to scalars in 1D,
constant coefficients, first derivatives only.
"""
from __future__ import annotations

from dataclasses import dataclass
from math import comb
from typing import Dict, List, Optional, Tuple

import numpy as np
from numpy.polynomial import legendre as npleg

from .symbolic_core import (
    Abs, Add, Coeff, Const, Coord, Div, Dot, Dt, Expr, Field, FluxSym, Grad,
    Inner, Mul, Normal, Trace, Transpose, expand_face_ops, walk,
)

KMAX2 = 1  # highest derivative order per axis carried by a Jet2 (first-order forms)


def _binom(n, k):
    return comb(n, k)


class Jet2:
    """Truncated tensor-product derivative jet on (x, v).

    ``v[(a, b)]`` is ``d^a/dx^a d^b/dv^b`` of the quantity.
    """

    def __init__(self, vals: Dict[Tuple[int, int], np.ndarray]):
        self.v = vals

    @staticmethod
    def zeros(shape) -> "Jet2":
        return Jet2({(a, b): np.zeros(shape)
                     for a in range(KMAX2 + 1) for b in range(KMAX2 + 1)})

    @staticmethod
    def const(c, shape) -> "Jet2":
        j = Jet2.zeros(shape)
        j.v[(0, 0)] = np.full(shape, float(c))
        return j

    def __add__(self, o: "Jet2") -> "Jet2":
        return Jet2({k: self.v[k] + o.v[k] for k in self.v})

    def __neg__(self) -> "Jet2":
        return Jet2({k: -x for k, x in self.v.items()})

    def __mul__(self, o: "Jet2") -> "Jet2":
        out: Dict[Tuple[int, int], np.ndarray] = {}
        for a in range(KMAX2 + 1):
            for b in range(KMAX2 + 1):
                s = 0
                for i in range(a + 1):
                    for j in range(b + 1):
                        s = s + (_binom(a, i) * _binom(b, j)
                                 * self.v[(i, j)] * o.v[(a - i, b - j)])
                out[(a, b)] = s
        return Jet2(out)

    def shift_x(self) -> "Jet2":
        z = np.zeros_like(self.v[(0, 0)])
        return Jet2({(a, b): (self.v[(a + 1, b)] if a + 1 <= KMAX2 else z)
                     for a in range(KMAX2 + 1) for b in range(KMAX2 + 1)})

    def shift_v(self) -> "Jet2":
        z = np.zeros_like(self.v[(0, 0)])
        return Jet2({(a, b): (self.v[(a, b + 1)] if b + 1 <= KMAX2 else z)
                     for a in range(KMAX2 + 1) for b in range(KMAX2 + 1)})


@dataclass
class Ctx2:
    mode: str                       # 'vol' | 'face_x' | 'face_v'
    hx: float
    hv: float
    xi_x: np.ndarray
    xi_v: np.ndarray
    ex: int = 0
    ev: int = 0
    exL: int = 0
    exR: int = 0
    evL: int = 0
    evR: int = 0
    vvals: Optional[np.ndarray] = None
    trial: Optional[Tuple[str, int, int, int, int]] = None
    test: Optional[Tuple[str, int, int, int, int]] = None

    @property
    def shape(self) -> Tuple[int, int]:
        return (len(self.xi_x), len(self.xi_v))


class Evaluator1D1V:
    """Tensor-product modal DG reference evaluator on (x, v)."""

    def __init__(self, Nx: int, Nv: int, px: int, pv: int,
                 params: Dict[str, float], Lx: float = 1.0, Lv: float = 1.0):
        self.Nx, self.Nv, self.px, self.pv = Nx, Nv, px, pv
        self.Lx, self.Lv = Lx, Lv
        self.hx, self.hv = Lx / Nx, Lv / Nv
        self.nbx, self.nbv = px + 1, pv + 1
        self.params = dict(params)
        self.ndof = Nx * Nv * self.nbx * self.nbv
        self.nqx, self.nqv = px + 3, pv + 3
        self.xq, self.wx = npleg.leggauss(self.nqx)
        self.vq, self.wv = npleg.leggauss(self.nqv)
        self._basis_cache: Dict[tuple, Jet2] = {}

    # layout ----------------------------------------------------------
    def _idx(self, ex: int, ev: int, ix: int, iv: int) -> int:
        return (((ex * self.Nv + ev) * self.nbx + ix) * self.nbv + iv)

    def const_indices(self) -> np.ndarray:
        """Indices of the element-constant modes (ix = iv = 0)."""
        return np.array([self._idx(ex, ev, 0, 0)
                         for ex in range(self.Nx) for ev in range(self.Nv)])

    # basis -----------------------------------------------------------
    def _leg_deriv(self, j: int, xi: np.ndarray, h: float, order: int):
        c = np.zeros(j + 1)
        c[j] = 1.0
        ck = npleg.legder(c, order) if order > 0 else c
        return (2.0 / h) ** order * npleg.legval(xi, ck)

    def _basis_jet(self, jx: int, jv: int, xi_x: np.ndarray,
                   xi_v: np.ndarray) -> Jet2:
        xi_x = np.asarray(xi_x, dtype=float)
        xi_v = np.asarray(xi_v, dtype=float)
        # all elements are uniform translates, so basis jets at the standard
        # quadrature / face points are the same everywhere: cache them.
        key = None
        if (len(xi_x) == self.nqx and len(xi_v) == self.nqv
                and np.array_equal(xi_x, self.xq)
                and np.array_equal(xi_v, self.vq)):
            key = ("vol", jx, jv)
        elif (len(xi_x) == 1 and len(xi_v) == self.nqv
              and xi_x[0] in (1.0, -1.0) and np.array_equal(xi_v, self.vq)):
            key = ("fx", jx, jv, float(xi_x[0]))
        elif (len(xi_v) == 1 and len(xi_x) == self.nqx
              and xi_v[0] in (1.0, -1.0) and np.array_equal(xi_x, self.xq)):
            key = ("fv", jx, jv, float(xi_v[0]))
        if key is not None and key in self._basis_cache:
            return self._basis_cache[key]
        v = {}
        for a in range(KMAX2 + 1):
            dx = self._leg_deriv(jx, xi_x, self.hx, a)
            for b in range(KMAX2 + 1):
                dv = self._leg_deriv(jv, xi_v, self.hv, b)
                v[(a, b)] = np.outer(dx, dv)
        jet = Jet2(v)
        if key is not None:
            self._basis_cache[key] = jet
        return jet

    def _onehot(self, spec, ex: int, ev: int, xi_x: np.ndarray,
                xi_v: np.ndarray, shape) -> Jet2:
        if spec is None or spec[1] != ex or spec[2] != ev:
            return Jet2.zeros(shape)
        return self._basis_jet(spec[3], spec[4], xi_x, xi_v)

    # evaluation ------------------------------------------------------
    def _const_value(self, c: Const) -> float:
        val = c.value
        sub = {}
        for s in val.free_symbols:
            if s.name not in self.params:
                raise KeyError(f"numeric value for parameter '{s.name}' missing")
            sub[s] = self.params[s.name]
        return float(val.subs(sub))

    def _trace_leaf(self, f, c: Ctx2, side: str) -> Jet2:
        shape = c.shape
        if isinstance(f, Coeff):
            return Jet2.const(self.params[f.name], shape)
        if isinstance(f, Coord):
            return self.ev(f, c)
        if c.mode == "face_x":
            ex = c.exL if side == "-" else c.exR
            ev = c.ev
            xi_x = np.array([1.0 if side == "-" else -1.0])
            xi_v = c.xi_v
        elif c.mode == "face_v":
            ex = c.ex
            ev = c.evL if side == "-" else c.evR
            xi_x = c.xi_x
            xi_v = np.array([1.0 if side == "-" else -1.0])
        else:
            raise ValueError("Trace outside a face context")
        if isinstance(f, Field):
            spec = c.test if f.role == "test" else c.trial
            if f.role != "test" and (spec is None or spec[0] != f.name):
                spec = None
            return self._onehot(spec, ex, ev, xi_x, xi_v, shape)
        if isinstance(f, Dt):
            name = "dt:" + f.f.name
            spec = c.trial if (c.trial and c.trial[0] == name) else None
            return self._onehot(spec, ex, ev, xi_x, xi_v, shape)
        raise NotImplementedError(
            f"trace of {type(f).__name__} in 1D1V oracle")

    def ev(self, e: Expr, c: Ctx2) -> Jet2:
        shape = c.shape
        if isinstance(e, Const):
            return Jet2.const(self._const_value(e), shape)
        if isinstance(e, Coeff):
            return Jet2.const(self.params[e.name], shape)
        if isinstance(e, Normal):
            if e.kind == "F":
                # interior face normal points from the '-' to the '+' element,
                # which is +e_x (face_x) or +e_v (face_v): scalar +1 in 1D.
                return Jet2.const(1.0, shape)
            raise NotImplementedError("Normal('K') outside of faces")
        if isinstance(e, Coord):
            j = Jet2.zeros(shape)
            vv = (np.zeros(shape) if c.vvals is None
                  else np.broadcast_to(c.vvals, shape))
            j.v[(0, 0)] = np.array(vv, dtype=float)
            j.v[(0, 1)] = np.ones(shape)
            return j
        if isinstance(e, Field):
            if c.mode != "vol":
                raise ValueError(f"field {e.name} used on a face without a trace")
            spec = c.test if e.role == "test" else c.trial
            if e.role != "test" and (spec is None or spec[0] != e.name):
                spec = None
            return self._onehot(spec, c.ex, c.ev, c.xi_x, c.xi_v, shape)
        if isinstance(e, Dt):
            if c.mode != "vol":
                raise ValueError("Dt on a face")
            name = "dt:" + e.f.name
            spec = c.trial if (c.trial and c.trial[0] == name) else None
            return self._onehot(spec, c.ex, c.ev, c.xi_x, c.xi_v, shape)
        if isinstance(e, Trace):
            return self._trace_leaf(e.f, c, e.side)
        if isinstance(e, Add):
            out = self.ev(e.terms[0], c)
            for t in e.terms[1:]:
                out = out + self.ev(t, c)
            return out
        if isinstance(e, (Mul, Dot, Inner)):
            return self.ev(e.a, c) * self.ev(e.b, c)
        if isinstance(e, (Grad, Div)):
            j = self.ev(e.f, c)
            dom = getattr(e, "domain", None)
            return j.shift_v() if dom == "v" else j.shift_x()
        if isinstance(e, Transpose):
            return self.ev(e.f, c)
        if isinstance(e, Abs):
            j = self.ev(e.f, c)
            out = Jet2.zeros(shape)
            out.v[(0, 0)] = np.abs(j.v[(0, 0)])
            return out
        if isinstance(e, FluxSym):
            raise ValueError(f"unresolved numerical flux placeholder {e.name}: "
                             "select a flux before assembling")
        raise TypeError(type(e))

    # assembly --------------------------------------------------------
    def assemble(self, result) -> Dict[str, Dict[str, np.ndarray]]:
        sysm = result.system
        if not (sysm.is_periodic("x") and sysm.is_periodic("v")):
            raise NotImplementedError(
                "1D1V oracle requires periodic x and v meshes")
        Nx, Nv, nbx, nbv = self.Nx, self.Nv, self.nbx, self.nbv
        hx, hv = self.hx, self.hv
        Wvol = np.outer(self.wx, self.wv) * (hx / 2.0) * (hv / 2.0)
        Wfx = self.wv * (hv / 2.0)
        Wfv = self.wx * (hx / 2.0)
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
                if t.domain.startswith("dOmega"):
                    raise NotImplementedError(
                        "boundary faces on periodic 1D1V mesh")
                if t.domain not in ("K", "F[x]", "F[v]"):
                    raise NotImplementedError(t.domain)
                names = set()
                for x in walk(t.integrand):
                    if isinstance(x, Field) and x.role != "test":
                        names.add(x.name)
                    if isinstance(x, Dt):
                        names.add("dt:" + x.f.name)
                integrand = (expand_face_ops(t.integrand)
                             if t.domain.startswith("F") else t.integrand)
                for tv in names:
                    if tv not in blk:
                        continue
                    if t.domain == "K":
                        for ex in range(Nx):
                            for ev in range(Nv):
                                cv = (ev + 0.5) * hv
                                vv = cv + (hv / 2.0) * self.vq
                                vvals = np.broadcast_to(
                                    vv[None, :], (len(self.xq), len(self.vq)))
                                ctx = Ctx2("vol", hx, hv, self.xq, self.vq,
                                           ex=ex, ev=ev, vvals=vvals)
                                for jx in range(nbx):
                                    for jv in range(nbv):
                                        ctx.trial = (tv, ex, ev, jx, jv)
                                        for ix in range(nbx):
                                            for iv in range(nbv):
                                                ctx.test = (tname, ex, ev, ix, iv)
                                                val = self.ev(integrand, ctx).v[(0, 0)]
                                                blk[tv][self._idx(ex, ev, ix, iv),
                                                        self._idx(ex, ev, jx, jv)] += \
                                                    np.sum(Wvol * val)
                    elif t.domain == "F[x]":
                        for f in range(Nx):
                            eL, eR = f, (f + 1) % Nx
                            for ev in range(Nv):
                                cv = (ev + 0.5) * hv
                                vv = cv + (hv / 2.0) * self.vq
                                vvals = vv[None, :]
                                ctx = Ctx2("face_x", hx, hv,
                                           np.array([1.0]), self.vq,
                                           exL=eL, exR=eR, ev=ev, vvals=vvals)
                                for ej in (eL, eR):
                                    for jx in range(nbx):
                                        for jv in range(nbv):
                                            ctx.trial = (tv, ej, ev, jx, jv)
                                            for ei in (eL, eR):
                                                for ix in range(nbx):
                                                    for iv in range(nbv):
                                                        ctx.test = (tname, ei, ev, ix, iv)
                                                        val = self.ev(integrand, ctx).v[(0, 0)]
                                                        blk[tv][
                                                            self._idx(ei, ev, ix, iv),
                                                            self._idx(ej, ev, jx, jv)] += \
                                                            np.sum(Wfx * val[0, :])
                    else:  # F[v]
                        for ex in range(Nx):
                            for f in range(Nv):
                                eL, eR = f, (f + 1) % Nv
                                vface = (eL + 0.5) * hv + hv / 2.0
                                vvals = np.full((len(self.xq), 1), vface)
                                ctx = Ctx2("face_v", hx, hv,
                                           self.xq, np.array([1.0]),
                                           ex=ex, evL=eL, evR=eR, vvals=vvals)
                                for ej in (eL, eR):
                                    for jx in range(nbx):
                                        for jv in range(nbv):
                                            ctx.trial = (tv, ex, ej, jx, jv)
                                            for ei in (eL, eR):
                                                for ix in range(nbx):
                                                    for iv in range(nbv):
                                                        ctx.test = (tname, ex, ei, ix, iv)
                                                        val = self.ev(integrand, ctx).v[(0, 0)]
                                                        blk[tv][
                                                            self._idx(ex, ei, ix, iv),
                                                            self._idx(ex, ej, jx, jv)] += \
                                                            np.sum(Wfv * val[:, 0])
            blocks[eq.name] = blk
        return blocks

    def semidiscrete(self, result):
        """Return (Mass, A, layout) with  Mass u_t + A u = 0."""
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
        nqx, nqv = self.px + 12, self.pv + 12
        xq, wqx = npleg.leggauss(nqx)
        vq, wqv = npleg.leggauss(nqv)
        c = np.zeros(self.ndof)
        Px = [npleg.legval(xq, np.eye(self.nbx)[j]) for j in range(self.nbx)]
        Pv = [npleg.legval(vq, np.eye(self.nbv)[j]) for j in range(self.nbv)]
        for ex in range(self.Nx):
            x = (ex + 0.5) * self.hx + xq * (self.hx / 2.0)
            for ev in range(self.Nv):
                v = (ev + 0.5) * self.hv + vq * (self.hv / 2.0)
                X, V = np.meshgrid(x, v, indexing="ij")
                fv = f(X, V)
                for ix in range(self.nbx):
                    for iv in range(self.nbv):
                        coeff = (((2 * ix + 1) / 2.0) * ((2 * iv + 1) / 2.0)
                                 * np.einsum("i,j,ij->", wqx, wqv,
                                             fv * Px[ix][:, None] * Pv[iv][None, :]))
                        c[self._idx(ex, ev, ix, iv)] = coeff
        return c

    def l2_error(self, c: np.ndarray, f) -> float:
        nqx, nqv = self.px + 12, self.pv + 12
        xq, wqx = npleg.leggauss(nqx)
        vq, wqv = npleg.leggauss(nqv)
        Px = [npleg.legval(xq, np.eye(self.nbx)[j]) for j in range(self.nbx)]
        Pv = [npleg.legval(vq, np.eye(self.nbv)[j]) for j in range(self.nbv)]
        err = 0.0
        for ex in range(self.Nx):
            x = (ex + 0.5) * self.hx + xq * (self.hx / 2.0)
            for ev in range(self.Nv):
                v = (ev + 0.5) * self.hv + vq * (self.hv / 2.0)
                X, V = np.meshgrid(x, v, indexing="ij")
                uh = np.zeros_like(X)
                for ix in range(self.nbx):
                    for iv in range(self.nbv):
                        uh += c[self._idx(ex, ev, ix, iv)] * \
                            Px[ix][:, None] * Pv[iv][None, :]
                err += np.einsum("i,j,ij->", wqx, wqv,
                                 (uh - f(X, V)) ** 2)
        return float(np.sqrt(err * (self.hx / 2.0) * (self.hv / 2.0)))

    def mass(self, c: np.ndarray) -> float:
        """Integral of the DG function over the periodic (x, v) domain."""
        return float(self.hx * self.hv * np.sum(c[self.const_indices()]))


def rk4(rhs, u0: np.ndarray, dt: float, nsteps: int) -> np.ndarray:
    u = u0.copy()
    for _ in range(nsteps):
        k1 = rhs(u)
        k2 = rhs(u + 0.5 * dt * k1)
        k3 = rhs(u + 0.5 * dt * k2)
        k4 = rhs(u + dt * k3)
        u = u + dt / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
    return u
