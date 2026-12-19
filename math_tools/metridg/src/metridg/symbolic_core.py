"""SymbolicCore: a small, typed tensor-field expression language.

Design goals (see docs/02_math_spec.md):

* every node knows its tensor rank; rank mismatches raise ``RankError`` at
  construction time, not at code-generation time;
* nodes are frozen dataclasses, so structural equality/hashing is free;
* the *continuous* differential operators ``Grad``/``Div`` and their *broken*
  (elementwise) counterparts are distinguished by the ``broken`` flag;
* face operators ``Trace``/``Jump``/``Avg`` are first-class nodes and can be
  expanded into explicit one-sided traces;
* ``components(expr, dim)`` expands any expression into explicit SymPy
  component expressions.  This is the *independent* ground truth used by the
  verification layer: two expressions are declared equal only if their
  component expansions agree as SymPy expressions.

Conventions
-----------
* ``Grad`` appends a trailing index: ``(grad f)_{i..k} = d_k f_{i..}``.
* ``Div`` contracts the trailing index: ``(div T)_{i..} = d_k T_{i..k}``.
* ``Dot(a, b)`` contracts the last index of ``a`` with the first of ``b``.
* ``Inner(a, b)`` is the full contraction of two tensors of equal rank.
* Interior faces carry an orientation: ``n`` (``Normal('F')``) is the outward
  normal of the "-" side and points into the "+" side.  ``[[u]] = u+ - u-``,
  ``{{u}} = (u+ + u-)/2``.
* ``Normal('K')`` is the outward normal of the element being integrated over.
"""
from __future__ import annotations

import itertools
from dataclasses import dataclass
from typing import Callable, Dict, Iterator, List, Sequence, Tuple, Union

import sympy as sp


# --------------------------------------------------------------------------
# errors
# --------------------------------------------------------------------------
class RankError(TypeError):
    """Raised when tensor ranks are inconsistent."""


class NeedsUserInput(Exception):
    """Raised instead of guessing when a mathematical choice is ambiguous."""

    def __init__(self, message: str, options: Sequence[str] = ()):
        super().__init__(message)
        self.message = message
        self.options = list(options)


# --------------------------------------------------------------------------
# base class and algebra
# --------------------------------------------------------------------------
class Expr:
    """Base class for all expression nodes."""

    @property
    def rank(self) -> int:  # pragma: no cover - overridden
        raise NotImplementedError

    def children(self) -> Tuple["Expr", ...]:
        return ()

    def rebuild(self, children: Sequence["Expr"]) -> "Expr":
        return self

    # operator overloading (``==`` is deliberately NOT overloaded)
    def __add__(self, o):
        return add(self, o)

    def __radd__(self, o):
        return add(o, self)

    def __sub__(self, o):
        return add(self, neg(o))

    def __rsub__(self, o):
        return add(o, neg(self))

    def __neg__(self):
        return neg(self)

    def __mul__(self, o):
        return mul(self, o)

    def __rmul__(self, o):
        return mul(o, self)

    def __truediv__(self, o):
        return mul(self, Const(sp.Integer(1) / sp.sympify(o)))

    def __matmul__(self, o):
        return dot(self, o)

    def __str__(self):
        return pretty(self)


def _wrap(x) -> Expr:
    if isinstance(x, Expr):
        return x
    return Const(sp.sympify(x))


@dataclass(frozen=True)
class Const(Expr):
    value: sp.Basic

    @property
    def rank(self):
        return 0


@dataclass(frozen=True)
class Field(Expr):
    """An unknown / auxiliary / test field.

    role  : 'state' | 'aux' | 'test'
    space : 'DG' (broken polynomials, discontinuous traces) | 'CG' (continuous)
    """

    name: str
    rank: int = 0
    role: str = "state"
    space: str = "DG"


@dataclass(frozen=True)
class Coord(Expr):
    """Independent phase-space coordinate (e.g. velocity v).  Single-valued,
    not a DG field, and not a function of the spatial coordinates unless stated."""

    name: str
    rank: int = 1
    domain: str | None = None


@dataclass(frozen=True)
class Coeff(Expr):
    """Known data (velocity, constitutive tensor, ...)."""

    name: str
    rank: int = 0
    symmetric: bool = False
    continuous: bool = True  # single-valued across interior faces
    constant: bool = False


@dataclass(frozen=True)
class Normal(Expr):
    """kind 'K': outward normal of the current element.
    kind 'F': face normal (n^- on interior faces, outward on boundary).
    domain tags which phase-space block the normal belongs to (e.g. 'x', 'v')."""

    kind: str = "K"
    domain: str | None = None

    @property
    def rank(self):
        return 1


@dataclass(frozen=True)
class FluxSym(Expr):
    """Single-valued numerical trace / numerical normal flux placeholder."""

    name: str
    rank: int = 0
    kind: str = "normal_flux"  # 'normal_flux' | 'trace'
    domain: str | None = None


@dataclass(frozen=True)
class Add(Expr):
    terms: Tuple[Expr, ...]

    @property
    def rank(self):
        return self.terms[0].rank

    def children(self):
        return self.terms

    def rebuild(self, ch):
        return add(*ch)


@dataclass(frozen=True)
class Mul(Expr):
    """Scalar times tensor (at least one factor has rank 0)."""

    a: Expr
    b: Expr

    @property
    def rank(self):
        return max(self.a.rank, self.b.rank)

    def children(self):
        return (self.a, self.b)

    def rebuild(self, ch):
        return mul(*ch)


@dataclass(frozen=True)
class Dot(Expr):
    a: Expr
    b: Expr

    @property
    def rank(self):
        return self.a.rank + self.b.rank - 2

    def children(self):
        return (self.a, self.b)

    def rebuild(self, ch):
        return dot(*ch)


@dataclass(frozen=True)
class Inner(Expr):
    a: Expr
    b: Expr

    @property
    def rank(self):
        return 0

    def children(self):
        return (self.a, self.b)

    def rebuild(self, ch):
        return inner(*ch)


@dataclass(frozen=True)
class Grad(Expr):
    f: Expr
    broken: bool = False
    domain: str | None = None

    @property
    def rank(self):
        return self.f.rank + 1

    def children(self):
        return (self.f,)

    def rebuild(self, ch):
        return Grad(ch[0], self.broken, self.domain)


@dataclass(frozen=True)
class Div(Expr):
    f: Expr
    broken: bool = False
    domain: str | None = None

    @property
    def rank(self):
        return self.f.rank - 1

    def children(self):
        return (self.f,)

    def rebuild(self, ch):
        return Div(ch[0], self.broken, self.domain)


@dataclass(frozen=True)
class Dt(Expr):
    f: Expr

    @property
    def rank(self):
        return self.f.rank

    def children(self):
        return (self.f,)

    def rebuild(self, ch):
        return Dt(ch[0])


@dataclass(frozen=True)
class Abs(Expr):
    f: Expr

    @property
    def rank(self):
        return 0

    def children(self):
        return (self.f,)

    def rebuild(self, ch):
        return Abs(ch[0])


@dataclass(frozen=True)
class Transpose(Expr):
    f: Expr

    @property
    def rank(self):
        return 2

    def children(self):
        return (self.f,)

    def rebuild(self, ch):
        return Transpose(ch[0])


@dataclass(frozen=True)
class Cross(Expr):
    """Cross product (3D vectors)."""

    a: Expr
    b: Expr

    @property
    def rank(self):
        return 1

    def children(self):
        return (self.a, self.b)

    def rebuild(self, ch):
        return Cross(ch[0], ch[1])


@dataclass(frozen=True)
class Curl(Expr):
    f: Expr
    broken: bool = False
    domain: str | None = None

    @property
    def rank(self):
        return 1

    def children(self):
        return (self.f,)

    def rebuild(self, ch):
        return Curl(ch[0], self.broken, self.domain)


@dataclass(frozen=True)
class Trace(Expr):
    """One-sided trace on an interior face.  side is '+' or '-'."""

    f: Expr
    side: str

    @property
    def rank(self):
        return self.f.rank

    def children(self):
        return (self.f,)

    def rebuild(self, ch):
        return Trace(ch[0], self.side)


@dataclass(frozen=True)
class Jump(Expr):
    """Oriented jump  [[f]] = f+ - f-  (same rank as f)."""

    f: Expr

    @property
    def rank(self):
        return self.f.rank

    def children(self):
        return (self.f,)

    def rebuild(self, ch):
        return Jump(ch[0])


@dataclass(frozen=True)
class Avg(Expr):
    """Average  {{f}} = (f+ + f-)/2  (same rank as f)."""

    f: Expr

    @property
    def rank(self):
        return self.f.rank

    def children(self):
        return (self.f,)

    def rebuild(self, ch):
        return Avg(ch[0])


# --------------------------------------------------------------------------
# smart constructors
# --------------------------------------------------------------------------
def zero() -> Const:
    return Const(sp.Integer(0))


def neg(x) -> Expr:
    return mul(Const(sp.Integer(-1)), _wrap(x))


def add(*xs) -> Expr:
    flat: List[Expr] = []
    for x in xs:
        x = _wrap(x)
        if isinstance(x, Add):
            flat.extend(x.terms)
        else:
            flat.append(x)
    flat = [t for t in flat if not (isinstance(t, Const) and t.value == 0)]
    if not flat:
        return zero()
    r = flat[0].rank
    for t in flat:
        if t.rank != r:
            raise RankError(f"cannot add rank {r} and rank {t.rank}: {t}")
    return flat[0] if len(flat) == 1 else Add(tuple(flat))


def mul(a, b) -> Expr:
    a, b = _wrap(a), _wrap(b)
    if a.rank > 0 and b.rank > 0:
        raise RankError("use dot()/inner() to multiply tensors")
    if isinstance(a, Const) and isinstance(b, Const):
        return Const(a.value * b.value)
    if isinstance(a, Const) and a.value == 1:
        return b
    if isinstance(b, Const) and b.value == 1:
        return a
    if isinstance(a, Const) and isinstance(b, Mul) and isinstance(b.a, Const):
        return mul(Const(a.value * b.a.value), b.b)
    return Mul(a, b)


def dot(a, b) -> Expr:
    a, b = _wrap(a), _wrap(b)
    if a.rank < 1 or b.rank < 1:
        raise RankError("dot() needs rank >= 1 operands; use * for scalars")
    return Dot(a, b)


def inner(a, b) -> Expr:
    a, b = _wrap(a), _wrap(b)
    if a.rank != b.rank:
        raise RankError(f"inner() ranks differ: {a.rank} vs {b.rank}")
    return Inner(a, b)


def pair(a, b) -> Expr:
    """Duality pairing: product for scalars, full contraction otherwise."""
    a, b = _wrap(a), _wrap(b)
    return mul(a, b) if a.rank == 0 and b.rank == 0 else inner(a, b)


def grad(f, broken=False, domain=None) -> Expr:
    return Grad(_wrap(f), broken, domain)


def div(f, broken=False, domain=None) -> Expr:
    f = _wrap(f)
    if f.rank < 1:
        raise RankError("div() needs rank >= 1")
    return Div(f, broken, domain)


def cross(a, b) -> Expr:
    a, b = _wrap(a), _wrap(b)
    if a.rank != 1 or b.rank != 1:
        raise RankError("cross() needs rank-1 operands")
    return Cross(a, b)


def curl(f, broken=False, domain=None) -> Expr:
    f = _wrap(f)
    if f.rank != 1:
        raise RankError("curl() needs a rank-1 field")
    return Curl(f, broken, domain)


def dt(f) -> Expr:
    return Dt(_wrap(f))


def absval(f) -> Expr:
    f = _wrap(f)
    if f.rank != 0:
        raise RankError("abs() needs a scalar")
    return Abs(f)


def transpose(f) -> Expr:
    f = _wrap(f)
    if f.rank != 2:
        raise RankError("transpose() needs rank 2")
    if isinstance(f, Coeff) and f.symmetric:
        return f
    return Transpose(f)


def jump(f) -> Expr:
    return Jump(_wrap(f))


def avg(f) -> Expr:
    return Avg(_wrap(f))


def trace(f, side) -> Expr:
    return trace_expr(_wrap(f), side)


# --------------------------------------------------------------------------
# traversal utilities
# --------------------------------------------------------------------------
def walk(e: Expr) -> Iterator[Expr]:
    yield e
    for c in e.children():
        yield from walk(c)


def transform(e: Expr, fn: Callable[[Expr], Expr]) -> Expr:
    """Post-order rewrite."""
    ch = [transform(c, fn) for c in e.children()]
    return fn(e.rebuild(ch) if ch else e)


def contains(e: Expr, pred: Callable[[Expr], bool]) -> bool:
    return any(pred(n) for n in walk(e))


def substitute(e: Expr, mapping: Dict[Expr, Expr]) -> Expr:
    """Replace sub-expressions (matched by structural equality), top-down."""

    def rec(x: Expr) -> Expr:
        if x in mapping:
            return mapping[x]
        ch = x.children()
        if not ch:
            return x
        return x.rebuild([rec(c) for c in ch])

    return rec(e)


def mark_broken(e: Expr) -> Expr:
    """Declare every Grad/Div/Curl elementwise (valid under a sum over elements)."""

    def fn(x):
        if isinstance(x, Grad):
            return Grad(x.f, True, x.domain)
        if isinstance(x, Div):
            return Div(x.f, True, x.domain)
        if isinstance(x, Curl):
            return Curl(x.f, True, x.domain)
        return x

    return transform(e, fn)


def has_unbroken_derivative_of_dg(e: Expr) -> bool:
    """True iff a continuous operator acts on a DG-valued expression
    (which would be distributional across faces)."""

    def dg_inside(x: Expr) -> bool:
        return contains(x, lambda n: isinstance(n, Field) and n.space == "DG")

    for n in walk(e):
        if isinstance(n, (Grad, Div, Curl)) and not n.broken and dg_inside(n.f):
            return True
    return False


def is_derivative(n: Expr) -> bool:
    return isinstance(n, (Grad, Div, Curl))


# --------------------------------------------------------------------------
# face operators
# --------------------------------------------------------------------------
def trace_expr(e: Expr, side: str) -> Expr:
    """Push the one-sided trace to the leaves.

    Single-valued data (continuous coefficients, CG fields, flux placeholders,
    the face normal, constants, coordinates) are returned unchanged.
    """
    if side not in ("+", "-"):
        raise ValueError(side)
    if isinstance(e, (Jump, Avg)):
        return trace_expr(expand_face_ops(e), side)
    if isinstance(e, Field):
        return e if e.space == "CG" else Trace(e, side)
    if isinstance(e, Coeff):
        return e if e.continuous else Trace(e, side)
    if isinstance(e, Trace):
        return e
    if isinstance(e, Normal):
        if e.kind == "K":
            raise ValueError("Normal('K') is element-relative and cannot be traced")
        return e
    if isinstance(e, (Const, FluxSym, Coord)):
        return e
    return e.rebuild([trace_expr(c, side) for c in e.children()])


def expand_face_ops(e: Expr) -> Expr:
    """Rewrite Jump/Avg into explicit one-sided traces."""

    def fn(x):
        if isinstance(x, Jump):
            return add(trace_expr(x.f, "+"), neg(trace_expr(x.f, "-")))
        if isinstance(x, Avg):
            return mul(Const(sp.Rational(1, 2)),
                       add(trace_expr(x.f, "+"), trace_expr(x.f, "-")))
        return x

    return transform(e, fn)


# --------------------------------------------------------------------------
# component expansion (independent ground truth)
# --------------------------------------------------------------------------
_AXES = ("x", "y", "z")


def coords(dim: int) -> Tuple[sp.Symbol, ...]:
    if dim > 3:
        return tuple(sp.Symbol(f"x{i}") for i in range(dim))
    return tuple(sp.Symbol(a) for a in _AXES[:dim])


def _axis(i: int, dim: int) -> str:
    return _AXES[i] if dim <= 3 else str(i)


Tensor = Dict[Tuple[int, ...], sp.Expr]


def _indices(dim: int, rank: int):
    return itertools.product(range(dim), repeat=rank)


def _name(base: str, idx: Tuple[int, ...], dim: int) -> str:
    return base if not idx else base + "_" + "".join(_axis(i, dim) for i in idx)


def _field_tensor(name: str, rank: int, dim: int) -> Tensor:
    X = coords(dim)
    return {i: sp.Function(_name(name, i, dim))(*X) for i in _indices(dim, rank)}


def _coeff_tensor(c: Coeff, dim: int, side: str = "") -> Tensor:
    X = coords(dim)
    out: Tensor = {}
    base = c.name + (f"^{side}" if side else "")
    for i in _indices(dim, c.rank):
        j = tuple(sorted(i)) if (c.symmetric and c.rank == 2) else i
        nm = _name(base, j, dim)
        out[i] = sp.Symbol(nm) if c.constant else sp.Function(nm)(*X)
    return out


def _coords_for(e_domain, dim, domain_coords):
    if domain_coords and e_domain in domain_coords:
        return domain_coords[e_domain]
    if domain_coords and e_domain is None and None in domain_coords:
        return domain_coords[None]
    return coords(dim)


def _comp(e: Expr, dim: int, domain_coords=None) -> Tensor:
    X = coords(dim)
    if isinstance(e, Const):
        return {(): e.value}
    if isinstance(e, Field):
        return _field_tensor(e.name, e.rank, dim)
    if isinstance(e, Coord):
        # independent coordinate symbols (not functions of x unless domain_coords says so)
        if domain_coords and e.domain in domain_coords:
            Xc = domain_coords[e.domain]
            return {(i,): Xc[i] for i in range(min(dim, len(Xc)))}
        return {(i,): sp.Symbol(f"{e.name}{_axis(i, dim)}") for i in range(dim)}
    if isinstance(e, Coeff):
        return _coeff_tensor(e, dim)
    if isinstance(e, Normal):
        pre = "nK" if e.kind == "K" else "n"
        if e.domain:
            pre = pre + f"_{e.domain}"
        return {(i,): sp.Symbol(pre + _axis(i, dim)) for i in range(dim)}
    if isinstance(e, FluxSym):
        return _field_tensor("<" + e.name + ">", e.rank, dim)
    if isinstance(e, Trace):
        f = e.f
        if isinstance(f, Field):
            return _field_tensor(f"{f.name}^{e.side}", f.rank, dim)
        if isinstance(f, Coeff):
            return _coeff_tensor(f, dim, e.side)
        raise ValueError("Trace must wrap a leaf; use trace_expr()")
    if isinstance(e, (Jump, Avg)):
        return _comp(expand_face_ops(e), dim, domain_coords)
    if isinstance(e, Add):
        parts = [_comp(t, dim, domain_coords) for t in e.terms]
        return {k: sum(p[k] for p in parts) for k in parts[0]}
    if isinstance(e, Mul):
        A, B = _comp(e.a, dim, domain_coords), _comp(e.b, dim, domain_coords)
        if e.a.rank == 0:
            s = A[()]
            return {k: s * v for k, v in B.items()}
        s = B[()]
        return {k: s * v for k, v in A.items()}
    if isinstance(e, Dot):
        A, B = _comp(e.a, dim, domain_coords), _comp(e.b, dim, domain_coords)
        ra, rb = e.a.rank, e.b.rank
        out: Tensor = {}
        for ia in _indices(dim, ra - 1):
            for ib in _indices(dim, rb - 1):
                out[ia + ib] = sum(A[ia + (k,)] * B[(k,) + ib] for k in range(dim))
        return out
    if isinstance(e, Inner):
        A, B = _comp(e.a, dim, domain_coords), _comp(e.b, dim, domain_coords)
        return {(): sum(A[i] * B[i] for i in A)}
    if isinstance(e, Cross):
        if dim != 3:
            raise ValueError("Cross component expansion is defined for dim==3")
        A, B = _comp(e.a, dim, domain_coords), _comp(e.b, dim, domain_coords)
        return {
            (0,): A[(1,)] * B[(2,)] - A[(2,)] * B[(1,)],
            (1,): A[(2,)] * B[(0,)] - A[(0,)] * B[(2,)],
            (2,): A[(0,)] * B[(1,)] - A[(1,)] * B[(0,)],
        }
    if isinstance(e, Grad):
        F = _comp(e.f, dim, domain_coords)
        Xd = _coords_for(e.domain, dim, domain_coords)
        return {i + (k,): sp.diff(F[i], Xd[k]) for i in F for k in range(dim)}
    if isinstance(e, Div):
        F = _comp(e.f, dim, domain_coords)
        Xd = _coords_for(e.domain, dim, domain_coords)
        r = e.f.rank
        return {
            i: sum(sp.diff(F[i + (k,)], Xd[k]) for k in range(dim))
            for i in _indices(dim, r - 1)
        }
    if isinstance(e, Curl):
        if dim != 3:
            raise ValueError("Curl component expansion is defined for dim==3")
        F = _comp(e.f, dim, domain_coords)
        Xd = _coords_for(e.domain, dim, domain_coords)
        return {
            (0,): sp.diff(F[(2,)], Xd[1]) - sp.diff(F[(1,)], Xd[2]),
            (1,): sp.diff(F[(0,)], Xd[2]) - sp.diff(F[(2,)], Xd[0]),
            (2,): sp.diff(F[(1,)], Xd[0]) - sp.diff(F[(0,)], Xd[1]),
        }
    if isinstance(e, Dt):
        if not isinstance(e.f, Field):
            raise ValueError("Dt is only supported on fields")
        return _field_tensor(f"{e.f.name}_t", e.f.rank, dim)
    if isinstance(e, Abs):
        return {(): sp.Abs(_comp(e.f, dim, domain_coords)[()])}
    if isinstance(e, Transpose):
        F = _comp(e.f, dim, domain_coords)
        return {(j, i): F[(i, j)] for i in range(dim) for j in range(dim)}
    raise TypeError(f"unhandled node {type(e).__name__}")


def components(e: Expr, dim: int, domain_coords=None):
    """SymPy component expansion.  Scalars -> sympy expr, tensors -> Array.

    ``domain_coords`` optionally maps domain tags (e.g. 'x', 'v', or None) to a
    tuple of SymPy coordinate symbols, allowing phase-space operators to be
    expanded against distinct coordinate sets.
    """
    T = _comp(e, dim, domain_coords)
    if e.rank == 0:
        return T[()]
    shape = (dim,) * e.rank

    def build(prefix):
        if len(prefix) == e.rank:
            return T[prefix]
        return [build(prefix + (k,)) for k in range(dim)]

    return sp.Array(build(()), shape)


# --------------------------------------------------------------------------
# pretty printing (plain text)
# --------------------------------------------------------------------------
def pretty(e: Expr) -> str:
    p = pretty
    if isinstance(e, Const):
        return str(e.value)
    if isinstance(e, (Field, Coeff, Coord)):
        return e.name
    if isinstance(e, Normal):
        base = "n" if e.kind == "F" else "n_K"
        return f"{base},{e.domain}" if e.domain else base
    if isinstance(e, FluxSym):
        s = f"{e.name}^"
        return f"{s}[{e.domain}]" if e.domain else s
    if isinstance(e, Add):
        return "(" + " + ".join(p(t) for t in e.terms) + ")"
    if isinstance(e, Mul):
        if isinstance(e.a, Const) and e.a.value == -1:
            return f"-{p(e.b)}"
        return f"{p(e.a)}*{p(e.b)}"
    if isinstance(e, Dot):
        return f"({p(e.a)} . {p(e.b)})"
    if isinstance(e, Inner):
        return f"({p(e.a)} : {p(e.b)})"
    if isinstance(e, Cross):
        return f"({p(e.a)} x {p(e.b)})"
    if isinstance(e, Grad):
        op = "grad_h" if e.broken else "grad"
        dom = f"_{e.domain}" if e.domain else ""
        return f"{op}{dom}(" + p(e.f) + ")"
    if isinstance(e, Div):
        op = "div_h" if e.broken else "div"
        dom = f"_{e.domain}" if e.domain else ""
        return f"{op}{dom}(" + p(e.f) + ")"
    if isinstance(e, Curl):
        op = "curl_h" if e.broken else "curl"
        dom = f"_{e.domain}" if e.domain else ""
        return f"{op}{dom}(" + p(e.f) + ")"
    if isinstance(e, Dt):
        return f"d_t {p(e.f)}"
    if isinstance(e, Abs):
        return f"|{p(e.f)}|"
    if isinstance(e, Transpose):
        return f"{p(e.f)}^T"
    if isinstance(e, Trace):
        return f"{p(e.f)}{e.side}"
    if isinstance(e, Jump):
        return f"[[{p(e.f)}]]"
    if isinstance(e, Avg):
        return f"{{{{{p(e.f)}}}}}"
    return repr(e)
