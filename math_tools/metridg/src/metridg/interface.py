"""InterfaceAnalysis: element boundaries -> interior faces / boundary faces.

The central rule (``face_sum_interior``): for any element-boundary integrand
``I(v_K, n_K)`` that is *linear* in the test-function trace and in the
element normal, and whose remaining factors are single-valued on the face,

    sum_K int_{dK} I(v_K, n_K)  =  - int_F I([[v]], n)          (n = n^-)

Proof: the two elements sharing F contribute I(v^-, n) + I(v^+, -n)
= I(v^- - v^+, n) = -I([[v]], n)  by bilinearity in (v, n).  The identity is
re-verified symbolically (component expansion) for every concrete integrand by
``verify_face_sum``.

Also provided: the product identity used by strong-form DG,

    a^+ b^+ - a^- b^-  =  [[a]] {{b}} + {{a}} [[b]],

and the "ghost state" closure used to specialise interior-face flux
expressions to physical boundary faces.
"""
from __future__ import annotations

from dataclasses import dataclass
from typing import Callable, Dict, Optional, Tuple

import sympy as sp

from .symbolic_core import (
    Abs, Add, Avg, Coeff, Const, Cross, Curl, Div, Dot, Expr, Field, FluxSym,
    Grad, Inner, Jump, Mul, NeedsUserInput, Normal, Trace, Transpose, add, avg,
    components, contains, dot, expand_face_ops, jump, mul, neg, pair, substitute,
    transform, trace_expr, walk,
)


# --------------------------------------------------------------------------
# certificates
# --------------------------------------------------------------------------
@dataclass
class Certificate:
    """A pointwise algebraic identity ``lhs == rhs`` checked by component
    expansion in dimensions ``dims``.  (Integral identities such as the
    divergence theorem are *assumptions*, not certificates.)"""

    name: str
    statement: str
    lhs: Expr
    rhs: Expr
    assumptions: Tuple[str, ...] = ()
    dims: Tuple[int, ...] = (1, 2, 3)

    def verify(self, dims=None) -> bool:
        if dims is None:
            dims = self.dims
        else:
            dims = tuple(d for d in dims if d in self.dims)
        for d in dims:
            L, R = components(self.lhs, d), components(self.rhs, d)
            if self.lhs.rank == 0:
                diff = sp.expand(L - R)
                if diff != 0 and sp.simplify(diff) != 0:
                    return False
            else:
                for a, b in zip(sp.flatten(L.tolist()), sp.flatten(R.tolist())):
                    diff = sp.expand(a - b)
                    if diff != 0 and sp.simplify(diff) != 0:
                        return False
        return True


# --------------------------------------------------------------------------
# single-valuedness
# --------------------------------------------------------------------------
def _unsealed_leaves(e: Expr, sealed: bool = False):
    """Leaves that would be two-valued on an interior face."""
    if isinstance(e, (Jump, Avg, Trace)):
        return []
    if isinstance(e, Field):
        return [] if (e.space == "CG" or sealed) else [e]
    if isinstance(e, Coeff):
        return [] if e.continuous else [e]
    out = []
    for c in e.children():
        out += _unsealed_leaves(c, sealed)
    return out


def assert_single_valued(e: Expr, what: str):
    bad = _unsealed_leaves(e)
    if bad:
        raise NeedsUserInput(
            f"{what} contains two-valued data {[str(b) for b in bad]} outside "
            "jump/average/trace operators; the face sum rule needs either a "
            "numerical flux for it or an explicit trace.",
            options=["replace by a numerical flux", "mark coefficient continuous"],
        )


# --------------------------------------------------------------------------
# face-sum rule
# --------------------------------------------------------------------------
def _is_odd(x: Expr) -> bool:
    """Factors that change sign when the face is seen from the other side:
    the element normal and element-relative normal fluxes."""
    return (isinstance(x, Normal) and x.kind == "K") or (
        isinstance(x, FluxSym) and x.kind == "normal_flux")


def _check_test_linear(integrand: Expr, test: Field):
    # test must appear exactly once and not under a nonlinear node
    odd = sum(1 for x in walk(integrand) if _is_odd(x))
    if odd != 1:
        raise NeedsUserInput(
            f"element-boundary integrand has {odd} orientation-odd factors "
            "(element normal / normal flux); exactly one is required by the "
            "face sum rule")
    n = sum(1 for x in walk(integrand) if x == test)
    if n != 1:
        raise NeedsUserInput(
            f"element-boundary integrand must be linear in the test function "
            f"'{test.name}' (appears {n} times)")
    for x in walk(integrand):
        if isinstance(x, (Grad, Div)) and contains(x.f, lambda y: y == test):
            raise NeedsUserInput(
                "derivative of the test function on the element boundary: "
                "the face sum rule is not implemented for this case")
        if isinstance(x, Coeff) and not x.continuous:
            raise NeedsUserInput(
                f"discontinuous coefficient '{x.name}' multiplies the test "
                "function on a face; its trace from each side must be chosen")


def _normal_repl(integrand: Expr, to_kind: str):
    repl = {}
    for x in walk(integrand):
        if isinstance(x, Normal) and x.kind == "K":
            repl[x] = Normal(to_kind, x.domain)
    return repl


def face_sum_interior(integrand: Expr, test: Field) -> Expr:
    """sum_K int_{dK} I(v_K, n_K)  ->  - int_F I([[v]], n)."""
    _check_test_linear(integrand, test)
    repl = {test: Jump(test)}
    repl.update(_normal_repl(integrand, "F"))
    new = substitute(integrand, repl)
    return neg(new)


def face_sum_boundary(integrand: Expr, test: Field) -> Expr:
    """Boundary faces: the single adjacent element is the '-' side."""
    _check_test_linear(integrand, test)
    repl = {test: Trace(test, "-")}
    repl.update(_normal_repl(integrand, "F"))
    return substitute(integrand, repl)


def verify_face_sum(integrand: Expr, test: Field, dims=(1, 2, 3)) -> Certificate:
    """Certificate: I(v^-, n) + I(v^+, -n) == -I([[v]], n)."""
    repl_left = {test: Trace(test, "-")}
    repl_left.update(_normal_repl(integrand, "F"))
    left = substitute(integrand, repl_left)
    flip = {test: Trace(test, "+")}
    for x in walk(integrand):
        if isinstance(x, Normal) and x.kind == "K":
            flip[x] = neg(Normal("F", x.domain))
        if isinstance(x, FluxSym) and x.kind == "normal_flux":
            flip[x] = neg(x)      # F_hat.n_K from the "+" side is -F_hat.n
    right = substitute(integrand, flip)
    has_cross = any(isinstance(n, (Cross, Curl)) for n in walk(integrand))
    return Certificate(
        name="face-sum",
        statement=r"I(v^-,n)+I(v^+,-n) = -I(\llbracket v\rrbracket,n)",
        lhs=add(left, right),
        rhs=face_sum_interior(integrand, test),
        assumptions=("remaining factors single-valued on the face",
                     "I bilinear in (test trace, element normal)"),
        dims=(3,) if has_cross else (1, 2, 3),
    )


def product_identity_certificate(phi: Expr, v: Expr) -> Certificate:
    """a+ b+ - a- b- = [[a]]{{b}} + {{a}}[[b]]  with a = phi.n, b = v."""
    n = Normal("F")
    lhs = add(pair(dot(trace_expr(phi, "+"), n), trace_expr(v, "+")),
              neg(pair(dot(trace_expr(phi, "-"), n), trace_expr(v, "-"))))
    rhs = add(pair(dot(Jump(phi), n), Avg(v)), pair(dot(Avg(phi), n), Jump(v)))
    return Certificate(
        name="product-jump-average",
        statement=r"a^+b^+-a^-b^- = \llbracket a\rrbracket\{\!\{b\}\!\}"
                  r"+\{\!\{a\}\!\}\llbracket b\rrbracket",
        lhs=lhs, rhs=rhs)


# --------------------------------------------------------------------------
# swapping sides (used to test conservation of numerical fluxes)
# --------------------------------------------------------------------------
def swap_sides(e: Expr) -> Expr:
    """View the face from the other element: '+' <-> '-' and n -> -n."""
    e = expand_face_ops(e)

    def rec(x: Expr) -> Expr:
        if isinstance(x, Trace):
            return Trace(x.f, "-" if x.side == "+" else "+")
        if isinstance(x, Normal) and x.kind == "F":
            return neg(Normal("F", x.domain))
        ch = x.children()
        return x.rebuild([rec(c) for c in ch]) if ch else x

    return rec(e)


# --------------------------------------------------------------------------
# boundary closure by ghost state
# --------------------------------------------------------------------------
def ghost_state(expr: Expr, data: Optional[Dict[str, Expr]] = None) -> Expr:
    """Specialise an interior-face expression to a physical boundary face.

    * state/aux fields: u^+ := data[u.name] if given, else u^- (extrapolation)
    * gradients: (grad u)^+ := (grad u)^- always
    * test fields: v^+ := v^-
    * discontinuous coefficients: c^+ := c^-
    The result contains only '-' traces and explicit boundary data.
    """
    data = data or {}
    e = expand_face_ops(expr)

    def rec(x: Expr) -> Expr:
        if isinstance(x, Grad) and isinstance(x.f, Trace) and x.f.side == "+":
            return Grad(Trace(x.f.f, "-"), x.broken)
        if isinstance(x, Trace) and x.side == "+":
            f = x.f
            if isinstance(f, Field) and f.role != "test" and f.name in data:
                return data[f.name]
            return Trace(f, "-")
        ch = x.children()
        return x.rebuild([rec(c) for c in ch]) if ch else x

    return rec(e)
