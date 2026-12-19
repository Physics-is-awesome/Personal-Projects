"""NumericalFluxes: configurable flux templates with *classified* terms.

Every flux is a sum of ``FluxTerm`` objects, each carrying a category:

    required-by-IBP   the term (or its consistent central part) is forced by
                      integrating by parts a discontinuous quantity
    stability         added to control energy/entropy, vanishes for smooth data
    conservation      needed so that the flux is single-valued (telescoping)
    adjoint-consistency   test-function-side term (not a flux)
    degeneracy        needed to preserve a metriplectic degeneracy (reserved)
    user              user-defined, unclassified

No flux is selected automatically.  ``catalog(cls)`` lists the options that are
mathematically applicable to a flux class and what each of them guarantees.
"""
from __future__ import annotations

from dataclasses import dataclass, field
from typing import Callable, Dict, List, Optional, Sequence

import sympy as sp

from .symbolic_core import (
    Abs, Coeff, Const, Div, Dot, Expr, Field, FluxSym, Grad, Mul, NeedsUserInput,
    Normal, absval, add, avg, components, contains, dot, jump, mul, neg, pair,
    substitute, walk,
)

N = Normal("F")

IBP = "required-by-IBP"
STAB = "stability"
CONS = "conservation"
ADJ = "adjoint-consistency"
USER = "user-defined"


@dataclass
class FluxTerm:
    expr: Expr
    category: str
    justification: str


@dataclass
class ExtraTerm:
    """A face term that is not part of any flux (e.g. SIPG symmetrisation).
    ``expr`` is an integrand in the *residual* convention on interior faces."""

    expr: Expr
    category: str
    justification: str


@dataclass
class NumericalFlux:
    name: str
    family: str
    targets: Dict[str, List[FluxTerm]]  # FluxSym.name -> terms
    extras: List[ExtraTerm] = field(default_factory=list)
    assumptions: List[str] = field(default_factory=list)
    params: Dict[str, object] = field(default_factory=dict)

    def expression(self, sym_name: str) -> Expr:
        return add(*[t.expr for t in self.targets[sym_name]])

    def categories(self) -> Dict[str, List[str]]:
        return {k: [t.category for t in v] for k, v in self.targets.items()}


# --------------------------------------------------------------------------
# context handed to flux builders
# --------------------------------------------------------------------------
@dataclass
class FluxContext:
    cls: str                       # 'hyperbolic' | 'parabolic' | 'mixed'
    phi: Optional[Expr]            # flux function (normal_flux records)
    state: Optional[Field]         # the field the flux is a function of
    test: Field
    coef: sp.Expr                  # constant multiplier of the rhs term
    sym: FluxSym
    partner: Optional["FluxContext"] = None  # mixed: the trace-flux record
    aux: Optional[Field] = None              # mixed: sigma


# --------------------------------------------------------------------------
# helpers
# --------------------------------------------------------------------------
def state_fields(phi: Expr) -> List[Field]:
    """DG state fields on which phi depends *without* differentiation."""
    out: List[Field] = []

    def rec(x: Expr, under_grad: bool):
        if isinstance(x, Field) and x.role != "test" and not under_grad:
            if x not in out:
                out.append(x)
        for c in x.children():
            rec(c, under_grad or isinstance(x, Grad))

    rec(phi, False)
    return out


def linear_jacobian(phi: Expr, u: Field) -> Expr:
    """For Phi(u) = a u return ``a`` (verified linear & homogeneous in u)."""
    a = substitute(phi, {u: Const(sp.Integer(1))})
    for d in (1, 2):
        L = components(phi, d)
        R = components(mul(u, a), d)
        diff = [sp.simplify(x - y) for x, y in zip(sp.flatten(L.tolist()),
                                                    sp.flatten(R.tolist()))]
        if any(x != 0 for x in diff):
            raise NeedsUserInput(
                "flux is not linear-homogeneous in the state; the wave-speed "
                "bound cannot be extracted automatically",
                options=["supply UserFlux(...)", "linearise explicitly"])
    return a


def _hyperbolic_setup(ctx: FluxContext):
    if ctx.phi is None or ctx.phi.rank != 1:
        raise NeedsUserInput("hyperbolic flux builders support rank-1 fluxes "
                             "of a scalar state (systems: roadmap Phase III+)")
    fs = state_fields(ctx.phi)
    if len(fs) != 1 or fs[0].rank != 0:
        raise NeedsUserInput(
            f"flux depends on states {[f.name for f in fs]}; a scalar state is "
            "required for automatic wave-speed extraction")
    u = fs[0]
    a = linear_jacobian(ctx.phi, u)
    return u, a


# --------------------------------------------------------------------------
# flux families (user-facing choices)
# --------------------------------------------------------------------------
class FluxChoice:
    family = "abstract"
    applies_to: Sequence[str] = ()

    def build(self, ctxs: Dict[str, FluxContext]) -> NumericalFlux:  # pragma: no cover
        raise NotImplementedError


def _central_term(ctx: FluxContext, u: Field) -> FluxTerm:
    return FluxTerm(dot(avg(ctx.phi), N), IBP,
                    "consistent single-valued part of the integration-by-parts "
                    "boundary flux; reduces to Phi.n for smooth data")


@dataclass(frozen=True)
class Central(FluxChoice):
    family = "central"
    applies_to = ("hyperbolic",)

    def build(self, ctxs):
        ctx = ctxs["flux"]
        fs = state_fields(ctx.phi)
        if len(fs) != 1:
            raise NeedsUserInput("central flux needs a flux of exactly one "
                                 f"state field; found {[f.name for f in fs]}")
        u = fs[0]  # no wave-speed extraction needed: nonlinear fluxes allowed
        return NumericalFlux(
            f"central[{u.name}]", self.family,
            {ctx.sym.name: [_central_term(ctx, u)]})


@dataclass(frozen=True)
class Upwind(FluxChoice):
    family = "upwind"
    applies_to = ("hyperbolic",)

    def build(self, ctxs):
        ctx = ctxs["flux"]
        u, a = _hyperbolic_setup(ctx)
        speed = absval(dot(a, N))
        pen = FluxTerm(mul(sp.Rational(-1, 2), mul(speed, jump(u))), STAB,
                       "-1/2 |a.n| [[u]] : selects the upstream trace; "
                       "keeps the flux single-valued")
        return NumericalFlux(
            f"upwind[{u.name}]", self.family,
            {ctx.sym.name: [_central_term(ctx, u), pen]},
            assumptions=["flux linear-homogeneous in u (Phi = a u), verified "
                         "symbolically; |a.n| is then the exact wave speed"])


@dataclass(frozen=True)
class LocalLaxFriedrichs(FluxChoice):
    family = "llf"
    applies_to = ("hyperbolic",)

    def build(self, ctxs):
        ctx = ctxs["flux"]
        u, a = _hyperbolic_setup(ctx)
        if contains(a, lambda x: isinstance(x, Coeff) and not x.continuous):
            raise NeedsUserInput(
                "LLF needs max(|a^-.n|,|a^+.n|) for a discontinuous velocity; "
                "a Max node is not implemented in the prototype")
        speed = absval(dot(a, N))
        pen = FluxTerm(mul(sp.Rational(-1, 2), mul(speed, jump(u))), STAB,
                       "-1/2 max(|lambda^-|,|lambda^+|) [[u]]; equals the upwind "
                       "dissipation when the velocity is single-valued")
        return NumericalFlux(
            f"llf[{u.name}]", self.family,
            {ctx.sym.name: [_central_term(ctx, u), pen]},
            assumptions=["velocity single-valued, so local max = |a.n|"])


@dataclass(frozen=True)
class Rusanov(FluxChoice):
    max_speed: sp.Expr = sp.Symbol("c_max", positive=True)
    family = "rusanov"
    applies_to = ("hyperbolic",)

    def build(self, ctxs):
        ctx = ctxs["flux"]
        u, a = _hyperbolic_setup(ctx)
        pen = FluxTerm(mul(sp.Rational(-1, 2), mul(Const(self.max_speed), jump(u))),
                       STAB, "-1/2 c_max [[u]] with a global speed bound")
        return NumericalFlux(
            f"rusanov[{u.name}]", self.family,
            {ctx.sym.name: [_central_term(ctx, u), pen]},
            assumptions=[f"USER-SUPPLIED: {self.max_speed} >= |a.n| everywhere "
                         "(not checked by the generator)"],
            params={"c_max": self.max_speed})


def _default_beta():
    return Coeff("beta", rank=1, constant=True)


@dataclass(frozen=True)
class Alternating(FluxChoice):
    """u_hat = {{u}} + (beta.n)[[u]];  beta.n = -1/2 gives u^-, +1/2 gives u^+."""

    beta: Expr = field(default_factory=_default_beta)
    family = "alternating"
    applies_to = ("hyperbolic",)

    def build(self, ctxs):
        ctx = ctxs["flux"]
        u, a = _hyperbolic_setup(ctx)
        u_hat = add(avg(u), mul(dot(self.beta, N), jump(u)))
        phi_hat = substitute(ctx.phi, {u: u_hat})
        return NumericalFlux(
            f"alternating[{u.name}]", self.family,
            {ctx.sym.name: [FluxTerm(
                dot(phi_hat, N), IBP,
                "Phi(u_hat).n with u_hat = {{u}} + (beta.n)[[u]]; consistent "
                "and single-valued; dissipation sign depends on (a.n)(beta.n)")]},
            assumptions=["flux linear in u so Phi(u_hat) is well defined"])


@dataclass(frozen=True)
class InteriorPenalty(FluxChoice):
    """Primal (Arnold et al.) interior penalty family.

    flux:   F_hat.n = {{Phi}}.n + eta [[u]]                 (IBP + stability)
    extra:  + epsilon [[u]] {{Phi[u->v]}}.n  on faces        (adjoint consistency)
    epsilon = +1 SIPG, -1 NIPG, 0 IIPG.
    """

    eta: Expr = Coeff("eta", rank=0, constant=True)
    epsilon: int = 1
    family = "interior_penalty"
    applies_to = ("parabolic",)

    def build(self, ctxs):
        ctx = ctxs["flux"]
        phi, u = ctx.phi, ctx.state
        terms = [
            FluxTerm(dot(avg(phi), N), IBP,
                     "central part {{M grad u}}.n forced by IBP"),
            FluxTerm(mul(self.eta, jump(u)), STAB,
                     "penalty eta [[u]]; coercivity needs eta >= eta_min(p, h, M)"),
        ]
        extras: List[ExtraTerm] = []
        assumptions = []
        if self.epsilon != 0:
            phi_v = substitute(phi, {u: ctx.test})
            extras.append(ExtraTerm(
                mul(ctx.coef * sp.Integer(self.epsilon),
                    mul(jump(u), dot(avg(phi_v), N))),
                ADJ,
                "epsilon [[u]] {{Phi[u->v]}}.n : vanishes for continuous u "
                "(consistent); symmetrises (epsilon=1) the bilinear form"))
            assumptions.append("adjoint-consistency term assumes the operator "
                               "is self-adjoint (M symmetric)")
        names = {1: "SIPG", -1: "NIPG", 0: "IIPG"}
        return NumericalFlux(
            f"ip[{names.get(self.epsilon, self.epsilon)}]", self.family,
            {ctx.sym.name: terms}, extras, assumptions,
            params={"eta": self.eta, "epsilon": self.epsilon})


@dataclass(frozen=True)
class LDG(FluxChoice):
    """Local DG / BR1 pair for  u_t = div(sigma),  sigma = M grad u.

    u_hat       = {{u}} + (beta.n)[[u]]
    sigma_hat.n = {{sigma}}.n - (beta.n)[[sigma]].n + eta [[u]]
    beta = None gives BR1 (central) fluxes.
    """

    beta: Optional[Expr] = None
    eta: Optional[Expr] = None
    family = "ldg"
    applies_to = ("mixed",)

    def build(self, ctxs):
        fl, tr = ctxs["flux"], ctxs["trace"]
        sigma, u = fl.state, tr.state
        bn = None if self.beta is None else dot(self.beta, N)
        u_terms = [FluxTerm(avg(u), IBP, "central trace {{u}} forced by IBP of "
                                         "grad u")]
        s_terms = [FluxTerm(dot(avg(sigma), N), IBP,
                            "central flux {{sigma}}.n forced by IBP of div sigma")]
        if bn is not None:
            u_terms.append(FluxTerm(mul(bn, jump(u)), STAB,
                                    "alternating switch (beta.n)[[u]]"))
            s_terms.append(FluxTerm(neg(mul(bn, dot(jump(sigma), N))), STAB,
                                    "paired alternating switch -(beta.n)[[sigma]].n; "
                                    "must use the same beta as u_hat"))
        if self.eta is not None:
            s_terms.append(FluxTerm(mul(self.eta, jump(u)), STAB,
                                    "penalty eta [[u]]"))
        return NumericalFlux(
            "ldg" if bn is not None else "br1", self.family,
            {fl.sym.name: s_terms, tr.sym.name: u_terms},
            assumptions=["u_hat and sigma_hat use the same beta (LDG pairing)"],
            params={"beta": self.beta, "eta": self.eta})


@dataclass(frozen=True)
class CurlCentral(FluxChoice):
    """Central tangential trace for the curl IBP boundary term.

    The element-boundary integrand is ``(n x Phi_hat) . v``; a central choice
    ``Phi_hat = {{Phi}}`` is single-valued and consistent.  It carries no
    tangential dissipation (the analogue of the central flux for Maxwell).
    """

    family = "curl_central"
    applies_to = ("curl",)

    def build(self, ctxs):
        ctx = ctxs["flux"]
        return NumericalFlux(
            "curl_central", self.family,
            {ctx.sym.name: [FluxTerm(
                avg(ctx.phi), IBP,
                "central vector trace {{Phi}} for the curl IBP boundary term; "
                "n x {{Phi}} is single-valued and orientation-odd")]},
            assumptions=["central tangential flux: no tangential dissipation",
                         "curl IBP requires a vector (H(curl)-like) trace"])


@dataclass(frozen=True)
class CurlAlternating(FluxChoice):
    """Single-valued alternating tangential trace ``Phi_hat = {{Phi}} + (beta·n)[[Phi]]``.

    Mirrors ``Alternating`` for the curl boundary term; ``beta`` is a constant
    vector.  It is single-valued and consistent.  Its tangential dissipation
    sign depends on the coupling/characteristic speeds and is NOT established
    by the generator (no curl energy-production analysis yet; a true upwind
    Maxwell flux needs the characteristic decomposition and is left to
    ``UserFlux``).
    """

    beta: Expr = field(default_factory=_default_beta)
    family = "curl_alternating"
    applies_to = ("curl",)

    def build(self, ctxs):
        ctx = ctxs["flux"]
        phi_hat = add(avg(ctx.phi), mul(dot(self.beta, N), jump(ctx.phi)))
        return NumericalFlux(
            f"curl_alternating[{ctx.sym.name}]", self.family,
            {ctx.sym.name: [FluxTerm(
                phi_hat, IBP,
                "{{Phi}} + (beta.n)[[Phi]] : single-valued alternating "
                "tangential trace; consistency checked, tangential dissipation "
                "sign NOT established by the generator")]},
            assumptions=["beta constant so (beta.n)[[Phi]] is single-valued",
                         "tangential dissipation sign not assumed and not "
                         "analysed by the generator"])


@dataclass(frozen=True)
class UserFlux(FluxChoice):
    """Arbitrary user expression for a *normal flux* (hyperbolic/parabolic/curl)."""

    builder: Callable[[FluxContext], Expr] = None
    label: str = "user"
    family = "user"
    applies_to = ("hyperbolic", "parabolic", "curl")

    def build(self, ctxs):
        ctx = ctxs["flux"]
        e = self.builder(ctx)
        return NumericalFlux(
            f"user[{self.label}]", self.family,
            {ctx.sym.name: [FluxTerm(e, USER, "user-defined; properties are "
                                              "analysed, not assumed")]},
            assumptions=["USER-DEFINED flux: consistency/conservation checked "
                         "symbolically, stability not assumed"])


BR1 = LDG  # BR1 == LDG() with beta=None, eta=None


# --------------------------------------------------------------------------
# catalogue: "present appropriate choices"
# --------------------------------------------------------------------------
CATALOG = {
    "hyperbolic": [
        ("Central()", "consistent, conservative; L2-energy neutral for "
                      "div(a)=0; no dissipation (odd-even decoupling possible)"),
        ("Upwind()", "adds stability term -1/2|a.n|[[u]]; L2-dissipative"),
        ("LocalLaxFriedrichs()", "stability term with local speed bound"),
        ("Rusanov(c_max)", "stability term with USER-SUPPLIED global bound"),
        ("Alternating(beta)", "u_hat={{u}}+(beta.n)[[u]]; dissipation sign "
                              "depends on (a.n)(beta.n)"),
        ("UserFlux(fn)", "anything; properties analysed symbolically"),
    ],
    "parabolic": [
        ("InteriorPenalty(eta, epsilon)", "IBP part + penalty eta (stability) + "
                                          "epsilon-term (adjoint consistency)"),
        ("UserFlux(fn)", "anything; properties analysed symbolically"),
    ],
    "mixed": [
        ("LDG(beta, eta)", "paired alternating fluxes for u_hat, sigma_hat"),
        ("LDG()  # BR1", "central pair; stencil not compact"),
    ],
    "curl": [
        ("CurlCentral()", "central vector trace {{Phi}}; consistent, "
                          "single-valued, no tangential dissipation"),
        ("CurlAlternating(beta)", "{{Phi}} + (beta.n)[[Phi]]; single-valued and "
                                  "consistent; dissipation sign not established"),
        ("UserFlux(fn)", "anything; consistency/conservation analysed symbolically"),
    ],
}


# --------------------------------------------------------------------------
# property analysis (symbolic, no assumptions about the flux family)
# --------------------------------------------------------------------------
def _component_equal(A, B) -> bool:
    """Compare two component expansions (scalars or SymPy Arrays) for equality."""
    if isinstance(A, sp.NDimArray) or isinstance(B, sp.NDimArray):
        fa = sp.flatten(sp.Array(A).tolist())
        fb = sp.flatten(sp.Array(B).tolist())
    else:
        fa, fb = [A], [B]
    for a, b in zip(fa, fb):
        diff = sp.expand(a - b)
        if diff != 0 and sp.simplify(diff) != 0:
            return False
    return True


def check_consistency(expr: Expr, reference: Expr, dims=(1, 2)) -> bool:
    """expr with all '+' traces replaced by '-' must equal ``reference^-``.
    ``reference`` is given with '-' traces already (use trace_expr)."""
    from .symbolic_core import Trace, expand_face_ops

    e = expand_face_ops(expr)

    def rec(x):
        if isinstance(x, Trace) and x.side == "+":
            return Trace(x.f, "-")
        ch = x.children()
        return x.rebuild([rec(c) for c in ch]) if ch else x

    e = rec(e)
    ok = True
    for d in dims:
        L, R = components(e, d), components(expand_face_ops(reference), d)
        ok &= _component_equal(L, R)
    return bool(ok)


def check_conservative(expr: Expr, kind: str, dims=(1, 2)) -> bool:
    """Flux seen from the neighbour equals minus (normal_flux) / plus (trace)."""
    from .interface import swap_sides

    sign = -1 if kind == "normal_flux" else 1
    sw = swap_sides(expr)
    ok = True
    for d in dims:
        L = components(sw, d)
        R = components(expr, d)
        ok &= _component_equal(L, R * sign)
    return bool(ok)
