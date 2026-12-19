"""DGTransformation: continuous PDE system -> elementwise DG weak forms.

Pipeline (each stage is recorded as a ``Step`` with assumptions and
certificates; nothing is hidden):

    0  continuous weak statement          int_Omega  (...) v
    1  partition into elements            sum_K int_K, broken operators
    2  integration by parts (per term)    volume terms + element-boundary terms
                                          with *numerical flux placeholders*
    3  element boundary -> faces          interior faces (jumps) / boundary faces
    4  flux substitution                  user-chosen numerical fluxes (never
                                          chosen automatically), extra terms
    5  semi-discrete system               ready for assembly / code generation

Residual convention: for each equation  ``Dt(u) = rhs``  the generator produces
the form  R(v) = int Dt(u) v - int rhs v  and the semi-discrete system is
R(v) = 0 for all v in the DG space.
"""
from __future__ import annotations

from dataclasses import dataclass, field
from typing import Dict, List, Optional, Sequence, Tuple, Union

import sympy as sp

from . import fluxes as fx
from . import interface as itf
from .symbolic_core import (
    Add, Coeff, Const, Curl, Div, Dot, Dt, Expr, Field, FluxSym, Grad, Mul,
    NeedsUserInput, Normal, RankError, Trace, absval, add, avg, components,
    contains, cross, dot, expand_face_ops, grad, has_unbroken_derivative_of_dg,
    inner, is_derivative, jump, mark_broken, mul, neg, pair, pretty, substitute,
    trace_expr, transpose, walk,
)

N = Normal("F")
NK = Normal("K")


# --------------------------------------------------------------------------
# data structures
# --------------------------------------------------------------------------
@dataclass
class IntegralTerm:
    domain: str          # 'Omega' | 'K' | 'dK' | 'F' | 'dOmega'
    integrand: Expr
    tag: str = ""
    note: str = ""
    meta: Optional[dict] = None

    def __str__(self):
        return f"[{self.domain}] {pretty(self.integrand)}   ({self.tag})"


@dataclass
class WeakForm:
    equation: str
    test: Field
    terms: List[IntegralTerm] = field(default_factory=list)

    def by_domain(self, domain: str) -> List[IntegralTerm]:
        return [t for t in self.terms if t.domain == domain]

    def integrand(self, domain: str) -> Expr:
        return add(*[t.integrand for t in self.terms if t.domain == domain])

    def copy(self) -> "WeakForm":
        return WeakForm(self.equation, self.test, list(self.terms))


@dataclass
class Step:
    index: int
    name: str
    rule: str
    description: str
    assumptions: List[str]
    certificates: List[itf.Certificate]
    forms: Dict[str, WeakForm]


@dataclass
class FluxRecord:
    sym: FluxSym
    eq: str
    cls: str                 # 'hyperbolic' | 'parabolic' | 'mixed'
    kind: str                # 'normal_flux' | 'trace'
    phi: Expr                # flux function (normal_flux) or traced field
    coef: sp.Expr
    test: Field
    state: Optional[Field]
    origin: str              # human readable description of the IBP term
    domain: str | None = None


@dataclass
class OpenDecision:
    subject: str
    question: str
    options: List[Tuple[str, str]]


@dataclass
class Equation:
    name: str
    unknown: Field
    kind: str                # 'evolution' | 'algebraic'
    rhs: Expr
    test: Field


# --------------------------------------------------------------------------
# helpers
# --------------------------------------------------------------------------
def scaled(c, e: Expr) -> Expr:
    c = sp.sympify(c)
    return e if c == 1 else mul(Const(c), e)


def split_terms(e: Expr, c=sp.Integer(1)) -> List[Tuple[sp.Expr, Expr]]:
    if isinstance(e, Add):
        out = []
        for t in e.terms:
            out += split_terms(t, c)
        return out
    if isinstance(e, Mul):
        if isinstance(e.a, Const):
            return split_terms(e.b, c * e.a.value)
        if isinstance(e.b, Const):
            return split_terms(e.a, c * e.b.value)
    return [(c, e)]


def classify_term(core: Expr):
    if isinstance(core, Div):
        return "div", core.f
    if isinstance(core, Grad):
        return "grad", core.f
    if isinstance(core, Curl):
        return "curl", core.f
    if (isinstance(core, Dot) and isinstance(core.a, Coeff) and core.a.rank == 2
            and isinstance(core.b, Grad)):
        return "grad_c", (core.a, core.b.f)
    if contains(core, is_derivative):
        raise NeedsUserInput(
            f"term '{pretty(core)}' contains a derivative in a form the "
            "prototype cannot integrate by parts unambiguously (e.g. a "
            "non-conservative product a.grad(u), or a spatially varying "
            "scalar multiplying a divergence).",
            options=["rewrite in conservation form div(...) + source",
                     "supply the intended product rule explicitly"])
    return "source", core


def flux_class(phi: Expr) -> str:
    if isinstance(phi, Field) and phi.role == "aux":
        return "mixed"
    if contains(phi, lambda n: isinstance(n, Grad)):
        return "parabolic"
    return "hyperbolic"


def diffusive_state(phi: Expr) -> Field:
    fs = []
    for n in walk(phi):
        if isinstance(n, Grad) and isinstance(n.f, Field) and n.f not in fs:
            fs.append(n.f)
    if len(fs) != 1:
        raise NeedsUserInput("parabolic flux must depend on the gradient of "
                             f"exactly one field; found {[f.name for f in fs]}")
    return fs[0]


# --------------------------------------------------------------------------
# user-facing system description
# --------------------------------------------------------------------------
class System:
    """Container for fields, coefficients and equations."""

    def __init__(self, name: str = "system", dim: int = 1, periodic: bool = False,
                 periodic_domains: Optional[Sequence[str]] = None):
        self.name, self.dim, self.periodic = name, dim, periodic
        # Optional per-domain periodicity for phase-space systems (e.g. periodic
        # in 'x' but not in 'v').  If None, the global ``periodic`` flag applies
        # to every domain.
        self.periodic_domains = (None if periodic_domains is None
                                 else set(periodic_domains))
        self.fields: Dict[str, Field] = {}
        self.coeffs: Dict[str, Coeff] = {}
        self.equations: List[Equation] = []
        self.bcs: Dict[object, Tuple[str, Optional[Expr]]] = {}

    def is_periodic(self, domain: Optional[str] = None) -> bool:
        """Periodicity of a phase-space domain (``None`` = the spatial domain)."""
        if self.periodic_domains is None:
            return self.periodic
        return domain in self.periodic_domains or None in self.periodic_domains

    # -- declarations ---------------------------------------------------
    def field(self, name, rank=0, space="DG", role="state") -> Field:
        f = Field(name, rank, role, space)
        self.fields[name] = f
        return f

    def coefficient(self, name, rank=0, symmetric=False, continuous=True,
                    constant=False) -> Coeff:
        c = Coeff(name, rank, symmetric, continuous, constant)
        self.coeffs[name] = c
        return c

    def _test_for(self, u: Field, test: Optional[Field]) -> Field:
        return test or Field(f"v_{u.name}", u.rank, "test", "DG")

    def evolve(self, u: Field, rhs: Expr, test: Optional[Field] = None) -> None:
        """Dt(u) = rhs"""
        if rhs.rank != u.rank:
            raise RankError(f"rhs rank {rhs.rank} != rank of {u.name} ({u.rank})")
        self.equations.append(Equation(f"d{u.name}/dt", u, "evolution", rhs,
                                       self._test_for(u, test)))

    def define(self, aux: Field, rhs: Expr, test: Optional[Field] = None) -> None:
        """aux = rhs  (algebraic/constitutive definition of an auxiliary field)"""
        if rhs.rank != aux.rank:
            raise RankError(f"rhs rank {rhs.rank} != rank of {aux.name}")
        if aux.role != "aux":
            raise ValueError(f"{aux.name} must be declared with role='aux'")
        self.equations.append(Equation(f"{aux.name}=def", aux, "algebraic", rhs,
                                       self._test_for(aux, test)))

    def boundary(self, u: Field, kind: str, data: Optional[Expr] = None,
                 domain: Optional[str] = None) -> None:
        """Attach a physical boundary closure.

        ``domain`` selects the phase-space block (e.g. 'x' or 'v'); ``None``
        sets the default for every domain.  Supported closures: ``'dirichlet'``
        and ``'inflow'`` (ghost state = data), ``'outflow'`` (ghost state =
        interior trace).  Specular/reflecting velocity closures need a
        velocity-reflection operator and are not implemented yet.
        """
        if kind not in ("dirichlet", "inflow", "outflow"):
            raise ValueError("supported physical boundary closures: "
                             "'dirichlet' / 'inflow' (ghost state = data), "
                             "'outflow' (ghost state = interior trace)")
        key = u.name if domain is None else (u.name, domain)
        self.bcs[key] = (kind, data)

    # -- derivation -------------------------------------------------------
    def derive(self, flux=None, ibp="weak") -> "DGResult":
        return _Deriver(self, flux or {}, ibp).run()


# --------------------------------------------------------------------------
# result
# --------------------------------------------------------------------------
@dataclass
class DGResult:
    system: System
    stages: Dict[str, Dict[str, WeakForm]]
    forms: Dict[str, WeakForm]
    history: List[Step]
    records: List[FluxRecord]
    fluxes: Dict[str, fx.NumericalFlux]
    open_decisions: List[OpenDecision]
    assumptions: List[str]
    warnings: List[str]
    flux_properties: Dict[str, Dict[str, bool]]

    @property
    def complete(self) -> bool:
        return not self.open_decisions

    def verify_certificates(self, dims=(1, 2, 3)) -> Dict[str, bool]:
        out = {}
        for s in self.history:
            for c in s.certificates:
                out[f"step{s.index}:{c.name}:{pretty(c.lhs)[:40]}"] = c.verify(dims)
        return out

    def report(self) -> str:
        lines = [f"DG derivation for system '{self.system.name}' "
                 f"(dim={self.system.dim})", ""]
        for s in self.history:
            lines.append(f"Step {s.index}: {s.name}  [{s.rule}]")
            lines.append("  " + s.description)
            for a in s.assumptions:
                lines.append(f"  assumption: {a}")
            lines.append("")
        for eq, f in self.forms.items():
            lines.append(f"Equation {eq}: R({f.test.name}) =")
            for t in f.terms:
                lines.append("   " + str(t))
        if self.open_decisions:
            lines.append("")
            lines.append("OPEN DECISIONS (derivation is a template until resolved):")
            for d in self.open_decisions:
                lines.append(f" * {d.subject}: {d.question}")
                for o, why in d.options:
                    lines.append(f"     - {o}: {why}")
        if self.warnings:
            lines.append("")
            lines += [f"WARNING: {w}" for w in self.warnings]
        return "\n".join(lines)

    def latex(self) -> str:
        from .latex import derivation_latex
        return derivation_latex(self)


# --------------------------------------------------------------------------
# deriver
# --------------------------------------------------------------------------
@dataclass
class _TermInfo:
    k: int
    c: sp.Expr
    core: Expr
    kind: str
    payload: object


class _Deriver:
    def __init__(self, system: System, flux: dict, ibp):
        self.s, self.flux, self.ibp = system, flux, ibp
        self.history: List[Step] = []
        self.records: List[FluxRecord] = []
        self.assumptions: List[str] = [
            "Test and trial functions are broken polynomials (DG space): "
            "traces exist from each side but are generally different.",
            "Each element K is Lipschitz and every field is H^1(K), so the "
            "divergence theorem holds on K.",
            "Interior faces are oriented: n = n^- (outward from the '-' "
            "element, pointing into '+'); [[u]] = u^+ - u^-, "
            "{{u}} = (u^+ + u^-)/2.",
        ]
        self.warnings: List[str] = []
        self.decisions: List[OpenDecision] = []

    # snapshot ---------------------------------------------------------
    def _log(self, name, rule, desc, forms, assumptions=(), certs=()):
        snap = {k: v.copy() for k, v in forms.items()}
        self.history.append(Step(len(self.history), name, rule, desc,
                                 list(assumptions), list(certs), snap))
        for a in assumptions:
            if a not in self.assumptions:
                self.assumptions.append(a)
        return snap

    def _ibp_mode(self, cls: str) -> str:
        if isinstance(self.ibp, dict):
            return self.ibp.get(cls, self.ibp.get("default", "weak"))
        return self.ibp

    # main -------------------------------------------------------------
    def run(self) -> DGResult:
        s = self.s
        stages: Dict[str, Dict[str, WeakForm]] = {}

        # ---- step 0: continuous weak statement ------------------------
        infos: Dict[str, List[_TermInfo]] = {}
        cont: Dict[str, WeakForm] = {}
        for eq in s.equations:
            wf = WeakForm(eq.name, eq.test)
            lhs = pair(Dt(eq.unknown), eq.test) if eq.kind == "evolution" \
                else pair(eq.unknown, eq.test)
            wf.terms.append(IntegralTerm("Omega", lhs,
                                         "mass" if eq.kind == "evolution" else "algebraic"))
            infos[eq.name] = []
            for k, (c, core) in enumerate(split_terms(eq.rhs)):
                kind, payload = classify_term(core)
                infos[eq.name].append(_TermInfo(k, c, core, kind, payload))
                wf.terms.append(IntegralTerm(
                    "Omega", scaled(-c, pair(core, eq.test)), f"term{k}:{kind}"))
            cont[eq.name] = wf
        stages["continuous"] = self._log(
            "continuous weak statement", "multiply by test function & integrate",
            "R(v) = int_Omega (Dt u - rhs) v = 0 for all v; no discretisation yet.",
            cont)

        # ---- step 1: partition ------------------------------------------
        part: Dict[str, WeakForm] = {}
        for name, wf in cont.items():
            part[name] = WeakForm(name, wf.test, [
                IntegralTerm("K", mark_broken(t.integrand), t.tag) for t in wf.terms])
        stages["partition"] = self._log(
            "element partition", "int_Omega = sum_K int_K",
            "Integrals split over elements; every grad/div is declared "
            "elementwise (broken, grad_h/div_h): on a discontinuous space the "
            "continuous operators are distributions with face contributions, "
            "which stage 2-4 account for explicitly.",
            part,
            ["broken operators grad_h/div_h act elementwise on DG fields"])

        # ---- step 2: integration by parts --------------------------------
        ibp_forms: Dict[str, WeakForm] = {}
        certs: List[itf.Certificate] = []
        step_assumptions: List[str] = []
        for eq in s.equations:
            wf = WeakForm(eq.name, eq.test)
            v = eq.test
            # mass / algebraic term (unchanged)
            wf.terms.append(part[eq.name].terms[0])
            for info in infos[eq.name]:
                self._ibp_term(eq, info, wf, certs, step_assumptions)
            ibp_forms[eq.name] = wf
        stages["ibp"] = self._log(
            "integration by parts", "elementwise divergence theorem",
            "Differentiated terms are integrated by parts on each element; "
            "traces of discontinuous quantities on element boundaries are "
            "replaced by single-valued NUMERICAL FLUX placeholders "
            "(FluxSym). Which terms are integrated by parts, and how many "
            "times, is a modelling choice recorded here (option ibp=...).",
            ibp_forms, step_assumptions, certs)

        # ---- step 3: element boundary -> faces ---------------------------
        face_forms: Dict[str, WeakForm] = {}
        certs3: List[itf.Certificate] = []
        for eq in s.equations:
            wf = WeakForm(eq.name, eq.test)
            for t in ibp_forms[eq.name].terms:
                if not t.domain.startswith("dK"):
                    wf.terms.append(t)
                    continue
                self._split_boundary(eq, t, wf, certs3)
            face_forms[eq.name] = wf
        stages["faces"] = self._log(
            "element boundaries -> faces",
            "sum_K int_{dK} I(v_K,n_K) = -int_F I([[v]],n) + int_{dOmega} I(v^-,n)",
            "Each interior face is shared by two elements; since the flux "
            "placeholder is single-valued and I is bilinear in (trace of v, "
            "orientation), the two contributions combine into a jump of the "
            "test function. Physical boundary faces are kept separate."
            + ("  (periodic: all faces are interior, no boundary faces.)"
               if (s.periodic and s.periodic_domains is None) else
               ("  (per-domain periodicity: "
                + ", ".join(sorted(str(d) for d in s.periodic_domains))
                + " periodic.)" if s.periodic_domains is not None else "")),
            face_forms,
            ["numerical flux placeholders are single-valued on interior faces"],
            certs3)

        # ---- step 4: flux substitution ------------------------------------
        final = self._substitute_fluxes(face_forms)
        stages["fluxes"] = final
        props = self._analyse_fluxes()
        self.history.append(Step(
            len(self.history), "numerical flux substitution",
            "user-selected flux templates",
            "Placeholders replaced by the chosen flux families; every term is "
            "tagged by why it is there (required-by-IBP / stability / "
            "adjoint-consistency / ...). Unselected placeholders remain and "
            "are reported as open decisions.",
            [a for nf in self._built.values() for a in nf.assumptions], [],
            {k: v.copy() for k, v in final.items()}))
        for nf in self._built.values():
            for a in nf.assumptions:
                if a not in self.assumptions:
                    self.assumptions.append(a)

        # validation
        for name, wf in final.items():
            for t in wf.terms:
                # on faces, grad(u) inside {{.}}/[[.]] denotes the trace of the
                # gradient; only volume integrands are checked here
                if t.domain == "K" and has_unbroken_derivative_of_dg(t.integrand):
                    self.warnings.append(
                        f"continuous derivative acting on DG field in {t}")

        return DGResult(s, stages, final, self.history, self.records,
                        dict(self._built), self.decisions, self.assumptions,
                        self.warnings, props)

    # ------------------------------------------------------------------
    def _ibp_term(self, eq: Equation, info: _TermInfo, wf: WeakForm,
                  certs: List[itf.Certificate], assum: List[str]):
        c, k, v = info.c, info.k, eq.test
        tag = f"{eq.name}.term{k}"
        if info.kind == "source":
            wf.terms.append(IntegralTerm(
                "K", scaled(-c, pair(mark_broken(info.core), v)), f"source[{k}]"))
            return

        if info.kind == "div":
            phi = info.payload
            if phi.rank != v.rank + 1:
                raise RankError(f"div term needs flux rank {v.rank + 1}, got {phi.rank}")
            cls = flux_class(phi)
            mode = self._ibp_mode(cls)
            dom = getattr(info.core, "domain", None)
            nK = Normal("K", dom)
            nF = Normal("F", dom)
            domtag = f"[{dom}]" if dom else ""
            sym = FluxSym(f"F_{eq.name}_{k}", phi.rank - 1, "normal_flux", dom)
            state = phi if cls == "mixed" else (
                diffusive_state(phi) if cls == "parabolic" else None)
            self.records.append(FluxRecord(sym, eq.name, cls, "normal_flux", phi,
                                           c, v, state, f"div{domtag} term {k} of {eq.name}", dom))
            # product-rule certificate: pair(div Phi, v) + Phi:grad v = div(v.Phi)
            q = mul(v, phi) if v.rank == 0 else dot(v, phi) if v.rank == 1 else None
            if q is not None:
                certs.append(itf.Certificate(
                    f"ibp-product-rule[{tag}]",
                    r"(\nabla\cdot\Phi)\cdot v+\Phi:\nabla v=\nabla\cdot(v\cdot\Phi)",
                    add(pair(Div(phi, domain=dom), v), inner(phi, Grad(v, domain=dom))), Div(q, domain=dom)))
            assum = [f"divergence theorem on each K{domtag}: "
                     "int_K div(q) = int_dK q.n  (q = v.Phi)"]
            assum_here = list(assum)
            face_dom = f"dK{domtag}"
            if mode == "weak":
                wf.terms.append(IntegralTerm(
                    "K", scaled(c, inner(mark_broken(phi), Grad(v, True, dom))),
                    f"ibp-volume[{k}]{domtag}", f"  = -(-c) int_K Phi : grad_h{('_'+dom) if dom else ''} v"))
                wf.terms.append(IntegralTerm(
                    face_dom, scaled(-c, pair(sym, v)), f"ibp-boundary[{k}]{domtag}",
                    f"  = -c int_dK (Phi_hat.n{domtag}) v", meta={"sym": sym, "domain": dom}))
            elif mode == "strong":
                if phi.rank != 1 or v.rank != 0:
                    raise NeedsUserInput(
                        "strong form is implemented for rank-1 fluxes and a "
                        "scalar test function only")
                wf.terms.append(IntegralTerm(
                    "K", scaled(-c, pair(Div(mark_broken(phi), True, dom), v)),
                    f"strong-volume[{k}]{domtag}",
                    f"  = -c int_K div_h{('_'+dom) if dom else ''}(Phi) v   (derivative stays on Phi)"))
                wf.terms.append(IntegralTerm(
                    face_dom, scaled(-c, mul(add(sym, neg(dot(phi, nK))), v)),
                    f"strong-boundary[{k}]{domtag}",
                    f"  = -c int_dK (Phi_hat.n - Phi.n){domtag} v",
                    meta={"strong": (c, phi, sym, v), "domain": dom}))
                certs.append(itf.product_identity_certificate(phi, v))
                assum_here.append("strong form: int_K div(Phi) v kept as is, "
                                  "boundary correction (Phi_hat - Phi).n")
            else:
                raise ValueError(f"unknown ibp mode {mode}")
            assum += [a for a in assum_here if a not in assum]
            return

        if info.kind == "curl":
            phi = info.payload
            if phi.rank != 1 or v.rank != 1:
                raise NeedsUserInput(
                    "curl IBP is implemented for a rank-1 vector flux and a "
                    "rank-1 vector test function")
            dom = getattr(info.core, "domain", None)
            nK = Normal("K", dom)
            domtag = f"[{dom}]" if dom else ""
            # single-valued vector (tangential) trace placeholder: the boundary
            # integrand is v . (n x Phi_hat), so Phi_hat itself is even under
            # side swap while n x Phi_hat is odd.
            sym = FluxSym(f"C_{eq.name}_{k}", 1, "trace", dom)
            self.records.append(FluxRecord(
                sym, eq.name, "curl", "trace", phi, c, v, None,
                f"curl{domtag} term {k} of {eq.name}", dom))
            certs.append(itf.Certificate(
                f"ibp-curl[{tag}]",
                r"v\cdot\nabla\times\Phi-\Phi\cdot\nabla\times v"
                r"=\nabla\cdot(\Phi\times v)",
                add(pair(Curl(phi, domain=dom), v),
                    neg(pair(phi, Curl(v, domain=dom)))),
                Div(cross(phi, v), domain=dom),
                dims=(3,)))
            assum.append(
                f"curl product rule / divergence theorem on each K{domtag}: "
                "int_K div(Phi x v) = int_dK (Phi x v).n")
            wf.terms.append(IntegralTerm(
                "K", scaled(-c, pair(phi, Curl(v, True, dom))),
                f"ibp-volume[{k}]{domtag}",
                f"  = -c int_K Phi . curl_h{('_'+dom) if dom else ''}(v)"))
            wf.terms.append(IntegralTerm(
                f"dK{domtag}", scaled(-c, pair(cross(nK, sym), v)),
                f"ibp-boundary[{k}]{domtag}",
                f"  = -c int_dK (n x Phi_hat{domtag}) . v",
                meta={"sym": sym, "domain": dom}))
            return

        # grad and grad_c
        if info.kind == "grad":
            p, w_eff = info.payload, v
            origin = "grad"
            dom = getattr(info.core, "domain", None)
        else:  # grad_c : C grad p tested with v  ->  grad p . (C^T v)
            C, p = info.payload
            dom = getattr(info.core.b, "domain", None) if hasattr(info.core, 'b') else None
            if p.rank != 0 or v.rank != 1:
                raise NeedsUserInput("C.grad(p) is supported for scalar p only")
            if C.symmetric:
                w_eff = dot(C, v)
                assum.append(f"{C.name} symmetric: (C grad p).v = grad p.(C v)")
            else:
                w_eff = dot(transpose(C), v)
            origin = "grad_c"
        if w_eff.rank != p.rank + 1:
            raise RankError("gradient term: test-function rank mismatch")
        nK = Normal("K", dom)
        domtag = f"[{dom}]" if dom else ""
        sym = FluxSym(f"{p.name}_hat_{eq.name}_{k}", p.rank, "trace", dom)
        self.records.append(FluxRecord(sym, eq.name, "mixed", "trace", p, c, v, p,
                                       f"{origin}{domtag} term {k} of {eq.name}", dom))
        # product-rule certificate: pair(p, div w) + grad p : w = div(p.w)
        q = mul(p, w_eff) if p.rank == 0 else dot(p, w_eff)
        certs.append(itf.Certificate(
            f"ibp-product-rule[{tag}]",
            r"p\,\nabla\cdot w+\nabla p:w=\nabla\cdot(p\,w)",
            add(pair(p, Div(w_eff, domain=dom)), inner(Grad(p, domain=dom), w_eff)), Div(q, domain=dom)))
        assum.append(f"divergence theorem on each K{domtag}: int_K div(p w) = int_dK p w.n")
        wf.terms.append(IntegralTerm(
            "K", scaled(c, pair(p, Div(mark_broken(w_eff), True, dom))), f"ibp-volume[{k}]{domtag}",
            f"  = -c * (-int_K p div_h{('_'+dom) if dom else ''} w)"))
        wf.terms.append(IntegralTerm(
            f"dK{domtag}", scaled(-c, pair(sym, dot(w_eff, nK))), f"ibp-boundary[{k}]{domtag}",
            f"  = -c int_dK p_hat (w.n{domtag})", meta={"sym": sym, "domain": dom}))

    # ------------------------------------------------------------------
    def _split_boundary(self, eq: Equation, t: IntegralTerm, wf: WeakForm,
                        certs: List[itf.Certificate]):
        v = eq.test
        dom = (t.meta or {}).get("domain")
        domtag = f"[{dom}]" if dom else ""
        face_name = f"F{domtag}"
        bdry_name = f"dOmega{domtag}"
        if t.meta and "strong" in t.meta:
            c, phi, sym, vv = t.meta["strong"]
            n = Normal("F", dom)
            s_int = add(neg(mul(add(sym, neg(dot(avg(phi), n))), jump(vv))),
                        mul(dot(jump(phi), n), avg(vv)))
            wf.terms.append(IntegralTerm(face_name, scaled(-c, s_int), t.tag + ":" + face_name,
                                         f"interior faces{domtag} (strong-form correction)"))
            if not self.s.is_periodic(dom):
                bdry = mul(add(sym, neg(dot(trace_expr(phi, "-"), n))),
                           Trace(vv, "-"))
                wf.terms.append(IntegralTerm(bdry_name, scaled(-c, bdry),
                                             t.tag + ":" + bdry_name))
            # certificate: sum over both neighbours equals s_int
            vm, vp = Trace(vv, "-"), Trace(vv, "+")
            lhs = add(mul(sym, add(vm, neg(vp))),
                      neg(pair(dot(trace_expr(phi, "-"), n), vm)),
                      pair(dot(trace_expr(phi, "+"), n), vp))
            certs.append(itf.Certificate("strong-face-sum",
                                         "face sum of the strong-form correction",
                                         lhs, s_int))
            return
        integrand = t.integrand
        wf.terms.append(IntegralTerm(
            face_name, itf.face_sum_interior(integrand, v), t.tag + ":" + face_name,
            f"interior faces{domtag}: jump of the test function"))
        certs.append(itf.verify_face_sum(integrand, v))
        if not self.s.is_periodic(dom):
            wf.terms.append(IntegralTerm(
                bdry_name, itf.face_sum_boundary(integrand, v), t.tag + ":" + bdry_name,
                f"physical boundary faces{domtag}: single adjacent element"))

    # ------------------------------------------------------------------
    def _lookup(self, rec: FluxRecord):
        # most specific first: (eq, cls, domain), (cls, domain), (eq, cls), cls, sym
        keys = []
        if rec.domain is not None:
            keys += [(rec.eq, rec.cls, rec.domain), (rec.cls, rec.domain)]
        keys += [(rec.eq, rec.cls), rec.cls, rec.sym.name]
        for key in keys:
            if key in self.flux:
                return self.flux[key]
        return None

    def _ghost_data(self, domain: Optional[str] = None) -> Dict[str, Expr]:
        """Boundary data visible on a face of ``domain``.

        Domain-specific ``(field, domain)`` entries override defaults keyed by
        field name alone.
        """
        out: Dict[str, Expr] = {}
        # first pass: defaults (no domain)
        for key, (k, d) in self.s.bcs.items():
            if isinstance(key, tuple):
                continue
            if k in ("dirichlet", "inflow") and d is not None:
                out[key] = d
        # second pass: domain-specific overrides
        for key, (k, d) in self.s.bcs.items():
            if not isinstance(key, tuple):
                continue
            name, dom = key
            if dom == domain and k in ("dirichlet", "inflow") and d is not None:
                out[name] = d
        return out

    def _substitute_fluxes(self, forms: Dict[str, WeakForm]) -> Dict[str, WeakForm]:
        self._built: Dict[str, fx.NumericalFlux] = {}
        chosen: Dict[str, Tuple[fx.NumericalFlux, FluxRecord]] = {}
        done = set()
        for rec in self.records:
            if rec.sym.name in done:
                continue
            choice = self._lookup(rec)
            if choice is None:
                self.decisions.append(OpenDecision(
                    rec.sym.name,
                    f"choose a numerical flux for the {rec.cls} term "
                    f"({rec.origin}); it is required by integration by parts",
                    fx.CATALOG[rec.cls]))
                continue
            if rec.cls not in choice.applies_to:
                raise NeedsUserInput(
                    f"flux family '{choice.family}' does not apply to "
                    f"{rec.cls} fluxes (applies to {choice.applies_to})")
            ctxs = self._contexts(rec)
            if ctxs is None:
                self.decisions.append(OpenDecision(
                    rec.sym.name, "mixed flux has no partner record", []))
                continue
            nf = choice.build(ctxs)
            for ctx in ctxs.values():
                done.add(ctx.sym.name)
                chosen[ctx.sym.name] = (nf, rec)
            self._built[nf.name + ":" + rec.sym.name] = nf
        if any(k == "mixed" for k in (r.cls for r in self.records)) \
                and any(k in ("dirichlet", "inflow") for k, _ in self.s.bcs.values()):
            if any(isinstance(self._lookup(r), fx.LDG) for r in self.records
                   if r.cls == "mixed"):
                raise NeedsUserInput(
                    "LDG with Dirichlet data needs u_hat = g on the boundary; "
                    "the ghost-state closure used here would give a different "
                    "scheme. Not implemented in the prototype.")

        out: Dict[str, WeakForm] = {}
        # extras are added once per flux object, to the equation of the record
        added_extra = set()
        for eq in self.s.equations:
            wf = WeakForm(eq.name, eq.test)
            for t in forms[eq.name].terms:
                if t.domain == "F" or t.domain.startswith("F["):
                    expr = t.integrand
                    for name, (nf, rec) in chosen.items():
                        sym = next(r.sym for r in self.records if r.sym.name == name)
                        expr = substitute(expr, {sym: nf.expression(name)})
                    wf.terms.append(IntegralTerm(t.domain, expr, t.tag, t.note))
                elif t.domain == "dOmega" or t.domain.startswith("dOmega["):
                    dom = None
                    if t.domain.startswith("dOmega[") and t.domain.endswith("]"):
                        dom = t.domain[len("dOmega["):-1]
                    ghost = self._ghost_data(dom)
                    expr = t.integrand
                    for name, (nf, rec) in chosen.items():
                        sym = next(r.sym for r in self.records if r.sym.name == name)
                        expr = substitute(expr, {sym: itf.ghost_state(
                            nf.expression(name), ghost)})
                    if any(r.sym == s_ for r in self.records for s_ in
                           [x for x in walk(expr) if isinstance(x, FluxSym)]):
                        pass
                    wf.terms.append(IntegralTerm(t.domain, expr, t.tag, t.note))
                else:
                    wf.terms.append(t)
            # extra (non-flux) terms belonging to this equation
            for name, (nf, rec) in chosen.items():
                if rec.eq != eq.name or (id(nf), eq.name) in added_extra:
                    continue
                added_extra.add((id(nf), eq.name))
                for ex in nf.extras:
                    wf.terms.append(IntegralTerm("F", ex.expr, f"extra:{ex.category}",
                                                 ex.justification))
                    if not self.s.is_periodic(rec.domain):
                        wf.terms.append(IntegralTerm(
                            "dOmega", itf.ghost_state(ex.expr, self._ghost_data(rec.domain)),
                            f"extra:{ex.category}", ex.justification + " (boundary)"))
            out[eq.name] = wf
        return out

    def _contexts(self, rec: FluxRecord):
        if rec.cls != "mixed":
            return {"flux": fx.FluxContext(rec.cls, rec.phi, rec.state, rec.test,
                                           rec.coef, rec.sym)}
        # mixed: pair normal-flux record (phi = sigma) with trace record in sigma's eq
        if rec.kind == "normal_flux":
            fl = rec
            sigma = rec.phi
            tr = next((r for r in self.records if r.kind == "trace"
                       and any(e.unknown == sigma and e.name == r.eq
                               for e in self.s.equations)), None)
        else:
            tr = rec
            sigma = next(e.unknown for e in self.s.equations if e.name == rec.eq)
            fl = next((r for r in self.records if r.kind == "normal_flux"
                       and r.phi == sigma), None)
        if tr is None or fl is None:
            return None
        return {
            "flux": fx.FluxContext("mixed", None, fl.phi, fl.test, fl.coef, fl.sym,
                                   aux=fl.phi),
            "trace": fx.FluxContext("mixed", None, tr.phi, tr.test, tr.coef, tr.sym,
                                    aux=fl.phi),
        }

    # ------------------------------------------------------------------
    def _analyse_fluxes(self):
        props: Dict[str, Dict[str, bool]] = {}
        for key, nf in self._built.items():
            for sym_name, terms in nf.targets.items():
                rec = next(r for r in self.records if r.sym.name == sym_name)
                expr = nf.expression(sym_name)
                if rec.kind == "normal_flux":
                    ref = dot(trace_expr(rec.phi, "-"), N) if rec.cls != "mixed" \
                        else dot(trace_expr(rec.phi, "-"), N)
                else:
                    ref = trace_expr(rec.phi, "-")
                try:
                    cons = fx.check_consistency(expr, ref)
                    cvt = fx.check_conservative(expr, rec.kind)
                except Exception as exc:  # pragma: no cover - diagnostic path
                    self.warnings.append(f"could not analyse {sym_name}: {exc}")
                    continue
                props[sym_name] = {"consistent": cons, "conservative": cvt}
                if not cons:
                    self.warnings.append(f"flux {nf.name} for {sym_name} is NOT consistent")
                if not cvt:
                    self.warnings.append(
                        f"flux {nf.name} for {sym_name} is NOT single-valued "
                        "(conservation of the integral is lost)")
        return props
