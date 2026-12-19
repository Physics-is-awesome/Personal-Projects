"""Visualization: LaTeX rendering of expressions, weak forms and derivations.

Preamble macros (``LATEX_PREAMBLE``) avoid a hard dependence on ``stmaryrd``:
``\\dgjump{u}`` and ``\\dgavg{u}`` are defined with plain ``\\left[\\!\\left[`` and
``\\left\\{\\!\\left\\{`` pairs.
"""
from __future__ import annotations

import sympy as sp

from .symbolic_core import (
    Abs, Add, Avg, Coeff, Const, Div, Dot, Dt, Expr, Field, FluxSym, Grad, Inner,
    Jump, Mul, Normal, Trace, Transpose,
)

LATEX_PREAMBLE = r"""
\newcommand{\dgjump}[1]{\left[\!\left[#1\right]\!\right]}
\newcommand{\dgavg}[1]{\left\{\!\left\{#1\right\}\!\right\}}
\newcommand{\bn}{\mathbf{n}}
"""

DOMAIN_LATEX = {
    "Omega": r"\int_{\Omega}",
    "K": r"\sum_{K\in\mathcal T_h}\int_{K}",
    "dK": r"\sum_{K\in\mathcal T_h}\int_{\partial K}",
    "F": r"\sum_{F\in\mathcal F_h^{i}}\int_{F}",
    "dOmega": r"\sum_{F\in\mathcal F_h^{\partial}}\int_{F}",
}
MEASURE = {"Omega": r"\,dx", "K": r"\,dx", "dK": r"\,ds", "F": r"\,ds", "dOmega": r"\,ds"}


def _name(n: str) -> str:
    if "_" in n and not n.startswith("v_") and not n.startswith("F_"):
        pass
    base = n.replace("sigma", r"\sigma").replace("eta", r"\eta").replace("beta", r"\beta")
    if base.startswith("v_"):
        return "v_{" + base[2:] + "}"
    return base


def latex(e: Expr, _top: bool = True) -> str:
    L = lambda x: latex(x, False)  # noqa: E731
    if isinstance(e, Const):
        return sp.latex(e.value)
    if isinstance(e, Field):
        s = _name(e.name)
        return r"\boldsymbol{" + s + "}" if e.rank == 1 else (
            r"\mathbf{" + s + "}" if e.rank == 2 else s)
    if isinstance(e, Coeff):
        s = _name(e.name)
        return r"\boldsymbol{" + s + "}" if e.rank == 1 else (
            r"\mathbb{" + s + "}" if e.rank == 2 else s)
    if isinstance(e, Normal):
        return r"\bn" if e.kind == "F" else r"\bn_K"
    if isinstance(e, FluxSym):
        if e.kind == "trace":
            return r"\widehat{" + _name(e.name.split("_hat")[0]) + "}"
        return r"\widehat{\Phi}_{" + e.name.replace("_", r"\_") + r"}"
    if isinstance(e, Add):
        parts = [L(e.terms[0])]
        for t in e.terms[1:]:
            if isinstance(t, Mul) and isinstance(t.a, Const) and t.a.value < 0:
                parts.append(" - " + _paren_if_sum(
                    t.b if t.a.value == -1 else Mul(Const(-t.a.value), t.b)))
            else:
                parts.append(" + " + L(t))
        return "".join(parts)
    if isinstance(e, Mul):
        if isinstance(e.a, Const) and e.a.value == -1:
            return "-" + _paren_if_sum(e.b)
        return _paren_if_sum(e.a) + " " + _paren_if_sum(e.b)
    if isinstance(e, Dot):
        return _paren_if_prod(e.a) + r"\cdot " + _paren_if_prod(e.b)
    if isinstance(e, Inner):
        sep = r"\cdot " if e.a.rank <= 1 else ":"
        return _paren_if_prod(e.a) + sep + _paren_if_prod(e.b)
    if isinstance(e, Grad):
        return (r"\nabla_h " if e.broken else r"\nabla ") + _paren_if_op(e.f)
    if isinstance(e, Div):
        return (r"\nabla_h\cdot " if e.broken else r"\nabla\cdot ") + _paren_if_op(e.f)
    if isinstance(e, Dt):
        return r"\partial_t\," + L(e.f)
    if isinstance(e, Abs):
        return r"\left|" + L(e.f) + r"\right|"
    if isinstance(e, Transpose):
        return L(e.f) + r"^{\mathsf T}"
    if isinstance(e, Trace):
        return "{" + L(e.f) + "}^{" + e.side + "}"
    if isinstance(e, Jump):
        return r"\dgjump{" + L(e.f) + "}"
    if isinstance(e, Avg):
        return r"\dgavg{" + L(e.f) + "}"
    raise TypeError(type(e))


def _paren_if_sum(e: Expr) -> str:
    s = latex(e, False)
    return r"\left(" + s + r"\right)" if isinstance(e, Add) else s


def _paren_if_prod(e: Expr) -> str:
    s = latex(e, False)
    return r"\left(" + s + r"\right)" if isinstance(e, (Add, Dot, Inner)) else s


def _paren_if_op(e: Expr) -> str:
    s = latex(e, False)
    return r"\left(" + s + r"\right)" if isinstance(e, (Add, Mul, Dot)) else s


def form_latex(wf) -> str:
    """Align environment for one weak form, grouped by integration domain."""
    lines = []
    first = True
    for t in wf.terms:
        sign_lead = "" if first else "&+ "
        lines.append(
            f"{'&' if first else ''}{sign_lead}{DOMAIN_LATEX[t.domain]}"
            f"{latex(t.integrand)}{MEASURE[t.domain]}"
            + (r"\quad\text{[" + t.tag.replace("_", r"\_") + "]}"))
        first = False
    body = " \\\\\n".join(lines)
    return (r"\begin{align*}" "\n" + f"R({latex(wf.test)}) ="
            + "\n" + body + r" \\" + "\n" + r"&= 0" "\n" + r"\end{align*}")


def derivation_latex(res) -> str:
    out = ["% requires the macros in metridg.latex.LATEX_PREAMBLE (\\dgjump, \\dgavg, \\bn)"]
    for s in res.history:
        out.append(f"\\subsection*{{Step {s.index}: {s.name}}}")
        out.append(s.description.replace("_", r"\_").replace("&", r"\&")
                   .replace("%", r"\%"))
        for a in s.assumptions:
            out.append(r"\par\textit{Assumption:} " + a.replace("_", r"\_")
                       .replace("&", r"\&").replace("%", r"\%"))
    out.append(r"\subsection*{Final semi-discrete forms}")
    for wf in res.forms.values():
        out.append(form_latex(wf))
    if res.open_decisions:
        out.append(r"\subsection*{Open decisions}\begin{itemize}")
        for d in res.open_decisions:
            out.append(r"\item " + d.question.replace("_", r"\_"))
        out.append(r"\end{itemize}")
    return "\n".join(out)
