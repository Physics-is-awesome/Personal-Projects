"""VariationalCalculus: Euler operator, functional derivatives, total
divergences.  Independent of the DG layer.

A density is a *total divergence* iff its Euler operator vanishes
identically (standard result of the variational bicomplex).  This gives a
rigorous symbolic test for "equal up to boundary terms", used to check
bracket (anti)symmetry.
"""
from __future__ import annotations

from typing import List, Sequence

import sympy as sp


def euler_operator(density: sp.Expr, f: sp.Function, coords: Sequence[sp.Symbol]) -> sp.Expr:
    """delta/delta f of  int density dx  =  sum_alpha (-D)^alpha d density/d(D^alpha f)."""
    f_applied = f if not isinstance(f, sp.core.function.UndefinedFunction) \
        else f(*coords)
    res = sp.diff(density, f_applied)
    for atom in density.atoms(sp.Derivative):
        if atom.expr != f_applied:
            continue
        vars_ = [v for v, n in atom.variable_count for _ in range(n)]
        term = sp.diff(density, atom)
        for v in vars_:
            term = sp.diff(term, v)
        res += (-1) ** len(vars_) * term
    return sp.simplify(res)


def functional_derivative(density, fields, coords) -> List[sp.Expr]:
    return [euler_operator(density, f, coords) for f in fields]


def is_total_divergence(density, fields, coords) -> bool:
    return all(euler_operator(density, f, coords) == 0 for f in fields)
