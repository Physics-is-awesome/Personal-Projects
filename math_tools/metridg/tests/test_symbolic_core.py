"""SymbolicCore: typing, component expansion, face operators."""
import pytest
import sympy as sp

from metridg import *  # noqa
from metridg.symbolic_core import (Normal, Trace, expand_face_ops, trace_expr,
                                   has_unbroken_derivative_of_dg, mark_broken)


def test_rank_errors_are_raised_at_construction():
    u = Field("u")
    a = Coeff("a", rank=1)
    with pytest.raises(RankError):
        a * a                    # tensor*tensor needs dot/inner
    with pytest.raises(RankError):
        a + u                    # adding rank 1 and rank 0
    with pytest.raises(RankError):
        div(u)                   # divergence of a scalar
    with pytest.raises(RankError):
        inner(a, u)


def test_ranks_propagate():
    u = Field("u")
    M = Coeff("M", rank=2, symmetric=True)
    assert grad(u).rank == 1
    assert dot(M, grad(u)).rank == 1
    assert div(dot(M, grad(u))).rank == 0
    assert grad(grad(u)).rank == 2


@pytest.mark.parametrize("dim", [1, 2, 3])
def test_components_div_of_product_rule(dim):
    u = Field("u")
    a = Coeff("a", rank=1)
    lhs = components(div(a * u), dim)
    X = sp.symbols("x y z")[:dim]
    uf = sp.Function("u")(*X)
    af = [sp.Function(f"a_{c}")(*X) for c in "xyz"[:dim]]
    rhs = sum(sp.diff(af[i] * uf, X[i]) for i in range(dim))
    assert sp.expand(lhs - rhs) == 0


@pytest.mark.parametrize("dim", [1, 2, 3])
def test_symmetric_tensor_components_are_symmetric(dim):
    M = Coeff("M", rank=2, symmetric=True)
    T = components(M, dim)
    for i in range(dim):
        for j in range(dim):
            assert T[i, j] == T[j, i]


def test_jump_average_identity_scalar_product():
    # [[ab]] = [[a]]{{b}} + {{a}}[[b]]  (scalars)
    a, b = Field("a"), Field("b")
    lhs = components(jump(a * b), 2)
    rhs = components(jump(a) * avg(b) + avg(a) * jump(b), 2)
    assert sp.expand(lhs - rhs) == 0


def test_traces_of_continuous_data_are_unchanged():
    c = Coeff("c", continuous=True)
    d = Coeff("d", continuous=False)
    u = Field("u")
    assert trace_expr(c, "+") == c
    assert trace_expr(d, "+") == Trace(d, "+")
    # average of a continuous coefficient times u factorises
    e = components(avg(c * u), 1)
    f = components(c * avg(u), 1)
    assert sp.expand(e - f) == 0
    # ...but not for a discontinuous one
    e = components(avg(d * u), 1)
    f = components(d * avg(u), 1)
    assert sp.expand(e - f) != 0


def test_continuous_operator_on_dg_field_is_flagged_and_broken_fixes_it():
    u = Field("u", space="DG")
    w = Field("w", space="CG")
    assert has_unbroken_derivative_of_dg(grad(u))
    assert not has_unbroken_derivative_of_dg(grad(w))
    assert not has_unbroken_derivative_of_dg(mark_broken(grad(u)))


def test_element_normal_cannot_be_traced():
    with pytest.raises(ValueError):
        trace_expr(Normal("K"), "+")
