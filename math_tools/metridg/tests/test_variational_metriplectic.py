"""Variational calculus and bracket-structure checks (Phase IV seed).

Tests 3 and 4 of the hierarchy, at the continuous level, with independently
known answers.
"""
import sympy as sp

from metridg.metriplectic import (Bracket, FAILED, IDENTITY, MetriplecticSystem)
from metridg.variational import euler_operator, is_total_divergence

x = sp.Symbol("x")
Lam = sp.Symbol("Lambda", positive=True)


def test_euler_operator_basic_identities():
    u = sp.Function("u")(x)
    # delta/delta u of  (1/2) u^2  = u ;  of  (1/2) u_x^2 = -u_xx
    assert euler_operator(u**2 / 2, u, [x]) == u
    assert sp.simplify(euler_operator(sp.diff(u, x) ** 2 / 2, u, [x])
                       + sp.diff(u, x, 2)) == 0
    # a total derivative has vanishing Euler operator
    assert is_total_divergence(sp.diff(u**3, x), [u], [x])
    assert not is_total_divergence(u**3, [u], [x])


def test_canonical_poisson_bracket_is_antisymmetric_test3():
    # {F,G} = int F_q G_p - F_p G_q
    ident = lambda g: g
    zero = lambda g: sp.Integer(0)
    B = Bracket([[zero, ident], [lambda g: -g, zero]], [x], "canonical")
    assert B.check("antisymmetric").status == IDENTITY
    assert B.check("symmetric").status == FAILED


def test_field_theory_bracket_d_dx_is_antisymmetric_but_not_symmetric():
    B = Bracket([[lambda g: sp.diff(g, x)]], [x], "KdV-type J = d/dx")
    assert B.check("antisymmetric").status == IDENTITY
    assert B.check("symmetric").status == FAILED


def test_diffusion_operator_is_symmetric_and_variable_coefficient_too():
    Mx = sp.Function("M")(x)
    B = Bracket([[lambda g: -sp.diff(Mx * sp.diff(g, x), x)]], [x], "L=-d(M d)")
    assert B.check("symmetric").status == IDENTITY
    assert B.check("antisymmetric").status == FAILED


def test_nonconservative_wrong_bracket_is_rejected():
    # J = x d/dx is NOT antisymmetric: f x g' + g x f' = x (fg)'  (not a divergence)
    B = Bracket([[lambda g: x * sp.diff(g, x)]], [x], "x d/dx")
    assert B.check("antisymmetric").status == FAILED


def test_metriplectic_heat_conduction_test4():
    """e_t = d_x( Lambda d_x s'(e) )*(-1) with H = int e, S = int s(e).

    For S = -1/2 int e^2 this is linear diffusion e_t = d_x(Lambda e_x).
    Brackets: {F,G} = 0, [F,G] = int Lambda F_x G_x  ->  L = -d_x(Lambda d_x .)
    """
    e = sp.Function("e", real=True)(x)
    H = e
    S = -e**2 / 2
    zero = Bracket([[lambda g: sp.Integer(0)]], [x], "J=0")
    L = Bracket([[lambda g: -sp.diff(Lam * sp.diff(g, x), x)]], [x], "L")
    sys_ = MetriplecticSystem([e], [x], H, S, zero, L)
    verdicts = {v.claim: v.status for v in sys_.check()}
    assert all(s == IDENTITY for s in verdicts.values()), verdicts
    # evolution equals the analytical heat equation
    (rhs,) = sys_.evolution()
    assert sp.simplify(rhs - Lam * sp.diff(e, x, 2)) == 0
    # thermodynamic consistency: dS/dt = [S,S] = int Lambda (S_e)_x^2 >= 0
    S_e = sp.simplify(euler_operator(S, e, [x]))
    dens = sp.expand(S_e * L.J[0][0](S_e))
    candidate = Lam * sp.diff(S_e, x) ** 2
    assert is_total_divergence(sp.expand(dens - candidate), [e], [x])
    # Lambda > 0 and the square of a real quantity: manifestly nonnegative
    ex = sp.Symbol('e_x', real=True)
    assert candidate.subs(sp.Derivative(e, x), ex).is_nonnegative
    # dH/dt = [H,S] = int (delta H) L(delta S) = 0 by degeneracy of H
    assert sp.simplify(L.J[0][0](sp.Integer(1))) == 0


def test_non_degenerate_dissipative_bracket_fails_the_degeneracy_check():
    e = sp.Function("e")(x)
    # L = identity (not annihilating delta H = 1): [H,F] != 0, energy not conserved
    zero = Bracket([[lambda g: sp.Integer(0)]], [x], "J=0")
    L = Bracket([[lambda g: g]], [x], "L=id")
    sys_ = MetriplecticSystem([e], [x], e, -e**2 / 2, zero, L)
    claims = {v.claim: v.status for v in sys_.check()}
    assert claims["degeneracy [H,F]=0 (L dH/du = 0)"] == FAILED
