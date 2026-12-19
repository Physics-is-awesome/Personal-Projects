"""Test 2: scalar diffusion  u_t = div(M grad u).

Independent hand derivation (R(v) = int u_t v - int div(M grad u) v):
  IBP:  int_K u_t v + int_K M grad u . grad v - int_dK (Phi_hat.n) v
  faces: R_F = ( {{M grad u}}.n + eta [[u]] ) [[v]] + eps [[u]] {{M grad v}}.n
  (SIPG eps=1, NIPG eps=-1, IIPG eps=0), n = n^-, [[w]] = w+ - w-.
  Dirichlet boundary (ghost u+ = g, grad u+ := grad u-, v+ := v-):
  R_b = -( M grad u-.n + eta (g - u-) ) v- + eps (g - u-) M grad v-.n
"""
import numpy as np
import pytest
import sympy as sp

from metridg import *  # noqa
from metridg.symbolic_core import components
from metridg.verification import discrete_structure_report
from conftest import rate, run_to


def make(dim, periodic=True):
    s = System("diff", dim=dim, periodic=periodic)
    u = s.field("u")
    M = s.coefficient("M", rank=2, symmetric=True, constant=True)
    eta = s.coefficient("eta", rank=0, constant=True)
    s.evolve(u, div(dot(M, grad(u))))
    return s, u, M, eta


def hand(dim, eps):
    X = sp.symbols("x y z")[:dim]
    F = lambda n: sp.Function(n)(*X)
    u, ut, v = F("u"), F("u_t"), F("v_u")
    up, um, vp, vm = F("u^+"), F("u^-"), F("v_u^+"), F("v_u^-")
    Msym = {(i, j): sp.Symbol(f"M_{'xyz'[min(i, j)]}{'xyz'[max(i, j)]}")
            for i in range(dim) for j in range(dim)}
    n = [sp.Symbol(f"n{c}") for c in "xyz"[:dim]]
    eta = sp.Symbol("eta")
    flux = lambda w: [sum(Msym[i, j] * sp.diff(w, X[j]) for j in range(dim))
                      for i in range(dim)]
    vol = ut * v + sum(f * sp.diff(v, X[i]) for i, f in enumerate(flux(u)))
    avgflux_u = sum(n[i] * (a + b) / 2 for i, (a, b) in
                    enumerate(zip(flux(up), flux(um))))
    avgflux_v = sum(n[i] * (a + b) / 2 for i, (a, b) in
                    enumerate(zip(flux(vp), flux(vm))))
    face = (avgflux_u + eta * (up - um)) * (vp - vm) + eps * (up - um) * avgflux_v
    return vol, face, Msym, n, eta, flux


@pytest.mark.parametrize("dim", [1, 2, 3])
@pytest.mark.parametrize("eps", [1, -1, 0])
def test_ip_forms_equal_hand_derivation(dim, eps):
    s, u, M, eta = make(dim)
    res = s.derive(flux={"parabolic": InteriorPenalty(eta, eps)})
    assert res.complete and not res.warnings
    vol, face, *_ = hand(dim, eps)
    f = res.forms["du/dt"]
    assert sp.simplify(sp.expand(components(f.integrand("K"), dim) - vol)) == 0
    assert sp.simplify(sp.expand(components(f.integrand("F"), dim) - face)) == 0


def test_flux_term_categories_are_reported_not_conflated():
    s, u, M, eta = make(2)
    res = s.derive(flux={"parabolic": InteriorPenalty(eta, 1)})
    nf = next(iter(res.fluxes.values()))
    cats = nf.categories()[res.records[0].sym.name]
    assert cats == ["required-by-IBP", "stability"]
    assert [e.category for e in nf.extras] == ["adjoint-consistency"]
    assert any("self-adjoint" in a for a in res.assumptions)
    # IIPG has no adjoint-consistency term at all
    res0 = s.derive(flux={"parabolic": InteriorPenalty(eta, 0)})
    assert next(iter(res0.fluxes.values())).extras == []


def test_dirichlet_boundary_terms_match_hand_derivation():
    for eps in (1, -1, 0):
        s, u, M, eta = make(2, periodic=False)
        g = s.coefficient("g", rank=0, constant=True)
        s.boundary(u, "dirichlet", g)
        res = s.derive(flux={"parabolic": InteriorPenalty(eta, eps)})
        got = components(res.forms["du/dt"].integrand("dOmega"), 2)
        X = sp.symbols("x y")
        F = lambda n: sp.Function(n)(*X)
        um, vm = F("u^-"), F("v_u^-")
        _, _, Msym, n, etas, flux = hand(2, eps)
        gs = sp.Symbol("g")
        Mgrad_u = sum(n[i] * f for i, f in enumerate(flux(um)))
        Mgrad_v = sum(n[i] * f for i, f in enumerate(flux(vm)))
        expect = -(Mgrad_u + etas * (gs - um)) * vm + eps * (gs - um) * Mgrad_v
        assert sp.simplify(sp.expand(got - expect)) == 0


def test_ip_fluxes_consistent_and_conservative():
    s, u, M, eta = make(2)
    res = s.derive(flux={"parabolic": InteriorPenalty(eta, 1)})
    assert all(all(p.values()) for p in res.flux_properties.values())


def test_wrong_family_for_flux_class_is_rejected():
    s, *_ = make(1)
    with pytest.raises(NeedsUserInput):
        s.derive(flux={"parabolic": Upwind()})


# ---------------- numerical oracle (1D periodic) ---------------------------
@pytest.fixture(scope="module")
def ip():
    out = {}
    for eps in (1, -1, 0):
        s, u, M, eta = make(1)
        out[eps] = s.derive(flux={"parabolic": InteriorPenalty(eta, eps)})
    return out


def semi(res, N, p, Mval=0.5, **kw):
    from metridg.numerics1d import Evaluator1D
    h = 1.0 / N
    P = {"M": Mval, "eta": 10 * (p + 1) ** 2 / h, "beta": 0.5}
    P.update(kw)
    return Evaluator1D(N, p, P).semidiscrete(res)


def test_sipg_matrix_is_symmetric_psd_conservative_and_kills_constants(ip):
    M, A, _ = semi(ip[1], 8, 2)
    rep = discrete_structure_report(M, A, 2)
    assert rep["symmetry"].claim.startswith("A is symmetric")
    assert "dissipative" in rep["energy"].claim
    assert "violated" not in rep["conservation"].status
    assert "violated" not in rep["constants_in_kernel"].status


def test_nipg_iipg_are_nonsymmetric_but_still_dissipative_and_conservative(ip):
    for eps in (-1, 0):
        M, A, _ = semi(ip[eps], 8, 2)
        rep = discrete_structure_report(M, A, 2)
        assert "NOT symmetric" in rep["symmetry"].claim
        assert "violated" not in rep["conservation"].status
        assert np.linalg.eigvalsh(0.5 * (A + A.T)).min() > -1e-9


def test_underpenalised_sipg_loses_dissipativity_and_is_reported():
    """eta=0 SIPG is NOT coercive: the verification layer must say so."""
    s, u, M, eta = make(1)
    res = s.derive(flux={"parabolic": InteriorPenalty(eta, 1)})
    Mm, A, _ = semi(res, 8, 2, eta=0.0)
    rep = discrete_structure_report(Mm, A, 2)
    assert "NONDISSIPATIVE" in rep["energy"].claim


@pytest.mark.parametrize("eps,p", [(1, 1), (1, 2), (-1, 2), (0, 2)])
def test_convergence_to_exact_decaying_mode(ip, eps, p):
    D = 0.5
    ex = lambda x, t: np.exp(-4 * np.pi**2 * D * t) * np.sin(2 * np.pi * x)
    f0 = lambda x: ex(x, 0.0)
    errs = [run_to(ip[eps], N, p, {"M": D, "eta": 10 * (p + 1) ** 2 * N}, f0, ex, 0.02)
            for N in (8, 16)]
    assert rate(*errs) > p + 0.7, errs


# ---------------- mixed LDG -----------------------------------------------
def make_mixed():
    s = System("ldg", dim=1, periodic=True)
    u = s.field("u")
    sg = s.field("sigma", rank=1, role="aux")
    M = s.coefficient("M", rank=2, symmetric=True, constant=True)
    s.evolve(u, div(sg))
    s.define(sg, dot(M, grad(u)))
    return s


def test_ldg_forms_match_hand_derivation_in_2d():
    s = make_mixed()
    s.dim = 2
    beta = Coeff("beta", rank=1, constant=True)
    res = s.derive(flux={"mixed": LDG(beta=beta)})
    assert res.complete and not res.warnings
    X = sp.symbols("x y")
    F = lambda n: sp.Function(n)(*X)
    up, um = F("u^+"), F("u^-")
    vp, vm = F("v_u^+"), F("v_u^-")
    sp_ = [F("sigma^+_x"), F("sigma^+_y")]
    sm_ = [F("sigma^-_x"), F("sigma^-_y")]
    n = sp.symbols("nx ny")
    b = sp.symbols("beta_x beta_y")
    bn = b[0] * n[0] + b[1] * n[1]
    # u-equation:  R = int u_t v + int sigma.grad v ... face:
    #  R_F = ( {{sigma}}.n - (beta.n)[[sigma]].n ) [[v]]
    avg_s = sum(n[i] * (sp_[i] + sm_[i]) / 2 for i in range(2))
    jmp_s = sum(n[i] * (sp_[i] - sm_[i]) for i in range(2))
    expect_u = (avg_s - bn * jmp_s) * (vp - vm)
    got_u = components(res.forms["du/dt"].integrand("F"), 2)
    assert sp.simplify(sp.expand(got_u - expect_u)) == 0
    # sigma-equation: face term = u_hat * [[M tau]].n   with u_hat = {{u}} + (beta.n)[[u]]
    Mx = {(0, 0): sp.Symbol("M_xx"), (0, 1): sp.Symbol("M_xy"),
          (1, 0): sp.Symbol("M_xy"), (1, 1): sp.Symbol("M_yy")}
    tp = [F("v_sigma^+_x"), F("v_sigma^+_y")]
    tm = [F("v_sigma^-_x"), F("v_sigma^-_y")]
    Mt = lambda t: [sum(Mx[i, j] * t[j] for j in range(2)) for i in range(2)]
    jMt = sum(n[i] * (a - c) for i, (a, c) in enumerate(zip(Mt(tp), Mt(tm))))
    uhat = (up + um) / 2 + bn * (up - um)
    got_s = components(res.forms["sigma=def"].integrand("F"), 2)
    assert sp.simplify(sp.expand(got_s - uhat * jMt)) == 0
    assert all(all(p.values()) for p in res.flux_properties.values())


def test_ldg_mismatched_unpaired_flux_choice_is_rejected():
    s = make_mixed()
    with pytest.raises(NeedsUserInput):
        s.derive(flux={"mixed": Central()})


@pytest.fixture(scope="module")
def ldg_res():
    return make_mixed().derive(flux={"mixed": LDG(beta=Coeff("beta", 1, constant=True))})


def test_ldg_eliminated_operator_is_dissipative_conservative(ldg_res):
    M, A, lay = semi(ldg_res, 8, 2)
    assert lay["aux"] == ["sigma"]
    rep = discrete_structure_report(M, A, 2)
    assert "dissipative" in rep["energy"].claim
    assert "violated" not in rep["conservation"].status
    assert "violated" not in rep["constants_in_kernel"].status


@pytest.mark.parametrize("p", [1, 2])
def test_ldg_convergence(ldg_res, p):
    D = 0.5
    ex = lambda x, t: np.exp(-4 * np.pi**2 * D * t) * np.sin(2 * np.pi * x)
    errs = [run_to(ldg_res, N, p, {"M": D, "beta": 0.5}, lambda x: ex(x, 0), ex, 0.02)
            for N in (8, 16)]
    assert rate(*errs) > p + 0.7, errs


def test_central_br1_has_ldg_family_with_no_beta_and_is_flagged_consistent():
    s = make_mixed()
    res = s.derive(flux={"mixed": LDG()})       # BR1
    assert all(all(p.values()) for p in res.flux_properties.values())
