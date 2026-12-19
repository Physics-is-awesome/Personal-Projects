"""Test 1: scalar advection  u_t + div(a u) = 0.

The expected weak forms below are derived BY HAND directly in SymPy (plain
sympy Functions/Symbols, no metridg expression nodes) and compared with the
component expansion of what the generator produced.

Hand derivation (residual form R(v) = int u_t v + int div(a u) v):
  elementwise IBP:   int_K u_t v - int_K u a.grad v + int_dK (Fhat.n) v
  face sum:          sum_K int_dK (Fhat.n) v = - int_F Fhat_n [[v]]    (n = n^-)
  Fhat_n(upwind)   = (a.n){{u}} - 1/2 |a.n| [[u]]       ([[u]] = u+ - u-)
"""
import numpy as np
import pytest
import sympy as sp

from metridg import *  # noqa
from metridg.dg_transform import System
from metridg.fluxes import FluxContext
from metridg.symbolic_core import Trace, components
from metridg.verification import discrete_structure_report, interface_energy_production
from conftest import rate, run_to

AX = "xyz"


def hand_forms(dim, penalty):
    """penalty(lam, up, um) -> coefficient C in  Fhat_n = lam{{u}} - C/2 [[u]]"""
    X = sp.symbols("x y z")[:dim]
    u = sp.Function("u")(*X)
    ut = sp.Function("u_t")(*X)
    v = sp.Function("v_u")(*X)
    up, um = sp.Function("u^+")(*X), sp.Function("u^-")(*X)
    vp, vm = sp.Function("v_u^+")(*X), sp.Function("v_u^-")(*X)
    a = [sp.Symbol(f"a_{c}") for c in AX[:dim]]
    n = [sp.Symbol(f"n{c}") for c in AX[:dim]]
    lam = sum(ai * ni for ai, ni in zip(a, n))
    vol = ut * v - u * sum(a[i] * sp.diff(v, X[i]) for i in range(dim))
    C = penalty(lam)
    Fhat = lam * (up + um) / 2 - C * (up - um) / 2
    face = -Fhat * (vp - vm)
    return vol, face


def make(dim, periodic=True):
    s = System("adv", dim=dim, periodic=periodic)
    u = s.field("u")
    a = s.coefficient("a", rank=1, constant=True)
    s.evolve(u, -div(a * u))
    return s, u, a


FLUXES = {
    "central": (Central(), lambda lam: 0),
    "upwind": (Upwind(), lambda lam: sp.Abs(lam)),
    "llf": (LocalLaxFriedrichs(), lambda lam: sp.Abs(lam)),
    "rusanov": (Rusanov(sp.Symbol("c_max")), lambda lam: sp.Symbol("c_max")),
}


@pytest.mark.parametrize("dim", [1, 2, 3])
@pytest.mark.parametrize("name", list(FLUXES))
def test_generated_form_equals_hand_derivation(dim, name):
    flux, pen = FLUXES[name]
    s, *_ = make(dim)
    res = s.derive(flux={"hyperbolic": flux})
    assert res.complete and not res.warnings
    form = res.forms["du/dt"]
    vol, face = hand_forms(dim, pen)
    gen_vol = components(form.integrand("K"), dim)
    gen_face = components(form.integrand("F"), dim)
    assert sp.simplify(sp.expand(gen_vol - vol)) == 0
    assert sp.simplify(sp.expand(gen_face - face)) == 0
    assert form.by_domain("dOmega") == []        # periodic: no boundary faces


def test_alternating_flux_matches_hand_derivation_and_reduces_to_upwind():
    s, u, a = make(2)
    beta = Coeff("beta", rank=1, constant=True)
    res = s.derive(flux={"hyperbolic": Alternating(beta)})
    X = sp.symbols("x y")
    up, um = sp.Function("u^+")(*X), sp.Function("u^-")(*X)
    vp, vm = sp.Function("v_u^+")(*X), sp.Function("v_u^-")(*X)
    a_ = sp.symbols("a_x a_y")
    b_ = sp.symbols("beta_x beta_y")
    n_ = sp.symbols("nx ny")
    lam = a_[0] * n_[0] + a_[1] * n_[1]
    bn = b_[0] * n_[0] + b_[1] * n_[1]
    uhat = (up + um) / 2 + bn * (up - um)
    expect = -lam * uhat * (vp - vm)
    got = components(res.forms["du/dt"].integrand("F"), 2)
    assert sp.expand(got - expect) == 0
    # beta.n = -1/2 selects u^-  (upwind for a.n > 0)
    f = sp.expand(got.subs({b_[0]: -sp.Rational(1, 2) * n_[0] / (n_[0]**2 + n_[1]**2),
                            b_[1]: -sp.Rational(1, 2) * n_[1] / (n_[0]**2 + n_[1]**2)}))
    assert sp.simplify(f + lam * um * (vp - vm)) == 0


def test_no_flux_selected_gives_open_decision_not_a_guess():
    s, *_ = make(2)
    res = s.derive()
    assert not res.complete
    d = res.open_decisions[0]
    assert "required by integration by parts" in d.question
    assert any("Upwind" in o for o, _ in d.options)
    # placeholder survives in the face integrand
    from metridg.symbolic_core import FluxSym, walk
    assert any(isinstance(n, FluxSym) for n in walk(res.forms["du/dt"].integrand("F")))


def test_nonlinear_flux_upwind_requests_user_input_but_central_works():
    s = System("burgers-like", dim=1, periodic=True)
    u = s.field("u")
    a = s.coefficient("a", rank=1, constant=True)
    s.evolve(u, -div(a * u * u))
    with pytest.raises(NeedsUserInput):
        s.derive(flux={"hyperbolic": Upwind()})
    res = s.derive(flux={"hyperbolic": Central()})
    assert res.flux_properties[res.records[0].sym.name]["consistent"]


def test_flux_property_analysis_detects_nonconservative_user_flux():
    s, u, a = make(1)
    bad = UserFlux(lambda ctx: dot(a, Normal("F")) * Trace(u, "-"), "bad-onesided")
    res = s.derive(flux={"hyperbolic": bad})
    props = res.flux_properties[res.records[0].sym.name]
    assert props["consistent"]
    assert not props["conservative"]
    assert any("NOT single-valued" in w for w in res.warnings)


def test_inconsistent_user_flux_is_flagged():
    s, u, a = make(1)
    bad = UserFlux(lambda ctx: 2 * dot(avg(a * u), Normal("F")), "twice-central")
    res = s.derive(flux={"hyperbolic": bad})
    assert not res.flux_properties[res.records[0].sym.name]["consistent"]


def test_all_certificates_verify_in_1_2_3_dims():
    s, *_ = make(2)
    res = s.derive(flux={"hyperbolic": Upwind()})
    cert = res.verify_certificates(dims=(1, 2, 3))
    assert cert and all(cert.values())


# ---- boundary faces -------------------------------------------------------
def test_dirichlet_and_outflow_boundary_faces_match_hand_derivation():
    for kind in ("dirichlet", "outflow"):
        s, u, a = make(2, periodic=False)
        g = s.coefficient("g", rank=0, constant=True)
        s.boundary(u, kind, g if kind == "dirichlet" else None)
        res = s.derive(flux={"hyperbolic": Upwind()})
        bt = res.forms["du/dt"].integrand("dOmega")
        X = sp.symbols("x y")
        um = sp.Function("u^-")(*X)
        vm = sp.Function("v_u^-")(*X)
        a_ = sp.symbols("a_x a_y")
        n_ = sp.symbols("nx ny")
        lam = a_[0] * n_[0] + a_[1] * n_[1]
        ug = sp.Symbol("g") if kind == "dirichlet" else um
        Fb = lam * (ug + um) / 2 - sp.Abs(lam) * (ug - um) / 2
        expect = Fb * vm        # R_bnd = + Fhat_b v^-   (rhs coefficient is -1)
        assert sp.simplify(sp.expand(components(bt, 2) - expect)) == 0


# ---- strong vs weak form --------------------------------------------------
def test_strong_form_certificates_and_face_term():
    s, u, a = make(2)
    res = s.derive(flux={"hyperbolic": Upwind()}, ibp="strong")
    assert all(res.verify_certificates((1, 2, 3)).values())
    # hand derivation of the strong-form face integrand:
    #   R_F = c-signed [ -(Fhat_n - {{Phi}}.n)[[v]] + [[Phi]].n {{v}} ] with c = -1
    X = sp.symbols("x y")
    up, um = sp.Function("u^+")(*X), sp.Function("u^-")(*X)
    vp, vm = sp.Function("v_u^+")(*X), sp.Function("v_u^-")(*X)
    a_ = sp.symbols("a_x a_y")
    n_ = sp.symbols("nx ny")
    lam = a_[0] * n_[0] + a_[1] * n_[1]
    Fhat = lam * (up + um) / 2 - sp.Abs(lam) * (up - um) / 2
    S = -(Fhat - lam * (up + um) / 2) * (vp - vm) + lam * (up - um) * (vp + vm) / 2
    expect = +S              # R = -c(...) with c = -1
    got = components(res.forms["du/dt"].integrand("F"), 2)
    assert sp.simplify(sp.expand(got - expect)) == 0


# ---- numerical oracle -------------------------------------------------------
@pytest.fixture(scope="module")
def ops():
    out = {}
    for name in ("central", "upwind"):
        s, *_ = make(1)
        out[name] = s.derive(flux={"hyperbolic": FLUXES[name][0]})
    s, *_ = make(1)
    out["strong-upwind"] = s.derive(flux={"hyperbolic": Upwind()}, ibp="strong")
    s, *_ = make(1)
    out["llf"] = s.derive(flux={"hyperbolic": LocalLaxFriedrichs()})
    s, *_ = make(1)
    out["rusanov"] = s.derive(flux={"hyperbolic": Rusanov()})
    s, *_ = make(1)
    out["alt-"] = s.derive(flux={"hyperbolic": Alternating(Coeff("beta", 1, constant=True))})
    return out


def semi(res, N=8, p=2, **params):
    from metridg.numerics1d import Evaluator1D
    P = {"a": 1.0}
    P.update(params)
    ev = Evaluator1D(N, p, P)
    return ev.semidiscrete(res)


def test_central_flux_is_energy_conserving_discretely(ops):
    M, A, _ = semi(ops["central"])
    rep = discrete_structure_report(M, A, 2)
    assert rep["conservation"].status.startswith("numerical")
    assert "conservative" in rep["energy"].claim
    assert np.linalg.norm(A + A.T) < 1e-12


def test_upwind_flux_is_energy_dissipative_and_conservative(ops):
    M, A, _ = semi(ops["upwind"])
    rep = discrete_structure_report(M, A, 2)
    assert "dissipative" in rep["energy"].claim
    assert "violated" not in rep["conservation"].status
    # exact interface formula: u^T sym(A) u = 1/2 sum_F |a.n| [[u]]^2
    from metridg.numerics1d import Evaluator1D
    ev = Evaluator1D(8, 2, {"a": 1.0})
    rng = np.random.default_rng(0)
    c = rng.standard_normal(ev.ndof)
    nb = 3
    P = np.polynomial.legendre.legval
    val = lambda e, xi: sum(c[e * nb + j] * P(xi, np.eye(nb)[j]) for j in range(nb))
    jumps2 = sum((val((f + 1) % 8, -1.0) - val(f, 1.0)) ** 2 for f in range(8))
    assert c @ A @ c == pytest.approx(0.5 * jumps2, rel=1e-10)


def test_llf_rusanov_alternating_equal_upwind_when_they_should(ops):
    _, Au, _ = semi(ops["upwind"])
    _, Al, _ = semi(ops["llf"])
    _, Ar, _ = semi(ops["rusanov"], c_max=1.0)
    _, Aa, _ = semi(ops["alt-"], beta=-0.5)
    _, Ad, _ = semi(ops["alt-"], beta=+0.5)   # downwind
    assert np.allclose(Au, Al)
    assert np.allclose(Au, Ar)
    assert np.allclose(Au, Aa)
    # downwind is anti-dissipative: energy grows, and the generator says so
    assert np.linalg.eigvalsh(0.5 * (Ad + Ad.T)).min() < -1.0


def test_strong_and_weak_forms_give_identical_discrete_operator(ops):
    _, Aw, _ = semi(ops["upwind"])
    _, As, _ = semi(ops["strong-upwind"])
    assert np.allclose(Aw, As, atol=1e-12)


def test_symbolic_energy_verdicts():
    s, *_ = make(2)
    for flux, expect in [(Central(), "conserved"), (Upwind(), "dissipative")]:
        res = s.derive(flux={"hyperbolic": flux})
        _, kappa, v = interface_energy_production(res, res.records[0].sym.name)
        assert v.status.startswith("proven")
        assert expect in v.claim or expect[:6] in v.claim
    # downwind-type alternating flux: sign not definite -> NOT claimed stable
    res = s.derive(flux={"hyperbolic": Alternating(Coeff("beta", 1, constant=True))})
    _, kappa, v = interface_energy_production(res, res.records[0].sym.name)
    assert v.status == "violated"
    assert "NO definite sign" in v.claim


def test_convergence_against_exact_solution(ops):
    f0 = lambda x: np.sin(2 * np.pi * x)
    T = 0.3
    ex = lambda x, t: np.sin(2 * np.pi * (x - t))
    for p in (1, 2):
        errs = [run_to(ops["upwind"], N, p, {"a": 1.0}, f0, ex, T) for N in (8, 16, 32)]
        r = [rate(errs[i], errs[i + 1]) for i in range(2)]
        assert r[-1] > p + 0.6, (p, errs, r)


def test_mass_conservation_to_machine_precision_over_time(ops):
    from metridg.numerics1d import Evaluator1D, rk4
    ev = Evaluator1D(16, 2, {"a": 1.0})
    M, A, _ = ev.semidiscrete(ops["upwind"])
    op = -np.linalg.solve(M, A)
    u0 = ev.project(lambda x: np.exp(-50 * (x - 0.5) ** 2))
    u1 = rk4(lambda u: op @ u, u0, 0.002, 200)
    # int u = h * sum of mode-0 coefficients
    assert np.sum(u1[::3]) == pytest.approx(np.sum(u0[::3]), abs=1e-13)
