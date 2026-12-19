"""DG discretisation checks for metriplectic Vlasov-Maxwell-Landau structure.

These tests address the gap between pointwise VML algebra (test_vlasov_maxwell_landau.py)
and an actual DG weak form: phase-space split (x/v), domain-tagged IBP, Maxwell curl/cross
operators, and a discrete (quadrature) Landau metric bracket.
"""
import pytest
import sympy as sp

from metridg import (
    System, Central, Upwind, Rusanov,
    Coord, Field, Coeff, Const,
    grad, div, curl, cross, dot, inner, pair, components, pretty,
)
from metridg.symbolic_core import Normal, FluxSym, Abs, add, mul, jump, avg
from metridg.kinetic import (landau_tensor, landau_X, landau_metric_kernel,
                             DiscreteLandauBracket, vec)
from metridg.metriplectic import MetricBracket, IDENTITY, FAILED


def test_vlasov_1d1v_phase_space_split_weak_form():
    # 1D1V Vlasov: d_t f + d_x (v f) + d_v (a(x,v) f) = 0
    s = System("vlasov-1d1v", dim=1, periodic=True)
    f = s.field("f")
    v = Coord("v", rank=1, domain="v")
    a = Coeff("a", rank=1)  # force/m acceleration, may depend on fields

    # Use domain-tagged divergences for x and v phase-space directions.
    from metridg.symbolic_core import Div, mul as smul
    flux_x = smul(f, v)        # v * f (scalar*vector -> Mul)
    flux_v = smul(f, a)
    s.evolve(f, add(mul(Const(-1), Div(flux_x, domain="x")),
                    mul(Const(-1), Div(flux_v, domain="v"))))

    res = s.derive(flux={
        ("df/dt", "hyperbolic"): Central(),  # will apply to both; central is fine symbolically
    })

    # Should produce volume terms plus separate x- and v-face terms.
    wf = res.forms["df/dt"]
    domains = {t.domain for t in wf.terms}
    assert "K" in domains
    assert "F[x]" in domains
    assert "F[v]" in domains

    # No unresolved placeholders remain when central is selected.
    assert res.complete

    # Volume integrand should contain broken x and v gradients/divergences (no unbroken DG derivatives).
    vol = wf.by_domain("K")
    assert len(vol) >= 1
    from metridg.symbolic_core import has_unbroken_derivative_of_dg
    for t in vol:
        assert not has_unbroken_derivative_of_dg(t.integrand)

    # Face terms should be tagged by domain.
    fx = wf.by_domain("F[x]")
    fv = wf.by_domain("F[v]")
    assert len(fx) == 1
    assert len(fv) == 1
    assert "[x]" in fx[0].tag
    assert "[v]" in fv[0].tag


def test_vlasov_force_flux_depends_on_em_fields():
    # d_t f + div_x(v f) + div_v((q/m)(E + v x B) f) = 0  (3D)
    s = System("vlasov-maxwell", dim=3, periodic=True)
    f = s.field("f")
    v = Coord("v", rank=1, domain="v")
    E = s.field("E", rank=1)
    B = s.field("B", rank=1)
    q_over_m = Coeff("qom", constant=True)

    from metridg.symbolic_core import Div, mul as smul
    lorentz = add(E, cross(v, B))
    force = smul(q_over_m, lorentz)
    flux_x = smul(f, v)
    flux_v = smul(f, force)
    s.evolve(f, add(mul(Const(-1), Div(flux_x, domain="x")),
                    mul(Const(-1), Div(flux_v, domain="v"))))

    res = s.derive()  # no flux selected: should report open decisions per domain flux
    # Two numerical flux placeholders (x and v) must be requested, not guessed.
    assert not res.complete
    subjects = [d.subject for d in res.open_decisions]
    assert len(subjects) == 2
    # They should be distinct.
    assert len(set(subjects)) == 2


def test_maxwell_curl_terms_symbolic_and_ibp_ready():
    # Curl operator is representable and component-correct.
    from metridg.symbolic_core import Field as Fld
    x, y, z = sp.symbols('x y z', real=True)
    E = Fld("E", rank=1)
    B = Fld("B", rank=1)
    # d_t E - curl(B) = 0, d_t B + curl(E) = 0 (source-free, normalized)
    Ec = components(curl(E), 3)
    Bc = components(curl(B), 3)
    # curl(E)_x = d_y E_z - d_z E_y
    from metridg.symbolic_core import coords
    # Just structural sanity: components expand without error and are nonzero.
    assert Ec.shape == (3,)
    assert Bc.shape == (3,)
    assert sp.simplify(Ec[0] - (sp.diff(components(E,3)[2], sp.Symbol('y')) - sp.diff(components(E,3)[1], sp.Symbol('z')))) == 0


def test_landau_tensor_regularized_limit_and_singularity():
    g = vec("g", 3)
    U0 = landau_tensor(g, eps=0)
    Ue = landau_tensor(g, eps=sp.Symbol("eps", positive=True))
    # Regularised kernel equals physical kernel at eps=0.
    assert sp.simplify(Ue.subs(sp.Symbol("eps", positive=True), 0) - U0) == sp.zeros(3, 3)
    # Regularised kernel remains symmetric and annihilates g.
    assert sp.simplify(Ue - Ue.T) == sp.zeros(3, 3)
    assert sp.simplify(Ue * g) == sp.zeros(3, 1)


def test_discrete_landau_bracket_symmetry_degeneracy_and_h_theorem():
    # Small 1D velocity quadrature (enough for structural checks).
    vnodes = [sp.Matrix([v, 0, 0]) for v in [-2, -1, 0, 1, 2]]
    weights = [sp.Rational(1, 5)] * 5
    kappa = sp.Rational(1, 1)
    # M(f)=f with a positive Maxwellian-like discrete distribution.
    fvals = {str(v[0]): sp.Rational(1, 1) / (1 + (v[0])**2) for v in vnodes}
    def M_fn(v):
        return fvals[str(v[0])]
    # Two arbitrary test functionals represented by their velocity gradients.
    def XA(v, vp):
        return v - vp  # energy-like gradient difference gives v-v'
    def XB(v, vp):
        # momentum-like in x component: constant gradient difference is zero
        return sp.Matrix([1, 0, 0]) - sp.Matrix([1, 0, 0])
    def XC(v, vp):
        # a non-invariant gradient
        return sp.Matrix([v[0]**2, 0, 0]) - sp.Matrix([vp[0]**2, 0, 0])

    B = DiscreteLandauBracket(vnodes, weights, kappa=kappa, eps=sp.Rational(1, 10))
    # Symmetry
    ab = B.apply(XA, XC, M_fn)
    ba = B.apply(XC, XA, M_fn)
    assert sp.simplify(ab - ba) == 0

    # Degeneracy: momentum invariant has X=0 => bracket vanishes.
    ok, val = B.check_degeneracy(XB, XC, M_fn)
    assert ok
    assert sp.simplify(val) == 0

    # Energy degeneracy: X_H = v-v' lies in ker U, so (H, C)_h = 0.
    ok2, val2 = B.check_degeneracy(XA, XC, M_fn)
    assert ok2
    assert sp.simplify(val2) == 0

    # H-theorem sign: (S,S)_h <= 0 for the dissipative bracket (negative semidefinite).
    # Use a nonzero X_S.
    ss = B.apply(XC, XC, M_fn)
    # Numerical check: should be <= 0.
    assert float(ss.evalf()) <= 1e-12


def test_metric_bracket_class_reports_degeneracy():
    g = vec("g", 3)
    U = landau_tensor(g)
    XA = g  # in ker(U)
    XB = vec("b", 3)
    K = sp.Symbol("k", positive=True) * U
    mb = MetricBracket("Landau")
    v = mb.check_degeneracy(XA, K, XB, kappa=1)
    assert v.status == IDENTITY


# --------------------------------------------------------------------------
# Additional coverage: curl IBP, discrete Landau matrix/entropy, phase-space BCs
# --------------------------------------------------------------------------
def test_maxwell_curl_dg_faraday_ampere():
    from metridg import CurlCentral, CurlAlternating
    import sympy as sp

    s = System("maxwell", dim=3, periodic=True)
    E = s.field("E", rank=1)
    B = s.field("B", rank=1)
    # d_t B = -curl E ; d_t E = curl B   (source-free, c=1 units)
    from metridg.symbolic_core import Const, mul
    s.evolve(B, mul(Const(-1), curl(E)))
    s.evolve(E, curl(B))

    for flux in (CurlCentral(), CurlAlternating()):
        res = s.derive(flux={"curl": flux})
        assert res.complete
        for eq in ("dB/dt", "dE/dt"):
            doms = {t.domain for t in res.forms[eq].terms}
            assert "K" in doms and "F" in doms
        # every symbolic certificate (curl product rule in 3D, face sum) verifies
        assert all(res.verify_certificates().values())
        # vector traces are consistent and single-valued (conservative)
        assert res.flux_properties
        for props in res.flux_properties.values():
            assert props["consistent"] and props["conservative"]

    # No flux chosen -> open decision, never guessed.
    res_open = s.derive()
    assert not res_open.complete
    assert len(res_open.open_decisions) == 2


def test_discrete_landau_matrix_properties():
    from metridg.kinetic import DiscreteLandauBracket

    vnodes = [sp.Matrix([v, 0, 0])
              for v in (sp.Rational(-3, 2), sp.Rational(-1, 2),
                        sp.Rational(1, 2), sp.Rational(3, 2))]
    weights = [sp.Rational(1, 4)] * 4

    def M_fn(v):
        return sp.Integer(1)

    B = DiscreteLandauBracket(vnodes, weights, kappa=sp.Integer(1),
                              eps=sp.Rational(1, 10))
    L = B.matrix(M_fn)
    assert sp.simplify(L - L.T) == sp.zeros(*L.shape)

    rep = B.check_matrix(M_fn)
    assert rep["symmetric"]
    assert rep["psd"], rep
    assert rep["degeneracy_mass"]
    assert rep["degeneracy_momentum"]
    assert rep["degeneracy_energy"]

    # apply() and the matrix quadratic form agree: (A,A) = -1/2 G^T L G
    def Gfun(v):
        return sp.Matrix([v[0] ** 2, 0, 0])

    def Xfun(v, vp):
        return Gfun(v) - Gfun(vp)

    val_apply = B.apply(Xfun, Xfun, M_fn)
    Gstack = sp.Matrix([c for v in vnodes for c in Gfun(v)])
    val_matrix = sp.simplify(-sp.Rational(1, 2) * (Gstack.T * L * Gstack)[0, 0])
    assert sp.simplify(val_apply - val_matrix) == 0
    # H-theorem sign for the dissipative bracket
    assert float(val_apply.evalf()) <= 1e-9


def test_nonpolynomial_entropy_discrete_gradient():
    from metridg.kinetic import (entropy_density, entropy_derivative,
                                 entropy_second_derivative,
                                 discrete_entropy_gradient,
                                 discrete_gradient_scalar)

    f = sp.Symbol("f", positive=True)
    # Morrison condition M(f) s''(f) = -1 for Boltzmann (M=f) and Fermi-Dirac
    assert sp.simplify(f * entropy_second_derivative(f, "boltzmann") + 1) == 0
    assert sp.simplify(f * (1 - f) * entropy_second_derivative(f, "fermi-dirac") + 1) == 0

    # discrete gradient is the exact difference quotient and has the right limit
    fa, fb = sp.Rational(1, 3), sp.Rational(2, 3)
    s_fn = lambda y: -y * sp.log(y)
    dg = discrete_gradient_scalar(s_fn, fa, fb)
    expected = (-fb * sp.log(fb) + fa * sp.log(fa)) / (fb - fa)
    assert sp.simplify(dg - expected) == 0
    limit = discrete_gradient_scalar(s_fn, fa, fa)
    assert sp.simplify(limit - entropy_derivative(f, "boltzmann").subs(f, fa)) == 0

    # chain rule for non-polynomial entropy: grad_v s'(f) = s''(f) grad_v f
    gx = sp.Symbol("gx")
    grad_f = sp.Matrix([gx, 0, 0])
    g = discrete_entropy_gradient(grad_f, f, "boltzmann")
    assert sp.simplify(g - (-grad_f / f)) == sp.zeros(3, 1)


def test_phase_space_per_domain_periodicity_boundary_and_flux():
    from metridg import Central, Upwind
    from metridg.symbolic_core import Div, Abs, add, mul as smul, walk
    from metridg.symbolic_core import Field as Fld, Trace
    import sympy as sp

    # periodic in x, non-periodic in v
    s = System("vlasov-ps", dim=1, periodic=False, periodic_domains=["x"])
    f = s.field("f")
    v = Coord("v", rank=1, domain="v")
    a = Coeff("a", rank=1)
    s.boundary(f, "inflow", data=Const(sp.Integer(0)), domain="v")
    s.evolve(f, add(mul(Const(-1), Div(smul(f, v), domain="x")),
                    mul(Const(-1), Div(smul(f, a), domain="v"))))

    # per-domain flux selection: central in x, upwind in v
    res = s.derive(flux={("hyperbolic", "x"): Central(),
                         ("hyperbolic", "v"): Upwind()})
    assert res.complete
    wf = res.forms["df/dt"]
    doms = {t.domain for t in wf.terms}
    assert "F[x]" in doms and "F[v]" in doms
    assert "dOmega[x]" not in doms      # x is periodic -> no boundary faces
    assert "dOmega[v]" in doms          # v is not periodic -> boundary faces

    fx = wf.by_domain("F[x]")
    fv = wf.by_domain("F[v]")
    assert not any(isinstance(x, Abs) for t in fx for x in walk(t.integrand))
    assert any(isinstance(x, Abs) for t in fv for x in walk(t.integrand))

    # inflow data on v faces: the '+' trace of the state must have been
    # replaced by the prescribed boundary data (no residual '+' traces)
    bnd = wf.by_domain("dOmega[v]")
    assert bnd
    def has_plus_trace(expr):
        return any(isinstance(x, Trace) and x.side == "+"
                   and isinstance(x.f, Fld) and x.f.role != "test"
                   for x in walk(expr))
    assert not any(has_plus_trace(t.integrand) for t in bnd)
