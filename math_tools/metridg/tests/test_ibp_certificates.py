"""Rank-generic checks of the integration-by-parts and face-sum machinery.

Rank-2 fluxes (e.g. momentum flux / stress tensor) exercise the same rules the
metriplectic fluid and MHD targets will need.  No numerical flux is chosen:
the derivation must stop at placeholders and say so.
"""
import pytest
import sympy as sp

from metridg import *  # noqa
from metridg.dg_transform import System
from metridg.symbolic_core import components


def test_rank2_flux_vector_equation_certificates():
    s = System("momentum", dim=3, periodic=True)
    m = s.field("m", rank=1)
    T = s.coefficient("T", rank=2)           # known stress-like data
    s.evolve(m, div(T))
    res = s.derive()
    assert not res.complete
    cert = res.verify_certificates(dims=(1, 2, 3))
    assert cert and all(cert.values())
    f = res.forms["dm/dt"]
    # volume term of the weak form is  T : grad_h v   (hand: sum_ij T_ij d_j v_i)
    X = sp.symbols("x y z")
    v = [sp.Function(f"v_m_{c}")(*X) for c in "xyz"]
    Tm = [[sp.Function(f"T_{a}{b}")(*X) for b in "xyz"] for a in "xyz"]
    expect = sum(Tm[i][j] * sp.diff(v[i], X[j]) for i in range(3) for j in range(3))
    vol_terms = [t for t in f.terms if t.domain == "K" and t.tag.startswith("ibp")]
    assert sp.simplify(sp.expand(components(vol_terms[0].integrand, 3) - expect)) == 0


def test_gradient_term_pressure_identity_and_face_sum():
    """m_t = -grad p   with scalar p: weak form  - int p div w + int p_hat w.n."""
    s = System("pressure", dim=2, periodic=True)
    m = s.field("m", rank=1)
    p = s.field("p", rank=0, space="DG")
    s.evolve(m, -grad(p))
    res = s.derive()
    assert all(res.verify_certificates((1, 2, 3)).values())
    f = res.forms["dm/dt"]
    X = sp.symbols("x y")
    w = [sp.Function(f"v_m_{c}")(*X) for c in "xy"]
    pf = sp.Function("p")(*X)
    vol = [t for t in f.terms if t.tag.startswith("ibp-volume")][0]
    # R = int m_t.w + int grad p . w  ->  - int p div w
    assert sp.simplify(components(vol.integrand, 2)
                       - (-pf * sum(sp.diff(w[i], X[i]) for i in range(2)))) == 0 or \
        sp.simplify(components(vol.integrand, 2)
                    - (pf * sum(sp.diff(w[i], X[i]) for i in range(2)))) == 0


def test_nonconservative_product_is_not_silently_integrated_by_parts():
    s = System("advective", dim=2, periodic=True)
    u = s.field("u")
    a = s.coefficient("a", rank=1)
    s.evolve(u, -dot(a, grad(u)))
    with pytest.raises(NeedsUserInput) as ei:
        s.derive()
    assert "non-conservative" in str(ei.value)


def test_face_sum_rejects_discontinuous_coefficient_multiplying_test_function():
    s = System("hetero", dim=1, periodic=True)
    u = s.field("u")
    M = s.coefficient("M", rank=2, symmetric=True, continuous=False, constant=True)
    sg = s.field("sigma", rank=1, role="aux")
    s.evolve(u, div(sg))
    s.define(sg, dot(M, grad(u)))
    with pytest.raises(NeedsUserInput):
        s.derive(flux={"mixed": LDG()})


def test_every_term_has_provenance_and_nothing_is_dropped():
    """Stage-by-stage term audit for advection+diffusion in one equation."""
    s = System("ad", dim=2, periodic=True)
    u = s.field("u")
    a = s.coefficient("a", rank=1, constant=True)
    M = s.coefficient("M", rank=2, symmetric=True, constant=True)
    eta = s.coefficient("eta", rank=0, constant=True)
    q = s.coefficient("q", rank=0)
    s.evolve(u, -div(a * u) + div(dot(M, grad(u))) + q * u)
    res = s.derive(flux={"hyperbolic": Upwind(),
                         "parabolic": InteriorPenalty(eta, 1)})
    assert res.complete and not res.warnings
    tags = [t.tag for t in res.forms["du/dt"].terms]
    # mass, source, two IBP volume terms, two boundary-flux face terms, one extra
    assert "mass" in tags and any(t.startswith("source") for t in tags)
    assert sum(t.startswith("ibp-volume") for t in tags) == 2
    assert sum(t.endswith(":F") for t in tags) == 2
    assert sum(t.startswith("extra:adjoint") for t in tags) == 1
    # stage audit: number of integral terms is conserved up to splitting dK -> F
    st = res.stages
    n_part = len(st["partition"]["du/dt"].terms)
    n_ibp = len(st["ibp"]["du/dt"].terms)
    assert n_ibp == n_part + 2            # each IBP term yields volume + dK
    assert len(st["faces"]["du/dt"].terms) == n_ibp   # dK -> F (periodic)
    assert len(res.history) == 5 and all(h.description for h in res.history)
