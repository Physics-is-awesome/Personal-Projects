"""1D1V phase-space oracle tests.

The oracle interprets the *generated* weak forms (AST) on a uniform periodic
tensor-product (x, v) mesh with modal Legendre bases.  These tests check the
discrete structure (conservation, energy) and convergence against analytical
solutions of the free-streaming Vlasov equation with and without acceleration.
"""
import numpy as np
import pytest

from metridg import (System, Central, Upwind, Coord, Coeff, div)
from metridg.symbolic_core import add, neg, mul
from metridg.numerics1d1v import Evaluator1D1V, rk4
from metridg.verification import discrete_structure_report


def _vlasov_system(accel=True):
    s = System("vlasov-1d1v", dim=1, periodic=True)
    f = s.field("f")
    v = Coord("v", rank=1, domain="v")
    rhs = neg(div(mul(f, v), domain="x"))
    if accel:
        a = Coeff("a", rank=1)
        rhs = add(rhs, neg(div(mul(f, a), domain="v")))
    s.evolve(f, rhs)
    return s, f


def _run(ev, res, f0, T):
    M, A, _ = ev.semidiscrete(res)
    op = -np.linalg.solve(M, A)
    rho = np.max(np.abs(np.linalg.eigvals(op)))
    ns = int(np.ceil(4 * T * rho))
    dt = T / ns
    u0 = ev.project(f0)
    uT = rk4(lambda u: op @ u, u0, dt, ns)
    return u0, uT


@pytest.mark.parametrize("flux,claim", [
    (Central(), "conservative"),
    (Upwind(), "dissipative"),
])
def test_phase_space_oracle_conservation_and_energy(flux, claim):
    s, _ = _vlasov_system(accel=True)
    res = s.derive(flux={("hyperbolic", "x"): flux,
                         ("hyperbolic", "v"): flux})
    ev = Evaluator1D1V(4, 4, 1, 1, {"a": 0.5}, Lx=1.0, Lv=2.0)
    M, A, _ = ev.semidiscrete(res)
    rep = discrete_structure_report(M, A, 1, const_indices=ev.const_indices())
    assert rep["conservation"].status.startswith("numerical")
    assert claim in rep["energy"].claim
    # constants (steady states) are in the kernel of the discrete operator
    assert rep["constants_in_kernel"].status.startswith("numerical")


def test_phase_space_oracle_x_advection_convergence():
    # pure x-advection with speed v:  f_t + v f_x = 0  (a = 0)
    s, _ = _vlasov_system(accel=False)
    res = s.derive(flux={("hyperbolic", "x"): Upwind()})
    f0 = lambda x, vv: 1.0 + 0.4 * np.sin(2 * np.pi * x) * np.cos(np.pi * vv)
    exact = lambda x, vv, T: f0(np.mod(x - vv * T, 1.0), vv)
    T = 0.1
    errs = []
    for p in (1, 2):
        ev = Evaluator1D1V(4, 4, p, p, {"a": 0.0}, Lx=1.0, Lv=2.0)
        u0, uT = _run(ev, res, f0, T)
        errs.append(ev.l2_error(uT, lambda x, vv: exact(x, vv, T)))
        # mass conservation in the periodic (x, v) domain
        assert ev.mass(uT) == pytest.approx(ev.mass(u0), abs=1e-12)
    assert errs[1] < 0.5 * errs[0], errs


def test_phase_space_oracle_acceleration_convergence():
    # full Vlasov with constant acceleration  f_t + v f_x + a f_v = 0.
    # The initial profile is localized in v so the exact characteristic
    # solution never interacts with the periodic v-boundary within T.
    a = 0.5
    T = 0.1
    s, _ = _vlasov_system(accel=True)
    res = s.derive(flux={("hyperbolic", "x"): Upwind(),
                         ("hyperbolic", "v"): Upwind()})
    f0 = lambda x, vv: 1.0 + 0.4 * np.sin(2 * np.pi * x) * np.exp(-25 * (vv - 1.0) ** 2)

    def exact(x, vv, t):
        x0 = np.mod(x - vv * t + 0.5 * a * t * t, 1.0)
        v0 = np.mod(vv - a * t, 2.0)
        return f0(x0, v0)

    errs = []
    for p in (1, 2):
        ev = Evaluator1D1V(4, 8, p, p, {"a": a}, Lx=1.0, Lv=2.0)
        u0, uT = _run(ev, res, f0, T)
        errs.append(ev.l2_error(uT, lambda x, vv: exact(x, vv, T)))
        assert ev.mass(uT) == pytest.approx(ev.mass(u0), abs=1e-11)
    assert errs[1] < 0.5 * errs[0], errs


def test_phase_space_oracle_rejects_boundary_faces():
    # non-periodic v generates dOmega[v] terms the periodic oracle refuses
    s = System("vlasov-nonperiodic", dim=1, periodic=False,
               periodic_domains=["x"])
    f = s.field("f")
    v = Coord("v", rank=1, domain="v")
    a = Coeff("a", rank=1)
    s.evolve(f, add(neg(div(mul(f, v), domain="x")),
                    neg(div(mul(f, a), domain="v"))))
    s.boundary(f, "outflow", domain="v")
    res = s.derive(flux={("hyperbolic", "x"): Upwind(),
                         ("hyperbolic", "v"): Upwind()})
    # after IBP: x is periodic (no boundary), v has boundary faces
    doms = {t.domain for t in res.forms["df/dt"].terms}
    assert "dOmega[v]" in doms and "dOmega[x]" not in doms
    ev = Evaluator1D1V(2, 2, 1, 1, {"a": 0.0}, Lv=2.0)
    with pytest.raises(NotImplementedError):
        ev.assemble(res)
