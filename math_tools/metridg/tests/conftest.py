import numpy as np
import pytest

from metridg.numerics1d import Evaluator1D, rk4


def run_to(res, N, p, params, f0, exact, T, cfl=1.0):
    """Semi-discrete operator from the generated forms, RK4 to time T,
    L2 error against the analytical solution."""
    ev = Evaluator1D(N, p, params)
    M, A, _ = ev.semidiscrete(res)
    op = -np.linalg.solve(M, A)
    rho = np.max(np.abs(np.linalg.eigvals(op)))
    ns = int(np.ceil(T * rho / cfl))
    dt = T / ns
    uT = rk4(lambda u: op @ u, ev.project(f0), dt, ns)
    return ev.l2_error(uT, lambda x: exact(x, T))


def rate(e1, e2):
    return np.log2(e1 / e2)
