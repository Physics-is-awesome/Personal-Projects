import numpy as np
from scipy.integrate import solve_ivp
from .state import NVAR


def rk4_step(f, x, dt):
    k1 = f(x)
    k2 = f(x + 0.5 * dt * k1)
    k3 = f(x + 0.5 * dt * k2)
    k4 = f(x + dt * k3)
    return x + dt / 6 * (k1 + 2 * k2 + 2 * k3 + k4)


def implicit_midpoint_step(f, x, dt, tol=1e-14, maxit=100):
    """Implicit midpoint rule (fixed-point iteration): preserves all quadratic invariants of the ODE
    (e.g. det M2 -- quadratic in the state) and the Poisson-map property in the symplectic cases."""
    y = x + dt * f(x)
    for _ in range(maxit):
        ynew = x + dt * f(0.5 * (x + y))
        if np.max(np.abs(ynew - y)) < tol:
            return ynew
        y = ynew
    return y


def integrate(f, x0, T, dt, step=rk4_step, callback=None, every=1):
    n = int(round(T / dt))
    x = x0.copy()
    if callback:
        callback(0.0, x)
    for i in range(1, n + 1):
        x = step(f, x, dt)
        if callback and i % every == 0:
            callback(i * dt, x)
    return x


def dop853(f_flat, x0, ts, rtol=1e-13, atol=1e-14):
    sol = solve_ivp(lambda t, y: f_flat(y), (ts[0], ts[-1]), x0, t_eval=ts, method='DOP853', rtol=rtol, atol=atol)
    return sol.y.T
