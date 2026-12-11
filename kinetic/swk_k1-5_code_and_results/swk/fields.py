"""Hamiltonians + the two independent RHS routes for general k (1D1V, mass m, e=eps0=1).

H(x) = <Gamma_k(x), p^2/2m>  +  field energy,    h = dH/df = p^2/2m + phi_s(q)
  kinetic pairing :  M0 P^2/2m + m01 P/m + m02/(2m)
  gradient (g_ab = dH/dm_ab):   g_a0 = phi_s^(a)(Q)/a!  (a>=1),  g_00 = P^2/2m + phi_s(Q),  g_01 = P/m,  g_02 = 1/(2m),
                                g_P = (M0 P + m01)/m,    g_Q = sum_a m_a0 phi_s^(a+1)(Q)/a!
Route 1 (bracket):   xdot = J g
Route 2 (weak Vlasov, jets only): Qdot=P/m, Pdot=-phi', mdot_ij = (i/m) m_{i-1,j+1} - j sum_{a>=1} phi^(a+1)(Q)/a! m_{i+a,j-1}
"""
import numpy as np
from math import factorial
from .core import apply_J


class FieldBase:
    m = 1.0

    def kinetic(self, x, lay):
        M0, P = x[:, lay.i00], x[:, 1]
        e = M0 * P**2 / (2 * self.m)
        if lay.k >= 2:
            e = e + x[:, lay.i01] * P / self.m
        if lay.k >= 3:
            e = e + x[:, lay.idx[(0, 2)]] / (2 * self.m)
        return e.sum()

    def grad(self, x, lay):
        k = lay.k
        Q, P = x[:, 0], x[:, 1]
        M0 = x[:, lay.i00]
        jets = self.jets(x, k + 1)                       # phi^(0..k)(Q)
        g = np.zeros_like(x)
        g[:, 1] = M0 * P / self.m + (x[:, lay.i01] / self.m if k >= 2 else 0.0)
        g[:, lay.i00] = P**2 / (2 * self.m) + jets[0]
        if k >= 2:
            g[:, lay.i01] = P / self.m
        if k >= 3:
            g[:, lay.idx[(0, 2)]] = 1 / (2 * self.m)
        for a in range(1, k):
            g[:, lay.idx[(a, 0)]] += jets[a] / factorial(a)
        g[:, 0] = sum(x[:, lay.idx[(a, 0)]] * jets[a + 1] / factorial(a) for a in range(k))
        return g

    def rhs_J(self, x, lay):
        return apply_J(x, self.grad(x, lay), lay)

    def rhs_weak(self, x, lay):
        k = lay.k
        jets = self.jets(x, k + 1)
        out = np.zeros_like(x)
        out[:, 0] = x[:, 1] / self.m
        out[:, 1] = -jets[1]
        for (i, j), n in lay.idx.items():
            if i + j == 0:
                continue
            v = 0.0
            if i >= 1:
                v = v + (i / self.m) * x[:, lay.idx[(i - 1, j + 1)]] if (i - 1 + j + 1) <= k - 1 else v
            if j >= 1:
                for a in range(1, k - i - j + 1):
                    v = v - j * jets[a + 1] / factorial(a) * x[:, lay.idx[(i + a, j - 1)]]
            out[:, n] = v
        return out


class ExternalPotential(FieldBase):
    """V(q) given as a list of callables [V, V', V'', ...] (need k+1 derivatives)."""

    def __init__(self, derivs, m=1.0):
        self.derivs, self.m = derivs, m

    def jets(self, x, nd):
        Q = x[:, 0]
        return [self.derivs[a](Q) for a in range(nd + 1)]

    def energy(self, x, lay):
        Q = x[:, 0]
        pot = sum((x[:, lay.idx[(a, 0)]] * self.derivs[a](Q) / factorial(a)).sum() for a in range(lay.k))
        return self.kinetic(x, lay) + pot


def harmonic(m=1.0, om=1.0):
    d = [lambda q: 0.5 * m * om**2 * q**2, lambda q: m * om**2 * q, lambda q: m * om**2 + 0 * q]
    d += [lambda q: 0 * q] * 8
    return ExternalPotential(d, m)


def quartic(m=1.0, om=1.0, al=0.1):
    d = [lambda q: 0.5 * m * om**2 * q**2 + al * q**4, lambda q: m * om**2 * q + 4 * al * q**3,
         lambda q: m * om**2 + 12 * al * q**2, lambda q: 24 * al * q, lambda q: 24 * al + 0 * q]
    d += [lambda q: 0 * q] * 8
    return ExternalPotential(d, m)


class MollifiedFourierField(FieldBase):
    """-phi'' = S*rho - n0 on [0,L) (Fourier-Galerkin, Gaussian shape function of std sigma).
    rho_n = (1/L) sum_a e^{-ik_nQ_a} sum_{b<k} (-i k_n)^b m_{b0}/b!         (pairing of Gamma_k with e^{-ikq})
    H_field = L sum_{n=1}^K w_n |rho_n|^2,  w_n = exp(-k_n^2 sigma^2)/k_n^2;   phi_s^(j)(q) = 2 Re sum_n (i k_n)^j w_n rho_n e^{ik_nq}."""

    def __init__(self, L, K=31, sigma=0.4, m=1.0):
        self.L, self.K, self.sigma, self.m = L, K, sigma, m
        self.n = np.arange(1, K + 1)
        self.k = 2 * np.pi * self.n / L
        self.w = np.exp(-(self.k * self.sigma) ** 2) / self.k**2

    def rho_hat(self, x, lay):
        k = self.k[None, :]
        amp = 0.0
        for b in range(lay.k):
            amp = amp + ((-1j * k) ** b / factorial(b)) * x[:, lay.idx[(b, 0)]][:, None]
        return (amp * np.exp(-1j * k * x[:, 0][:, None])).sum(axis=0) / self.L

    def _lay_cache(self, x):
        return None

    def jets(self, x, nd, lay=None, Qeval=None, rho=None):
        Qe = x[:, 0] if Qeval is None else Qeval
        Phi = self.w * (rho if rho is not None else self.rho_hat(x, self._lay))
        E = np.exp(1j * self.k[None, :] * Qe[:, None]) * Phi[None, :]
        return [2 * np.real(E @ (1j * self.k) ** j) for j in range(nd + 1)]

    def bind(self, lay):
        self._lay = lay
        return self

    def field_energy(self, x, lay):
        return self.L * np.sum(self.w * np.abs(self.rho_hat(x, lay)) ** 2)

    def energy(self, x, lay):
        return self.kinetic(x, lay) + self.field_energy(x, lay)

    def E_on_grid(self, x, lay, qgrid):
        return -self.jets(x, 1, Qeval=qgrid, rho=self.rho_hat(x, lay))[1]
