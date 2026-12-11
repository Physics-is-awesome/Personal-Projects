"""Hamiltonians H(x) = H_VP[Gamma_3(x)], their analytic gradients, and the potential jets.

Pairing identity used throughout:  <f, h> = M0 h(Z) + M1.grad h(Z) + 1/2 M2:Hess h(Z)
  kinetic  h = p^2/2m :  M0 P^2/2m + m1p P/m + C/(2m)
  external h = V(q)   :  M0 V + m1q V' + A V''/2
  self-consistent     :  kinetic + 1/2 int rho phi,   rho = sum_a [M0 d(q-Q) - m1q d'(q-Q) + A/2 d''(q-Q)]
"""
import numpy as np
from .state import *


def kinetic_energy(x, m=1.0):
    return np.sum(x[:, IM0] * x[:, IP] ** 2 / (2 * m) + x[:, IMP] * x[:, IP] / m + x[:, IC] / (2 * m))


def kinetic_grad(x, m=1.0):
    g = np.zeros_like(x)
    g[:, IP] = (x[:, IM0] * x[:, IP] + x[:, IMP]) / m
    g[:, IM0] = x[:, IP] ** 2 / (2 * m)
    g[:, IMP] = x[:, IP] / m
    g[:, IC] = 1.0 / (2 * m)
    return g


class ExternalPotential:
    """Prescribed V(q) (no self-consistent field).  V, V1, V2, V3 are callables (V and 3 derivatives)."""

    def __init__(self, V, V1, V2, V3, m=1.0):
        self.V, self.V1, self.V2, self.V3, self.m = V, V1, V2, V3, m

    def energy(self, x):
        Q = x[:, IQ]
        pot = np.sum(x[:, IM0] * self.V(Q) + x[:, IMQ] * self.V1(Q) + 0.5 * x[:, IA] * self.V2(Q))
        return kinetic_energy(x, self.m) + pot

    def grad(self, x):
        Q = x[:, IQ]
        g = kinetic_grad(x, self.m)
        g[:, IQ] += x[:, IM0] * self.V1(Q) + x[:, IMQ] * self.V2(Q) + 0.5 * x[:, IA] * self.V3(Q)
        g[:, IM0] += self.V(Q)
        g[:, IMQ] += self.V1(Q)
        g[:, IA] += 0.5 * self.V2(Q)
        return g

    def jets(self, x):
        Q = x[:, IQ]
        return self.V(Q), self.V1(Q), self.V2(Q), self.V3(Q)


def harmonic(m=1.0, omega=1.0):
    return ExternalPotential(lambda q: 0.5 * m * omega**2 * q**2, lambda q: m * omega**2 * q,
                             lambda q: m * omega**2 + 0 * q, lambda q: 0 * q, m)


def quartic(m=1.0, omega=1.0, alpha=0.1):
    return ExternalPotential(lambda q: 0.5 * m * omega**2 * q**2 + alpha * q**4,
                             lambda q: m * omega**2 * q + 4 * alpha * q**3,
                             lambda q: m * omega**2 + 12 * alpha * q**2,
                             lambda q: 24 * alpha * q, m)


class MollifiedFourierField:
    """Self-consistent 1D periodic Poisson field, Fourier-Galerkin with a Gaussian shape function.

    -phi'' = S*rho - n0,   h(z) = p^2/2m + (S*phi)(q)   (so  H = kinetic + 1/2 int (S*rho)(G*(S*rho)) ).
    With Fourier coefficients  rho_n = (1/L) sum_a e^{-i k_n Q_a} [M0 - i k_n m1q - k_n^2 A/2]:
        H_field = L sum_{n=1}^{K} w_n |rho_n|^2 ,   w_n = exp(-k_n^2 sigma^2) / k_n^2 ,
    the potential jets are  phi_s^{(j)}(q) = 2 Re sum_n (i k_n)^j w_n rho_n e^{i k_n q}.
    The n=0 mode is removed by the neutralising background n0.   (Assumption: this subspace E replaces H^1,
    allowed by the paper's eq. (3.7)/(3.15); with it the finite-dimensional system is an *exact* Hamiltonian system.)
    """

    def __init__(self, L, K=31, sigma=0.4, m=1.0):
        self.L, self.K, self.sigma, self.m = L, K, sigma, m
        self.n = np.arange(1, K + 1)
        self.k = 2 * np.pi * self.n / L
        self.w = np.exp(-(self.k * self.sigma) ** 2) / self.k**2

    # ---- Fourier coefficients of the charge density
    def _c(self, x):
        k = self.k[None, :]
        ph = np.exp(-1j * k * x[:, IQ][:, None])
        amp = x[:, IM0][:, None] - 1j * k * x[:, IMQ][:, None] - 0.5 * k**2 * x[:, IA][:, None]
        return ph, amp * ph

    def rho_hat(self, x):
        return self._c(x)[1].sum(axis=0) / self.L

    def energy(self, x):
        r = self.rho_hat(x)
        return kinetic_energy(x, self.m) + self.L * np.sum(self.w * np.abs(r) ** 2)

    def field_energy(self, x):
        return self.L * np.sum(self.w * np.abs(self.rho_hat(x)) ** 2)

    def grad(self, x):
        """direct analytic gradient dH/dx (differentiating H_field through rho_n)."""
        k = self.k[None, :]
        ph, c = self._c(x)
        r = c.sum(axis=0) / self.L
        wr_conj = (self.w * np.conj(r))[None, :]                       # w_n conj(rho_n)
        g = kinetic_grad(x, self.m)
        g[:, IM0] += 2 * np.real(wr_conj * ph).sum(axis=1)
        g[:, IMQ] += 2 * np.real(wr_conj * (-1j * k) * ph).sum(axis=1)
        g[:, IA] += 2 * np.real(wr_conj * (-0.5 * k**2) * ph).sum(axis=1)
        g[:, IQ] += 2 * np.real(wr_conj * (-1j * k) * c).sum(axis=1)
        return g

    def _Phi(self, x):
        return self.w * self.rho_hat(x)

    def jets_at(self, x, Qeval):
        """(phi_s, phi_s', phi_s'', phi_s''') at the points Qeval."""
        Phi = self._Phi(x)
        e = np.exp(1j * self.k[None, :] * Qeval[:, None]) * Phi[None, :]
        return tuple(2 * np.real((e * (1j * self.k[None, :]) ** j).sum(axis=1)) for j in range(4))

    def jets(self, x):
        return self.jets_at(x, x[:, IQ])

    def E_on_grid(self, x, qgrid):
        """electric field acting on particles: E = -phi_s'"""
        return -self.jets_at(x, qgrid)[1]

    def rho_mode_amplitude(self, x, n=1):
        return np.abs(self.rho_hat(x)[n - 1])
