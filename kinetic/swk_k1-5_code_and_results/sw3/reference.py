"""Independent reference: grid Vlasov solver (spectral in q and p, 4th-order Yoshida operator splitting) for the
SAME mollified Vlasov-Poisson Hamiltonian,  h = p^2/2 + S*phi[S*rho]."""
import numpy as np


class VPReference:
    def __init__(self, f0, L, pmax, Nq=64, Np=512, sigma=0.4, K=31):
        self.L, self.pmax, self.Nq, self.Np, self.sigma, self.K = L, pmax, Nq, Np, sigma, K
        self.q = np.arange(Nq) * L / Nq
        self.p = -pmax + np.arange(Np) * 2 * pmax / Np
        self.dq, self.dp = L / Nq, 2 * pmax / Np
        self.kq = 2 * np.pi * np.fft.fftfreq(Nq, d=self.dq)
        self.kp = 2 * np.pi * np.fft.fftfreq(Np, d=self.dp)
        self.f = f0(self.q[:, None], self.p[None, :])
        n = np.fft.fftfreq(Nq, d=1.0 / Nq).astype(int)
        with np.errstate(divide='ignore', invalid='ignore'):
            w = np.exp(-(self.kq * sigma) ** 2) / self.kq**2
        w[0] = 0.0
        w[np.abs(n) > K] = 0.0
        w[Nq // 2] = 0.0
        self.w = w

    def rho(self, f=None):
        f = self.f if f is None else f
        return f.sum(axis=1) * self.dp

    def phi_s(self, f=None):
        r = np.fft.fft(self.rho(f)) / self.Nq
        return r, self.w * r

    def force(self):                       # F = -phi_s'  on the q grid
        _, Phi = self.phi_s()
        return -np.real(np.fft.ifft(1j * self.kq * Phi) * self.Nq)

    def E(self):
        return self.force()

    def energy(self):
        kin = 0.5 * np.sum(self.f * self.p[None, :] ** 2) * self.dq * self.dp
        r, Phi = self.phi_s()
        # L * sum_{n != 0} (1/2) w |rho_n|^2   (both signs)
        field = 0.5 * self.L * np.sum(self.w * np.abs(r) ** 2)
        return kin + field

    def momentum(self):
        return np.sum(self.f * self.p[None, :]) * self.dq * self.dp

    def second_moment_p(self):
        return np.sum(self.f * self.p[None, :] ** 2) * self.dq * self.dp

    def _drift(self, dt):
        fh = np.fft.fft(self.f, axis=0)
        fh *= np.exp(-1j * self.kq[:, None] * self.p[None, :] * dt)
        self.f = np.real(np.fft.ifft(fh, axis=0))

    def _kick(self, dt):
        F = self.force()
        fh = np.fft.fft(self.f, axis=1)
        fh *= np.exp(-1j * self.kp[None, :] * F[:, None] * dt)
        self.f = np.real(np.fft.ifft(fh, axis=1))

    def _strang(self, dt):
        self._drift(0.5 * dt)
        self._kick(dt)
        self._drift(0.5 * dt)

    def step(self, dt):                    # Yoshida 4th order
        c = 2 ** (1 / 3)
        w1, w0 = 1 / (2 - c), -c / (2 - c)
        for a in (w1, w0, w1):
            self._strang(a * dt)

    def run(self, T, dt):
        n = int(round(T / dt))
        for _ in range(n):
            self.step(dt)
        return self

    def filtered(self, sq, sp):
        fh = np.fft.fft2(self.f)
        fh *= np.exp(-0.5 * (self.kq[:, None] ** 2 * sq**2 + self.kp[None, :] ** 2 * sp**2))
        return np.real(np.fft.ifft2(fh))
