"""Invariants and error measures."""
import numpy as np
from .state import *
from .poisson import casimirs


def total_mass(x):
    return np.sum(x[:, IM0])


def total_momentum(x):
    """int p f = sum (M0 P + m1p)   -- generator of q-translations."""
    return np.sum(x[:, IM0] * x[:, IP] + x[:, IMP])


def second_moment_p(x):
    """int p^2 f = sum (M0 P^2 + 2 m1p P + C)"""
    return np.sum(x[:, IM0] * x[:, IP] ** 2 + 2 * x[:, IMP] * x[:, IP] + x[:, IC])


def casimir_drift(x, x0):
    m, d = casimirs(x)
    m0, d0 = casimirs(x0)
    return np.max(np.abs(m - m0)), np.max(np.abs(d - d0))


def gauss1(x, s):
    g = np.exp(-x**2 / (2 * s**2)) / (s * np.sqrt(2 * np.pi))
    return g, -x / s**2 * g, (x**2 / s**4 - 1 / s**2) * g


def filtered_f(x, qev, pev, sq, sp, L, chunk=2048):
    """f * (Gaussian filter of widths sq, sp) evaluated on the tensor grid qev x pev (periodic in q).
    Convolution of d^l delta with the Gaussian g gives d^l g, so
      f_s(z) = sum_a [M0 g - m1q g_q - m1p g_p + 1/2 (A g_qq + 2B g_qp + C g_pp)](z - Z_a)."""
    out = np.zeros((len(qev), len(pev)))
    for s0 in range(0, len(x), chunk):
        xs = x[s0:s0 + chunk]
        Qw = np.mod(xs[:, IQ], L)                  # wrap into [0,L): particles free-stream over many boxes
        gq = [0, 0, 0]
        for img in (-1, 0, 1):                      # periodic images in q
            dq = qev[:, None] - Qw[None, :] + img * L
            t = gauss1(dq, sq)
            gq = [a + b for a, b in zip(gq, t)] if img != -1 else list(t)
        dp = pev[:, None] - xs[:, IP][None, :]
        gp = gauss1(dp, sp)
        M0, a1, b1, A, B, C = (xs[:, IM0], xs[:, IMQ], xs[:, IMP], xs[:, IA], xs[:, IB], xs[:, IC])
        # sum over particles of (coef * gq_l)(coef) x gp_l  as matrix products
        out += (gq[0] * M0) @ gp[0].T
        out -= (gq[1] * a1) @ gp[0].T
        out -= (gq[0] * b1) @ gp[1].T
        out += 0.5 * (gq[2] * A) @ gp[0].T + (gq[1] * B) @ gp[1].T + 0.5 * (gq[0] * C) @ gp[2].T
    return out


def rel_l2(a, b):
    return np.linalg.norm(a - b) / np.linalg.norm(b)
