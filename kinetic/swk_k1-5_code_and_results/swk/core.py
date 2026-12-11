"""General-k decorated particles in 1D1V (Scovel-Weinstein hierarchy), k = 1,2,3,4,5,...

    Gamma_k = sum_{i+j<=k-1}  (-1)^{i+j}/(i! j!) * m_{ij} * d_q^i d_p^j delta(z - Z)
    <Gamma_k, xi> = sum_{i+j<=k-1}  m_{ij}/(i! j!) * d_q^i d_p^j xi (Z)                (pairing = (k-1)-jet of xi)
    m_{ij} = int f (q-Q)^i (p-P)^j  (raw moments about the base point Z=(Q,P))

Variables per particle: Q, P, then m_{ij} for i+j = 0..k-1  ->  2 + k(k+1)/2   (k=1:3, 2:5, 3:8, 4:12, 5:17).
k=3 dictionary to the sw3 package:  M0=m00, m1q=m10, m1p=m01, A=m20, B=m11, C=m02.

Poisson tensor (derived in the write-up, verified symbolically in swk_symbolic.py):
    {Q,m01}=1, {P,m10}=-1, {m10,m01}=-m00                      (Heisenberg block; k>=2)
    {m_ij, m_rs} = (i s - j r) m_{i+r-1, j+s-1}   for i+j>=2, r+s>=2, with m_ab := 0 if a+b>=k
    all other brackets vanish.   (k=1: {Q,P}=1/m00)
"""
import numpy as np


class Layout:
    def __init__(self, k):
        self.k = k
        self.idx = {}
        self.names = ['Q', 'P']
        n = 2
        for l in range(k):
            for j in range(l + 1):
                self.idx[(l - j, j)] = n
                self.names.append(f'm{l-j}{j}')
                n += 1
        self.nvar = n
        self.IQ, self.IP = 0, 1
        self.i00 = self.idx[(0, 0)]
        self.i10 = self.idx.get((1, 0))
        self.i01 = self.idx.get((0, 1))
        # structure-constant triples (target row, source column, coefficient, moment index):  J[t,u] = c * x[mi]
        self.triples = []
        for (i, j), t in self.idx.items():
            if i + j < 2:
                continue
            for (r, s), u in self.idx.items():
                if r + s < 2:
                    continue
                c = i * s - j * r
                if c == 0 or i + j + r + s - 2 >= k:
                    continue
                self.triples.append((t, u, c, self.idx[(i + r - 1, j + s - 1)]))

    def dof(self, Np):
        return self.nvar * Np

    def order_slice(self, l):
        return [self.idx[(l - j, j)] for j in range(l + 1)]


def apply_J(x, g, lay):
    """xdot = J(x) g  for all particles; x, g have shape (Np, nvar)."""
    out = np.zeros_like(x)
    M0 = x[:, lay.i00]
    if lay.k == 1:
        out[:, 0] = g[:, 1] / M0
        out[:, 1] = -g[:, 0] / M0
        return out
    out[:, 0] = g[:, lay.i01]
    out[:, 1] = -g[:, lay.i10]
    out[:, lay.i10] = g[:, 1] - M0 * g[:, lay.i01]
    out[:, lay.i01] = -g[:, 0] + M0 * g[:, lay.i10]
    for t, u, c, mi in lay.triples:
        out[:, t] += c * x[:, mi] * g[:, u]
    return out


def J_matrix(x1, lay):
    """dense J at a single state (for tests)."""
    J = np.zeros((lay.nvar, lay.nvar))
    if lay.k == 1:
        J[0, 1], J[1, 0] = 1 / x1[lay.i00], -1 / x1[lay.i00]
        return J
    J[0, lay.i01], J[lay.i01, 0] = 1, -1
    J[1, lay.i10], J[lay.i10, 1] = -1, 1
    J[lay.i10, lay.i01], J[lay.i01, lay.i10] = -x1[lay.i00], x1[lay.i00]
    for t, u, c, mi in lay.triples:
        J[t, u] += c * x1[mi]
    return J


def project(x, lay_from, k):
    """keep levels <= k of a state laid out with lay_from (same layout, zero the higher moments)."""
    x = x.copy()
    for (i, j), n in lay_from.idx.items():
        if i + j >= k:
            x[:, n] = 0.0
    return x
