"""Decorated-particle state.

Per particle (1D1V, k=3):  x = (Q, P, M0, m1q, m1p, A, B, C)   -> 8 variables
    f = M0 d_Z - M1^mu d_mu d_Z + 1/2 M2^{mu nu} d_mu d_nu d_Z ,   M2 = [[A,B],[B,C]]
Paper (k=2) variables:  psi* = M0,  p* = -m1q,  q* = m1p.
The hierarchy is nested:  k=1  {m1=0, M2=0}  <  k=2 {M2=0}  <  k=3 (all)  -- each a Poisson submanifold
(invariant under the flow), so one RHS serves all k.
"""
import numpy as np

NAMES = ('Q', 'P', 'M0', 'm1q', 'm1p', 'A', 'B', 'C')
IQ, IP, IM0, IMQ, IMP, IA, IB, IC = range(8)
NVAR = 8
VARS_PER_PARTICLE = {1: 3, 2: 5, 3: 8}       # counting the weight M0 as the paper does (3N for PIC, 5N for k=2)


def dofs(k, Np):
    return VARS_PER_PARTICLE[k] * Np


def new_state(Np):
    return np.zeros((Np, NVAR))


def project(x, k):
    """Restrict to the level-k submanifold (zero the higher moments)."""
    x = x.copy()
    if k < 2:
        x[:, [IMQ, IMP]] = 0.0
    if k < 3:
        x[:, [IA, IB, IC]] = 0.0
    return x


def paper_variables(x):
    """(Q, P, q*, p*, psi*) of the paper's k=2 model."""
    return x[:, IQ], x[:, IP], x[:, IMP], -x[:, IMQ], x[:, IM0]


def centroid(x):
    """phase-space centroid  Z + M1/M0  (first moment of the particle)"""
    return x[:, IQ] + x[:, IMQ] / x[:, IM0], x[:, IP] + x[:, IMP] / x[:, IM0]


def covariance(x):
    """cluster covariance  M2/M0 - (M1/M0)(M1/M0)^T   (entries qq, qp, pp)"""
    M0 = x[:, IM0]
    a, b = x[:, IMQ] / M0, x[:, IMP] / M0
    return x[:, IA] / M0 - a * a, x[:, IB] / M0 - a * b, x[:, IC] / M0 - b * b
