"""Poisson tensor of the k=3 decorated particle (derived & verified symbolically in sw3_symbolic.py).

Nonzero brackets (canonical Vlasov bracket {a,b}=a_q b_p - a_p b_q):
   {Q, m1p} = 1,   {P, m1q} = -1,   {m1q, m1p} = -M0,
   {A,B} = 2A,   {A,C} = 4B,   {B,C} = 2C            (sp(2)* Lie-Poisson)
Casimirs: M0 and det M2 = A C - B^2 (per particle).
"""
import numpy as np
from .state import *


def J_matrix(x1):
    """8x8 Poisson matrix at one particle state x1 (length 8)."""
    M0, A, B, C = x1[IM0], x1[IA], x1[IB], x1[IC]
    J = np.zeros((8, 8))

    def put(i, j, v):
        J[i, j] = v
        J[j, i] = -v
    put(IQ, IMP, 1.0)
    put(IP, IMQ, -1.0)
    put(IMQ, IMP, -M0)
    put(IA, IB, 2 * A)
    put(IA, IC, 4 * B)
    put(IB, IC, 2 * C)
    return J


def apply_J(x, g):
    """xdot = J(x) g   for all particles at once; x, g have shape (Np, 8)."""
    out = np.zeros_like(x)
    M0, A, B, C = x[:, IM0], x[:, IA], x[:, IB], x[:, IC]
    out[:, IQ] = g[:, IMP]
    out[:, IP] = -g[:, IMQ]
    out[:, IMQ] = g[:, IP] - M0 * g[:, IMP]
    out[:, IMP] = -g[:, IQ] + M0 * g[:, IMQ]
    out[:, IA] = 2 * A * g[:, IB] + 4 * B * g[:, IC]
    out[:, IB] = -2 * A * g[:, IA] + 2 * C * g[:, IC]
    out[:, IC] = -4 * B * g[:, IA] - 2 * C * g[:, IB]
    return out


def casimirs(x):
    return x[:, IM0], x[:, IA] * x[:, IC] - x[:, IB] ** 2
