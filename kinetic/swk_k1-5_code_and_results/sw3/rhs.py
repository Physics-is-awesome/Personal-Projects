"""Right-hand sides.  Two *independent* routes:

 rhs_hamiltonian : xdot = J(x) grad H(x)        (bracket route; Sec. 3-4)
 rhs_vlasov      : equations obtained from the weak Vlasov equation / variational equations, written with the jets
                   of h = delta H/delta f at Z only (Sec. 5-6):
      Qdot = P/m,  Pdot = -h1,  m1q' = m1p/m,  m1p' = -h2 m1q - h3 A/2,
      A' = 2B/m,   B' = C/m - h2 A,   C' = -2 h2 B,     M0' = 0
   (h1,h2,h3 = phi', phi'', phi''' at Q, or V', V'', V''').
"""
import numpy as np
from .state import *
from .poisson import apply_J


def rhs_hamiltonian(x, model):
    return apply_J(x, model.grad(x))


def rhs_vlasov(x, model):
    m = model.m
    _, h1, h2, h3 = model.jets(x)
    out = np.zeros_like(x)
    out[:, IQ] = x[:, IP] / m
    out[:, IP] = -h1
    out[:, IMQ] = x[:, IMP] / m
    out[:, IMP] = -h2 * x[:, IMQ] - 0.5 * h3 * x[:, IA]
    out[:, IA] = 2 * x[:, IB] / m
    out[:, IB] = x[:, IC] / m - h2 * x[:, IA]
    out[:, IC] = -2 * h2 * x[:, IB]
    return out
