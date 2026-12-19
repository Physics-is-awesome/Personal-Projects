"""Kinetic (Vlasov-Maxwell-Landau) building blocks for metriplectic checks.

Why this module exists
----------------------
``metriplectic.Bracket`` represents *local* brackets  {F,G} = int a . J[b]  with
J a differential operator.  The Landau metric bracket is a *nonlocal bilinear
double integral* over (v, v') that depends on the state f, so it cannot be a
``Bracket``.  This module therefore provides the pointwise *integrands* of the
brackets (everything that can be checked algebraically at a phase-space point),
and the tests combine them with the framework's variational machinery.

Conventions (fixed here, nothing is defaulted):
  * dU/dt = {U, F} + (U, F),   F = H - S                 [Hirvijoki et al. 2017,
    arXiv:1707.01801, Eq. 1; Morrison 1986 uses the same sign structure]
  * metric bracket (single species, Eq. 56 there, with prefactor kappa made
    explicit):
        (A,B) = -(kappa/2) int int  X_A . [M(f) M(f') U(v-v')] . X_B  dv dv'
        X_A   = grad_v a(v) - grad_v' a(v'),   a = dA/df
  * Landau tensor  U(g) = (|g|^2 I - g g^T) / |g|^3 ,  g = v - v'.
  * Vlasov-Maxwell Poisson bracket in SI form (arXiv:1707.01801 Eq. 44), with
    the third term read as delta B/delta f (the retrieved text printed delta G).

Sources were obtained through a text-extraction service; where it flagged a
passage as garbled this module does NOT claim the paper's exact constants.
"""
from __future__ import annotations

import sympy as sp


def vec(name: str, n: int, **assumptions) -> sp.Matrix:
    """Column vector of n real symbols ``name1..namen``."""
    return sp.Matrix([sp.Symbol(f"{name}{i + 1}", real=True, **assumptions)
                      for i in range(n)])


def landau_tensor(g: sp.Matrix, eps: sp.Expr = 0) -> sp.Matrix:
    """U(g) = (|g|^2 I - g g^T)/(|g|^2 + eps^2)^(3/2) for a 3-vector g (= v - v').

    ``eps=0`` gives the physical Landau tensor (singular at g=0).  A positive
    ``eps`` gives a regularised kernel used by some numerical schemes; the
    caller must record that regularisation as an assumption because it changes
    conservation/degeneracy unless handled consistently.
    """
    if g.shape != (3, 1):
        raise ValueError(f"landau_tensor needs a 3-vector, got shape {g.shape}")
    g2 = (g.T * g)[0, 0]
    denom = (g2 + sp.sympify(eps) ** 2) ** sp.Rational(3, 2)
    return (g2 * sp.eye(3) - g * g.T) / denom


def metric_integrand(XA: sp.Matrix, XB: sp.Matrix, Mf, Mfp, U: sp.Matrix,
                     kappa) -> sp.Expr:
    """Integrand of (A,B):  -(kappa/2) X_A . M M' U . X_B   (pointwise in v, v')."""
    return -sp.Rational(1, 2) * kappa * Mf * Mfp * (XA.T * U * XB)[0, 0]


def difference_gradient(grad_v: sp.Matrix, grad_vp: sp.Matrix) -> sp.Matrix:
    """X = grad_v a(v) - grad_v' a(v')  (the argument of the metric bracket)."""
    return grad_v - grad_vp


ENTROPY_FAMILIES = ("boltzmann", "quadratic", "fermi-dirac")


def entropy_density(f, kind: str = "boltzmann"):
    """Scalar entropy density s(f) for S = int s(f):
    boltzmann: -f ln f; quadratic: -f^2/2; fermi-dirac: -f ln f - (1-f) ln(1-f)."""
    if kind == "boltzmann":
        return -f * sp.log(f)
    if kind == "quadratic":
        return -f ** 2 / 2
    if kind == "fermi-dirac":
        return -(f * sp.log(f) + (1 - f) * sp.log(1 - f))
    raise ValueError(f"unknown entropy family {kind!r}; choose from {ENTROPY_FAMILIES}")


def entropy_derivative(f, kind: str = "boltzmann"):
    """s'(f) = delta S / delta f (pointwise)."""
    return sp.simplify(sp.diff(entropy_density(f, kind), f))


def entropy_second_derivative(f, kind: str = "boltzmann"):
    """s''(f); the Morrison condition is M(f) s''(f) = -1."""
    return sp.simplify(sp.diff(entropy_density(f, kind), f, 2))


def discrete_entropy_gradient(grad_f, f, kind: str = "boltzmann"):
    """Discrete nodal velocity gradient of delta S / delta f.

    By the chain rule g = grad_v s'(f) = s''(f) grad_v f.  For non-polynomial
    entropy (e.g. Boltzmann -f ln f) a structure-preserving scheme should use a
    *discrete gradient* consistent with the discrete entropy functional; this
    pointwise-chain-rule value is the exact-quadrature reference and is what
    the exact-quadrature assumption in the roadmap lets one use.  For inexact
    quadrature / discrete-gradient schemes replace it by the corresponding
    difference quotient (see ``discrete_gradient_scalar``).
    """
    return entropy_second_derivative(f, kind) * grad_f


def discrete_gradient_scalar(s_fn, f_a, f_b):
    """Average-vector (AVF) discrete gradient of a scalar ``s_fn(f)``.

    Returns ``(s_fn(f_b) - s_fn(f_a)) / (f_b - f_a)``, the difference quotient
    used by discrete-gradient integrators so that the chain rule holds exactly
    across a step, with the continuous limit ``s_fn'(f_a)`` when ``f_a == f_b``.
    """
    fa, fb = sp.sympify(f_a), sp.sympify(f_b)
    if sp.simplify(fb - fa) == 0:
        h = sp.Symbol("_h")
        return sp.simplify(sp.diff(s_fn(fa + h), h).subs(h, 0))
    return sp.simplify((s_fn(fb) - s_fn(fa)) / (fb - fa))



def lie_poisson_density(f, a, b, xs, vs, mass):
    """Vlasov (Lie-Poisson) integrand  (f/m) [a,b],  [a,b] = a_x.b_v - b_x.a_v
    (arXiv:1707.01801 Eq. 44 carries f_s/m_s in this term)."""
    return f / mass * sum(sp.diff(a, x) * sp.diff(b, v) - sp.diff(b, x) * sp.diff(a, v)
                   for x, v in zip(xs, vs))


def vm_poisson_integrand(f, qm_over_eps0, q_over_m2, B, lie, dAf, dBf,
                         dAE, dBE, dAB, dBB, curl_dAE, curl_dBE, eps0inv):
    """Pointwise integrand of the single-species Vlasov-Maxwell Poisson bracket.

    All gradient arguments are 3-vectors (sympy Matrix):
      dAf, dBf = grad_v (dA/df), grad_v (dB/df);  dAE, dBE = dA/dE, dB/dE;
      dAB, dBB = dA/dB, dB/dB;   curl_dAE, curl_dBE = curl (dA/dE), curl (dB/dE);
      ``lie`` = (f/m) [dA/df, dB/df] already evaluated (see lie_poisson_density).
    Terms follow arXiv:1707.01801 Eq. 44 (one species).
    """
    t1 = lie
    t2 = qm_over_eps0 * f * ((dAf.T * dBE)[0, 0] - (dBf.T * dAE)[0, 0])
    t3 = q_over_m2 * f * (B.T * dAf.cross(dBf))[0, 0]
    t4 = eps0inv * ((curl_dAE.T * dBB)[0, 0] - (curl_dBE.T * dAB)[0, 0])
    return t1 + t2 + t3 + t4


def landau_metric_kernel(v: sp.Matrix, vp: sp.Matrix, Mf, Mfp, kappa=1, eps=0) -> sp.Matrix:
    """Kernel K(v,v') = kappa * M(f(v)) * M(f(v')) * U(v-v') for the Landau metric bracket.

    Returns a 3x3 matrix.  ``eps`` regularises the Landau tensor singularity
    (see ``landau_tensor``); nonzero eps must be recorded as an assumption.
    """
    g = v - vp
    return sp.sympify(kappa) * Mf * Mfp * landau_tensor(g, eps=eps)


def landau_X(grad_v_a, grad_vp_a):
    """Difference operator X_A = grad_v a(v) - grad_v' a(v') for the metric bracket."""
    return difference_gradient(grad_v_a, grad_vp_a)


class DiscreteLandauBracket:
    """Discrete (quadrature) Landau metric bracket.

    This makes the nonlocal double integral explicit as a weighted sum over
    velocity quadrature nodes, which is the form a DG/structure-preserving
    discretisation must realise.

        (A,B)_h = -(kappa/2) * sum_{p,q} w_p w_q  X_A(v_p,v_q)^T K(v_p,v_q) X_B(v_p,v_q)

    The discrete bracket is symmetric when K is symmetric and negative
    semidefinite when K is PSD and kappa>0.  Degeneracy holds for invariants
    whose X_A vanishes pointwise on quadrature pairs (energy/momentum/mass).
    """

    def __init__(self, v_nodes, weights, kappa=1, eps=0, name="Landau_h"):
        self.v_nodes = list(v_nodes)
        self.weights = list(weights)
        self.kappa = sp.sympify(kappa)
        self.eps = eps
        self.name = name

    def apply(self, XA_fn, XB_fn, M_fn):
        """Evaluate bracket from callables XA_fn(v,vp), XB_fn(v,vp), M_fn(v)."""
        total = sp.Integer(0)
        for i, (v, w) in enumerate(zip(self.v_nodes, self.weights)):
            for j, (vp, wp) in enumerate(zip(self.v_nodes, self.weights)):
                K = landau_metric_kernel(v, vp, M_fn(v), M_fn(vp), self.kappa, self.eps)
                XA = XA_fn(v, vp)
                XB = XB_fn(v, vp)
                total += w * wp * (XA.T * K * XB)[0, 0]
        return sp.simplify(-sp.Rational(1, 2) * total)

    def check_symmetry(self, XA_fn, XB_fn, M_fn):
        ab = self.apply(XA_fn, XB_fn, M_fn)
        ba = self.apply(XB_fn, XA_fn, M_fn)
        ok = sp.simplify(ab - ba) == 0
        return ok, ab, ba

    def check_degeneracy(self, Xinv_fn, XB_fn, M_fn):
        val = sp.simplify(self.apply(Xinv_fn, XB_fn, M_fn))
        return sp.simplify(val) == 0, val

    def matrix(self, M_fn):
        """Assemble the 3N x 3N symmetric matrix L such that

            (A,B)_h = -(1/2) G_A^T L G_B,

        where G_A is the stacked vector of nodal velocity gradients
        G_i = grad_v (dA/df)(v_i) and G_A(v_i,v_j) = G_i - G_j.

        L is a sum of rank-<=3 PSD blocks (e_i-e_j) A_ij (e_i-e_j)^T with
        A_ij = kappa w_i w_j M(f_i) M(f_j) U(v_i-v_j); hence L is PSD and the
        bracket (A,B)_h = -(1/2) G^T L G is symmetric negative semidefinite.
        """
        n = len(self.v_nodes)
        L = sp.zeros(3 * n, 3 * n)
        for i, (v, w) in enumerate(zip(self.v_nodes, self.weights)):
            for j, (vp, wp) in enumerate(zip(self.v_nodes, self.weights)):
                if i == j:
                    continue
                K = landau_metric_kernel(v, vp, M_fn(v), M_fn(vp), self.kappa, self.eps)
                A = sp.sympify(w * wp) * K
                bi, bj = 3 * i, 3 * j
                L[bi:bi + 3, bi:bi + 3] += A
                L[bi:bi + 3, bj:bj + 3] -= A
                L[bj:bj + 3, bi:bi + 3] -= A
                L[bj:bj + 3, bj:bj + 3] += A
        return L

    def check_matrix(self, M_fn, tol=1e-8):
        """Numerical structural report on the discrete bracket matrix L.

        Returns a dict of observations (NOT certified identities):
          symmetric : L == L^T
          psd       : min eigenvalue of L >= -tol (=> bracket is NSD)
          degeneracy_{mass,momentum,energy} : L @ G_invariant ~ 0
        """
        import numpy as np
        L = self.matrix(M_fn)
        Ln = np.array(L.tolist(), dtype=float)
        out = {}
        out["symmetric"] = bool(np.max(np.abs(Ln - Ln.T)) < tol * max(1.0, np.max(np.abs(Ln))))
        w = np.linalg.eigvalsh(0.5 * (Ln + Ln.T))
        out["min_eigenvalue"] = float(w.min())
        out["psd"] = bool(w.min() >= -tol * max(1.0, np.max(np.abs(w))))
        n = len(self.v_nodes)
        # Momentum: G_i = constant vector e_x => X_A = 0
        G_mom = np.zeros(3 * n)
        G_mom[0::3] = 1.0
        # Energy: G_i = v_i (grad of m|v|^2/2 in units m=1) => X_A = v_i - v_j in ker U
        G_energy = np.zeros(3 * n)
        for i, v in enumerate(self.v_nodes):
            for k in range(3):
                G_energy[3 * i + k] = float(v[k])
        # Mass: G_i = 0
        G_mass = np.zeros(3 * n)
        scale = max(1.0, np.max(np.abs(Ln)))
        for nm, G in (("mass", G_mass), ("momentum", G_mom), ("energy", G_energy)):
            out[f"degeneracy_{nm}"] = bool(
                np.linalg.norm(Ln @ G) <= tol * scale * max(1.0, np.linalg.norm(G)))
        return out
