#!/usr/bin/env python3
"""Numerical validation of the general-k (k=1..5) decorated-particle code, written BEFORE using it in any study.

 N1  two RHS routes agree (J grad H  vs  weak-Vlasov jets), external + self-consistent field, m != 1, k=1..5
 N2  harmonic oscillator: ODE vs EXACT moment transformation  m'_ij = int (A z)^i...  (pure linear algebra, no ODE theory)
 N3  finite Gaussian cluster pushed by exact characteristics (quartic potential): decorated ODE vs true moments/weak averages;
     predicted rates for a SYMMETRIC cluster:  k=1,2 -> eps^2 ; k=3,4 -> eps^4 ; k=5 -> eps^6
 N4  conservation laws along the flow: M0, momentum, SL2 Casimirs (k=3 det M2; k=4 cubic discriminant; k=5 quartic I, J)
 N5  regression: k=3 reproduces the sw3 package
"""
import sys, json
import numpy as np
from math import factorial
from scipy.integrate import solve_ivp

sys.path.insert(0, '/home/claude/k3dp')
from swk.core import Layout, apply_J, J_matrix
from swk.fields import harmonic, quartic, MollifiedFourierField
from swk.cells import init_cells

rng = np.random.default_rng(11)
okall = True


def check(name, val, tol):
    global okall
    good = bool(val < tol)
    okall &= good
    print(f"[{'PASS' if good else 'FAIL'}] {name}: {val:.3e}  (tol {tol:.0e})", flush=True)


def rand_state(lay, n):
    x = np.zeros((n, lay.nvar))
    x[:, 0], x[:, 1] = rng.normal(size=n), rng.normal(size=n)
    x[:, lay.i00] = rng.uniform(0.5, 2, n)
    for (i, j), idx in lay.idx.items():
        if i + j >= 1:
            x[:, idx] = 0.3**(i + j) * rng.normal(size=n)
    return x


# --------------------------------------------------------------------------------- N1
print("---- N1: two independent RHS routes, k=1..5")
L = 4 * np.pi
for k in range(1, 6):
    lay = Layout(k)
    x = rand_state(lay, 40)
    for nm, mod in (("harmonic m=1.3", harmonic(1.3, 0.7)), ("quartic m=1.3", quartic(1.3, 0.7, 0.2)),
                    ("Fourier m=2.5", MollifiedFourierField(L, 31, 0.4, m=2.5).bind(lay))):
        if k == 1:
            # k=1: Qdot = P/m, Pdot = -phi'(Q) from both routes (weak route has no moments)
            r1, r2 = mod.rhs_J(x, lay), mod.rhs_weak(x, lay)
        else:
            r1, r2 = mod.rhs_J(x, lay), mod.rhs_weak(x, lay)
        check(f"N1  k={k} {nm}: |J grad H - weak|", np.max(np.abs(r1 - r2)) / max(1, np.max(np.abs(r1))), 1e-12)

print("---- N1b: finite-difference check of the analytic gradient (k=4,5, Fourier field)")
for k in (4, 5):
    lay = Layout(k)
    fld = MollifiedFourierField(L, 31, 0.4).bind(lay)
    x = rand_state(lay, 4)
    g = fld.grad(x, lay)
    fd = np.zeros_like(g)
    h = 1e-6
    for i in range(4):
        for j in range(lay.nvar):
            xp, xm = x.copy(), x.copy()
            xp[i, j] += h; xm[i, j] -= h
            fd[i, j] = (fld.energy(xp, lay) - fld.energy(xm, lay)) / (2 * h)
    check(f"N1b k={k} |grad - FD|/|grad|", np.max(np.abs(g - fd)) / np.max(np.abs(g)), 1e-6)

print("---- N1c: finite-difference Jacobiator of J_matrix (independent of SymPy), k=1..5")
for k in range(2, 6):
    lay = Layout(k)
    worst = 0
    for _ in range(10):
        x1 = rng.normal(size=lay.nvar)
        J = J_matrix(x1, lay)
        dJ = np.zeros((lay.nvar,) * 3)
        for l in range(lay.nvar):
            xp, xm = x1.copy(), x1.copy(); xp[l] += 1e-5; xm[l] -= 1e-5
            dJ[l] = (J_matrix(xp, lay) - J_matrix(xm, lay)) / 2e-5
        T = np.einsum('il,ljk->ijk', J, dJ)
        worst = max(worst, np.abs(T + np.einsum('ijk->jki', T) + np.einsum('ijk->kij', T)).max())
    check(f"N1c k={k} max|Jacobiator|", worst, 1e-8)


# --------------------------------------------------------------------------------- N2
def linear_push_moments(Amat, mom, lay):
    """exact moments of the linearly transformed distribution: (u',v') = A (u,v):  m'_ij = int (a11 u+a12 v)^i (a21 u+a22 v)^j"""
    out = {}
    for (i, j) in lay.idx:
        tot = 0.0
        # expand (a11 u + a12 v)^i (a21 u + a22 v)^j into monomials u^r v^s
        poly = {(0, 0): 1.0}
        for _ in range(i):
            new = {}
            for (r, s), c in poly.items():
                new[(r + 1, s)] = new.get((r + 1, s), 0) + c * Amat[0, 0]
                new[(r, s + 1)] = new.get((r, s + 1), 0) + c * Amat[0, 1]
            poly = new
        for _ in range(j):
            new = {}
            for (r, s), c in poly.items():
                new[(r + 1, s)] = new.get((r + 1, s), 0) + c * Amat[1, 0]
                new[(r, s + 1)] = new.get((r, s + 1), 0) + c * Amat[1, 1]
            poly = new
        for (r, s), c in poly.items():
            tot += c * mom[(r, s)]
        out[(i, j)] = tot
    return out


print("---- N2: harmonic oscillator, ODE vs exact linear transformation of ALL moments, k=1..5, T=7")
m, om, T = 1.3, 0.7, 7.0
mod = harmonic(m, om)
for k in range(1, 6):
    lay = Layout(k)
    x0 = rand_state(lay, 1)
    sol = solve_ivp(lambda t, y: mod.rhs_J(y.reshape(1, -1), lay).ravel(), (0, T), x0[0], method='DOP853', rtol=1e-13, atol=1e-14)
    xT = sol.y[:, -1]
    c, s = np.cos(om * T), np.sin(om * T)
    Am = np.array([[c, s / (m * om)], [-m * om * s, c]])
    Z = Am @ x0[0, :2]
    mom = {ij: x0[0, n] for ij, n in lay.idx.items()}
    mom_all = {(r, s_): mom.get((r, s_), 0.0) for r in range(k + 1) for s_ in range(k + 1)}
    mT = linear_push_moments(Am, mom_all, lay)
    ref = np.zeros(lay.nvar); ref[:2] = Z
    for ij, n in lay.idx.items():
        ref[n] = mT[ij]
    check(f"N2  k={k}: max |ODE - exact linear pushforward|", np.max(np.abs(xT - ref)), 1e-10)

# --------------------------------------------------------------------------------- N3
print("---- N3: finite symmetric Gaussian cluster, quartic potential, T=6 (exact characteristics = independent truth)")
m_, om_, al_ = 1.0, 1.0, 0.3
modq = quartic(m_, om_, al_)
n = 28
xi_, wi = np.polynomial.hermite_e.hermegauss(n)
wi = wi / np.sqrt(2 * np.pi)
XI, XJ = np.meshgrid(xi_, xi_, indexing='ij')
W2 = np.outer(wi, wi).ravel()
Zc0 = np.array([0.8, 0.0])
al_t, be_t = 0.9, 0.4
dfact = lambda n_: 1.0 if n_ <= 0 else float(np.prod(np.arange(n_, 0, -2)))          # n!! with (-1)!!=1


def push_points(pts, T):
    N = pts.shape[0]
    f = lambda t, y: np.concatenate([y[N:] / m_, -(m_ * om_**2 * y[:N] + 4 * al_ * y[:N]**3)])
    s = solve_ivp(f, (0, T), np.concatenate([pts[:, 0], pts[:, 1]]), method='DOP853', rtol=1e-13, atol=1e-14)
    y = s.y[:, -1]
    return np.stack([y[:N], y[N:]], axis=1)


def weak_pair(xv, lay):
    th = al_t * xv[0] + be_t * xv[1]
    return sum(xv[nn] / (factorial(i) * factorial(j)) * al_t**i * be_t**j * np.cos(th + (i + j) * np.pi / 2)
               for (i, j), nn in lay.idx.items())


Tf = 6.0
epss = (0.2, 0.14, 0.1, 0.07, 0.05)
tab = {k: [] for k in range(1, 6)}
mom_tab = {k: [] for k in range(1, 6)}
for eps in epss:
    pts = np.stack([Zc0[0] + eps * XI.ravel(), Zc0[1] + eps * XJ.ravel()], axis=1)
    img = push_points(np.vstack([Zc0[None, :], pts]), Tf)
    Zt, pT = img[0], img[1:]
    d = pT - Zt[None, :]
    truth_weak = np.sum(W2 * np.cos(al_t * pT[:, 0] + be_t * pT[:, 1]))
    for k in range(1, 6):
        lay = Layout(k)
        x0 = np.zeros((1, lay.nvar)); x0[0, :2] = Zc0; x0[0, lay.i00] = 1.0
        for (i, j), nn in lay.idx.items():
            if i + j >= 1:
                x0[0, nn] = (eps**(i + j) * dfact(i - 1) * dfact(j - 1)) if (i % 2 == 0 and j % 2 == 0) else 0.0
        sol = solve_ivp(lambda t, y: modq.rhs_J(y.reshape(1, -1), lay).ravel(), (0, Tf), x0[0], method='DOP853', rtol=1e-13, atol=1e-15)
        xT = sol.y[:, -1]
        ew = abs(weak_pair(xT, lay) - truth_weak)
        em = 0.0
        for (i, j), nn in lay.idx.items():
            if i + j >= 1:
                tm = np.sum(W2 * d[:, 0]**i * d[:, 1]**j)
                em = max(em, abs(xT[nn] - tm))
        tab[k].append(ew); mom_tab[k].append(em)
rate = lambda v: np.polyfit(np.log(epss), np.log(v), 1)[0]
print("   eps          " + "  ".join(f"{e:9.3f}" for e in epss) + "   fitted rate")
rates = {}
for k in range(1, 6):
    rates[k] = rate(tab[k])
    print(f"   weak err k={k} " + "  ".join(f"{v:9.2e}" for v in tab[k]) + f"   eps^{rates[k]:.2f}")
for k in range(2, 6):
    print(f"   max moment err k={k} " + "  ".join(f"{v:9.2e}" for v in mom_tab[k]) + f"   eps^{rate(mom_tab[k]):.2f}")
pred = {1: 2, 2: 2, 3: 4, 4: 4, 5: 6}
for k in range(1, 6):
    good = abs(rates[k] - pred[k]) < 0.5
    okall &= good
    print(f"[{'PASS' if good else 'FAIL'}] N3  k={k}: weak-average error rate {rates[k]:.2f}, predicted {pred[k]} (symmetric cluster)")

# --------------------------------------------------------------------------------- N4
print("---- N4: conservation along a self-consistent run (cells 16x64, T=4, RK4 dt=0.025)")
from swk.fields import MollifiedFourierField as MFF
f0 = lambda q, p: np.exp(-p**2 / 2) / np.sqrt(2 * np.pi) * (1 + 0.5 * np.cos(0.5 * q))


def rk4(f, x, dt):
    k1 = f(x); k2 = f(x + 0.5 * dt * k1); k3 = f(x + 0.5 * dt * k2); k4 = f(x + dt * k3)
    return x + dt / 6 * (k1 + 2 * k2 + 2 * k3 + k4)


def casimirs(x, lay):
    k = lay.k
    out = {}
    if k == 3:
        out['detM2'] = x[:, lay.idx[(2, 0)]] * x[:, lay.idx[(0, 2)]] - x[:, lay.idx[(1, 1)]]**2
    if k == 4:
        a0, a1, a2, a3 = [x[:, lay.idx[(3 - j, j)]] for j in range(4)]
        out['disc3'] = a0**2 * a3**2 - 6 * a0 * a1 * a2 * a3 + 4 * a0 * a2**3 + 4 * a1**3 * a3 - 3 * a1**2 * a2**2
    if k == 5:
        a0, a1, a2, a3, a4 = [x[:, lay.idx[(4 - j, j)]] for j in range(5)]
        out['I4'] = a0 * a4 - 4 * a1 * a3 + 3 * a2**2
        out['J4'] = a0 * a2 * a4 + 2 * a1 * a2 * a3 - a2**3 - a0 * a3**2 - a1**2 * a4
    return out


for k in (3, 4, 5):
    lay = Layout(k)
    fld = MFF(L, 31, 0.4).bind(lay)
    x0 = init_cells(f0, L, 6.5, 16, 64, lay)
    x = x0.copy()
    H0, P0 = fld.energy(x0, lay), np.sum(x0[:, lay.i00] * x0[:, 1] + x0[:, lay.i01])
    c0 = casimirs(x0, lay)
    drift = {nm: 0.0 for nm in c0}
    dH = dP = dM = 0.0
    for step in range(1, 161):
        x = rk4(lambda y: fld.rhs_J(y, lay), x, 0.025)
        if step % 20 == 0:
            dH = max(dH, abs(fld.energy(x, lay) - H0) / abs(H0))
            dP = max(dP, abs(np.sum(x[:, lay.i00] * x[:, 1] + x[:, lay.i01]) - P0))
            dM = max(dM, abs(x[:, lay.i00].sum() - x0[:, lay.i00].sum()))
            cc = casimirs(x, lay)
            for nm in cc:
                drift[nm] = max(drift[nm], np.max(np.abs(cc[nm] - c0[nm])) / np.max(np.abs(c0[nm])))
    print(f"   k={k}: {len(x)} particles, dH/H {dH:.2e}, dP {dP:.1e}, dM0 {dM:.1e}, Casimir relative drifts " +
          ", ".join(f"{nm}: {v:.1e}" for nm, v in drift.items()))
    check(f"N4  k={k} mass drift", dM, 1e-13)
    check(f"N4  k={k} momentum drift", dP, 1e-12)
    check(f"N4  k={k} energy drift (RK4, small dt)", dH, 1e-6)
    for nm, v in drift.items():
        check(f"N4  k={k} Casimir {nm} relative drift (RK4 approximate)", v, 1e-4)

# --------------------------------------------------------------------------------- N5
print("---- N5: regression, k=3 against the original sw3 package (same cells, same field)")
import sw3.hamiltonian as h3, sw3.rhs as r3
from sw3.cells import init_cells as ic3
lay = Layout(3)
x3 = ic3(f0, L, 6.5, 10, 20, 3, placement='offset', offset=(0.3, -0.2))
fa = h3.MollifiedFourierField(L, 31, 0.4)
fb = MFF(L, 31, 0.4).bind(lay)
check("N5  rhs  |sw3 - swk|", np.max(np.abs(r3.rhs_hamiltonian(x3, fa) - fb.rhs_J(x3, lay))), 1e-13)
check("N5  energy |sw3 - swk|", abs(fa.energy(x3) - fb.energy(x3, lay)), 1e-12)

print("\nALL swk TESTS PASSED" if okall else "\nSOME swk TESTS FAILED")
