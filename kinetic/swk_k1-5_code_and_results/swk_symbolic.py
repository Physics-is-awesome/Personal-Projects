#!/usr/bin/env python3
"""Exact symbolic verification of the general-k decorated-particle system (1D1V), k = 2,3,4,5.

The Poisson tensor is NOT assumed: for each k it is built from the conjectured structure-constant formula
(swk.core.Layout) and then tested against definitions that do not use it:

  G1  pullback:  D J D^T == N_{ {mu_a, mu_b} }   for all monomials mu of degree <= k       (J is a Poisson map's tensor)
  G2  rank D = nvar (J unique)
  G3  J antisymmetric;  Jacobi identity, all triples (exact, symbolic)
  G4  weak Vlasov d_t<f,xi> = <f,{xi,h}> for GENERIC xi, h of degree <= k, with xdot = J grad N_h substituted
  G5  closed moment hierarchy  mdot_ij = i sum_{a+b>=1} h_{a,b+1} m_{i-1+a,j+b}/(a!b!) - j sum h_{a+1,b} m_{i+a,j-1+b}/(a!b!)
      (moments of order >= k set to zero) == J grad N_h
  G6  rank J, kernel dimension, and explicit polynomial Casimirs (SL2 invariants of the top moment tensors)
  G7  Poisson submanifolds: k-1 level inside k level (restriction of J)
"""
import sys, itertools, random
import sympy as sp
from math import factorial

sys.path.insert(0, '/home/claude/k3dp')
from swk.core import Layout

q, p = sp.symbols('q p')
ok_all = True
t_start = __import__('time').time()


def report(name, cond):
    global ok_all
    ok_all &= bool(cond)
    print(f"  [{'PASS' if cond else 'FAIL'}] {name}", flush=True)


def run(k):
    print("=" * 78 + f"\n k = {k}\n" + "=" * 78, flush=True)
    lay = Layout(k)
    Qs, Ps = sp.symbols('Q P')
    ms = {ij: sp.Symbol(f'm{ij[0]}{ij[1]}') for ij in lay.idx}
    X = [Qs, Ps] + [ms[ij] for ij, _ in sorted(lay.idx.items(), key=lambda kv: kv[1])]
    n = len(X)
    print(f"  variables: {n}  (= 2 + k(k+1)/2 = {2 + k*(k+1)//2})", flush=True)
    report("variable count 2+k(k+1)/2", n == 2 + k * (k + 1) // 2)

    def N(xi):
        e = 0
        for (i, j), s in ms.items():
            e += s / (factorial(i) * factorial(j)) * sp.diff(xi, q, i, p, j) if (i or j) else s * xi
        return e.subs({q: Qs, p: Ps}, simultaneous=True)

    def pb(a, b):
        return sp.diff(a, q) * sp.diff(b, p) - sp.diff(a, p) * sp.diff(b, q)

    def grad(F):
        return sp.Matrix([sp.diff(F, x) for x in X])

    # ---- build J from the structure-constant formula
    J = sp.zeros(n, n)
    iQ, iP = 0, 1
    m00, m10, m01 = lay.i00, lay.i10, lay.i01
    J[iQ, m01], J[m01, iQ] = 1, -1
    J[iP, m10], J[m10, iP] = -1, 1
    J[m10, m01], J[m01, m10] = -X[m00], X[m00]
    for t, u, c, mi in lay.triples:
        J[t, u] += c * X[mi]

    # G3
    report("G3a  J^T = -J", (J + J.T) == sp.zeros(n, n))
    jac = True
    for a, b, c in itertools.combinations(range(n), 3):
        s = sum(J[a, l] * sp.diff(J[b, c], X[l]) + J[b, l] * sp.diff(J[c, a], X[l]) + J[c, l] * sp.diff(J[a, b], X[l])
                for l in range(n))
        if sp.expand(s) != 0:
            jac = False
            print("   Jacobi violated at", a, b, c, sp.expand(s))
    report(f"G3b  Jacobi identity, all {len(list(itertools.combinations(range(n),3)))} triples (symbolic, exact)", jac)

    # G1, G2
    mons = [q**a * p**b for a in range(k + 1) for b in range(k + 1) if a + b <= k]
    Nv = [N(m) for m in mons]
    D = sp.Matrix([[sp.diff(e, x) for x in X] for e in Nv])
    Nmat = sp.Matrix(len(mons), len(mons), lambda a, b: N(pb(mons[a], mons[b])))
    report(f"G1   D J D^T == N_{{mu_a,mu_b}}  ({len(mons)} monomials of degree <= {k})",
           (D * J * D.T - Nmat).applyfunc(sp.expand) == sp.zeros(len(mons), len(mons)))
    rnd = {x: sp.Rational(random.randint(1, 9), random.randint(1, 5)) for x in X}
    report(f"G2   rank D = {n} at a random point (=> J unique)", D.subs(rnd).rank() == n)

    # G4, G5 : generic xi, h of degree <= k
    degs = [(a, b) for a in range(k + 1) for b in range(k + 1) if a + b <= k]
    cx = sp.symbols(f'c0:{len(degs)}')
    gs = sp.symbols(f'g0:{len(degs)}')
    xi = sum(c * q**a * p**b for c, (a, b) in zip(cx, degs))
    h = sum(g * q**a * p**b for g, (a, b) in zip(gs, degs))
    H = N(h)
    xdot = (J * grad(H)).applyfunc(sp.expand)
    # weak Vlasov:  d/dt N_xi = N_{xi,h}  must hold for ALL xi when xdot = J grad N_h is substituted for the velocities.
    # (Uniqueness of the velocities follows from G2: the gradients dN_mu_a span the cotangent space.)
    Nxi = N(xi)
    weak = sp.expand(sum(xd * sp.diff(Nxi, x) for xd, x in zip(xdot, X)) - N(pb(xi, h)))
    resid = [sp.expand(sp.diff(weak, c)) for c in cx]
    report(f"G4   weak Vlasov d_t<f,xi> = <f,{{xi,h}}> holds identically for generic xi,h (deg<={k}) with xdot = J grad N_h "
           f"({len(resid)} coefficient identities)", all(e == 0 for e in resid))

    hj = lambda a, b: sp.diff(h, q, a, p, b).subs({q: Qs, p: Ps}, simultaneous=True)       # h_{ab} at Z
    mm = lambda a, b: ms.get((a, b), 0)                                                  # zero beyond order k-1
    xdot_ = xdot
    hier = [hj(0, 1), -hj(1, 0)]
    for ij, _ in sorted(lay.idx.items(), key=lambda kv: kv[1]):
        i, j = ij
        v = 0
        for a in range(0, k + 1):
            for b in range(0, k + 1 - a):
                if a + b < 1:
                    continue
                if i >= 1:
                    v += i * hj(a, b + 1) * mm(i - 1 + a, j + b) / (factorial(a) * factorial(b))
                if j >= 1:
                    v -= j * hj(a + 1, b) * mm(i + a, j - 1 + b) / (factorial(a) * factorial(b))
        hier.append(v)
    report("G5   closed moment hierarchy (higher moments = 0) == J grad N_h  (generic h)",
           all(sp.expand(a - b) == 0 for a, b in zip(hier, xdot)))

    # G6 rank / casimirs
    Jr = J.subs(rnd)
    rk = Jr.rank()
    print(f"   rank J = {rk}, kernel dimension = {n - rk}", flush=True)
    casimirs = [("m00", X[m00])]
    T = lambda tot, j: ms[(tot - j, j)]
    if k == 4:
        a0, a1, a2, a3 = [T(3, j) for j in range(4)]
        casimirs.append(("disc(cubic)", a0**2 * a3**2 - 6 * a0 * a1 * a2 * a3 + 4 * a0 * a2**3 + 4 * a1**3 * a3 - 3 * a1**2 * a2**2))
    if k == 5:
        a0, a1, a2, a3, a4 = [T(4, j) for j in range(5)]
        casimirs.append(("I(quartic)=a0a4-4a1a3+3a2^2", a0 * a4 - 4 * a1 * a3 + 3 * a2**2))
        casimirs.append(("J(quartic)=det catalecticant", a0 * a2 * a4 + 2 * a1 * a2 * a3 - a2**3 - a0 * a3**2 - a1**2 * a4))
    if k == 3:
        casimirs.append(("det M2 = m20 m02 - m11^2", ms[(2, 0)] * ms[(0, 2)] - ms[(1, 1)]**2))
    for nm, c in casimirs:
        report(f"G6   Casimir  {nm}:  J grad = 0", (J * grad(c)).applyfunc(sp.expand) == sp.zeros(n, 1))
    report(f"G6   #Casimirs found ({len(casimirs)}) == kernel dimension ({n - rk})  (no others at generic points)", len(casimirs) == n - rk)
    if k >= 3:
        # det M2 stops being a Casimir once cubic moments exist
        dm2 = ms[(2, 0)] * ms[(0, 2)] - ms[(1, 1)]**2
        isc = (J * grad(dm2)).applyfunc(sp.expand) == sp.zeros(n, 1)
        print(f"   (det M2 is a Casimir at this k: {isc})", flush=True)

    # G7 Poisson submanifold k-1 ⊂ k
    if k >= 3:
        low = Layout(k - 1)
        sub = {ms[ij]: 0 for ij in lay.idx if ij not in low.idx}
        Jred = J.subs(sub)
        keep = [i for i, nm in enumerate(lay.names) if nm in low.names]
        Jlow = sp.zeros(low.nvar, low.nvar)
        for t, u, c, mi in low.triples:
            Jlow[t, u] += c * sp.Symbol(low.names[mi])
        Jlow[0, low.i01], Jlow[low.i01, 0] = 1, -1
        Jlow[1, low.i10], Jlow[low.i10, 1] = -1, 1
        Jlow[low.i10, low.i01], Jlow[low.i01, low.i10] = -sp.Symbol('m00'), sp.Symbol('m00')
        Jred_sub = Jred.extract(keep, keep)
        full_zero = all(sp.expand(Jred[i, j]) == 0 for i in range(n) for j in range(n)
                        if (i not in keep) or (j not in keep))
        report(f"G7   level-{k-1} is a Poisson submanifold of level {k}: J|_(top moments=0) block-decouples and equals J_{k-1}",
               full_zero and (Jred_sub - Jlow).applyfunc(sp.expand) == sp.zeros(low.nvar, low.nvar))
    print(f"   [{__import__('time').time()-t_start:.0f}s elapsed]", flush=True)


random.seed(1)
for k in (2, 3, 4, 5):
    run(k)
print("\nALL CHECKS PASSED" if ok_all else "\nSOME CHECKS FAILED")
raise SystemExit(0 if ok_all else 1)
