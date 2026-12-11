#!/usr/bin/env python3
"""Fair accuracy-vs-DOF comparison for k = 1..5: for each k scan BOTH cell counts (Nq, Npc) so that the aspect ratio is optimised,
then take the lower envelope (Pareto front) of error vs total DOF.   (The earlier isotropic study fixed Npc = 2 Nq.)

Same physics as study_dof.py:  strong Landau damping, mollified VP (sigma=0.4, K=31), L=4 pi, |p|<=7, RK4 dt=0.05,
noise-free cell moments, reference = spectral Vlasov (96x768, Yoshida-4, dt=0.0125).
Both T=5 and T=10 metrics are taken from ONE run to T=10 (snapshots every 0.5).
Usage:  python3 study_pareto.py <k> [Nq list comma] [Npc list comma] [max_cells]
"""
import sys, json, os, time
import numpy as np
ROOT = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, ROOT)
from swk.core import Layout
from swk.fields import MollifiedFourierField
from swk.cells import init_cells
from sw3.reference import VPReference

A_L, k0, sigma, K = 0.5, 0.5, 0.4, 31
L = 2 * np.pi / k0
PMAX, T, DT, SNAP = 7.0, 10.0, 0.05, 10
f0 = lambda q, p: np.exp(-p**2 / 2) / np.sqrt(2 * np.pi) * (1 + A_L * np.cos(k0 * q))
cache = os.path.join(ROOT, 'results', 'eref_T10.npz')
qg = (np.arange(96) * L / 96)
if os.path.exists(cache):
    Eref = np.load(cache)['E']
else:
    ref = VPReference(f0, L, 8.0, 96, 768, sigma, K)
    Eref = [ref.E().copy()]
    for n in range(1, int(round(T / DT)) + 1):
        for _ in range(4):
            ref.step(DT / 4)
        if n % SNAP == 0:
            Eref.append(ref.E().copy())
    Eref = np.array(Eref)
    np.savez(cache, E=Eref)
nsteps = int(round(T / DT))
i5 = 10          # snapshot index of t=5

k = int(sys.argv[1])
Nqs = [int(v) for v in sys.argv[2].split(',')] if len(sys.argv) > 2 else [8, 12, 16, 24, 32]
Npcs = [int(v) for v in sys.argv[3].split(',')] if len(sys.argv) > 3 else [64, 128, 256, 512, 1024]
maxcells = int(sys.argv[4]) if len(sys.argv) > 4 else 40000
lay = Layout(k)
fld = MollifiedFourierField(L, K, sigma).bind(lay)


def rk4(f, x, dt):
    k1 = f(x); k2 = f(x + 0.5 * dt * k1); k3 = f(x + 0.5 * dt * k2); k4 = f(x + dt * k3)
    return x + dt / 6 * (k1 + 2 * k2 + 2 * k3 + k4)


out = []
fn = os.path.join(ROOT, 'results', f'pareto_k{k}.json')
if os.path.exists(fn):
    out = json.load(open(fn))['results']
done = {(r['Nq'], r['Npc']) for r in out}
for Nq in Nqs:
    for Npc in Npcs:
        if Nq * Npc > maxcells or (Nq, Npc) in done:
            continue
        t0 = time.time()
        x = init_cells(f0, L, PMAX, Nq, Npc, lay, placement='centroid')
        N = len(x)
        Eh = [fld.E_on_grid(x, lay, qg)]
        for n in range(1, nsteps + 1):
            x = rk4(lambda y: fld.rhs_J(y, lay), x, DT)
            if n % SNAP == 0:
                Eh.append(fld.E_on_grid(x, lay, qg))
        Eh = np.array(Eh)
        st = lambda m: float(np.sqrt(np.sum((Eh[:m + 1] - Eref[:m + 1])**2) / np.sum(Eref[:m + 1]**2)))
        fT = lambda m: float(np.linalg.norm(Eh[m] - Eref[m]) / np.linalg.norm(Eref[m]))
        r = dict(k=k, Nq=Nq, Npc=Npc, N=int(N), dof=int(lay.nvar * N), hq=L / Nq, hp=2 * PMAX / Npc,
                 st5=st(i5), st10=st(len(Eh) - 1), T5=fT(i5), T10=fT(len(Eh) - 1), finite=bool(np.all(np.isfinite(Eh))),
                 wall=time.time() - t0)
        out.append(r)
        print(f"k={k} {Nq:3d}x{Npc:<5d} N={N:6d} DOF={r['dof']:7d}  st5={r['st5']:.2e} T5={r['T5']:.2e}  st10={r['st10']:.2e} T10={r['T10']:.2e} [{r['wall']:.0f}s]", flush=True)
        json.dump(dict(results=out), open(fn, 'w'))
