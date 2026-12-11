#!/usr/bin/env python3
"""Anisotropic-cell study: does the Nq:Np = 1:2 aspect ratio of study_dof.py bias the k=1 vs k=3 comparison?
Same physics, reference and metrics as study_dof.py (T=10); only the cell aspect ratio is varied.
Usage: python3 study_aniso.py <T>"""
import sys, json, os, time
import numpy as np
ROOT = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, ROOT)
from sw3.state import *
from sw3.hamiltonian import MollifiedFourierField
from sw3.rhs import rhs_hamiltonian
from sw3.integrators import rk4_step
from sw3.cells import init_cells
from sw3.reference import VPReference

A_L, k0, sigma, K = 0.5, 0.5, 0.4, 31
L = 2 * np.pi / k0
PMAX = 7.0
T = float(sys.argv[1]) if len(sys.argv) > 1 else 10.0
DT, SNAP = 0.05, 10
f0 = lambda q, p: np.exp(-p**2 / 2) / np.sqrt(2 * np.pi) * (1 + A_L * np.cos(k0 * q))
fld = MollifiedFourierField(L, K, sigma)
ref = VPReference(f0, L, 8.0, 96, 768, sigma, K)
qg = ref.q.copy()
nsteps = int(round(T / DT))
Eref = [ref.E().copy()]
for n in range(1, nsteps + 1):
    for _ in range(4):
        ref.step(DT / 4)
    if n % SNAP == 0:
        Eref.append(ref.E().copy())
Eref = np.array(Eref)
print("reference done", flush=True)


def run(k, Nq, Npc):
    x = init_cells(f0, L, PMAX, Nq, Npc, k, placement='centroid')
    x = x[x[:, IM0] > 1e-9 * x[:, IM0].max()]
    N = len(x)
    Eh = [fld.E_on_grid(x, qg)]
    for n in range(1, nsteps + 1):
        x = rk4_step(lambda y: rhs_hamiltonian(y, fld), x, DT)
        if n % SNAP == 0:
            Eh.append(fld.E_on_grid(x, qg))
    Eh = np.array(Eh)
    return dict(k=k, Nq=Nq, Npc=Npc, N=int(N), dof=int(VARS_PER_PARTICLE[k] * N),
                errE_st=float(np.sqrt(np.sum((Eh - Eref)**2) / np.sum(Eref**2))),
                errE_T=float(np.linalg.norm(Eh[-1] - Eref[-1]) / np.linalg.norm(Eref[-1])),
                hq=L / Nq, hp=2 * PMAX / Npc)


out = []
for k in (1, 3):
    for Nq in (12, 16, 24, 32):
        for Npc in (32, 64, 128, 256, 512):
            if k == 3 and Nq * Npc > 12000:
                continue
            if k == 1 and Nq * Npc > 12000 * 2:
                continue
            t0 = time.time()
            r = run(k, Nq, Npc)
            out.append(r)
            print(f"k={k} {Nq:3d}x{Npc:<4d} hq/hp={r['hq']/r['hp']:5.1f} DOF={r['dof']:7d} errE_st={r['errE_st']:.2e} errE_T={r['errE_T']:.2e} [{time.time()-t0:.0f}s]", flush=True)
            json.dump(dict(T=T, results=out), open(os.path.join(ROOT, 'results', f'study_aniso_T{int(T)}.json'), 'w'))
