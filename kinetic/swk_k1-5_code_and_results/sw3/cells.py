"""Deterministic (noise-free) initialisation of k-level decorated particles from a smooth f0 on a cell grid.
For each cell the exact (Gauss-Legendre) raw moments about the base point Z are computed:
   M0 = int f, M1 = int f (z-Z), M2 = int f (z-Z)(z-Z)^T.
Placement of Z:  'centroid' (best for k=1: M1=0), or centre + offset*(half cell widths)."""
import numpy as np
from .state import *


def init_cells(f0, L, pmax, Nqc, Npc, k, placement='centroid', offset=(0.0, 0.0), order=8):
    hq, hp = L / Nqc, 2 * pmax / Npc
    xg, wg = np.polynomial.legendre.leggauss(order)
    qc = (np.arange(Nqc) + 0.5) * hq
    pc = -pmax + (np.arange(Npc) + 0.5) * hp
    QC, PC = np.meshgrid(qc, pc, indexing='ij')
    QC, PC = QC.ravel(), PC.ravel()
    zq = QC[:, None, None] + 0.5 * hq * xg[None, :, None] * np.ones((1, 1, order))
    zp = PC[:, None, None] + 0.5 * hp * xg[None, None, :] * np.ones((1, order, 1))
    w = (0.25 * hq * hp) * wg[None, :, None] * wg[None, None, :]
    fv = f0(zq, zp)
    wf = w * fv
    M0 = wf.sum(axis=(1, 2))
    cq = (wf * zq).sum(axis=(1, 2)) / M0
    cp = (wf * zp).sum(axis=(1, 2)) / M0
    if placement == 'centroid':
        Zq, Zp = cq, cp
    else:
        Zq, Zp = QC + offset[0] * 0.5 * hq, PC + offset[1] * 0.5 * hp
    dq, dp = zq - Zq[:, None, None], zp - Zp[:, None, None]
    x = new_state(len(QC))
    x[:, IQ], x[:, IP], x[:, IM0] = Zq, Zp, M0
    x[:, IMQ] = (wf * dq).sum(axis=(1, 2))
    x[:, IMP] = (wf * dp).sum(axis=(1, 2))
    x[:, IA] = (wf * dq * dq).sum(axis=(1, 2))
    x[:, IB] = (wf * dq * dp).sum(axis=(1, 2))
    x[:, IC] = (wf * dp * dp).sum(axis=(1, 2))
    return project(x, k)
