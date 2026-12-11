"""Noise-free initialisation: each cell of an Nqc x Npc grid -> one level-k particle with exact (Gauss-Legendre) raw moments."""
import numpy as np


def init_cells(f0, L, pmax, Nqc, Npc, lay, placement='centroid', order=10, prune=1e-9):
    hq, hp = L / Nqc, 2 * pmax / Npc
    xg, wg = np.polynomial.legendre.leggauss(order)
    qc = (np.arange(Nqc) + 0.5) * hq
    pc = -pmax + (np.arange(Npc) + 0.5) * hp
    QC, PC = np.meshgrid(qc, pc, indexing='ij')
    QC, PC = QC.ravel(), PC.ravel()
    zq = QC[:, None, None] + 0.5 * hq * xg[None, :, None] * np.ones((1, 1, order))
    zp = PC[:, None, None] + 0.5 * hp * xg[None, None, :] * np.ones((1, order, 1))
    w = (0.25 * hq * hp) * wg[None, :, None] * wg[None, None, :]
    wf = w * f0(zq, zp)
    M0 = wf.sum(axis=(1, 2))
    keep = M0 > prune * M0.max()
    QC, PC, zq, zp, wf, M0 = QC[keep], PC[keep], zq[keep], zp[keep], wf[keep], M0[keep]
    if placement == 'centroid':
        Zq, Zp = (wf * zq).sum(axis=(1, 2)) / M0, (wf * zp).sum(axis=(1, 2)) / M0
    else:
        Zq, Zp = QC, PC
    dq, dp = zq - Zq[:, None, None], zp - Zp[:, None, None]
    x = np.zeros((len(QC), lay.nvar))
    x[:, 0], x[:, 1] = Zq, Zp
    for (i, j), n in lay.idx.items():
        x[:, n] = (wf * dq**i * dp**j).sum(axis=(1, 2))
    return x
