"""Readers for zeitlin output (HDF5 or the raw-binary fallback) and an independent
reimplementation of the model's conventions in NumPy (used to cross-check the Fortran code).

Conventions (docs/CONVENTIONS.md): N = lmax+1 = 2j+1; W in su(N) (skew-Hermitian, traceless);
Omega = -iW Hermitian; Delta_N W = -sum_a [L_a,[L_a,W]]; H_N = -(2 pi/N) Re Tr(B^dag W), B = Delta_N^{-1} W;
C_k = Tr(Omega^k).
"""
import csv
import glob
import os
import re

import numpy as np


def read_diagnostics(path):
    """Return dict column -> numpy array."""
    with open(path) as f:
        rd = csv.reader(f)
        head = next(rd)
        rows = [r for r in rd if r]
    arr = np.array(rows, dtype=float)
    return {h: arr[:, i] for i, h in enumerate(head)}


def read_snapshots(outdir):
    """Yield (step, time, W, eigenvalues) for every snapshot in an output directory."""
    h5 = os.path.join(outdir, "snapshots.h5")
    if os.path.exists(h5):
        import h5py
        with h5py.File(h5, "r") as f:
            for name in sorted(f["snapshots"]):
                g = f["snapshots"][name]
                d = g["W"][...]
                w = d[..., 0] + 1j * d[..., 1]
                yield int(np.ravel(g.attrs["step"])[0]), float(np.ravel(g.attrs["time"])[0]), w, g["eigenvalues"][...]
    else:
        for binf in sorted(glob.glob(os.path.join(outdir, "snapshots", "snapshot_*.bin"))):
            meta = {}
            eig = []
            with open(binf[:-4] + ".meta") as f:
                in_eig = False
                for line in f:
                    if line.startswith("eigenvalues"):
                        in_eig = True
                        continue
                    if in_eig:
                        eig.append(float(line))
                    elif "=" in line:
                        k, v = line.split("=", 1)
                        meta[k.strip()] = v.strip()
            n = int(meta["N"])
            w = np.fromfile(binf, dtype="<c16").reshape(n, n, order="F")
            yield int(meta["step"]), float(meta["time"]), w, np.array(eig)


def _count_comment_lines(fn):
    n = 0
    with open(fn) as f:
        for line in f:
            if not line.startswith("#"):
                break
            n += 1
    return n


def read_fields(outdir):
    """Yield (step, time, theta, phi, omega, psi); omega[i_theta, j_phi]."""
    h5 = os.path.join(outdir, "fields.h5")
    if os.path.exists(h5):
        import h5py
        with h5py.File(h5, "r") as f:
            theta, phi = f["theta"][...], f["phi"][...]
            for name in sorted(f["fields"]):
                g = f["fields"][name]
                yield int(np.ravel(g.attrs["step"])[0]), float(np.ravel(g.attrs["time"])[0]), theta, phi, g["omega"][...], g["psi"][...]
    else:
        for fn in sorted(glob.glob(os.path.join(outdir, "fields_*.csv"))):
            with open(fn) as f:
                first = f.readline()
                step = int(re.search(r"step=(\d+)", first).group(1))
                time = float(re.search(r"time=\s*([-+0-9.eE]+)", first).group(1))
                # skip all comment lines explicitly: numpy's names=True would take the first '#' line as header
                header = None
                for line in f:
                    if not line.startswith("#"):
                        header = [h.strip() for h in line.split(",")]
                        break
            if header is None:
                raise ValueError(f"{fn}: no header line found")
            rows = np.genfromtxt(fn, delimiter=",", comments="#", skip_header=_count_comment_lines(fn) + 1)
            data = {h: rows[:, i] for i, h in enumerate(header)}
            th = np.unique(data["theta"])
            ph = np.unique(data["phi"])
            om = data["omega"].reshape(len(th), len(ph))
            ps = data["psi"].reshape(len(th), len(ph))
            yield step, time, th, ph, om, ps


# ---------------------------------------------------------------- independent model implementation
def spin_matrices(n):
    j = (n - 1) / 2.0
    s = -j + np.arange(n)
    lz = np.diag(s).astype(complex)
    lp = np.zeros((n, n), complex)
    for k in range(n - 1):                      # (L+)_{k+1,k} = sqrt(j(j+1) - s(s+1)), s = -j + k
        sk = s[k]
        lp[k + 1, k] = np.sqrt(j * (j + 1) - sk * (sk + 1))
    lm = lp.conj().T
    return (lp + lm) / 2, (lp - lm) / (2j), lz


def laplacian_operator(n):
    """Dense N^2 x N^2 matrix of Delta_N on vec(W) (column-major vec)."""
    lx, ly, lz = spin_matrices(n)
    eye = np.eye(n)
    op = np.zeros((n * n, n * n), complex)
    for a in (lx, ly, lz):
        ad = np.kron(eye, a) - np.kron(a.T, eye)       # vec(AW - WA) = (I (x) A - A^T (x) I) vec(W)
        op -= ad @ ad
    return op


def hamiltonian(w, lapinv_apply):
    n = w.shape[0]
    b = lapinv_apply(w)
    return float(-(2 * np.pi / n) * np.real(np.sum(np.conj(b) * w)))


def make_lapinv(n):
    """Return a function W -> Delta_N^{-1} W (identity component discarded) using a dense pseudo-inverse."""
    op = laplacian_operator(n)
    w_, v_ = np.linalg.eigh((op + op.conj().T) / 2)    # Delta_N is Hermitian (negative semidefinite)
    keep = np.abs(w_) > 1e-8
    inv = (v_[:, keep] / w_[keep]) @ v_[:, keep].conj().T

    def apply(w):
        return (inv @ w.reshape(-1, order="F")).reshape(w.shape, order="F")
    return apply
