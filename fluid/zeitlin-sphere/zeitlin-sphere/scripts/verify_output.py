#!/usr/bin/env python3
"""Independent check of a zeitlin output directory.

Reads snapshots (HDF5 or raw binary) and diagnostics.csv, re-derives Hamiltonian, Casimirs and
the spectrum with a from-scratch NumPy implementation (dense double-commutator Laplacian) and
compares with what the Fortran code wrote.  Exit status 0 = all checks passed.
usage: verify_output.py <output_dir> [--tol 1e-9]
"""
import argparse
import os
import sys

import numpy as np

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import zeitlin_io as zio  # noqa: E402


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("outdir")
    ap.add_argument("--tol", type=float, default=1e-9)
    args = ap.parse_args()
    diag = zio.read_diagnostics(os.path.join(args.outdir, "diagnostics.csv"))
    snaps = list(zio.read_snapshots(args.outdir))
    if not snaps:
        print("no snapshots found"); return 1
    n = snaps[0][2].shape[0]
    lapinv = zio.make_lapinv(n)
    cas_cols = [c for c in diag if c.startswith("casimir_") and not c.endswith("_rel_err")]
    ok = True
    for step, t, w, eig in snaps:
        om = -1j * w
        errs = {
            "skew-Hermitian": np.linalg.norm(w + w.conj().T),
            "traceless": abs(np.trace(w)),
            "eig vs numpy": np.max(np.abs(np.linalg.eigvalsh((om + om.conj().T) / 2) - eig)),
        }
        row = np.where(diag["step"] == step)[0]
        if len(row):
            r = row[0]
            h = zio.hamiltonian(w, lapinv)
            errs["H vs diagnostics.csv"] = abs(h - diag["hamiltonian"][r]) / abs(diag["hamiltonian"][r])
            for c in cas_cols:
                k = int(c.split("_")[1])
                ck = np.real(np.trace(np.linalg.matrix_power(om, k)))
                errs[f"{c} vs csv"] = abs(ck - diag[c][r]) / max(1.0, abs(ck))
            errs["time vs csv"] = abs(t - diag["time"][r])
        bad = {k: v for k, v in errs.items() if not v <= args.tol}
        status = "OK  " if not bad else "FAIL"
        ok &= not bad
        print(f"[{status}] step {step:6d} t={t:9.4f}  max err = {max(errs.values()):.2e}" + (f"  bad: {bad}" if bad else ""))
    # ---- physical fields: energy and enstrophy by quadrature on the output grid
    for step, t, theta, phi, om, ps in zio.read_fields(args.outdir):
        row = np.where(diag["step"] == step)[0]
        if not len(row):
            continue
        r = row[0]
        dth, dph = np.pi / len(theta), 2 * np.pi / len(phi)
        area = np.sin(theta)[:, None] * dth * dph
        e_field = -0.5 * np.sum(ps * om * area)                  # (1/2) int |grad psi|^2 = -(1/2) int psi omega
        ens_field = 0.5 * np.sum(om ** 2 * area)                 # (1/2) int omega^2 dA
        e_ref = diag["hamiltonian"][r]
        ens_ref = 2 * np.pi / n * diag["casimir_2"][r]
        mean = np.sum(om * area) / (4 * np.pi)
        errs = {"field energy vs H_N": abs(e_field - e_ref) / e_ref,
                "field enstrophy vs (2pi/N)C2": abs(ens_field - ens_ref) / ens_ref,
                "zero mean vorticity": abs(mean)}
        bad = {k: v for k, v in errs.items() if not v <= max(args.tol, 1e-6)}
        ok &= not bad
        print(f"[{'OK  ' if not bad else 'FAIL'}] fields step {step:6d}: " + ", ".join(f"{k}: {v:.1e}" for k, v in errs.items()))
    print("ALL CHECKS PASSED" if ok else "SOME CHECKS FAILED")
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
