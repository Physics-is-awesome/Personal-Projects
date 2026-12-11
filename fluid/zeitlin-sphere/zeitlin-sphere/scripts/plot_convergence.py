#!/usr/bin/env python3
"""Plot temporal / spatial / exact-solution convergence tables written by zeitlin_verify.
usage: plot_convergence.py <verification_dir> [--out figure.png]"""
import argparse, csv, os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import numpy as np
import matplotlib.pyplot as plt
import plotstyle as ps


def table(path):
    with open(path) as f:
        lines = [l for l in f if not l.startswith("#")]
    rows = list(csv.DictReader(lines))
    return rows


ap = argparse.ArgumentParser()
ap.add_argument("vdir")
ap.add_argument("--out", default=None)
a = ap.parse_args()
ps.setup()
fig, ax = plt.subplots(1, 3, figsize=(15, 4.6), constrained_layout=True)


def slope_line(axis, x, y, p, label):
    """Reference line of slope p through the last point."""
    x = np.asarray(x, float); xs = np.array([x.min(), x.max()])
    axis.loglog(xs, y[-1] * (xs / x[-1]) ** p, ":", color="gray", label=label)


for axis, fn, title in ((ax[0], "temporal_convergence.csv", "Temporal convergence (vs fine RK4 reference)"),
                        (ax[2], "reference_rossby_haurwitz.csv", "Exact solution: Rossby-Haurwitz wave")):
    rows = table(os.path.join(a.vdir, fn))
    for k, meth in enumerate(dict.fromkeys(r["method"] for r in rows)):
        r = [x for x in rows if x["method"] == meth]
        dt = np.array([float(x["dt"]) for x in r]); e = np.array([float(x["err_rel_frobenius"]) for x in r])
        axis.loglog(dt, e, "o-", label=meth)
        p = 2 if "midpoint" in meth else 4
        slope_line(axis, dt, e, p, f"slope {p}")
    axis.set(title=title, xlabel="time step h", ylabel="relative Frobenius error at T")
    axis.invert_xaxis(); axis.legend(fontsize=8)

rows = table(os.path.join(a.vdir, "spatial_convergence.csv"))
for k, dtv in enumerate(dict.fromkeys(r["dt"] for r in rows)):
    r = [x for x in rows if x["dt"] == dtv]
    n = np.array([int(x["N"]) for x in r]); e = np.array([float(x["err_l2_rel"]) for x in r])
    ax[1].loglog(n, e, "o-", label=f"RK4, dt = {float(dtv):.3g}")
slope_line(ax[1], n, e, -2, "slope -2")
ax[1].set(title="Spatial convergence (vs finest truncation)", xlabel="matrix size N = lmax+1", ylabel="relative L2 vorticity error")
ax[1].legend(fontsize=8)
out = a.out or os.path.join(a.vdir, "convergence.png")
fig.savefig(out)
print("wrote", out)
