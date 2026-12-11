#!/usr/bin/env python3
"""Plot the adaptive-time-stepping studies written by zeitlin_verify (section 5).
usage: plot_adaptive.py <verification_dir> [--out figure.png]
Panels: (a) error vs tolerance with the p/(p+1) = 2/3 reference slope, (b) work-precision (error vs total Picard
iterations: fixed IsoMP vs error control), (c) long-run Hamiltonian error, (d) step size history of the long runs."""
import argparse, csv, os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import numpy as np
import matplotlib.pyplot as plt
import plotstyle as ps


def table(path):
    with open(path) as f:
        return list(csv.DictReader(l for l in f if not l.startswith("#")))


ap = argparse.ArgumentParser()
ap.add_argument("vdir")
ap.add_argument("--out", default=None)
a = ap.parse_args()
ps.setup()
fig, ax = plt.subplots(2, 2, figsize=(11.5, 8.5), constrained_layout=True)

rows = table(os.path.join(a.vdir, "adaptive_tolerance_sweep.csv"))
for prob in dict.fromkeys(r["problem"] for r in rows):
    r = [x for x in rows if x["problem"] == prob]
    tol = np.array([float(x["tol"]) for x in r]); e = np.array([float(x["err_rel_frobenius"]) for x in r])
    ax[0, 0].loglog(tol, e, "o-", label=prob.strip())
xs = np.array([tol.min(), tol.max()])
ax[0, 0].loglog(xs, e[-1] * (xs / tol[-1]) ** (2 / 3), ":", color="gray", label="slope 2/3")
ax[0, 0].set(title="Global error vs local tolerance (step doubling, p = 2)", xlabel="rtol (atol = 0)",
             ylabel="relative Frobenius error at T")
ax[0, 0].legend(fontsize=8)

rows = table(os.path.join(a.vdir, "work_precision.csv"))
for meth in dict.fromkeys(r["method"] for r in rows):
    r = [x for x in rows if x["method"] == meth]
    ax[0, 1].loglog([float(x["nl_iterations"]) for x in r], [float(x["err_rel"]) for x in r], "o-", label=meth)
ax[0, 1].set(title="Work-precision (vortex problem)", xlabel="total Picard iterations", ylabel="relative error vs RK4 reference")
ax[0, 1].legend(fontsize=8)

colors = {"fixed": ps.OKABE_ITO[0], "error_control": ps.OKABE_ITO[1], "reversible_density": ps.OKABE_ITO[2]}
for mode, c in colors.items():
    fn = os.path.join(a.vdir, f"adaptive_history_{mode}.csv")
    if not os.path.exists(fn):
        continue
    h = table(fn)
    t = np.array([float(x["time"]) for x in h]); dt = np.array([float(x["dt_proposed"]) for x in h])
    he = np.array([float(x["hamiltonian_rel_err"]) for x in h])
    ax[1, 0].semilogy(t, ps.floor(he), color=c, label=mode, ls="--" if mode == "fixed" else "-")
    ax[1, 1].plot(t, dt, color=c, label=mode)
ax[1, 0].set(title="Hamiltonian relative error, long run (near-conserved, not exact)", xlabel="time", ylabel="|H - H$_0$| / |H$_0$|")
ax[1, 0].legend(fontsize=8)
ax[1, 1].set(title="Step size (controller proposal)", xlabel="time", ylabel="dt")
ax[1, 1].legend(fontsize=8, loc="center right")
ax[1, 1].set_ylim(bottom=0)
out = a.out or os.path.join(a.vdir, "adaptive.png")
fig.savefig(out)
print("wrote", out)
