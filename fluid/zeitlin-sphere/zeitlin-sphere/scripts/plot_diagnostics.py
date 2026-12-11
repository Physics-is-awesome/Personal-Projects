#!/usr/bin/env python3
"""Plot conserved quantities and solver behaviour from <outdir>/diagnostics.csv.
usage: plot_diagnostics.py <outdir> [--out figure.png]
Relative errors are plotted on a log axis; exact zeros are drawn at 1e-17 (floor)."""
import argparse, os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import numpy as np
import matplotlib.pyplot as plt
from zeitlin_io import read_diagnostics
import plotstyle as ps

ap = argparse.ArgumentParser()
ap.add_argument("outdir")
ap.add_argument("--out", default=None)
a = ap.parse_args()
ps.setup()
d = read_diagnostics(os.path.join(a.outdir, "diagnostics.csv"))
t = d["time"]
# adaptive run <=> the logged step size is not constant (step 0 logs dt = 0 and is excluded)
dts = d["dt"][1:]
adaptive = len(dts) > 1 and (dts.max() - dts.min()) > 1e-9 * dts.max()
fig, ax = plt.subplots(3 if adaptive else 2, 2, figsize=(11, 11 if adaptive else 7.5), constrained_layout=True)

ax[0, 0].semilogy(t, ps.floor(d["hamiltonian_rel_err"]), label="H (near-conserved, O(h$^2$))")
ax[0, 0].set(title="Hamiltonian relative error", xlabel="time", ylabel="|H - H$_0$| / |H$_0$|  (floor 1e-17)")
ax[0, 0].legend()

for k in (2, 3, 4, 6):
    key = f"casimir_{k}_rel_err"
    if key in d:
        ax[0, 1].semilogy(t, ps.floor(d[key]), label=f"Tr($\\Omega^{k}$)")
ax[0, 1].semilogy(t, ps.floor(d["eig_rel_err"]), "k--", label="spectrum (Hermitian eig.)")
ax[0, 1].set(title="Casimirs and isospectrality (round-off for IsoMP)", xlabel="time", ylabel="relative error (floor 1e-17)")
ax[0, 1].legend(ncol=2, fontsize=8)

ax[1, 0].semilogy(t, ps.floor(d["trace_err"]), label="|Tr W|")
ax[1, 0].semilogy(t, ps.floor(d["skew_hermitian_err"]), label="$\\|W+W^\\dagger\\|_F$")
ax[1, 0].set(title="Structure of W", xlabel="time", ylabel="error (floor 1e-17)")
ax[1, 0].legend()

ax[1, 1].step(t, d["nl_iterations"], where="post", label="Picard iterations / step")
ax[1, 1].set(title="Nonlinear solver", xlabel="time", ylabel="iterations")
ax2 = ax[1, 1].twinx()
ax2.semilogy(t[1:], ps.floor(d["nl_residual"][1:]), color=ps.OKABE_ITO[1], label="final residual")
ax2.set_ylabel("residual"); ax2.grid(False)
nfail = int(d["nl_failures"][-1])
ax[1, 1].set_title(f"Nonlinear solver (unconverged steps: {nfail})")
if adaptive:
    # dt column = size of the LAST step before the record; a step clipped to land on an output time
    # (output_dt > 0) or on t_final can be much smaller than the controller's choice and shows up as a dip.
    ax[2, 0].plot(t[1:], dts, ".-", ms=3)
    ax[2, 0].set(title="Step size at each record (dips = steps clipped to land on output times)", xlabel="time",
                 ylabel="dt of the last step")
    ee = d["error_estimate"][1:]
    if np.any(ee > 0):
        ax[2, 1].semilogy(t[1:], ps.floor(ee), ".", ms=3)
        ax[2, 1].axhline(1.0, color="gray", ls=":", label="accept threshold")
        ax[2, 1].set(title="Scaled error estimate of the last accepted step", xlabel="time", ylabel="err / (atol + rtol ||W||)")
        ax[2, 1].legend()
    else:
        ax[2, 1].axis("off")
        ax[2, 1].text(0.5, 0.5, "no error estimate\n(reversible_density mode controls the step density,\nnot the local error)",
                      ha="center", va="center", transform=ax[2, 1].transAxes)
    nrej = int(d["rejected_steps"][-1])
    ax[2, 0].text(0.02, 0.95, f"rejected steps: {nrej}", transform=ax[2, 0].transAxes, va="top")
out = a.out or os.path.join(a.outdir, "diagnostics.png")
fig.savefig(out)
print("wrote", out)
