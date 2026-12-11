#!/usr/bin/env python3
"""Plot reconstructed vorticity (and optionally streamfunction) from snapshots of fields.
usage: plot_vorticity.py <outdir> [--field omega|psi] [--out figure.png]
Fields are stored as [i_theta, j_phi] on theta_i=(i-1/2)pi/ntheta (colatitude), phi_j=2pi(j-1)/nphi."""
import argparse, os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import numpy as np
import matplotlib.pyplot as plt
from zeitlin_io import read_fields
import plotstyle as ps

ap = argparse.ArgumentParser()
ap.add_argument("outdir")
ap.add_argument("--field", choices=["omega", "psi"], default="omega")
ap.add_argument("--out", default=None)
a = ap.parse_args()
ps.setup()
frames = list(read_fields(a.outdir))
if not frames:
    raise SystemExit("no field snapshots found in " + a.outdir)
idx = np.unique(np.linspace(0, len(frames) - 1, min(len(frames), 4)).round().astype(int))
data = [f[4] if a.field == "omega" else f[5] for f in frames]
vmax = max(np.abs(data[i]).max() for i in idx)      # one common symmetric colour scale
fig, axes = plt.subplots(1, len(idx), figsize=(4.2 * len(idx), 3.4), constrained_layout=True, squeeze=False)
for ax, i in zip(axes[0], idx):
    step, time, th, ph, om, psi = frames[i]
    f = om if a.field == "omega" else psi
    lat = 90.0 - np.degrees(th)
    lon = np.degrees(ph)
    m = ax.pcolormesh(lon, lat, f, cmap="RdBu_r", vmin=-vmax, vmax=vmax, shading="auto")
    ax.set(title=f"t = {time:.3g} (step {step})", xlabel="longitude (deg)", ylabel="latitude (deg)")
    ax.grid(False)
fig.colorbar(m, ax=axes[0].tolist(), shrink=0.85, label="vorticity $\\omega$" if a.field == "omega" else "streamfunction $\\psi$")
out = a.out or os.path.join(a.outdir, f"{a.field}.png")
fig.savefig(out)
print("wrote", out)
