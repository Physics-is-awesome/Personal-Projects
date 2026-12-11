#!/usr/bin/env python3
"""Bar chart of the (inclusive!) timers in <outdir>/performance.toml.
Timers are inclusive: integrator contains nonlinear_solve, which contains linear_algebra etc.
usage: plot_performance.py <outdir> [--out figure.png]"""
import argparse, os, sys, tomllib
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import matplotlib.pyplot as plt
import plotstyle as ps

ap = argparse.ArgumentParser()
ap.add_argument("outdir")
ap.add_argument("--out", default=None)
a = ap.parse_args()
ps.setup()
with open(os.path.join(a.outdir, "performance.toml"), "rb") as f:
    p = tomllib.load(f)
tm = p["timers"]
names = [k[:-2] for k in tm if k.endswith("_s") and k != "total_s"]
vals = [tm[n + "_s"] for n in names]
calls = [tm[n + "_calls"] for n in names]
order = sorted(range(len(names)), key=lambda i: vals[i])
fig, ax = plt.subplots(figsize=(7.5, 4), constrained_layout=True)
ax.barh([names[i] for i in order], [vals[i] for i in order], color=ps.OKABE_ITO[0])
for y, i in enumerate(order):
    ax.text(vals[i], y, f"  {vals[i]:.3g} s  ({calls[i]} calls)", va="center", fontsize=8)
ax.set(xlabel="wall time (s), INCLUSIVE timers: do not sum",
       title=f"N = {p['run']['matrix_dimension']}, {p['run']['steps']} steps, total {p['run']['total_runtime_s']:.3g} s")
ax.set_xlim(0, max(vals) * 1.35); ax.grid(axis="y", visible=False)
out = a.out or os.path.join(a.outdir, "performance.png")
fig.savefig(out)
print("wrote", out)
