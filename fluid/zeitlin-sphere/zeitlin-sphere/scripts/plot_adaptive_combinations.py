#!/usr/bin/env python3
"""Plot results of the estimator x controller combination sweep.
usage: plot_adaptive_combinations.py <combinations_dir> [--out figure.png]
Reads results.csv and per-run diagnostics.csv files under <combinations_dir>/<estimator>__<controller>/.
"""
import argparse, csv, os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import numpy as np
import matplotlib.pyplot as plt
import plotstyle as ps


def read_csv(path):
    with open(path) as f:
        return list(csv.DictReader(f))


ap = argparse.ArgumentParser()
ap.add_argument("cdir", help="directory containing results.csv and per-combo subdirs")
ap.add_argument("--out", default=None)
a = ap.parse_args()
ps.setup()

rows = read_csv(os.path.join(a.cdir, "results.csv"))
ok = [r for r in rows if r["status"].startswith("ok")]
if not ok:
    print("no successful combinations found in", a.cdir)
    sys.exit(1)

estimators = list(dict.fromkeys(r["estimator"] for r in ok))
controllers = list(dict.fromkeys(r["controller"] for r in ok))

# enrich from diagnostics.csv when summary fields are missing
for r in ok:
    tag = r["estimator"] + "__" + r["controller"]
    dpath = os.path.join(a.cdir, tag, "diagnostics.csv")
    if os.path.exists(dpath):
        d = read_csv(dpath)
        if d:
            r["_max_h"] = max(abs(float(x["hamiltonian_rel_err"])) for x in d)
            r["_max_eig"] = max(abs(float(x["eig_max_abs_err"])) for x in d)
            dts = [float(x["dt"]) for x in d if float(x["dt"]) > 0]
            r["_dt_min"] = min(dts) if dts else float("nan")
            r["_dt_max"] = max(dts) if dts else float("nan")
            r["_steps"] = int(d[-1]["step"])
        r["_diag"] = dpath
    else:
        r["_max_h"] = float(r["max_h_rel_err"]) if r.get("max_h_rel_err") else float("nan")
        r["_max_eig"] = float(r["max_eig_err"]) if r.get("max_eig_err") else float("nan")
        r["_dt_min"] = float(r["dt_min"]) if r.get("dt_min") else float("nan")
        r["_dt_max"] = float(r["dt_max"]) if r.get("dt_max") else float("nan")
        r["_steps"] = int(r["steps"]) if r.get("steps") else 0

fig, ax = plt.subplots(2, 2, figsize=(13, 9), constrained_layout=True)

# (a) step counts per combo
x = np.arange(len(controllers))
width = 0.8 / max(len(estimators), 1)
for i, est in enumerate(estimators):
    ys = []
    for ctrl in controllers:
        m = [r for r in ok if r["estimator"] == est and r["controller"] == ctrl]
        ys.append(m[0]["_steps"] if m else 0)
    ax[0, 0].bar(x + i * width, ys, width, label=est)
ax[0, 0].set_xticks(x + width * (len(estimators) - 1) / 2)
ax[0, 0].set_xticklabels(controllers, rotation=20)
ax[0, 0].set_ylabel("accepted steps")
ax[0, 0].set_title("Work (accepted steps) per combination")
ax[0, 0].legend(fontsize=7)

# (b) max Hamiltonian relative error
for i, est in enumerate(estimators):
    ys = []
    for ctrl in controllers:
        m = [r for r in ok if r["estimator"] == est and r["controller"] == ctrl]
        ys.append(m[0]["_max_h"] if m else np.nan)
    ax[0, 1].bar(x + i * width, ys, width, label=est)
ax[0, 1].set_xticks(x + width * (len(estimators) - 1) / 2)
ax[0, 1].set_xticklabels(controllers, rotation=20)
ax[0, 1].set_yscale("log")
ax[0, 1].set_ylabel("max |H-H0|/|H0|")
ax[0, 1].set_title("Hamiltonian error (near-conserved)")
ax[0, 1].legend(fontsize=7)

# (c) max eigenvalue error (isospectrality)
for i, est in enumerate(estimators):
    ys = []
    for ctrl in controllers:
        m = [r for r in ok if r["estimator"] == est and r["controller"] == ctrl]
        ys.append(max(m[0]["_max_eig"], 1e-16) if m else np.nan)
    ax[1, 0].bar(x + i * width, ys, width, label=est)
ax[1, 0].set_xticks(x + width * (len(estimators) - 1) / 2)
ax[1, 0].set_xticklabels(controllers, rotation=20)
ax[1, 0].set_yscale("log")
ax[1, 0].set_ylabel("max eigenvalue abs error")
ax[1, 0].set_title("Spectrum preservation (should be round-off)")
ax[1, 0].legend(fontsize=7)

# (d) dt history for each successful combo
for r in ok:
    tag = r["estimator"] + "__" + r["controller"]
    dpath = os.path.join(a.cdir, tag, "diagnostics.csv")
    if not os.path.exists(dpath):
        continue
    d = read_csv(dpath)
    t = np.array([float(x["time"]) for x in d])
    dt = np.array([float(x["dt"]) for x in d])
    ax[1, 1].plot(t, dt, label=tag, linewidth=1)
ax[1, 1].set_xlabel("time")
ax[1, 1].set_ylabel("dt (last accepted step)")
ax[1, 1].set_title("Step-size history")
ax[1, 1].legend(fontsize=5, ncol=2, loc="best")

# annotate failures
failed = [r for r in rows if not r["status"].startswith("ok")]
if failed:
    names = ", ".join(sorted(set(r["estimator"] for r in failed)))
    fig.text(0.5, 0.01, f"Not implemented (config-rejected): {names}", ha="center", fontsize=9, color="gray")

out = a.out or os.path.join(a.cdir, "adaptive_combinations.png")
fig.savefig(out, dpi=150)
print("wrote", out)
