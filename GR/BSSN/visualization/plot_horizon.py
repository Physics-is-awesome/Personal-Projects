#!/usr/bin/env python3
"""Plot apparent-horizon diagnostics from an output directory.

usage:  python3 plot_horizon.py [output_dir] [--M 1.0 --a 0.5]

Reads diagnostics.h5 (preferred) and falls back to horizon.dat. Prints a table
of (step, time, area, M_irr, J, M_H) and saves horizon.png into the selected
output directory. If --M and --a are given (the Kerr mass and spin you started
from), the plots also show the exact stationary-Kerr values. Rows where the
solve failed are masked and show up as gaps.
"""
import sys, argparse, os
import numpy as np
import h5py

p = argparse.ArgumentParser()
p.add_argument("outdir", nargs="?", default="output")
p.add_argument("--M", type=float, default=None)
p.add_argument("--a", type=float, default=None)
args = p.parse_args()

# Known diagnostics.h5 layout when the dataset has no 'columns' attribute:
# step, time, dt, alpha_min, alpha_max, phi_min, phi_max, ham_max, ham_rms,
# n_nan_metric, hz_found, hz_area, hz_m_irr, hz_j_spin, hz_m_H, hz_rmin, hz_rmax
H5_DEFAULT_COLS = [
    "step", "time", "dt", "alpha_min", "alpha_max", "phi_min", "phi_max",
    "ham_max", "ham_rms", "n_nan_metric", "hz_found", "hz_area", "hz_m_irr",
    "hz_j_spin", "hz_m_H", "hz_rmin", "hz_rmax",
]

def _load_h5(path):
    with h5py.File(path, "r") as f:
        ds = f["diagnostics"]
        data = ds[:]
        if "columns" in ds.attrs:
            cols = ds.attrs["columns"]
            cols = (cols.decode() if isinstance(cols, bytes) else cols).split()
        elif data.ndim == 2 and data.shape[1] == len(H5_DEFAULT_COLS):
            cols = list(H5_DEFAULT_COLS)
        else:
            return None, None
    return cols, data

def _load_horizon_dat(path):
    # horizon.dat header: step time found niter resid area m_irr j_spin m_H hmin hmax
    rows = []
    with open(path) as f:
        for line in f:
            line = line.strip()
            if not line or line.startswith("#"):
                continue
            parts = line.split()
            if len(parts) < 11:
                continue
            found = 1.0 if parts[2] in ("T", "1", "1.0") else 0.0
            vals = [float(parts[0]), float(parts[1]), found,
                    float(parts[5]), float(parts[6]), float(parts[7]),
                    float(parts[8]), float(parts[9]), float(parts[10])]
            rows.append(vals)
    cols = ["step", "time", "hz_found", "hz_area", "hz_m_irr", "hz_j_spin",
            "hz_m_H", "hz_rmin", "hz_rmax"]
    return cols, np.array(rows, dtype=float)

cols, data = None, None
h5_path = os.path.join(args.outdir, "diagnostics.h5")
dat_path = os.path.join(args.outdir, "horizon.dat")
if os.path.exists(h5_path):
    try:
        cols, data = _load_h5(h5_path)
    except Exception:
        cols, data = None, None
if (cols is None or data is None or "hz_area" not in cols) and os.path.exists(dat_path):
    cols, data = _load_horizon_dat(dat_path)
if cols is None or data is None or "hz_area" not in cols:
    sys.exit("no horizon diagnostics found (need diagnostics.h5 with hz_* columns or horizon.dat)")

c = lambda name: data[:, cols.index(name)]
t, step = c("time"), c("step")
area, mirr, J, MH = c("hz_area"), c("hz_m_irr"), c("hz_j_spin"), c("hz_m_H")
rmin, rmax, found = c("hz_rmin"), c("hz_rmax"), c("hz_found")
valid = (found >= 0.5) & np.isfinite(area) & np.isfinite(mirr) & np.isfinite(J) & np.isfinite(MH)
invalid_rows = np.flatnonzero(~valid)

print(f"{'step':>7} {'time':>9} {'found':>5} {'area':>12} {'M_irr':>10} {'J':>10} {'M_H':>10} {'r_min':>8}")
for i in range(len(t)):
    if valid[i]:
        print(f"{int(step[i]):7d} {t[i]:9.4f} {int(found[i]):5d} {area[i]:12.6f} "
              f"{mirr[i]:10.6f} {J[i]:10.6f} {MH[i]:10.6f} {rmin[i]:8.4f}")
    else:
        print(f"{int(step[i]):7d} {t[i]:9.4f} {int(found[i]):5d} "
              f"{'--':>12} {'--':>10} {'--':>10} {'--':>10} {'--':>8}  (horizon solve failed/rejected)")

exact = None
if args.M is not None and args.a is not None:
    M, a = args.M, args.a
    rp = M + np.sqrt(max(M * M - a * a, 0.0))
    exact = dict(area=8 * np.pi * M * rp, J=a * M, MH=M,
                 mirr=np.sqrt(8 * np.pi * M * rp / (16 * np.pi)))
    print(f"\nexact Kerr: area={exact['area']:.6f}  M_irr={exact['mirr']:.6f}  "
          f"J={exact['J']:.6f}  M_H={exact['MH']:.6f}")
    valid_rows = np.flatnonzero(valid)
    if valid_rows.size:
        j = valid_rows[-1]
        print(f"last valid: step={int(step[j])} dA/A={area[j]/exact['area']-1:+.2e}  "
              f"dJ={J[j]-exact['J']:+.2e} dM_H={MH[j]-exact['MH']:+.2e}")
    else:
        print("last valid: none")

try:
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
except ImportError:
    sys.exit("(matplotlib not installed: table printed, no plot saved)")

fig, ax = plt.subplots(2, 2, figsize=(11, 7.5), sharex=True)
panels = [
    (ax[0, 0], area, "Horizon area A", "A", exact and exact["area"]),
    (ax[0, 1], mirr, "Irreducible mass M_irr", "M_irr", exact and exact["mirr"]),
    (ax[1, 0], J, "Angular momentum J", "J", exact and exact["J"]),
    (ax[1, 1], MH, "Christodoulou mass M_H", "M_H", exact and exact["MH"]),
]
first_bad_t = t[invalid_rows[0]] if invalid_rows.size else None
for a_, y, title, ylabel, ex in panels:
    y_plot = np.where(valid, y, np.nan)
    a_.plot(t, y_plot, "o-", ms=2.5, lw=1, color="tab:blue", label="measured (AH solve)")
    if ex is not None:
        a_.axhline(ex, color="k", ls="--", lw=1.2, label=f"exact Kerr ({ylabel}={ex:.6g})")
        finite = np.isfinite(y_plot)
        if finite.any():
            # show a small margin around both data and exact value
            vals = y_plot[finite]
            lo = min(np.min(vals), ex)
            hi = max(np.max(vals), ex)
            pad = 0.05 * (hi - lo) if hi > lo else max(1e-6, abs(ex) * 0.01)
            a_.set_ylim(lo - pad, hi + pad)
    if first_bad_t is not None:
        a_.axvline(first_bad_t, color="tab:red", ls=":", lw=1.5, label="first failed/rejected solve")
        a_.axvspan(first_bad_t, t[-1], color="tab:red", alpha=0.06)
    a_.set_title(title)
    a_.set_ylabel(ylabel)
    a_.grid(alpha=0.3)
# one shared legend (avoids duplicate labels)
handles, labels = ax[0, 0].get_legend_handles_labels()
fig.legend(handles, labels, loc="upper center", ncol=3, frameon=False)
ax[1, 0].set_xlabel("coordinate time t")
ax[1, 1].set_xlabel("coordinate time t")
note = "Apparent-horizon diagnostics (gaps/shaded region = AH solve failed/rejected)"
if exact is not None:
    note += f"\nExact reference: Kerr M={args.M:g}, a={args.a:g} (stationary invariants)"
fig.suptitle(note)
fig.tight_layout(rect=[0, 0, 1, 0.93])
plot_path = os.path.join(args.outdir, "horizon.png")
fig.savefig(plot_path, dpi=150)
print(f"saved {plot_path}")
