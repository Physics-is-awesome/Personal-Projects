"""Shared plotting style: Okabe-Ito colour-blind-safe palette, log-axis helpers."""
import numpy as np
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

OKABE_ITO = ["#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#000000"]
LOG_FLOOR = 1e-17   # values <= 0 (exact zeros, e.g. skew-Hermitian error) are drawn at this floor; stated in the axis label


def setup():
    plt.rcParams.update({
        "axes.prop_cycle": matplotlib.cycler(color=OKABE_ITO),
        "axes.grid": True, "grid.alpha": 0.25, "figure.dpi": 110, "savefig.dpi": 160,
        "axes.spines.top": False, "axes.spines.right": False, "legend.frameon": False,
    })


def floor(a):
    return np.maximum(np.asarray(a, dtype=float), LOG_FLOOR)
