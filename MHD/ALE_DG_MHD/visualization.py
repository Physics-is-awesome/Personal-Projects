"""
Visualization for the 2D ALE-DG MHD solver (main.F90).

Reads:
  - Final snapshots:  solution_*.csv  (x,y,rho,ux,uy,p,Bx,By)
  - Animation frames: sim_output/<case>/frame_*.vti  (+ .pvd collection)

Usage:
    python visualization.py                               # static PNGs for solution_*.csv
    python visualization.py --animate                     # animate all cases in sim_output/
    python visualization.py --animate blast rotor         # animate selected cases
    python visualization.py solution_blast.csv --style dark
    python visualization.py --animate --field rho --fps 24 --format mp4
"""
from __future__ import annotations

import argparse
import xml.etree.ElementTree as ET
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
from matplotlib.animation import FuncAnimation, FFMpegWriter, PillowWriter
from matplotlib.colors import LogNorm, SymLogNorm

# ---------------------------------------------------------------------------
# Case configuration
# ---------------------------------------------------------------------------
CASES = {
    "vortex": {
        "title": "2D Smooth MHD Vortex",
        "fields": ("rho", "p", "speed", "Bmag"),
        "hero": "rho",
    },
    "orszag_tang": {
        "title": "Orszag–Tang Vortex",
        "fields": ("rho", "p", "speed", "Bmag"),
        "hero": "p",
    },
    "ot": {
        "title": "Orszag–Tang Vortex",
        "fields": ("rho", "p", "speed", "Bmag"),
        "hero": "p",
    },
    "rotor": {
        "title": "MHD Rotor",
        "fields": ("rho", "p", "pmag", "Bmag"),
        "hero": "pmag",
    },
    "blast": {
        "title": "Cylindrical MHD Blast Wave",
        "fields": ("rho", "p", "speed", "Bmag"),
        "hero": "rho",
    },
}

LABELS = {
    "rho": r"Density $\rho$",
    "p": r"Gas pressure $p$",
    "speed": r"Speed $|u|$",
    "Bmag": r"$|B|$",
    "pmag": r"Magnetic pressure $B^2/2$",
    "ptot": r"Total pressure $p + B^2/2$",
    "ux": r"$u_x$",
    "uy": r"$u_y$",
    "Bx": r"$B_x$",
    "By": r"$B_y$",
}

# Vivid, perceptually-friendly colormaps per field.
CMAPS = {
    "rho": "turbo",
    "p": "inferno",
    "speed": "viridis",
    "Bmag": "plasma",
    "pmag": "magma",
    "ptot": "inferno",
    "ux": "RdBu_r",
    "uy": "RdBu_r",
    "Bx": "PuOr",
    "By": "PuOr",
}

DIVERGING = {"ux", "uy", "Bx", "By"}


def detect_case(name: str | Path) -> str:
    name = Path(name).stem.lower()
    for key in ("orszag_tang", "rotor", "blast", "vortex", "ot"):
        if key in name:
            return key
    return "vortex"


# ---------------------------------------------------------------------------
# Data loading
# ---------------------------------------------------------------------------
def load_solution_csv(path: str | Path) -> dict[str, np.ndarray]:
    path = Path(path)
    data = np.genfromtxt(path, delimiter=",", names=True)
    x = np.asarray(data["x"], dtype=float)
    y = np.asarray(data["y"], dtype=float)
    xu = np.unique(np.round(x, 12))
    yu = np.unique(np.round(y, 12))
    nx, ny = len(xu), len(yu)
    if nx * ny != len(x):
        raise ValueError(
            f"Cannot infer Cartesian grid from {path} ({len(x)} points, {nx}x{ny} unique coords)"
        )

    # Fortran writes j outer, i inner => row-major (ny, nx).
    order = np.lexsort((x, y))
    sol: dict[str, np.ndarray | int | str] = {
        "x": x[order].reshape(ny, nx),
        "y": y[order].reshape(ny, nx),
        "xu": xu,
        "yu": yu,
        "nx": nx,
        "ny": ny,
        "path": str(path),
    }
    for name in ("rho", "ux", "uy", "p", "Bx", "By"):
        sol[name] = np.asarray(data[name], dtype=float)[order].reshape(ny, nx)

    _add_derived(sol)
    return sol  # type: ignore[return-value]


def _add_derived(sol: dict) -> None:
    sol["speed"] = np.hypot(sol["ux"], sol["uy"])
    sol["Bmag"] = np.hypot(sol["Bx"], sol["By"])
    sol["pmag"] = 0.5 * (sol["Bx"] ** 2 + sol["By"] ** 2)
    sol["ptot"] = sol["p"] + sol["pmag"]


def _parse_fortran_float(token: str) -> float:
    """Parse floats that may be missing the 'E' exponent marker (Fortran 3-digit exponent)."""
    try:
        return float(token)
    except ValueError:
        # Handle Fortran forms like 1.234-100 or 1.234+100 (missing 'E'/'D')
        s = token.strip().replace("D", "E").replace("d", "e")
        if "e" in s.lower():
            # Already has exponent marker but still failed (unlikely) - try cleanup
            return float(s)
        # Insert 'E' before a trailing exponent sign (but not the leading sign)
        # Examples: 1.09750110-167, -2.15340631+04
        for i in range(len(s) - 1, 0, -1):
            if s[i] in "+-" and s[i - 1].isdigit():
                try:
                    return float(s[:i] + "E" + s[i:])
                except ValueError:
                    break
        return float(s)  # re-raise original-style error


def load_vti_frame(path: str | Path) -> dict[str, np.ndarray]:
    """Load a single .vti frame written by main.F90."""
    path = Path(path)
    tree = ET.parse(path)
    root = tree.getroot()
    img = root.find("ImageData")
    if img is None:
        raise ValueError(f"No ImageData in {path}")
    extent = [int(v) for v in img.attrib["WholeExtent"].split()]
    # WholeExtent = x0 x1 y0 y1 z0 z1  (point extents)
    nx = extent[1] - extent[0] + 1
    ny = extent[3] - extent[2] + 1

    origin = [_parse_fortran_float(v) for v in img.attrib["Origin"].split()]
    spacing = [_parse_fortran_float(v) for v in img.attrib["Spacing"].split()]

    arrays: dict[str, np.ndarray] = {}
    for da in root.iter("DataArray"):
        name = da.attrib["Name"]
        ncomp = int(da.attrib.get("NumberOfComponents", "1"))
        text = (da.text or "").strip().split()
        try:
            arr = np.array([float(v) for v in text], dtype=float)
        except ValueError:
            arr = np.array([_parse_fortran_float(v) for v in text], dtype=float)
        if ncomp == 1:
            arrays[name] = arr.reshape(ny, nx)
        else:
            arrays[name] = arr.reshape(ny, nx, ncomp)

    # Coordinates (cell centers as stored by the solver).
    xu = origin[0] + spacing[0] * np.arange(nx)
    yu = origin[1] + spacing[1] * np.arange(ny)
    x2, y2 = np.meshgrid(xu, yu)

    sol: dict[str, np.ndarray | int | str] = {
        "x": x2,
        "y": y2,
        "xu": xu,
        "yu": yu,
        "nx": nx,
        "ny": ny,
        "path": str(path),
        "rho": arrays["rho"],
        "p": arrays["pressure"],
    }
    vel = arrays.get("velocity")
    B = arrays.get("B")
    if vel is not None:
        sol["ux"] = vel[:, :, 0]
        sol["uy"] = vel[:, :, 1]
    else:
        sol["ux"] = np.zeros((ny, nx))
        sol["uy"] = np.zeros((ny, nx))
    if B is not None:
        sol["Bx"] = B[:, :, 0]
        sol["By"] = B[:, :, 1]
    else:
        sol["Bx"] = np.zeros((ny, nx))
        sol["By"] = np.zeros((ny, nx))

    # Prefer pmag from file if present, else compute.
    _add_derived(sol)
    if "pmag_arr" not in sol and "pmag" in arrays:
        # keep computed pmag (consistent with B), but arrays['pmag'] exists too
        pass
    return sol  # type: ignore[return-value]


def discover_vti_frames(case_dir: str | Path) -> list[Path]:
    case_dir = Path(case_dir)
    frames = sorted(case_dir.glob("frame_*.vti"))
    return frames


def read_pvd_times(pvd_path: str | Path) -> list[float] | None:
    pvd_path = Path(pvd_path)
    if not pvd_path.exists():
        return None
    try:
        tree = ET.parse(pvd_path)
        times = []
        for ds in tree.iter("DataSet"):
            t = ds.attrib.get("timestep")
            if t is not None:
                times.append(float(t))
        return times if times else None
    except Exception:
        return None


# ---------------------------------------------------------------------------
# Styling / plotting helpers
# ---------------------------------------------------------------------------
def apply_style(style: str = "dark") -> dict:
    """Apply a matplotlib style and return style-dependent colors."""
    if style == "dark":
        plt.style.use("dark_background")
        rc = {
            "figure.facecolor": "#0e1117",
            "axes.facecolor": "#0e1117",
            "axes.edgecolor": "#444444",
            "axes.labelcolor": "#dddddd",
            "text.color": "#eeeeee",
            "xtick.color": "#bbbbbb",
            "ytick.color": "#bbbbbb",
            "grid.color": "#333333",
            "savefig.facecolor": "#0e1117",
            "font.size": 10,
        }
        accent = "#7dd3fc"
        streamline_color = "white"
        contour_color = "white"
    else:
        plt.style.use("default")
        rc = {
            "figure.facecolor": "white",
            "axes.facecolor": "white",
            "savefig.facecolor": "white",
            "font.size": 10,
        }
        accent = "#0f172a"
        streamline_color = "white"
        contour_color = "black"

    plt.rcParams.update(rc)
    return {
        "accent": accent,
        "streamline_color": streamline_color,
        "contour_color": contour_color,
        "style": style,
    }


def _field_norm(key: str, data: np.ndarray):
    if key in DIVERGING:
        vmax = float(np.nanmax(np.abs(data)))
        if vmax == 0:
            vmax = 1.0
        return {"vmin": -vmax, "vmax": vmax}
    vmin = float(np.nanmin(data))
    vmax = float(np.nanmax(data))
    if not np.isfinite(vmin) or not np.isfinite(vmax) or vmin == vmax:
        return {}
    return {"vmin": vmin, "vmax": vmax}


def _plot_field(
    ax,
    sol: dict,
    key: str,
    *,
    style_info: dict,
    show_streamlines: bool = True,
    show_contours: bool = False,
    streamline_density: float = 1.2,
) -> object:
    x, y = sol["x"], sol["y"]
    xu, yu = sol["xu"], sol["yu"]
    data = np.asarray(sol[key])
    extent = [float(xu.min()), float(xu.max()), float(yu.min()), float(yu.max())]

    cmap = CMAPS.get(key, "viridis")
    norm_kw = _field_norm(key, data)

    im = ax.imshow(
        data,
        origin="lower",
        extent=extent,
        cmap=cmap,
        aspect="equal",
        interpolation="bicubic",
        **norm_kw,
    )

    # Magnetic field lines overlay (signature MHD visual).
    if show_streamlines and "Bx" in sol and "By" in sol:
        Bx = np.asarray(sol["Bx"])
        By = np.asarray(sol["By"])
        bmag = np.hypot(Bx, By)
        max_b = float(np.nanmax(bmag))
        if max_b > 1e-14:
            lw = 0.4 + 0.9 * (bmag / (max_b + 1e-30))
            # streamplot expects 1D grid axes
            try:
                ax.streamplot(
                    xu,
                    yu,
                    Bx,
                    By,
                    color=style_info["streamline_color"],
                    linewidth=lw,
                    density=streamline_density,
                    arrowsize=0.6,
                    arrowstyle="-|>",
                    minlength=0.2,
                    alpha=0.35,
                )
            except Exception:
                # streamplot can fail on degenerate fields; ignore gracefully
                pass

    if show_contours:
        try:
            levels = 10
            ax.contour(
                xu,
                yu,
                data,
                levels=levels,
                colors=style_info["contour_color"],
                alpha=0.18,
                linewidths=0.5,
            )
        except Exception:
            pass

    ax.set_title(LABELS.get(key, key), pad=6)
    ax.set_xlabel("x")
    ax.set_ylabel("y")
    ax.set_xlim(extent[0], extent[1])
    ax.set_ylim(extent[2], extent[3])
    return im


def plot_solution(
    path: str | Path,
    out_dir: str | Path = "sim_output",
    *,
    show: bool = False,
    style: str = "dark",
    dpi: int = 220,
    streamlines: bool = True,
    contours: bool = False,
) -> Path:
    sol = load_solution_csv(path)
    case = detect_case(path)
    cfg = CASES.get(case, CASES["vortex"])
    style_info = apply_style(style)

    fields = cfg["fields"]
    fig, axes = plt.subplots(2, 2, figsize=(12.5, 10), constrained_layout=True)

    for ax, key in zip(axes.ravel(), fields):
        im = _plot_field(
            ax,
            sol,
            key,
            style_info=style_info,
            show_streamlines=streamlines,
            show_contours=contours,
        )
        cbar = fig.colorbar(im, ax=ax, shrink=0.86, pad=0.02)
        cbar.ax.tick_params(labelsize=8)

    # Hide any unused axes (defensive)
    for ax in list(axes.ravel())[len(fields) :]:
        ax.set_visible(False)

    title = cfg["title"]
    fig.suptitle(
        f"{title}  —  {sol['nx']}×{sol['ny']}",
        fontsize=14,
        fontweight="bold",
        color=style_info["accent"],
    )
    fig.text(0.99, 0.005, Path(path).name, ha="right", va="bottom", fontsize=8, alpha=0.5)

    out_dir = Path(out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)
    out_path = out_dir / f"{Path(path).stem}.png"
    fig.savefig(out_path, dpi=dpi, bbox_inches="tight")
    if show:
        plt.show()
    plt.close(fig)
    return out_path


def plot_hero(
    path: str | Path,
    out_dir: str | Path = "sim_output",
    *,
    field: str | None = None,
    style: str = "dark",
    dpi: int = 260,
    streamlines: bool = True,
) -> Path:
    """Render a single-field cinematic frame."""
    sol = load_solution_csv(path)
    case = detect_case(path)
    cfg = CASES.get(case, CASES["vortex"])
    style_info = apply_style(style)
    key = field or cfg.get("hero", cfg["fields"][0])

    fig, ax = plt.subplots(figsize=(9.5, 8), constrained_layout=True)
    im = _plot_field(
        ax,
        sol,
        key,
        style_info=style_info,
        show_streamlines=streamlines,
        show_contours=False,
        streamline_density=1.6,
    )
    cbar = fig.colorbar(im, ax=ax, shrink=0.88, pad=0.02)
    cbar.ax.tick_params(labelsize=9)
    cbar.set_label(LABELS.get(key, key), fontsize=10)

    fig.suptitle(
        f"{cfg['title']}  —  {LABELS.get(key, key)}",
        fontsize=14,
        fontweight="bold",
        color=style_info["accent"],
    )
    fig.text(0.99, 0.005, Path(path).name, ha="right", va="bottom", fontsize=8, alpha=0.5)

    out_dir = Path(out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)
    out_path = out_dir / f"{Path(path).stem}_hero_{key}.png"
    fig.savefig(out_path, dpi=dpi, bbox_inches="tight")
    plt.close(fig)
    return out_path


def _global_limits(frames: list[dict], fields: list[str]) -> dict[str, dict]:
    limits: dict[str, dict] = {}
    for key in fields:
        vals = np.array([np.asarray(fr[key]) for fr in frames])
        if key in DIVERGING:
            vmax = float(np.nanmax(np.abs(vals)))
            if vmax == 0:
                vmax = 1.0
            limits[key] = {"vmin": -vmax, "vmax": vmax}
        else:
            vmin = float(np.nanmin(vals))
            vmax = float(np.nanmax(vals))
            if not np.isfinite(vmin) or not np.isfinite(vmax) or vmin == vmax:
                vmin, vmax = 0.0, 1.0
            limits[key] = {"vmin": vmin, "vmax": vmax}
    return limits


def render_animation(
    case_dir: str | Path,
    out_dir: str | Path = "sim_output",
    *,
    fields: list[str] | None = None,
    fps: int = 20,
    style: str = "dark",
    dpi: int = 160,
    streamlines: bool = True,
    fmt: str = "mp4",
    max_frames: int | None = None,
) -> Path:
    """Render an animation from VTI frames in sim_output/<case>/."""
    case_dir = Path(case_dir)
    case = detect_case(case_dir.name)
    cfg = CASES.get(case, CASES["vortex"])
    field_list = list(fields) if fields else list(cfg["fields"])

    frame_paths = discover_vti_frames(case_dir)
    if not frame_paths:
        raise FileNotFoundError(f"No frame_*.vti files found in {case_dir}")
    if max_frames is not None and len(frame_paths) > max_frames:
        # Downsample evenly to max_frames.
        idx = np.linspace(0, len(frame_paths) - 1, max_frames, dtype=int)
        frame_paths = [frame_paths[i] for i in idx]

    print(f"  Loading {len(frame_paths)} frames from {case_dir} ...")
    frames = [load_vti_frame(p) for p in frame_paths]

    # Times from PVD if available.
    pvd = case_dir.with_suffix(".pvd")
    times = read_pvd_times(pvd)
    if times is not None and len(times) != len(frames):
        # PVD may have more entries than we downsampled; ignore if mismatch.
        times = None

    limits = _global_limits(frames, field_list)
    style_info = apply_style(style)

    fig, axes = plt.subplots(2, 2, figsize=(12.5, 10), constrained_layout=True)
    axes_flat = list(axes.ravel())

    # Initial frame
    sol0 = frames[0]
    xu, yu = sol0["xu"], sol0["yu"]
    extent = [float(xu.min()), float(xu.max()), float(yu.min()), float(yu.max())]

    images = []
    cbar_axes = []
    for ax, key in zip(axes_flat, field_list):
        data = np.asarray(sol0[key])
        cmap = CMAPS.get(key, "viridis")
        lim = limits[key]
        im = ax.imshow(
            data,
            origin="lower",
            extent=extent,
            cmap=cmap,
            aspect="equal",
            interpolation="bicubic",
            **lim,
        )
        ax.set_title(LABELS.get(key, key), pad=6)
        ax.set_xlabel("x")
        ax.set_ylabel("y")
        cbar = fig.colorbar(im, ax=ax, shrink=0.86, pad=0.02)
        cbar.ax.tick_params(labelsize=8)
        images.append(im)
        cbar_axes.append(cbar)

    for ax in axes_flat[len(field_list) :]:
        ax.set_visible(False)

    title_obj = fig.suptitle("", fontsize=14, fontweight="bold", color=style_info["accent"])
    time_text = fig.text(0.01, 0.005, "", ha="left", va="bottom", fontsize=9, alpha=0.7)

    # Streamline artists need to be removed/redrawn each frame.
    stream_artists: list[list[object]] = [[] for _ in field_list]

    def _clear_streams(idx: int) -> None:
        for art in stream_artists[idx]:
            try:
                art.remove()
            except Exception:
                pass
        stream_artists[idx] = []

    def _draw_streams(ax, sol, idx: int) -> None:
        if not streamlines:
            return
        Bx = np.asarray(sol["Bx"])
        By = np.asarray(sol["By"])
        bmag = np.hypot(Bx, By)
        max_b = float(np.nanmax(bmag))
        if max_b <= 1e-14:
            return
        try:
            sp = ax.streamplot(
                xu,
                yu,
                Bx,
                By,
                color=style_info["streamline_color"],
                linewidth=0.4 + 0.9 * (bmag / (max_b + 1e-30)),
                density=1.1,
                arrowsize=0.6,
                arrowstyle="-|>",
                minlength=0.2,
                alpha=0.35,
            )
            stream_artists[idx] = [sp.lines, sp.arrows]
            # patches (arrows) are a PatchCollection
        except Exception:
            pass

    def update(frame_idx: int):
        sol = frames[frame_idx]
        for i, (ax, key) in enumerate(zip(axes_flat, field_list)):
            images[i].set_data(np.asarray(sol[key]))
            _clear_streams(i)
            _draw_streams(ax, sol, i)

        t_label = ""
        if times is not None and frame_idx < len(times):
            t_label = f"t = {times[frame_idx]:.4f}"
        else:
            t_label = f"frame {frame_idx + 1}/{len(frames)}"
        title_obj.set_text(f"{cfg['title']}  —  {sol['nx']}×{sol['ny']}")
        time_text.set_text(t_label)
        return images

    anim = FuncAnimation(fig, update, frames=len(frames), interval=1000 / max(fps, 1), blit=False)

    out_dir = Path(out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)
    stem = f"{case_dir.name}_animation"

    # Choose writer
    fmt = fmt.lower().lstrip(".")
    out_path = out_dir / f"{stem}.{fmt}"
    saved = False
    if fmt == "mp4":
        try:
            writer = FFMpegWriter(fps=fps, metadata={"title": cfg["title"]}, bitrate=2400)
            anim.save(str(out_path), writer=writer, dpi=dpi)
            saved = True
        except Exception as e:
            print(f"  ffmpeg unavailable/failed ({e}); falling back to GIF.")
            fmt = "gif"
            out_path = out_dir / f"{stem}.gif"

    if not saved and fmt == "gif":
        writer = PillowWriter(fps=fps)
        anim.save(str(out_path), writer=writer, dpi=dpi)
        saved = True

    if not saved:
        # Last resort: save as gif via pillow
        out_path = out_dir / f"{stem}.gif"
        anim.save(str(out_path), writer=PillowWriter(fps=fps), dpi=dpi)

    plt.close(fig)
    return out_path


# ---------------------------------------------------------------------------
# CLI
# ---------------------------------------------------------------------------
def _resolve_case_dirs(args_cases: list[str], out_dir: Path) -> list[Path]:
    """Resolve case names/paths to directories containing frame_*.vti."""
    search_roots = [Path("sim_output"), out_dir]

    def _find_case(name: str) -> Path | None:
        p = Path(name)
        if p.is_dir() and list(p.glob("frame_*.vti")):
            return p
        for root in search_roots:
            candidate = root / name
            if candidate.is_dir() and list(candidate.glob("frame_*.vti")):
                return candidate
        # Maybe they passed a csv path/name; map to case dir.
        case = detect_case(name)
        for root in search_roots:
            candidate = root / case
            if candidate.is_dir() and list(candidate.glob("frame_*.vti")):
                return candidate
        # Fallback: directory exists but no frames yet?
        if p.is_dir():
            return p
        return None

    if args_cases:
        dirs: list[Path] = []
        seen: set[Path] = set()
        for c in args_cases:
            found = _find_case(c)
            if found is None:
                print(f"  Warning: no frame directory found for '{c}'")
                continue
            rp = found.resolve()
            if rp not in seen:
                dirs.append(found)
                seen.add(rp)
        return dirs

    # Auto-detect: subdirs of sim_output that contain frame_*.vti
    roots_to_scan = [Path("sim_output")]
    if out_dir not in roots_to_scan:
        roots_to_scan.append(out_dir)
    dirs = []
    seen: set[Path] = set()
    for root in roots_to_scan:
        if not root.exists():
            continue
        for child in sorted(root.iterdir()):
            if child.is_dir() and list(child.glob("frame_*.vti")):
                rp = child.resolve()
                if rp not in seen:
                    dirs.append(child)
                    seen.add(rp)
    return dirs


def main() -> None:
    parser = argparse.ArgumentParser(description="Visualize MHD solver CSV snapshots and VTI animations.")
    parser.add_argument("files", nargs="*", help="solution_*.csv files, or case names/dirs when --animate is used")
    parser.add_argument("--outdir", default="sim_output", help="Directory for outputs")
    parser.add_argument("--show", action="store_true", help="Display static plots interactively")
    parser.add_argument("--style", choices=["dark", "light"], default="dark", help="Plot style (default: dark)")
    parser.add_argument("--dpi", type=int, default=220, help="Output DPI for static images")
    parser.add_argument("--no-streamlines", action="store_true", help="Disable magnetic field streamlines overlay")
    parser.add_argument("--contours", action="store_true", help="Overlay contour lines")
    parser.add_argument("--hero", action="store_true", help="Also render a single-field hero image per case")
    parser.add_argument("--animate", action="store_true", help="Render animations from sim_output/<case>/frame_*.vti")
    parser.add_argument("--fps", type=int, default=20, help="Animation FPS (default: 20)")
    parser.add_argument("--format", default="mp4", choices=["mp4", "gif"], help="Animation format (default: mp4)")
    parser.add_argument("--max-frames", type=int, default=None, help="Downsample animation to at most N frames")
    args = parser.parse_args()

    out_dir = Path(args.outdir)
    streamlines = not args.no_streamlines

    did_anything = False

    # Static plots from CSVs (default behavior)
    if not args.animate or args.files:
        csv_files = [Path(f) for f in args.files if str(f).endswith(".csv") or Path(f).exists() and Path(f).suffix == ".csv"]
        # If user passed case names (not csv) in non-animate mode, try to map to solution_*.csv
        if not args.animate and not csv_files and args.files:
            for f in args.files:
                candidate = Path(f)
                if candidate.suffix == ".csv" and candidate.exists():
                    csv_files.append(candidate)
                else:
                    # try solution_<name>.csv
                    c = Path(f"solution_{f}.csv")
                    if c.exists():
                        csv_files.append(c)
        if not args.animate and not csv_files and not args.files:
            csv_files = sorted(Path(".").glob("solution_*.csv"))

        for path in csv_files:
            if not path.exists():
                print(f"Skipping missing file: {path}")
                continue
            out = plot_solution(
                path,
                out_dir=out_dir,
                show=args.show,
                style=args.style,
                dpi=args.dpi,
                streamlines=streamlines,
                contours=args.contours,
            )
            print(f"Wrote {out}")
            did_anything = True
            if args.hero:
                hero = plot_hero(path, out_dir=out_dir, style=args.style, dpi=max(args.dpi, 260), streamlines=streamlines)
                print(f"Wrote {hero}")

    # Animations
    if args.animate:
        case_dirs = _resolve_case_dirs(args.files, out_dir)
        if not case_dirs:
            print("No animation frame directories found. Run the solver first (make run).")
        for case_dir in case_dirs:
            print(f"Animating {case_dir.name} ...")
            try:
                out = render_animation(
                    case_dir,
                    out_dir=out_dir,
                    fps=args.fps,
                    style=args.style,
                    dpi=min(args.dpi, 180),
                    streamlines=streamlines,
                    fmt=args.format,
                    max_frames=args.max_frames,
                )
                print(f"Wrote {out}")
                did_anything = True
            except Exception as e:
                print(f"  Failed to animate {case_dir}: {e}")

    if not did_anything and not args.animate:
        raise SystemExit("No solution_*.csv files found. Run the Fortran solver first.")


if __name__ == "__main__":
    main()
