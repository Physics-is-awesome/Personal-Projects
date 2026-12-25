#!/usr/bin/env python3
"""Clean generated/unneeded artifacts from this repo.

Dry-run by default. Pass --delete to actually remove files.
Run from anywhere; paths are resolved relative to the repo root.
"""

from __future__ import annotations

import argparse
import os
import shutil
import subprocess
from pathlib import Path

CATEGORIES = {
    "manim": {
        "desc": "Manim generated media/ and partial_movie_files/ trees",
        "dir_names": {"media", "partial_movie_files"},
        "dir_globs": ["manim/**/media", "**/partial_movie_files"],
        "file_globs": [],
    },
    "latex": {
        "desc": "LaTeX/latexmk build artifacts",
        "dir_names": {".auctex-auto"},
        "dir_globs": ["**/.auctex-auto"],
        "file_globs": [
            "**/*.aux",
            "**/*.log",
            "**/*.fdb_latexmk",
            "**/*.fls",
            "**/*.synctex.gz",
            "**/*.synctex(busy)",
            "**/*.out",
            "**/*.toc",
            "**/*.bbl",
            "**/*.blg",
            "**/*.bcf",
            "**/*.run.xml",
            "**/*.nav",
            "**/*.snm",
            "**/*.vrb",
            "**/*.xdv",
            "**/*.lof",
            "**/*.lot",
            "**/*.cut",
        ],
    },
    "python": {
        "desc": "Python bytecode/cache artifacts",
        "dir_names": {"__pycache__", ".pytest_cache", ".mypy_cache", ".ruff_cache", ".tox", ".nox", ".ipynb_checkpoints"},
        "dir_globs": [
            "**/__pycache__",
            "**/.pytest_cache",
            "**/.mypy_cache",
            "**/.ruff_cache",
            "**/.ipynb_checkpoints",
        ],
        "file_globs": ["**/*.pyc", "**/*.pyo", "**/*$py.class"],
    },
    "build": {
        "desc": "Compiled objects/binaries (common extensions)",
        "dir_names": set(),
        "dir_globs": [],
        "file_globs": ["**/*.o", "**/*.obj", "**/*.mod", "**/*.so", "**/*.a", "**/*.dylib"],
    },
    "os": {
        "desc": "OS/editor junk",
        "dir_names": set(),
        "dir_globs": [],
        "file_globs": ["**/.DS_Store", "**/Thumbs.db", "**/desktop.ini"],
    },
    "data": {
        "desc": "Data/output files (use carefully; may include intentional data)",
        "dir_names": set(),
        "dir_globs": [],
        "file_globs": [
            "**/*.h5",
            "**/*.hdf5",
            "**/*.h5ad",
            "**/*.nc",
            "**/*.npy",
            "**/*.npz",
            "**/*.csv",
            "**/*.tsv",
            "**/*.parquet",
            "**/*.feather",
            "**/*.xdmf",
            "**/*.xmf",
            "**/*.vtu",
            "**/*.vtk",
            "**/*.pvtu",
            "**/*.pvd",
            "**/*.dat",
        ],
    },
}

DEFAULT_CATEGORIES = ["manim", "latex", "python", "build", "os"]


def repo_root() -> Path:
    try:
        out = subprocess.check_output(
            ["git", "rev-parse", "--show-toplevel"], text=True, stderr=subprocess.DEVNULL
        ).strip()
        return Path(out)
    except Exception:
        return Path.cwd()


def collect(root: Path, categories: list[str]) -> tuple[list[Path], list[Path]]:
    dirs: set[Path] = set()
    files: set[Path] = set()
    for name in categories:
        spec = CATEGORIES[name]
        for pat in spec["dir_globs"]:
            for p in root.glob(pat):
                if p.is_dir():
                    dirs.add(p)
        for pat in spec["file_globs"]:
            for p in root.glob(pat):
                if p.is_file() and not any(part == ".git" for part in p.parts):
                    # skip files inside directories already scheduled for removal
                    files.add(p)

    # drop files/dirs nested under a dir we will remove
    pruned_dirs: list[Path] = []
    for d in sorted(dirs):
        if not any(parent in dirs for parent in d.parents):
            pruned_dirs.append(d)
    pruned_files: list[Path] = []
    dir_set = set(pruned_dirs)
    for f in sorted(files):
        if any(parent in dir_set for parent in f.parents):
            continue
        pruned_files.append(f)
    return pruned_dirs, pruned_files


def human_size(n: int) -> str:
    for unit in ("B", "KB", "MB", "GB", "TB"):
        if n < 1024 or unit == "TB":
            return f"{n:.1f}{unit}" if unit != "B" else f"{n}B"
        n /= 1024
    return f"{n:.1f}TB"


def path_size(p: Path) -> int:
    if p.is_file():
        try:
            return p.stat().st_size
        except OSError:
            return 0
    total = 0
    for dp, _, fns in os.walk(p):
        for fn in fns:
            try:
                total += (Path(dp) / fn).stat().st_size
            except OSError:
                pass
    return total


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument(
        "categories",
        nargs="*",
        default=DEFAULT_CATEGORIES,
        help=f"Categories to clean (default: {' '.join(DEFAULT_CATEGORIES)}). Choices: {', '.join(CATEGORIES)} or 'all'",
    )
    ap.add_argument("--delete", action="store_true", help="Actually delete (default is dry-run)")
    ap.add_argument("--root", default=None, help="Repo/project root (default: git root)")
    ap.add_argument("--list", action="store_true", help="List available categories and exit")
    args = ap.parse_args()

    if args.list:
        for k, v in CATEGORIES.items():
            d = " (default)" if k in DEFAULT_CATEGORIES else ""
            print(f"{k:8} {v['desc']}{d}")
        return 0

    cats = []
    for c in args.categories:
        if c == "all":
            cats.extend(CATEGORIES.keys())
        elif c in CATEGORIES:
            cats.append(c)
        else:
            ap.error(f"unknown category: {c} (choices: {', '.join(CATEGORIES)}, all)")
    # dedupe, preserve order
    seen = set()
    cats = [c for c in cats if not (c in seen or seen.add(c))]

    root = Path(args.root).resolve() if args.root else repo_root().resolve()
    dirs, files = collect(root, cats)

    total_bytes = sum(path_size(p) for p in dirs) + sum(path_size(p) for p in files)
    mode = "DELETE" if args.delete else "DRY-RUN"
    print(f"[{mode}] root={root}")
    print(f"categories: {', '.join(cats)}")
    print(f"dirs: {len(dirs)}  files: {len(files)}  approx size: {human_size(total_bytes)}")
    for d in dirs:
        print(f"  D {d.relative_to(root)}/")
    for f in files:
        print(f"  F {f.relative_to(root)}")

    if not args.delete:
        print("\nNo files removed (dry-run). Re-run with --delete to remove.")
        return 0

    for d in dirs:
        shutil.rmtree(d, ignore_errors=True)
    for f in files:
        try:
            f.unlink()
        except FileNotFoundError:
            pass
    print("\nRemoved.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
