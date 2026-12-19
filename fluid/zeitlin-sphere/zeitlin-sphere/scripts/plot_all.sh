#!/usr/bin/env bash
# usage: scripts/plot_all.sh <run_output_dir> [verification_dir] [combinations_dir]
set -e
cd "$(dirname "$0")/.."
python3 scripts/plot_diagnostics.py "$1"
python3 scripts/plot_vorticity.py "$1"
python3 scripts/plot_performance.py "$1"
if [ -n "${2:-}" ]; then
  python3 scripts/plot_convergence.py "$2"
  [ -f "$2/adaptive_tolerance_sweep.csv" ] && python3 scripts/plot_adaptive.py "$2"
fi
if [ -n "${3:-}" ] && [ -f "$3/results.csv" ]; then
  python3 scripts/plot_adaptive_combinations.py "$3"
fi
exit 0
