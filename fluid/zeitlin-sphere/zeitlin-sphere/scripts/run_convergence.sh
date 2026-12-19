#!/usr/bin/env bash
# Temporal, spatial and exact-solution convergence studies -> output/verification/*.csv (+ figure).
# usage: scripts/run_convergence.sh [config/verify.toml]
set -e
cd "$(dirname "$0")/.."
make all
./build/zeitlin_verify "${1:-config/verify.toml}"
python3 scripts/plot_convergence.py output/verification
[ -f output/verification/adaptive_tolerance_sweep.csv ] && python3 scripts/plot_adaptive.py output/verification
