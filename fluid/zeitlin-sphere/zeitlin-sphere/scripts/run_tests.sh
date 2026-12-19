#!/usr/bin/env bash
# Single command that runs the entire verification suite:
#   scripts/run_tests.sh            (from anywhere; exits non-zero if anything fails)
# Stages: (1) build, (2) unit/regression tests, (3) zeitlin_verify (conservation, temporal and spatial
# convergence, exact Rossby-Haurwitz solution), (4) an end-to-end run checked by an independent Python
# implementation, (5) the no-HDF5 fallback build, (6) negative tests: invalid input must FAIL LOUDLY,
# (7) end-to-end adaptive runs (both controllers) checked by the same independent Python implementation,
# (8) negative tests for the adaptive layer.
set -u
cd "$(dirname "$0")/.."
FAILS=0
stage() { printf '\n########## %s\n' "$1"; }
must()  { "$@" || { echo "!!! FAILED: $*"; FAILS=$((FAILS+1)); }; }
mustfail() { # mustfail <expected-exit-code|any> <cmd...> : the command must exit non-zero (and with the given code)
  local want=$1; shift
  "$@" >/dev/null 2>"$SCRATCH/stderr.txt"; local rc=$?
  if [ $rc -eq 0 ] || { [ "$want" != any ] && [ $rc -ne "$want" ]; }; then
    echo "!!! expected failure (exit $want) but got exit $rc: $*"; FAILS=$((FAILS+1))
  else echo "  [PASS] exit $rc as required: $(grep -m1 -E 'ERROR|error|ABORT' "$SCRATCH/stderr.txt" | cut -c1-110)"; fi
}
SCRATCH=output/tests; rm -rf "$SCRATCH"; mkdir -p "$SCRATCH"

stage "1. build (HDF5 if available)"
must make -j1 all
HAVE_H5=0; if make -pn 2>/dev/null | grep -q -- '-DZEITLIN_HDF5'; then HAVE_H5=1; fi
echo "HDF5 enabled in this build: $HAVE_H5"

stage "2. unit and regression tests"
must make test

stage "3. verification driver (conservation / temporal / spatial / exact solution)"
must ./build/zeitlin_verify config/verify.toml

stage "4. end-to-end run + independent Python check of the output"
sed -e 's#^t_final = .*#t_final = 1.0#' -e 's#^lmax = .*#lmax = 15#' \
    -e "s#^directory = .*#directory = \"$SCRATCH/e2e\"#" -e 's#^dt = .*#dt = 0.02#' \
    -e 's#^diagnostics_every = .*#diagnostics_every = 5#' -e 's#^snapshot_every = .*#snapshot_every = 25#' \
    -e 's#^fields_every = .*#fields_every = 25#' config/sample.toml > "$SCRATCH/e2e.toml"
must ./build/zeitlin "$SCRATCH/e2e.toml"
if python3 -c 'import numpy' 2>/dev/null; then must python3 scripts/verify_output.py "$SCRATCH/e2e"
else echo "!!! numpy not available: independent Python check NOT run"; FAILS=$((FAILS+1)); fi

stage "5. fallback build without HDF5 (binary snapshots)"
must make BUILD=build_nohdf5 HDF5=0 build_nohdf5/zeitlin
sed -e "s#^directory = .*#directory = \"$SCRATCH/e2e_nohdf5\"#" -e 's#^fields_format = .*#fields_format = "csv"#' \
    "$SCRATCH/e2e.toml" > "$SCRATCH/e2e_nohdf5.toml"
must ./build_nohdf5/zeitlin "$SCRATCH/e2e_nohdf5.toml"
must python3 scripts/verify_output.py "$SCRATCH/e2e_nohdf5"

stage "6. negative tests: invalid or failing runs must stop with an error"
sed 's#^lmax = .*#lmax = 15\nbogus_key = 1#' config/sample.toml > "$SCRATCH/bad_unknown.toml"
mustfail any ./build/zeitlin "$SCRATCH/bad_unknown.toml" "$SCRATCH/o1"
grep -v '^tol_abs' config/sample.toml > "$SCRATCH/bad_missing.toml"
mustfail any ./build/zeitlin "$SCRATCH/bad_missing.toml" "$SCRATCH/o2"
sed -e 's#^max_iter = .*#max_iter = 1#' -e 's#^lmax = .*#lmax = 15#' -e 's#^t_final = .*#t_final = 0.5#' \
    config/sample.toml > "$SCRATCH/bad_solver.toml"
mustfail 3 ./build/zeitlin "$SCRATCH/bad_solver.toml" "$SCRATCH/o3"
sed -e 's#^t_final = .*#t_final = 0.123#' config/sample.toml > "$SCRATCH/bad_steps.toml"
mustfail any ./build/zeitlin "$SCRATCH/bad_steps.toml" "$SCRATCH/o4"

stage "7. adaptive runs (error_control and reversible_density) + independent Python check"
for m in error reversible; do
  sed -e 's#^t_final = .*#t_final = 1.0#' -e 's#^lmax = .*#lmax = 15#' \
      -e "s#^directory = .*#directory = \"$SCRATCH/ad_$m\"#" config/adaptive_$m.toml > "$SCRATCH/ad_$m.toml"
  must ./build/zeitlin "$SCRATCH/ad_$m.toml"
  must python3 scripts/verify_output.py "$SCRATCH/ad_$m"
  must python3 scripts/plot_diagnostics.py "$SCRATCH/ad_$m"
done

stage "8. negative tests for the adaptive layer"
grep -v '^safety' "$SCRATCH/ad_error.toml" > "$SCRATCH/bad_ad_missing.toml"
mustfail any ./build/zeitlin "$SCRATCH/bad_ad_missing.toml" "$SCRATCH/o5"
sed 's#^mode = "error_control"#mode = "bogus"#' "$SCRATCH/ad_error.toml" > "$SCRATCH/bad_ad_mode.toml"
mustfail any ./build/zeitlin "$SCRATCH/bad_ad_mode.toml" "$SCRATCH/o6"
sed 's#^dt_min = .*#dt_min = 1.0#' "$SCRATCH/ad_error.toml" > "$SCRATCH/bad_ad_bounds.toml"
mustfail any ./build/zeitlin "$SCRATCH/bad_ad_bounds.toml" "$SCRATCH/o7"
sed 's#^method = .*#method = "rk4"#' "$SCRATCH/ad_reversible.toml" > "$SCRATCH/bad_ad_rk4.toml"
mustfail any ./build/zeitlin "$SCRATCH/bad_ad_rk4.toml" "$SCRATCH/o8"
sed 's#^max_steps = .*#max_steps = 5#' "$SCRATCH/ad_error.toml" > "$SCRATCH/bad_ad_maxsteps.toml"
mustfail 3 ./build/zeitlin "$SCRATCH/bad_ad_maxsteps.toml" "$SCRATCH/o9"
sed -e 's#^tol_rel = 1.0e-6.*#tol_rel = 1.0e-12#' -e 's#^dt_min = .*#dt_min = 1.0e-2#' "$SCRATCH/ad_error.toml" > "$SCRATCH/bad_ad_dtmin.toml"
mustfail 3 ./build/zeitlin "$SCRATCH/bad_ad_dtmin.toml" "$SCRATCH/o10"

echo
if [ $FAILS -eq 0 ]; then echo "ALL STAGES PASSED"; exit 0; else echo "$FAILS STAGE(S)/CHECK(S) FAILED"; exit 1; fi
