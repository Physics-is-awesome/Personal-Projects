#!/usr/bin/env bash
# Run all supported combinations of error estimator x time-step controller in sequence.
# Unsupported estimators (defect, spectral) are reported but cannot run (not implemented).
set -u
cd "$(dirname "$0")/.."

BASE_CFG="${1:-config/adaptive_error.toml}"
OUTROOT="${2:-output/adaptive_combinations}"
mkdir -p "$OUTROOT"

ESTIMATORS=(double_step embedded_euler richardson defect spectral)
CONTROLLERS=(integral pi pid gustafsson fixed_safety)

# small/fast base: override for a quick sweep
TMPDIR=$(mktemp -d)
trap 'rm -rf "$TMPDIR"' EXIT

# Build base config. Set QUICK=0 to use the config as-is (longer/harder).
QUICK="${QUICK:-1}"
if [ "$QUICK" = "1" ]; then
  sed -e 's#^t_final = .*#t_final = 1.0#' \
      -e 's#^lmax = .*#lmax = 15#' \
      -e 's#^diagnostics_every = .*#diagnostics_every = 5#' \
      -e 's#^snapshot_every = .*#snapshot_every = 0#' \
      -e 's#^fields_every = .*#fields_every = 0#' \
      -e 's#^output_dt = .*#output_dt = 0.0#' \
      "$BASE_CFG" > "$TMPDIR/base.toml"
else
  sed -e 's#^snapshot_every = .*#snapshot_every = 0#' \
      -e 's#^fields_every = .*#fields_every = 0#' \
      "$BASE_CFG" > "$TMPDIR/base.toml"
fi

# ensure controller/error_estimator keys exist (will be replaced per combo)
if ! grep -q '^controller' "$TMPDIR/base.toml"; then
  sed -i '/^on_solver_failure/a controller = "integral"' "$TMPDIR/base.toml"
fi
if ! grep -q '^error_estimator' "$TMPDIR/base.toml"; then
  sed -i '/^controller/a error_estimator = "double_step"' "$TMPDIR/base.toml"
fi

RESULTS="$OUTROOT/results.csv"
echo "estimator,controller,status,steps,error_rejects,solver_rejects,max_h_rel_err,max_eig_err,dt_min,dt_max,wall_seconds,message" > "$RESULTS"

run_one() {
  local est="$1" ctrl="$2"
  local tag="${est}__${ctrl}"
  local cfg="$TMPDIR/${tag}.toml"
  local odir="$OUTROOT/$tag"
  sed -e "s#^controller = .*#controller = \"$ctrl\"#" \
      -e "s#^error_estimator = .*#error_estimator = \"$est\"#" \
      -e "s#^directory = .*#directory = \"$odir\"#" \
      "$TMPDIR/base.toml" > "$cfg"

  echo ""
  echo ">>> combo: estimator=$est  controller=$ctrl"
  local start end rc
  start=$(date +%s.%N)
  if ./build/zeitlin "$cfg" > "$TMPDIR/${tag}.log" 2>&1; then
    rc=0
  else
    rc=$?
  fi
  end=$(date +%s.%N)
  local wall
  wall=$(python3 -c "print(round($end-$start,3))")

  if [ $rc -eq 0 ]; then
    local steps rej_e rej_s hrel eig dtmin dtmax
    steps=$(grep -oP 'completed \K[0-9]+' "$TMPDIR/${tag}.log" | tail -1)
    rej_e=$(grep -oP 'rejected \(error\) = \K[0-9]+' "$TMPDIR/${tag}.log" | tail -1)
    rej_s=$(grep -oP 'rejected \(solver\) = \K[0-9]+' "$TMPDIR/${tag}.log" | tail -1)
    hrel=$(grep -oP 'max rel\. Hamiltonian error = \K[^ ]+' "$TMPDIR/${tag}.log" | tail -1)
    eig=$(grep -oP 'max eigenvalue error \(abs\) = \K[^ ]+' "$TMPDIR/${tag}.log" | tail -1)
    dtmin=$(grep -oP 'dt range = \K[^ ]+' "$TMPDIR/${tag}.log" | tail -1)
    dtmax=$(grep -oP 'dt range = [^ ]+ \.\. \K[^ ]+' "$TMPDIR/${tag}.log" | tail -1)
    # fallback: read from diagnostics.csv if log parsing missed (format varies)
    if [ -z "${hrel:-}" ] && [ -f "$odir/diagnostics.csv" ]; then
      read hrel eig dtmin dtmax < <(python3 -c "
import csv
rows=list(csv.DictReader(open('$odir/diagnostics.csv')))
h=max(abs(float(r['hamiltonian_rel_err'])) for r in rows)
e=max(abs(float(r['eig_max_abs_err'])) for r in rows)
ds=[float(r['dt']) for r in rows if float(r['dt'])>0]
print(f'{h:.3e} {e:.3e} {min(ds):.3e} {max(ds):.3e}')
")
    fi
    echo "    OK  steps=${steps:-}  err_rej=${rej_e:-}  maxH=${hrel:-}  maxEig=${eig:-}  dt=[${dtmin:-},${dtmax:-}]  wall=${wall}s"
    echo "$est,$ctrl,ok,${steps:-},${rej_e:-},${rej_s:-},${hrel:-},${eig:-},${dtmin:-},${dtmax:-},$wall," >> "$RESULTS"
  else
    local msg
    msg=$(grep -m1 -E 'CONFIGURATION ERROR|RUN ABORTED|not implemented|ERROR' "$TMPDIR/${tag}.log" | tr ',' ';' | cut -c1-200)
    echo "    FAIL(exit $rc)  $msg"
    echo "$est,$ctrl,fail($rc),,,,,,,,,$wall,\"$msg\"" >> "$RESULTS"
  fi
}

for est in "${ESTIMATORS[@]}"; do
  for ctrl in "${CONTROLLERS[@]}"; do
    run_one "$est" "$ctrl"
  done
done

echo ""
echo "Results written to: $RESULTS"
echo ""
column -s, -t < "$RESULTS" | head -60
