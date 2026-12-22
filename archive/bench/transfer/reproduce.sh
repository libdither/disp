#!/usr/bin/env bash
# Re-run each experiment in isolation. The checkout and published results stay unchanged.
set -euo pipefail

root="$(cd "$(dirname "$0")/../.." && pwd)"
cd "$root"
free -h
work="$(mktemp -d "${TMPDIR:-/tmp}/disp-replay-XXXXXX")"
printf 'Experiment directory %s\n' "$work"
export TMPDIR="$work" CARGO_TARGET_DIR="$work/boot" PYTHONDONTWRITEBYTECODE=1
export DISP_MEM_MAX="${DISP_MEM_MAX:-6G}" DISP_SWAP_MAX="${DISP_SWAP_MAX:-256M}"
export DISP_TIMEOUT="${DISP_TIMEOUT:-10800}"
cpu="${CPU:-$(python -c 'import os; print(min(os.sched_getaffinity(0)))')}"
jobs="${JOBS:-2}"
bench=bench/transfer

run() { scripts/capped.sh "$@"; }
pack() {
  export DISP_ROOT="$PWD"
  run "$work/compiler" self-build --with-optimizer -o "$work/$1"
  chmod +x "$work/$1"
}
suite() {
  local driver="$1" directory="$2"
  shift 2
  local options=()
  if [[ "$driver" != field ]]; then options+=(--jobs "$jobs"); fi
  for action in check build measure; do
    run python "$bench/$driver.py" "$action" "$work/$directory" --cpu "$cpu" "${options[@]}" "$@"
  done
}

if [[ ! -f .measured-library ]]; then
  python "$bench/frozen.py" "$work/src-shared"
  root="$work/src-shared"
  cd "$root"
fi
export DISP_ROOT="$root"
run scripts/bootstrap.sh --verify-fixpoint -o "$work/compiler"
pack current
run "$work/current" test --profile lib/flywheel/derive/*.test.disp \
  "$bench/training.test.disp" "$bench/extend/examples.test.disp" "$bench/frontend/examples.test.disp"

for stage in first final ordered; do
  python "$bench/initial.py" "$work/src-$stage" --stage "$stage"
done
(
  cd "$work/src-first"
  pack original
  run python "$bench/study.py" freeze "$work/initial" --compiler "$work/original"
  suite study initial --suite holdout
  suite study initial --suite confirmation
  run python "$bench/extend.py" freeze "$work/initial"
  suite extend initial
  suite field initial
)
(
  cd "$work/src-final"
  pack fitted
  run python "$bench/study.py" freeze "$work/selector" --compiler "$work/fitted"
  run python "$bench/extend.py" freeze "$work/selector"
  run python "$bench/check_state.py" "$work/selector/extended"
  suite field selector
  suite extend selector
  suite followup selector
  for control in retention fixed inventory; do
    run python "$bench/$control.py" "$work/selector" --jobs "$jobs"
  done
  run python "$bench/repeat.py" "$work/selector"
  suite compositions selector
  suite followup selector --suite distance
)
(
  cd "$work/src-ordered"
  pack proof
  run python "$bench/replay.py" "$work/selector" "$work/ordered" --compiler "$work/proof"
  suite followup ordered --suite distance
  suite followup ordered --suite challenge
)
run python "$bench/replay.py" "$work/selector" "$work/shared" --compiler "$work/current"
suite followup shared --suite distance
suite followup shared --suite sharing
suite followup shared --suite corpus
run python "$bench/retention.py" "$work/shared" --all --jobs "$jobs"
run python "$bench/repeat.py" "$work/shared" --suite sharing
run python "$bench/small_trees.py" "$work/initial" "$work/selector" --jobs "$jobs" --shared "$work/shared"
run python "$bench/growth.py" "$work/ordered" "$work/shared" --cpu "$cpu"
runs=("$work/initial" "$work/selector" "$work/ordered" "$work/shared")
python "$bench/audit.py" --runs "${runs[@]}"
python "$bench/report.py" --runs "${runs[@]}" --out "$work/report.html"
printf 'Report %s/report.html\n' "$work"
