#!/usr/bin/env bash
# Rebuild measured compilers from the archived source changes and repeat a study.
# Keep the measurements in scratch. None of these steps writes to the input tree.
set -euo pipefail

goal="${1:-windows}"
case "$goal" in
  windows|chains|cost|payback|witnesses|pairs|proofs|integrated|policy|sample|typed|upgrade|generations|activation|factorial|indexing|dual|forward|stream|portable|codecs|scales|paths|forest|callers|all) ;;
  *) echo 'Usage: supplement.sh [windows|chains|cost|payback|witnesses|pairs|proofs|integrated|policy|sample|typed|upgrade|generations|activation|factorial|indexing|dual|forward|stream|portable|codecs|scales|paths|forest|callers|all]' >&2; exit 2 ;;
esac
root="$(cd "$(dirname "$0")/../.." && pwd)"
bench=bench/transfer
cpu="${CPU:-4}"
second="${SECOND_CPU:-2}"
jobs="${JOBS:-2}"
cd "$root"
free -h
python - "$goal" "$cpu" "$second" <<'PY'
import os, sys
from pathlib import Path
goal = sys.argv[1]
a, b = map(int,sys.argv[2:])
if {a,b} - os.sched_getaffinity(0) or a == b:
    raise SystemExit("Set CPU and SECOND_CPU to two different allowed logical CPUs")
if goal in ("pairs", "all") and (a,b) != (4,2):
    raise SystemExit("The archived representation histories use CPU 2 and CPU 4. Use the default core numbers.")
if goal in ("windows","chains","cost","sample","typed","activation","factorial","indexing","dual","forward","stream","codecs","scales","forest","upgrade","generations","all"):
    def siblings(i):
        topology = Path(f"/sys/devices/system/cpu/cpu{i}/topology/thread_siblings_list")
        return topology.read_text() if topology.is_file() else i
    if siblings(a) == siblings(b):
        raise SystemExit("Use different physical cores for the two passes")
PY
work="$(mktemp -d "${TMPDIR:-/tmp}/disp-transfer-XXXXXX")"
printf 'Experiment directory %s\n' "$work"
export DISP_TRANSFER_SOURCE="$root"
export TMPDIR="$work" CARGO_TARGET_DIR="$work/boot" PYTHONDONTWRITEBYTECODE=1
export DISP_MEM_MAX="${DISP_MEM_MAX:-6G}" DISP_SWAP_MAX="${DISP_SWAP_MAX:-256M}"
export DISP_TIMEOUT="${DISP_TIMEOUT:-25200}"

run() { "$root/scripts/capped.sh" "$@"; }
restore() {
  if [[ ! -d "$work/src-$1" ]]; then
    python "$root/$bench/frozen.py" "$work/src-$1" --version "$1"
  fi
  cd "$work/src-$1"
  export DISP_ROOT="$PWD"
}
compiler() {
  restore "$1"
  local builder=lean
  if [[ "$1" == shared ]]; then builder=old; fi
  if [[ "$1" == forward ]]; then builder=lean-forward; fi
  if [[ ! -x "$work/$builder" ]]; then
    run scripts/bootstrap.sh --verify-fixpoint -o "$work/$builder"
  fi
  if [[ ! -x "$work/opt-$1" ]]; then
    run "$work/$builder" self-build --with-optimizer -o "$work/opt-$1"
    chmod +x "$work/opt-$1"
  fi
}

# The first three builds take the old training receipts unchanged.
build_chain() {
  local suite="$1" stage="$2" folder="$3"
  shift 3
  compiler "$stage"
  run python "$bench/chain_trials.py" --suite "$suite" --prepare "$folder" --compiler "$work/opt-$stage"
  run python "$bench/chain_trials.py" --suite "$suite" --build "$folder" --jobs "$jobs" "$@"
}
time_chain() {
  local suite="$1" where="$2" result="$3"
  shift 3
  for core in "$cpu" "$second"; do
    run python "$bench/chain_trials.py" --suite "$suite" --measure "$where" \
      --earlier "$work/$suite-inline" --cpu "$core" "$@"
  done
  local data="$where/extended/$suite"
  python "$bench/chain_trials.py" --pack "$data/cpu-$cpu.json" "$data/cpu-$second.json" \
    --save "$work/$result.json.gz"
}
matrix() {
  local suite="$1"
  local v1="$work/$suite-inline" v2="$work/$suite-chain" v3="$work/$suite-helpers"
  compiler helpers
  build_chain "$suite" inline "$v1" --first-only
  if [[ "$suite" == chains ]]; then
    build_chain chains chain "$v2"
    time_chain chains "$v2" chains
  else
    build_chain windows chain "$v2" --first-only
  fi
  build_chain "$suite" helpers "$v3"
  if [[ "$suite" == chains ]]; then
    time_chain chains "$v3" helpers --partial "$v2"
    return
  fi
  time_chain windows "$v3" windows --partial "$v2"
  local controls=(--subjects "$v3/extended/windows" --earlier "$v1/extended/windows" --partial "$v2/extended/windows")
  run python "$bench/robustness.py" "${controls[@]}" --out "$work/inputs.json"
  run python "$bench/robustness.py" "${controls[@]}" --tuples --windows "$work/windows.json.gz" \
    --out "$work/tuples.json.gz"
  for core in "$cpu" "$second"; do
    run python "$bench/robustness.py" "${controls[@]}" --cpu "$core" --out "$work/miss-$core.json"
  done
  python "$bench/robustness.py" --windows "$work/windows.json.gz" --pack \
    "$work/inputs.json" "$work/miss-$cpu.json" "$work/miss-$second.json" --out "$work/robustness.json.gz"
  if [[ "$goal" == cost || "$goal" == all ]]; then
    run python "$bench/expense.py" --collect "$v3/extended" --out "$work/cost" --cpu "$cpu"
    python "$bench/expense.py" --pack "$work/cost" --windows "$work/windows.json.gz" --out "$work/expense.json.gz"
    run python "$bench/ranking.py" --build "$work/unranked" --lean "$work/lean"
    run python "$bench/ranking.py" --collect "$v3/extended" --cpu "$cpu" \
      --control "$work/unranked/stored" --out "$work/ranking"
    python "$bench/ranking.py" --pack "$work/ranking" --windows "$work/windows.json.gz" \
      --out "$work/ranking.json.gz"
  fi
}

pairs() {
  compiler shared
  local i=0
  for core in 2 4; do
    local args=() experiment="$work/form-$core"
    if [[ "$i" == 1 ]]; then args=(--archive "$bench/results/replication.json.gz"); fi
    run python "$bench/representations.py" --prepare "$experiment" --compiler "$work/opt-shared" "${args[@]}"
    for phase in check build measure; do
      run python "$bench/followup.py" "$phase" "$experiment" --suite encoding --jobs "$jobs" --cpu "$core"
    done
    if [[ "$i" == 0 ]]; then run python "$bench/fixed.py" "$experiment" --suite encoding --jobs "$jobs"; fi
    i=1
  done
  python "$bench/representations.py" --pack "$work/form-2" "$work/form-4" --save "$work/encodings.json.gz"
  for stage in proof condition; do
    compiler "$stage"
    local branch="$work/branch-$stage"
    run python "$bench/branches.py" --prepare "$branch" --compiler "$work/opt-$stage"
    run python "$bench/followup.py" check "$branch" --suite conditions
    run python "$bench/followup.py" build "$branch" --suite conditions --jobs "$jobs"
    run python "$bench/followup.py" measure "$branch" --suite conditions --cpu "$cpu"
  done
  python "$bench/branches.py" --pack "$work/branch-proof" "$work/branch-condition" --save "$work/conditions.json.gz"
  run python "$bench/fixed.py" "$work/branch-condition" --suite conditions --jobs "$jobs"
  python "$bench/fixed.py" "$work" --pack "$work/constant.json.gz"
  for stage in private compose; do
    compiler "$stage"
    local pipe="$work/pipeline-$stage" prev=()
    if [[ "$stage" == compose ]]; then prev=(--earlier "$work/pipeline-private"); fi
    run python "$bench/pipeline_trials.py" --prepare "$pipe" --compiler "$work/opt-$stage"
    run python "$bench/followup.py" check "$pipe" --suite pipelines
    run python "$bench/followup.py" build "$pipe" --suite pipelines --jobs "$jobs"
    run python "$bench/pipeline_trials.py" --measure "$pipe" --cpu "$cpu" "${prev[@]}"
  done
  python "$bench/pipeline_trials.py" --pack "$work/pipeline-private" "$work/pipeline-compose" --save "$work/pipelines.json.gz"
}

proofs() {
  compiler proof
  local p="$work/strategies" e="$work/engines"
  run python "$bench/proof_trials.py" --prepare "$p" --compiler "$work/opt-proof"
  run python "$bench/check_proofs.py" --compiler "$work/opt-proof" --state-dir "$p/extended/guided"
  run python "$bench/proof_trials.py" --build "$p" --jobs "$jobs"
  run python "$bench/proof_trials.py" --measure "$p" --cpu "$cpu"
  run python "$bench/proof_trials.py" --compare "$p" --cpu "$cpu"
  python "$bench/proof_trials.py" --pack "$p" --save "$work/proofs.json.gz"
  run python "$bench/engines.py" --make-control "$work/ablation" --lean "$work/lean" --optimizer "$work/opt-proof"
  run python "$bench/engines.py" --study "$p" --profile "$e"
  run python "$bench/engines.py" --study "$p" --compare "$e" --control "$work/ablation/control" --cpu "$cpu"
  python "$bench/engines.py" --study "$p" --pack "$e" --save "$work/engines.json.gz"
  run python "$bench/engines.py" --study "$p" --guide "$work/guide-control" --control "$work/ablation/control" \
    --cpu "$cpu" --save "$work/guide-control.json.gz"
}

integrated() {
  local name="$1" stage="$2" where="$work/$1"
  compiler "$stage"
  run python "$bench/integrated.py" --learn "$where" --compiler "$work/opt-$stage" --cpu "$cpu"
  run python "$bench/check_proofs.py" --compiler "$work/opt-$stage" --state-dir "$where/active/store"
  run python "$bench/integrated.py" --build "$where" --jobs "$jobs"
  run python "$bench/integrated.py" --measure "$where" --cpu "$cpu"
  python "$bench/integrated.py" --pack "$where" --save "$work/$name.json.gz"
}

if [[ "$goal" == all || "$goal" == pairs ]]; then pairs; fi
if [[ "$goal" == all || "$goal" == proofs ]]; then proofs; fi
if [[ "$goal" == all || "$goal" == integrated ]]; then
  integrated integrated proof
  integrated repaired helpers
  bodies=()
  if [[ -d "$work/form-2" ]]; then bodies=(--encoding "$work/form-2/extended"); fi
  run python "$bench/recheck.py" --collect "$work/repaired" --jobs "$jobs" --out "$work/later"
  python "$bench/recheck.py" --pack "$work/later" --regression "$work/repaired.json.gz" \
    "${bodies[@]}" --out "$work/recheck.json.gz"
fi
if [[ "$goal" == all || "$goal" == policy || "$goal" == activation || "$goal" == sample || "$goal" == typed || "$goal" == upgrade || "$goal" == generations ]]; then
  compiler helpers
  run python "$bench/policies.py" --run "$work/recipe" --compiler "$work/opt-helpers" \
    --cpu "$cpu" --out "$work/policy.json.gz"
fi
if [[ "$goal" == all || "$goal" == sample ]]; then
  for core in "$cpu" "$second"; do
    run python "$bench/sample.py" --policy "$work/policy.json.gz" --collect "$work/sample-$core" \
      --compiler "$work/opt-helpers" --cpu "$core"
  done
  python "$bench/sample.py" --policy "$work/policy.json.gz" --pack "$work/sample-$cpu" "$work/sample-$second" \
    --out "$work/sample.json.gz"
fi
if [[ "$goal" == all || "$goal" == typed ]]; then
  run python "$bench/sample.py" --typed --policy "$work/policy.json.gz" --qualify "$work/original" \
    --compiler "$work/opt-helpers" --cpu "$cpu"
  compiler typed
  for core in "$cpu" "$second"; do
    run python "$bench/sample.py" --typed --policy "$work/policy.json.gz" --collect "$work/typed-$core" \
      --compiler "$work/opt-typed" --cpu "$core"
  done
  python "$bench/sample.py" --typed --policy "$work/policy.json.gz" --reference "$work/original" \
    --pack "$work/typed-$cpu" "$work/typed-$second" --out "$work/typed.json.gz"
  restore helpers
fi
if [[ "$goal" == all || "$goal" == upgrade || "$goal" == generations ]]; then
  state="$work/compiler-study"
  run python "$bench/upgrade.py" --start "$work/recipe/state" --state "$state" --compiler "$work/opt-helpers" --cpu "$cpu"
  observations=()
  for core in "$cpu" "$second"; do
    run python "$bench/upgrade.py" --measure "$work/upgrade-$core" --state "$state" --cpu "$core"
    observations+=("$work/upgrade-$core")
    if grep -q '^rejected ' "$state/$(cat "$state/compiler-latest")"; then break; fi
  done
  python "$bench/upgrade.py" --pack "${observations[@]}" --out "$work/upgrade.json.gz"
fi
if [[ "$goal" == all || "$goal" == generations ]]; then
  run python "$bench/generations.py" --continue-from "$work/compiler-study" --state "$work/next" \
    --first "$work/upgrade.json.gz" --policy "$work/policy.json.gz" --compiler "$work/opt-helpers" \
    --cpu "$cpu" --out "$work/generations.json.gz"
fi
if [[ "$goal" == all || "$goal" == activation ]]; then
  trial="$work/activation"
  run python "$bench/activation.py" "$trial" --lean "$work/lean" --cpu "$cpu"
  options=(--selection "$trial/selection.json" --policy "$work/policy.json.gz")
  for core in "$cpu" "$second"; do
    run python "$bench/native_trials.py" "${options[@]}" --measure "$trial/cpu-$core" --cpu "$core" \
      --parent "$trial/source/parent" --compiler "$work/opt-helpers" --state "$trial/state"
  done
  python "$bench/native_trials.py" "${options[@]}" --pack "$trial/cpu-$cpu" "$trial/cpu-$second" \
    --out "$work/activation.json.gz"
fi
if [[ "$goal" == all || "$goal" == callers ]]; then
  compiler helpers
  run python "$bench/callers.py" --current --collect "$work/callers" --compiler "$work/opt-helpers" --jobs "$jobs"
fi
if [[ "$goal" == all || "$goal" == chains ]]; then matrix chains; fi
if [[ "$goal" == all || "$goal" == windows || "$goal" == cost ]]; then matrix windows; fi
if [[ "$goal" == witnesses || "$goal" == all || "$goal" == payback ]]; then
  compiler helpers
  reference=()
  if [[ "$goal" == all ]]; then reference=(--windows "$work/windows.json.gz"); fi
  if [[ "$goal" != payback ]]; then
    run python "$bench/witness.py" "$work/witnesses" --compiler "$work/lean" --record --negative "${reference[@]}"
  fi
  if [[ "$goal" != witnesses ]]; then
    if [[ "$goal" == all ]]; then reference+=(--controls "$work/expense.json.gz"); fi
    run python "$bench/payback.py" --run "$work/requests" --compiler "$work/opt-helpers" --cpu "$cpu" \
      --archive "$work/payback.json.gz" "${reference[@]}"
  fi
fi
if [[ "$goal" == all || "$goal" == factorial ]]; then
  compiler helpers
  run python "$bench/factorial.py" --run "$work/factorial" --lean "$work/lean" \
    --cpu "$cpu" "$second" --out "$work/factorial.json.gz"
fi
if [[ "$goal" == all || "$goal" == indexing ]]; then
  compiler helpers
  run python "$bench/index_trials.py" --run "$work/indexing" --compiler "$work/opt-helpers" \
    --cpu "$cpu" "$second" --out "$work/indexing.json.gz"
fi
if [[ "$goal" == all || "$goal" == dual || "$goal" == forward || "$goal" == stream ]]; then
  compiler producer
  refs=()
  if [[ "$goal" == all ]]; then refs=(--index "$work/indexing.json.gz"); fi
  if [[ "$goal" == all || "$goal" == dual ]]; then
    run python "$bench/dual_trials.py" --run "$work/dual" --compiler "$work/opt-producer" \
      --lean "$work/lean" --cpu "$cpu" "$second" --out "$work/dual.json.gz" "${refs[@]}"
    refs+=(--dual "$work/dual.json.gz")
  fi
  if [[ "$goal" != dual ]]; then
    compiler forward
    run python "$bench/forward_trials.py" --run "$work/forward" --compiler "$work/opt-forward" \
      --basecase "$work/opt-producer" --lean "$work/lean-forward" --cpu "$cpu" "$second" \
      --out "$work/forward.json.gz" "${refs[@]}"
    if [[ "$goal" != forward ]]; then
      run python "$bench/stream.py" --build "$work/forward/build" --cpu "$cpu" \
        --reference "$work/forward.json.gz" "${refs[@]}" --out "$work/stream.json.gz"
    fi
  fi
fi
if [[ "$goal" == all || "$goal" == portable ]]; then
  compiler forward
  cd "$root"
  export DISP_ROOT="$root"
  refs=()
  if [[ "$goal" == all ]]; then
    refs=(--index "$work/indexing.json.gz" --dual "$work/dual.json.gz" --forward "$work/forward.json.gz")
  fi
  run python "$bench/portable.py" "$work/portable" --compiler "$work/lean-forward" --record --negative "${refs[@]}"
fi
if [[ "$goal" == all || "$goal" == codecs || "$goal" == scales || "$goal" == paths || "$goal" == forest ]]; then
  compiler forward
  if [[ "$goal" != paths ]]; then
    run python "$bench/codecs_study.py" --run "$work/codecs" --stock "$work/opt-forward" \
      --lean "$work/lean-forward" --cpu "$cpu" "$second" --archive "$work/codecs.json.gz"
  fi
  if [[ ( "$goal" == all || "$goal" == scales ) && -e "$work/codecs.json.gz" ]]; then
    run python "$bench/scales.py" --builds "$work/codecs/programs" --codecs "$work/codecs.json.gz" \
      --archive "$work/scales.json.gz"
  fi
  if [[ "$goal" == all || "$goal" == paths ]]; then
    run python "$bench/proof_paths.py" --run "$work/paths" --lean "$work/lean-forward" \
      --cpu "$cpu" --archive "$work/proof-paths.json.gz"
  fi
  if [[ "$goal" == all || "$goal" == forest ]]; then
    test -s "$work/codecs.json.gz" || { echo 'No validated native I/O selection for the tree study.' >&2; exit 1; }
    existing=()
    if [[ "$goal" == all ]]; then
      existing=(--bank "$work/forward/inventory/stored" --recorder "$work/portable/source/optimizer" --checker "$work/portable/checker")
    fi
    run python "$bench/forest_trials.py" --run "$work/forest" --codecs "$work/codecs" \
      --lean "$work/lean-forward" --stock "$work/opt-forward" --cpu "$cpu" "$second" \
      --archive "$work/forest.json.gz" "${existing[@]}"
    run python "$bench/proof_order.py" --run "$work/order" --codecs "$work/codecs" \
      --packer "$work/forest/combined/candidate/packer" --cpu "$cpu" --archive "$work/proof-order.json.gz"
  fi
fi
printf 'Verified result archives in %s\n' "$work"
