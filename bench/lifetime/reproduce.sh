#!/usr/bin/env bash
# Replay this study against the checked-in sources. No compiler cache or previous image is used.
set -euo pipefail
if [[ $# -gt 1 && ( ( "$1" != all && "$1" != order ) || $# -ne 2 || -z "${2:-}" || -e "$2" ) ]]; then
    echo "Only all and order accept a second argument. Choose a new output file." >&2
    exit 2
fi
output=${2:+$(realpath -m "$2")}
cd "$(dirname "$0")/../.."
capped="$PWD/scripts/capped.sh"
bench=bench/lifetime
mode=${1:-audit}
case "$mode" in
    audit) exec python -B "$bench/audit.py" ;;
    check|repeat|all|order) ;;
    *) echo "usage: $0 [audit|check|repeat|all|order [new-results.json.gz]]" >&2; exit 2 ;;
esac

free -h
tmp=$(mktemp -d "${TMPDIR:-/tmp}/disp-lifetime-XXXXXX")
trap 'rm -rf -- "$tmp"' EXIT
export TMPDIR="$tmp" CARGO_TARGET_DIR="$tmp/boot" DISP_ROOT="$PWD" PYTHONDONTWRITEBYTECODE=1
export DISP_MEM_MAX=4G DISP_SWAP_MAX=256M DISP_TIMEOUT=2400
compiler="$tmp/disp"
exe="$tmp/runner"
receipts="$tmp/receipts"
"$capped" scripts/bootstrap.sh --verify-fixpoint -o "$compiler"
"$capped" "$compiler" lint "$bench"
"$capped" "$compiler" test --profile --verify "$bench"
"$capped" "$compiler" build --verify --target=x86-elf -o "$exe" "$bench/run.disp"
chmod +x "$exe"
sha256sum "$compiler" "$exe"
"$capped" python "$bench/checks.py" "$exe"

# Dropping a predicate must fail the imported proof before the tests execute.
mkdir -p "$tmp/$bench"
cp -R lib core "$tmp/"
cp "$bench"/fusion{,.test}.disp "$tmp/$bench/"
(
    cd "$tmp"
    export DISP_ROOT="$PWD"
    sed -i 's/q(x) && p(x)/q(x)/' "$bench/fusion.disp"
    status=0
    "$capped" "$compiler" test --verify --profile "$bench/fusion.test.disp" >negative.log 2>&1 || status=$?
    cat negative.log
    [[ "$status" = 1 ]]
    grep -Fq 'kernel verification failed: swap, Fusion.correct, Fusion.sampled_correct' negative.log
)

if [[ "$mode" = check ]]; then exit 0; fi
export DISP_MEM_MAX=3G DISP_TIMEOUT=129600
cpu=${CPU:-$(python -c 'import os; print(min(os.sched_getaffinity(0)))')}
if [[ "$mode" = order ]]; then
    "$capped" taskset -c "$cpu" python "$bench/row_order.py" --measure "$exe" --work "$receipts"
    python "$bench/row_order.py" --work "$receipts" --archive "${output:-$tmp/order.json.gz}"
    cd "$bench"
    python - "$receipts" <<'PY'
from pathlib import Path
from sys import argv
from audit import compare, read
from row_order import ARCHIVE
records = read(ARCHIVE)["records"]
for path in sorted(Path(argv[1]).glob("*.json")):
    compare(records, path)
    print("Matched", path.name)
PY
    exit 0
fi
measure_stream() {
    "$capped" taskset -c "$cpu" python "$bench/measure.py" "$1" "$exe" "$receipts"
}
measure_stream repeat
if [[ "$mode" = all ]]; then
    cp "$bench"/*.disp "$tmp/$bench/"
    (
        cd "$tmp"
        export DISP_ROOT="$PWD"
        sed -i -e '/^open use .*machine.disp"$/a open use "../../lib/search/evaluator_machine.disp"' \
            -e 's/^let meter := .*/let meter := Evaluator.machine/' "$bench/lifetime.disp"
        "$capped" "$compiler" build --verify --target=x86-elf -o "$tmp/standard" "$bench/run.disp"
        chmod +x "$tmp/standard"
    )
    "$capped" python "$bench/checks.py" "$exe" "$tmp/standard"
    measure_stream reference
    measure_stream intervene
    measure_stream native
    python "$bench/audit.py" --pack "$receipts" --archive "${output:-$tmp/fresh.json.gz}"
fi
python "$bench/audit.py" --compare "$receipts"/*.json
