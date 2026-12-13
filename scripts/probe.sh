#!/usr/bin/env bash
# Check a snippet in the native frontend. -r imports just the raw prelude.
# -p 'x,y*' prints bindings without running the program or its tests.
set -euo pipefail
root="$(cd "$(dirname "$0")/.." && pwd)"
header='open use "lib/surface.disp"'
limit=120 mem=6G print=''
while getopts "rp:t:m:" opt; do
  case "$opt" in
    r) header='open use raw "lib/prelude.disp"' ;;
    p) print="$OPTARG" ;;
    t) limit="$OPTARG" ;;
    m) mem="$OPTARG" ;;
    *) exit 2 ;;
  esac
done
shift $((OPTIND-1))
compiler="$("$root/bin/disp" --compiler-path)"
tmp="$(mktemp -d "${TMPDIR:-/tmp}/disp-probe.XXXXXX")"
trap 'rm -rf "$tmp"' EXIT
printf '%s\n%s\n' "$header" "${1:-$(cat)}" > "$tmp/probe.test.disp"
args=(test --verify --profile)
if [[ -n "$print" ]]; then args=(run "--print=$print"); fi
export DISP_ROOT="$root" DISP_MEM_MAX="$mem" DISP_SWAP_MAX=256M DISP_TIMEOUT="$limit"
status=0
"$root/scripts/capped.sh" python "$root/scripts/rss_run.py" timeout "$limit" \
  "$compiler" "${args[@]}" "$tmp/probe.test.disp" > "$tmp/result" 2>&1 || status=$?
cat "$tmp/result"
if [[ $status -eq 0 && -n "$print" ]]; then verdict="PRINTED"
elif [[ $status -eq 0 ]]; then verdict="ACCEPTED"
elif [[ $status -eq 124 ]]; then verdict="TIMEOUT (no verdict)"
elif [[ $status -eq 137 || $status -eq 247 ]]; then verdict="KILLED (possible OOM, no verdict)"
elif grep -Eq 'kernel verification failed|rejected by its guard|unverified checker' "$tmp/result"; then verdict="REJECTED"
elif grep -Eq 'test #[0-9]+ failed' "$tmp/result"; then verdict="FAILED (tests)"
else verdict="ERROR"; fi
echo "== $verdict (exit $status, memory cap $mem)"
exit "$status"
