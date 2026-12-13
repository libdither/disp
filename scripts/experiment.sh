#!/usr/bin/env bash
# Try one edit in a private source copy with the current compiler.
# experiment.sh [-s OLD -r NEW]... [-f SUITE]... [-t SECONDS] [-m RAM] FILE [NAME] < definition
# Every run starts a fresh process. The test_ns samples time each test expression.
set -euo pipefail
root="$(cd "$(dirname "$0")/.." && pwd)"
limit=300 mem=6G suites=() before=() after=()
while getopts "cs:r:f:t:m:h" opt; do
  case "$opt" in
    c) ;; # Native runs already start cold.
    s) before+=("$OPTARG") ;;
    r) after+=("$OPTARG") ;;
    f) suites+=("$OPTARG") ;;
    t) limit="$OPTARG" ;;
    m) mem="$OPTARG" ;;
    h) sed -n '2,4p' "$0"; exit ;;
    *) exit 2 ;;
  esac
done
shift $((OPTIND-1))
if (( $# < 1 || $# > 2 || ${#before[@]} != ${#after[@]} || ($# == 1 && ${#before[@]} == 0) )); then
  sed -n '2,4p' "$0" >&2
  exit 2
fi
source_path="$(realpath --relative-to="$root" "$1")"
case "$source_path" in core/*.disp|lib/*.disp) ;; *) echo "expected a core or library source" >&2; exit 2 ;; esac
if (( ${#suites[@]} == 0 )); then suites=(core/kernel.test.disp lib/tests/core_stack.test.disp); fi
compiler="$("$root/bin/disp" --compiler-path)"
tmp="$(mktemp -d "${TMPDIR:-/tmp}/disp-experiment.XXXXXX")"
trap 'rm -rf "$tmp"' EXIT
cp -R "$root"/{core,lib,IDEAS.disp,GRADUAL.disp} "$tmp/"
name="${2:-}"
if [[ -n "$name" ]]; then cat > "$tmp/replacement"; fi
cd "$tmp"
python - "$source_path" "$name" "${#before[@]}" "${before[@]}" "${after[@]}" <<'PY'
from pathlib import Path
import re
import sys

path, name, n = Path(sys.argv[1]), sys.argv[2], int(sys.argv[3])
src = path.read_text()
if name:
    repl = Path("replacement").read_text().strip()
    if not repl:
        sys.exit("empty replacement")
    lines = src.split("\n")
    head = re.compile(r"^(?:raw\s+)?(?:let\s+)?(?:rec\s+)?" + re.escape(name) + r"\s*:")
    starts = [i for i, line in enumerate(lines) if head.match(line)]
    if len(starts) != 1:
        sys.exit(f"expected one definition of {name!r}, found {len(starts)}")
    i = starts[0]
    end = next((j for j in range(i + 1, len(lines)) if re.match(r"^[A-Za-z_]|^//", lines[j])), len(lines))
    lines[i:end] = [repl, ""]
    src = "\n".join(lines)
for old, new in zip(sys.argv[4:4+n], sys.argv[4+n:], strict=True):
    if src.count(old) != 1:
        sys.exit(f"expected one occurrence of {old!r}, found {src.count(old)}")
    src = src.replace(old, new)
path.write_text(src)
PY
diff -u "$root/$source_path" "$source_path" || [[ $? == 1 ]]
export DISP_ROOT="$tmp" DISP_MEM_MAX="$mem" DISP_SWAP_MAX=256M DISP_TIMEOUT="$limit"
status=0
for suite in "${suites[@]}"; do
  "$root/scripts/capped.sh" python "$root/scripts/rss_run.py" timeout "$limit" \
    "$compiler" test --profile "$suite" || status=$?
done
exit "$status"
