#!/usr/bin/env bash
# Power-Hierarchy Extension Kernels (`core/power_kernels.disp`) verification runner:
#   1. Lockfile freshness (`npx tsx core/export_ext.ts --check`)
#   2. Disp 10-tier runtime & anti-cheat test suite (`core/power_kernels.test.disp`)
#   3. Lean 4 proofs (`core/lean/{ExtSpec,ExtProofs}.lean`)
#   4. Rocq 9 proofs (`core/rocq/{ExtSpec,ExtProofs}.v`)
#
# Usage:
#   ./core/verify_ext.sh           # run all 4 stages
#   ./core/verify_ext.sh --strict  # also check zero sorry/Admitted and zero extra axioms
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"

STRICT=0
for arg in "$@"; do
  case "$arg" in
    --strict) STRICT=1 ;;
    *) echo "Unknown flag: $arg" >&2; exit 2 ;;
  esac
done

find_tool() {
  local name="$1" env_var="$2" nix_glob="$3"
  if [ -n "${!env_var:-}" ] && [ -x "${!env_var}" ]; then printf '%s\n' "${!env_var}"; return 0; fi
  if command -v "$name" >/dev/null 2>&1; then command -v "$name"; return 0; fi
  local candidate
  # shellcheck disable=SC2086
  candidate=$(ls -d $nix_glob 2>/dev/null | sort -V | tail -n 1 || true)
  if [ -n "$candidate" ] && [ -x "$candidate" ]; then printf '%s\n' "$candidate"; return 0; fi
  return 1
}

echo "==> [1/4] Checking core/power_kernels.lock.json freshness..."
npx tsx core/export_ext.ts --check

echo "==> [2/4] Running core/power_kernels.test.disp..."
if command -v systemd-run >/dev/null 2>&1 && [ -n "${XDG_RUNTIME_DIR:-}" ]; then
  systemd-run --user --scope -q -p MemoryMax=4G -p MemorySwapMax=1G timeout 60s npx tsx src/run.ts --stats core/power_kernels.test.disp
else
  timeout 60s npx tsx src/run.ts --stats core/power_kernels.test.disp
fi

echo "==> [3/4] Compiling Lean 4 extension proofs (ExtSpec + ExtProofs)..."
LEAN_EXE="$(find_tool lean LEAN_BIN '/nix/store/*-lean4-*/bin/lean')" || {
  echo "ERROR: lean binary not found" >&2; exit 1
}
if awk '
  {
    line = $0; gsub(/\/-[^-]*-\//, "", line)
    if (in_comment) { if (sub(/.*-\//, "", line)) in_comment = 0; else next }
    if (sub(/\/-.*/, "", line)) in_comment = 1
    sub(/--.*/, "", line)
    if (line ~ /(^|[^[:alnum:]_])(sorry|admit|axiom)([^[:alnum:]_]|$)/) found = 1
  }
  END { exit(found ? 0 : 1) }
' core/lean/ExtSpec.lean; then
  echo "ERROR: core/lean/ExtSpec.lean must contain only statements" >&2; exit 1
fi
TMP_LEAN="$(mktemp -d "${TMPDIR:-/tmp}/disp-ext-lean-XXXXXX")"
trap 'rm -rf "$TMP_LEAN"' EXIT
for m in Tree KernelTree Lift KernelLift Spec Sem Model Sound Proofs ExtSpec; do
  LEAN_PATH="$TMP_LEAN" "$LEAN_EXE" -o "$TMP_LEAN/$m.olean" "core/lean/$m.lean"
done
LEAN_OUT="$(LEAN_PATH="$TMP_LEAN" "$LEAN_EXE" core/lean/ExtProofs.lean 2>&1)" || {
  printf '%s\n' "$LEAN_OUT" >&2; exit 1
}
printf '%s\n' "$LEAN_OUT"
rm -rf "$TMP_LEAN"
trap - EXIT

if [ "$STRICT" = "1" ]; then
  if printf '%s\n' "$LEAN_OUT" | grep -q "sorryAx"; then
    echo "ERROR: --strict failed — sorryAx present in Lean ExtProofs.lean" >&2; exit 1
  fi
  for thm in DispCore.extUncondProofs DispCore.extRelProofs; do
    AX="$(printf '%s\n' "$LEAN_OUT" | tr '\n' ' ' | sed -n "s/.*'$thm' depends on axioms: \[\([^]]*\)\].*/\1/p")"
    if [ -z "$AX" ] && ! printf '%s\n' "$LEAN_OUT" | grep -q "'$thm' does not depend on any axioms"; then
      echo "ERROR: --strict failed — missing axiom audit for $thm" >&2; exit 1
    fi
    for ax in $(printf '%s' "$AX" | tr ',' ' '); do
      case "$ax" in
        propext|Quot.sound) ;;
        *) echo "ERROR: --strict failed — $thm depends on axiom $ax" >&2; exit 1 ;;
      esac
    done
  done
fi

echo "==> [4/4] Compiling Rocq 9 extension proofs (ExtSpec + ExtProofs)..."
ROCQ_EXE="$(find_tool rocq ROCQ_BIN '/nix/store/*-rocq-*/bin/rocq')" || {
  echo "ERROR: rocq binary not found" >&2; exit 1
}
if awk '
  {
    line = $0; gsub(/\(\*[^*]*\*\)/, "", line)
    if (in_comment) { if (sub(/.*\*\)/, "", line)) in_comment = 0; else next }
    if (sub(/\(\*.*/, "", line)) in_comment = 1
    if (line ~ /(^|[^[:alnum:]_])(Admitted|Axiom)([^[:alnum:]_]|$)/) found = 1
  }
  END { exit(found ? 0 : 1) }
' core/rocq/ExtSpec.v; then
  echo "ERROR: core/rocq/ExtSpec.v must contain only statements" >&2; exit 1
fi
TMP_ROCQ="$(mktemp -d "${TMPDIR:-/tmp}/disp-ext-rocq-XXXXXX")"
trap 'rm -rf "$TMP_ROCQ"' EXIT
cp core/rocq/*.v "$TMP_ROCQ/"
for m in Tree KernelTree Lift KernelLift Spec Sem Model Sound Proofs ExtSpec; do
  "$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/$m.v"
done
ROCQ_OUT="$("$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/ExtProofs.v" 2>&1)"
printf '%s\n' "$ROCQ_OUT"
rm -rf "$TMP_ROCQ"
trap - EXIT

if [ "$STRICT" = "1" ]; then
  CLOSED_COUNT="$(printf '%s\n' "$ROCQ_OUT" | grep -c "Closed under the global context" || true)"
  if [ "$CLOSED_COUNT" -ne 15 ]; then
    echo "ERROR: --strict failed — expected 15 'Closed under the global context' lines, got $CLOSED_COUNT" >&2
    exit 1
  fi
fi

echo "==> core/verify_ext.sh PASSED!"
