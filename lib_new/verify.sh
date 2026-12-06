#!/usr/bin/env bash
# Verified blessed core (`B`) end-to-end verification runner:
#   1. Export freshness (`npx tsx lib_new/export.ts --check`)
#   2. Disp runtime & exploit test suite (`lib_new/B.test.disp`)
#   3. Lean 4 compilation (`Tree`, `BTree`, `Lift`, `BLift`, `Spec`, `Sem`, `Model`, `Sound`, `Proofs.lean`)
#   4. Rocq 9 compilation (the same modules, then `Proofs.v`)
#
# Usage:
#   ./lib_new/verify.sh                # run all 4 stages
#   ./lib_new/verify.sh --strict       # also verify zero sorry/Admitted and zero extra axioms
#   ./lib_new/verify.sh --export       # export freshness check only
#   ./lib_new/verify.sh --test         # B.test.disp only
#   ./lib_new/verify.sh --lean         # Lean 4 verification only
#   ./lib_new/verify.sh --rocq         # Rocq 9 verification only
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"

STRICT="${B_STRICT:-0}"
RUN_EXPORT=0
RUN_TEST=0
RUN_LEAN=0
RUN_ROCQ=0
SELECTED=0

for arg in "$@"; do
  case "$arg" in
    --strict) STRICT=1 ;;
    --export) RUN_EXPORT=1; SELECTED=1 ;;
    --test)   RUN_TEST=1;   SELECTED=1 ;;
    --lean)   RUN_LEAN=1;   SELECTED=1 ;;
    --rocq)   RUN_ROCQ=1;   SELECTED=1 ;;
    *) echo "Unknown flag: $arg" >&2; exit 2 ;;
  esac
done

if [ "$SELECTED" -eq 0 ]; then
  RUN_EXPORT=1; RUN_TEST=1; RUN_LEAN=1; RUN_ROCQ=1
fi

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

if [ "$RUN_EXPORT" -eq 1 ]; then
  echo "==> [1/4] Checking exported Lean/Rocq trees for lib_new/B.disp..."
  npx tsx lib_new/export.ts --check
fi

if [ "$RUN_TEST" -eq 1 ]; then
  echo "==> [2/4] Running lib_new/B.test.disp and lib_new/all.test.disp..."
  systemd-run --user --scope -q -p MemoryMax=4G -p MemorySwapMax=1G timeout 60s npx tsx src/run.ts --stats lib_new/B.test.disp
  systemd-run --user --scope -q -p MemoryMax=4G -p MemorySwapMax=1G timeout 90s npx tsx src/run.ts --stats lib_new/all.test.disp
fi

if [ "$RUN_LEAN" -eq 1 ]; then
  echo "==> [3/4] Compiling Lean 4 proofs for B..."
  LEAN_EXE="$(find_tool lean LEAN_BIN '/nix/store/*-lean4-*/bin/lean')" || {
    echo "ERROR: lean binary not found" >&2; exit 1
  }
  echo "    using: $LEAN_EXE ($("$LEAN_EXE" --version | head -n 1))"

  if awk '
    {
      line = $0; gsub(/\/-[^-]*-\//, "", line)
      if (in_comment) { if (sub(/.*-\//, "", line)) in_comment = 0; else next }
      if (sub(/\/-.*/, "", line)) in_comment = 1
      sub(/--.*/, "", line)
      if (line ~ /(^|[^[:alnum:]_])(sorry|admit|axiom)([^[:alnum:]_]|$)/) found = 1
    }
    END { exit(found ? 0 : 1) }
  ' lib_new/Lean/Spec.lean; then
    echo "ERROR: lib_new/Lean/Spec.lean must contain only theorem statements" >&2; exit 1
  fi

  TMP_LEAN="$(mktemp -d "${TMPDIR:-/tmp}/disp-b-lean-XXXXXX")"
  trap 'rm -rf "$TMP_LEAN"' EXIT
  LEAN_PATH="$TMP_LEAN" "$LEAN_EXE" -o "$TMP_LEAN/Tree.olean" seed/Lean/Tree.lean
  LEAN_PATH="$TMP_LEAN" "$LEAN_EXE" -o "$TMP_LEAN/BTree.olean" lib_new/Lean/BTree.lean
  LEAN_PATH="$TMP_LEAN" "$LEAN_EXE" -o "$TMP_LEAN/Lift.olean" seed/Lean/Lift.lean
  LEAN_PATH="$TMP_LEAN" "$LEAN_EXE" -o "$TMP_LEAN/BLift.olean" lib_new/Lean/BLift.lean
  for m in Spec Sem Model Sound; do
    LEAN_PATH="$TMP_LEAN" "$LEAN_EXE" -o "$TMP_LEAN/$m.olean" "lib_new/Lean/$m.lean"
  done
  LEAN_OUT="$(LEAN_PATH="$TMP_LEAN" "$LEAN_EXE" lib_new/Lean/Proofs.lean 2>&1)"
  printf '%s\n' "$LEAN_OUT"
  rm -rf "$TMP_LEAN"
  trap - EXIT

  if [ "$STRICT" = "1" ]; then
    if printf '%s\n' "$LEAN_OUT" | grep -q "sorryAx"; then
      echo "ERROR: --strict failed — sorryAx present in Lean Proofs.lean" >&2; exit 1
    fi
    LEAN_AXIOMS="$(printf '%s\n' "$LEAN_OUT" | tr '\n' ' ' \
      | sed -n "s/.*'DispSeed.bProofs' depends on axioms: \[\([^]]*\)\].*/\1/p")"
    if [ -z "$LEAN_AXIOMS" ] && ! printf '%s\n' "$LEAN_OUT" | grep -q "'DispSeed.bProofs' does not depend on any axioms"; then
      echo "ERROR: --strict failed — no axiom report for DispSeed.bProofs" >&2; exit 1
    fi
    for ax in $(printf '%s' "$LEAN_AXIOMS" | tr ',' ' '); do
      case "$ax" in
        propext|Quot.sound) ;;
        *) echo "ERROR: --strict failed — DispSeed.bProofs depends on axiom $ax" >&2; exit 1 ;;
      esac
    done
  fi
fi

if [ "$RUN_ROCQ" -eq 1 ]; then
  echo "==> [4/4] Compiling Rocq 9 proofs for B..."
  ROCQ_EXE="$(find_tool rocq ROCQ_BIN '/nix/store/*-rocq-*/bin/rocq')" || {
    echo "ERROR: rocq binary not found" >&2; exit 1
  }
  echo "    using: $ROCQ_EXE ($("$ROCQ_EXE" --version | head -n 1))"

  if awk '
    {
      line = $0; gsub(/\(\*[^*]*\*\)/, "", line)
      if (in_comment) { if (sub(/.*\*\)/, "", line)) in_comment = 0; else next }
      if (sub(/\(\*.*/, "", line)) in_comment = 1
      if (line ~ /(^|[^[:alnum:]_])(Admitted|Axiom)([^[:alnum:]_]|$)/) found = 1
    }
    END { exit(found ? 0 : 1) }
  ' lib_new/Rocq/Spec.v; then
    echo "ERROR: lib_new/Rocq/Spec.v must contain only theorem statements" >&2; exit 1
  fi

  TMP_ROCQ="$(mktemp -d "${TMPDIR:-/tmp}/disp-b-rocq-XXXXXX")"
  trap 'rm -rf "$TMP_ROCQ"' EXIT
  cp seed/Rocq/Tree.v seed/Rocq/Lift.v lib_new/Rocq/*.v "$TMP_ROCQ/"
  for m in Tree BTree Lift BLift Spec Sem Model Sound; do
    "$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispSeed -noglob "$TMP_ROCQ/$m.v"
  done
  ROCQ_OUT="$("$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispSeed -noglob "$TMP_ROCQ/Proofs.v" 2>&1)"
  printf '%s\n' "$ROCQ_OUT"
  rm -rf "$TMP_ROCQ"
  trap - EXIT

  if [ "$STRICT" = "1" ]; then
    CLOSED_COUNT="$(printf '%s\n' "$ROCQ_OUT" | grep -c "Closed under the global context" || true)"
    if [ "$CLOSED_COUNT" -ne 7 ]; then
      echo "ERROR: --strict failed — expected 7 'Closed under the global context' lines, got $CLOSED_COUNT" >&2
      exit 1
    fi
  fi
fi

echo "==> lib_new/verify.sh PASSED!"
