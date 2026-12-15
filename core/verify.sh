#!/usr/bin/env bash
# Verified core (`core/kernel.disp`) end-to-end verification runner:
#   1. Export freshness (`python core/export.py --check`)
#   2. Disp runtime & exploit test suite (`core/kernel.test.disp`)
#   3. Lean 4 compilation (`core/lean/{Tree,KernelTree,Lift,KernelLift,Spec,Sem,Store,Model,Recursors,Sound,Proofs}.lean`)
#   4. Rocq 9 compilation (`core/rocq/{Tree,KernelTree,Lift,KernelLift,Spec,Sem,Store,Model,Recursors,Sound,Proofs}.v`)
#
# Usage:
#   ./core/verify.sh                # run all 4 stages
#   ./core/verify.sh --strict       # also verify zero sorry/Admitted and zero extra axioms
#   ./core/verify.sh --export       # export freshness check only
#   ./core/verify.sh --test         # kernel and store tests only
#   ./core/verify.sh --lean         # Lean 4 verification only
#   ./core/verify.sh --rocq         # Rocq 9 verification only
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"

STRICT="${CORE_STRICT:-0}"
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
  echo "==> [1/4] Checking exported Lean/Rocq trees for core/kernel.disp..."
  ./scripts/capped.sh python core/export.py --check --compiler "${DISP_NATIVE:-bin/disp}"
fi

if [ "$RUN_TEST" -eq 1 ]; then
  echo "==> [2/4] Running kernel and store tests..."
  ./scripts/capped.sh "${DISP_NATIVE:-bin/disp}" test --profile core/kernel.test.disp core/store.test.disp core/store_flat.test.disp
fi

if [ "$RUN_LEAN" -eq 1 ]; then
  echo "==> [3/4] Compiling Lean 4 proofs for core/kernel.disp..."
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
  ' core/lean/Spec.lean; then
    echo "ERROR: core/lean/Spec.lean must contain only theorem statements" >&2; exit 1
  fi

  TMP_LEAN="$(mktemp -d "${TMPDIR:-/tmp}/disp-core-lean-XXXXXX")"
  trap 'rm -rf "$TMP_LEAN"' EXIT
  for m in Tree KernelTree Lift KernelLift Spec Sem Store Model Recursors Sound; do
    LEAN_PATH="$TMP_LEAN" "$LEAN_EXE" -o "$TMP_LEAN/$m.olean" "core/lean/$m.lean"
  done
  LEAN_OUT="$(LEAN_PATH="$TMP_LEAN" "$LEAN_EXE" core/lean/Proofs.lean 2>&1)" || {
    printf '%s\n' "$LEAN_OUT" >&2; exit 1
  }
  printf '%s\n' "$LEAN_OUT"
  rm -rf "$TMP_LEAN"
  trap - EXIT

  if [ "$STRICT" = "1" ]; then
    if printf '%s\n' "$LEAN_OUT" | grep -q "sorryAx"; then
      echo "ERROR: --strict failed — sorryAx present in Lean Proofs.lean" >&2; exit 1
    fi
    for theorem in bProofs elim_rejects_recursion elim_rejects_w_fix elim_import store_partition SoundStore.SameHistory.project store_observations; do
      name="DispCore.$theorem"
      if grep -Fq "'$name' does not depend on any axioms" <<<"$LEAN_OUT"; then continue; fi
      axioms="$(tr '\n' ' ' <<<"$LEAN_OUT" | sed -n "s/.*'DispCore\\.$theorem' depends on axioms: \[\([^]]*\)\].*/\1/p")"
      if [ -z "$axioms" ]; then
        echo "ERROR: --strict failed — no axiom report for $name" >&2; exit 1
      fi
      read -r -a dependencies <<<"${axioms//,/ }"
      for ax in "${dependencies[@]}"; do
        case "$ax" in
          propext|Quot.sound) ;;
          *) echo "ERROR: --strict failed — $name depends on axiom $ax" >&2; exit 1 ;;
        esac
      done
    done
  fi
fi

if [ "$RUN_ROCQ" -eq 1 ]; then
  echo "==> [4/4] Compiling Rocq 9 proofs for core/kernel.disp..."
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
  ' core/rocq/Spec.v; then
    echo "ERROR: core/rocq/Spec.v must contain only theorem statements" >&2; exit 1
  fi

  TMP_ROCQ="$(mktemp -d "${TMPDIR:-/tmp}/disp-core-rocq-XXXXXX")"
  trap 'rm -rf "$TMP_ROCQ"' EXIT
  cp core/rocq/*.v "$TMP_ROCQ/"
  for m in Tree KernelTree Lift KernelLift Spec Sem Store Model Recursors Sound; do
    "$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/$m.v"
  done
  ROCQ_OUT="$("$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/Proofs.v" 2>&1)"
  printf '%s\n' "$ROCQ_OUT"
  rm -rf "$TMP_ROCQ"
  trap - EXIT

  if [ "$STRICT" = "1" ]; then
    CLOSED_COUNT="$(printf '%s\n' "$ROCQ_OUT" | grep -c "Closed under the global context" || true)"
    if [ "$CLOSED_COUNT" -ne 18 ]; then
      echo "ERROR: --strict failed — expected 18 'Closed under the global context' lines, got $CLOSED_COUNT" >&2
      exit 1
    fi
  fi
fi

echo "==> core/verify.sh PASSED!"
