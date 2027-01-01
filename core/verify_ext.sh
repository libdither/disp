#!/usr/bin/env bash
# Power-Hierarchy Extension Kernels (`core/power_kernels.disp`) verification runner:
#   1. Export & lockfile freshness (`python core/export.py --ext --check`)
#   2. Disp 10-tier runtime & anti-cheat test suite (`core/power_kernels.test.disp`)
#   3. Lean 4 proofs (`core/lean/{ExtTree,ExtLift,ExtSpec,ExtProofs}.lean`)
#   4. Rocq 9 proofs (`core/rocq/{ExtTree,ExtLift,ExtSpec,ExtProofs}.v`)
#
# Usage:
#   ./core/verify_ext.sh           # run all 4 stages
#   ./core/verify_ext.sh --strict  # also check zero sorry/Admitted and zero extra axioms
#   ./core/verify_ext.sh --export  # export & lockfile freshness check only
#   ./core/verify_ext.sh --test    # power_kernels.test.disp only
#   ./core/verify_ext.sh --lean    # Lean 4 verification only
#   ./core/verify_ext.sh --rocq    # Rocq 9 verification only
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"
export DISP_ROOT="${DISP_ROOT:-$ROOT_DIR}"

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
  echo "==> [1/4] Checking core/power_kernels.lock.json and generating ExtTree/ExtLift..."
  ./scripts/capped.sh python core/export.py --ext --check --write-proofs --compiler "${DISP_NATIVE:-bin/disp}"
fi

if [ "$RUN_TEST" -eq 1 ]; then
  echo "==> [2/4] Running core/power_kernels.test.disp..."
  ./scripts/capped.sh "${DISP_NATIVE:-bin/disp}" test --profile core/power_kernels.test.disp
fi

if [ "$RUN_LEAN" -eq 1 ]; then
  if [ ! -f core/lean/KernelTree.lean ] || [ ! -f core/lean/KernelLift.lean ]; then
    echo "==> Generating missing core Lean proof exports..."
    ./scripts/capped.sh python core/export.py --check --write-proofs --compiler "${DISP_NATIVE:-bin/disp}"
  fi
  if [ ! -f core/lean/ExtTree.lean ] || [ ! -f core/lean/ExtLift.lean ]; then
    echo "==> Generating missing extension Lean proof exports..."
    ./scripts/capped.sh python core/export.py --ext --check --write-proofs --compiler "${DISP_NATIVE:-bin/disp}"
  fi
  echo "==> [3/4] Compiling Lean 4 extension proofs (ExtTree + ExtLift + ExtSpec + ExtProofs)..."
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
  ' core/lean/ExtSpec.lean; then
    echo "ERROR: core/lean/ExtSpec.lean must contain only statements" >&2; exit 1
  fi
  TMP_LEAN="$(mktemp -d "${TMPDIR:-/tmp}/disp-ext-lean-XXXXXX")"
  trap 'rm -rf "$TMP_LEAN"' EXIT
  for m in Tree KernelTree Lift WalkTh KernelLift Semantics Spec Sem Store Model Recursors Sound Proofs ExtTree ExtLift ExtSpec; do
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
    for thm in DispCore.power_cert_sound_uncond DispCore.power_cert_sound_rel DispCore.power_import_policy \
               DispCore.extUncondProofs DispCore.extRelProofs DispCore.extCertUncondProofs DispCore.extCertRelProofs; do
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
fi

if [ "$RUN_ROCQ" -eq 1 ]; then
  if [ ! -f core/rocq/KernelTree.v ] || [ ! -f core/rocq/KernelLift.v ]; then
    echo "==> Generating missing core Rocq proof exports..."
    ./scripts/capped.sh python core/export.py --check --write-proofs --compiler "${DISP_NATIVE:-bin/disp}"
  fi
  if [ ! -f core/rocq/ExtTree.v ] || [ ! -f core/rocq/ExtLift.v ]; then
    echo "==> Generating missing extension Rocq proof exports..."
    ./scripts/capped.sh python core/export.py --ext --check --write-proofs --compiler "${DISP_NATIVE:-bin/disp}"
  fi
  echo "==> [4/4] Compiling Rocq 9 extension proofs (ExtTree + ExtLift + ExtSpec + ExtProofs)..."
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
  ' core/rocq/ExtSpec.v; then
    echo "ERROR: core/rocq/ExtSpec.v must contain only statements" >&2; exit 1
  fi
  TMP_ROCQ="$(mktemp -d "${TMPDIR:-/tmp}/disp-ext-rocq-XXXXXX")"
  trap 'rm -rf "$TMP_ROCQ"' EXIT
  cp core/rocq/*.v "$TMP_ROCQ/"
  for m in Tree KernelTree Lift WalkTh KernelLift Semantics Spec Sem Store Model Recursors Sound Proofs ExtTree ExtLift ExtSpec; do
    "$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/$m.v"
  done
  ROCQ_OUT="$("$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/ExtProofs.v" 2>&1)" || {
    printf '%s\n' "$ROCQ_OUT" >&2
    exit 1
  }
  printf '%s\n' "$ROCQ_OUT"
  rm -rf "$TMP_ROCQ"
  trap - EXIT

  if [ "$STRICT" = "1" ]; then
    CLOSED_COUNT="$(printf '%s\n' "$ROCQ_OUT" | grep -c "Closed under the global context" || true)"
    if [ "$CLOSED_COUNT" -ne 23 ]; then
      echo "ERROR: --strict failed — expected 23 'Closed under the global context' lines, got $CLOSED_COUNT" >&2
      exit 1
    fi
  fi
fi

echo "==> core/verify_ext.sh PASSED!"
