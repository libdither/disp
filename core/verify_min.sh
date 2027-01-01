#!/usr/bin/env bash
# Minimal Layer 1 Reference Kernel (`core/min_kernel.disp`) end-to-end verification runner:
#   1. Export & lockfile freshness (`python core/export.py --min --check --write-proofs`)
#      + fast lift (`core/fast_lift.py --min`) & witness export (`core/export_witness.py --min`)
#   2. Disp minimal-kernel & bake-off tests (`min_witness_bundle.test.disp`, `bakeoff_d1_d2.test.disp`, `rule_elim_bench.test.disp`)
#   3. Lean 4 standalone Layer 0+1 proofs + 2-hop witness chain (ZERO `core/kernel.disp` dependency!)
#   4. Rocq 9 standalone Layer 0+1 proofs + 2-hop witness chain (ZERO `core/kernel.disp` dependency!)
#
# Usage:
#   ./core/verify_min.sh                # run all 4 stages
#   ./core/verify_min.sh --strict       # also verify zero sorry/Admitted and zero extra axioms
#   ./core/verify_min.sh --export       # export & lockfile freshness check only
#   ./core/verify_min.sh --test         # disp test suites only
#   ./core/verify_min.sh --lean         # Lean 4 verification only
#   ./core/verify_min.sh --rocq         # Rocq 9 verification only
#   ./core/verify_min.sh --no-witness   # skip Layer 2 2-hop witness chain (verify Layer 0+1 only)
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"
export DISP_ROOT="${DISP_ROOT:-$ROOT_DIR}"

STRICT="${CORE_STRICT:-0}"
RUN_EXPORT=0
RUN_TEST=0
RUN_LEAN=0
RUN_ROCQ=0
RUN_WITNESS=1
SELECTED=0

for arg in "$@"; do
  case "$arg" in
    --strict)     STRICT=1 ;;
    --no-witness) RUN_WITNESS=0 ;;
    --export)     RUN_EXPORT=1; SELECTED=1 ;;
    --test)       RUN_TEST=1;   SELECTED=1 ;;
    --lean)       RUN_LEAN=1;   SELECTED=1 ;;
    --rocq)       RUN_ROCQ=1;   SELECTED=1 ;;
    *) echo "Unknown flag: $arg" >&2; exit 2 ;;
  esac
done

if [ "$SELECTED" -eq 0 ]; then
  RUN_EXPORT=1; RUN_TEST=1; RUN_LEAN=1; RUN_ROCQ=1
fi

MIN_PROOFS=(minBProofs cert_walk_th_sound cert_walk_th_policy check_cert_entries_sound import_policy reject_rogue_univ reject_curry_type reject_curry_inhabitant)
ROCQ_MIN_PROOFS=(MinBProofs.valid_rows MinBProofs.check_eff_sound MinBProofs.no_empty MinBProofs.no_unit_to_empty
                 MinBProofs.no_false_eq MinBProofs.no_type_in_type MinBProofs.no_inf_w MinBProofs.no_eff_pure
                 MinBProofs.stack_monotone MinBProofs.check_cert_sound cert_walk_th_sound cert_walk_th_policy
                 check_cert_entries_sound import_policy reject_rogue_univ reject_curry_type reject_curry_inhabitant)
MIN_REAL=(treePCA exact_iff formed_cumul realizes_iff sigma_join tySemEff_sigma sections
          constructors w_induction universe_decode universe_closed tree_any_distinct equality_decode base_decode)
ROCQ_MIN_REAL=("${MIN_REAL[@]}" MinRealizabilitySpec.accepted MinRealizabilitySpec.certified)
MIN_TRANSFER=(minCertified sameClaim_refl sameClaim_trans refines_refl refines_trans transfer_of_refines
              sameClaimCheck_eq certRowsOk_policy sameClaim_of_certRowsOk sameClaim_of_same_header
              refines_formed certified_transfer certified_chain eqComparison_formed certified_transfer_eq
              minTotal fnTreeTree_formed certified_transfer_param certified_chain_param
              fnTreeTree2_formed certified_transfer_universal chain_unit_demo)
MIN_WITNESS=(mhop1_accepted mhop1_certified F_min_fast_total msameClaimCheck_witness mhop2_accepted mhop2_chained)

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

TMP_LEAN=""
TMP_ROCQ=""
cleanup() {
  if [[ -n "$TMP_LEAN" ]]; then rm -rf "$TMP_LEAN"; fi
  if [[ -n "$TMP_ROCQ" ]]; then rm -rf "$TMP_ROCQ"; fi
}
trap cleanup EXIT

if [ "$RUN_EXPORT" -eq 1 ]; then
  echo "==> [1/4] Checking min_kernel.lock.json and generating Lean/Rocq trees for core/min_kernel.disp..."
  ./scripts/capped.sh python core/export.py --min --check --write-proofs --compiler "${DISP_NATIVE:-bin/disp}"
  if [ "$RUN_WITNESS" -eq 1 ]; then
    ./scripts/capped.sh python core/fast_lift.py --min --compiler "${DISP_NATIVE:-bin/disp}"
    ./scripts/capped.sh python core/export_witness.py --min --compiler "${DISP_NATIVE:-bin/disp}"
  fi
fi

if [ "$RUN_TEST" -eq 1 ]; then
  echo "==> [2/4] Running minimal-kernel witness & bake-off tests..."
  ./scripts/capped.sh "${DISP_NATIVE:-bin/disp}" test --profile lib/checkers/min_witness_bundle.test.disp lib/checkers/bakeoff_d1_d2.test.disp lib/checkers/rule_elim_bench.test.disp
fi

if [ "$RUN_LEAN" -eq 1 ]; then
  if [ ! -f core/lean/MinTree.lean ] || [ ! -f core/lean/MinLift.lean ]; then
    echo "==> Generating missing Lean minimal-kernel exports..."
    ./scripts/capped.sh python core/export.py --min --check --write-proofs --compiler "${DISP_NATIVE:-bin/disp}"
  fi
  if [ "$RUN_WITNESS" -eq 1 ] && { [ ! -f core/lean/MinFastLift.lean ] || [ ! -f core/lean/MinWitnessSteps.lean ]; }; then
    echo "==> Generating missing Lean minimal-kernel witness exports..."
    ./scripts/capped.sh python core/fast_lift.py --min --lean-only --compiler "${DISP_NATIVE:-bin/disp}"
    ./scripts/capped.sh python core/export_witness.py --min --compiler "${DISP_NATIVE:-bin/disp}"
  fi
  echo "==> [3/4] Compiling standalone Lean 4 proofs for core/min_kernel.disp..."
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
  ' core/lean/Semantics.lean core/lean/MinSpec.lean; then
    echo "ERROR: core/lean/{Semantics,MinSpec}.lean must contain only definitions and theorem statements" >&2; exit 1
  fi

  TMP_LEAN="$(mktemp -d "${TMPDIR:-/tmp}/disp-min-lean-XXXXXX")"
  for m in Tree Lift WalkTh Semantics Sem TransferCore MinTree MinLift MinSpec MinModel MinRecursors MinSound; do
    LEAN_PATH="$TMP_LEAN" "$LEAN_EXE" -o "$TMP_LEAN/$m.olean" "core/lean/$m.lean"
  done
  lean_min_witness() {
    local m
    if [ "$RUN_WITNESS" -eq 1 ]; then
      for m in MinFastLift MinWitnessTree MinWitnessLift MinWitnessSteps MinWitness; do
        "$LEAN_EXE" -R core/lean -o "$TMP_LEAN/$m.olean" "core/lean/$m.lean" || return 1
      done
    fi
  }
  LEAN_OUT="$(export LEAN_PATH="$TMP_LEAN"
    "$LEAN_EXE" -o "$TMP_LEAN/MinProofs.olean" core/lean/MinProofs.lean 2>&1 &&
    "$LEAN_EXE" -o "$TMP_LEAN/MinRealizability.olean" core/lean/MinRealizability.lean 2>&1 &&
    "$LEAN_EXE" -o "$TMP_LEAN/MinTransfer.olean" core/lean/MinTransfer.lean 2>&1 &&
    lean_min_witness 2>&1)" || {
    printf '%s\n' "$LEAN_OUT" >&2; exit 1
  }
  printf '%s\n' "$LEAN_OUT"
  rm -rf "$TMP_LEAN"; TMP_LEAN=""

  if [ "$STRICT" = "1" ]; then
    if printf '%s\n' "$LEAN_OUT" | grep -q "sorryAx"; then
      echo "ERROR: --strict failed — sorryAx present in Lean reports" >&2; exit 1
    fi
    LEAN_THEOREMS=(
      "${MIN_PROOFS[@]/#/DispCore.MinCore.}"
      "${MIN_REAL[@]/#/DispCore.MinCore.}"
      "DispCore.MinCore.realizability"
      "${MIN_TRANSFER[@]/#/DispCore.MinCore.}"
    )
    if [ "$RUN_WITNESS" -eq 1 ]; then
      LEAN_THEOREMS+=("${MIN_WITNESS[@]/#/DispCore.MinWitness.}")
    fi
    for name in "${LEAN_THEOREMS[@]}"; do
      if grep -Fq "'$name' does not depend on any axioms" <<<"$LEAN_OUT"; then continue; fi
      axioms="$(tr '\n' ' ' <<<"$LEAN_OUT" | sed -n "s/.*'${name//./\\.}' depends on axioms: \[\([^]]*\)\].*/\1/p")"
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
  if [ ! -f core/rocq/MinTree.v ] || [ ! -f core/rocq/MinLift.v ]; then
    echo "==> Generating missing Rocq minimal-kernel exports..."
    ./scripts/capped.sh python core/export.py --min --check --write-proofs --compiler "${DISP_NATIVE:-bin/disp}"
  fi
  if [ "$RUN_WITNESS" -eq 1 ] && { [ ! -f core/rocq/MinFastLift.v ] || [ ! -f core/rocq/MinWitnessLift.v ]; }; then
    echo "==> Generating missing Rocq minimal-kernel witness exports..."
    ./scripts/capped.sh python core/fast_lift.py --min --rocq-only --compiler "${DISP_NATIVE:-bin/disp}"
    ./scripts/capped.sh python core/export_witness.py --min --compiler "${DISP_NATIVE:-bin/disp}"
  fi
  echo "==> [4/4] Compiling standalone Rocq 9 proofs for core/min_kernel.disp..."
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
  ' core/rocq/Semantics.v core/rocq/MinSpec.v; then
    echo "ERROR: core/rocq/{Semantics,MinSpec}.v must contain only definitions and theorem statements" >&2; exit 1
  fi

  TMP_ROCQ="$(mktemp -d "${TMPDIR:-/tmp}/disp-min-rocq-XXXXXX")"
  cp core/rocq/*.v "$TMP_ROCQ/"
  if [ "$STRICT" = "1" ]; then
    ROCQ_AUDIT_FILES=("$TMP_ROCQ/MinProofs.v" "$TMP_ROCQ/MinRealizability.v" "$TMP_ROCQ/MinTransfer.v")
    ROCQ_THEOREMS=("${ROCQ_MIN_PROOFS[@]}" "${ROCQ_MIN_REAL[@]}" "${MIN_TRANSFER[@]}")
    if [ "$RUN_WITNESS" -eq 1 ]; then
      ROCQ_AUDIT_FILES+=("$TMP_ROCQ/MinWitness.v")
      ROCQ_THEOREMS+=("${MIN_WITNESS[@]}")
    fi
    for theorem in "${ROCQ_THEOREMS[@]}"; do
      if ! grep -Fxq "Print Assumptions $theorem." "${ROCQ_AUDIT_FILES[@]}"; then
        echo "ERROR: --strict failed — missing Rocq audit for $theorem" >&2
        exit 1
      fi
    done
  fi
  for m in Tree Lift WalkTh Semantics Sem TransferCore MinTree MinLift MinSpec MinModel MinRecursors MinSound; do
    "$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/$m.v"
  done
  rocq_min_witness() {
    local m
    if [ "$RUN_WITNESS" -eq 1 ]; then
      for m in MinFastLift MinWitnessTree MinWitnessLift MinWitness; do
        "$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/$m.v" || return 1
      done
    fi
  }
  ROCQ_OUT="$("$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/MinProofs.v" 2>&1 &&
    "$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/MinRealizability.v" 2>&1 &&
    "$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/MinTransfer.v" 2>&1 &&
    rocq_min_witness 2>&1)" || {
    printf '%s\n' "$ROCQ_OUT" >&2; exit 1
  }
  printf '%s\n' "$ROCQ_OUT"
  rm -rf "$TMP_ROCQ"; TMP_ROCQ=""

  if [ "$STRICT" = "1" ]; then
    CLOSED_COUNT="$(printf '%s\n' "$ROCQ_OUT" | grep -c "Closed under the global context" || true)"
    expected=$((${#ROCQ_MIN_PROOFS[@]} + ${#ROCQ_MIN_REAL[@]} + ${#MIN_TRANSFER[@]}))
    if [ "$RUN_WITNESS" -eq 1 ]; then
      expected=$((expected + ${#MIN_WITNESS[@]}))
    fi
    if [ "$CLOSED_COUNT" -ne "$expected" ]; then
      echo "ERROR: --strict failed — expected $expected 'Closed under the global context' lines, got $CLOSED_COUNT" >&2
      exit 1
    fi
  fi
fi

echo "==> core/verify_min.sh PASSED!"
