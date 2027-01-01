#!/usr/bin/env bash
# Verified core (`core/kernel.disp`) end-to-end verification runner:
#   1. Export freshness (`python core/export.py --check`)
#   2. Disp runtime & exploit test suite (`core/kernel.test.disp`)
#   3. Lean 4 compilation (`core/lean/{Tree,KernelTree,Lift,WalkTh,KernelLift,Spec,Sem,Store,Model,Recursors,Sound,Proofs,StoreReplay,Replay,Realizability}.lean`)
#   4. Rocq 9 compilation (`core/rocq/{Tree,KernelTree,Lift,WalkTh,KernelLift,Spec,Sem,Store,Model,Recursors,Sound,Proofs,StoreReplay,Replay,Realizability}.v`)
#
# Usage:
#   ./core/verify.sh                # run all 4 stages
#   ./core/verify.sh --strict       # also verify zero sorry/Admitted and zero extra axioms
#   ./core/verify.sh --export       # export freshness check only
#   ./core/verify.sh --test         # kernel and store tests only
#   ./core/verify.sh --lean         # Lean 4 verification only
#   ./core/verify.sh --rocq         # Rocq 9 verification only
#   ./core/verify.sh --paired       # compare both exports in the selected provers
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"
export DISP_ROOT="${DISP_ROOT:-$ROOT_DIR}"

STRICT="${CORE_STRICT:-0}"
CERT_AUDIT=(cert_walk_th_sound cert_walk_th_policy check_cert_entries_sound reject_rogue_univ reject_curry_type reject_curry_inhabitant)
REPLAY=(memo_specialization history_eq history_memo step_specialization history_step steps_specialization
        history_steps ancestors_specialization history_ancestors history_split_input exportedReplay
        engine_agreement walk_agreement replay_of_agreement)
PAIRED=0
EQUIV=()
LEAN_EQUIV=()
SEMANTICS=(treePCA exact_iff formed_cumul realizes_iff sigma_join tySemEff_sigma sections
           constructors w_induction universe_decode universe_closed tree_any_distinct tree_elimination equality_decode base_decode)
TRANSFER=(kernelCertified sameClaim_refl sameClaim_trans refines_refl refines_trans transfer_of_refines
          sameClaimCheck_eq certRowsOk_policy sameClaim_of_certRowsOk sameClaim_of_same_header
          refines_formed certified_transfer certified_chain eqComparison_formed certified_transfer_eq
          kernelTotal fnTreeTree_formed certified_transfer_param certified_chain_param
          fnTreeTree2_formed certified_transfer_universal chain_unit_demo)
WITNESS=()
LEAN_WITNESS=()
ROCQ_SEMANTICS=("${SEMANTICS[@]}" RealizabilitySpec.accepted RealizabilitySpec.certified)
RUN_EXPORT=0
RUN_TEST=0
RUN_LEAN=0
RUN_ROCQ=0
RUN_WITNESS=0
SELECTED=0

for arg in "$@"; do
  case "$arg" in
    --strict) STRICT=1 ;;
    --paired) PAIRED=1 ;;
    --witness) RUN_WITNESS=1 ;;
    --export) RUN_EXPORT=1; SELECTED=1 ;;
    --test)   RUN_TEST=1;   SELECTED=1 ;;
    --lean)   RUN_LEAN=1;   SELECTED=1 ;;
    --rocq)   RUN_ROCQ=1;   SELECTED=1 ;;
    *) echo "Unknown flag: $arg" >&2; exit 2 ;;
  esac
done

if [ "$SELECTED" -eq 0 ]; then
  RUN_EXPORT=1; RUN_TEST=1; RUN_LEAN=1; RUN_ROCQ=1
  if grep -Fq 'store_buckets.disp' core/kernel.disp; then PAIRED=1; RUN_WITNESS=1; fi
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
  echo "==> [1/4] Checking kernel.lock.json and generating Lean/Rocq trees for core/kernel.disp..."
  ./scripts/capped.sh python core/export.py --check --write-proofs --compiler "${DISP_NATIVE:-bin/disp}"
  if [ "$RUN_WITNESS" -eq 1 ]; then
    ./scripts/capped.sh python core/fast_lift.py --compiler "${DISP_NATIVE:-bin/disp}"
    ./scripts/capped.sh python core/export_witness.py --compiler "${DISP_NATIVE:-bin/disp}"
  fi
fi

if [ "$RUN_TEST" -eq 1 ]; then
  echo "==> [2/4] Running kernel and store tests..."
  python -B -m unittest core.test_paired
  ./scripts/capped.sh "${DISP_NATIVE:-bin/disp}" test --profile core/kernel.test.disp core/store.test.disp core/store_flat.test.disp lib/checkers/witness_bundle.test.disp
fi

# CI stages both companions alongside the bucket export. A local run generates
# them from an independent flat checkout in the temporary directory.
PAIR_TMP=""
TMP_LEAN=""
TMP_ROCQ=""
cleanup() {
  if [[ -n "$PAIR_TMP" ]]; then rm -rf "$PAIR_TMP"; fi
  if [[ -n "$TMP_LEAN" ]]; then rm -rf "$TMP_LEAN"; fi
  if [[ -n "$TMP_ROCQ" ]]; then rm -rf "$TMP_ROCQ"; fi
}
trap cleanup EXIT
if [[ "$PAIRED" == 1 ]]; then
  EQUIV=(r_passed_m paired_imports paired_handlers store_replay flat_transfer comparison_formed certified_transfer flat_certified_of_refines)
  LEAN_EQUIV=("${EQUIV[@]/#/Paired.}")
  if [[ -z "${PAIRED_EXPORTS:-}" ]]; then
    PAIR_TMP="$(mktemp -d "${TMPDIR:-/tmp}/disp-pair-XXXXXX")"
    PAIRED_EXPORTS="$(realpath "$PAIR_TMP")"
    ./core/flat.sh python core/paired.py core "$PAIRED_EXPORTS"
  fi
  grep -Fq 'def t_empty_env : Tree := (Tree.fork t_false t_true)' "$PAIRED_EXPORTS/lean/FlatTree.lean"
  grep -Fq 'Definition t_empty_env : Tree := (TFork t_false t_true).' "$PAIRED_EXPORTS/rocq/FlatTree.v"
fi
if [[ "$RUN_WITNESS" == 1 ]]; then
  WITNESS=(hop1_accepted hop1_certified F_fast_total sameClaimCheck_witness hop2_accepted hop2_chained)
  LEAN_WITNESS=("${WITNESS[@]/#/Witness.}")
fi

lean_witness() {
  local m
  if [[ "$RUN_WITNESS" == 1 ]]; then
    for m in FastLift WitnessTree WitnessLift WitnessSteps Witness; do
      "$LEAN_EXE" -R core/lean -o "$TMP_LEAN/$m.olean" "core/lean/$m.lean" || return 1
    done
  fi
}

rocq_witness() {
  local m
  if [[ "$RUN_WITNESS" == 1 ]]; then
    for m in FastLift WitnessTree WitnessLift Witness; do
      "$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/$m.v" || return 1
    done
  fi
}

lean_pair() {
  local m dir
  if [[ "$PAIRED" == 1 ]]; then
    for m in FlatTree FlatLift Paired Handlers Equivalence; do
      case "$m" in
        Paired|Equivalence) dir=core/lean ;;
        *) dir="$PAIRED_EXPORTS/lean" ;;
      esac
      "$LEAN_EXE" -R "$dir" -o "$TMP_LEAN/$m.olean" "$dir/$m.lean" || return 1
    done
  fi
}

rocq_pair() {
  local m
  if [[ "$PAIRED" == 1 ]]; then
    cp "$PAIRED_EXPORTS"/rocq/{FlatTree,FlatLift,Handlers}.v "$TMP_ROCQ/" || return 1
    for m in FlatTree FlatLift Paired Handlers Equivalence; do
      "$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/$m.v" || return 1
    done
  fi
}

if [ "$RUN_LEAN" -eq 1 ]; then
  if [ ! -f core/lean/KernelTree.lean ] || [ ! -f core/lean/KernelLift.lean ]; then
    echo "==> Generating missing Lean proof exports for core/kernel.disp..."
    ./scripts/capped.sh python core/export.py --check --write-proofs --compiler "${DISP_NATIVE:-bin/disp}"
  fi
  if [ "$RUN_WITNESS" -eq 1 ] && { [ ! -f core/lean/FastLift.lean ] || [ ! -f core/lean/WitnessSteps.lean ]; }; then
    echo "==> Generating missing Lean witness exports..."
    ./scripts/capped.sh python core/fast_lift.py --lean-only --compiler "${DISP_NATIVE:-bin/disp}"
    ./scripts/capped.sh python core/export_witness.py --compiler "${DISP_NATIVE:-bin/disp}"
  fi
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
  ' core/lean/Semantics.lean core/lean/Spec.lean; then
    echo "ERROR: core/lean/{Semantics,Spec}.lean must contain only definitions and theorem statements" >&2; exit 1
  fi

  TMP_LEAN="$(mktemp -d "${TMPDIR:-/tmp}/disp-core-lean-XXXXXX")"
  for m in Tree KernelTree Lift WalkTh KernelLift Semantics Spec Sem TransferCore Store Model Recursors Sound; do
    LEAN_PATH="$TMP_LEAN" "$LEAN_EXE" -o "$TMP_LEAN/$m.olean" "core/lean/$m.lean"
  done
  LEAN_OUT="$(export LEAN_PATH="$TMP_LEAN"
    "$LEAN_EXE" -o "$TMP_LEAN/Proofs.olean" core/lean/Proofs.lean 2>&1 &&
    "$LEAN_EXE" -o "$TMP_LEAN/StoreReplay.olean" core/lean/StoreReplay.lean 2>&1 &&
    "$LEAN_EXE" -o "$TMP_LEAN/Replay.olean" core/lean/Replay.lean 2>&1 &&
    "$LEAN_EXE" -o "$TMP_LEAN/Realizability.olean" core/lean/Realizability.lean 2>&1 &&
    "$LEAN_EXE" -o "$TMP_LEAN/Transfer.olean" core/lean/Transfer.lean 2>&1 &&
    lean_pair 2>&1 &&
    lean_witness 2>&1)" || {
    printf '%s\n' "$LEAN_OUT" >&2; exit 1
  }
  printf '%s\n' "$LEAN_OUT"
  rm -rf "$TMP_LEAN"

  if [ "$STRICT" = "1" ]; then
    if printf '%s\n' "$LEAN_OUT" | grep -q "sorryAx"; then
      echo "ERROR: --strict failed — sorryAx present in Lean reports" >&2; exit 1
    fi
    for theorem in \
      tySemEff_det tySemEff_cumul tySemEff_bool \
      Effects.bridge Effects.BLo_BUp Effects.BLo_le \
      Effects.BUp_le Effects.exact_transfer Effects.tySemEff_data \
      Effects.decides_sound Effects.no_rogue_univ Effects.no_curry_type Effects.no_curry_inhabitant \
      Effects.sem_effLoK Effects.BUp_of_effUpK Effects.exactIn_effLoK Effects.BLo_effLoK Effects.BUp_of_success \
      Effects.EffSem_iff Effects.valid_eff_ty Effects.ValidEff_op Effects.ValidEff_and_then \
      Effects.EffLoK_and_then Effects.EffUpK_and_then_inv \
      Effects.BUp_and_then_inv Effects.BLo_and_then Effects.ValidEff_and_then_typed \
      Effects.eff_pure_eval Effects.and_then_to Effects.and_then_s \
      Effects.EffSem_and_then Effects.EffUpK_and_then_iff \
      Effects.tySemEff_valid Effects.tySemEff_pi Effects.tySemEff_w Effects.w_rec_sound \
      Effects.tySemEff_univ Effects.tySemEff_request_lt Effects.tySemEff_no_curry \
      "${CERT_AUDIT[@]}" "${REPLAY[@]}" "${LEAN_EQUIV[@]}" "${SEMANTICS[@]}" realizability "${TRANSFER[@]}" "${LEAN_WITNESS[@]}" \
      bProofs elim_rejects_recursion elim_rejects_w_fix elim_import store_partition SoundStore.SameHistory.project store_observations; do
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
  if [ ! -f core/rocq/KernelTree.v ] || [ ! -f core/rocq/KernelLift.v ]; then
    echo "==> Generating missing Rocq proof exports for core/kernel.disp..."
    ./scripts/capped.sh python core/export.py --check --write-proofs --compiler "${DISP_NATIVE:-bin/disp}"
  fi
  if [ "$RUN_WITNESS" -eq 1 ] && { [ ! -f core/rocq/FastLift.v ] || [ ! -f core/rocq/WitnessLift.v ]; }; then
    echo "==> Generating missing Rocq witness exports..."
    ./scripts/capped.sh python core/fast_lift.py --rocq-only --compiler "${DISP_NATIVE:-bin/disp}"
    ./scripts/capped.sh python core/export_witness.py --compiler "${DISP_NATIVE:-bin/disp}"
  fi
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
  ' core/rocq/Semantics.v core/rocq/Spec.v; then
    echo "ERROR: core/rocq/{Semantics,Spec}.v must contain only definitions and theorem statements" >&2; exit 1
  fi

  TMP_ROCQ="$(mktemp -d "${TMPDIR:-/tmp}/disp-core-rocq-XXXXXX")"
  cp core/rocq/*.v "$TMP_ROCQ/"
  if [ "$STRICT" = "1" ]; then
    # Rocq prints identical closed-context lines without naming the theorem.
    ROCQ_AUDIT_FILES=("$TMP_ROCQ/Proofs.v" "$TMP_ROCQ/StoreReplay.v" "$TMP_ROCQ/Replay.v" "$TMP_ROCQ/Realizability.v" "$TMP_ROCQ/Transfer.v")
    if [ "$PAIRED" -eq 1 ]; then
      ROCQ_AUDIT_FILES+=("$TMP_ROCQ/Equivalence.v")
    fi
    if [ "$RUN_WITNESS" -eq 1 ]; then
      ROCQ_AUDIT_FILES+=("$TMP_ROCQ/Witness.v")
    fi
    for theorem in "${CERT_AUDIT[@]}" "${REPLAY[@]}" "${EQUIV[@]}" "${ROCQ_SEMANTICS[@]}" "${TRANSFER[@]}" "${WITNESS[@]}"; do
      if ! grep -Fxq "Print Assumptions $theorem." "${ROCQ_AUDIT_FILES[@]}"; then
        echo "ERROR: --strict failed — missing Rocq audit for $theorem" >&2
        exit 1
      fi
    done
  fi
  for m in Tree KernelTree Lift WalkTh KernelLift Semantics Spec Sem TransferCore Store Model Recursors Sound; do
    "$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/$m.v"
  done
  ROCQ_OUT="$("$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/Proofs.v" 2>&1 &&
    "$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/StoreReplay.v" 2>&1 &&
    "$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/Replay.v" 2>&1 &&
    "$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/Realizability.v" 2>&1 &&
    "$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispCore -noglob "$TMP_ROCQ/Transfer.v" 2>&1 &&
    rocq_pair 2>&1 &&
    rocq_witness 2>&1)" || {
    printf '%s\n' "$ROCQ_OUT" >&2; exit 1
  }
  printf '%s\n' "$ROCQ_OUT"
  rm -rf "$TMP_ROCQ"

  if [ "$STRICT" = "1" ]; then
    CLOSED_COUNT="$(printf '%s\n' "$ROCQ_OUT" | grep -c "Closed under the global context" || true)"
    expected=$((63 + ${#REPLAY[@]} + ${#EQUIV[@]} + ${#ROCQ_SEMANTICS[@]} + ${#TRANSFER[@]} + ${#WITNESS[@]}))
    if [ "$CLOSED_COUNT" -ne "$expected" ]; then
      echo "ERROR: --strict failed — expected $expected 'Closed under the global context' lines, got $CLOSED_COUNT" >&2
      exit 1
    fi
  fi
fi

echo "==> core/verify.sh PASSED!"
