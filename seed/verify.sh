#!/usr/bin/env bash
# Verified seed (`T_0`) end-to-end verification runner:
#   1. Export freshness (`npx tsx seed/export.ts --check`)
#   2. Disp runtime & exploit test suite (`seed/seed.test.disp`)
#   3. Lean 4 compilation (`Tree`, `SeedTree`, `Lift`, `SeedLift`, `Spec`, `Sem`, `Model`,
#      `Sound`, then `Proofs.lean`)
#   4. Rocq 9 compilation (the same modules, then `Proofs.v`)
#   5. (opt-in, `--t05`) `T_0.5` tests, and its `T_0`-checked law modules and certificate
# Compiled files (`.olean`, `.vo`) go to a temp dir that is removed afterwards.
#
# Usage:
#   ./seed/verify.sh                # run all 4 stages
#   ./seed/verify.sh --strict       # also fail unless every theorem is axiom-free: Lean
#                                   # `seedProofs` on `propext` / `Quot.sound` at most, every
#                                   # Rocq `Print Assumptions` closed under the global context
#   ./seed/verify.sh --export       # export freshness check only
#   ./seed/verify.sh --test         # seed.test.disp only
#   ./seed/verify.sh --lean         # Lean 4 verification only
#   ./seed/verify.sh --rocq         # Rocq 9 verification only
#   ./seed/verify.sh --t05          # T_0.5 tests + T_0-checked laws (minutes, ~7G peak)
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"

STRICT="${SEED_STRICT:-0}"
RUN_EXPORT=0
RUN_TEST=0
RUN_LEAN=0
RUN_ROCQ=0
RUN_T05=0
SELECTED=0

for arg in "$@"; do
  case "$arg" in
    --strict) STRICT=1 ;;
    --export) RUN_EXPORT=1; SELECTED=1 ;;
    --test)   RUN_TEST=1;   SELECTED=1 ;;
    --lean)   RUN_LEAN=1;   SELECTED=1 ;;
    --rocq)   RUN_ROCQ=1;   SELECTED=1 ;;
    --t05)    RUN_T05=1;    SELECTED=1 ;;
    *)
      echo "Unknown flag: $arg" >&2
      exit 2
      ;;
  esac
done

if [ "$SELECTED" -eq 0 ]; then
  RUN_EXPORT=1
  RUN_TEST=1
  RUN_LEAN=1
  RUN_ROCQ=1
fi

find_tool() {
  local name="$1"
  local env_var="$2"
  local nix_glob="$3"
  if [ -n "${!env_var:-}" ] && [ -x "${!env_var}" ]; then
    printf '%s\n' "${!env_var}"
    return 0
  fi
  if command -v "$name" >/dev/null 2>&1; then
    command -v "$name"
    return 0
  fi
  local candidate
  # shellcheck disable=SC2086
  candidate=$(ls -d $nix_glob 2>/dev/null | sort -V | tail -n 1 || true)
  if [ -n "$candidate" ] && [ -x "$candidate" ]; then
    printf '%s\n' "$candidate"
    return 0
  fi
  return 1
}

if [ "$RUN_EXPORT" -eq 1 ]; then
  echo "==> [1/4] Checking exported Lean/Rocq seed trees..."
  npx tsx seed/export.ts --check
fi

if [ "$RUN_TEST" -eq 1 ]; then
  echo "==> [2/4] Running seed/seed.test.disp..."
  EVAL_ARGS=()
  if [ "${SEED_EAGER:-0}" = "1" ]; then
    EVAL_ARGS+=(--evaluator=eager)
  fi
  timeout 60s npx tsx src/run.ts "${EVAL_ARGS[@]}" seed/seed.test.disp
fi

if [ "$RUN_LEAN" -eq 1 ]; then
  echo "==> [3/4] Compiling Lean 4 seed framework..."
  LEAN_EXE="$(find_tool lean LEAN_BIN '/nix/store/*-lean4-*/bin/lean')" || {
    echo "ERROR: lean binary not found (install Lean 4 or set LEAN_BIN)" >&2
    exit 1
  }
  echo "    using: $LEAN_EXE ($("$LEAN_EXE" --version | head -n 1))"

  # Verify Spec.lean has zero proof placeholders outside comments (POSIX awk, no node needed)
  if awk '
    {
      line = $0
      gsub(/\/-[^-]*-\//, "", line)
      if (in_comment) {
        if (sub(/.*-\//, "", line)) in_comment = 0
        else next
      }
      if (sub(/\/-.*/, "", line)) in_comment = 1
      sub(/--.*/, "", line)
      if (line ~ /(^|[^[:alnum:]_])(sorry|admit|axiom)([^[:alnum:]_]|$)/) found = 1
    }
    END { exit(found ? 0 : 1) }
  ' seed/Lean/Spec.lean; then
    echo "ERROR: seed/Lean/Spec.lean must contain only theorem statements (found sorry/admit/axiom)" >&2
    exit 1
  fi

  TMP_LEAN="$(mktemp -d "${TMPDIR:-/tmp}/disp-seed-lean-XXXXXX")"
  trap 'rm -rf "$TMP_LEAN"' EXIT
  # Imports first: each module only needs the ones before it.
  for m in Tree SeedTree Lift SeedLift Spec Sem Model Sound; do
    LEAN_PATH="$TMP_LEAN" "$LEAN_EXE" -o "$TMP_LEAN/$m.olean" "seed/Lean/$m.lean"
  done
  LEAN_OUT="$(LEAN_PATH="$TMP_LEAN" "$LEAN_EXE" seed/Lean/Proofs.lean 2>&1)"
  printf '%s\n' "$LEAN_OUT"
  rm -rf "$TMP_LEAN"
  trap - EXIT

  if printf '%s\n' "$LEAN_OUT" | grep -q "'DispSeed.seed_as_identity_proved'.*sorryAx"; then
    echo "ERROR: seed_as_identity_proved must have zero sorryAx" >&2
    exit 1
  fi
  if [ "$STRICT" = "1" ]; then
    if printf '%s\n' "$LEAN_OUT" | grep -q "sorryAx"; then
      echo "ERROR: SEED_STRICT=1 failed — sorryAx still present in Lean Proofs.lean" >&2
      exit 1
    fi
    # The whole bundle may rest on `propext` and `Quot.sound` only.
    LEAN_AXIOMS="$(printf '%s\n' "$LEAN_OUT" | tr '\n' ' ' \
      | sed -n "s/.*'DispSeed.seedProofs' depends on axioms: \[\([^]]*\)\].*/\1/p")"
    if [ -z "$LEAN_AXIOMS" ] && ! printf '%s\n' "$LEAN_OUT" \
        | grep -q "'DispSeed.seedProofs' does not depend on any axioms"; then
      echo "ERROR: SEED_STRICT=1 failed — no axiom report for DispSeed.seedProofs" >&2
      exit 1
    fi
    for ax in $(printf '%s' "$LEAN_AXIOMS" | tr ',' ' '); do
      case "$ax" in
        propext|Quot.sound) ;;
        *)
          echo "ERROR: SEED_STRICT=1 failed — DispSeed.seedProofs depends on axiom $ax" >&2
          exit 1
          ;;
      esac
    done
  fi
fi

if [ "$RUN_ROCQ" -eq 1 ]; then
  echo "==> [4/4] Compiling Rocq 9 seed framework..."
  ROCQ_EXE="$(find_tool rocq ROCQ_BIN '/nix/store/*-rocq-*/bin/rocq')" || {
    echo "ERROR: rocq binary not found (install Rocq 9 or set ROCQ_BIN)" >&2
    exit 1
  }
  echo "    using: $ROCQ_EXE ($("$ROCQ_EXE" --version | head -n 1))"

  # Verify Spec.v has zero proof placeholders outside comments (note: works without node in Rocq container)
  if awk '
    {
      line = $0
      gsub(/\(\*[^*]*\*\)/, "", line)
      if (in_comment) {
        if (sub(/.*\*\)/, "", line)) in_comment = 0
        else next
      }
      if (sub(/\(\*.*/, "", line)) in_comment = 1
      if (line ~ /(^|[^[:alnum:]_])(Admitted|Axiom)([^[:alnum:]_]|$)/) found = 1
    }
    END { exit(found ? 0 : 1) }
  ' seed/Rocq/Spec.v; then
    echo "ERROR: seed/Rocq/Spec.v must contain only theorem statements (found Admitted/Axiom)" >&2
    exit 1
  fi

  TMP_ROCQ="$(mktemp -d "${TMPDIR:-/tmp}/disp-seed-rocq-XXXXXX")"
  trap 'rm -rf "$TMP_ROCQ"' EXIT
  cp seed/Rocq/*.v "$TMP_ROCQ/"
  # Imports first: each module only needs the ones before it.
  for m in Tree SeedTree Lift SeedLift Spec Sem Model Sound; do
    "$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispSeed -noglob "$TMP_ROCQ/$m.v"
  done
  ROCQ_OUT="$("$ROCQ_EXE" compile -Q "$TMP_ROCQ" DispSeed -noglob "$TMP_ROCQ/Proofs.v" 2>&1)"
  printf '%s\n' "$ROCQ_OUT"
  rm -rf "$TMP_ROCQ"
  trap - EXIT

  if ! printf '%s\n' "$ROCQ_OUT" | head -n 1 | grep -q "Closed under the global context"; then
    echo "ERROR: SeedProofs.seed_as_identity must be closed under the global context" >&2
    exit 1
  fi
  if [ "$STRICT" = "1" ]; then
    if printf '%s\n' "$ROCQ_OUT" | grep -q "^Axioms:"; then
      echo "ERROR: SEED_STRICT=1 failed — open Axioms/Admitted still present in Rocq Proofs.v" >&2
      exit 1
    fi
    # One `Closed under the global context` per `Print Assumptions` in Proofs.v.
    ROCQ_WANT="$(grep -c '^Print Assumptions ' seed/Rocq/Proofs.v || true)"
    ROCQ_GOT="$(printf '%s\n' "$ROCQ_OUT" | grep -c '^Closed under the global context' || true)"
    if [ "$ROCQ_WANT" -lt 6 ] || [ "$ROCQ_GOT" != "$ROCQ_WANT" ]; then
      echo "ERROR: SEED_STRICT=1 failed — $ROCQ_GOT of $ROCQ_WANT Rocq theorems are closed" >&2
      exit 1
    fi
  fi
fi

if [ "$RUN_T05" -eq 1 ]; then
  echo "==> [t05] Running seed/t05/t05.test.disp and the T_0-checked law modules..."
  timeout 120s npx tsx src/run.ts seed/t05/t05.test.disp
  # A module's annotations are checked only when another file `use`s it, and each module runs
  # in its own process so the evaluator's memory is freed between them.
  TMP_T05="$(mktemp -d "${TMPDIR:-/tmp}/disp-seed-t05-XXXXXX")"
  trap 'rm -rf "$TMP_T05"' EXIT
  for mod in seed/t05/laws/*.disp seed/t05/soundness.disp; do
    printf 'let M := use "%s"\nx := t\n' "$ROOT_DIR/$mod" > "$TMP_T05/root.disp"
    echo "    $mod"
    timeout 900s npx tsx src/run.ts "$TMP_T05/root.disp" >/dev/null
  done
  rm -rf "$TMP_T05"
  trap - EXIT
fi

echo "==> All selected seed verification checks passed."
