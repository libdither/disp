#!/usr/bin/env bash
# Verify Disp's evaluator-map soundness proofs across all three checkers:
#   1. Lean 4  (proofs/lean/SoundEval.lean)
#   2. Rocq 9  (proofs/rocq/SoundEval.v)
#   3. Disp    (lib/kernel/tests/soundness_laws.disp + lib/kernel/tests/soundness.test.disp)
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT"

run_lean() {
  echo "=== [1/3] Verifying Lean 4 proof (proofs/lean/SoundEval.lean) ==="
  if command -v lean >/dev/null 2>&1; then
    lean proofs/lean/SoundEval.lean
  elif command -v nix-shell >/dev/null 2>&1; then
    nix-shell -p lean4 --run 'lean proofs/lean/SoundEval.lean'
  else
    echo "error: neither lean nor nix-shell found on PATH" >&2
    exit 1
  fi
}

run_rocq() {
  echo "=== [2/3] Verifying Rocq 9 proof (proofs/rocq/SoundEval.v) ==="
  local tmp_dir
  tmp_dir="$(mktemp -d /tmp/disp-rocq.XXXXXX)"
  trap 'rm -rf "$tmp_dir"' RETURN
  if command -v rocq >/dev/null 2>&1; then
    rocq compile -noglob -o "$tmp_dir/SoundEval.vo" proofs/rocq/SoundEval.v
  elif command -v nix-shell >/dev/null 2>&1; then
    nix-shell -p rocq-core --run "rocq compile -noglob -o '$tmp_dir/SoundEval.vo' proofs/rocq/SoundEval.v"
  else
    echo "error: neither rocq nor nix-shell found on PATH" >&2
    exit 1
  fi
}

run_disp() {
  echo "=== [3/3] Verifying Disp proofs (lib/kernel/tests/soundness.test.disp + soundness_laws.disp) ==="
  if command -v systemd-run >/dev/null 2>&1; then
    timeout 120 systemd-run --user --scope -p MemoryMax=6G -p MemorySwapMax=2G \
      npx tsx src/run.ts --stats lib/kernel/tests/soundness.test.disp
  else
    timeout 120 npx tsx src/run.ts --stats lib/kernel/tests/soundness.test.disp
  fi
}

run_lean
run_rocq
run_disp
echo "=== All 3 verifiers (Lean 4, Rocq 9, Disp) passed! ==="
