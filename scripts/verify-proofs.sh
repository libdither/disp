#!/usr/bin/env bash
# Verify Disp's evaluator-map soundness proofs across all verifiers:
#   1. Lean 4  (proofs/lean/SoundEval.lean)
#   2. Rocq 9  (proofs/rocq/SoundEval.v)
#   3. Pinning (test/soundness-pin.test.ts — bit-for-bit Lean/Rocq vs compiled Disp trees)
#   4. Disp    (lib/kernel/tests/soundness_laws.disp + lib/kernel/tests/soundness.test.disp)
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT"

run_lean() {
  echo "=== [1/4] Verifying Lean 4 proof (proofs/lean/SoundEval.lean) ==="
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
  echo "=== [2/4] Verifying Rocq 9 proof (proofs/rocq/SoundEval.v) ==="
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

run_pin() {
  echo "=== [3/4] Verifying compiled-tree pinning (test/soundness-pin.test.ts) ==="
  if command -v systemd-run >/dev/null 2>&1; then
    timeout 60 systemd-run --user --scope -p MemoryMax=4G -p MemorySwapMax=2G \
      npx vitest run test/soundness-pin.test.ts
  else
    timeout 60 npx vitest run test/soundness-pin.test.ts
  fi
}

run_disp() {
  echo "=== [4/4] Verifying Disp proofs (lib/kernel/tests/soundness.test.disp + soundness_laws.disp) ==="
  if command -v systemd-run >/dev/null 2>&1; then
    timeout 120 systemd-run --user --scope -p MemoryMax=6G -p MemorySwapMax=2G \
      npx tsx src/run.ts --stats lib/kernel/tests/soundness.test.disp
  else
    timeout 120 npx tsx src/run.ts --stats lib/kernel/tests/soundness.test.disp
  fi
}

run_lean
run_rocq
run_pin
run_disp
echo "=== All 4 verifiers (Lean 4, Rocq 9, compiled-tree pinning, Disp) passed! ==="
