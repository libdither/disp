#!/usr/bin/env bash
# Verify Disp's verified core (`core/kernel.disp`) soundness proofs across all verifiers:
#   1. Core export freshness + Disp runtime/exploit suite (`./core/verify.sh --export --test`)
#   2. Lean 4 strict verification (`./core/verify.sh --lean --strict`, zero sorry / custom axioms)
#   3. Rocq 9 strict verification (`./core/verify.sh --rocq --strict`, zero Admitted / axioms)
#   4. Compiled-tree pinning (`test/soundness-pin.test.ts` — bit-for-bit Lean/Rocq vs Disp trees)
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT"

echo "=== [1-3/4] Running ./core/verify.sh --strict ==="
CORE_EAGER=1 ./core/verify.sh --strict

echo "=== [4/4] Verifying compiled-tree pinning (test/soundness-pin.test.ts) ==="
if command -v systemd-run >/dev/null 2>&1; then
  timeout 60 systemd-run --user --scope -p MemoryMax=4G -p MemorySwapMax=2G \
    npx vitest run test/soundness-pin.test.ts
else
  timeout 60 npx vitest run test/soundness-pin.test.ts
fi

echo "=== All 4 verifiers (export/test, Lean 4, Rocq 9, compiled-tree pinning) passed! ==="
