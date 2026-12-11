#!/usr/bin/env bash
# Build lean Rust bootstrapper `disp-boot` (zero Cranelift/Wasm/egg/N-API) and bootstrap
# the standalone zero-libc Linux x86-64 ELF64 `bin/disp` compiler binary.
#
# Usage:
#   ./scripts/bootstrap.sh                    # build boot/disp-boot + bin/disp
#   ./scripts/bootstrap.sh -o <out>           # custom output path (default: bin/disp)
#   ./scripts/bootstrap.sh --verify-fixpoint  # also run Stage-1 -> Stage-2 -> Stage-3 SHA-256 fixpoint check
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"

OUT="bin/disp"
VERIFY_FIXPOINT=0

while [ $# -gt 0 ]; do
  case "$1" in
    -o|--out) OUT="$2"; shift 2 ;;
    --verify-fixpoint) VERIFY_FIXPOINT=1; shift ;;
    -h|--help) sed -n '2,8p' "$0"; exit 0 ;;
    *) echo "Unknown argument: $1" >&2; exit 2 ;;
  esac
done

run_capped() {
  local mem="$1" secs="$2"
  shift 2
  if command -v systemd-run >/dev/null 2>&1 && [ -n "${XDG_RUNTIME_DIR:-}" ]; then
    systemd-run --user --scope -q -p "MemoryMax=$mem" -p MemorySwapMax=1G timeout "$secs" "$@"
  else
    timeout "$secs" "$@"
  fi
}

echo "==> [1/2] Building lean Rust disp-boot (release)..."
run_capped 6G 240 cargo build --release --manifest-path boot/disp-boot/Cargo.toml

mkdir -p "$(dirname "$OUT")"
echo "==> [2/2] Bootstrapping standalone ELF64 $OUT..."
run_capped 6G 420 ./boot/disp-boot/target/release/disp-boot bootstrap -o "$OUT"
chmod +x "$OUT"
ls -lh "$OUT"

if [ "$VERIFY_FIXPOINT" -eq 1 ]; then
  TMPD="$(mktemp -d "${TMPDIR:-/tmp}/disp-fixpoint-XXXXXX")"
  trap 'rm -rf "$TMPD"' EXIT
  echo "==> [fixpoint] Stage-1 ($OUT) self-build -> Stage-2..."
  run_capped 6G 300 "$OUT" self-build -o "$TMPD/disp-stage2"
  echo "==> [fixpoint] Stage-2 self-build -> Stage-3..."
  run_capped 6G 300 "$TMPD/disp-stage2" self-build -o "$TMPD/disp-stage3"
  S1_SHA="$(sha256sum "$OUT" | awk '{print $1}')"
  S2_SHA="$(sha256sum "$TMPD/disp-stage2" | awk '{print $1}')"
  S3_SHA="$(sha256sum "$TMPD/disp-stage3" | awk '{print $1}')"
  echo "  Stage-1: $S1_SHA"
  echo "  Stage-2: $S2_SHA"
  echo "  Stage-3: $S3_SHA"
  if [ "$S2_SHA" = "$S3_SHA" ]; then
    cp "$TMPD/disp-stage2" "$OUT"
    chmod +x "$OUT"
    echo "==> Fixpoint verified: Stage-2 == Stage-3 bit-for-bit ($S2_SHA), installed at $OUT"
  else
    echo "==> [fixpoint] Stage-1 (Rust) -> Stage-2 watermark transition; verifying Stage-3 == Stage-4..."
    run_capped 6G 300 "$TMPD/disp-stage3" self-build -o "$TMPD/disp-stage4"
    S4_SHA="$(sha256sum "$TMPD/disp-stage4" | awk '{print $1}')"
    echo "  Stage-4: $S4_SHA"
    if [ "$S3_SHA" != "$S4_SHA" ]; then
      echo "ERROR: Stage-3 != Stage-4 fixpoint mismatch!" >&2
      exit 1
    fi
    cp "$TMPD/disp-stage3" "$OUT"
    chmod +x "$OUT"
    echo "==> Fixpoint verified: Stage-3 == Stage-4 bit-for-bit ($S3_SHA), installed at $OUT"
  fi
fi
