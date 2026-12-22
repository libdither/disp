#!/usr/bin/env bash
# Build boot/disp-boot's core tree reducer to wasm32-unknown-unknown for the browser playground.
# Output: website/static/disp_boot.wasm (or custom path via -o).
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(cd "$HERE/../.." && pwd)"
OUT="${1:-$ROOT/website/static/disp_boot.wasm}"
TARGET="wasm32-unknown-unknown"

command -v cargo >/dev/null || { echo "cargo not found — install Rust (https://rustup.rs)" >&2; exit 1; }

SYSROOT="$(rustc --print sysroot)"
if [ ! -d "$SYSROOT/lib/rustlib/$TARGET" ]; then
  if command -v rustup >/dev/null; then
    echo "disp-boot: adding rust target $TARGET"
    rustup target add "$TARGET"
  else
    echo "disp-boot: $TARGET std not installed and rustup absent — add the wasm32 std to your toolchain" >&2
    exit 1
  fi
fi

if ! command -v rust-lld >/dev/null 2>&1 && ! command -v wasm-ld >/dev/null 2>&1; then
  if [ -d /nix/store ]; then
    WASMLD="$(ls /nix/store/*-lld-*/bin/wasm-ld 2>/dev/null | head -1 || true)"
    if [ -n "${WASMLD:-}" ]; then
      echo "disp-boot: using discovered wasm-ld: $WASMLD"
      export CARGO_TARGET_WASM32_UNKNOWN_UNKNOWN_LINKER="$WASMLD"
    fi
  fi
fi

TARGET_DIR="${CARGO_TARGET_DIR:-$HERE/target}"
( cd "$HERE" && cargo build --locked --release --target "$TARGET" --lib --target-dir "$TARGET_DIR" )
mkdir -p "$(dirname "$OUT")"
cp "$TARGET_DIR/$TARGET/release/disp_boot.wasm" "$OUT"
ls -lh "$OUT"
