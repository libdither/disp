#!/usr/bin/env bash
# Build wasm-eval as an in-process NATIVE Node N-API addon (artifacts/wasm_eval.node) for disp's
# Session backend, plus the wasm-cli tool (artifacts/wasm-cli). Both are gitignored.
#
# Native only: the Cranelift JIT needs executable pages, which wasm32 can't give.
#
#   ./build-native.sh          addon + wasm-cli
#   ./build-native.sh --no-cli addon only
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
command -v cargo >/dev/null || { echo "cargo not found — install Rust (https://rustup.rs)" >&2; exit 1; }

CLI=yes
for a in "$@"; do
  case "$a" in
    --no-cli) CLI=no ;;
    *) echo "usage: $0 [--no-cli]" >&2; exit 2 ;;
  esac
done

TARGET_DIR="${CARGO_TARGET_DIR:-$HERE/crate/target}"

# --profile napi: release opt-level/LTO but panic="unwind" (napi-rs maps a Rust panic to a
# thrown JS Error via catch_unwind). --features napi pulls napi/napi-derive. --lib: skip bins.
( cd "$HERE/crate" && cargo build --profile napi --features napi --lib )

mkdir -p "$HERE/artifacts"
# The cdylib IS a valid Node addon (napi-derive emits napi_register_module_v1), so it loads
# directly via require() — no @napi-rs/cli needed for this one host triple.
LIB=""
for f in libwasm_eval.so libwasm_eval.dylib wasm_eval.dll; do
  [ -f "$TARGET_DIR/napi/$f" ] && { LIB="$TARGET_DIR/napi/$f"; break; }
done
[ -n "$LIB" ] || { echo "wasm-eval: no libwasm_eval.{so,dylib} / wasm_eval.dll under $TARGET_DIR/napi" >&2; exit 1; }
cp "$LIB" "$HERE/artifacts/wasm_eval.node"
echo "wasm-eval: built $HERE/artifacts/wasm_eval.node"

if [ "$CLI" = yes ]; then
  ( cd "$HERE/crate" && cargo build --release --bin wasm-cli )
  BIN="$TARGET_DIR/release/wasm-cli"
  [ -f "$BIN" ] || BIN="$BIN.exe"
  cp "$BIN" "$HERE/artifacts/wasm-cli"
  echo "wasm-eval: built $HERE/artifacts/wasm-cli"
fi
