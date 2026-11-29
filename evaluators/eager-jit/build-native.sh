#!/usr/bin/env bash
# Build the eager-jit evaluator as an in-process NATIVE Node N-API addon
# (artifacts/eager_jit.node) for disp's Session backend, plus optionally the jit-cli bench binary.
#
#   Output: evaluators/eager-jit/artifacts/eager_jit.node   (gitignored; this produces it)
#           evaluators/eager-jit/artifacts/jit-cli          (with --cli, or whenever the bin exists)
#
# Native only: JIT code needs executable pages (mmap PROT_EXEC), which wasm32 can't give.
# The everyday loop never runs this: src/eval/eager-jit.ts skips the backend if the artifact
# is absent, so `npm test` stays green with no native addon.
#
#   ./build-native.sh          addon (+ jit-cli if crate/src/bin/jit-cli.rs exists)
#   ./build-native.sh --cli    addon + jit-cli (fails if the bin is missing)
#   ./build-native.sh --no-cli addon only
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
command -v cargo >/dev/null || { echo "cargo not found — install Rust (https://rustup.rs)" >&2; exit 1; }

CLI=auto
for a in "$@"; do
  case "$a" in
    --cli) CLI=yes ;;
    --no-cli) CLI=no ;;
    *) echo "usage: $0 [--cli|--no-cli]" >&2; exit 2 ;;
  esac
done

# --profile napi: release opt-level/LTO but panic="unwind" (napi-rs maps a Rust panic to a
# thrown JS Error via catch_unwind). --features napi pulls napi/napi-derive. --lib: skip bins.
( cd "$HERE/crate" && cargo build --profile napi --features napi --lib )

mkdir -p "$HERE/artifacts"
# The cdylib IS a valid Node addon (napi-derive emits napi_register_module_v1), so it loads
# directly via require() — no @napi-rs/cli needed for this one host triple.
LIB=""
for f in libeager_jit.so libeager_jit.dylib eager_jit.dll; do
  [ -f "$HERE/crate/target/napi/$f" ] && { LIB="$HERE/crate/target/napi/$f"; break; }
done
[ -n "$LIB" ] || { echo "eager-jit: no libeager_jit.{so,dylib} / eager_jit.dll under crate/target/napi" >&2; exit 1; }
cp "$LIB" "$HERE/artifacts/eager_jit.node"
echo "eager-jit: built $HERE/artifacts/eager_jit.node"

if [ "$CLI" = auto ] && [ -f "$HERE/crate/src/bin/jit-cli.rs" ]; then CLI=yes; fi
if [ "$CLI" = yes ]; then
  ( cd "$HERE/crate" && cargo build --release --bin jit-cli )
  BIN="$HERE/crate/target/release/jit-cli"
  [ -f "$BIN" ] || BIN="$BIN.exe"
  cp "$BIN" "$HERE/artifacts/jit-cli"
  echo "eager-jit: built $HERE/artifacts/jit-cli"
fi
