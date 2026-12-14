#!/usr/bin/env bash
# Build lean Rust bootstrapper `disp-boot` (zero Cranelift/Wasm/egg/N-API) and bootstrap
# the standalone Linux x86-64 or AArch64 ELF64 compiler used by bin/disp.
#
# Usage:
#   ./scripts/bootstrap.sh                    # build boot/disp-boot + bin/disp-native
#   ./scripts/bootstrap.sh -o <out>           # custom output path (default: bin/disp-native)
#   ./scripts/bootstrap.sh --verify-fixpoint  # also check Stage-2 == Stage-3 (two self-builds) by SHA-256
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"

OUT="bin/disp-native"
VERIFY_FIXPOINT=0

while [ $# -gt 0 ]; do
  case "$1" in
    -o|--out)
      [[ $# -ge 2 && -n "$2" ]] || { echo "missing output path" >&2; exit 2; }
      OUT="$2"
      [[ "$OUT" == */* ]] || OUT="./$OUT"
      shift 2 ;;
    --verify-fixpoint) VERIFY_FIXPOINT=1; shift ;;
    -h|--help) sed -n '2,9p' "$0"; exit 0 ;;
    *) echo "Unknown argument: $1" >&2; exit 2 ;;
  esac
done

run_capped() {
  local mem="$1" secs="$2"
  shift 2
  if [[ -z "${CI:-}" && -n "${XDG_RUNTIME_DIR:-}" ]] && command -v systemd-run >/dev/null 2>&1 &&
     ! grep -q '/run-[^/]*\.scope$' /proc/self/cgroup && systemd-run --user --scope -q true 2>/dev/null; then
    systemd-run --user --scope -q -p "MemoryMax=$mem" -p MemorySwapMax=1G timeout "$secs" "$@"
  else
    timeout "$secs" "$@"
  fi
}

INPUTS="$(./scripts/compiler-key.sh)"
echo "==> [1/2] Building lean Rust disp-boot (release)..."
TARGET_DIR="${CARGO_TARGET_DIR:-boot/disp-boot/target}"
run_capped 6G 240 cargo build --locked --release --manifest-path boot/disp-boot/Cargo.toml --target-dir "$TARGET_DIR"

mkdir -p "$(dirname "$OUT")"
echo "==> [2/2] Bootstrapping standalone ELF64 $OUT..."
TMPD="$(mktemp -d "${TMPDIR:-/tmp}/disp-bootstrap-XXXXXX")"
trap 'rm -rf "$TMPD"' EXIT
if [[ "$(uname -m)" == aarch64 ]]; then
  run_capped 6G 900 "$TARGET_DIR/release/disp-boot" bootstrap -o "$TMPD/seed"
  echo "==> Compiling the remaining views with the native AArch64 seed..."
  run_capped 6G 420 "$TMPD/seed" --install-views "$OUT"
else
  run_capped 6G 900 "$TARGET_DIR/release/disp-boot" bootstrap -o "$OUT"
fi
chmod +x "$OUT"
ls -lh "$OUT"

if [ "$VERIFY_FIXPOINT" -eq 1 ]; then
  echo "==> Stage-1 ($OUT) self-build with native compiler views -> Stage-2..."
  run_capped 6G 600 "$OUT" self-build -o "$TMPD/disp-stage2"
  echo "==> [fixpoint] Stage-2 self-build -> Stage-3..."
  run_capped 6G 420 "$TMPD/disp-stage2" self-build -o "$TMPD/disp-stage3"
  S1_SHA="$(sha256sum "$OUT" | awk '{print $1}')"
  S2_SHA="$(sha256sum "$TMPD/disp-stage2" | awk '{print $1}')"
  S3_SHA="$(sha256sum "$TMPD/disp-stage3" | awk '{print $1}')"
  echo "  Stage-1: $S1_SHA"
  echo "  Stage-2: $S2_SHA"
  echo "  Stage-3: $S3_SHA"
  if [ "$S2_SHA" != "$S3_SHA" ]; then
    echo "ERROR: Stage-2 != Stage-3: self-build is not deterministic" >&2
    exit 1
  fi
  echo "==> Fixpoint verified: Stage-2 == Stage-3 bit-for-bit ($S2_SHA)"
  cp "$TMPD/disp-stage2" "$OUT"
  chmod +x "$OUT"
fi
if [[ "$INPUTS" != "$(./scripts/compiler-key.sh)" ]]; then
  echo "Compiler inputs changed during bootstrap" >&2
  exit 1
fi
printf '%s\n' "$INPUTS" > "$OUT.sources"
