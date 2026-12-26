#!/usr/bin/env bash
# Build or refresh the standalone zero-libc Linux x86-64 ELF64 compiler used by bin/disp.
#
# By default, seeds from a local cached compiler or the rolling GitHub Release (`seed-latest`)
# to avoid a ~12 min Stage-0 Rust tree-interpreter bootstrap on every edit, falling back to
# Stage 0 automatically if no compatible seed is available or seeded self-build fails.
#
# Usage:
#   ./scripts/bootstrap.sh                      # build bin/disp-native (seeded by default)
#   ./scripts/bootstrap.sh -o <out>             # custom output path (default: bin/disp-native)
#   ./scripts/bootstrap.sh --verify-fixpoint    # verify self-build determinism by SHA-256
#   ./scripts/bootstrap.sh --from-seed          # explicit seeded mode (default)
#   ./scripts/bootstrap.sh --seed <path>        # seed from a specific compiler executable
#   ./scripts/bootstrap.sh --from-stage0        # opt out: build from scratch via Rust disp-boot
#   ./scripts/bootstrap.sh --no-download        # do not fetch seed-latest from GitHub Releases
#   ./scripts/bootstrap.sh --exact-seed-only    # use verified exact seed-latest/cache hit only; fail if no match
#   ./scripts/bootstrap.sh --rebuild            # bypass exact cache/seed-latest hit and run full build
#   ./scripts/bootstrap.sh --stage1-view-cache  # allow view cache in seeded Stage-1 while Stage-2/3 stay uncached
#
# Environment overrides:
#   DISP_BOOTSTRAP_FROM_STAGE0=1   same as --from-stage0
#   DISP_NO_SEED_DOWNLOAD=1        same as --no-download
#   DISP_CACHE_DIR=<dir>           shared native cache dir (default: ~/.cache/disp/native)
#   DISP_SEED_URL=<base-url>       base URL for seed-latest release assets
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"
export DISP_ROOT="$ROOT_DIR"

OUT="bin/disp-native"
VERIFY_FIXPOINT=0
MODE="seed"
EXPLICIT_SEED=""
NO_DOWNLOAD="${DISP_NO_SEED_DOWNLOAD:-0}"
STRICT_SEED=0
EXACT_SEED_ONLY=0
REBUILD=0
STAGE1_VIEW_CACHE=0
if [[ "${DISP_BOOTSTRAP_FROM_STAGE0:-0}" == "1" ]]; then
  MODE="stage0"
fi

while [ $# -gt 0 ]; do
  case "$1" in
    -o|--out)
      [[ $# -ge 2 && -n "$2" ]] || { echo "missing output path" >&2; exit 2; }
      OUT="$2"
      [[ "$OUT" == */* ]] || OUT="./$OUT"
      shift 2 ;;
    --verify-fixpoint) VERIFY_FIXPOINT=1; shift ;;
    --from-stage0) MODE="stage0"; shift ;;
    --from-seed) MODE="seed"; shift ;;
    --seed)
      [[ $# -ge 2 && -n "$2" ]] || { echo "missing seed path" >&2; exit 2; }
      MODE="seed"
      EXPLICIT_SEED="$2"
      shift 2 ;;
    --strict-seed) STRICT_SEED=1; shift ;;
    --no-download) NO_DOWNLOAD=1; shift ;;
    --exact-seed-only) EXACT_SEED_ONLY=1; shift ;;
    --rebuild) REBUILD=1; shift ;;
    --stage1-view-cache) STAGE1_VIEW_CACHE=1; shift ;;
    -h|--help) sed -n '2,24p' "$0"; exit 0 ;;
    *) echo "Unknown argument: $1" >&2; exit 2 ;;
  esac
done

if [[ "$EXACT_SEED_ONLY" -eq 1 && ( "$REBUILD" -eq 1 || "$MODE" == "stage0" || -n "$EXPLICIT_SEED" ) ]]; then
  echo "ERROR: --exact-seed-only cannot be combined with --rebuild, --from-stage0, or --seed" >&2
  exit 2
fi

SHARED_CACHE="${DISP_CACHE_DIR:-${XDG_CACHE_HOME:-$HOME/.cache}/disp/native}"
SEED_URL="${DISP_SEED_URL:-https://github.com/libdither/disp/releases/download/seed-latest}"
SEED_ASSET="disp-native-linux-x86_64"
MAX_CACHED_KEYS="${DISP_CACHE_MAX_KEYS:-4}"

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

file_sha256() {
  sha256sum "$1" | awk '{print $1}'
}

compiler_works() {
  local bin="$1"
  [[ -x "$bin" ]] && timeout 15 "$bin" --help >/dev/null 2>&1
}

exact_hit_in_dir() {
  local dir="$1" need_fp="$2" key="$3"
  [[ -x "$dir/disp" && -r "$dir/disp.sources" && "$(<"$dir/disp.sources")" == "$key" ]] || return 1
  if [[ "$need_fp" -eq 1 ]]; then
    [[ -r "$dir/disp.fixpoint" ]] || return 1
    local want got
    want="$(<"$dir/disp.fixpoint")"
    got="$(file_sha256 "$dir/disp")"
    [[ -n "$want" && "$want" == "$got" ]] || return 1
  fi
  compiler_works "$dir/disp"
}

prune_shared_cache() {
  local keep_key="$1"
  [[ -d "$SHARED_CACHE/keyed" ]] || return 0
  local latest_target=""
  if [[ -L "$SHARED_CACHE/seed-latest" ]]; then
    latest_target="$(readlink "$SHARED_CACHE/seed-latest" || true)"
  fi
  local dirs=()
  while IFS= read -r d; do
    [[ -n "$d" ]] && dirs+=("$d")
  done < <(ls -1dt "$SHARED_CACHE/keyed"/* 2>/dev/null || true)
  local kept=0
  for d in "${dirs[@]}"; do
    local base
    base="$(basename "$d")"
    if [[ "$base" == "$keep_key" || "$latest_target" == *"$base/disp" ]]; then
      kept=$((kept + 1))
      continue
    fi
    if [[ "$kept" -lt "$MAX_CACHED_KEYS" ]]; then
      kept=$((kept + 1))
    else
      rm -rf -- "$d"
    fi
  done
}

store_in_shared_cache() {
  local bin="$1" key="$2" fp_verified="$3"
  mkdir -p "$SHARED_CACHE/keyed" 2>/dev/null || return 0
  (
    exec 9>"$SHARED_CACHE/cache.lock"
    flock 9
    local dest="$SHARED_CACHE/keyed/$key"
    mkdir -p "$dest"
    local tmp
    tmp="$(mktemp "$dest/.disp.XXXXXX")"
    cp -f "$bin" "$tmp"
    chmod 755 "$tmp"
    mv -f "$tmp" "$dest/disp"
    printf '%s\n' "$key" > "$dest/disp.sources"
    if [[ "$fp_verified" -eq 1 ]]; then
      file_sha256 "$dest/disp" > "$dest/disp.fixpoint"
    fi
    touch "$dest"
    ln -sfn "keyed/$key/disp" "$SHARED_CACHE/seed-latest"
    prune_shared_cache "$key"
  ) 2>/dev/null || true
}

install_output() {
  local src="$1" inputs="$2" fp_verified="$3"
  local built_inputs
  built_inputs="$(./scripts/compiler-key.sh)"
  if [[ "$inputs" != "$built_inputs" ]]; then
    echo "Compiler inputs changed during bootstrap" >&2
    exit 1
  fi
  mkdir -p "$(dirname "$OUT")"
  local tmp_out
  tmp_out="$(mktemp "$(dirname "$OUT")/.disp-out.XXXXXX")"
  cp -f "$src" "$tmp_out"
  chmod 755 "$tmp_out"
  rm -f -- "$OUT.sources" "$OUT.fixpoint"
  mv -f "$tmp_out" "$OUT"
  printf '%s\n' "$inputs" > "$OUT.sources"
  if [[ "$fp_verified" -eq 1 ]]; then
    file_sha256 "$OUT" > "$OUT.fixpoint"
  fi
  store_in_shared_cache "$OUT" "$inputs" "$fp_verified"
  ls -lh "$OUT"
}

can_download_seed() {
  [[ "$NO_DOWNLOAD" != "1" ]] || return 1
  command -v curl >/dev/null 2>&1 && command -v gzip >/dev/null 2>&1 || return 1
  if [[ "$SEED_URL" == file://* ]]; then
    return 0
  fi
  [[ "$(uname -s)" == "Linux" && "$(uname -m)" == "x86_64" ]]
}

fetch_remote_manifest() {
  local dest="$1"
  can_download_seed || return 1
  curl -fsSL --connect-timeout 5 --max-time 15 "$SEED_URL/$SEED_ASSET.manifest" -o "$dest" 2>/dev/null || return 1
}

parse_manifest_field() {
  local file="$1" key="$2"
  awk -F= -v k="$key" '$1 == k { print $2; exit }' "$file" | tr -d '\r\n'
}

is_sha256_hex() {
  [[ "$1" =~ ^[0-9a-f]{64}$ ]]
}

download_remote_seed() {
  local dest_dir="$1" require_manifest="${2:-0}" expected_key="${3:-}"
  can_download_seed || return 1
  mkdir -p "$dest_dir"
  echo "==> Fetching seed binary from $SEED_URL..." >&2
  local want_gz="" want_bin="" seed_key="" has_manifest=0
  if fetch_remote_manifest "$dest_dir/seed.manifest"; then
    local ver
    ver="$(parse_manifest_field "$dest_dir/seed.manifest" version)"
    seed_key="$(parse_manifest_field "$dest_dir/seed.manifest" sources)"
    want_gz="$(parse_manifest_field "$dest_dir/seed.manifest" gz_sha256)"
    want_bin="$(parse_manifest_field "$dest_dir/seed.manifest" bin_sha256)"
    if [[ "$ver" == "1" ]] && is_sha256_hex "$seed_key" && is_sha256_hex "$want_gz" && is_sha256_hex "$want_bin"; then
      has_manifest=1
      printf '%s\n' "$seed_key" > "$dest_dir/seed.sources"
    elif [[ "$require_manifest" -eq 1 ]]; then
      echo "WARNING: remote seed manifest is malformed" >&2
      return 1
    fi
  fi
  if [[ "$require_manifest" -eq 1 && "$has_manifest" -ne 1 ]]; then
    echo "WARNING: remote seed manifest missing; refusing unbundled exact-seed hit" >&2
    return 1
  fi
  if [[ -n "$expected_key" && "$seed_key" != "$expected_key" ]]; then
    return 1
  fi
  if [[ "$has_manifest" -ne 1 ]]; then
    # Legacy fallback (for bootstrapping as a build seed against older releases without a manifest).
    curl -fsSL --connect-timeout 5 --max-time 60 "$SEED_URL/$SEED_ASSET.gz.sha256" -o "$dest_dir/seed.gz.sha256" 2>/dev/null || return 1
    curl -fsSL --connect-timeout 5 --max-time 60 "$SEED_URL/$SEED_ASSET.sha256" -o "$dest_dir/seed.sha256" 2>/dev/null || return 1
    want_gz="$(awk '{print $1}' "$dest_dir/seed.gz.sha256")"
    want_bin="$(awk '{print $1}' "$dest_dir/seed.sha256")"
    if ! is_sha256_hex "$want_gz" || ! is_sha256_hex "$want_bin"; then
      echo "WARNING: remote legacy seed checksum is malformed" >&2
      return 1
    fi
  fi
  curl -fsSL --connect-timeout 5 --max-time 60 "$SEED_URL/$SEED_ASSET.gz" -o "$dest_dir/seed.gz" 2>/dev/null || return 1
  local got_gz got_bin
  got_gz="$(file_sha256 "$dest_dir/seed.gz")"
  if [[ -z "$want_gz" || "$want_gz" != "$got_gz" ]]; then
    echo "WARNING: downloaded seed archive SHA-256 mismatch (got $got_gz, expected $want_gz)" >&2
    return 1
  fi
  rm -f -- "$dest_dir/seed" "$dest_dir/seed.tmp"
  gzip -dc "$dest_dir/seed.gz" > "$dest_dir/seed.tmp" || { rm -f -- "$dest_dir/seed.tmp"; return 1; }
  got_bin="$(file_sha256 "$dest_dir/seed.tmp")"
  if [[ -z "$want_bin" || "$want_bin" != "$got_bin" ]]; then
    echo "WARNING: downloaded seed binary SHA-256 mismatch (got $got_bin, expected $want_bin)" >&2
    rm -f -- "$dest_dir/seed.tmp"
    return 1
  fi
  chmod +x "$dest_dir/seed.tmp"
  if ! compiler_works "$dest_dir/seed.tmp"; then
    echo "WARNING: downloaded seed binary failed smoke check" >&2
    rm -f -- "$dest_dir/seed.tmp"
    return 1
  fi
  mv -f "$dest_dir/seed.tmp" "$dest_dir/seed"
  if [[ "$has_manifest" -eq 1 && -n "$seed_key" ]]; then
    store_in_shared_cache "$dest_dir/seed" "$seed_key" 1
  fi
  return 0
}

run_stage0() {
  local inputs="$1"
  local stage1="$TMPD/disp-stage1"
  local boot_bin=""
  if [[ -n "${DISP_BOOT_BIN:-}" ]]; then
    boot_bin="$DISP_BOOT_BIN"
  else
    echo "==> [1/2] Building lean Rust disp-boot (release)..."
    local target_dir="${CARGO_TARGET_DIR:-boot/disp-boot/target}"
    run_capped 6G 240 cargo build --locked --release --bin disp-boot --manifest-path boot/disp-boot/Cargo.toml --target-dir "$target_dir"
    boot_bin="$target_dir/release/disp-boot"
  fi
  echo "==> [2/2] Bootstrapping standalone ELF64 $OUT from Stage 0..."
  run_capped 6G 1200 "$boot_bin" bootstrap -o "$stage1"
  chmod +x "$stage1"

  if [[ "$VERIFY_FIXPOINT" -eq 1 ]]; then
    echo "==> [fixpoint] Stage-1 self-build -> Stage-2..."
    DISP_VIEW_CACHE=0 run_capped 6G 600 "$stage1" self-build -o "$TMPD/disp-stage2"
    echo "==> [fixpoint] Stage-2 self-build -> Stage-3..."
    DISP_VIEW_CACHE=0 run_capped 6G 600 "$TMPD/disp-stage2" self-build -o "$TMPD/disp-stage3"
    local s1_sha s2_sha s3_sha
    s1_sha="$(file_sha256 "$stage1")"
    s2_sha="$(file_sha256 "$TMPD/disp-stage2")"
    s3_sha="$(file_sha256 "$TMPD/disp-stage3")"
    echo "  Stage-1: $s1_sha"
    echo "  Stage-2: $s2_sha"
    echo "  Stage-3: $s3_sha"
    if [[ "$s2_sha" != "$s3_sha" ]]; then
      echo "ERROR: Stage-2 != Stage-3: self-build is not deterministic" >&2
      exit 1
    fi
    echo "==> Fixpoint verified: Stage-2 == Stage-3 bit-for-bit ($s2_sha), installed at $OUT"
    install_output "$TMPD/disp-stage2" "$inputs" 1
  else
    install_output "$stage1" "$inputs" 0
  fi
}

run_seeded() {
  local seed_path="$1" inputs="$2"
  cp -f "$seed_path" "$TMPD/seed-exec"
  chmod +x "$TMPD/seed-exec"
  echo "==> [seeded] Seed ($seed_path) self-build -> Stage-1..."
  local vc_env="${DISP_VIEW_CACHE:-1}"
  if [[ "$VERIFY_FIXPOINT" -eq 1 && "$STAGE1_VIEW_CACHE" -eq 0 ]]; then
    vc_env=0
  fi
  if ! DISP_VIEW_CACHE="$vc_env" run_capped 6G 600 "$TMPD/seed-exec" self-build -o "$TMPD/disp-stage1"; then
    return 1
  fi
  chmod +x "$TMPD/disp-stage1"
  if ! compiler_works "$TMPD/disp-stage1"; then
    return 1
  fi

  if [[ "$VERIFY_FIXPOINT" -eq 0 ]]; then
    install_output "$TMPD/disp-stage1" "$inputs" 0
    return 0
  fi

  echo "==> [fixpoint] Stage-1 self-build -> Stage-2..."
  if ! DISP_VIEW_CACHE=0 run_capped 6G 600 "$TMPD/disp-stage1" self-build -o "$TMPD/disp-stage2"; then
    return 1
  fi
  chmod +x "$TMPD/disp-stage2"
  local s1_sha s2_sha s3_sha
  s1_sha="$(file_sha256 "$TMPD/disp-stage1")"
  s2_sha="$(file_sha256 "$TMPD/disp-stage2")"
  echo "  Stage-1: $s1_sha"
  echo "  Stage-2: $s2_sha"
  if [[ "$s1_sha" == "$s2_sha" ]]; then
    echo "==> Fixpoint verified: Stage-1 == Stage-2 bit-for-bit ($s2_sha), installed at $OUT"
    install_output "$TMPD/disp-stage2" "$inputs" 1
    return 0
  fi

  echo "==> [fixpoint] Backend changed (Stage-1 != Stage-2); running Stage-2 self-build -> Stage-3..."
  if ! DISP_VIEW_CACHE=0 run_capped 6G 600 "$TMPD/disp-stage2" self-build -o "$TMPD/disp-stage3"; then
    return 1
  fi
  chmod +x "$TMPD/disp-stage3"
  s3_sha="$(file_sha256 "$TMPD/disp-stage3")"
  echo "  Stage-3: $s3_sha"
  if [[ "$s2_sha" != "$s3_sha" ]]; then
    echo "ERROR: Stage-2 != Stage-3: self-build is not deterministic" >&2
    exit 1
  fi
  echo "==> Fixpoint verified: Stage-2 == Stage-3 bit-for-bit ($s2_sha), installed at $OUT"
  install_output "$TMPD/disp-stage2" "$inputs" 1
  return 0
}

INPUTS="$(./scripts/compiler-key.sh)"
TMPD="$(mktemp -d "${TMPDIR:-/tmp}/disp-bootstrap-XXXXXX")"
trap 'rm -rf "$TMPD"' EXIT

if [[ "$MODE" == "stage0" ]]; then
  run_stage0 "$INPUTS"
  exit 0
fi

# 1. Explicit --seed <path>
if [[ -n "$EXPLICIT_SEED" ]]; then
  if ! compiler_works "$EXPLICIT_SEED"; then
    echo "ERROR: explicit seed is not a working executable: $EXPLICIT_SEED" >&2
    exit 2
  fi
  if run_seeded "$EXPLICIT_SEED" "$INPUTS"; then
    exit 0
  fi
  if [[ "$STRICT_SEED" -eq 1 ]]; then
    echo "ERROR: seeded self-build failed with --strict-seed" >&2
    exit 1
  fi
  echo "==> Seeded self-build failed; falling back to Stage 0 (disp-boot)..." >&2
  run_stage0 "$INPUTS"
  exit 0
fi

# 2. Exact compiler-key cache hit (local shared cache -> remote seed-latest)
if [[ "$REBUILD" -eq 0 ]]; then
  if exact_hit_in_dir "$SHARED_CACHE/keyed/$INPUTS" "$VERIFY_FIXPOINT" "$INPUTS"; then
    echo "==> Cache hit in $SHARED_CACHE/keyed/$INPUTS (0s build)"
    install_output "$SHARED_CACHE/keyed/$INPUTS/disp" "$INPUTS" "$VERIFY_FIXPOINT"
    exit 0
  fi

  if download_remote_seed "$TMPD/remote" 1 "$INPUTS"; then
    echo "==> Exact seed-latest hit for compiler key $INPUTS"
    install_output "$TMPD/remote/seed" "$INPUTS" 1
    exit 0
  fi
fi

if [[ "$EXACT_SEED_ONLY" -eq 1 ]]; then
  echo "==> No verified exact seed hit for compiler key $INPUTS" >&2
  exit 1
fi

# 3. Pick best local seed binary, or download seed-latest as a seed
SEED_BIN=""
for cand in "$OUT" "$SHARED_CACHE/seed-latest" "$ROOT_DIR/.disp-cache/native/disp"; do
  if compiler_works "$cand"; then
    SEED_BIN="$cand"
    break
  fi
done

if [[ -z "$SEED_BIN" ]]; then
  if download_remote_seed "$TMPD/remote-seed" 0; then
    SEED_BIN="$TMPD/remote-seed/seed"
  fi
fi

if [[ -n "$SEED_BIN" ]]; then
  if run_seeded "$SEED_BIN" "$INPUTS"; then
    exit 0
  fi
  if [[ "$STRICT_SEED" -eq 1 ]]; then
    echo "ERROR: seeded self-build failed with --strict-seed" >&2
    exit 1
  fi
  echo "==> Seeded self-build failed; falling back to Stage 0 (disp-boot)..." >&2
else
  echo "==> No seed compiler available; bootstrapping from Stage 0 (disp-boot)..." >&2
fi

run_stage0 "$INPUTS"
