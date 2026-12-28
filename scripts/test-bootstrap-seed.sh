#!/usr/bin/env bash
# Fast unit tests for seeded bootstrap, shared cross-worktree caching,
# remote seed-latest SHA-256 verification, fixpoint shortcuts, and Stage-0 fallback.
set -euo pipefail
cd "$(dirname "$0")/.."

tmp="$(mktemp -d "${TMPDIR:-/tmp}/disp-seed-test-XXXXXX")"
trap 'rm -rf "$tmp"' EXIT

# Build a minimal isolated repo copy with mock compilers (zero Cargo / real build).
repo="$tmp/repo"
mkdir -p "$repo"/{bin,scripts,boot/disp-boot/src,core,lib/frontend,lib/legacy_compiler/flywheel,lib/x86}
cp bin/disp "$repo/bin/disp"
cp scripts/{bootstrap.sh,capped.sh,compiler-key.sh,compiler-inputs.awk} "$repo/scripts/"
chmod +x "$repo/bin/disp" "$repo/scripts/bootstrap.sh" "$repo/scripts/capped.sh" "$repo/scripts/compiler-key.sh"

# Minimal compiler input graph so compiler-key.sh computes a real deterministic key.
for f in lib/frontend/cli.disp lib/legacy_compiler/flywheel/meta_standalone.disp lib/legacy_compiler/flywheel/core_extract.disp \
         lib/legacy_compiler/fo_x86.disp lib/x86/elf64.disp scripts/native-view.disp \
         boot/disp-boot/Cargo.toml boot/disp-boot/Cargo.lock boot/disp-boot/src/main.rs; do
  echo "// $f" > "$repo/$f"
done

log="$tmp/invocations.log"
shared="$tmp/shared-cache"
remote="$tmp/remote-release"
mkdir -p "$shared" "$remote"

# Helper: emit a mock native Disp compiler executable tagged with `gen` and `behavior`.
# Behavior modes:
#   stable   -> self-build always emits a stable `v2` binary (simulates unchanged backend: S1 == S2)
#   backend  -> v1 emits v2; v2 emits v2 (simulates backend change: S1 != S2, S2 == S3)
#   nondet   -> every self-build emits a different timestamp/counter (must fail --verify-fixpoint)
#   broken   -> self-build exits 1 (triggers Stage-0 fallback)
mk_mock_compiler() {
  local out="$1" tag="$2" mode="${3:-stable}"
  cat > "$out" <<EOF
#!/usr/bin/env bash
set -euo pipefail
if [[ "\${1:-}" == "--help" ]]; then echo "mock-disp $tag"; exit 0; fi
if [[ "\${1:-}" == "self-build" ]]; then
  echo "self-build:$tag:$mode:vc=\${DISP_VIEW_CACHE:-unset}" >> "$log"
  shift
  out=""
  while [[ \$# -gt 0 ]]; do
    case "\$1" in
      -o|--out) out="\$2"; shift 2 ;;
      *) shift ;;
    esac
  done
  case "$mode" in
    broken) exit 1 ;;
    stable)
      cat > "\$out" <<'INNER'
#!/usr/bin/env bash
if [[ "\${1:-}" == "--help" ]]; then echo "mock-disp fixed"; exit 0; fi
if [[ "\${1:-}" == "self-build" ]]; then
  echo "self-build:fixed:stable:vc=\${DISP_VIEW_CACHE:-unset}" >> "$log"
  shift; out=""
  while [[ \$# -gt 0 ]]; do case "\$1" in -o|--out) out="\$2"; shift 2 ;; *) shift ;; esac; done
  cp -f "\$0" "\$out"; chmod +x "\$out"; exit 0
fi
echo "run:fixed:\$*"
INNER
      chmod +x "\$out"
      ;;
    backend)
      # Old seed emits stage1-backend; stage1-backend emits stage2-backend; stage2-backend emits identical stage2-backend.
      cat > "\$out" <<'INNER'
#!/usr/bin/env bash
if [[ "\${1:-}" == "--help" ]]; then echo "mock-disp s1"; exit 0; fi
if [[ "\${1:-}" == "self-build" ]]; then
  echo "self-build:s1:backend:vc=\${DISP_VIEW_CACHE:-unset}" >> "$log"
  shift; out=""
  while [[ \$# -gt 0 ]]; do case "\$1" in -o|--out) out="\$2"; shift 2 ;; *) shift ;; esac; done
  cat > "\$out" <<'INNER2'
#!/usr/bin/env bash
if [[ "\${1:-}" == "--help" ]]; then echo "mock-disp s2"; exit 0; fi
if [[ "\${1:-}" == "self-build" ]]; then
  echo "self-build:s2:backend:vc=\${DISP_VIEW_CACHE:-unset}" >> "$log"
  shift; out=""
  while [[ \$# -gt 0 ]]; do case "\$1" in -o|--out) out="\$2"; shift 2 ;; *) shift ;; esac; done
  cp -f "\$0" "\$out"; chmod +x "\$out"; exit 0
fi
echo "run:s2:\$*"
INNER2
  chmod +x "\$out"; exit 0
fi
echo "run:s1:\$*"
INNER
      chmod +x "\$out"
      ;;
    nondet)
      n="\$(wc -l < "$log")"
      cat > "\$out" <<INNER
#!/usr/bin/env bash
if [[ "\\\${1:-}" == "--help" ]]; then echo "mock-disp nondet \$n"; exit 0; fi
if [[ "\\\${1:-}" == "self-build" ]]; then
  echo "self-build:nondet:\$n" >> "$log"
  shift; out=""
  while [[ \\\$# -gt 0 ]]; do case "\\\$1" in -o|--out) out="\\\$2"; shift 2 ;; *) shift ;; esac; done
  cp -f "\\\$0" "\\\$out"
  echo "# salt=\$RANDOM-\$n" >> "\\\$out"
  chmod +x "\\\$out"; exit 0
fi
INNER
      chmod +x "\$out"
      ;;
  esac
  exit 0
fi
echo "run:$tag:\$*"
EOF
  chmod +x "$out"
}

# Mock Stage-0 disp-boot
mock_boot="$tmp/mock-disp-boot"
cat > "$mock_boot" <<EOF
#!/usr/bin/env bash
set -euo pipefail
echo "stage0:\$*" >> "$log"
shift # bootstrap
out=""
while [[ \$# -gt 0 ]]; do
  case "\$1" in -o|--out) out="\$2"; shift 2 ;; *) shift ;; esac
done
cat > "\$out" <<'INNER'
#!/usr/bin/env bash
if [[ "\${1:-}" == "--help" ]]; then echo "mock-disp stage0-out"; exit 0; fi
if [[ "\${1:-}" == "self-build" ]]; then
  echo "self-build:stage0-out" >> "$log"
  shift; out=""
  while [[ \$# -gt 0 ]]; do case "\$1" in -o|--out) out="\$2"; shift 2 ;; *) shift ;; esac; done
  cp -f "\$0" "\$out"; chmod +x "\$out"; exit 0
fi
echo "run:stage0-out:\$*"
INNER
chmod +x "\$out"
EOF
chmod +x "$mock_boot"

publish_remote_seed() {
  local bin="$1" key="$2" gz_sha bin_sha
  gzip -9 -n -c "$bin" > "$remote/disp-native-linux-x86_64.gz"
  gz_sha="$(sha256sum "$remote/disp-native-linux-x86_64.gz" | awk '{print $1}')"
  bin_sha="$(sha256sum "$bin" | awk '{print $1}')"
  printf '%s\n' "$gz_sha" > "$remote/disp-native-linux-x86_64.gz.sha256"
  printf '%s\n' "$bin_sha" > "$remote/disp-native-linux-x86_64.sha256"
  printf '%s\n' "$key" > "$remote/disp-native-linux-x86_64.sources"
  cat > "$remote/disp-native-linux-x86_64.manifest" <<EOF
version=1
sources=$key
gz_sha256=$gz_sha
bin_sha256=$bin_sha
EOF
}

key0="$("$repo/scripts/compiler-key.sh")"

# 1. Exact remote seed-latest hit -> 0 self-builds, 0 stage0 calls, populates shared cache + .fixpoint
: > "$log"
mk_mock_compiler "$tmp/seed-v0" "v0" "stable"
publish_remote_seed "$tmp/seed-v0" "$key0"
DISP_CACHE_DIR="$shared" DISP_SEED_URL="file://$remote" DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" --verify-fixpoint -o "$repo/bin/disp-native" >/dev/null
[[ ! -s "$log" ]] || { echo "FAIL 1: expected 0 builds on exact remote hit, got:"; cat "$log"; exit 1; }
[[ -r "$repo/bin/disp-native.fixpoint" ]] || { echo "FAIL 1: missing .fixpoint"; exit 1; }

# 2. Local shared cache hit from a second worktree (even offline!) -> 0 builds
repo2="$tmp/repo2"
cp -a "$repo" "$repo2"
rm -f "$repo2/bin/disp-native" "$repo2/bin/disp-native.sources" "$repo2/bin/disp-native.fixpoint"
: > "$log"
out2="$(DISP_CACHE_DIR="$shared" DISP_NO_SEED_DOWNLOAD=1 DISP_BOOT_BIN="$mock_boot" "$repo2/bin/disp" run hi)"
[[ "$out2" == "run:v0:run hi" ]] || { echo "FAIL 2: unexpected output: $out2"; exit 1; }
[[ ! -s "$log" ]] || { echo "FAIL 2: expected 0 builds on cross-worktree cache hit"; exit 1; }
[[ -x "$repo2/.disp-cache/native/disp" ]] || { echo "FAIL 2: missing .disp-cache/native/disp compatibility copy"; exit 1; }

# 3. Corrupted remote SHA-256 is rejected and falls back cleanly to Stage 0
echo "change-corrupt" >> "$repo/lib/frontend/cli.disp"
key_corrupt="$("$repo/scripts/compiler-key.sh")"
publish_remote_seed "$tmp/seed-v0" "$key_corrupt"
sed -i 's/^gz_sha256=.*/gz_sha256=0000000000000000000000000000000000000000000000000000000000000000/' "$remote/disp-native-linux-x86_64.manifest"
echo "0000000000000000000000000000000000000000000000000000000000000000" > "$remote/disp-native-linux-x86_64.gz.sha256"
rm -rf "$shared" "$repo/bin/disp-native"* "$repo/.disp-cache"
mkdir -p "$shared"
: > "$log"
DISP_CACHE_DIR="$shared" DISP_SEED_URL="file://$remote" DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" -o "$repo/bin/disp-native" >/dev/null 2>&1
grep -q '^stage0:' "$log" || { echo "FAIL 3: expected Stage-0 fallback after corrupted seed"; cat "$log"; exit 1; }

# 4. Seeded --verify-fixpoint 2-step shortcut (S1 == S2)
echo "change-stable" >> "$repo/lib/frontend/cli.disp"
mk_mock_compiler "$tmp/seed-stable" "seed-stable" "stable"
: > "$log"
DISP_CACHE_DIR="$shared" DISP_NO_SEED_DOWNLOAD=1 DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" --seed "$tmp/seed-stable" --verify-fixpoint -o "$repo/bin/disp-native" >/dev/null
[[ "$(wc -l < "$log")" -eq 2 ]] || { echo "FAIL 4: expected 2 self-builds when S1==S2, got:"; cat "$log"; exit 1; }

# 5. Seeded --verify-fixpoint 3-step backend change (S1 != S2, S2 == S3)
echo "change-backend" >> "$repo/lib/frontend/cli.disp"
mk_mock_compiler "$tmp/seed-backend" "seed-backend" "backend"
: > "$log"
DISP_CACHE_DIR="$shared" DISP_NO_SEED_DOWNLOAD=1 DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" --seed "$tmp/seed-backend" --verify-fixpoint -o "$repo/bin/disp-native" >/dev/null
[[ "$(wc -l < "$log")" -eq 3 ]] || { echo "FAIL 5: expected 3 self-builds when S1!=S2 and S2==S3, got:"; cat "$log"; exit 1; }

# 6. Non-deterministic self-build fails loudly (never silently falls back!)
echo "change-nondet" >> "$repo/lib/frontend/cli.disp"
mk_mock_compiler "$tmp/seed-nondet" "seed-nondet" "nondet"
: > "$log"
if DISP_CACHE_DIR="$shared" DISP_NO_SEED_DOWNLOAD=1 DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" --seed "$tmp/seed-nondet" --verify-fixpoint -o "$repo/bin/disp-native" >/dev/null 2>&1; then
  echo "FAIL 6: nondeterministic self-build should have failed" >&2
  exit 1
fi
! grep -q '^stage0:' "$log" || { echo "FAIL 6: nondeterminism must not silently fall back to stage0"; exit 1; }

# 7. Broken seed automatically falls back to Stage 0
echo "change-broken" >> "$repo/lib/frontend/cli.disp"
mk_mock_compiler "$tmp/seed-broken" "seed-broken" "broken"
: > "$log"
DISP_CACHE_DIR="$shared" DISP_NO_SEED_DOWNLOAD=1 DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" --seed "$tmp/seed-broken" -o "$repo/bin/disp-native" >/dev/null 2>&1
grep -q '^stage0:' "$log" || { echo "FAIL 7: broken seed should fall back to stage0"; cat "$log"; exit 1; }

# 8. --from-stage0 / DISP_BOOTSTRAP_FROM_STAGE0=1 always bypasses cache & seed
: > "$log"
DISP_CACHE_DIR="$shared" DISP_NO_SEED_DOWNLOAD=1 DISP_BOOT_BIN="$mock_boot" DISP_BOOTSTRAP_FROM_STAGE0=1 \
  "$repo/scripts/bootstrap.sh" -o "$repo/bin/disp-native" >/dev/null
grep -q '^stage0:' "$log" || { echo "FAIL 8: DISP_BOOTSTRAP_FROM_STAGE0=1 should run stage0"; cat "$log"; exit 1; }

# 9. Shared cache pruning keeps at most DISP_CACHE_MAX_KEYS + active/seed-latest
for i in 1 2 3 4 5 6; do
  echo "prune-$i" >> "$repo/lib/frontend/cli.disp"
  DISP_CACHE_DIR="$shared" DISP_CACHE_MAX_KEYS=3 DISP_NO_SEED_DOWNLOAD=1 DISP_BOOT_BIN="$mock_boot" \
    "$repo/scripts/bootstrap.sh" --seed "$tmp/seed-stable" -o "$repo/bin/disp-native" >/dev/null
done
n_cached="$(find "$shared/keyed" -mindepth 1 -maxdepth 1 -type d | wc -l)"
[[ "$n_cached" -le 4 ]] || { echo "FAIL 9: expected <=4 cached keys after pruning, got $n_cached"; exit 1; }

# 10. --verify-fixpoint always forces DISP_VIEW_CACHE=0; fast local builds leave it enabled
echo "change-vc-env" >> "$repo/lib/frontend/cli.disp"
: > "$log"
DISP_CACHE_DIR="$shared" DISP_NO_SEED_DOWNLOAD=1 DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" --seed "$tmp/seed-stable" --verify-fixpoint -o "$repo/bin/disp-native" >/dev/null
[[ "$(grep -c ':vc=0$' "$log")" -eq 2 ]] || { echo "FAIL 10a: expected DISP_VIEW_CACHE=0 on both fixpoint stages, got:"; cat "$log"; exit 1; }
echo "change-vc-local" >> "$repo/lib/frontend/cli.disp"
: > "$log"
DISP_CACHE_DIR="$shared" DISP_NO_SEED_DOWNLOAD=1 DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" --seed "$tmp/seed-stable" -o "$repo/bin/disp-native" >/dev/null
grep -q ':vc=1$' "$log" || { echo "FAIL 10b: expected fast local build to leave DISP_VIEW_CACHE enabled, got:"; cat "$log"; exit 1; }

# 11. --stage1-view-cache enables DISP_VIEW_CACHE=1 on Stage 1 only, keeping Stage 2/3 at vc=0
echo "change-stage1-vc" >> "$repo/lib/frontend/cli.disp"
: > "$log"
DISP_CACHE_DIR="$shared" DISP_NO_SEED_DOWNLOAD=1 DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" --seed "$tmp/seed-stable" --verify-fixpoint --stage1-view-cache -o "$repo/bin/disp-native" >/dev/null
[[ "$(sed -n '1p' "$log")" == *":vc=1" && "$(sed -n '2p' "$log")" == *":vc=0" ]] || {
  echo "FAIL 11: expected Stage-1 vc=1 and Stage-2 vc=0, got:"; cat "$log"; exit 1
}

# 12. --exact-seed-only succeeds on exact verified seed hit and fails closed on mismatch or corrupt hash
echo "change-exact-only" >> "$repo/lib/frontend/cli.disp"
key_exact="$("$repo/scripts/compiler-key.sh")"
publish_remote_seed "$tmp/seed-v0" "$key_exact"
rm -rf "$shared" "$repo/bin/disp-native"*
mkdir -p "$shared"
: > "$log"
DISP_CACHE_DIR="$shared" DISP_SEED_URL="file://$remote" DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" --exact-seed-only --verify-fixpoint -o "$repo/bin/disp-native" >/dev/null
[[ ! -s "$log" && -x "$repo/bin/disp-native" && -r "$repo/bin/disp-native.fixpoint" ]] || {
  echo "FAIL 12a: --exact-seed-only should install verified seed with 0 builds"; exit 1
}
# Corrupt decompressed binary sha256 in manifest -> must fail closed (exit nonzero, 0 builds)
rm -rf "$shared" "$repo/bin/disp-native"*
mkdir -p "$shared"
sed -i 's/^bin_sha256=.*/bin_sha256=0000000000000000000000000000000000000000000000000000000000000000/' "$remote/disp-native-linux-x86_64.manifest"
echo "0000000000000000000000000000000000000000000000000000000000000000" > "$remote/disp-native-linux-x86_64.sha256"
if DISP_CACHE_DIR="$shared" DISP_SEED_URL="file://$remote" DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" --exact-seed-only --verify-fixpoint -o "$repo/bin/disp-native" >/dev/null 2>&1; then
  echo "FAIL 12b: --exact-seed-only must reject corrupted binary sha256" >&2
  exit 1
fi
[[ ! -s "$log" && ! -e "$repo/bin/disp-native" ]] || {
  echo "FAIL 12b: --exact-seed-only must not build or install on checksum failure"; exit 1
}
# Mismatched compiler key -> must fail closed (exit nonzero, 0 builds)
publish_remote_seed "$tmp/seed-v0" "1111111111111111111111111111111111111111111111111111111111111111"
if DISP_CACHE_DIR="$shared" DISP_SEED_URL="file://$remote" DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" --exact-seed-only --verify-fixpoint -o "$repo/bin/disp-native" >/dev/null 2>&1; then
  echo "FAIL 12c: --exact-seed-only must fail on key mismatch" >&2
  exit 1
fi
[[ ! -s "$log" ]] || { echo "FAIL 12c: --exact-seed-only must not build on key mismatch"; exit 1; }

# 13. --rebuild bypasses exact cache and seed-latest hits and runs full fixpoint verification
publish_remote_seed "$tmp/seed-v0" "$key_exact"
: > "$log"
DISP_CACHE_DIR="$shared" DISP_SEED_URL="file://$remote" DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" --from-seed --verify-fixpoint --rebuild -o "$repo/bin/disp-native" >/dev/null
[[ "$(wc -l < "$log")" -eq 2 ]] || {
  echo "FAIL 13: --rebuild must run 2-stage fixpoint even when seed-latest matches key, got:"; cat "$log"; exit 1
}

# 14. Atomic manifest closes TOCTOU window and rejects unbundled legacy seed for --exact-seed-only
mk_mock_compiler "$tmp/seed-v2" "v2-different" "stable"
publish_remote_seed "$tmp/seed-v0" "$key_exact"
# Simulate concurrent publish-seed overwriting .gz + legacy .sha256 with V2 before manifest updates
gzip -9 -n -c "$tmp/seed-v2" > "$remote/disp-native-linux-x86_64.gz"
sha256sum "$remote/disp-native-linux-x86_64.gz" | awk '{print $1}' > "$remote/disp-native-linux-x86_64.gz.sha256"
sha256sum "$tmp/seed-v2" | awk '{print $1}' > "$remote/disp-native-linux-x86_64.sha256"
rm -rf "$shared" "$repo/bin/disp-native"*
mkdir -p "$shared"
: > "$log"
if DISP_CACHE_DIR="$shared" DISP_SEED_URL="file://$remote" DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" --exact-seed-only --verify-fixpoint -o "$repo/bin/disp-native" >/dev/null 2>&1; then
  echo "FAIL 14a: --exact-seed-only must reject V2 binary under V1 manifest (TOCTOU)" >&2
  exit 1
fi
[[ ! -s "$log" && ! -e "$repo/bin/disp-native" ]] || {
  echo "FAIL 14a: must not build or install mismatched TOCTOU binary"; exit 1
}
# Legacy release without .manifest: --exact-seed-only fails closed, while normal --from-seed still builds using it as seed
publish_remote_seed "$tmp/seed-v0" "$key_exact"
rm -f "$remote/disp-native-linux-x86_64.manifest"
if DISP_CACHE_DIR="$shared" DISP_SEED_URL="file://$remote" DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" --exact-seed-only --verify-fixpoint -o "$repo/bin/disp-native" >/dev/null 2>&1; then
  echo "FAIL 14b: --exact-seed-only must reject legacy release without .manifest" >&2
  exit 1
fi
: > "$log"
DISP_CACHE_DIR="$shared" DISP_SEED_URL="file://$remote" DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" --from-seed --verify-fixpoint -o "$repo/bin/disp-native" >/dev/null
[[ "$(wc -l < "$log")" -eq 2 ]] || {
  echo "FAIL 14c: normal --from-seed should still use legacy seed binary as build input, got:"; cat "$log"; exit 1
}

# 15. Normal bootstrap.sh (no --exact-seed-only) must never execute a bin_sha256-mismatched seed
echo "change-bin-corrupt" >> "$repo/lib/frontend/cli.disp"
key_bincorrupt="$("$repo/scripts/compiler-key.sh")"
publish_remote_seed "$tmp/seed-v0" "$key_bincorrupt"
sed -i 's/^bin_sha256=.*/bin_sha256=0000000000000000000000000000000000000000000000000000000000000000/' "$remote/disp-native-linux-x86_64.manifest"
echo "0000000000000000000000000000000000000000000000000000000000000000" > "$remote/disp-native-linux-x86_64.sha256"
rm -rf "$shared" "$repo/bin/disp-native"* "$repo/.disp-cache"
mkdir -p "$shared"
: > "$log"
DISP_CACHE_DIR="$shared" DISP_SEED_URL="file://$remote" DISP_BOOT_BIN="$mock_boot" \
  "$repo/scripts/bootstrap.sh" -o "$repo/bin/disp-native" >/dev/null 2>&1
grep -q '^stage0:' "$log" || { echo "FAIL 15: expected Stage-0 fallback after bin_sha256 mismatch, got:"; cat "$log"; exit 1; }
! grep -q '^self-build:v0:' "$log" || { echo "FAIL 15: rejected bin_sha256 seed must never be executed, got:"; cat "$log"; exit 1; }

echo "test-bootstrap-seed: 15/15 passed"
