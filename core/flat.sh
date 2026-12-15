#!/usr/bin/env bash
# Run a command on the flat specialization without changing the pinned checkout.
set -euo pipefail
cd "$(dirname "$0")/.."
compiler="$(realpath "${DISP_NATIVE:-bin/disp}")"
tmp="$(mktemp -d "${TMPDIR:-/tmp}/disp-flat-XXXXXX")"
trap 'rm -rf "$tmp"' EXIT
mkdir -p "$tmp/scripts"
cp -R core lib "$tmp/"
cp scripts/capped.sh "$tmp/scripts/"
cd "$tmp"
export DISP_ROOT="$tmp"
sed -i 's/store_buckets.disp/store_flat.disp/;s/:= SixBucketStore/:= FlatStore/' core/{kernel,sym_machine}.disp
./scripts/capped.sh python core/export.py --compiler "$compiler"
# A stale choice of default must not silently audit the same specialization twice.
grep -Fq 'def t_empty_env : Tree := (Tree.fork t_false t_true)' core/lean/KernelTree.lean
if (( $# == 0 )); then set -- ./core/verify.sh --strict --lean --rocq; fi
./scripts/capped.sh "$@"
