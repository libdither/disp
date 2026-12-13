#!/usr/bin/env bash
# Both strict runs check native tree hashes, generated proof sources and runtime tests.
set -euo pipefail
cd "$(dirname "$0")/.."
./core/verify.sh --strict
./core/verify_ext.sh --strict
