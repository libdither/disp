#!/usr/bin/env bash
# Key both the native executable and its optional optimizer by their build inputs.
set -euo pipefail
cd "$(dirname "$0")/.."
export LC_ALL=C
{
  find lib core -type f -name '*.disp' ! -name '*.test.disp' -print0
  find boot/disp-boot/src -type f -name '*.rs' -print0
  printf '%s\0' boot/disp-boot/Cargo.{toml,lock} scripts/{native-view.disp,bootstrap.sh,compiler-key.sh}
} | sort -z | xargs -0 sha256sum | { uname -m; cat; } | sha256sum | cut -d' ' -f1
