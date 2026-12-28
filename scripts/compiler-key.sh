#!/usr/bin/env bash
# Key both the native executable and its optional optimizer by their build inputs.
set -euo pipefail
cd "$(dirname "$0")/.."
export LC_ALL=C

# Stage 0's bootstrap_elf64_disp and the CLI's self-build / optimizer entries.
roots=(lib/frontend/cli.disp lib/legacy_compiler/flywheel/{meta_standalone,core_extract}.disp
       lib/legacy_compiler/fo_x86.disp lib/x86/elf64.disp scripts/native-view.disp)
hash_files() { sort -zu | xargs -0r sha256sum; }
all_sources() {
  # Nonstandard imports may name tests or files outside the usual source directories.
  local prune=(\( -path ./.git -o -path ./.disp-cache -o -path ./boot/disp-boot/target
                 -o -path ./target -o -name node_modules -o -name __pycache__ \) -prune -o)
  find -L . "${prune[@]}" -type f \
    \( -name '*.disp' -o -path './lib/*' -o -path './core/*' -o -path './scripts/*' \) -print0 | hash_files
  find . "${prune[@]}" -type l -printf '%p -> %l\0' | sort -z
}
{
  {
    find -L boot -path boot/disp-boot/target -prune -o -type f \
      \( -name '*.rs' -o -name Cargo.toml -o -name Cargo.lock \) -print0
    printf '%s\0' bin/disp scripts/{bootstrap.sh,capped.sh,compiler-key.sh,compiler-inputs.awk}
  } | hash_files

  # A regular-file inventory also catches a symlink anywhere in an import path.
  if ! command -v awk >/dev/null ||
     ! find lib core scripts -type f -name '*.disp' ! -path $'*\n*' -print |
       awk -f scripts/compiler-inputs.awk "${roots[@]}" | hash_files; then
    all_sources
  fi
} | sha256sum | cut -d' ' -f1
