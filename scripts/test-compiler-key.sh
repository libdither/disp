#!/usr/bin/env bash
# Exercise the launcher key without building a compiler.
set -euo pipefail
cd "$(dirname "$0")/.."
tmp="$(mktemp -d "${TMPDIR:-/tmp}/disp-key-XXXXXX")"
trap 'rm -rf "$tmp"' EXIT
tools=(bin/disp scripts/{bootstrap.sh,capped.sh,compiler-key.sh,compiler-inputs.awk})
cp --parents "${tools[@]}" "$tmp"
cd "$tmp"
mkdir -p boot/disp-boot/src core lib/{frontend,legacy_compiler/flywheel,x86,wire} archive
roots=(lib/frontend/cli.disp lib/legacy_compiler/flywheel/{meta_standalone,core_extract}.disp
       lib/legacy_compiler/fo_x86.disp lib/x86/elf64.disp scripts/native-view.disp)
boot=(boot/disp-boot/{Cargo.toml,Cargo.lock,src/main.rs})
touch "${roots[@]}" "${boot[@]}"
key="$(scripts/compiler-key.sh)"
[[ "$key" =~ ^[0-9a-f]{64}$ ]]
changed() {
  local before="$key"
  printf '\n%s\n' "${2:-}" >> "$1"
  key="$(scripts/compiler-key.sh)"
  [[ "$key" != "$before" ]] || { echo "missed change to $1" >&2; exit 1; }
}

touch lib/wire/word_laws.disp lib/eq.disp lib/frontend/unused.test.disp archive/example.disp
[[ "$(scripts/compiler-key.sh)" == "$key" ]]
for path in "${roots[@]}" "${boot[@]}" "${tools[@]}"; do changed "$path"; done

echo 'raw open use raw "../../core/dep.test.disp"' > lib/frontend/new.opt.disp
touch core/dep.test.disp
changed lib/frontend/cli.disp 'raw let M := use raw "new.opt.disp"'
changed core/dep.test.disp
changed lib/frontend/new.opt.disp 'raw open use raw "../eq.disp"'
changed lib/eq.disp
echo '// still unrelated' >> lib/frontend/unused.test.disp
[[ "$(scripts/compiler-key.sh)" == "$key" ]]

ln -s ../archive/example.disp lib/link.disp
changed scripts/native-view.disp 'raw open use raw "../lib/link.disp"'
changed archive/example.disp
rm lib/link.disp
touch lib/link.disp
key="$(scripts/compiler-key.sh)"
changed lib/legacy_compiler/flywheel/meta_standalone.disp 'raw open use /* alternate spelling */ raw "../../../archive/example.disp"'
changed archive/example.disp
