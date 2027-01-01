# Rattle for x86-64 Linux

Use the prebuilt bundle to skip the compiler bootstrap and stdlib proofs.
Upstream requires AVX2. The packaging CLI needs Python 3.11+ and the matching
`zstd` or `xz` command. Both suite shells provide it as `rattle-toolchain-pkg`.
Only the x86-64 shell exposes the compiler.

## Install and check

From the Disp root, point `bundle` at a trusted local copy or HTTPS URL.
Use the SHA256 published separately for that archive. The manifest alone
checks consistency, not provenance.

```sh
lang=bench/suite/langs/rattle
bundle="$PWD/rattle-x86_64-linux.tar.zst"
sha=177326f18548578e7119ed20bbf780f9d34fdcb41bae17d0b8a901b811755aab
python "$lang/package_toolchain.py" install "$bundle" --sha256 "$sha"
python "$lang/package_toolchain.py" verify
nix develop --no-write-lock-file path:./bench/suite#rattle -c rattle --version
```

The default directory is `$RATTLE_TOOLCHAIN_DIR` or
`${XDG_CACHE_HOME:-$HOME/.cache}/disp-rattle-toolchain`. For a custom location,
export `RATTLE_TOOLCHAIN_DIR` before installing, or use `install --dest DIR`
and `verify --dir DIR`. Installation verifies a sibling staging directory before
the atomic rename. It can replace an empty directory or a previous installation
with a manifest. Keep a manually bootstrapped tree separate.

## Install into the Nix store

Use the same variables with an absolute local bundle path. For a URL, replace
`--arg src` with `--argstr src`. Remote sources require a hash.

```sh
out=$(nix build --no-link --no-write-lock-file --print-out-paths \
  -f "$lang/toolchain.nix" \
  --arg pkgs '(builtins.getFlake "github:NixOS/nixpkgs/nixos-unstable").legacyPackages.x86_64-linux' \
  --arg src "$bundle" --argstr sha256 "$sha")
export RATTLE_TOOLCHAIN_DIR="$out/share/rattle-toolchain"
python "$lang/package_toolchain.py" verify
```

The derivation also provides `$out/bin/rattle` and a setup hook that exports
`RATTLE_TOOLCHAIN_DIR` when used in a development shell. Benchmark builds write
proof caches beside their local outputs and work with a read-only installation.

## Pack an existing toolchain

```sh
src="${RATTLE_TOOLCHAIN_DIR:-${XDG_CACHE_HOME:-$HOME/.cache}/disp-rattle-toolchain}"
python "$lang/package_toolchain.py" pack --src "$src" --out "$bundle"
```

Use a local output path outside the source. Pack sorts paths, normalizes tar
metadata and prints the size and SHA256. Use the same compressor version for
byte-for-byte repeats. The reference bundle uses zstd 1.5.7 at level 19 with
four workers. Request `.tar.xz` explicitly or let the CLI switch to it if zstd
is missing. Keep large bundles outside Git.

The manifest counts payload files only. Both `theorem` and `verdict` worked
without the per-crate `*.contracts.cache` and `*.theorem.cache` directories.
The bundle retains checked logic, contract sidecars and all seven theorems.

## Rebuild from upstream

Only needed to replace the compiler or regenerate the inputs. Follow the
[upstream build requirements](https://raw.githubusercontent.com/anthropics/rattle/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/README.md#building-from-source).
Allow 32 GiB RAM and several hours. Use Bash 4.4+, GNU tools, rustup, GCC,
network access and Bazelisk installed as `bazel`.

```bash
git clone https://github.com/anthropics/rattle.git
cd rattle
git checkout --detach 3237c1496bb7566637d2bacf51c67d8c984d4e56
cd rattle
(cd ../antt && rustup target add x86_64-unknown-linux-musl)
./bootstrap.sh
diff --recursive --brief build/stage4 build/stage5
echo 'f33002fbf311d44a0c1d4df229dbcbed5bdb06e401a992fb12f615fdc35747e0  build/rattle' | sha256sum -c -
```

[The bootstrap script](https://raw.githubusercontent.com/anthropics/rattle/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/bootstrap.sh)
compares the last two optimized stages before installing the compiler. The
hash above identifies the compiler in the reference bundle. A different build
environment can change the hash even if the stages agree.

Still in the upstream `rattle/` directory, build the libraries and stage plain
files. Copy the [logic libraries](https://raw.githubusercontent.com/anthropics/rattle/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/bazel/BUILD.bazel)
in hash-file order, including the generated Linux call table.

```bash
set -eu
bazel build //library/{core,os,access,global,heap,alloc,std} \
  //bazel:checked_logic //bazel:checked_linux_logic
stage=$(mktemp -d)
mkdir -p "$stage"/{bin,stdlib-fast,stdlib-proved}
install build/rattle "$stage/bin/rattle"
for c in core os access global heap alloc std; do
  base=bazel-bin/library/$c/$c
  cp -L "$base".{rti,rtc,rtb,rtg,rts,rto} "$stage/stdlib-fast/"
  cp -L "$base".{contracts,contracts.below,contracts.layouts,contracts.records,theorem} "$stage/stdlib-proved/"
done
cp -RL bazel-bin/bazel/{logic.hashes,linux_logic.hashes,checked_logic,checked_linux_logic} "$stage/stdlib-proved/"
python - "$stage" <<'PY'
import json, re, shutil, sys
from pathlib import Path
stage = Path(sys.argv[1])
proved = stage / "stdlib-proved"
def libraries(index):
    return [line.split()[0] for line in (proved / index).read_text().splitlines() if line.strip()]
meta = {"logic_libs": libraries("logic.hashes"), "linux_libs": libraries("linux_logic.hashes"),
        "stdlib_order": "core os access global heap alloc std".split()}
(proved / "manifest.json").write_text(json.dumps(meta, indent=2) + "\n")
sources = {name: label for label, name in re.findall(r'"//([^"]+)": "([^"]+)"', Path("bazel/BUILD.bazel").read_text())}
sources.update(std="antt/lib", native="antt/lib/native", text="antt/lib/native-text",
               reals="antt/lib/reals", collections="antt/port/collections",
               seplogic="antt/port/seplogic", RattleCallTable="build/call-table")
for name in meta["linux_libs"]:
    shutil.copytree(Path(sources[name]) / "src", stage / "logic-src" / name / "src")
PY
echo "$stage"
```

Use the printed directory as `--src` from the Disp checkout.
