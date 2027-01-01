{ pkgs, isX86 ? true }:
let
  triple = if isX86 then "x86_64-unknown-linux-gnu" else "aarch64-unknown-linux-gnu";

  verusSrc = pkgs.fetchurl (
    if isX86 then {
      url = "https://github.com/verus-lang/verus/releases/download/release%2F0.2026.12.27.fb52791/verus-0.2026.12.27.fb52791-x86-linux.zip";
      sha256 = "5ba9497f2f90cf652b3aced4b5cb259cac6345b69f47c4c704c6a8702e78ac75";
    } else {
      url = "https://github.com/verus-lang/verus/releases/download/release%2F0.2026.12.27.fb52791/verus-0.2026.12.27.fb52791-arm64-linux.zip";
      sha256 = "ddbe77ddad5d4b790c0cad567b45a1445baab3bc12335178791467f7e223f7a2";
    }
  );

  rustcSrc = pkgs.fetchurl (
    if isX86 then {
      url = "https://static.rust-lang.org/dist/rustc-1.100.1-x86_64-unknown-linux-gnu.tar.xz";
      sha256 = "e8e8f0a79da23a7526aea34f2da59e96ea8f51e4ef5e5a3831f71f41e63a495e";
    } else {
      url = "https://static.rust-lang.org/dist/rustc-1.100.1-aarch64-unknown-linux-gnu.tar.xz";
      sha256 = "1c195c642704e29d908f784e4df6b3fd90bc792f8ac8a1b222b1dfa36c8f9e40";
    }
  );

  rustStdSrc = pkgs.fetchurl (
    if isX86 then {
      url = "https://static.rust-lang.org/dist/rust-std-1.100.1-x86_64-unknown-linux-gnu.tar.xz";
      sha256 = "27c6ff8ce7d6a968dc98c74e0c214a92a1e7b61d7c2b027189040bc649a4bdc1";
    } else {
      url = "https://static.rust-lang.org/dist/rust-std-1.100.1-aarch64-unknown-linux-gnu.tar.xz";
      sha256 = "0d3133492cb063e54073458f05dc59d7ec05a944f6942f47854b6aef74b6ec26";
    }
  );

  verusPkg = pkgs.stdenv.mkDerivation {
    pname = "verus";
    version = "0.2026.12.27";

    dontUnpack = true;
    dontConfigure = true;
    dontBuild = true;
    dontStrip = true;

    nativeBuildInputs = [
      pkgs.autoPatchelfHook
      pkgs.makeWrapper
      pkgs.unzip
      pkgs.xz
      pkgs.gnutar
    ];

    buildInputs = [
      pkgs.stdenv.cc.cc.lib
      pkgs.zlib
    ];

    installPhase = ''
      runHook preInstall

      mkdir -p "$out/bin" "$out/libexec/verus" "$out/libexec/rustup-shim" "$out/sysroot" work/verus work/rustc work/rust-std

      unzip -q "${verusSrc}" -d work/verus
      verus_dir="$(find work/verus -mindepth 1 -maxdepth 1 -type d | head -n 1)"
      if [ -n "$verus_dir" ]; then
        cp -a "$verus_dir"/. "$out/libexec/verus/"
      else
        cp -a work/verus/. "$out/libexec/verus/"
      fi

      tar -xJf "${rustcSrc}" -C work/rustc
      rustc_dir="$(find work/rustc -mindepth 1 -maxdepth 1 -type d | head -n 1)"
      cp -a "$rustc_dir/rustc"/. "$out/sysroot/"

      tar -xJf "${rustStdSrc}" -C work/rust-std
      std_dir="$(find work/rust-std -mindepth 1 -maxdepth 1 -type d | head -n 1)"
      cp -a "$std_dir/rust-std-${triple}"/. "$out/sysroot/"

      addAutoPatchelfSearchPath "$out/sysroot/lib"
      addAutoPatchelfSearchPath "$out/sysroot/lib/rustlib/${triple}/lib"
      addAutoPatchelfSearchPath "$out/libexec/verus"

      cat > "$out/libexec/rustup-shim/rustup" <<EOF
#!${pkgs.bash}/bin/bash
set -euo pipefail
case "\''${1:-}" in
  toolchain)
    echo "1.100.1-${triple} (default)"
    exit 0
    ;;
  which)
    if [ "\''${2:-}" = "rustc" ]; then
      echo "$out/sysroot/bin/rustc"
      exit 0
    fi
    exit 1
    ;;
  run)
    shift 2
    if [ "\''${1:-}" = "--" ]; then
      shift
    fi
    exec "\$@"
    ;;
  *)
    echo "offline rustup shim: unsupported subcommand: \$*" >&2
    exit 1
    ;;
esac
EOF
      chmod +x "$out/libexec/rustup-shim/rustup"

      makeWrapper "$out/libexec/verus/verus" "$out/bin/verus" \
        --prefix PATH : "$out/libexec/rustup-shim:$out/sysroot/bin:${pkgs.gcc}/bin:${pkgs.binutils}/bin" \
        --set VERUS_Z3_PATH "$out/libexec/verus/z3" \
        --set RUSTC "$out/sysroot/bin/rustc" \
        --unset RUSTUP_TOOLCHAIN \
        --unset RUSTUP_HOME

      runHook postInstall
    '';

    meta = {
      description = "Verus formal verification toolchain for Rust (0.2026.12.27)";
      platforms = [ "x86_64-linux" "aarch64-linux" ];
    };
  };
in
[
  verusPkg
  pkgs.gcc
  pkgs.zlib
  pkgs.stdenv.cc.cc.lib
  pkgs.unzip
  pkgs.python3
]
