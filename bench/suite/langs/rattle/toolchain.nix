{ pkgs, src, sha256 ? null }:
let
  remote = builtins.isString src && builtins.match "https?://.*" src != null;
  bundle =
    if remote then
      assert sha256 != null;
      pkgs.fetchurl { url = src; inherit sha256; }
    else src;
in
assert pkgs.stdenv.hostPlatform.system == "x86_64-linux";
pkgs.runCommand "rattle-toolchain" {
  nativeBuildInputs = [ pkgs.python3 pkgs.zstd pkgs.xz ];
  inherit bundle;
  # Preserve the exact bytes of the compiler and proof artifacts.
  dontFixup = true;
} ''
  root="$out/share/rattle-toolchain"
  python ${./package_toolchain.py} install "$bundle" --dest "$root" \
    ${pkgs.lib.optionalString (!remote && sha256 != null) "--sha256 ${pkgs.lib.escapeShellArg sha256}"}
  mkdir -p "$out/bin" "$out/nix-support"
  ln -s "$root/bin/rattle" "$out/bin/rattle"
  echo "export RATTLE_TOOLCHAIN_DIR=$root" > "$out/nix-support/setup-hook"
''
