{ pkgs, isX86 }:
let
  rattle = pkgs.writeShellScriptBin "rattle" ''
    toolchain="''${RATTLE_TOOLCHAIN_DIR:-''${XDG_CACHE_HOME:-$HOME/.cache}/disp-rattle-toolchain}"
    if [[ $1 == --version ]]; then
      exec sha256sum < "$toolchain/bin/rattle"
    fi
    exec "$toolchain/bin/rattle" "$@"
  '';
in
[ pkgs.python3 pkgs.gcc pkgs.binutils ] ++ pkgs.lib.optional isX86 rattle
