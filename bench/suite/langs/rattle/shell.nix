{ pkgs, isX86 }:
let
  package = pkgs.writeShellScriptBin "rattle-toolchain-pkg" ''
    export PATH=${pkgs.lib.makeBinPath [ pkgs.zstd pkgs.xz ]}:$PATH
    exec ${pkgs.python3}/bin/python ${./package_toolchain.py} "$@"
  '';
  rattle = pkgs.writeShellScriptBin "rattle" ''
    toolchain="''${RATTLE_TOOLCHAIN_DIR:-''${XDG_CACHE_HOME:-$HOME/.cache}/disp-rattle-toolchain}"
    if [[ $1 == --version ]]; then
      exec sha256sum < "$toolchain/bin/rattle"
    fi
    exec "$toolchain/bin/rattle" "$@"
  '';
in
[ pkgs.python3 pkgs.gcc pkgs.binutils package ] ++ pkgs.lib.optional isX86 rattle
