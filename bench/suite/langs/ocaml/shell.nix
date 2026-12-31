{ pkgs, isX86 }:
let
  oxcamlopt = pkgs.writeShellScriptBin "oxcamlopt" ''
    exec ${pkgs.oxcaml}/bin/ocamlopt "$@"
  '';
in
[ pkgs.ocaml ] ++ pkgs.lib.optionals isX86 [ oxcamlopt ]
