{ pkgs ? import <nixpkgs> {} }:

pkgs.mkShell {
  packages = [
    pkgs.cargo
    pkgs.rustc
    pkgs.python3
    pkgs.util-linux
    pkgs.wasmtime
    pkgs.lean4
    pkgs.rocq-core
  ];
}
