{ pkgs, isX86 ? true }:
with pkgs; [
  dafny
  z3
  dotnet-sdk_8
  python3
]
