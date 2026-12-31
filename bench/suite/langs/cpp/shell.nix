{ pkgs, isX86 }:
with pkgs; [ gcc gcc.cc.lib clang zig binutils gmp pcre2 ]
