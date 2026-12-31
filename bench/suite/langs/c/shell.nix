{ pkgs, isX86 }:
with pkgs; [ gcc gcc.cc.lib clang tinycc zig binutils gmp pcre2 ]
