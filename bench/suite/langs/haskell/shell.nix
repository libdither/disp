{ pkgs, isX86 }:
[ pkgs.ghc pkgs.ghc.llvmPackages.llvm pkgs.ghc.llvmPackages.clang-unwrapped ]
