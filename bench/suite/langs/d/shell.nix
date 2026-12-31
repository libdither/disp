{ pkgs, isX86 }:
[ pkgs.ldc pkgs.lld ] ++ pkgs.lib.optionals isX86 [ pkgs.dmd ]
