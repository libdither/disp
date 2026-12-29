{
  description = "Cross-language benchmark suite toolchains for Disp";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  };

  outputs = { self, nixpkgs }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" ];
      forAllSystems = f:
        nixpkgs.lib.genAttrs systems (system: f system nixpkgs.legacyPackages.${system});
    in
    {
      devShells = forAllSystems (system: pkgs:
        let
          isX86 = system == "x86_64-linux";

          harnessPkgs = with pkgs; [
            python3
            gcc
            binutils
            util-linux
            strace
          ];

          cPkgs = with pkgs; [
            gcc
            clang
            tinycc
            binutils
            gmp
            pcre2
          ];

          rustPkgs = with pkgs; [
            rustc
            cargo
          ];

          zigPkgs = with pkgs; [
            zig
          ];

          dPkgs = [ pkgs.ldc pkgs.lld ] ++ pkgs.lib.optionals isX86 [ pkgs.dmd ];

          nodePkgs = with pkgs; [
            nodejs
          ];

          goPkgs = with pkgs; [
            go
          ];

          ocamlPkgs = with pkgs; [
            ocaml
          ];

          lean4Pkgs = with pkgs; [
            lean4
          ];

          mkBenchShell = name: packages:
            pkgs.mkShell {
              inherit name packages;
            };
        in
        {
          harness = mkBenchShell "disp-bench-harness" harnessPkgs;
          c = mkBenchShell "disp-bench-c" cPkgs;
          rust = mkBenchShell "disp-bench-rust" rustPkgs;
          zig = mkBenchShell "disp-bench-zig" zigPkgs;
          d = mkBenchShell "disp-bench-d" dPkgs;
          node = mkBenchShell "disp-bench-node" nodePkgs;
          go = mkBenchShell "disp-bench-go" goPkgs;
          ocaml = mkBenchShell "disp-bench-ocaml" ocamlPkgs;
          lean4 = mkBenchShell "disp-bench-lean4" lean4Pkgs;
          default = mkBenchShell "disp-bench-default" (
            pkgs.lib.unique (
              harnessPkgs
              ++ cPkgs
              ++ rustPkgs
              ++ zigPkgs
              ++ dPkgs
              ++ nodePkgs
              ++ goPkgs
              ++ ocamlPkgs
              ++ lean4Pkgs
            )
          );
        }
      );
    };
}
