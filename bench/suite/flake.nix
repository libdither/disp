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

          cppPkgs = cPkgs;

          pythonPkgs = with pkgs; [
            python3
            pypy3
          ];

          javaPkgs = with pkgs; [
            jdk
          ];

          csharpPkgs = with pkgs; [
            dotnet-sdk
          ];

          rubyPkgs = with pkgs; [
            ruby
          ];

          haskellPkgs = with pkgs; [
            ghc
          ];

          juliaPkgs = with pkgs; [
            julia-bin
          ];

          luaPkgs = with pkgs; [
            lua
            luajit
          ];

          mkBenchShell = name: packages:
            pkgs.mkShell {
              inherit name packages;
            };
        in
        {
          harness = mkBenchShell "disp-bench-harness" harnessPkgs;
          c = mkBenchShell "disp-bench-c" cPkgs;
          cpp = mkBenchShell "disp-bench-cpp" cppPkgs;
          rust = mkBenchShell "disp-bench-rust" rustPkgs;
          zig = mkBenchShell "disp-bench-zig" zigPkgs;
          d = mkBenchShell "disp-bench-d" dPkgs;
          node = mkBenchShell "disp-bench-node" nodePkgs;
          go = mkBenchShell "disp-bench-go" goPkgs;
          ocaml = mkBenchShell "disp-bench-ocaml" ocamlPkgs;
          lean4 = mkBenchShell "disp-bench-lean4" lean4Pkgs;
          python = mkBenchShell "disp-bench-python" pythonPkgs;
          java = mkBenchShell "disp-bench-java" javaPkgs;
          csharp = mkBenchShell "disp-bench-csharp" csharpPkgs;
          ruby = mkBenchShell "disp-bench-ruby" rubyPkgs;
          haskell = mkBenchShell "disp-bench-haskell" haskellPkgs;
          julia = mkBenchShell "disp-bench-julia" juliaPkgs;
          lua = mkBenchShell "disp-bench-lua" luaPkgs;
          wave2 = mkBenchShell "disp-bench-wave2" (
            pkgs.lib.unique (
              harnessPkgs
              ++ cppPkgs
              ++ pythonPkgs
              ++ javaPkgs
              ++ csharpPkgs
              ++ rubyPkgs
              ++ haskellPkgs
              ++ juliaPkgs
              ++ luaPkgs
            )
          );
          all = mkBenchShell "disp-bench-all" (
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
              ++ pythonPkgs
              ++ javaPkgs
              ++ csharpPkgs
              ++ rubyPkgs
              ++ haskellPkgs
              ++ juliaPkgs
              ++ luaPkgs
            )
          );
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
