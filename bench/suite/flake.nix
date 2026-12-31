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

          # Auto-discover per-language package lists from langs/<lang>/shell.nix
          # so parallel onboarding/compiler workers never edit this file.
          langEntries = builtins.readDir ./langs;
          langNames = builtins.filter
            (n: langEntries.${n} == "directory" && builtins.pathExists (./langs + "/${n}/shell.nix"))
            (builtins.attrNames langEntries);
          langPkgMap = nixpkgs.lib.genAttrs langNames (
            n: import (./langs + "/${n}/shell.nix") { inherit pkgs isX86; }
          );

          mkBenchShell = name: packages:
            pkgs.mkShell {
              inherit name packages;
            };

          perLangShells = nixpkgs.lib.mapAttrs (
            n: ps: mkBenchShell "disp-bench-${n}" (pkgs.lib.unique (harnessPkgs ++ ps))
          ) langPkgMap;

          pkgsFor = names:
            pkgs.lib.unique (
              harnessPkgs
              ++ pkgs.lib.concatLists (map (n: langPkgMap.${n} or []) names)
            );

          wave1Names = [ "c" "rust" "zig" "d" "node" "go" "ocaml" "lean4" ];
          wave2Names = [ "cpp" "python" "java" "csharp" "ruby" "haskell" "julia" "lua" ];
        in
        perLangShells
        // {
          harness = mkBenchShell "disp-bench-harness" harnessPkgs;
          wave2 = mkBenchShell "disp-bench-wave2" (pkgsFor wave2Names);
          all = mkBenchShell "disp-bench-all" (pkgsFor langNames);
          default = mkBenchShell "disp-bench-default" (pkgsFor wave1Names);
        }
      );
    };
}
