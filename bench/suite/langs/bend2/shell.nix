{ pkgs, isX86 ? pkgs.stdenv.hostPlatform.isx86_64 }:
let
  bend = pkgs.stdenv.mkDerivation rec {
    pname = "bend";
    version = "2.0.41";
    src = pkgs.fetchurl {
      url = "https://github.com/bendlang/bend/releases/download/v${version}/bend-${version}-linux-${if isX86 then "x64" else "arm64"}.tar.gz";
      sha256 = if isX86 then "dd76436bd4f9fca944ca3a9afe5c4bfeb1d0049ec82186f174da470ffb73e25b"
               else "1e4b6a30b60b5f0186d69230a3d1ffacf7fb01d00e40573880a0c44e6074ee00";
    };
    nativeBuildInputs = [ pkgs.autoPatchelfHook ];
    dontStrip = true;
    dontConfigure = true;
    dontBuild = true;
    installPhase = ''
      runHook preInstall
      mkdir -p "$out"
      cp -a bin bend2 guide "$out/"
      runHook postInstall
    '';
  };
  kernel = pkgs.runCommand "bendtt-${bend.version}" {
    nativeBuildInputs = [ pkgs.lean4 ];
  } ''
    mkdir -p "$out/bin"
    cp ${bend}/bend2/bendtt.lean .
    lean -c bendtt.c bendtt.lean
    leanc -O2 -o "$out/bin/bendtt" bendtt.c
  '';
  # Make the standalone CLI use the same checked kernel as the harness.
  verdict = pkgs.writeTextDir "nix-support/setup-hook" ''
    export BENDTT=${kernel}/bin/bendtt
  '';
in [ bend kernel verdict pkgs.gcc pkgs.clang pkgs.binutils pkgs.python3 ]
