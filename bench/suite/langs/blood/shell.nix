{ pkgs, isX86 ? true }:
let
  blood = pkgs.stdenv.mkDerivation rec {
    pname = "blood";
    version = "0.0.30";
    src = pkgs.fetchurl {
      url = "https://github.com/anomalyco/blood/releases/download/v${version}/blood-${version}-linux-${if isX86 then "x86_64" else "arm64"}.tar.gz";
      sha256 = if isX86 then "634709a5df3dcea0b6922ad6d48c426cfe92987f1457c4a13e678ab4915cf1ab"
               else "db755c912a1de54152ba1cb7bebcc0cf7266356416df4f29e650df3bae96a387";
    };
    sourceRoot = ".";
    nativeBuildInputs = [ pkgs.autoPatchelfHook ];
    buildInputs = [ pkgs.stdenv.cc.cc.lib ];
    dontStrip = true;
    installPhase = ''
      mkdir -p "$out/bin"
      cp blood blood-dev "$out/bin/"
      cp -r std-store share "$out/bin/"
    '';
  };
in [ blood pkgs.clang pkgs.binutils pkgs.python3 ]
