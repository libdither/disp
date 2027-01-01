{ pkgs, isX86 ? pkgs.stdenv.hostPlatform.isx86_64 }:
let
  version = "0.1.0";
  target =
    if isX86 then {
      triple = "x86_64-unknown-linux-gnu";
      sha256 = "bfa967053eb24ef63cae455afaed14d61a198544766ca2e0e409c26ab500fd7f";
    } else {
      triple = "aarch64-unknown-linux-gnu";
      sha256 = "ae165acc2ec6dd0aa9d74563c7bceb076404da33dafe17dfd83cb5572cbdcced";
    };

  omega = pkgs.stdenv.mkDerivation {
    pname = "omega";
    inherit version;

    src = pkgs.fetchurl {
      url = "https://github.com/CathedralOS/Omega/releases/download/v${version}/omega-${version}-${target.triple}.tar.gz";
      inherit (target) sha256;
    };

    nativeBuildInputs = [ pkgs.autoPatchelfHook ];
    buildInputs = [ pkgs.stdenv.cc.cc.lib ];

    dontConfigure = true;
    dontBuild = true;

    installPhase = ''
      runHook preInstall
      mkdir -p "$out/bin" "$out/lib"
      cp -a bin/omega "$out/bin/omega"
      chmod +x "$out/bin/omega"
      cp -a lib/omega "$out/lib/omega"
      if [ -d licenses ]; then
        mkdir -p "$out/share/licenses/omega"
        cp -a licenses/. "$out/share/licenses/omega/"
      fi
      if [ -f manifest.json ]; then
        mkdir -p "$out/share/omega"
        cp -a manifest.json "$out/share/omega/"
      fi
      runHook postInstall
    '';

    meta = with pkgs.lib; {
      description = "Omega systems and sMLTT proofs programming language";
      homepage = "https://github.com/CathedralOS/Omega";
      platforms = [ "x86_64-linux" "aarch64-linux" ];
    };
  };
in
[
  omega
  pkgs.gcc
  pkgs.binutils
  pkgs.python3
]
