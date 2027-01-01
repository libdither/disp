{ pkgs, isX86 }:
let
  target = if isX86 then "x64" else "arm8";
  cake = pkgs.stdenv.mkDerivation rec {
    pname = "cakeml";
    version = "3757";
    src = pkgs.fetchurl {
      url = "https://github.com/CakeML/cakeml/releases/download/v${version}/cake-${target}.tar.gz";
      sha256 = if isX86
        then "df51c96c5e09bcb1d5940339565926a26dee82a182a31f59c2804c76eced92fa"
        else "7f99748dd8775370ca370b450555e4519738dce7ce0a0066477e20ed50491fa5";
    };
    installPhase = ''
      install -Dm755 cake "$out/bin/cake"
      install -Dm644 basis_ffi.c "$out/share/cakeml/basis_ffi.c"
      mkdir -p "$out/nix-support"
      echo "export CAKEML_BASIS_FFI=$out/share/cakeml/basis_ffi.c" > "$out/nix-support/setup-hook"
    '';
  };
in
[ cake ]
