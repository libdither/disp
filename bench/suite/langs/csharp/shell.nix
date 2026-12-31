{ pkgs, isX86 }:
let
  monoAvail = pkgs.lib.meta.availableOn pkgs.stdenv.hostPlatform pkgs.mono;
  rid = if isX86 then "linux-x64" else "linux-arm64";

  # Expose the SDK's bundled NativeAOT ILCompiler as `dotnet-ilc` so `probe_backend`
  # verifies offline NativeAOT availability and records the real AOT compiler binary.
  dotnetIlcAlias = pkgs.runCommand "dotnet-ilc-alias" { } ''
    mkdir -p "$out/bin"
    ilc_bin="$(ls -d "${pkgs.dotnet-sdk}"/share/dotnet/packs/runtime.${rid}.Microsoft.DotNet.ILCompiler/*/tools/ilc 2>/dev/null | tail -n 1 || true)"
    if [ -x "$ilc_bin" ]; then
      ln -s "$ilc_bin" "$out/bin/dotnet-ilc"
    fi
  '';
in
[ pkgs.dotnet-sdk dotnetIlcAlias ]
++ pkgs.lib.optionals monoAvail [ pkgs.mono ]
