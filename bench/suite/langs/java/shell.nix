{ pkgs, isX86 }:
let
  graalAvail = pkgs.lib.meta.availableOn pkgs.stdenv.hostPlatform pkgs.graalvmPackages.graalvm-ce;
  semeruAvail = pkgs.lib.meta.availableOn pkgs.stdenv.hostPlatform pkgs.semeru-bin;

  # Expose GraalVM CE and IBM Semeru OpenJ9 under distinct names so they do not
  # collide with OpenJDK's `java`/`javac` on PATH. Symlink directly to the
  # unwrapped ELF launchers so Tier 0 strace observes a single execve.
  graalAliases = pkgs.runCommand "graalvm-ce-aliases" { } ''
    mkdir -p "$out/bin"
    if [ -x "${pkgs.graalvmPackages.graalvm-ce}/bin/.java-wrapped" ]; then
      ln -s "${pkgs.graalvmPackages.graalvm-ce}/bin/.java-wrapped" "$out/bin/graal-java"
    else
      ln -s "${pkgs.graalvmPackages.graalvm-ce}/bin/java" "$out/bin/graal-java"
    fi
    if [ -x "${pkgs.graalvmPackages.graalvm-ce}/bin/.javac-wrapped" ]; then
      ln -s "${pkgs.graalvmPackages.graalvm-ce}/bin/.javac-wrapped" "$out/bin/graal-javac"
    else
      ln -s "${pkgs.graalvmPackages.graalvm-ce}/bin/javac" "$out/bin/graal-javac"
    fi
  '';

  semeruAliases = pkgs.runCommand "semeru-openj9-aliases" { } ''
    mkdir -p "$out/bin"
    if [ -x "${pkgs.semeru-bin}/bin/.java-wrapped" ]; then
      ln -s "${pkgs.semeru-bin}/bin/.java-wrapped" "$out/bin/openj9-java"
      javac_bin="${pkgs.semeru-bin}/bin/.javac-wrapped"
    else
      ln -s "${pkgs.semeru-bin}/bin/java" "$out/bin/openj9-java"
      javac_bin="${pkgs.semeru-bin}/bin/javac"
    fi
    cat > "$out/bin/openj9-javac" <<EOF
#!${pkgs.runtimeShell}
export GLIBC_TUNABLES="glibc.rtld.execstack=2\''${GLIBC_TUNABLES:+:\$GLIBC_TUNABLES}"
exec "$javac_bin" "\$@"
EOF
    chmod +x "$out/bin/openj9-javac"
  '';
in
[ pkgs.jdk ]
++ pkgs.lib.optionals graalAvail [ graalAliases ]
++ pkgs.lib.optionals semeruAvail [ semeruAliases ]
