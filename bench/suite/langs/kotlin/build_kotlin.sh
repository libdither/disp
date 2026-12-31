#!/usr/bin/env bash
set -euo pipefail
out=$1
shift
# kotlinc only writes an archive for paths ending in .jar.
kotlinc -J-XX:TieredStopAtLevel=1 -J-Xmx768m -d "$out.jar" "$@"
mv "$out.jar" "$out"
ln -sf "$(dirname "$(command -v kotlinc)")/../lib/kotlin-stdlib.jar" "$(dirname "$out")/kotlin-stdlib.jar"
