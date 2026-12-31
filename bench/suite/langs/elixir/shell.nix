{ pkgs, isX86 ? true }:
with pkgs;
let
  # Run BEAM directly. The erl wrapper starts multiple processes before the VM.
  beamPath = makeSetupHook { name = "bench-beam-path"; } (writeText "beam-path.sh" ''
    export ROOTDIR=${beamPackages.erlang}/lib/erlang
    for dir in "$ROOTDIR"/erts-*/bin; do
      export BINDIR="$dir"
      export PATH="$dir:$PATH"
    done
  '');
in
[ beamPackages.elixir beamPackages.erlang beamPath ]
