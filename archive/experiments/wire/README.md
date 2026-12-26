# Wire synthesis and rewrite search

This standalone Rust crate searches for bit expressions and rewrite policies.
The Python driver reads its JSON reports and checks proofs with Disp before
reusing certified expressions in the next generation. The [original study](PLAN.md)
describes the experiments and their results.

From the repository root, run the Rust tests and individual experiments with Cargo.

```sh
cd archive/experiments/wire
cargo test --locked --release
cargo run --locked --release -- wire-synth --max-size=10 --budget=500000
cargo run --locked --release -- wire-evolve --gens=1 --budget=40 --horizon=500
cargo run --locked --release -- wire-evolve-study
cargo run --locked --release -- wire-track-b --gen=1
cargo run --locked --release -- wire-discover --threads=10 --max-k=129 --include-certs > discover.json
python verify_discover.py discover.json --show-discoveries
```

All five experiments accept `--threads=N`. The `wire-track-b` command runs
one generation. Use `--archive-json=PATH` or `--archive-json=-` to supply
earlier expressions as a JSON array from a file or stdin. `wire-discover` runs
a multi-core shift-add/shift-sub `BitCert` synthesizer, arena-based parallel
bit-twiddling superoptimizer, and algebraic rewrite rule miner; see
[ARM64 discovery results](RESULTS_ARM64.md).

For the full study, run `python wire_evolve.py` from this directory. It uses
[`bin/disp`](../../../bin/disp) locally unless `DISP_NATIVE` names a specific
compiler. To run the Rust jobs remotely, pass `--evolve-host HOST`,
`--synth-host HOST` and `--remote-dir /path/to/repo`. Each worker needs Cargo
and this crate at the same relative path under that directory.
