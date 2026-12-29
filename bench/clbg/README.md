# CLBG Benchmarks

Pure-Disp implementations of all 10 [Computer Language Benchmarks Game](https://benchmarksgame-team.pages.debian.net/benchmarksgame/) tasks compiled through the general Disp compiler (`disp build --mode=io`), with zero manual x86 assembly and zero staged-DSL generators.

Every task exports:

- `main`: a standalone `IO` entry point accepting runtime CLI arguments (`IO.args`) or stdin (`IO.with_stdin_buf` / `IO.pipe_stdin_buf`) and writing exact output bytes (`IO.write_bytes` / `IO.write_buf`).
- A pure first-order kernel (`solve` for pure tasks, or a certified zero-copy `BufIO` view `fill_pbm` / `fill_fasta` / `transform_rc` / `solve_knuc` / `solve_regex` for buffer-I/O tasks), automatically extracted, certified, x86-optimized, translation-validated, and embedded as a native `@x86` view in `--mode=io`.

Run and verify all 10 tasks through the unified multi-language benchmark harness in [`bench/suite/`](../suite/README.md) (which compiles, verifies exact output parity against `games.json` / task oracles, and exports `/status` directly via `bench-suite.json`):

```bash
python bench/suite/harness/verify.py --langs disp --tiers 0,1,2,3
python bench/suite/harness/runner.py --langs c,disp --backends gcc,disp --profiles opt --workload bench
```
