# CLBG Benchmarks

Pure-Disp implementations of all 10 [Computer Language Benchmarks Game](https://benchmarksgame-team.pages.debian.net/benchmarksgame/) tasks compiled through the general Disp compiler (`disp build --mode=io`), with zero manual x86 assembly and zero staged-DSL generators.

Every task exports:

- `main`: a standalone `IO` entry point accepting runtime CLI arguments (`IO.args`) or stdin (`IO.with_stdin_buf` / `IO.pipe_stdin_buf`) and writing exact output bytes (`IO.write_bytes` / `IO.write_buf`).
- A pure first-order kernel (`solve` for pure tasks, or a certified zero-copy `BufIO` view `fill_pbm` / `fill_fasta` / `transform_rc` / `solve_knuc` / `solve_regex` for buffer-I/O tasks), automatically extracted, certified, x86-optimized, translation-validated, and embedded as a native `@x86` view in `--mode=io`.

Run and verify all 10 tasks against [`games.json`](games.json) (all 10 complete `--profile=small` sub-second using certified unboxed `U64`/`F64` XMM, multi-buffer linear memory, and scratch-arena lowering):

```bash
DISP="$(bin/disp --compiler-path)"
python scripts/bench-clbg.py "$DISP" --profile=small --reps 5
python scripts/bench-clbg.py "$DISP" --only mandelbrot nbody spectralnorm --reps 5
python scripts/bench-clbg.py "$DISP" --status-artifact=website/static/benchmarks/native.json
```
