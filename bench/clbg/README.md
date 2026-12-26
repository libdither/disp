# CLBG Benchmarks

Pure-Disp implementations of all 10 [Computer Language Benchmarks Game](https://benchmarksgame-team.pages.debian.net/benchmarksgame/) tasks compiled through the general Disp compiler (`disp build --mode=io` or `--mode=str`), with zero manual x86 assembly and zero staged-DSL generators.

Every task exports:

- `solve`: a pure arity-1 first-order compute kernel (automatically extracted, certified, x86-optimized, translation-validated, and embedded as a native `@x86` view in `--mode=io`, or compiled standalone via `--mode=str --entry=solve`).
- `main`: a standalone `IO` entry point accepting runtime CLI arguments (`IO.args`) or stdin (`IO.read_all`) and writing exact output bytes (`IO.write_stdout`).

Run and verify all 10 tasks against [`games.json`](games.json) (all 10 complete `--profile=small` sub-second using certified unboxed `U64`/`F64` lowering):

```bash
python scripts/bench-clbg.py bin/disp-native --profile=small --reps 5
python scripts/bench-clbg.py bin/disp-native --only mandelbrot nbody spectralnorm --reps 5
python scripts/bench-clbg.py bin/disp-native --mode=str --profile=small --verify-only
python scripts/bench-clbg.py bin/disp-native --status-artifact=website/static/benchmarks/native.json
```
