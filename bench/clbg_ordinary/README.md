# Ordinary-Disp CLBG Benchmarks

Pure-Disp implementations of all 10 [Computer Language Benchmarks Game](https://benchmarksgame-team.pages.debian.net/benchmarksgame/) tasks compiled through the general Disp compiler (`disp build --mode=io` or `--mode=str`), with zero manual x86 assembly and zero staged-DSL generators (unlike [`bench/games/`](../games/README.md)).

Every task exports:

- `solve`: a pure arity-1 first-order compute kernel (automatically extracted, certified, x86-optimized, translation-validated, and embedded as a native `@x86` view in `--mode=io`, or compiled standalone via `--mode=str --entry=solve`).
- `main`: a standalone `IO` entry point accepting runtime CLI arguments (`IO.args`) or stdin (`IO.read_all`) and writing exact output bytes (`IO.write_stdout`).

Run and verify all 10 tasks against [`bench/games/games.json`](../games/games.json):

```bash
python scripts/bench-clbg-ordinary.py bin/disp-native --profile=smoke
python scripts/bench-clbg-ordinary.py bin/disp-native --only binarytrees revcomp --reps 5
python scripts/bench-clbg-ordinary.py bin/disp-native --mode=str --profile=smoke --verify-only
```
