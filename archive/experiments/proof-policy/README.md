# Proof Policy Evolution (`archive/experiments/proof-policy/`)

[evolve.py](evolve.py) searches declarative untrusted `ProofPolicy` schedules (`<stages>|<share_mode>|<extra_mode>`) on native x86-64 `disp` while keeping [`core/kernel.disp`](../../../core/kernel.disp) (`check_cert`) fixed and independent.

## Decoupled Cohorts & Zero-Overlap Invariants

`validate_cohorts()` enforces at import time that all four cohorts are pairwise disjoint, exist on disk, have zero overlap with [`scripts/proof_bench.py`](../../../scripts/proof_bench.py) `EDIT_POINTS`, and have zero cross-split overlap against [`bench/rsi-manifest.json`](../../../bench/rsi-manifest.json).

- **Removed** (overlapped `EDIT_POINTS` and `bench/rsi-manifest.json`'s `heldout` split):
  - `fold1`: `lib/wire/word_laws.disp`, `lib/eq.disp`
  - `shift`: `lib/x86/verify_laws.disp`, `lib/guarded.disp`
- **Added** (strictly disjoint, baseline-verified real checked modules):
  - `fold1`: `lib/wire/rev.disp` (45 decls), `lib/search/scorer.disp` (28 decls)
  - `shift`: `lib/x86/proofs.disp` (26 decls), `lib/presheaf.disp` (41 decls)

## Running Safely

```bash
DISP_MEM_MAX=2500M DISP_SWAP_MAX=256M \
  python archive/experiments/proof-policy/evolve.py \
  --disp /path/to/native/disp \
  --mode evolve \
  --workers 2 \
  --mem-max 2500M \
  --swap-max 256M \
  --out results.json
```

Each `disp` subprocess is wrapped by [`scripts/capped.sh`](../../../scripts/capped.sh) with `--mem-max` (default `DISP_MEM_MAX` or `2500M`) and `--swap-max` (default `DISP_SWAP_MAX` or `256M`). Cache priming runs up to `--workers 2` in parallel; all warm timing measurements and alternating AB/BA gates run sequentially, with bracketed local baseline measurements inside each generation and head-to-head confirmation before dethroning an incumbent.

## Wave 1 Track 1D Results (`83e7bc047698`, x86-64 native `disp`)

Full raw numbers are recorded in [results-wave1-1d.json](results-wave1-1d.json), which aggregates the `--mode evolve` run together with the three contender `--mode ab` + `--mode warm` confirmations measured on commit `83e7bc047698` (note that `lib/gpu/proofs.disp` later expanded on `main` after `83e7bc047698`).

### 1. End-to-End Evolution (`--mode evolve`)

- **Baseline:** `full|auto|default` (Gen 0: `fold0` `11.69s` / 124 decls, `fold1` `12.17s` / 141 decls, total `23.87s`).
- **Outcome:** `champion = full|auto|default`, **`promote = false`** (26 rollbacks across 3 generations, `1735.6s` discovery wall time).
  - Every tight stage-1 fuel-cap policy (`128`, `256`, `384`, `512`) and Gen-2 tight cascade regressed on `fold0` (`0.48x–0.87x`).
  - The top Gen-1 candidate (`closure:0:0,full|auto|stage_first`) beat `fold0` (`1.0383x`, `19.12s` vs `19.85s` local baseline) and missed `fold1` by `0.015s` (`0.9988x`, `12.70s` vs `12.69s`), cleanly rolling back.
  - The deliberate regressive control (`direct:0:0,closure:0:0,full|noshare|default`) was rejected on `fold1` (`0.696x`).

### 2. Direct Sequential AB/BA & Warm Single-Proof Confirmation

| Policy vs `full|auto|default` | `fold0` (124 decls) | `fold1` (141 decls) | `heldout` (196 decls) | `shift` (238 decls, gate `<= 0%`) | `warm_single_proof` (stdin / fresh-disk) | Strict `promote` |
|---|---|---|---|---|---|---|
| `closure:0:0,full\|auto\|stage_first` | `12.38s -> 12.07s` (`1.026x`, AB/BA 1-1) | `11.53s -> 11.46s` (`1.006x`, AB/BA 1-1) | `102.70s -> 65.40s` (**`1.570x`**, wins both; `bit_cong` `2.026x`) | `30.15s -> 28.76s` (**`1.048x`**, `shift_no_regress=True`, 238/238 closure) | `1.848s -> 1.503s` (**`1.230x`**, `1948 -> 2395 exp/hr`) / `3.346s -> 2.982s` (`1.122x`) | **False** (`fold0`/`fold1` AB/BA 1-1) |
| `closure:0:512,full\|auto\|stage_first` | `12.80s -> 14.77s` (`0.866x`, loses both) | `11.00s -> 12.07s` (`0.911x`, loses both) | **TIMEOUT** (`>240s` vs `79.05s`, `admiss=False`) | `27.74s -> 27.05s` (`1.026x`, 57 `full` fallbacks) | **FAILED admissibility** (timeout) | **False** |
| `closure:0:384,full\|auto\|stage_first` | `12.00s -> 12.71s` (`0.945x`, loses both) | `11.22s -> 11.74s` (`0.956x`, loses both) | **TIMEOUT** (`>240s` vs `80.94s`, `admiss=False`) | `28.45s -> 28.16s` (`1.010x`, 63 `full` fallbacks) | **FAILED admissibility** (timeout) | **False** |

### Conclusion: Ready to Promote as Default?

**No — keep `full|auto|default` as the default policy for now.**

1. **Tight stage-1 fuel caps (`128..512`) are not viable on `83e7bc047698`:** recent search-accounting changes in `lib/theories/auto.disp` (`c8148113e782`, `fb20705da38e`) made `full|auto|default` much faster (`bit_cong.disp` dropped from `>480s` timeout to `63–81s`) while increasing fuel consumed by valid `closure` proofs (`fork_hi_disjoint`, `Kind_elim`, `BoolOp_elim`, and `bit_cong`/`bit_laws`). Cutting stage-1 fuel at `128..512` triggers frequent false-miss fallbacks, regressing `fold0`/`fold1` and timing out (`>240s`) on `heldout` and `warm_single_proof`.
2. **`closure:0:0,full|auto|stage_first` is the only strong contender, but not cleared for global default:** it beats baseline on mean across every decoupled split (`1.57x` heldout, `1.23x` warm throughput, `1.048x` shift with 238/238 closure hits), but its `fold0`/`fold1` gains (`1.026x`, `1.006x`) fall within host jitter (splitting AB/BA 1-1 and failing `train_wins_both`), and promoting an uncapped `closure:0:0` stage globally requires an isolated Gate check against `lib/x86/verify_laws.disp` (`tv_mem_get_set_single`) where prior runs saw fallback fuel blowup on a `closure` miss.
