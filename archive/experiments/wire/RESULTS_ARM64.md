# ARM64 Multi-Core Wire Superoptimizer Results

Measured natively on an `aarch64` Linux worker (20 ARM64 cores, 121 GiB unified memory, `rustc 1.100.1`) inside a capped user slice (`MemoryMax=32G`, `MemorySwapMax=0`, `CPUQuota=1000%`, `nice -n 10`).

## Reproducing

```sh
cd archive/experiments/wire
cargo test --locked --release
cargo run --locked --release -- wire-discover \
  --threads=10 --max-k=129 --unary-size=11 --binary-size=10 \
  --rule-size=6 --candidate-cap=100000000 --bucket-cap=250000 --include-certs > discover.json
python verify_discover.py discover.json --show-discoveries
```

## Multi-Core Scaling (`wire-discover`, 20.69M candidates + 145 certified specs)

Baseline `wire-synth --max-size=10 --budget=500000 --threads=10` evaluated `416,646` CEGIS candidates in `151.3 ms` (`2.75M cands/s`, `1.005` effective cores due to single-spec sequential enumeration).

The arena-based parallel superoptimizer ([superopt.rs](src/superopt.rs)) eliminates per-candidate heap allocations, evaluates fixed 16-vector signatures bottom-up across dynamically scheduled work chunks, and runs multi-target enumeration + rule mining across threads:

| Threads | Total Wall (ms) | Cert Gen (ms) | Unary Search (ms) | Binary Search (ms) | Combined Throughput | Speedup vs 1T | Peak RSS |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 1 | 1,169.4 | 101.2 | 425.9 | 612.7 | 19.9M cands/s | 1.00x | — |
| 4 | 401.1 | 26.5 | 137.0 | 205.5 | 60.4M cands/s | 2.92x (`3.82x` certs) | — |
| 10 | 298.6 | 11.6 | 110.6 | 143.9 | **81.3M cands/s** (`89.1M/s` binary) | **3.92x** (`8.74x` certs) | **352 MiB** |

At `--unary-size=10 --binary-size=9` (`4.65M` candidates, exhaustive with `capped: false`), 10 threads complete the full run in `96.8 ms` (`64.0M cands/s`, `94 MiB` RSS) with identical outputs across 1T, 4T, and 10T. At `--unary-size=11 --binary-size=10 --bucket-cap=250000`, `bucket_cap` truncates novel buckets and reports `capped: true`; binary rule mining is capped at size `5`.

## Certified `BitCert` / `ShiftStep` Discoveries Beyond the 22-Task Archive

All `145 / 145` synthesized shift-add, shift-sub, and multi-atom congruence specs (`131` brand-new beyond the 22-task Track B archive) passed both Rust `bit_cert_check` and independent verification via [verify_discover.py](verify_discover.py) (`wire_evolve.parse_bit_cert`, `LinearProofBuilder`, and `verify_bitexpr_oracle`):

- **145 / 145 verified** (`131` new specs: `107` new constant multipliers in `3..=129` + `24` new Gen-5+ multi-atom `Add`/`Sub`/`Xor`/`And`/scaled-atom compositions).
- **Certificate breakdown:** `85` `BShift`, `38` `BSubCancel`, `10` `BAddCong`, `5` `BXorCong`, `4` `BSubCong`, `3` `BAndCong`.
- **`LinearProofBuilder` coverage:** `100%` (`needs_bit_cert_fallback: false`, `528` shared linear-weight lemmas across all 145 specs, max `ShiftStep` trace length `309`, max serialized `BitCert` `118,710 B` < `wire_evolve.py`'s `131,072 B` parser limit).
- **Spine-balancing `SComm` improvement in [wire.rs](src/wire.rs) (`normalize_shift`):** commuting shorter right-spines before `SAssocR` rotation collapses the forward `SAdd(times_x(k), x)` side of `BSubCancel` traces from `O(k^2)` to `O(1)` (`126` steps / `~138 KiB` down to `1` step / `34 B` (`36 B` list) for `mul_127x`). The reverse `Shl1^m(x0)` side has equal left/right spine lengths at every level and remains `Theta(k^2)` (`2,667` `ShiftDir`s = `49,696 B` reverse / `49,732 B` combined 128-step list = `48.6 KiB`, `54,638 B` / `53.4 KiB` for the full `BitCert`, down from `~188 KiB` steps / `~193 KiB` cert). `--max-k` is capped at `129` so every generated trace stays inside `wire_evolve.py`'s `131 KiB` step-list and `8 KiB` expression limits (`Shl1^8(x0)` exceeds `131 KiB` above `129`).

### Top `BSubCancel` Strict Wins Over Optimal Pure Shift-Add (`31` total)

| Spec | Pure Shift-Add Size | Certified Impl Size | Saved vs Shift-Add | Saved vs `times_x(k)` | `ShiftStep`s | Minimal Certified Expression |
| --- | ---: | ---: | ---: | ---: | ---: | --- |
| `mul_127x` | 19 | 10 | 9 | 243 | 128 | `Sub(Shl1^7(x0), x0)` |
| `mul_63x` | 16 | 9 | 7 | 116 | 64 | `Sub(Shl1^6(x0), x0)` |
| `mul_126x` | 17 | 11 | 6 | 240 | 130 | `Sub(Shl1^7(x0), Shl1(x0))` |
| `mul_95x` | 17 | 11 | 6 | 178 | 95 | `Sub(Shl1^5(Add(x0, Shl1(x0))), x0)` |
| `mul_31x` | 13 | 8 | 5 | 53 | 32 | `Sub(Shl1^5(x0), x0)` |
| `mul_125x` | 17 | 13 | 4 | 236 | 131 | `Sub(Shl1^7(x0), Add(x0, Shl1(x0)))` |
| `mul_111x` | 17 | 13 | 4 | 208 | 110 | `Sub(Shl1^4(Add(x0, Shl1(Add(x0, Shl1(x0))))), x0)` |
| `mul_79x` | 15 | 11 | 4 | 146 | 79 | `Sub(Shl1^4(Add(x0, Shl1(Shl1(x0)))), x0)` |
| `mul_62x` | 14 | 10 | 4 | 113 | 66 | `Sub(Shl1^6(x0), Shl1(x0))` |
| `mul_47x` | 14 | 10 | 4 | 83 | 47 | `Sub(Shl1^4(Add(x0, Shl1(x0))), x0)` |

## General Bit-Twiddling & Algebraic Rewrite Rule Discoveries (`36/36` solved)

All `20/20` unary and `16/16` binary bit-twiddling targets were solved simultaneously, alongside `320` verified peephole rewrite rules (`160` unary + `160` binary, checked against `340+` edge/random 32-bit vectors):

- **`clear_two_lsbs` (size 10, beats standard size-11 `clear(clear(x))`):** `And(x0, Not(Neg(Add(x0, Xor(x0, Neg(x0))))))`
- **`turn_off_rightmost_ones` (size 8):** `And(x0, Neg(And(Not(x0), Neg(x0))))`
- **`trailing_zeros_mask` (size 5, beats size-6 `!x & (x - 1)`):** `Not(Or(x0, Neg(x0)))`
- **`avg_floor_carryless` & `avg_ceil_carryless` (size 8 each):** `Add(And(x0, x1), Shr1(Xor(x0, x1)))` and `Sub(Or(x0, x1), Shr1(Xor(x0, x1)))`
- **Sample mined rewrite rules (open proof obligations for future `BitCert` extensions, plus certifiable `Add(x0, x0) => Shl1(x0)`):**
  - `Shr1(Xor(x0, 1)) => Shr1(x0)` and `Shr1(Or(x0, 1)) => Shr1(x0)` (saved 2)
  - `Shr1(And(x0, 1)) => 0` (saved 3)
  - `Add(1, Not(x0)) => Neg(x0)` and `Sub(x0, Shl1(x0)) => Neg(x0)` (saved 2)
  - `Sub(x0, Neg(x0)) => Shl1(x0)` and `Add(x0, Neg(x0)) => 0` (saved 2–3)
  - `Neg(Sub(x0, x1)) => Sub(x1, x0)` (saved 1)
  - `Shl1(Shr1(Shl1(x0))) => Shl1(x0)` and `Shr1(Shl1(Shr1(x0))) => Shr1(x0)` (saved 2)
