# NVIDIA GB10 CUDA Proposal Ranking & Local LLM Throughput

Measured on an `aarch64` GPU worker (`NVIDIA GB10`, `121.63 GiB` unified CPU+GPU memory, `torch 2.12.1+cu130`, `transformers 5.5.4`, `Qwen3-0.6B` in `bfloat16` + `all-MiniLM-L6-v2`) inside a capped user slice (`MemoryMax=32G`, `MemorySwapMax=0`, `nice -n 10`).

## Reproducing

```sh
python -B bench/proposals/test.py
python -B bench/proposals/bench_gpu.py \
  --qwen-model "$QWEN_MODEL_DIR" \
  --embed-model "$MINILM_MODEL_DIR" \
  --device cuda --repeats 3 --out /tmp/gb10-bench.json
```

## Unified Memory & `rsi.slice` Headroom

- Total unified memory: `121.63 GiB` (`rsi.slice` combined CPU+GPU cap: `64 GiB`).
- `MemAvailable`: `115.34 GiB` before run → `112.58 GiB` after loading `Qwen3-0.6B` → `110.92 GiB` after full suite (`> 50 GiB` safety threshold maintained throughout).
- Process peak RSS (`VmHWM`): `2,306.6 MiB` (`2.25 GiB`).
- Peak CUDA allocated across the full suite: `6,011.6 MiB` (`5.87 GiB`, at 32 batched prompts × 12 beams = 384 parallel beams); `4,837.5 MiB` for `rank.py` (`kv_cache=True, batch=108`); `289.5 MiB` for `all-MiniLM-L6-v2` (`batch=256`).
- Combined peak CPU+GPU footprint (`~8.1 GiB`) leaves `> 55 GiB` headroom inside the `64 GiB` slice budget.

## 1. `rank.py` (`Qwen3-0.6B`) — Shared-Prefix KV-Cache & Batch Sweep

Cold model setup took `6,151.1 ms` (amortized to `0 ms` in persistent-worker mode). All 216 `Schema.space` equations share only two LHS prompt prefixes, so prefilling each shared prefix once into a `DynamicCache` cuts forward tokens by `~8.6x`:

| Mode | Batch | Median ms / Case | Proposals / sec | Speedup vs `b=1` | CUDA Peak Alloc | GPU Util (mean / peak) | Power / Temp Peak |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Baseline (`kv=False`) | 1 | 2,986.6 | 72.3 | 1.00x | 1,187 MiB | 83.2% / 92.0% | 54.4 W / 56 °C |
| Baseline (`kv=False`) | 8 | 1,119.2 | 193.0 | 2.67x | 1,316 MiB | 90.6% / 91.0% | 58.0 W / 61 °C |
| Baseline (`kv=False`) | 16 | 1,067.2 | 202.4 | 2.80x | 1,462 MiB | 92.4% / 94.0% | 59.7 W / 64 °C |
| Baseline (`kv=False`) | 108 | 1,257.9 | 171.7 | 2.37x | 3,143 MiB | 95.6% / 96.0% | 55.3 W / 67 °C |
| **KV-Cache (`kv=True`)** | 8 | 620.5 | 348.1 | 4.81x | 1,465 MiB | 86.3% / 88.0% | 40.2 W / 64 °C |
| **KV-Cache (`kv=True`)** | 16 | 412.5 | 523.6 | 7.24x | 1,738 MiB | 87.2% / 89.0% | 45.7 W / 65 °C |
| **KV-Cache (`kv=True`)** | 32 | 336.1 | 642.6 | 8.89x | 2,256 MiB | 88.5% / 91.0% | 50.2 W / 67 °C |
| **KV-Cache (`kv=True`)** | 54 | 301.4 | 716.6 | 9.91x | 3,021 MiB | 90.4% / 93.0% | 53.5 W / 69 °C |
| **KV-Cache (`kv=True`)** | **108** | **295.7** | **730.5** | **10.10x** | 4,838 MiB | 89.1% / 92.0% | 53.6 W / 71 °C |

- **Sustained 24-case run (`kv=True, batch=108`):** `5,184` proposals in `7.292 s` = **`710.9 proposals/sec`** (`92.0%` mean / `94.0%` peak GPU util, `53.6 W`, `71 °C`), **`3.61x`** faster than the best uncached batch size (`1,067.2 ms`) and **`4.92x`** faster than the archived pilot (`~1,455 ms`).
- **Fidelity vs uncached baseline (`kv=False, b=16`):** exact same ground-truth ranks (`frames: 3`, `reverse: 61`, `duplicate: 32`), `6/6` exact top-6 match on `frames` and `duplicate`, `5/6` overlap on `reverse` (ranks 1–5 identical). `kv=True` at `b=16` (same batch), `b=54` (default), and `b=108` produce identical `max |Δlogp|` to 5 decimal places (`0.47830` frames, `0.54842` reverse, `0.41705` duplicate), isolating the `bfloat16` drift to `B=1` prefix prefill vs batched uncached forward rather than suffix batch size.

## 2. `propose.py` (`Qwen3-0.6B`) — Incremental KV-Cache & Multi-Prompt Constrained Beam Search

### Single-Prompt Speedup (`3` distinct policies / request, `100%` exact policy match across all widths)

| Beam Width | Baseline (`kv=False`) | Incremental KV-Cache | Speedup | KV Policies / sec | Exact Policy Match |
| ---: | ---: | ---: | ---: | ---: | --- |
| 8 | 164.3 ms | 78.9 ms | **2.08x** | 38.0 | `True` (`*E/X`, `*B/X`, `*O/X`) |
| 12 | 238.1 ms | 93.3 ms | **2.55x** | 32.1 | `True` (`*E/X`, `*B/X`, `*O/X`) |
| 16 | 316.5 ms | 97.1 ms | **3.26x** | 30.9 | `True` (`*E/X`, `*B/X`, `*O/X`) |
| 32 | 727.0 ms | 124.5 ms | **5.84x** | 24.1 | `True` (`*E/X`, `*B/X`, `*O/X`) |

### Multi-Prompt Batched KV-Cache (`beam=12`, `3` policies / prompt)

| Prompts | Parallel Beams | Batch ms | ms / Prompt | Requests / sec | Policies / sec | CUDA Peak Alloc | GPU Util (mean / peak) |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 1 | 12 | 99.2 | 99.2 | 10.1 | 30.3 | 1,314 MiB | 82.8% / 84.0% |
| 4 | 48 | 198.8 | 49.7 | 20.1 | 60.4 | 1,774 MiB | 83.9% / 86.0% |
| 8 | 96 | 320.6 | 40.1 | 25.0 | 74.9 | 2,380 MiB | 87.8% / 92.0% |
| 16 | 192 | 574.7 | 35.9 | 27.8 | 83.5 | 3,590 MiB | 89.4% / 94.0% |
| **32** | **384** | **1,090.0** | **34.1** | **29.4** | **88.1** | **6,012 MiB** | **93.7% / 95.0%** |

Multi-prompt batching delivers **`7.0x`** higher policy throughput per prompt (`238.1 ms -> 34.1 ms`) than uncached single-prompt beam search while reaching `93.7%` mean GPU utilization. Across all 8 distinct prompt templates (token lengths `96–99`, exercising left-padding), single-prompt KV matches uncached `8/8` (`100%`) exactly; multi-prompt batched KV matches uncached `100%` on top-1 policy and `5/8` at `N=8` (`24/32` at `N=32`) on exact ordered top-3 (`bfloat16` batched-GEMM ULP tie-breaks at rank 2–3; `max |Δlogit| = 0.09–0.38` with `0.3125` on the unpadded `pad=0` row, while exact `float32` equivalence is verified offline in [test.py](test.py)).

## 3. `embed_rank.py` (`all-MiniLM-L6-v2`) — Batched CUDA Embedding Retrieval

- Cold model load: `628.2 ms`.
- 216 equation candidates (`batch=216`): **`23.1 ms / case`** = **`9,356.5 proposals/sec`**.
- 4,096-candidate bank retrieval sweep:

| Batch | Median ms (4,096 cands) | Embeddings / sec | CUDA Peak Alloc | GPU Util (mean / peak) | Power / Temp Peak |
| ---: | ---: | ---: | ---: | ---: | ---: |
| 16 | 856.4 | 4,782.9 | 140.5 MiB | 66.0% / 74.0% | 64.8 W / 71 °C |
| 64 | 428.2 | 9,565.3 | 171.6 MiB | 84.5% / 88.0% | 87.3 W / 75 °C |
| **256** | **412.0** | **9,941.6** | **289.5 MiB** | **89.5% / 92.0%** | **88.9 W / 75 °C** |
| 512 | 430.8 | 9,507.1 | 449.5 MiB | 88.3% / 94.0% | 87.5 W / 76 °C |
| 1024 | 450.3 | 9,096.7 | 763.8 MiB | 83.9% / 95.0% | 86.9 W / 76 °C |

## 4. Hit-Rate vs Deterministic Orders (Phase 2 Zero-Quota Fallback Baseline)

Ground-truth useful laws (`fuel = 6`): `frames -> sacoasbc`, `reverse -> sacsbsac`, `duplicate -> sacsasbc`.

| Ordering Method | `frames` Rank | `reverse` Rank | `duplicate` Rank | Hit@6 | MRR | Amortized Cost / 216 | Throughput |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `native_default_order` | 10 | 3 | 1 | 2/3 (66.7%) | 0.478 | ~0 ms (CPU) | — |
| `structural_heuristic` | 1 | 106 | 15 | 1/3 (33.3%) | 0.359 | ~0.2 ms (CPU) | — |
| **`mixed_structural`** | **2** | **5** | **1** | **3/3 (100%)** | **0.567** | **~0.2 ms (CPU)** | — |
| `qwen3_0.6b_base` (`kv=False, b=16`) | 3 | 61 | 32 | 1/3 (33.3%) | 0.127 | 1,067.2 ms | 202.4/s |
| `qwen3_0.6b_kv` (`kv=True, b=108`) | 3 | 61 | 32 | 1/3 (33.3%) | 0.127 | **295.7 ms** | **730.5/s** |
| **`mixed_qwen3_0.6b_kv`** | **6** | **5** | **1** | **3/3 (100%)** | **0.456** | **295.7 ms** | **730.5/s** |
| `minilm_l6_v2` (zero-shot) | 177 | 206 | 213 | 0/3 (0.0%) | 0.005 | 23.1 ms | 9,356.5/s |
| `mixed_minilm_l6_v2` | 183 | 5 | 1 | 2/3 (66.7%) | 0.402 | 23.1 ms | 9,356.5/s |

### Phase 2 Takeaway
1. **Deterministic `mixed_structural` remains the strongest default** on small fixed two-operator grammars (`3/3` Hit@6, `0.567` MRR, zero GPU cost).
2. **Persistent-worker `Qwen3-0.6B` with shared-prefix KV caching** (`730.5 proposals/sec` for equations, `88.1 policies/sec` across 32 batched prompts) matches uncached model accuracy (`3/3` Hit@6 when interleaved with the native prior) at `3.6x–7.0x` higher throughput and `<= 6 GiB` GPU memory — establishing a viable zero-quota fallback when deterministic priors miss on larger or unseen grammars.
3. **Zero-shot `all-MiniLM-L6-v2` fails on symbolic algebraic identities** (`0/3` Hit@6, MRR `0.005`), so it should only be used for fast (`9,942 emb/s`, `290 MiB`) nearest-neighbor retrieval over indexed verified lemma/rewrite libraries, not zero-shot equation ranking.
