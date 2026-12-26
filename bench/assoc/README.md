# Reusable association-list optimizations in the frontend

This benchmark compares ten frontend association-list and metadata scans against verified replacements built on one shared
foundation: [SelectCell and LookupCell](../../lib/virtual_double/select.disp),
[unparameterized bucket indexing](../../lib/frontend/assoc_buckets.disp),
[two-level bucket sets](../../lib/frontend/assoc_set.disp),
[shared-suffix string bucketing](../../lib/frontend/assoc_index.disp),
[a width-gated planner](../../lib/frontend/assoc_plan.disp), and
[compound-key shape filtering](../../lib/frontend/assoc_shape.disp).

All ten replacements are checked by the untouched [pinned kernel](../../core/kernel.disp),
re-verified through their overlay guards
([binding_filter.opt.disp](../../lib/frontend/binding_filter.opt.disp),
[core_index.opt.disp](../../lib/frontend/core_index.opt.disp),
[meta_dedup.opt.disp](../../lib/frontend/meta_dedup.opt.disp),
[guard_merge.opt.disp](../../lib/frontend/guard_merge.opt.disp),
[checked_exports.opt.disp](../../lib/frontend/checked_exports.opt.disp),
[open_meta.opt.disp](../../lib/frontend/open_meta.opt.disp),
[exported_meta.opt.disp](../../lib/frontend/exported_meta.opt.disp),
[checked_shadow.opt.disp](../../lib/frontend/checked_shadow.opt.disp)),
and connected to the raw frontend in
[state.disp](../../lib/frontend/state.disp) and [module.disp](../../lib/frontend/module.disp) by
checked installation theorems (`*_verified.disp`). Exact `(key, value)` row deduplication
([meta_dedup.disp](../../lib/frontend/meta_dedup.disp)) also carries kernel-checked semantic preservation theorems
([meta_dedup_props.disp](../../lib/frontend/meta_dedup_props.disp)) proving preservation of both first-hit `assoc_lookup`
and ambiguous variant detection (`conflicting_tag`).

## Running the microbenchmark

The harness extracts both the [original first-order loop](scans.disp) and the verified replacement to native x86-64
code, verifies identical output on every trial, and alternates execution order on CPU 0 over five pairs (`12345`).
Inputs come from real module compilations through the frontend ([fixtures.disp](fixtures.disp)) plus synthetic
cutoff-boundary and adversarial collision cases.

```sh
bin/disp run --raw --allow-all-io bench/assoc/measure.disp -- unshadowed_meta 12345 small empty empty_env loader synth eq std_list surface fan plain_meta compound_env
bin/disp run --raw --allow-all-io bench/assoc/measure.disp -- matching_records 12345 small empty below_xs below_env just_above wide_guards surface fan rebound suffix long_prefix
bin/disp run --raw --allow-all-io bench/assoc/measure.disp -- exported_guards 12345 small empty std below_xs below_env just_above wide_guards surface fan rebound suffix long_prefix
bin/disp run --raw --allow-all-io bench/assoc/measure.disp -- st_merge_core_map 12345 core_small core_surface core_guards core_std core_verdict core_eq core_nat core_collide
bin/disp run --raw --allow-all-io bench/assoc/measure.disp -- st_dedup_meta 12345 small dedup_std dedup_collide
bin/disp run --raw --allow-all-io bench/assoc/measure.disp -- st_adopt_guards 12345 small guard_std guard_wide guard_collide
bin/disp run --raw --allow-all-io bench/assoc/measure.disp -- st_checked_exports 12345 small ce_std ce_verdict ce_collide
bin/disp run --raw --allow-all-io bench/assoc/measure.disp -- st_open_metadata 12345 small om_std om_plain om_collide
bin/disp run --raw --allow-all-io bench/assoc/measure.disp -- st_exported_meta 12345 small em_std em_plain em_collide
bin/disp run --raw --allow-all-io bench/assoc/measure.disp -- st_checked_shadow_all 12345 small cs_std cs_disjoint cs_collide
```

## Proof-reuse costs

| Layer | Module / theorem | Verify time | Search / replay |
| --- | --- | ---: | ---: |
| First standalone scan | [scan.disp](../../lib/virtual_double/scan.disp) + [export_index_impl.disp](../../lib/frontend/export_index_impl.disp) | 21.59 s | 13.40 s / 8.19 s |
| Shared filter cell | [select.disp](../../lib/virtual_double/select.disp) (`SelectCell.induct`, `SelectCell.all`) | 2.91 s | 2.26 s / 0.65 s |
| Shared bucket engine | [assoc_buckets.disp](../../lib/frontend/assoc_buckets.disp) (`bucket_correct`) | 5.67 s | 4.17 s / 1.51 s |
| Index adapters | [assoc_index.disp](../../lib/frontend/assoc_index.disp), [assoc_plan.disp](../../lib/frontend/assoc_plan.disp), [assoc_shape.disp](../../lib/frontend/assoc_shape.disp) | 7.57 s | 3.18 s / 4.39 s |
| Replacement 1 (`unshadowed_meta`) | `meta_correct` + `empty_meta` + `unshadowed_meta_correct` | 3.26 s | 1.57 s / 1.69 s |
| Replacement 2 (`matching_records`) | `matching_records_correct` (5 lines) | 2.05 s | 0.61 s / 1.43 s |
| Replacement 3 (`exported_guards`) | `exported_guards_correct` (5 lines) | 1.30 s | 0.94 s / 0.36 s |
| Replacement 4 (`st_merge_core_map`) | `indexed_correct` + `st_merge_core_map_correct` | 3.56 s | 1.92 s / 1.64 s |
| Shared 2-level bucket set | [assoc_set.disp](../../lib/frontend/assoc_set.disp) (`SetCell`, `set_put_correct`) | 5.46 s | 4.24 s / 1.22 s |
| Metadata semantic props | [meta_dedup_props.disp](../../lib/frontend/meta_dedup_props.disp) (`assoc_lookup` + `conflicting_tag` for dedup & splice) | 22.52 s | 17.22 s / 5.30 s |
| Replacement 5 (`st_dedup_meta`, `st_splice_meta`) | [meta_dedup_impl.disp](../../lib/frontend/meta_dedup_impl.disp) (`dedup_indexed_correct`, `st_dedup_meta_correct`, `st_splice_meta_correct`) | 3.74 s | 2.72 s / 1.02 s |
| Replacement 6 (`st_adopt_guards`) | [guard_merge_impl.disp](../../lib/frontend/guard_merge_impl.disp) (`indexed_guards_correct`, `st_adopt_guards_correct`) | 3.17 s | 2.45 s / 0.71 s |
| Replacement 7 (`st_checked_exports`) | [checked_exports.opt.disp](../../lib/frontend/checked_exports.opt.disp) (`published_refs_correct`, `checked_exports_idx_correct`, `st_checked_exports_correct`) | 5.38 s | 3.92 s / 1.45 s |
| Replacement 8 (`st_open_metadata`) | [open_meta.opt.disp](../../lib/frontend/open_meta.opt.disp) (`open_shape_sim`, `open_plan_sim`, `st_open_metadata_correct`) | 7.39 s | 5.88 s / 1.51 s |
| Replacement 9 (`st_exported_meta`) | [exported_meta_impl.disp](../../lib/frontend/exported_meta_impl.disp) (`exported_sim`, `st_exported_meta_correct`) | 4.83 s | 3.50 s / 1.33 s |
| Replacement 10 (`st_checked_shadow_all`) | [checked_shadow.opt.disp](../../lib/frontend/checked_shadow.opt.disp) (`shadow_bucket_correct`, `st_checked_shadow_all_correct`) | 6.45 s | 4.92 s / 1.53 s |

Overlay guard checking remains separate: `core_index.opt.disp` took 5.3 s for its guard, and
keeping the three binding-filter proofs inline in [binding_filter.opt.disp](../../lib/frontend/binding_filter.opt.disp)
keeps 100% cold verification of `binding_filter.opt.disp` at ~101 s (and the full cold
[binding_filter.test.disp](../../lib/frontend/binding_filter.test.disp) suite including installation
theorems at 177.5 s, vs >10 min when split across a separate un-deduplicated implementation module).
Similarly, keeping the private proof lemmas inline in `checked_exports.opt.disp`, `open_meta.opt.disp`,
and `checked_shadow.opt.disp` (with raw implementations in `*_impl.disp`) keeps 100% cold (`DISP_MOD_CACHE=0`)
end-to-end test+verify wall times at 34.0 s (`checked_exports.test.disp`), 43.5 s (`open_meta.test.disp`,
down from 122 s after replacing higher-order `SelectCell.induct` with direct recursion), and 30.5 s
(`checked_shadow.test.disp`), alongside 56.5 s (`meta_dedup.test.disp`), 30.4 s (`guard_merge.test.disp`),
and 37.3 s (`exported_meta.test.disp`).

## Microbenchmark medians (cycles, 5 alternating pairs on CPU 0)

| Function | Sample (`xs` × `env`) | Scan median | Installed median | Speedup | Wins |
| --- | --- | ---: | ---: | ---: | ---: |
| `unshadowed_meta` | `empty_env` (`4274 × 0`, real `lib/eq.disp` finalize) | 2,570,054 | 76 | 33,816× | 5/5 |
| `unshadowed_meta` | `loader` (`668 × 300`, real open) | 10,133,232 | 221,692 | 45.71× | 5/5 |
| `unshadowed_meta` | `synth` (`2120 × 300`, real open) | 32,804,298 | 1,215,468 | 26.99× | 5/5 |
| `unshadowed_meta` | `eq` (`4240 × 56`, real open) | 12,050,332 | 1,314,268 | 9.17× | 5/5 |
| `unshadowed_meta` | `std_list` (`172939 × 50`, held-out real open) | 736,288,684 | 259,976,012 | 2.83× | 5/5 |
| `unshadowed_meta` | `plain_meta` (`512 × 512`, adversarial all-plain keys) | 9,322,122 | 9,790,776 | 0.95× | 3/5 |
| `unshadowed_meta` | `compound_env` (`512 × 513`, adversarial compound key in `env`) | 12,695,230 | 14,339,300 | 0.89× | 2/5 |
| `matching_records` | `below_xs` / `below_env` (`80 × 320` / `240 × 160`, held-out below cutoff) | 226,138 / 1,839,200 | 237,006 / 1,922,990 | 0.95× / 0.96× | 2/5, 1/5 |
| `matching_records` | `just_above` (`128 × 256`, held-out above cutoff) | 618,640 | 326,762 | 1.89× | 5/5 |
| `matching_records` | `wide_guards` (`256 × 512`, held-out) | 2,411,936 | 882,094 | 2.73× | 5/5 |
| `matching_records` | `rebound` (`1152 × 1024`) | 33,790,474 | 11,390,272 | 2.97× | 5/5 |
| `matching_records` | `suffix` (`512 × 512`, shared `_field` suffix) | 9,589,946 | 2,357,748 | 4.07× | 5/5 |
| `matching_records` | `long_prefix` (`256 × 256`, adversarial 18-byte shared prefix) | 9,067,370 | 12,925,890 | 0.70× | 0/5 |
| `exported_guards` | `std` (`45 × 514`, real `lib/std.disp`, below cutoff) | 802,940 | 883,272 | 0.91× | 1/5 |
| `exported_guards` | `below_xs` / `below_env` (`80 × 320` / `240 × 160`, held-out) | 248,216 / 1,925,498 | 235,144 / 1,871,006 | 1.06× / 1.03× | 4/5, 3/5 |
| `exported_guards` | `just_above` (`128 × 256`, held-out boundary) | 600,324 | 655,652 | 0.92× | 2/5 |
| `exported_guards` | `wide_guards` (`256 × 512`, held-out) | 2,571,080 | 1,827,762 | 1.41× | 4/5 |
| `exported_guards` | `rebound` (`1152 × 1024`) | 30,714,906 | 9,666,288 | 3.18× | 5/5 |
| `st_merge_core_map` | `core_small` (`40 × 571`, below cutoff `128`) | 206,948 | 208,088 | 0.99× | 3/5 |
| `st_merge_core_map` | `core_surface` (`571 × 0`, real open) | 17,990,986 | 6,068,182 | 2.96× | 5/5 |
| `st_merge_core_map` | `core_guards` (`624 × 571`, real open) | 22,270,128 | 8,924,072 | 2.50× | 5/5 |
| `st_merge_core_map` | `core_std` (`766 × 0`, held-out real open) | 28,822,924 | 16,298,124 | 1.77× | 5/5 |
| `st_merge_core_map` | `core_verdict` (`648 × 766`, held-out real open) | 26,671,212 | 11,684,278 | 2.28× | 5/5 |
| `st_merge_core_map` | `core_eq` / `core_nat` (`627 × 571` / `657 × 627`, held-out) | 27.49M / 31.63M | 13.66M / 12.69M | 2.01× / 2.49× | 5/5, 5/5 |
| `st_merge_core_map` | `core_collide` (`256 × 256`, adversarial identical spine shape) | 6,650,266 | 7,270,084 | 0.91× | 0/5 |

## Whole-compiler paired timings (baseline vs rebuilt fixpoint compiler, CPU 0)

Alternating pairs against the exact pre-change compiler on unmodified standard-library files (warm imports use
per-compiler pre-populated module caches so root opens, metadata shadowing and core-map merges are isolated;
`loader_cold` disables `DISP_MOD_CACHE` completely):

| Workload | Pairs | Baseline median | New median | Saving | Wins |
| --- | ---: | ---: | ---: | ---: | ---: |
| `disp test lib/domain.test.disp` (warm imports) | 5 | 11.730 s | 9.159 s | -21.9% (1.28×) | 5/5 |
| `disp test lib/verdict.disp` (warm imports) | 5 | 0.845 s | 0.664 s | -21.5% (1.27×) | 5/5 |
| `disp test lib/std.disp` (warm imports) | 5 | 2.532 s | 2.220 s | -12.3% (1.14×) | 5/5 |
| `disp test lib/std.test.disp` (warm imports) | 5 | 18.526 s | 17.996 s | -2.9% (1.03×) | 4/5 |
| `disp test lib/frontend/loader.test.disp` (`DISP_MOD_CACHE=0`) | 3 | 16.550 s | 15.976 s | -3.5% (1.04×) | 2/3 |

## Metadata deduplication & frontend scan wave (Wave 1 Track 1B)

Exact `(key, value)` row deduplication eliminates exponential `fs_rec_meta` duplication across diamond opens while
preserving all unique `(key, value)` pairs, first-hit lookups, and `conflicting_tag` ambiguity detection:

| Module | `art_rec_meta` before | `art_rec_meta` after | Reduction | Unique keys / `(k, v)` | Tag conflicts |
| --- | ---: | ---: | ---: | ---: | ---: |
| `lib/verdict.disp` | 13,360 | 472 | 28.3× | 461 / 472 | 0 → 0 |
| `lib/std.disp` | 172,939 | 586 | 295.1× | 548 / 586 | 0 → 0 |
| `lib/domain.test.disp` | 1,560,275 | 763 | 2,044.9× | 683 / 763 | 1 → 1 (`Split`) |

After deduplication, `unshadowed_meta` on `std_list` shrinks from `172,939 × 50` (260.0M installed cycles) to
`586 × 50` (342K installed cycles, 760× faster).

### New scan microbenchmark medians (cycles, 5 alternating pairs on CPU 0)

| Function | Sample | Scan median | Installed median | Speedup | Wins |
| --- | --- | ---: | ---: | ---: | ---: |
| `st_dedup_meta` | `small` (`16`, below cutoff 24) | 6,194 | 6,308 | 0.98× | 1/5 |
| `st_dedup_meta` | `dedup_std` (`4,232`, `4× (std + verdict)`) | 131,234,482 | 32,458,308 | 4.04× | 5/5 |
| `st_dedup_meta` | `dedup_collide` (`1,024`, same first/last byte) | 8,569,912 | 9,816,160 | 0.87× | 0/5 |
| `st_adopt_guards` | `small` (`16 × 16`, below cutoff `64 × 64`) | 9,690 | 11,552 | 0.84× | 0/5 |
| `st_adopt_guards` | `guard_std` (`0 × 45`, real `verdict × std`, below cutoff) | 114 | 228 | 0.50× | 2/5 |
| `st_adopt_guards` | `guard_wide` (`256 × 256`) | 3,980,348 | 1,095,350 | 3.63× | 5/5 |
| `st_adopt_guards` | `guard_collide` (`256 × 256`, same final byte) | 3,920,232 | 5,462,386 | 0.72× | 0/5 |
| `st_checked_exports` | `small` (`16 × 16`, below cutoff `96 × 192`) | 9,766 | 9,842 | 0.99× | 1/5 |
| `st_checked_exports` | `ce_std` (`183 × 514`, real `lib/std.disp`) | 7,622,154 | 3,573,520 | 2.13× | 5/5 |
| `st_checked_exports` | `ce_verdict` (`14 × 16`, real `lib/verdict.disp`, below cutoff) | 14,402 | 14,440 | 1.00× | 2/5 |
| `st_checked_exports` | `ce_collide` (`256 × 256`, shared suffix) | 2,881,730 | 1,157,062 | 2.49× | 5/5 |
| `st_open_metadata` | `small` (`16 × 16 × 17`) | 34,048 | 37,962 | 0.90× | 0/5 |
| `st_open_metadata` | `om_std` (`586 × 514 × 515`, real `lib/std.disp`) | 53,735,610 | 243,770 | 220.4× | 5/5 |
| `st_open_metadata` | `om_plain` (`512 × 512 × 513`, plain keys) | 36,267,390 | 6,089,576 | 5.96× | 5/5 |
| `st_open_metadata` | `om_collide` (`256 × 256 × 257`, shared suffix) | 6,280,830 | 6,394,640 | 0.98× | 4/5 |
| `st_exported_meta` | `small` (`16 × 16 × 16`, below cutoff 96) | 22,876 | 23,028 | 0.99× | 2/5 |
| `st_exported_meta` | `em_std` (`586 × 514 × 535`, real `lib/std.disp`, below cutoff) | 341,088 | 286,938 | 1.19× | 3/5 |
| `st_exported_meta` | `em_plain` (`512 × 512 × 512`, plain keys) | 20,700,652 | 7,534,260 | 2.75× | 5/5 |
| `st_exported_meta` | `em_collide` (`256 × 256 × 256`, shared suffix) | 5,038,572 | 2,019,548 | 2.49× | 5/5 |
| `st_checked_shadow_all` | `small` (`16 × 16`, below cutoff `32 × 96`) | 17,594 | 11,210 | 1.57× | 5/5 |
| `st_checked_shadow_all` | `cs_std` (`183 × 514`, real `lib/std.disp`) | 17,458,530 | 13,401,080 | 1.30× | 4/5 |
| `st_checked_shadow_all` | `cs_disjoint` (`183 × 50`, real `std × list`, below cutoff `32 × 96`) | 5,887,644 | 4,684,108 | 1.26× | 4/5 |
| `st_checked_shadow_all` | `cs_collide` (`256 × 256`, colliding shapes) | 3,135,532 | 3,535,520 | 0.89× | 1/5 |

### Cold whole-compiler paired timings (CPU 0, `DISP_MOD_CACHE=0`, 5 pairs)

Measured on the initial Wave 1B commit (`1bb4b6aefdb3`, prior to the neutral-to-faster Round 2 below-cutoff and `open_meta` fast-path tunings):

| Workload | Pairs | Incumbent median | Candidate median | Delta | Wins |
| --- | ---: | ---: | ---: | ---: | ---: |
| `verdict_load` (`lib/verdict.disp`) | 5 | 5.666 s | 5.291 s | -6.62% (1.07×) | 3/5 |
| `std_load` (`lib/std.disp`) | 5 | 22.345 s | 20.340 s | -8.97% (1.10×) | 4/5 |
| `domain_test_load` (`lib/domain.test.disp`) | 5 | 56.498 s | 39.136 s | -30.73% (1.44×) | 5/5 |
