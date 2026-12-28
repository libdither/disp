# Disp Benchmark Data (`bench-data`)

Accumulated multi-machine benchmark shards and merged reports for the Disp cross-compiler benchmark suite (`bench/suite/` on `main`). This is an orphan branch so historical measurement data accumulates without bloating `main`.

## Layout

- `runs/<machine_slug>/<campaign_id>/manifest.json` — machine, toolchain, config, and verified cell metadata (`SCHEMA.md` v1)
- `runs/<machine_slug>/<campaign_id>/raw.jsonl.gz` — gzip-compressed raw trial ledger (~10–50 KB per shard)
- `runs/<machine_slug>/<campaign_id>/summary.json` — hierarchical bootstrap CIs, PMU metrics, and ambiguity diagnostics
- `merged/merged.json` & `merged/report.html` — cross-machine aggregation and standalone HTML report across all accumulated shards

## Weekly CI Accumulation

The `.github/workflows/bench-suite.yml` workflow on `main` runs on `x86_64` and `aarch64`, imports the compressed shards here via `remote.py import --compress`, regenerates `merged/`, and commits them back to `bench-data`.

## Contributing a Machine Shard

1. From `main`, run the suite with compression enabled:
   ```bash
   nix develop ./bench/suite -c python bench/suite/harness/runner.py \
     --workload bench --blocks 5 --rounds 5 --compress-raw \
     --machine-slug <your-machine-slug>
   ```
2. Validate your shard locally:
   ```bash
   python bench/suite/harness/remote.py import --dry-run --require-compressed \
     --max-file-bytes 2097152 bench/suite/runs/<your-machine-slug>/<campaign_id>
   ```
3. Open a pull request targeting the `bench-data` branch adding only `runs/<your-machine-slug>/<campaign_id>/{manifest.json,raw.jsonl.gz,summary.json}`.
   The `Validate Shard PR` workflow checks append-only paths, 2 MiB file limits, gzip compression, SCHEMA v1 validity, and clean aggregation.
