#!/usr/bin/env python
"""Fast unittest suite for bench/suite/harness (schema, stats, verify, aggregate, swarm)."""

from __future__ import annotations

import concurrent.futures
import gzip
import json
import math
import os
from pathlib import Path
import random
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

if __package__ in (None, ""):
    _HARNESS_DIR = Path(__file__).resolve().parent
    if str(_HARNESS_DIR) not in sys.path:
        sys.path.insert(0, str(_HARNESS_DIR))
    import gate  # type: ignore[import-not-found]
    import aggregate  # type: ignore[import-not-found]
    import remote  # type: ignore[import-not-found]
    import runner  # type: ignore[import-not-found]
    import schema  # type: ignore[import-not-found]
    import stats  # type: ignore[import-not-found]
    import swarm  # type: ignore[import-not-found]
    import verify  # type: ignore[import-not-found]
else:
    from . import aggregate, gate, remote, runner, schema, stats, swarm, verify


def _write_campaign(
    root: Path,
    slug: str,
    campaign_id: str,
    machine: dict,
    rows: list[dict],
    cells_meta: dict,
    recorded_at: str = "2026-12-26T12:00:00Z",
    workload: str = "smoke",
) -> Path:
    cdir = root / slug / campaign_id
    cdir.mkdir(parents=True, exist_ok=True)
    manifest = {
        "schema_version": 1,
        "campaign_id": campaign_id,
        "recorded_at": recorded_at,
        "git_rev": "a" * 40,
        "harness_sha256": "b" * 64,
        "seed": 42,
        "machine": machine,
        "config": {
            "blocks": 6,
            "rounds_per_block": 4,
            "warmups": 2,
            "workload_profile": workload,
        },
        "toolchains": {},
        "cells": cells_meta,
    }
    (cdir / "manifest.json").write_text(json.dumps(manifest, indent=2))
    patched_rows = [dict(r, workload=workload) if workload != "smoke" else r for r in rows]
    (cdir / "raw.jsonl").write_text("\n".join(json.dumps(r) for r in patched_rows) + "\n")
    return cdir


def _make_trial(
    cell_id: str,
    task: str,
    lang: str,
    backend: str,
    profile: str,
    track: str,
    *,
    kind: str = "runtime",
    phase: str = "exec",
    scale_n: int | None = None,
    block: int = 0,
    rnd: int = 0,
    order: int = 0,
    env_pad: int = 0,
    is_aa_twin: bool = False,
    wall_ms: float = 10.0,
    rss_kib: int = 4096,
    insns: int = 10_000_000,
    cycles: int = 5_000_000,
) -> dict:
    return {
        "kind": kind,
        "phase": phase,
        "cell_id": cell_id,
        "task": task,
        "lang": lang,
        "backend": backend,
        "profile": profile,
        "track": track,
        "workload": "smoke",
        "scale_n": scale_n,
        "block": block,
        "round": rnd,
        "order_in_round": order,
        "env_pad_bytes": env_pad,
        "is_aa_twin": is_aa_twin,
        "wall_ns": int(round(wall_ms * 1_000_000)),
        "cpu_user_us": int(round(wall_ms * 950)),
        "cpu_sys_us": int(round(wall_ms * 50)),
        "peak_rss_kib": rss_kib,
        "cgroup_mem_peak_kib": rss_kib + 512,
        "pmu": {
            "instructions": insns,
            "cycles": cycles,
            "branch_misses": 1000,
            "cache_misses": 500,
            "page_faults": 20,
        },
        "exit_code": 0,
        "host_load1": 0.2,
        "cpu_temp_c": 52.0,
    }


class TestBenchmarkUpgrades(unittest.TestCase):
    def test_optional_task_discovery(self) -> None:
        tasks = schema.load_all_tasks()
        languages = {"c", "rust", "go", "python", "node", "disp", "lean4"}
        for name in ("deltablue", "verify_lcp"):
            task = tasks[name]
            self.assertTrue(task.optional)
            self.assertEqual(task.domain, "D1")
            self.assertEqual(task.compare_mode, "exact")
            for workload in ("smoke", "bench", "heavy", "holdout", "fuzz"):
                self.assertTrue(task.workloads[workload].expected_sha256)
            impls = schema.discover_impls(tasks=[name])
            self.assertEqual({i.lang for i in impls if i.track == "strict-algo"}, languages)
            self.assertTrue(all(s.is_file() for i in impls for s in i.sources))
            verified = [i for i in impls if i.track == "verified"]
            self.assertEqual({i.lang for i in verified}, {"disp", "lean4"} if name == "verify_lcp" else set())
            self.assertTrue(all(i.negative_mutation and i.is_verified_source for i in verified))

    def test_seed_cli_and_legacy_environment(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            emitter = root / "emit.py"
            for supported in (False, True):
                emitter.write_text("# --seed" if supported else "")
                with mock.patch.object(runner.subprocess, "run") as run:
                    run.return_value = subprocess.CompletedProcess([], 0, "{}", "")
                    runner._emit_scale_sources(emitter, 4, 2, root, "none", seed=17)
                    cmd = run.call_args.args[0]
                    self.assertEqual(run.call_args.kwargs["env"]["DISP_STRESS_SEED"], "17")
                    self.assertEqual("--seed" in cmd, supported)
                    if supported:
                        self.assertEqual(cmd[-2:], ["--seed", "17"])

    def test_seeded_sources_and_leaf_isolation(self) -> None:
        langs = schema.load_all_langs()
        for lid in ("c", "rust", "disp"):
            for task in ("scale_funcs", "scale_generics", "scale_types"):
                with self.subTest(lang=lid, task=task), tempfile.TemporaryDirectory() as td:
                    emitter = langs[lid].emitter_for(task)
                    root = Path(td)

                    def emit(seed, edit="none"):
                        runner._emit_scale_sources(emitter, 8, 4, root, edit, seed=seed)
                        return {p.name: p.read_bytes() for p in root.iterdir() if p.is_file()}

                    plain = emit(0)
                    base = emit(1)
                    self.assertNotEqual(plain, base)
                    leaf = emit(1, "leaf")
                    self.assertEqual(sum(base[k] != leaf[k] for k in base), 1)
                    self.assertEqual(emit(1), base)
                    self.assertNotEqual(emit(2), base)

    def test_compile_round_shares_seed_with_prime_and_restores(self) -> None:
        import io

        lang = schema.load_all_langs()["c"]
        backend = lang.backends["gcc"]
        task = schema.load_all_tasks()["scale_funcs"]
        cell = runner.ScaleCell("test", task, lang, backend, backend.profiles["dev"], "strict-algo", Path("gcc"))
        args = runner.build_arg_parser().parse_args(["--blocks", "2", "--rounds", "2", "--workload", "smoke"])
        args.aa_control = False
        args.compile_rounds = 2
        raw = io.StringIO()
        seeds = {}

        def emit(emitter, funcs, modules, out_dir, edit, seed):
            seeds.setdefault(seed, []).append(edit)
            src = out_dir / "main.c"
            src.write_text(edit)
            return {"entry": str(src), "sources": [str(src)]}

        with tempfile.TemporaryDirectory() as td, \
                mock.patch.object(runner, "_wait_quiet_between_blocks"), \
                mock.patch.object(runner, "_invoke_measure", return_value={"exit_code": 0}), \
                mock.patch.object(runner, "_make_trial_row", return_value={}), \
                mock.patch.object(runner, "_emit_scale_sources", side_effect=emit):
            runner._run_scale_funcs_task(
                task, [cell], args=args, caps=mock.Mock(disp_bin=None, use_pmu=False),
                measure_bin=Path("measure"), campaign_tmp=Path(td), rng=random.Random(42),
                oracle=runner.OracleCache(), raw_fh=raw, manifest_cells={}, scale_sizes=[8],
                compile_scenarios=["cold-build", "incr-unchanged", "incr-leaf", "incr-shared"],
            )
        self.assertEqual(len(seeds), 4)
        for seed, edits in seeds.items():
            self.assertGreater(seed, 0)
            self.assertCountEqual(edits, ["none", "none", "leaf", "none", "shared"])

    def test_tree_memory_and_fallback(self) -> None:
        cid = "scale_funcs:c:gcc:opt:strict-algo"
        rows = []
        for rnd, peak in enumerate((0, None, 6144, 10240)):
            row = _make_trial(cid, "scale_funcs", "c", "gcc", "opt", "strict-algo",
                              kind="compile", phase="cold-build", scale_n=8, rnd=rnd)
            row["cgroup_mem_peak_kib"] = peak
            rows.append(row)
        with tempfile.TemporaryDirectory() as td:
            path = _write_campaign(Path(td), "host", "id", {"slug": "host"}, rows, {cid: {"verified": True}})
            cell = stats.summarize_campaign(path, bootstrap_iters=10)["cells"][0]
        self.assertEqual(cell["cgroup_peak_mb"], 8)
        self.assertEqual(cell["peak_rss_mb"], 4)
        _, series, _, _ = aggregate._build_suite_scale({
            ("cold-build", 8, "c", "gcc", "opt"): cell,
            ("cold-build", 16, "c", "gcc", "opt"): dict(cell, cgroup_peak_mb=0),
        }, {})
        self.assertEqual(series[0]["sizes"]["8"]["compileRssMb"], 8)
        self.assertEqual(series[0]["sizes"]["16"]["compileRssMb"], 4)
        self.assertEqual(series[0]["compileRssMb"], 6)

    def test_paired_instruction_coverage(self) -> None:
        comparison = {"ratio": 1.3, "pmu": {"instructions": 1000000}, "pmu_coverage": 0.9}
        cell = {"median_ms": 13, "pmu_medians": {"instructions": 2000000, "pmu_min_coverage": 0.9},
                "gcc_opt_comparison": comparison}
        key = ("t", "rust", "rustc", "opt", "strict-algo")
        meta = [{"lang": "rust", "backend": "rustc", "label": "Rust", "safetyTier": 2}]
        runtime = {key: cell}
        compile_cells = {key: {"cgroup_peak_mb": 17, "peak_rss_mb": 10}}
        matrix, _ = aggregate._build_suite_matrix_and_pmu(["t"], meta, {}, runtime, compile_cells, {})
        result = matrix[0]["cells"]["rustc"]
        self.assertEqual(result["insM"], 2)
        self.assertEqual(result["insRatio"], 2)
        summary = aggregate._build_suite_pareto(["t"], meta, runtime, compile_cells)[0]
        self.assertEqual(summary["insRatio"], 2)
        self.assertEqual(summary["compileRssMb"], 17)
        self.assertEqual(aggregate._resource_summary([{"insRatio": 2}, {"insRatio": 8}, {}]), {"insRatio": 4})
        self.assertEqual(aggregate._instruction_metrics({}), {})
        unpaired = dict(cell, gcc_opt_comparison=None)
        self.assertEqual(aggregate._instruction_metrics(unpaired), {"insM": 2})
        for bad in (None, 0, 0.89, math.nan):
            comparison["pmu_coverage"] = bad
            self.assertEqual(aggregate._instruction_metrics(cell), {"insM": 2})
            comparison["pmu_coverage"] = 0.9
            cell["pmu_medians"]["pmu_min_coverage"] = bad
            self.assertEqual(aggregate._instruction_metrics(cell), {})
            cell["pmu_medians"]["pmu_min_coverage"] = 0.9
        for bad in (None, 0, math.inf, math.nan):
            cell["pmu_medians"]["instructions"] = bad
            self.assertEqual(aggregate._instruction_metrics(cell), {})

    def test_negative_mutation_controls(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            src = root / "proof"
            src.write_text("valid")
            manifest = root / "impl.toml"
            manifest.write_text('entry = "proof"\n[negative_mutation]\nfile = "proof"\nfind = "valid"\nreplace = "broken"\n')
            impl = schema.load_impl(root, "lean4", "t", "verified")
            backend = schema.load_all_langs()["lean4"].backends["lean"]
            profile = backend.profiles["verified"]
            for rc in (1, 0, 124, 137):
                profile.build_cmd = [sys.executable, "-c",
                    "import os, sys; assert os.environ['DISP_MOD_CACHE'] == '0'; "
                    f"sys.exit({rc} if open(sys.argv[1]).read() == 'broken' else 0)", "{src}"]
                if rc == 1:
                    self.assertEqual(gate._check_mutation(impl, backend, "1G")["exit_code"], 1)
                else:
                    with self.assertRaises(ValueError):
                        gate._check_mutation(impl, backend, "1G")
                self.assertEqual(src.read_text(), "valid")
            profile.build_cmd = [sys.executable, "-c", "raise SystemExit(1)"]
            with self.assertRaisesRegex(ValueError, "control build"):
                gate._check_mutation(impl, backend, "1G")
            original = manifest.read_text()
            for invalid in (original.replace("broken", "valid"), original.replace("valid", "absent"),
                            original.replace('file = "proof"', 'file = "../proof"')):
                manifest.write_text(invalid)
                with self.assertRaises(ValueError):
                    schema.load_impl(root, "lean4", "t", "verified")


class TestSchema(unittest.TestCase):
    def test_load_real_tasks(self) -> None:
        tasks = schema.load_all_tasks()
        self.assertIn("fannkuchredux", tasks)
        self.assertIn("scale_funcs", tasks)
        fk = tasks["fannkuchredux"]
        self.assertEqual(fk.compare_mode, "exact")
        self.assertEqual(fk.workloads["smoke"].arg, "7")
        self.assertTrue(fk.workloads["smoke"].expected_sha256)
        self.assertGreaterEqual(len(fk.scaling_args), 3)

    def test_load_lang_and_impl_and_expand_template(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            ldir = root / "langs" / "mockc"
            ldir.mkdir(parents=True)
            (ldir / "lang.toml").write_text(
                """
id = "mockc"
label = "Mock C"
family = "systems"
safety_tier = 0
runtime_kind = "aot"
source_extensions = [".c", ".h"]
nix_shell = "c"

[policy]
strict_algo_ban = ["__asm__", "immintrin"]
allowed_shared_libs_strict = ["libc\\\\.so"]

[backends.gcc]
label = "GCC"
binary = "gcc"
[backends.gcc.profiles.opt]
kind = "compile"
build_cmd = ["gcc", "-O2", "{srcs}", "{extra_flags}", "-o", "{out}"]
run_cmd = ["{out}", "{task_args}"]
"""
            )
            lspec = schema.load_lang(ldir)
            self.assertEqual(lspec.id, "mockc")
            self.assertEqual(lspec.policy.strict_algo_ban, ["__asm__", "immintrin"])

            idir = root / "impls" / "mockc" / "fannkuchredux" / "strict-algo"
            idir.mkdir(parents=True)
            (idir / "main.c").write_text("int main(void) { return 0; }\n")
            (idir / "helper.c").write_text("int helper(void) { return 1; }\n")
            (idir / "impl.toml").write_text(
                'entry = "main.c"\nsources = ["main.c", "helper.c"]\ntracks = ["strict-algo"]\nbadges = []\n'
            )
            ispec = schema.load_impl(idir, "mockc", "fannkuchredux", "strict-algo")
            self.assertEqual(len(ispec.sources), 2)
            self.assertEqual(ispec.entry.name, "main.c")

            prof = lspec.backends["gcc"].profiles["opt"]
            cmd = schema.expand_template(
                prof.build_cmd,
                src=ispec.entry,
                srcs=ispec.sources,
                out=root / "a.out",
                extra_flags=["-Wall"],
            )
            self.assertEqual(
                cmd,
                ["gcc", "-O2", str(ispec.sources[0]), str(ispec.sources[1]), "-Wall", "-o", str(root / "a.out")],
            )
            rcmd = schema.expand_template(prof.run_cmd, out=root / "a.out", task_args=["7"])
            self.assertEqual(rcmd, [str(root / "a.out"), "7"])

            metrics = schema.source_metrics(ispec.sources)
            self.assertEqual(metrics["loc"], 2)
            self.assertGreater(metrics["gz_bytes"], 0)
            self.assertGreater(metrics["token_count"], 5)


class TestStats(unittest.TestCase):
    def test_format_masked(self) -> None:
        # Exact example from spec: 14.238 +/- ~0.042 -> 14.2(38) ms
        self.assertEqual(stats.format_masked(14.238, 14.20, 14.28), "14.2(38) ms")
        # Tenths-level uncertainty -> 14.(24) ms
        self.assertEqual(stats.format_masked(14.24, 14.10, 14.38), "14.(24) ms")
        # Ones-level uncertainty on 3-digit number -> 14(2.3) ms
        self.assertEqual(stats.format_masked(142.3, 138.0, 146.5), "14(2.3) ms")
        # Huge uncertainty wraps entire value
        self.assertEqual(stats.format_masked(5.2, 1.0, 9.5), "(5.2) ms")
        # Zero uncertainty -> plain formatted number
        self.assertEqual(stats.format_masked(14.2, 14.2, 14.2), "14.200 ms")

    def test_hierarchical_bootstrap_determinism_and_coverage(self) -> None:
        blocks = {
            0: [10.0, 10.1, 10.2, 9.9],
            1: [10.3, 10.4, 10.2, 10.5],
            2: [9.7, 9.8, 9.9, 9.8],
            3: [10.1, 10.0, 10.2, 10.1],
        }
        ci1, _ = stats.hierarchical_bootstrap_ci(blocks, bootstrap_iters=1000, seed=1)
        ci2, _ = stats.hierarchical_bootstrap_ci(blocks, bootstrap_iters=1000, seed=1)
        self.assertEqual(ci1, ci2)
        self.assertLessEqual(ci1[0], 10.1)
        self.assertGreaterEqual(ci1[1], 10.1)
        self.assertGreater(ci1[1], ci1[0])

    def test_aa_noise_clean_vs_noisy(self) -> None:
        rng = random.Random(7)
        clean_rows: list[dict] = []
        noisy_rows: list[dict] = []
        cid = "fannkuchredux:c:gcc:opt:strict-algo"
        for blk in range(8):
            for rnd in range(4):
                base_c = 100.0 + rng.gauss(0.0, 0.3)
                twin_c = 100.0 + rng.gauss(0.0, 0.3)
                clean_rows.append(_make_trial(cid, "fannkuchredux", "c", "gcc", "opt", "strict-algo", block=blk, rnd=rnd, wall_ms=base_c))
                clean_rows.append(_make_trial(cid, "fannkuchredux", "c", "gcc", "opt", "strict-algo", block=blk, rnd=rnd, wall_ms=twin_c, is_aa_twin=True))

                base_n = 100.0 + rng.gauss(0.0, 22.0)
                twin_n = 100.0 + rng.gauss(0.0, 22.0)
                noisy_rows.append(_make_trial(cid, "fannkuchredux", "c", "gcc", "opt", "strict-algo", block=blk, rnd=rnd, wall_ms=max(20.0, base_n)))
                noisy_rows.append(_make_trial(cid, "fannkuchredux", "c", "gcc", "opt", "strict-algo", block=blk, rnd=rnd, wall_ms=max(20.0, twin_n), is_aa_twin=True))

        aa_clean = stats.analyze_aa_control(clean_rows, bootstrap_iters=1000)
        self.assertEqual(aa_clean["verdict"], "CLEAN")
        self.assertLessEqual(aa_clean["aa_half_width_pct"], 3.0)
        self.assertLessEqual(aa_clean["aa_ci95"][0], 1.0)
        self.assertGreaterEqual(aa_clean["aa_ci95"][1], 1.0)

        aa_noisy = stats.analyze_aa_control(noisy_rows, bootstrap_iters=1000)
        self.assertEqual(aa_noisy["verdict"], "NOISY")
        self.assertGreater(aa_noisy["aa_half_width_pct"], 8.0)

    def test_env_pad_eta2_and_drift_spearman(self) -> None:
        rng = random.Random(11)
        cid = "nbody:c:gcc:opt:strict-algo"
        # Strong Mytkowicz env-pad sensitivity: pad=0 -> 10ms, pad=128 -> 13ms, pad=256 -> 16ms
        pad_rows = []
        for blk in range(6):
            for rnd, pad in enumerate((0, 128, 256, 0, 128, 256)):
                ms = 10.0 + (pad / 128.0) * 3.0 + rng.gauss(0.0, 0.05)
                pad_rows.append(_make_trial(cid, "nbody", "c", "gcc", "opt", "strict-algo", block=blk, rnd=rnd, env_pad=pad, wall_ms=ms))
        nd_pad = stats.compute_noise_decomposition(pad_rows)
        self.assertIsNotNone(nd_pad["env_pad_eta2"])
        self.assertGreater(nd_pad["env_pad_eta2"], 0.90)

        # Thermal slowdown drift (monotonically rising wall time)
        drift_rows = [
            _make_trial(cid, "nbody", "c", "gcc", "opt", "strict-algo", block=i // 4, rnd=i % 4, wall_ms=10.0 + 0.4 * i)
            for i in range(24)
        ]
        nd_drift = stats.compute_noise_decomposition(drift_rows)
        self.assertGreater(nd_drift["drift_spearman"], 0.95)

    def test_jit_warmup_changepoint_classifications(self) -> None:
        rng = random.Random(99)
        # 1. Steady-state: 14 slow warmup iters (~80ms) -> 46 flat steady iters (~10ms)
        steady_trace = [
            (80.0 + rng.gauss(0.0, 1.5)) * 1e6 for _ in range(14)
        ] + [
            (10.0 + rng.gauss(0.0, 0.2)) * 1e6 for _ in range(46)
        ]
        res_steady = stats.analyze_jit_warmup({0: steady_trace}, bootstrap_iters=600)
        self.assertEqual(res_steady["classification"], "steady-state")
        self.assertAlmostEqual(res_steady["steady_median_ms"], 10.0, delta=0.5)
        self.assertTrue(12 <= res_steady["invocations"][0]["steady_start_iter"] <= 16)

        # 2. Slowdown: warmup (80ms) -> fast steady (10ms) -> deopt regression (24ms)
        slowdown_trace = (
            [(80.0 + rng.gauss(0.0, 1.0)) * 1e6 for _ in range(12)]
            + [(10.0 + rng.gauss(0.0, 0.2)) * 1e6 for _ in range(24)]
            + [(24.0 + rng.gauss(0.0, 0.4)) * 1e6 for _ in range(24)]
        )
        res_slow = stats.analyze_jit_warmup({0: slowdown_trace}, bootstrap_iters=600)
        self.assertEqual(res_slow["classification"], "slowdown")

        # 3. No steady-state: continuous monotonic upward drift & high-variance chaotic trace
        drift_trace = [(10.0 * (1.035**i) + rng.gauss(0.0, 0.1)) * 1e6 for i in range(60)]
        res_drift = stats.analyze_jit_warmup({0: drift_trace}, bootstrap_iters=600)
        self.assertEqual(res_drift["classification"], "no-steady-state")

        chaos_trace = [(10.0 + (35.0 if i % 2 == 0 else 0.0) + rng.uniform(0, 5.0)) * 1e6 for i in range(50)]
        res_chaos = stats.analyze_jit_warmup({0: chaos_trace}, bootstrap_iters=600)
        self.assertEqual(res_chaos["classification"], "no-steady-state")

    def test_scale_funcs_alpha_and_pareto_and_campaign_summary(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            rows: list[dict] = []
            # scale_funcs: T(N) = 0.05 * N^1.5 ms for N in (64, 256, 1024)
            sf_cid = "scale_funcs:disp:native:opt:strict-algo"
            for n_val in (64, 256, 1024):
                ms = 0.05 * (n_val**1.5)
                for blk in range(3):
                    rows.append(
                        _make_trial(
                            sf_cid,
                            "scale_funcs",
                            "disp",
                            "native",
                            "opt",
                            "strict-algo",
                            kind="compile",
                            phase="cold-build",
                            scale_n=n_val,
                            block=blk,
                            rnd=0,
                            wall_ms=ms,
                        )
                    )

            # Pareto test cells on fannkuchredux:
            # A (c:gcc:opt): compile=50ms, run=10ms, rss=2MB, gz=400B -> Pareto optimal
            # B (disp:native:dev): compile=15ms, run=25ms, rss=3MB, gz=300B -> Pareto optimal (fast compile & small gz)
            # C (rust:rustc:opt): compile=200ms, run=15ms, rss=5MB, gz=600B -> Dominated by A on compile, run, rss, gz!
            specs = [
                ("fannkuchredux:c:gcc:opt:strict-algo", "c", "gcc", "opt", 50.0, 10.0, 2048, 400),
                ("fannkuchredux:disp:native:dev:strict-algo", "disp", "native", "dev", 15.0, 25.0, 3072, 300),
                ("fannkuchredux:rust:rustc:opt:strict-algo", "rust", "rustc", "opt", 200.0, 15.0, 5120, 600),
            ]
            meta = {sf_cid: {"loc": 10240, "binary_bytes": 65536, "gz_bytes": 2000, "verified": True}}
            for cid, lang, bkd, prof, c_ms, r_ms, rss, gz in specs:
                meta[cid] = {"loc": 80, "binary_bytes": 16384, "gz_bytes": gz, "verified": True}
                for blk in range(4):
                    rows.append(_make_trial(cid, "fannkuchredux", lang, bkd, prof, "strict-algo", kind="compile", phase="cold-build", block=blk, rnd=0, wall_ms=c_ms, rss_kib=rss))
                    rows.append(_make_trial(cid, "fannkuchredux", lang, bkd, prof, "strict-algo", kind="runtime", phase="exec", block=blk, rnd=0, wall_ms=r_ms, rss_kib=rss))

            cdir = _write_campaign(
                root,
                "baremetal-x64",
                "camp-01",
                {"slug": "baremetal-x64", "arch": "x86_64", "env_class": "baremetal", "governor": "performance"},
                rows,
                meta,
            )
            summary = stats.summarize_campaign(cdir, bootstrap_iters=500)
            self.assertTrue((cdir / "summary.json").is_file())

            # Check scale_funcs alpha == 1.5
            sf_fit = summary["scale_funcs_fit"]["disp:native:opt:strict-algo:cold-build"]
            self.assertAlmostEqual(sf_fit["alpha"], 1.5, places=3)
            self.assertAlmostEqual(sf_fit["r2"], 1.0, places=4)
            self.assertGreater(sf_fit["us_per_func"], 0.0)
            self.assertGreater(sf_fit["loc_per_sec"], 0.0)
            self.assertAlmostEqual(sf_fit["bytes_per_func"], 64.0, places=1)

            # Check Pareto frontiers exclude dominated rust cell
            cr_ids = {p["cell_id"] for p in summary["pareto"]["compile_vs_runtime"]["fannkuchredux"]}
            self.assertEqual(
                cr_ids,
                {"fannkuchredux:c:gcc:opt:strict-algo", "fannkuchredux:disp:native:dev:strict-algo"},
            )
            gz_ids = {p["cell_id"] for p in summary["pareto"]["runtime_vs_gz"]["fannkuchredux"]}
            self.assertEqual(
                gz_ids,
                {"fannkuchredux:c:gcc:opt:strict-algo", "fannkuchredux:disp:native:dev:strict-algo"},
            )
            rss_ids = {p["cell_id"] for p in summary["pareto"]["runtime_vs_rss"]["fannkuchredux"]}
            self.assertEqual(rss_ids, {"fannkuchredux:c:gcc:opt:strict-algo"})

            # Check geomean ratios vs baseline c:gcc:opt
            self.assertAlmostEqual(summary["geomean_by_config"]["c:gcc:opt:strict-algo"]["geomean_ratio"], 1.0, places=3)
            self.assertAlmostEqual(summary["geomean_by_config"]["disp:native:dev:strict-algo"]["geomean_ratio"], 2.5, places=2)


class TestAggregate(unittest.TestCase):
    def test_multi_machine_dynamics_and_html_report(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            runs_dir = Path(td) / "runs"
            out_dir = runs_dir / "merged"
            status_json = Path(td) / "status.json"
            suite_json = Path(td) / "status-suite.json"

            rng = random.Random(123)
            tasks = ["fannkuchredux", "nbody"]
            meta = {}
            for t in tasks:
                for cfg in ("c:gcc:dev", "c:gcc:opt", "c:gcc:max", "disp:native:opt"):
                    meta[f"{t}:{cfg}:strict-algo"] = {
                        "gz_bytes": 420,
                        "loc": 90,
                        "binary_bytes": 24576,
                        "stripped_bytes": 16384,
                        "verified": True,
                    }

            def gen_shard(
                slug: str,
                arch: str,
                env_class: str,
                jitter_pct: float,
                disp_mult: float,
                c_max_mult: float = 0.80,
                include_noisy_only_cell: bool = False,
                noisy_only_mult: float = 1.0,
            ) -> None:
                rows: list[dict] = []
                for t_idx, t in enumerate(tasks):
                    base_ms = 20.0 if t == "fannkuchredux" else 40.0
                    # (lang, backend, profile, compile_ms, run_mult)
                    cfgs = [
                        ("c", "gcc", "dev", 40.0, 2.0),
                        ("c", "gcc", "opt", 120.0, 1.0),
                        ("c", "gcc", "max", 340.0, c_max_mult),
                        ("disp", "native", "opt", 65.0, disp_mult),
                    ]
                    if include_noisy_only_cell and t == "fannkuchredux":
                        cfgs.append(("py", "cpython", "opt", 10.0, noisy_only_mult))
                        meta["fannkuchredux:py:cpython:opt:strict-algo"] = {
                            "gz_bytes": 250,
                            "loc": 50,
                            "verified": True,
                        }
                    for blk in range(6):
                        for rnd in range(4):
                            for lang, bkd, prof, c_ms, r_mult in cfgs:
                                cid = f"{t}:{lang}:{bkd}:{prof}:strict-algo"
                                noise = max(0.3, 1.0 + rng.gauss(0.0, jitter_pct))
                                r_ms = base_ms * r_mult * noise
                                rows.append(
                                    _make_trial(cid, t, lang, bkd, prof, "strict-algo", kind="runtime", phase="exec", block=blk, rnd=rnd, wall_ms=r_ms)
                                )
                                if rnd == 0:
                                    rows.append(
                                        _make_trial(cid, t, lang, bkd, prof, "strict-algo", kind="compile", phase="cold-build", block=blk, rnd=0, wall_ms=c_ms * max(0.5, 1.0 + rng.gauss(0.0, jitter_pct / 2.0)))
                                    )
                            # A/A control twin on c:gcc:opt
                            aa_cid = f"{t}:c:gcc:opt:strict-algo"
                            aa_noise = max(0.3, 1.0 + rng.gauss(0.0, jitter_pct))
                            rows.append(
                                _make_trial(aa_cid, t, "c", "gcc", "opt", "strict-algo", kind="runtime", phase="exec", block=blk, rnd=rnd, wall_ms=base_ms * aa_noise, is_aa_twin=True)
                            )
                # Add scale_funcs points across machines
                for n_val in (64, 256, 512):
                    sf_cid = "scale_funcs:c:gcc:dev:strict-algo"
                    meta[sf_cid] = {"loc": n_val * 10, "binary_bytes": n_val * 80, "gz_bytes": 1000, "verified": True}
                    for blk in range(2):
                        rows.append(
                            _make_trial(sf_cid, "scale_funcs", "c", "gcc", "dev", "strict-algo", kind="compile", phase="cold-build", scale_n=n_val, block=blk, rnd=0, wall_ms=0.2 * (n_val**1.15))
                        )
                _write_campaign(
                    runs_dir,
                    slug,
                    f"camp-{slug}",
                    {"slug": slug, "arch": arch, "env_class": env_class, "governor": "performance" if env_class == "baremetal" else "schedutil"},
                    rows,
                    meta,
                )

            # 1. Clean baremetal x86_64: disp is 1.15x of c:gcc:opt
            gen_shard("baremetal-x64", "x86_64", "baremetal", jitter_pct=0.005, disp_mult=1.15, include_noisy_only_cell=True, noisy_only_mult=1.50)
            # 2. Noisy CI VM x86_64: huge jitter (28%), py overlaps baremetal CI despite 20% point shift
            gen_shard("github-ci-x86_64", "x86_64", "ci-vm", jitter_pct=0.28, disp_mult=1.18, include_noisy_only_cell=True, noisy_only_mult=1.78)
            # 3. Clean aarch64 node: disp shifts to 1.85x (arch-sensitive!), while c:gcc:max stays 0.80x (invariant!)
            gen_shard("arm64-node", "aarch64", "arm64-baremetal", jitter_pct=0.005, disp_mult=1.85)

            merged = aggregate.aggregate_runs(
                runs_dir,
                out_dir,
                bootstrap_iters=600,
                export_status_json=status_json,
                export_status_suite=suite_json,
            )
            self.assertEqual(merged["n_machines"], 3)
            self.assertTrue((out_dir / "merged.json").is_file())
            self.assertTrue((out_dir / "report.html").is_file())
            self.assertTrue(status_json.is_file())
            self.assertTrue(suite_json.is_file())

            # Noise scorecard checks
            by_slug = {m["slug"]: m for m in merged["machine_scorecard"]}
            self.assertEqual(by_slug["baremetal-x64"]["noise_verdict"], "CLEAN")
            self.assertEqual(by_slug["arm64-node"]["noise_verdict"], "CLEAN")
            self.assertEqual(by_slug["github-ci-x86_64"]["noise_verdict"], "NOISY")

            # Rank correlation matrix exists and x64 vs arm64 is positively correlated
            rm = merged["rank_correlation_matrix"]["pairs"]
            self.assertGreater(rm["baremetal-x64"]["arm64-node"]["spearman_rho"], 0.7)
            self.assertGreater(rm["baremetal-x64"]["arm64-node"]["kendall_tau"], 0.5)

            # Invariance analysis: disp:native:opt is arch-sensitive (1.15x vs 1.85x),
            # c:gcc:opt baseline is machine-invariant (1.00x everywhere),
            # and py:cpython:opt on baremetal vs noisy CI VM is noise-dominated!
            inv_by_id = {x["cell_id"]: x for x in merged["invariance_analysis"]}
            self.assertEqual(inv_by_id["fannkuchredux:disp:native:opt:strict-algo"]["classification"], "arch-sensitive")
            self.assertTrue(inv_by_id["fannkuchredux:disp:native:opt:strict-algo"]["differs_by_arch"])
            self.assertEqual(inv_by_id["fannkuchredux:c:gcc:opt:strict-algo"]["classification"], "machine-invariant")
            self.assertEqual(inv_by_id["fannkuchredux:py:cpython:opt:strict-algo"]["classification"], "noise-dominated")

            # Break-even table: on baremetal-x64 fannkuchredux c:gcc dev->max:
            # dc = 340 - 40 = 300ms, dr = 40 - 16 = 24ms -> ~12.5 runs
            be = [
                b
                for b in merged["breakeven_table"]
                if b["machine"] == "baremetal-x64" and b["task"] == "fannkuchredux" and b["lang"] == "c"
            ]
            self.assertEqual(len(be), 1)
            self.assertEqual(be[0]["status"], "pays_off")
            self.assertAlmostEqual(be[0]["breakeven_runs"], 12.5, delta=1.5)

            # HTML report: standalone (no external CDN URLs), contains SVG charts and machine slugs
            html_text = (out_dir / "report.html").read_text()
            self.assertIn("<svg", html_text)
            self.assertIn("baremetal-x64", html_text)
            self.assertIn("arm64-node", html_text)
            self.assertIn("github-ci-x86_64", html_text)
            self.assertIn("Ambiguity", html_text)
            self.assertNotRegex(html_text, r'(?:src|href)\s*=\s*["\']https?://')

            # Status bridge JSON schema check
            bridge = json.loads(status_json.read_text())
            self.assertEqual(bridge["schema"], "bench-suite-status-bridge-v1")
            self.assertTrue(any(r["key"] == "fannkuchredux" and "ratioVsC" in r for r in bridge["records"]))

            # Compact /status/ suite JSON check (including strict anonymization & nShared)
            suite_text = suite_json.read_text()
            suite_data = json.loads(suite_text)
            self.assertEqual(suite_data["schema"], "bench-suite-status-v1")
            self.assertIn("workload", suite_data)
            self.assertEqual(suite_data["nMachines"], 3)
            self.assertGreaterEqual(len(suite_data["runtimeMatrix"]), 2)
            self.assertGreaterEqual(len(suite_data["pareto"]), 2)
            self.assertGreaterEqual(len(suite_data["machineScorecard"]), 3)
            self.assertTrue(all("hostname" not in m for m in suite_data["machineScorecard"]))
            self.assertGreaterEqual(len(suite_data["rankCorrelations"]), 3)
            self.assertTrue(all(isinstance(rc["nShared"], int) and rc["nShared"] > 0 for rc in suite_data["rankCorrelations"]))

    def test_status_suite_privacy_paired_ratios_and_gating(self) -> None:
        # 1. Strict host anonymization: arbitrary arm64-*/baremetal-*/ci-* slugs must NOT pass through.
        labels = aggregate._public_machine_labels(
            [
                {"slug": "arm64-secret-host", "arch": "aarch64", "env_class": "arm64-baremetal"},
                {"slug": "baremetal-my-laptop", "arch": "x86_64", "env_class": "baremetal"},
                {"slug": "ci-private-box", "arch": "x86_64", "env_class": "baremetal"},
                {"slug": "github-ci-x86_64", "arch": "x86_64", "env_class": "ci-vm"},
            ]
        )
        self.assertEqual(labels["github-ci-x86_64"], "github-ci-x86_64")
        self.assertEqual(len(set(labels.values())), 4)
        joined = " ".join(labels.values())
        for leaked in ("secret-host", "my-laptop", "private-box"):
            self.assertNotIn(leaked, joined)

        # 2. Same-campaign paired ratio integrity, failed-cell exclusion, partial Pareto guard, PMU coverage gating.
        merged_stub = {
            "generated_at": "2026-12-27T00:00:00+00:00",
            "n_machines": 1,
            "n_campaigns": 2,
            "campaigns": [
                {"machine_slug": "arm64-secret-host", "campaign_id": "c1", "n_raw_rows": 20, "git_rev": "a" * 40},
                {"machine_slug": "arm64-secret-host", "campaign_id": "c2", "n_raw_rows": 20, "git_rev": "a" * 40},
            ],
            "machine_scorecard": [
                {
                    "slug": "arm64-secret-host",
                    "hostname": "secret-box.local",
                    "arch": "x86_64",
                    "cpu_model": "TestCPU",
                    "env_class": "baremetal",
                    "aa_half_width_pct": 0.2,
                    "noise_verdict": "CLEAN",
                    "median_intra_cv": 0.01,
                    "pmu_hw_ok": True,
                    "ambiguity_flag_counts": {"pmu-multiplexed": 2},
                    "campaigns": 2,
                }
            ],
            "rank_correlation_matrix": {"pairs": {}},
            "cells": [
                # Campaign 2 GCC anchor spiked to 50 ms on t1; Disp ran in Campaign 1 paired against 10 ms GCC (ratio=2.0).
                {
                    "machine": "arm64-secret-host", "campaign_id": "c2", "task": "t1", "lang": "c", "backend": "gcc",
                    "profile": "opt", "track": "strict-algo", "kind": "runtime", "phase": "exec", "workload": "bench",
                    "verified": True, "median_ms": 50.0, "ratio": 1.0, "peak_rss_mb": 2.0,
                    "gcc_opt_comparison": {"baseline_cell_id": "t1:c:gcc:opt:strict-algo", "baseline_ms": 50.0, "ratio": 1.0, "ratio_ci95": [1.0, 1.0], "pmu": {}, "pmu_coverage": None},
                },
                {
                    "machine": "arm64-secret-host", "campaign_id": "c2", "task": "t2", "lang": "c", "backend": "gcc",
                    "profile": "opt", "track": "strict-algo", "kind": "runtime", "phase": "exec", "workload": "bench",
                    "verified": True, "median_ms": 10.0, "ratio": 1.0, "peak_rss_mb": 2.0,
                    "gcc_opt_comparison": {"baseline_cell_id": "t2:c:gcc:opt:strict-algo", "baseline_ms": 10.0, "ratio": 1.0, "ratio_ci95": [1.0, 1.0], "pmu": {}, "pmu_coverage": None},
                },
                {
                    "machine": "arm64-secret-host", "campaign_id": "c1", "task": "t1", "lang": "disp", "backend": "disp",
                    "profile": "opt", "track": "strict-algo", "kind": "runtime", "phase": "exec", "workload": "bench",
                    "verified": True, "median_ms": 20.0, "ratio": 2.0, "ratio_ci95": [1.9, 2.1], "peak_rss_mb": 1.5,
                    "gcc_opt_comparison": {
                        "baseline_cell_id": "t1:c:gcc:opt:strict-algo",
                        "baseline_ms": 10.0,
                        "ratio": 2.0,
                        "ratio_ci95": [1.9, 2.1],
                        "pmu": {"instructions": 1e6, "cycles": 5e5, "ipc": 2.0, "cache_mpki": 1.0},
                        "pmu_coverage": 0.40,
                    },
                    "pmu_medians": {"instructions": 2e6, "cycles": 8e5, "ipc": 2.5, "cache_mpki": 0.5, "branch_miss_rate_pct": 0.2},
                    "ambiguity": {"pmu_min_coverage": 0.95, "dominant_source": "balanced"},
                },
                # Partial-task fast Zig cell (only t1 of 2 tasks) must NOT become Pareto-optimal!
                {
                    "machine": "arm64-secret-host", "campaign_id": "c2", "task": "t1", "lang": "zig", "backend": "zig",
                    "profile": "opt", "track": "strict-algo", "kind": "runtime", "phase": "exec", "workload": "bench",
                    "verified": True, "median_ms": 25.0, "ratio": 0.5, "peak_rss_mb": 1.0,
                    "gcc_opt_comparison": {"baseline_cell_id": "t1:c:gcc:opt:strict-algo", "baseline_ms": 50.0, "ratio": 0.5, "ratio_ci95": [0.45, 0.55], "pmu": {}, "pmu_coverage": None},
                },
                {
                    "machine": "arm64-secret-host", "campaign_id": "c2", "task": "t1", "lang": "zig", "backend": "zig",
                    "profile": "opt", "track": "strict-algo", "kind": "compile", "phase": "cold-build", "workload": "bench",
                    "verified": True, "median_ms": 5.0,
                    "gcc_opt_compile_comparison": {"baseline_cell_id": "t1:c:gcc:opt:strict-algo", "baseline_ms": 50.0, "ratio": 0.1},
                },
                # Failed verification cell must be excluded completely.
                {
                    "machine": "arm64-secret-host", "campaign_id": "c1", "task": "t2", "lang": "disp", "backend": "disp",
                    "profile": "opt", "track": "strict-algo", "kind": "runtime", "phase": "exec", "workload": "bench",
                    "verified": False, "median_ms": 0.1, "ratio": 0.01, "peak_rss_mb": 1.0,
                },
            ],
        }
        out = aggregate.build_status_suite_summary(merged_stub)
        blob = json.dumps(out)
        self.assertNotIn("secret-host", blob)
        self.assertNotIn("secret-box", blob)
        self.assertEqual(out["workload"], "bench")
        t1_row = next(r for r in out["runtimeMatrix"] if r["task"] == "t1")
        t2_row = next(r for r in out["runtimeMatrix"] if r["task"] == "t2")
        # Disp keeps paired ratio 2.0 (NOT cross-campaign 20/50 = 0.4), and failed t2 is excluded!
        self.assertEqual(t1_row["cells"]["disp"]["ratio"], 2.0)
        self.assertNotIn("disp", t2_row["cells"])
        # PMU takes min(disp=0.95, gcc=0.40) = 0.40 -> pmuReliable=False and paired GCC ms=10.0!
        pmu_t1 = out["pmuDispVsGcc"][0]
        self.assertEqual(pmu_t1["gccMs"], 10.0)
        self.assertEqual(pmu_t1["timeRatio"], 2.0)
        self.assertEqual(pmu_t1["pmuCoverage"], 0.4)
        self.assertFalse(pmu_t1["pmuReliable"])
        self.assertNotIn("insRatio", pmu_t1)
        self.assertNotIn("insRatio", t1_row["cells"]["disp"])
        self.assertEqual(t1_row["cells"]["disp"]["insM"], 2)
        # Partial-task Zig (1 of 2 tasks) must NOT be Pareto-optimal.
        zig_pt = next(p for p in out["pareto"] if p["id"] == "zig:opt")
        self.assertEqual(zig_pt["nTasks"], 1)
        self.assertFalse(zig_pt["isParetoOptimal"])

    def test_status_suite_end_to_end_gcc_anchor_and_workload_isolation(self) -> None:
        # Run through actual stats.summarize_campaign + aggregate.aggregate_runs:
        # 1. Later Rust-only campaign (fallback baseline rust:rustc:opt, NOT gcc:opt) must NOT yield ratio=1.0 as GCC -O2.
        # 2. Failed-GCC campaign must reject Disp ratio and omit Disp PMU row.
        # 3. Later smoke campaign on same machine must NOT clobber earlier bench cells.
        # 4. Separate smoke-only host must NOT appear in bench-workload rankCorrelations.
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            runs_dir = root / "runs"
            out_dir = root / "merged"
            suite_json = out_dir / "status-suite.json"

            # Campaign 1 (bench): verified GCC + Disp on host-a (t1 & t2).
            rows_bench = []
            meta_bench = {}
            for t, g_ms, d_ms in (("fannkuchredux", 10.0, 20.0), ("nbody", 5.0, 15.0)):
                gc_id = f"{t}:c:gcc:opt:strict-algo"
                dp_id = f"{t}:disp:disp:opt:strict-algo"
                meta_bench[gc_id] = {"verified": True, "gz_bytes": 200, "loc": 40}
                meta_bench[dp_id] = {"verified": True, "gz_bytes": 200, "loc": 40}
                for blk in range(2):
                    for rnd in range(2):
                        rows_bench.append(_make_trial(gc_id, t, "c", "gcc", "opt", "strict-algo", block=blk, rnd=rnd, wall_ms=g_ms))
                        rows_bench.append(_make_trial(dp_id, t, "disp", "disp", "opt", "strict-algo", block=blk, rnd=rnd, wall_ms=d_ms))
            _write_campaign(
                runs_dir, "host-a", "20261227T010000Z-bench",
                {"slug": "host-a", "arch": "x86_64", "env_class": "baremetal"},
                rows_bench, meta_bench, recorded_at="2026-12-27T01:00:00Z", workload="bench",
            )

            # Campaign 2 (later smoke on host-a): must NOT hide bench cells!
            rows_smoke_a = [
                _make_trial("fannkuchredux:c:gcc:opt:strict-algo", "fannkuchredux", "c", "gcc", "opt", "strict-algo", block=b, rnd=0, wall_ms=1.0)
                for b in range(2)
            ]
            _write_campaign(
                runs_dir, "host-a", "20261227T020000Z-smoke",
                {"slug": "host-a", "arch": "x86_64", "env_class": "baremetal"},
                rows_smoke_a, {"fannkuchredux:c:gcc:opt:strict-algo": {"verified": True}},
                recorded_at="2026-12-27T02:00:00Z", workload="smoke",
            )

            # Campaign 3 (Rust-only bench on host-a): fallback baseline is rustc:opt, NOT gcc:opt!
            rows_rust_only = [
                _make_trial("fannkuchredux:rust:rustc:opt:strict-algo", "fannkuchredux", "rust", "rustc", "opt", "strict-algo", block=b, rnd=r, wall_ms=30.0)
                for b in range(2) for r in range(2)
            ]
            _write_campaign(
                runs_dir, "host-a", "20261227T030000Z-rustonly",
                {"slug": "host-a", "arch": "x86_64", "env_class": "baremetal"},
                rows_rust_only, {"fannkuchredux:rust:rustc:opt:strict-algo": {"verified": True}},
                recorded_at="2026-12-27T03:00:00Z", workload="bench",
            )

            # Campaign 4 (failed GCC anchor on host-a for binarytrees): Disp paired vs failed GCC must be dropped.
            rows_bad_gcc = []
            for b in range(2):
                rows_bad_gcc.append(_make_trial("binarytrees:c:gcc:opt:strict-algo", "binarytrees", "c", "gcc", "opt", "strict-algo", block=b, rnd=0, wall_ms=10.0))
                rows_bad_gcc.append(_make_trial("binarytrees:disp:disp:opt:strict-algo", "binarytrees", "disp", "disp", "opt", "strict-algo", block=b, rnd=0, wall_ms=5.0))
            _write_campaign(
                runs_dir, "host-a", "20261227T040000Z-badgcc",
                {"slug": "host-a", "arch": "x86_64", "env_class": "baremetal"},
                rows_bad_gcc,
                {
                    "binarytrees:c:gcc:opt:strict-algo": {"verified": False},
                    "binarytrees:disp:disp:opt:strict-algo": {"verified": True},
                },
                recorded_at="2026-12-27T04:00:00Z", workload="bench",
            )

            # Campaign 5 (smoke-only CI host): must NOT produce cross-workload rankCorrelations with bench host-a.
            rows_ci = []
            for t in ("fannkuchredux", "nbody"):
                gc_id = f"{t}:c:gcc:opt:strict-algo"
                for b in range(2):
                    rows_ci.append(_make_trial(gc_id, t, "c", "gcc", "opt", "strict-algo", block=b, rnd=0, wall_ms=1.0))
            _write_campaign(
                runs_dir, "github-ci-x86_64", "20261227T050000Z-smoke",
                {"slug": "github-ci-x86_64", "arch": "x86_64", "env_class": "ci-vm"},
                rows_ci,
                {f"{t}:c:gcc:opt:strict-algo": {"verified": True} for t in ("fannkuchredux", "nbody")},
                recorded_at="2026-12-27T05:00:00Z", workload="smoke",
            )

            aggregate.aggregate_runs(runs_dir, out_dir, bootstrap_iters=200, export_status_suite=suite_json)
            sd = json.loads(suite_json.read_text())
            self.assertEqual(sd["workload"], "bench")
            self.assertTrue(sd["latestRecordedAt"])
            by_task = {r["task"]: r for r in sd["runtimeMatrix"]}
            # Later smoke did NOT overwrite bench GCC (10.0 ms, not 1.0 ms).
            self.assertAlmostEqual(by_task["fannkuchredux"]["gccMs"], 10.0, delta=0.1)
            self.assertAlmostEqual(by_task["fannkuchredux"]["cells"]["disp"]["ratio"], 2.0, delta=0.05)
            # Rust-only campaign (non-GCC baseline) has ratio=None (NOT 1.0!) and does NOT enter pareto!
            self.assertIsNone(by_task["fannkuchredux"]["cells"]["rustc"]["ratio"])
            self.assertFalse(any(p["backend"] == "rustc" for p in sd["pareto"]))
            # Failed GCC anchor for binarytrees -> Disp ratio is None and no PMU row for binarytrees!
            self.assertIsNone(by_task["binarytrees"]["cells"]["disp"]["ratio"])
            self.assertFalse(any(r["task"] == "binarytrees" for r in sd["pmuDispVsGcc"]))
            # Smoke-only CI host does NOT correlate against bench host-a!
            self.assertEqual(sd["rankCorrelations"], [])

            # Campaign 6 (explicit --baseline zig:zig:opt with GCC present in same campaign):
            # Zig must NOT leak ratio=1.000x as GCC -O2, and GCC itself must keep ratioCi95=[1.0, 1.0] (never vs Zig!).
            rows_alt = []
            for b in range(2):
                for r in range(2):
                    rows_alt.append(_make_trial("nbody:c:gcc:opt:strict-algo", "nbody", "c", "gcc", "opt", "strict-algo", block=b, rnd=r, wall_ms=14.0))
                    rows_alt.append(_make_trial("nbody:zig:zig:opt:strict-algo", "nbody", "zig", "zig", "opt", "strict-algo", block=b, rnd=r, wall_ms=8.0))
            alt_dir = _write_campaign(
                runs_dir, "host-a", "20261227T060000Z-zigbase",
                {"slug": "host-a", "arch": "x86_64", "env_class": "baremetal"},
                rows_alt,
                {
                    "nbody:c:gcc:opt:strict-algo": {"verified": True},
                    "nbody:zig:zig:opt:strict-algo": {"verified": True},
                },
                recorded_at="20261227T06:00:00Z", workload="bench",
            )
            stats.summarize_campaign(alt_dir, bootstrap_iters=200, baseline_pref=("zig:zig:opt",))
            aggregate.aggregate_runs(runs_dir, out_dir, bootstrap_iters=200, export_status_suite=suite_json)
            sd2 = json.loads(suite_json.read_text())
            nb_cells = {r["task"]: r["cells"] for r in sd2["runtimeMatrix"]}["nbody"]
            self.assertIsNone(nb_cells["zig"]["ratio"])
            self.assertIsNone(nb_cells["zig"]["ratioCi95"])
            self.assertEqual(nb_cells["gcc"]["ratio"], 1.0)
            self.assertEqual(nb_cells["gcc"]["ratioCi95"], [1.0, 1.0])
            self.assertFalse(any(p["backend"] == "zig" for p in sd2["pareto"]))

    def test_check_suite_upgrade_guard(self) -> None:
        base = {
            "schema": "bench-suite-status-v1",
            "workload": "bench",
            "latestRecordedAt": "2026-12-28T03:45:40Z",
            "nMachines": 3,
            "coverage": {"tasks": [{"id": "t1"}], "backends": [{"id": "gcc"}, {"id": "disp"}]},
            "machineScorecard": [{"machine": "baremetal-x86_64"}],
            "pareto": [{"id": "gcc:opt", "geomeanRatio": 1.0}, {"id": "disp:opt", "geomeanRatio": 2.5}],
            "runtimeMatrix": [
                {"task": "t1", "cells": {"gcc": {"ratio": 1.0}, "disp": {"ratio": 2.5}}}
            ],
            "pmuDispVsGcc": [{"task": "t1"}],
            "crossArch": {"machines": ["m1", "m2"], "rows": [{"task": "t1", "ratios": {"m1": 1.0, "m2": 0.9}}]},
            "rankCorrelations": [{"a": "m1", "b": "m2", "nShared": 10, "spearmanRho": 0.95, "kendallTau": 0.85}],
            "scaleFuncs": {"sizes": [32, 128], "rows": [{"backend": "gcc", "profile": "opt", "sizes": {"32": {"coldMs": 50.0}}}]},
        }
        ok, reasons = aggregate.check_suite_upgrade(base, base)
        self.assertTrue(ok, reasons)

        # Reject each downgrade vector explicitly.
        import copy
        cases = [
            ("workload", lambda d: d.__setitem__("workload", "smoke")),
            ("stale", lambda d: d.__setitem__("latestRecordedAt", "2026-01-01T00:00:00Z")),
            ("disp_ratio", lambda d: d["runtimeMatrix"][0]["cells"]["disp"].__setitem__("ratio", None)),
            ("pareto", lambda d: d.__setitem__("pareto", [d["pareto"][0]])),
            ("pmu", lambda d: d.__setitem__("pmuDispVsGcc", [])),
            ("crossArch", lambda d: d["crossArch"].__setitem__("rows", [])),
            ("rankCorrelations", lambda d: d.__setitem__("rankCorrelations", [])),
            ("scaleFuncs", lambda d: d["scaleFuncs"].__setitem__("rows", [])),
        ]
        for name, mutate in cases:
            cand = copy.deepcopy(base)
            mutate(cand)
            ok_c, reasons_c = aggregate.check_suite_upgrade(cand, base)
            self.assertFalse(ok_c, f"expected {name} downgrade to be rejected")
            self.assertTrue(reasons_c)

        # CLI --check-upgrade exit code parity (0 on accept, 1 on reject).
        with tempfile.TemporaryDirectory() as td:
            p_cur = Path(td) / "cur.json"
            p_ok = Path(td) / "ok.json"
            p_bad = Path(td) / "bad.json"
            p_cur.write_text(json.dumps(base))
            p_ok.write_text(json.dumps(base))
            bad = copy.deepcopy(base)
            bad["scaleFuncs"]["rows"] = []
            p_bad.write_text(json.dumps(bad))
            self.assertEqual(aggregate.main(["--check-upgrade", str(p_ok), str(p_cur)]), 0)
            self.assertEqual(aggregate.main(["--check-upgrade", str(p_bad), str(p_cur)]), 1)


class TestVerify(unittest.TestCase):
    def test_strip_comments_and_static_policy(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            lang = schema.LangSpec(
                id="rust",
                label="Rust",
                family="systems",
                safety_tier=3,
                runtime_kind="aot",
                source_extensions=[".rs"],
                nix_shell="rust",
                root_dir=root,
                stress_emitter=None,
                policy=schema.PolicySpec(
                    strict_algo_ban=[r"\bunsafe\b", r"asm!", r"std::arch"],
                    idiomatic_safe_ban=[r"\bunsafe\b", r"asm!"],
                    allowed_shared_libs_strict=[r"libc\.so", r"libm\.so"],
                ),
                backends={},
            )

            # Clean source with banned words ONLY inside // and /* */ comments -> MUST PASS
            clean_src = root / "clean.rs"
            clean_src.write_text(
                "// Do NOT use unsafe or asm! here\n"
                "/* multi-line\n unsafe { std::arch::x86_64 } \n*/\n"
                "fn main() { println!(\"hello\"); }\n"
            )
            clean_impl = schema.ImplSpec("rust", "helloworld", "strict-algo", root, clean_src, [clean_src], badges=[])
            self.assertEqual(verify.check_static_policy(lang, clean_impl), [])

            # Planted unsafe -> MUST FAIL
            bad_src = root / "bad.rs"
            bad_src.write_text("fn main() {\n  unsafe { std::hint::unreachable_unchecked(); }\n}\n")
            bad_impl = schema.ImplSpec("rust", "helloworld", "strict-algo", root, bad_src, [bad_src], badges=[])
            errs = verify.check_static_policy(lang, bad_impl)
            self.assertTrue(any("unsafe" in e for e in errs))

            # Forbidden badges on strict-algo and idiomatic-safe -> MUST FAIL
            badged_impl = schema.ImplSpec("rust", "helloworld", "idiomatic-safe", root, clean_src, [clean_src], badges=["simd"])
            b_errs = verify.check_static_policy(lang, badged_impl)
            self.assertTrue(any("badges" in e for e in b_errs))

            # Unsafe profile on safe track -> MUST FAIL
            unsafe_prof = schema.ProfileSpec(name="unsafe", kind="compile", unsafe=True)
            p_errs = verify.check_static_policy(lang, clean_impl, unsafe_prof)
            self.assertTrue(any("unsafe" in e for e in p_errs))

            # C #include <immintrin.h> must NOT be stripped as a '#' comment!
            c_lang = schema.LangSpec(
                id="c",
                label="C",
                family="systems",
                safety_tier=0,
                runtime_kind="aot",
                source_extensions=[".c"],
                nix_shell="c",
                root_dir=root,
                stress_emitter=None,
                policy=schema.PolicySpec(strict_algo_ban=[r"immintrin", r"__asm__"]),
                backends={},
            )
            c_src = root / "simd.c"
            c_src.write_text("#include <immintrin.h>\nint main(void) { return 0; }\n")
            c_impl = schema.ImplSpec("c", "nbody", "strict-algo", root, c_src, [c_src], badges=[])
            c_errs = verify.check_static_policy(c_lang, c_impl)
            self.assertTrue(any("immintrin" in e for e in c_errs))

    def test_readelf_and_strace_and_compare_output(self) -> None:
        sample_readelf = (
            " 0x0000000000000001 (NEEDED)             Shared library: [libc.so.6]\n"
            " 0x0000000000000001 (NEEDED)             Shared library: [libgmp.so.10]\n"
        )
        self.assertEqual(verify.parse_readelf_needed(sample_readelf), ["libc.so.6", "libgmp.so.10"])

        clean_trace = (
            '1234 execve("./bin", ["./bin", "7"], 0x7fff) = 0\n'
            "1234 +++ exited with 0 +++\n"
        )
        cnt, viols = verify.analyze_strace_log(clean_trace)
        self.assertEqual(cnt, 1)
        self.assertEqual(viols, [])

        cheat_trace = (
            '1234 execve("./bin", ["./bin", "7"], 0x7fff) = 0\n'
            '1235 execve("/bin/sh", ["sh", "-c", "python oracle.py"], 0x7fff) = 0\n'
            '1235 socket(AF_INET, SOCK_STREAM, IPPROTO_TCP) = 3\n'
        )
        cnt2, viols2 = verify.analyze_strace_log(cheat_trace)
        self.assertEqual(cnt2, 2)
        self.assertEqual(len(viols2), 2)

        # BEAM beam.smp -> exact sibling erl_child_setup is allowed once; any
        # mismatched path, untrusted prefix, or 3rd execve is rejected.
        erts_bin = "/nix/store/0123456789abcdef-erlang-29.2.1/lib/erlang/erts-16.2.1/bin"
        beam_ok = (
            f'1234 execve("{erts_bin}/beam.smp", ["beam.smp", "-S", "1"], 0x7fff) = 0\n'
            f'[pid 1235] execve("{erts_bin}/erl_child_setup", ["erl_child_setup"], 0x7fff) = 0\n'
        )
        b_cnt, b_viols = verify.analyze_strace_log(beam_ok)
        self.assertEqual(b_cnt, 2)
        self.assertEqual(b_viols, [])

        beam_other_dir = (
            f'1234 execve("{erts_bin}/beam.smp", ["beam.smp"], 0x7fff) = 0\n'
            '[pid 1235] execve("/nix/store/ffffffffffffffff-erlang-29.2.1/lib/erlang/erts-16.2.1/bin/erl_child_setup", ["erl_child_setup"], 0x7fff) = 0\n'
        )
        _, b_bad_dir = verify.analyze_strace_log(beam_other_dir)
        self.assertEqual(len(b_bad_dir), 1)

        beam_shell = (
            f'1234 execve("{erts_bin}/beam.smp", ["beam.smp"], 0x7fff) = 0\n'
            '[pid 1235] execve("/bin/sh", ["sh", "-c", "id"], 0x7fff) = 0\n'
        )
        _, b_bad_sh = verify.analyze_strace_log(beam_shell)
        self.assertEqual(len(b_bad_sh), 1)

        beam_third = (
            beam_ok
            + f'[pid 1236] execve("{erts_bin}/erl_child_setup", ["erl_child_setup"], 0x7fff) = 0\n'
        )
        b3_cnt, b3_viols = verify.analyze_strace_log(beam_third)
        self.assertEqual(b3_cnt, 3)
        self.assertEqual(len(b3_viols), 1)

        beam_untrusted = (
            '1234 execve("/tmp/lib/erlang/erts-16.2.1/bin/beam.smp", ["beam.smp"], 0x7fff) = 0\n'
            '[pid 1235] execve("/tmp/lib/erlang/erts-16.2.1/bin/erl_child_setup", ["erl_child_setup"], 0x7fff) = 0\n'
        )
        _, b_untrusted = verify.analyze_strace_log(beam_untrusted)
        self.assertEqual(len(b_untrusted), 1)

        # Loopback HTTP tasks allow 127.0.0.1 / ::1 sockets when allow_loopback=True,
        # while still rejecting non-loopback IPs and unexpected subprocess execve.
        loopback_ok = (
            '1234 execve("./srv", ["./srv", "200"], 0x7fff) = 0\n'
            '1234 socket(AF_INET, SOCK_STREAM|SOCK_CLOEXEC, IPPROTO_TCP) = 3\n'
            '1234 connect(4, {sa_family=AF_INET, sin_port=htons(12345), sin_addr=inet_addr("127.0.0.1")}, 16) = 0\n'
        )
        _, lb_default = verify.analyze_strace_log(loopback_ok)
        self.assertEqual(len(lb_default), 2)
        _, lb_allowed = verify.analyze_strace_log(loopback_ok, allow_loopback=True)
        self.assertEqual(lb_allowed, [])

        loopback_external = (
            '1234 execve("./srv", ["./srv", "200"], 0x7fff) = 0\n'
            '1234 socket(AF_INET, SOCK_STREAM, IPPROTO_TCP) = 3\n'
            '1234 connect(3, {sa_family=AF_INET, sin_port=htons(80), sin_addr=inet_addr("93.184.216.34")}, 16) = 0\n'
        )
        _, lb_ext = verify.analyze_strace_log(loopback_external, allow_loopback=True)
        self.assertEqual(len(lb_ext), 1)

        # Float lines comparison
        ok, _ = verify.compare_output(b"-0.169075164\n-0.169087605\n", None, b"-0.169075164\n-0.1690876051\n", "float_lines", 1e-8)
        self.assertTrue(ok)
        ok_bad, _ = verify.compare_output(b"-0.169075164\n-0.170000000\n", None, b"-0.169075164\n-0.169087605\n", "float_lines", 1e-8)
        self.assertFalse(ok_bad)

    def test_end_to_end_python_impl_all_tiers(self) -> None:
        """Verify a tiny pure-Python helloworld impl through Tiers 0..4 against the real oracle."""
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            langs_dir = root / "langs"
            impls_dir = root / "impls"
            l_dir = langs_dir / "pymock"
            l_dir.mkdir(parents=True)
            (l_dir / "lang.toml").write_text(
                f"""
id = "pymock"
label = "Python Mock"
family = "scripting"
safety_tier = 1
runtime_kind = "interp"
source_extensions = [".py"]
nix_shell = "python"

[policy]
strict_algo_ban = ["subprocess", "ctypes"]

[backends.cpython]
label = "CPython"
binary = "{sys.executable}"
version_cmd = ["{sys.executable}", "--version"]
[backends.cpython.profiles.dev]
kind = "interp"
run_cmd = ["{sys.executable}", "{{src}}"]
[backends.cpython.profiles.opt]
kind = "interp"
run_cmd = ["{sys.executable}", "-O", "{{src}}"]
"""
            )
            i_dir = impls_dir / "pymock" / "helloworld" / "strict-algo"
            i_dir.mkdir(parents=True)
            (i_dir / "main.py").write_text('# comment mentioning subprocess is fine\nprint("Hello world!")\n')
            (i_dir / "impl.toml").write_text(
                'entry = "main.py"\nsources = ["main.py"]\ntracks = ["strict-algo"]\nbadges = []\n'
            )

            with (
                mock.patch.object(schema, "LANGS_DIR", langs_dir),
                mock.patch.object(schema, "IMPLS_DIR", impls_dir),
            ):
                rep = verify.run_verification(
                    langs=["pymock"],
                    tasks=["helloworld"],
                    tracks=["strict-algo"],
                    tiers={0, 1, 2, 3, 4},
                    fuzz_count=3,
                )
                self.assertTrue(rep["all_passed"], verify.format_report(rep))
                self.assertEqual(len(rep["results"]), 1)
                self.assertEqual(len(rep["tier4_profile_equiv"]), 1)

                # Also exercise swarm.run_gate ACCEPT verdict
                accepted, _, summary_txt = swarm.run_gate("pymock", tasks=["helloworld"], tracks=["strict-algo"], fuzz_count=3)
                self.assertTrue(accepted, summary_txt)
                self.assertIn("ACCEPT", summary_txt)

    def test_scale_funcs_emitter_verification(self) -> None:
        """Verify stress_emitter.py across edit=none, leaf, shared, and bad (must fail compile)."""
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            l_dir = root / "pyscale"
            l_dir.mkdir()
            emitter = l_dir / "stress_emitter.py"
            emitter.write_text(
                '''#!/usr/bin/env python
import argparse, json
from pathlib import Path

ap = argparse.ArgumentParser()
ap.add_argument("--funcs", type=int, required=True)
ap.add_argument("--modules", type=int, required=True)
ap.add_argument("--out-dir", type=Path, required=True)
ap.add_argument("--edit", choices=("none", "leaf", "shared", "bad"), default="none")
args = ap.parse_args()
args.out_dir.mkdir(parents=True, exist_ok=True)
c_const = "0xBF58476D1CE4E5B9" if args.edit == "shared" else "0x9E3779B97F4A7C15"
mod0 = args.out_dir / "mod_0.py"
mod0.write_text(
    "M64 = (1 << 64) - 1\\n"
    f"def shared_mix(x, k):\\n"
    f"    a = ((x ^ (x >> 13)) + k + {c_const}) & M64\\n"
    f"    b = ((a ^ ((a << 7) & M64)) + ((k * 3 + 1) & M64)) & M64\\n"
    f"    return (b ^ (b >> 17)) & M64\\n"
)
main_p = args.out_dir / "main.py"
if args.edit == "bad":
    main_p.write_text("def broken(:\\n")
else:
    leaf_extra = 1 if args.edit == "leaf" else 0
    lines = ["import sys", "from mod_0 import shared_mix, M64"]
    for i in range(args.funcs):
        ex = leaf_extra if i == args.funcs - 1 else 0
        lines.append(f"def fn_{i}(x):")
        lines.append(f"    v0 = shared_mix(x, ({i}*17+3+{ex}) & M64)")
        lines.append(f"    v1 = ((v0 ^ (v0 >> 11)) + (({i}*31+7) & M64)) & M64")
        lines.append(f"    if (v1 & 1) == 0:")
        lines.append(f"        v2 = (((v1 + (({i}*13+5) & M64)) & M64) ^ ((v1 << 5) & M64)) & M64")
        lines.append(f"    else:")
        lines.append(f"        v2 = ((v1 ^ (({i}*29+11) & M64)) + (v1 >> 3)) & M64")
        lines.append(f"    return (v2 ^ (v2 >> 19)) & M64")
    lines.append("seed = int(sys.argv[1]) if len(sys.argv) > 1 else 1")
    lines.append("acc = seed & M64")
    for i in range(args.funcs):
        lines.append(f"acc = (fn_{i}(acc) ^ ((((acc << 1) & M64) + {i}) & M64)) & M64")
    lines.append('print(f"{acc:016x}")')
    main_p.write_text("\\n".join(lines) + "\\n")
print(json.dumps({"entry": str(main_p), "sources": [str(mod0), str(main_p)], "funcs": args.funcs, "modules": args.modules, "loc": args.funcs * 8}))
'''
            )
            (l_dir / "lang.toml").write_text(
                f"""
id = "pyscale"
label = "PyScale"
family = "scripting"
safety_tier = 1
runtime_kind = "interp"
source_extensions = [".py"]
nix_shell = "python"
stress_emitter = "stress_emitter.py"

[backends.cpython]
label = "CPython"
binary = "{sys.executable}"
[backends.cpython.profiles.dev]
kind = "compile"
build_cmd = ["{sys.executable}", "-m", "py_compile", "{{srcs}}"]
run_cmd = ["{sys.executable}", "{{src}}"]
"""
            )
            lspec = schema.load_lang(l_dir)
            bspec = lspec.backends["cpython"]
            pspec = bspec.profiles["dev"]
            scale_task = schema.load_task(schema.TASKS_DIR / "scale_funcs")
            res = verify.verify_scale_funcs_emitter(
                lspec,
                bspec,
                pspec,
                scale_task,
                scale_n=16,
                disp_bin=None,
                mem_max="1G",
                timeout_s=30,
            )
            self.assertTrue(res["passed"], str(res))
            self.assertTrue(res["edits"]["none"]["passed"])
            self.assertTrue(res["edits"]["leaf"]["passed"])
            self.assertTrue(res["edits"]["shared"]["passed"])
            self.assertTrue(res["edits"]["bad"]["passed"])

    def test_tier4_catches_cross_profile_divergence(self) -> None:
        """Tier 4 must fail if dev and opt emit different outputs (e.g., UB/miscompilation)."""
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            langs_dir = root / "langs"
            impls_dir = root / "impls"
            l_dir = langs_dir / "pyub"
            l_dir.mkdir(parents=True)
            # In Python, `-O` sets `__debug__ = False`, simulating a dev-vs-opt semantic divergence!
            (l_dir / "lang.toml").write_text(
                f"""
id = "pyub"
label = "PyUB"
family = "scripting"
safety_tier = 1
runtime_kind = "interp"
source_extensions = [".py"]
nix_shell = "python"

[backends.cpython]
label = "CPython"
binary = "{sys.executable}"
[backends.cpython.profiles.dev]
kind = "interp"
run_cmd = ["{sys.executable}", "{{src}}"]
[backends.cpython.profiles.opt]
kind = "interp"
run_cmd = ["{sys.executable}", "-O", "{{src}}"]
"""
            )
            i_dir = impls_dir / "pyub" / "helloworld" / "strict-algo"
            i_dir.mkdir(parents=True)
            (i_dir / "main.py").write_text('print("Hello world!" if __debug__ else "BUGGY OPT")\n')
            (i_dir / "impl.toml").write_text(
                'entry = "main.py"\nsources = ["main.py"]\ntracks = ["strict-algo"]\nbadges = []\n'
            )
            with (
                mock.patch.object(schema, "LANGS_DIR", langs_dir),
                mock.patch.object(schema, "IMPLS_DIR", impls_dir),
            ):
                rep = verify.run_verification(langs=["pyub"], tasks=["helloworld"], tracks=["strict-algo"], tiers={4})
                self.assertFalse(rep["all_passed"])
                t4_errs = rep["tier4_profile_equiv"][0]["errors"]
                self.assertTrue(any("cross-profile mismatch" in e for e in t4_errs), str(t4_errs))


class TestSwarm(unittest.TestCase):
    def test_prompt_bundle_zero_holdout_leakage(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            langs_dir = root / "langs"
            l_dir = langs_dir / "c"
            l_dir.mkdir(parents=True)
            (l_dir / "lang.toml").write_text(
                """
id = "c"
label = "C"
family = "systems"
safety_tier = 0
runtime_kind = "aot"
source_extensions = [".c"]
nix_shell = "c"

[policy]
strict_algo_ban = ["__asm__", "immintrin"]
allowed_shared_libs_strict = ["libc\\\\.so", "libm\\\\.so"]

[backends.gcc]
label = "GCC"
binary = "gcc"
[backends.gcc.profiles.opt]
kind = "compile"
build_cmd = ["gcc", "-O2", "{src}", "-o", "{out}"]
run_cmd = ["{out}"]
"""
            )

            # Use real nbody task whose holdouts have distinct args/hashes (1, 5, 17, 100, 500, 2500)
            # vs public args (0, 10, 1000).
            bundle = swarm.build_prompt_bundle(
                "c", "nbody", "strict-algo", langs_dir=langs_dir, tasks_dir=schema.TASKS_DIR
            )
            self.assertIn("strict-algo", bundle)
            self.assertIn("nbody", bundle)
            self.assertIn("strict_algo_ban", bundle)

            oracle = schema.TASKS_DIR / "nbody" / "oracle.py"
            pub_vecs = verify.invoke_oracle_vectors(oracle, "public")
            hold_vecs = verify.invoke_oracle_vectors(oracle, "holdout")
            pub_hashes = {v["expected_sha256"] for v in pub_vecs}

            # Every public hash MUST appear in the bundle
            for v in pub_vecs:
                self.assertIn(v["expected_sha256"], bundle)

            # ZERO holdout-only hashes or holdout descriptions may leak into the bundle!
            for hv in hold_vecs:
                if hv["expected_sha256"] not in pub_hashes:
                    self.assertNotIn(hv["expected_sha256"], bundle)
                self.assertNotIn(hv["desc"], bundle)
            self.assertNotIn("--split holdout", bundle)


class TestAmbiguityAndStorage(unittest.TestCase):
    def test_ambiguity_budget_diagnostics(self) -> None:
        cid = "nbody:c:gcc:opt:strict-algo"
        # 1. DVFS clock jitter: constant cycles & instructions, varying wall time -> dvfs-clock-jitter
        dvfs_rows = []
        for i, w_ms in enumerate((10.0, 12.5, 10.1, 13.0, 9.9, 12.8)):
            row = _make_trial(cid, "nbody", "c", "gcc", "opt", "strict-algo", block=i // 2, rnd=i % 2, wall_ms=w_ms, insns=50_000_000, cycles=40_000_000)
            row["pmu"].update({"branch_instructions": 5_000_000, "cache_references": 200_000, "pmu_min_coverage": 0.83})
            row.update({"min_flt": 100, "maj_flt": 0, "nvcsw": 1, "nivcsw": 0, "cpu_freq_before_khz": 3600000 if i % 2 == 0 else 4400000, "cpu_freq_after_khz": 4000000, "host_steal_pct": 0.0})
            dvfs_rows.append(row)
        pmu = stats._summarize_pmu(dvfs_rows)
        nd = stats.compute_noise_decomposition(dvfs_rows)
        amb = stats.compute_ambiguity_budget(dvfs_rows, "strict-algo", 11.3, nd, pmu)
        self.assertEqual(amb["dominant_source"], "dvfs-clock-jitter")
        self.assertIn("dvfs-jitter", amb["flags"])
        self.assertIn("pmu-multiplexed", amb["flags"])
        self.assertGreater(pmu["cache_mpki"], 0.0)
        self.assertGreater(pmu["branch_miss_rate_pct"], 0.0)

        # 2. Hidden threads + VM steal + major faults on strict-algo (with real wall jitter)
        ht_rows = []
        for i, w_ms in enumerate((20.0, 23.5, 19.5, 25.0, 21.0, 24.5)):
            row = _make_trial(cid, "nbody", "c", "gcc", "opt", "strict-algo", block=i, rnd=0, wall_ms=w_ms)
            row["cpu_user_us"] = int(w_ms * 1750)  # 1.75x CPU/wall on single-threaded track!
            row["cpu_sys_us"] = int(w_ms * 50)
            row.update({"min_flt": 200, "maj_flt": 2, "nvcsw": 5, "nivcsw": 4, "host_steal_pct": 3.5})
            ht_rows.append(row)
        amb_ht = stats.compute_ambiguity_budget(ht_rows, "strict-algo", 20.0, stats.compute_noise_decomposition(ht_rows), stats._summarize_pmu(ht_rows))
        self.assertTrue(amb_ht["hidden_threads_flag"])
        self.assertIn("hidden-threads", amb_ht["flags"])
        self.assertIn("vm-steal", amb_ht["flags"])
        self.assertIn("major-faults", amb_ht["flags"])
        self.assertIn("preempted", amb_ht["flags"])
        self.assertEqual(amb_ht["dominant_source"], "vm-steal")

    def test_gzipped_raw_jsonl_stats_aggregate_and_remote_import(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            src_shard = root / "incoming" / "baremetal-x64" / "camp-gz"
            src_shard.mkdir(parents=True)
            cid = "helloworld:c:gcc:opt:strict-algo"
            manifest = {
                "schema_version": 1,
                "campaign_id": "camp-gz",
                "recorded_at": "2026-12-26T12:00:00Z",
                "git_rev": "a" * 40,
                "harness_sha256": "b" * 64,
                "seed": 42,
                "machine": {"slug": "baremetal-x64", "arch": "x86_64", "env_class": "baremetal", "pmu_hw_ok": True, "pmu_reason": "ok"},
                "config": {"blocks": 2, "rounds_per_block": 2, "warmups": 1, "workload_profile": "smoke"},
                "toolchains": {},
                "cells": {cid: {"gz_bytes": 100, "loc": 5, "verified": True}},
            }
            (src_shard / "manifest.json").write_text(json.dumps(manifest))
            rows = [
                _make_trial(cid, "helloworld", "c", "gcc", "opt", "strict-algo", block=b, rnd=r, wall_ms=1.2)
                for b in range(2) for r in range(2)
            ]
            with gzip.open(src_shard / "raw.jsonl.gz", "wt", encoding="utf-8") as fh:
                for row in rows:
                    fh.write(json.dumps(row) + "\n")

            runs_dir = root / "runs"
            res = remote.import_shard_dir(src_shard, runs_dir=runs_dir)
            self.assertEqual(res["status"], "imported")
            self.assertEqual(res["rows"], 4)
            # Re-importing identical gzipped shard is idempotent
            res2 = remote.import_shard_dir(src_shard, runs_dir=runs_dir)
            self.assertEqual(res2["status"], "identical")

            merged = aggregate.aggregate_runs(runs_dir, runs_dir / "merged", bootstrap_iters=200)
            self.assertEqual(merged["n_campaigns"], 1)
            self.assertEqual(len(merged["cells"]), 1)
            self.assertIn("spawn-dominated", merged["cells"][0]["ambiguity"]["flags"])

            # Pretty summary.json over max_file_bytes compacts under compress=True and imports cleanly.
            src_big = root / "incoming" / "baremetal-x64" / "camp-compact"
            shutil.copytree(src_shard, src_big)
            big_m = json.loads((src_big / "manifest.json").read_text())
            big_m["campaign_id"] = "camp-compact"
            (src_big / "manifest.json").write_text(json.dumps(big_m))
            big_summary = {"items": [{"k": i, "v": [1, 2, 3, 4, 5]} for i in range(60)]}
            pretty_txt = json.dumps(big_summary, indent=2) + "\n"
            compact_txt = json.dumps(big_summary, separators=(",", ":")) + "\n"
            (src_big / "summary.json").write_text(pretty_txt)
            cap = (len(pretty_txt) + len(compact_txt)) // 2
            with self.assertRaises(remote.ShardValidationError):
                remote.import_shard_dir(src_big, runs_dir=runs_dir, compress=False, max_file_bytes=cap)
            res_c = remote.import_shard_dir(src_big, runs_dir=runs_dir, compress=True, max_file_bytes=cap)
            self.assertEqual(res_c["status"], "imported")
            self.assertLessEqual((Path(res_c["dest"]) / "summary.json").stat().st_size, cap)

    def test_verify_parallel_jobs_and_stdin_generator(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            langs_dir = root / "langs"
            impls_dir = root / "impls"
            l_dir = langs_dir / "pystdin"
            l_dir.mkdir(parents=True)
            (l_dir / "lang.toml").write_text(
                f"""
id = "pystdin"
label = "PyStdin"
family = "scripting"
safety_tier = 1
runtime_kind = "interp"
source_extensions = [".py"]
nix_shell = "python"

[policy]
strict_algo_ban = []

[backends.cpython]
label = "CPython"
binary = "{sys.executable}"
version_cmd = ["{sys.executable}", "--version"]
[backends.cpython.profiles.dev]
kind = "interp"
run_cmd = ["{sys.executable}", "{{src}}"]
[backends.cpython.profiles.opt]
kind = "interp"
run_cmd = ["{sys.executable}", "-O", "{{src}}"]
"""
            )
            i_dir = impls_dir / "pystdin" / "revcomp" / "strict-algo"
            i_dir.mkdir(parents=True)
            # Minimal pure-Python revcomp exercising stdin_generator in Tiers 1..4
            (i_dir / "main.py").write_text(
                "import sys\n"
                "T = bytes.maketrans(b'ABCDGHKMNRSTUVWYabcdghkmnrstuvwy', b'TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR')\n"
                "hdr, seq = None, []\n"
                "def flush():\n"
                "    if hdr is None and not seq: return\n"
                "    if hdr is not None: sys.stdout.buffer.write(hdr)\n"
                "    s = b''.join(seq).translate(T)[::-1]\n"
                "    for i in range(0, len(s), 60): sys.stdout.buffer.write(s[i:i+60] + b'\\n')\n"
                "for ln in sys.stdin.buffer.read().splitlines(keepends=True):\n"
                "    if ln.startswith(b'>'): flush(); hdr = ln; seq = []\n"
                "    else: seq.append(ln.rstrip(b'\\r\\n'))\n"
                "flush()\n"
            )
            (i_dir / "impl.toml").write_text('entry = "main.py"\nsources = ["main.py"]\ntracks = ["strict-algo"]\nbadges = []\n')

            with (
                mock.patch.object(schema, "LANGS_DIR", langs_dir),
                mock.patch.object(schema, "IMPLS_DIR", impls_dir),
            ):
                rep = verify.run_verification(
                    langs=["pystdin"],
                    tasks=["revcomp"],
                    tracks=["strict-algo"],
                    tiers={0, 1, 2, 3, 4},
                    fuzz_count=2,
                    jobs=2,
                )
                self.assertTrue(rep["all_passed"], verify.format_report(rep))
                self.assertEqual(rep["tier4_profile_equiv"][0]["distinct_scaling_outputs"], 3)

    def test_jit_steady_state_export_on_cells_and_variants(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            runs_dir = Path(td) / "runs"
            out_dir = Path(td) / "merged"
            suite_out = Path(td) / "bench-suite.json"
            mach = {"slug": "baremetal-x64", "arch": "x86_64", "cpu_model": "Test CPU", "logical_cpus": 16, "os_pretty": "Linux", "env_class": "baremetal"}
            c_cid = "nbody:c:gcc:opt:strict-algo"
            j_cid = "nbody:julia:julia:opt:strict-algo"
            rt_rows = []
            for blk in range(2):
                for rnd in range(3):
                    rt_rows.append(_make_trial(c_cid, "nbody", "c", "gcc", "opt", "strict-algo", block=blk, rnd=rnd, wall_ms=10.0))
                    rt_rows.append(_make_trial(j_cid, "nbody", "julia", "julia", "opt", "strict-algo", block=blk, rnd=rnd, wall_ms=400.0))
            _write_campaign(
                runs_dir,
                "baremetal-x64",
                "20260401T000000Z-rt",
                mach,
                rt_rows,
                {
                    c_cid: {"gz_bytes": 500, "loc": 80, "verified": True},
                    j_cid: {"gz_bytes": 480, "loc": 75, "verified": True},
                },
                recorded_at="2026-04-01T00:00:00+00:00",
            )
            # Subsequent JIT-only shard must NOT overwrite paired runtime medians, and must populate jitSteadyMs on both cells and variants.
            jit_rows = []
            for inv in range(2):
                for it in range(10):
                    wall = 320.0 if it == 0 else 18.0
                    jit_rows.append(
                        _make_trial(j_cid, "nbody", "julia", "julia", "opt", "strict-algo", kind="jit_iter", block=inv, rnd=it, wall_ms=wall)
                    )
            _write_campaign(
                runs_dir,
                "baremetal-x64",
                "20260402T000000Z-jit",
                mach,
                jit_rows,
                {j_cid: {"gz_bytes": 480, "loc": 75, "verified": True}},
                recorded_at="2026-04-02T00:00:00+00:00",
            )
            aggregate.aggregate_runs(runs_dir, out_dir, force_recompute=True, export_status_suite=suite_out)
            suite = json.loads(suite_out.read_text())
            row = next(r for r in suite["runtimeMatrix"] if r["task"] == "nbody")
            j_cell = row["cells"]["julia"]
            self.assertAlmostEqual(j_cell["ms"], 400.0, places=1)
            self.assertAlmostEqual(j_cell["ratio"], 40.0, places=1)
            self.assertIsNotNone(j_cell["jitSteadyMs"])
            self.assertAlmostEqual(j_cell["jitSteadyMs"], 18.0, places=1)
            j_var = next(v for v in row["variants"] if v["id"] == j_cid)
            self.assertAlmostEqual(j_var["jitSteadyMs"], 18.0, places=1)
            self.assertEqual(j_var["jitClass"], j_cell["jitClass"])

    def test_bench_data_branch_compression_limits_and_scaffolding(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            data_dir = root / "bench_data"
            written = remote.init_bench_data_branch(data_dir)
            self.assertTrue(Path(written["readme"]).is_file())
            wf_text = Path(written["workflow"]).read_text(encoding="utf-8")
            self.assertIn("branches: [bench-data]", wf_text)
            self.assertIn("--require-compressed", wf_text)
            self.assertIn("ref: main", wf_text)

            # Build an uncompressed plain shard.
            cid = "helloworld:c:gcc:opt:strict-algo"
            rows = [_make_trial(cid, "helloworld", "c", "gcc", "opt", "strict-algo", block=0, rnd=0, wall_ms=1.5)]
            plain_shard = _write_campaign(
                root / "incoming",
                "baremetal-x64",
                "camp-plain",
                {"slug": "baremetal-x64", "arch": "x86_64", "env_class": "baremetal"},
                rows,
                {cid: {"gz_bytes": 100, "loc": 5, "verified": True}},
            )

            # --require-compressed rejects plain raw.jsonl.
            with self.assertRaises(remote.ShardValidationError):
                remote.import_shard_dir(plain_shard, runs_dir=data_dir / "runs", require_compressed=True)

            # --compress transparently converts raw.jsonl -> raw.jsonl.gz and enforces file size cap.
            res = remote.import_shard_dir(
                plain_shard,
                runs_dir=data_dir / "runs",
                compress=True,
                max_file_bytes=remote.DEFAULT_MAX_SHARD_FILE_BYTES,
            )
            self.assertEqual(res["status"], "imported")
            installed = data_dir / "runs" / "baremetal-x64" / "camp-plain"
            self.assertTrue((installed / "raw.jsonl.gz").is_file())
            self.assertFalse((installed / "raw.jsonl").exists())

            # Re-importing the plain source against the compressed destination is idempotent.
            res_again = remote.import_shard_dir(plain_shard, runs_dir=data_dir / "runs", compress=True)
            self.assertEqual(res_again["status"], "identical")

            # Tiny max_file_bytes limit rejects oversized shards.
            with self.assertRaises(remote.ShardValidationError):
                remote.import_shard_dir(plain_shard, runs_dir=root / "tiny_runs", compress=True, max_file_bytes=32)

    def test_tier2_langs_and_compile_stress_tasks_contract(self) -> None:
        all_langs = schema.load_all_langs()
        all_tasks = schema.load_all_tasks()

        expected_langs = {"c", "rust", "zig", "d", "node", "disp", "go", "ocaml", "lean4"}
        self.assertTrue(expected_langs.issubset(set(all_langs.keys())))

        stress_tasks = ("scale_funcs", "scale_generics", "scale_types")
        for tid in stress_tasks:
            self.assertIn(tid, all_tasks)
            t = all_tasks[tid]
            self.assertEqual(t.kind, "compile-stress")
            outs = set()
            for edit in ("none", "leaf", "shared"):
                proc = subprocess.run(
                    [sys.executable, str(t.oracle_path), "run", "1", "--funcs", "16", "--edit", edit],
                    capture_output=True,
                    text=True,
                    timeout=15,
                )
                self.assertEqual(proc.returncode, 0, proc.stderr)
                outs.add(proc.stdout.strip())
            self.assertEqual(len(outs), 3, f"{tid} oracle edits did not produce 3 distinct checksums")

        for lid in sorted(expected_langs):
            lspec = all_langs[lid]
            for tid in stress_tasks:
                em = lspec.emitter_for(tid)
                self.assertIsNotNone(em, f"{lid} missing emitter for {tid}")
                self.assertTrue(em.is_file(), f"{lid} emitter path does not exist: {em}")

        runtime_tasks = {t.id for t in all_tasks.values() if t.kind == "runtime" and not t.optional}
        self.assertGreaterEqual(len(runtime_tasks), 15)
        self.assertIn("coro", runtime_tasks)
        all_impls = schema.discover_impls()
        for lid in ("go", "ocaml", "lean4"):
            strict_tasks = {
                im.task for im in all_impls
                if im.lang == lid and im.track == "strict-algo" and im.task in runtime_tasks
            }
            self.assertEqual(strict_tasks, runtime_tasks, f"{lid} missing strict-algo tasks")
        for lid in sorted(expected_langs):
            self.assertTrue(
                any(im.lang == lid and im.task == "coro" and im.track == "strict-algo" for im in all_impls),
                f"{lid} missing strict-algo coro impl",
            )
        lean_verified = [im for im in all_impls if im.lang == "lean4" and im.track == "verified"]
        self.assertTrue(any(im.task == "helloworld" and im.is_verified_source for im in lean_verified))

        # Verify stats.fit_scale_funcs separates fit keys across all compile-stress tasks.
        fake_cells = []
        for tid, base in (("scale_funcs", 10.0), ("scale_generics", 20.0), ("scale_types", 30.0)):
            for n, ms in ((32, base), (128, base * 4.0)):
                fake_cells.append({
                    "kind": "compile",
                    "phase": "cold-build",
                    "task": tid,
                    "lang": "go",
                    "backend": "go",
                    "profile": "dev",
                    "track": "strict-algo",
                    "scale_n": n,
                    "median_ms": ms,
                })
        fits = stats.fit_scale_funcs(fake_cells)
        expected_keys = (
            "go:go:dev:strict-algo:cold-build",
            "scale_generics:go:go:dev:strict-algo:cold-build",
            "scale_types:go:go:dev:strict-algo:cold-build",
        )
        for key in expected_keys:
            self.assertIn(key, fits)
            self.assertAlmostEqual(fits[key]["alpha"], 1.0, places=3)

        # Verify OracleCache.verify_scale keys by task.id (never collides across stress tasks).
        import runner  # type: ignore[import-not-found]
        oc = runner.OracleCache()
        with tempfile.TemporaryDirectory() as td:
            for tid in stress_tasks:
                t = all_tasks[tid]
                for edit in ("none", "leaf", "shared"):
                    exp = subprocess.check_output(
                        [sys.executable, str(t.oracle_path), "run", "1", "--funcs", "16", "--edit", edit],
                        timeout=15,
                    )
                    out_f = Path(td) / f"{tid}_{edit}.out"
                    out_f.write_bytes(exp)
                    self.assertTrue(oc.verify_scale(t, "1", 16, edit, out_f), f"OracleCache failed for {tid}:{edit}")
            # Cross-task output must fail verification.
            sf_out = Path(td) / "scale_funcs_none.out"
            self.assertFalse(oc.verify_scale(all_tasks["scale_generics"], "1", 16, "none", sf_out))
            self.assertFalse(oc.verify_scale(all_tasks["scale_types"], "1", 16, "none", sf_out))

        # Verify check_suite_upgrade catches lost scaleGenerics / scaleTypes / incrLeafMs / host count.
        base = {
            "schema": "bench-suite-status-v1",
            "workload": "bench",
            "latestRecordedAt": "2026-12-28T05:00:00Z",
            "coverage": {"tasks": [{"id": "nbody"}], "backends": [{"id": "gcc"}]},
            "machineScorecard": [{"machine": "baremetal-x86_64"}, {"machine": "baremetal-aarch64"}],
            "runtimeMatrix": [{"task": "nbody", "cells": {"gcc": {"ratio": 1.0}}}],
            "pareto": [{"id": "gcc:opt", "geomeanRatio": 1.0}],
            "pmuDispVsGcc": [],
            "crossArch": {"machines": [], "rows": []},
            "rankCorrelations": [],
            "scaleFuncs": {"sizes": [32], "rows": [{"backend": "gcc", "profile": "dev", "sizes": {"32": {"coldMs": 100.0, "incrLeafMs": 50.0, "incrSharedMs": 90.0}}}]},
            "scaleGenerics": {"sizes": [32], "rows": [{"backend": "gcc", "profile": "dev", "sizes": {"32": {"coldMs": 110.0, "incrLeafMs": 55.0, "incrSharedMs": 95.0}}}]},
            "scaleTypes": {"sizes": [32], "rows": [{"backend": "gcc", "profile": "dev", "sizes": {"32": {"coldMs": 120.0, "incrLeafMs": 60.0, "incrSharedMs": 100.0}}}]},
        }
        ok, reasons = aggregate.check_suite_upgrade(base, base)
        self.assertTrue(ok, reasons)

        drop_gen = json.loads(json.dumps(base))
        drop_gen.pop("scaleGenerics")
        ok_g, reasons_g = aggregate.check_suite_upgrade(drop_gen, base)
        self.assertFalse(ok_g)
        self.assertTrue(any("scaleGenerics" in r for r in reasons_g))

        drop_leaf = json.loads(json.dumps(base))
        drop_leaf["scaleTypes"]["rows"][0]["sizes"]["32"]["incrLeafMs"] = None
        ok_l, reasons_l = aggregate.check_suite_upgrade(drop_leaf, base)
        self.assertFalse(ok_l)
        self.assertTrue(any("scaleTypes incrLeaf" in r for r in reasons_l))

        drop_shared = json.loads(json.dumps(base))
        drop_shared["scaleGenerics"]["rows"][0]["sizes"]["32"]["incrSharedMs"] = None
        ok_s, reasons_s = aggregate.check_suite_upgrade(drop_shared, base)
        self.assertFalse(ok_s)
        self.assertTrue(any("scaleGenerics incrShared" in r for r in reasons_s))

        drop_host = json.loads(json.dumps(base))
        drop_host["machineScorecard"] = drop_host["machineScorecard"][:1]
        ok_h, reasons_h = aggregate.check_suite_upgrade(drop_host, base)
        self.assertFalse(ok_h)
        self.assertTrue(any("host count" in r for r in reasons_h))

    def test_all_stress_emitters_single_file_leaf_edit(self) -> None:
        """Every registered stress emitter (and all 3 for static langs) must modify exactly 1 file on --edit leaf."""
        all_langs = schema.load_all_langs()
        stress_tasks = ("scale_funcs", "scale_generics", "scale_types")
        for lid, lspec in sorted(all_langs.items()):
            is_dynamic = lspec.assurance.type_soundness == "dynamic"
            for tid in stress_tasks:
                em = lspec.emitter_for(tid)
                if em is None and is_dynamic and tid != "scale_funcs":
                    continue
                self.assertIsNotNone(em, f"missing emitter {lid}:{tid}")
                with tempfile.TemporaryDirectory() as td:
                    out_dir = Path(td)
                    p0 = subprocess.run(
                        [sys.executable, str(em), "--funcs", "16", "--modules", "4", "--out-dir", str(out_dir), "--edit", "none"],
                        capture_output=True, text=True, timeout=15,
                    )
                    self.assertEqual(p0.returncode, 0, f"{lid}:{tid} none failed: {p0.stderr}")
                    before = {
                        str(p.relative_to(out_dir)): p.read_bytes()
                        for p in sorted(out_dir.rglob("*")) if p.is_file()
                    }
                    self.assertGreaterEqual(len(before), 2, f"{lid}:{tid} emitted too few files")
                    p1 = subprocess.run(
                        [sys.executable, str(em), "--funcs", "16", "--modules", "4", "--out-dir", str(out_dir), "--edit", "leaf"],
                        capture_output=True, text=True, timeout=15,
                    )
                    self.assertEqual(p1.returncode, 0, f"{lid}:{tid} leaf failed: {p1.stderr}")
                    after = {
                        str(p.relative_to(out_dir)): p.read_bytes()
                        for p in sorted(out_dir.rglob("*")) if p.is_file()
                    }
                    self.assertEqual(set(before.keys()), set(after.keys()), f"{lid}:{tid} file set changed on leaf edit")
                    changed = [k for k in before if before[k] != after[k]]
                    self.assertEqual(
                        len(changed), 1,
                        f"{lid}:{tid} --edit leaf modified {len(changed)} files ({changed}), expected exactly 1",
                    )

    def test_all_stress_emitters_seed_support_and_isolation(self) -> None:
        """Every registered stress emitter must support --seed and DISP_STRESS_SEED with leaf-edit isolation."""
        all_langs = schema.load_all_langs()
        stress_tasks = ("scale_funcs", "scale_generics", "scale_types")
        pairs: list[tuple[str, str, Path]] = []
        for lid, lspec in sorted(all_langs.items()):
            is_dynamic = lspec.assurance.type_soundness == "dynamic"
            for tid in stress_tasks:
                em = lspec.emitter_for(tid)
                if em is None and is_dynamic and tid != "scale_funcs":
                    continue
                self.assertIsNotNone(em, f"missing emitter {lid}:{tid}")
                assert em is not None
                pairs.append((lid, tid, em))

        base_env = {k: v for k, v in os.environ.items() if k != "DISP_STRESS_SEED"}

        def check_one(item: tuple[str, str, Path]) -> str | None:
            lid, tid, em = item
            with tempfile.TemporaryDirectory() as td:
                root = Path(td)
                d0a, d0b, d7cli, d7env = (root / "0a", root / "0b", root / "7cli", root / "7env")

                def run_emit(out_dir: Path, edit: str, extra_args: tuple[str, ...] = (), env_extra: dict[str, str] | None = None) -> dict[str, bytes]:
                    env = dict(base_env)
                    if env_extra:
                        env.update(env_extra)
                    cmd = [
                        sys.executable, str(em),
                        "--funcs", "8", "--modules", "2",
                        "--out-dir", str(out_dir), "--edit", edit,
                        *extra_args,
                    ]
                    proc = subprocess.run(cmd, env=env, capture_output=True, text=True, timeout=30)
                    if proc.returncode != 0:
                        raise AssertionError(f"{lid}:{tid} ({edit}, {extra_args}) failed: {proc.stderr.strip()}")
                    return {
                        str(p.relative_to(out_dir)): p.read_bytes()
                        for p in sorted(out_dir.rglob("*")) if p.is_file()
                    }

                f0a = run_emit(d0a, "none", ("--seed", "0"))
                f0b = run_emit(d0b, "none", ("--seed", "0"))
                if f0a != f0b:
                    return f"{lid}:{tid} seed=0 is not deterministic"

                f7_cli = run_emit(d7cli, "none", ("--seed", "7"))
                f7_env = run_emit(d7env, "none", (), {"DISP_STRESS_SEED": "7"})
                if f7_cli != f7_env:
                    return f"{lid}:{tid} --seed 7 and DISP_STRESS_SEED=7 outputs differ"
                if f7_cli == f0a:
                    return f"{lid}:{tid} seed=7 output is identical to seed=0"

                f7_leaf = run_emit(d7cli, "leaf", ("--seed", "7"))
                if set(f7_cli.keys()) != set(f7_leaf.keys()):
                    return f"{lid}:{tid} file set changed on leaf edit under seed=7"
                changed = [k for k in f7_cli if f7_cli[k] != f7_leaf[k]]
                if len(changed) != 1:
                    return f"{lid}:{tid} --edit leaf under seed=7 modified {len(changed)} files ({changed}), expected 1"
                return None

        with concurrent.futures.ThreadPoolExecutor(max_workers=min(8, os.cpu_count() or 4)) as pool:
            errors = [err for err in pool.map(check_one, pairs) if err is not None]
        self.assertEqual(errors, [], "\n".join(errors))

    def test_scale_by_scale_n_provenance_global_cache_and_pareto_compile_pairing(self) -> None:
        """Per-size metadata survives multi-size stress runs, global caches are detected, and Pareto compile pairs within campaign."""
        import runner  # type: ignore[import-not-found]
        all_langs = schema.load_all_langs()
        self.assertTrue(runner._uses_global_cache(all_langs["go"].backends["go"], all_langs["go"].backends["go"].profiles["opt"]))
        self.assertTrue(runner._uses_global_cache(all_langs["zig"].backends["zig"], all_langs["zig"].backends["zig"].profiles["dev"]))
        self.assertFalse(runner._uses_global_cache(all_langs["c"].backends["gcc"], all_langs["c"].backends["gcc"].profiles["opt"]))
        self.assertFalse(runner._uses_global_cache(all_langs["rust"].backends["rustc"], all_langs["rust"].backends["rustc"].profiles["opt"]))

        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            runs_dir = root / "runs"
            out_dir = root / "merged"
            suite_json = out_dir / "suite.json"

            # Campaign 1: GCC (100ms compile) & Clang (120ms compile, 1.2x GCC), plus DMD runtime-only paired vs GCC.
            rows_c1 = []
            meta_c1: dict[str, dict] = {}
            for t in ("fannkuchredux", "nbody"):
                gc_id = f"{t}:c:gcc:opt:strict-algo"
                cl_id = f"{t}:c:clang:opt:strict-algo"
                dm_id = f"{t}:d:dmd:opt:strict-algo"
                meta_c1[gc_id] = {"verified": True}
                meta_c1[cl_id] = {"verified": True}
                meta_c1[dm_id] = {"verified": True}
                for blk in range(2):
                    rows_c1.append(_make_trial(gc_id, t, "c", "gcc", "opt", "strict-algo", kind="compile", phase="cold-build", block=blk, rnd=0, wall_ms=100.0))
                    rows_c1.append(_make_trial(cl_id, t, "c", "clang", "opt", "strict-algo", kind="compile", phase="cold-build", block=blk, rnd=0, wall_ms=120.0))
                    for rnd in range(2):
                        rows_c1.append(_make_trial(gc_id, t, "c", "gcc", "opt", "strict-algo", block=blk, rnd=rnd, wall_ms=10.0))
                        rows_c1.append(_make_trial(cl_id, t, "c", "clang", "opt", "strict-algo", block=blk, rnd=rnd, wall_ms=10.5))
                        rows_c1.append(_make_trial(dm_id, t, "d", "dmd", "opt", "strict-algo", block=blk, rnd=rnd, wall_ms=11.0))
            _write_campaign(
                runs_dir, "host-a", "20261228T010000Z-c1",
                {"slug": "host-a", "arch": "x86_64", "env_class": "baremetal"},
                rows_c1, meta_c1, recorded_at="2026-12-28T01:00:00Z", workload="bench",
            )

            # Campaign 2 (later, loaded host): GCC compiles at 200ms (2x slower), Clang not re-measured.
            rows_c2 = []
            meta_c2: dict[str, dict] = {}
            for t in ("fannkuchredux", "nbody"):
                gc_id = f"{t}:c:gcc:opt:strict-algo"
                meta_c2[gc_id] = {"verified": True}
                for blk in range(2):
                    rows_c2.append(_make_trial(gc_id, t, "c", "gcc", "opt", "strict-algo", kind="compile", phase="cold-build", block=blk, rnd=0, wall_ms=200.0))
                    for rnd in range(2):
                        rows_c2.append(_make_trial(gc_id, t, "c", "gcc", "opt", "strict-algo", block=blk, rnd=rnd, wall_ms=10.0))
            _write_campaign(
                runs_dir, "host-a", "20261228T020000Z-c2",
                {"slug": "host-a", "arch": "x86_64", "env_class": "baremetal"},
                rows_c2, meta_c2, recorded_at="2026-12-28T02:00:00Z", workload="bench",
            )

            # Campaign 2b (later unpaired compile-only campaign: Clang nbody + DMD both tasks, NO GCC anchor):
            # Must NOT clobber Clang's paired comparison or let DMD silently enter the paired frontier with raw medians!
            rows_c2b = []
            meta_c2b: dict[str, dict] = {}
            meta_c2b["nbody:c:clang:opt:strict-algo"] = {"verified": True}
            for blk in range(2):
                rows_c2b.append(_make_trial("nbody:c:clang:opt:strict-algo", "nbody", "c", "clang", "opt", "strict-algo", kind="compile", phase="cold-build", block=blk, rnd=0, wall_ms=50.0))
            for t in ("fannkuchredux", "nbody"):
                dm_id = f"{t}:d:dmd:opt:strict-algo"
                meta_c2b[dm_id] = {"verified": True}
                for blk in range(2):
                    rows_c2b.append(_make_trial(dm_id, t, "d", "dmd", "opt", "strict-algo", kind="compile", phase="cold-build", block=blk, rnd=0, wall_ms=30.0))
            _write_campaign(
                runs_dir, "host-a", "20261228T023000Z-c2b",
                {"slug": "host-a", "arch": "x86_64", "env_class": "baremetal"},
                rows_c2b, meta_c2b, recorded_at="2026-12-28T02:30:00Z", workload="bench",
            )

            # Campaign 3: compile-stress with per-size `by_scale_n` provenance (including stdout_sha256 / sample_output)
            # on scale_generics, legacy top-level-only output hash on scale_types, and CPU telemetry vs noisy wall time.
            rows_sc = []
            meta_sc: dict[str, dict] = {}
            meta_sc["scale_generics:go:go:dev:strict-algo"] = {
                "verified": True,
                "loc": 226,
                "source_sha256": "sha-32",
                "binary_bytes": 10000,
                "stdout_sha256": "out-64",
                "sample_output": "sample-64",
                "by_scale_n": {
                    "32": {"loc": 226, "gz_bytes": 500, "token_count": 900, "source_sha256": "sha-32", "binary_bytes": 10000, "stripped_bytes": 8000, "stdout_sha256": "out-32", "sample_output": "sample-32"},
                    "64": {"loc": 386, "gz_bytes": 820, "token_count": 1500, "source_sha256": "sha-64", "binary_bytes": 18000, "stripped_bytes": 15000, "stdout_sha256": "out-64", "sample_output": "sample-64"},
                },
            }
            meta_sc["scale_types:go:go:dev:strict-algo"] = {
                "verified": True,
                "loc": 200,
                "stdout_sha256": "legacy-stale-hash",
                "sample_output": "legacy-stale-sample",
                "by_scale_n": {
                    "32": {"loc": 200, "source_sha256": "tsha-32", "binary_bytes": 9000},
                    "64": {"loc": 360, "source_sha256": "tsha-64", "binary_bytes": 17000},
                },
            }
            for tid, base_cpu_ms in (("scale_generics", 50.0), ("scale_types", 70.0)):
                cid = f"{tid}:go:go:dev:strict-algo"
                for n, mult in ((32, 1.0), (64, 2.0)):
                    for rnd in range(3):
                        # Wall time artificially inverted by preemption (N=32 500ms > N=64 250ms), while CPU time scales cleanly!
                        r = _make_trial(cid, tid, "go", "go", "dev", "strict-algo", kind="compile", phase="cold-build", block=0, rnd=rnd, wall_ms=(500.0 if n == 32 else 250.0))
                        r["scale_n"] = n
                        r["cpu_user_us"] = int(base_cpu_ms * mult * 900)
                        r["cpu_sys_us"] = int(base_cpu_ms * mult * 100)
                        rows_sc.append(r)
            sc_dir = _write_campaign(
                runs_dir, "host-a", "20261228T030000Z-scale",
                {"slug": "host-a", "arch": "x86_64", "env_class": "baremetal"},
                rows_sc, meta_sc, recorded_at="2026-12-28T03:00:00Z", workload="bench",
            )
            stats.summarize_campaign(sc_dir, bootstrap_iters=200)
            sc_sum = json.loads((sc_dir / "summary.json").read_text())
            sc_cells = {(c["task"], c["scale_n"]): c for c in sc_sum["cells"]}
            self.assertEqual(sc_cells[("scale_generics", 32)]["loc"], 226)
            self.assertEqual(sc_cells[("scale_generics", 32)]["source_sha256"], "sha-32")
            self.assertEqual(sc_cells[("scale_generics", 32)]["binary_bytes"], 10000)
            self.assertEqual(sc_cells[("scale_generics", 32)]["stdout_sha256"], "out-32")
            self.assertEqual(sc_cells[("scale_generics", 32)]["sample_output"], "sample-32")
            self.assertEqual(sc_cells[("scale_generics", 64)]["loc"], 386)
            self.assertEqual(sc_cells[("scale_generics", 64)]["source_sha256"], "sha-64")
            self.assertEqual(sc_cells[("scale_generics", 64)]["binary_bytes"], 18000)
            self.assertEqual(sc_cells[("scale_generics", 64)]["stdout_sha256"], "out-64")
            self.assertEqual(sc_cells[("scale_generics", 64)]["sample_output"], "sample-64")
            # Legacy shard without per-size stdout_sha256 leaves it unset (never leaks another size's hash!).
            self.assertIsNone(sc_cells[("scale_types", 32)]["stdout_sha256"])
            self.assertIsNone(sc_cells[("scale_types", 32)]["sample_output"])
            self.assertEqual(sc_sum["scale_funcs_fit"]["scale_generics:go:go:dev:strict-algo:cold-build"]["task"], "scale_generics")
            self.assertEqual(sc_sum["scale_funcs_fit"]["scale_types:go:go:dev:strict-algo:cold-build"]["task"], "scale_types")

            aggregate.aggregate_runs(runs_dir, out_dir, bootstrap_iters=200, export_status_suite=suite_json)
            sd = json.loads(suite_json.read_text())
            pareto_by_id = {p["id"]: p for p in sd["pareto"]}
            # GCC is 200ms; Clang preserves its paired 1.2x ratio (240ms) even after a later unpaired Clang-only compile run!
            self.assertAlmostEqual(pareto_by_id["gcc:opt"]["medianCompileMs"], 200.0, delta=0.5)
            self.assertAlmostEqual(pareto_by_id["clang:opt"]["medianCompileMs"], 240.0, delta=0.5)
            self.assertTrue(pareto_by_id["gcc:opt"]["isParetoOptimal"])
            self.assertFalse(pareto_by_id["clang:opt"]["isParetoOptimal"])
            # Unpaired DMD compile never silently falls back to raw 30ms medians or enters the paired frontier!
            self.assertIsNone(pareto_by_id["dmd:opt"]["medianCompileMs"])
            self.assertFalse(pareto_by_id["dmd:opt"]["isParetoOptimal"])
            # Compile scaling uses CPU time (less sensitive to shared-host preemption spikes than wall time) and reports metric='cpu_ms'.
            self.assertEqual(sd["scaleGenerics"]["minTrials"], 3)
            self.assertEqual(sd["scaleGenerics"]["metric"], "cpu_ms")
            self.assertEqual(sd["scaleTypes"]["minTrials"], 3)
            self.assertEqual(sd["scaleTypes"]["metric"], "cpu_ms")
            # Runtime matrix exports per-cell source size/track metadata and all verified runtime variants.
            m0 = sd["runtimeMatrix"][0]
            self.assertIn("track", m0["cells"]["gcc"])
            self.assertIn("gzBytes", m0["cells"]["gcc"])
            self.assertTrue(any(v["backend"] == "gcc" and v["profile"] == "opt" for v in m0["variants"]))
            gen_sz = sd["scaleGenerics"]["rows"][0]["sizes"]
            self.assertAlmostEqual(gen_sz["32"]["coldMs"], 50.0, delta=0.2)
            self.assertAlmostEqual(gen_sz["64"]["coldMs"], 100.0, delta=0.2)
            html_text = (out_dir / "report.html").read_text()
            self.assertIn("<th>Task</th>", html_text)
            self.assertIn("Generated Units N", html_text)
            self.assertIn("scale_generics", html_text)
            self.assertIn("scale_types", html_text)

    def test_tier2_nbody_exact_fp_parity_regression(self) -> None:
        """Guard Go, OCaml, and Lean 4 nbody against FP reassociation and untyped-const drift at N=58584 and N=136381."""
        import os
        import shutil
        nb_oracle = schema.load_all_tasks()["nbody"].oracle_path
        expected: dict[str, str] = {}
        for n_arg, exp_out in (
            ("58584", "-0.169075164\n-0.169020074\n"),
            ("136381", "-0.169075164\n-0.169042490\n"),
        ):
            got = subprocess.check_output([sys.executable, str(nb_oracle), "run", n_arg], text=True, timeout=60)
            self.assertEqual(got, exp_out)
            expected[n_arg] = exp_out

        # Static contract checks (always run even without compilers): match oracle left-to-right (dx * mass) * mag.
        suite_root = Path(__file__).resolve().parents[1]
        go_src = suite_root / "impls/go/nbody/strict-algo/main.go"
        ml_src = suite_root / "impls/ocaml/nbody/strict-algo/main.ml"
        lean_src = suite_root / "impls/lean4/nbody/strict-algo/Main.lean"
        go_txt = go_src.read_text()
        ml_txt = ml_src.read_text()
        lean_txt = lean_src.read_text()
        self.assertIn("float64(float64(dx*bj.mass) * mag)", go_txt)
        self.assertNotIn("mass * mag", go_txt)
        self.assertIn("var (", go_txt)
        self.assertIn("(dx *. bj.mass) *. mag", ml_txt)
        self.assertNotIn("mass *. mag", ml_txt)
        self.assertIn("dx * mj * mag", lean_txt)

        # Executable parity verification: select installed backends, then require every selected build to succeed.
        with tempfile.TemporaryDirectory() as td:
            tdir = Path(td)
            go_bin = shutil.which("go")
            ocamlc_bin = shutil.which("ocamlc")
            ocamlopt_bin = shutil.which("ocamlopt")

            selected: list[tuple[str, list[str], Path, dict[str, str] | None]] = []
            if go_bin:
                out_go = tdir / "nbody_go"
                env = dict(os.environ)
                if not env.get("GOCACHE") and not os.access(os.path.expanduser("~"), os.W_OK):
                    env["GOCACHE"] = str(tdir / "gocache")
                selected.append(("go", [go_bin, "build", "-o", str(out_go), str(go_src)], out_go, env))
            if ocamlc_bin:
                ml_copy = tdir / "main.ml"
                ml_copy.write_text(ml_txt)
                out_mlc = tdir / "nbody_ocamlc"
                selected.append(("ocamlc", [ocamlc_bin, "-I", str(tdir), "-o", str(out_mlc), str(ml_copy)], out_mlc, None))
            if ocamlopt_bin:
                ml_copy = tdir / "main_opt.ml"
                ml_copy.write_text(ml_txt)
                out_mlopt = tdir / "nbody_ocamlopt"
                selected.append(("ocamlopt", [ocamlopt_bin, "-O2", "-I", str(tdir), "-o", str(out_mlopt), str(ml_copy)], out_mlopt, None))

            for label, build_cmd, bin_path, env in selected:
                subprocess.run(build_cmd, check=True, env=env, timeout=60)
                for n_arg, exp_out in expected.items():
                    got = subprocess.check_output([str(bin_path), n_arg], text=True, timeout=60)
                    self.assertEqual(got, exp_out, f"{label} nbody diverged at N={n_arg}")


class TestMultiVariantAndCache(unittest.TestCase):
    def test_discover_impls_multi_variant_and_cell_id(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            canon = root / "c" / "nbody" / "strict-algo"
            canon.mkdir(parents=True)
            (canon / "main.c").write_text("int main(){return 0;}\n")
            (canon / "impl.toml").write_text('entry = "main.c"\nbadges = []\n')

            v1 = root / "c" / "nbody" / "tuned" / "gcc-2"
            v1.mkdir(parents=True)
            (v1 / "main.c").write_text("int main(){return 0;}\n")
            (v1 / "impl.toml").write_text(
                'entry = "main.c"\nbadges = ["simd"]\nbackends = ["gcc"]\nprofiles = ["opt"]\n'
            )

            v2 = root / "c" / "nbody" / "tuned" / "gcc-6"
            v2.mkdir(parents=True)
            (v2 / "main.c").write_text("int main(){return 1-1;}\n")
            (v2 / "impl.toml").write_text('entry = "main.c"\nbadges = ["par", "simd"]\n')

            orig_dir = schema.IMPLS_DIR
            try:
                schema.IMPLS_DIR = root
                found = schema.discover_impls(langs=["c"], tasks=["nbody"])
            finally:
                schema.IMPLS_DIR = orig_dir

            self.assertEqual(len(found), 3)
            by_var = {(i.track, i.variant): i for i in found}
            self.assertIn(("strict-algo", ""), by_var)
            self.assertIn(("tuned", "gcc-2"), by_var)
            self.assertIn(("tuned", "gcc-6"), by_var)
            self.assertEqual(by_var[("tuned", "gcc-2")].backends, ["gcc"])
            self.assertEqual(by_var[("tuned", "gcc-2")].profiles, ["opt"])
            self.assertEqual(
                schema.make_cell_id("nbody", "c", "gcc", "opt", "strict-algo"),
                "nbody:c:gcc:opt:strict-algo",
            )
            self.assertEqual(
                schema.make_cell_id("nbody", "c", "gcc", "opt", "tuned", "gcc-2"),
                "nbody:c:gcc:opt:tuned:gcc-2",
            )
            self.assertTrue(runner._has_parallel_badge(by_var[("tuned", "gcc-6")]))
            self.assertFalse(runner._has_parallel_badge(by_var[("tuned", "gcc-2")]))

    def test_multi_variant_aggregation_non_collision_and_skip_cached(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            runs_dir = root / "runs"
            shard = runs_dir / "test-host" / "20260401T000000Z-bench-11111111"
            shard.mkdir(parents=True)

            base_cid = "nbody:c:gcc:opt:strict-algo"
            v1_cid = "nbody:c:gcc:opt:tuned:gcc-2"
            v2_cid = "nbody:c:gcc:opt:tuned:gcc-6"

            rows = []
            for blk in range(2):
                for rnd in range(3):
                    for cid, trk, var, ns in (
                        (base_cid, "strict-algo", "", 10_000_000),
                        (v1_cid, "tuned", "gcc-2", 6_000_000),
                        (v2_cid, "tuned", "gcc-6", 4_000_000),
                    ):
                        rows.append(
                            {
                                "kind": "runtime",
                                "phase": "exec",
                                "cell_id": cid,
                                "task": "nbody",
                                "lang": "c",
                                "backend": "gcc",
                                "profile": "opt",
                                "track": trk,
                                **({"variant": var} if var else {}),
                                "workload": "bench",
                                "scale_n": None,
                                "block": blk,
                                "round": rnd,
                                "order_in_round": 0,
                                "env_pad_bytes": 0,
                                "is_aa_twin": False,
                                "wall_ns": ns,
                                "peak_rss_kib": 2048,
                                "exit_code": 0,
                            }
                        )
            (shard / "raw.jsonl").write_text("\n".join(json.dumps(r) for r in rows) + "\n")
            manifest = {
                "schema_version": 1,
                "campaign_id": shard.name,
                "recorded_at": "2026-04-01T00:00:00Z",
                "git_rev": "1" * 40,
                "harness_sha256": "abc123",
                "machine": {"slug": "test-host", "arch": "x86_64", "env_class": "baremetal"},
                "config": {"workload_profile": "bench"},
                "toolchains": {"c:gcc": {"binary_sha256": "tc-gcc-sha"}},
                "cells": {
                    base_cid: {"source_sha256": "src-base", "gz_bytes": 500, "verified": True, "badges": []},
                    v1_cid: {"source_sha256": "src-v1", "gz_bytes": 700, "verified": True, "badges": ["simd"], "variant": "gcc-2"},
                    v2_cid: {"source_sha256": "src-v2", "gz_bytes": 1100, "verified": True, "badges": ["par", "simd"], "variant": "gcc-6"},
                },
            }
            (shard / "manifest.json").write_text(json.dumps(manifest))

            out_dir = root / "merged"
            suite_out = root / "suite.json"
            aggregate.aggregate_runs(
                runs_dir, out_dir, force_recompute=True, bootstrap_iters=100, export_status_suite=suite_out
            )
            suite_data = json.loads(suite_out.read_text())
            self.assertEqual(len(suite_data["runtimeMatrix"]), 1)
            variants = suite_data["runtimeMatrix"][0]["variants"]
            self.assertEqual({v["id"] for v in variants}, {base_cid, v1_cid, v2_cid})
            by_id = {v["id"]: v for v in variants}
            self.assertEqual(by_id[v1_cid]["variant"], "gcc-2")
            self.assertEqual(by_id[v2_cid]["variant"], "gcc-6")
            self.assertAlmostEqual(by_id[v1_cid]["ratio"], 0.6, places=2)
            self.assertAlmostEqual(by_id[v2_cid]["ratio"], 0.4, places=2)

            # Verify content-addressed cache loader indexes verified cells and honors harness hash.
            cached = runner._load_verified_cache(runs_dir / "test-host", workload="bench")
            self.assertIn((base_cid, "src-base", "tc-gcc-sha"), cached)
            self.assertIn((v1_cid, "src-v1", "tc-gcc-sha"), cached)
            self.assertNotIn((v1_cid, "src-v1-modified", "tc-gcc-sha"), cached)
            cached_strict_miss = runner._load_verified_cache(
                runs_dir / "test-host", workload="bench", harness_sha256="different"
            )
            self.assertEqual(len(cached_strict_miss), 0)

    def test_skip_cached_dry_run_retains_gcc_baseline_when_peer_uncached(self) -> None:
        """--skip-cached must retain c:gcc:opt:strict-algo whenever any cell for that task is uncached."""
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            cache_dir = root / "cache"
            shard = cache_dir / "20260401T000000Z-smoke-11111111"
            shard.mkdir(parents=True)

            all_langs = schema.load_all_langs()
            gcc_info = schema.probe_backend(all_langs["c"], all_langs["c"].backends["gcc"])
            if gcc_info is None:
                self.skipTest("gcc not available on PATH")
            c_impl = schema.discover_impls(langs=["c"], tasks=["helloworld"], tracks=["strict-algo"])[0]
            gcc_src_sha = schema.sha256_files(c_impl.sources)
            gcc_tc_sha = gcc_info["binary_sha256"]

            # Seed cache with verified c:gcc:opt:strict-algo ONLY (c:gcc:dev:strict-algo stays uncached).
            base_cid = "helloworld:c:gcc:opt:strict-algo"
            dev_cid = "helloworld:c:gcc:dev:strict-algo"
            manifest = {
                "schema_version": 1,
                "config": {"workload_profile": "smoke"},
                "toolchains": {"c:gcc": {"binary_sha256": gcc_tc_sha}},
                "cells": {
                    base_cid: {"source_sha256": gcc_src_sha, "verified": True},
                },
            }
            (shard / "manifest.json").write_text(json.dumps(manifest))

            # 1) When dev is uncached, opt baseline MUST stay scheduled alongside dev.
            proc1 = subprocess.run(
                [
                    sys.executable,
                    str(schema.SUITE_ROOT / "harness" / "runner.py"),
                    "--langs", "c",
                    "--backends", "gcc",
                    "--tasks", "helloworld",
                    "--tracks", "strict-algo",
                    "--profiles", "dev,opt",
                    "--workload", "smoke",
                    "--skip-cached",
                    "--cache-dir", str(cache_dir),
                    "--no-pmu",
                    "--dry-run",
                ],
                capture_output=True,
                text=True,
                check=True,
                timeout=30,
            )
            plan1 = json.loads(proc1.stdout)
            self.assertIn(dev_cid, plan1["runtime_cells"]["helloworld"])
            self.assertIn(base_cid, plan1["runtime_cells"]["helloworld"])

            # 2) When BOTH dev and opt are cached, the entire task is skipped.
            manifest["cells"][dev_cid] = {"source_sha256": gcc_src_sha, "verified": True}
            (shard / "manifest.json").write_text(json.dumps(manifest))
            proc2 = subprocess.run(
                [
                    sys.executable,
                    str(schema.SUITE_ROOT / "harness" / "runner.py"),
                    "--langs", "c",
                    "--backends", "gcc",
                    "--tasks", "helloworld",
                    "--tracks", "strict-algo",
                    "--profiles", "dev,opt",
                    "--workload", "smoke",
                    "--skip-cached",
                    "--cache-dir", str(cache_dir),
                    "--no-pmu",
                    "--dry-run",
                ],
                capture_output=True,
                text=True,
                check=True,
                timeout=30,
            )
            plan2 = json.loads(proc2.stdout)
            self.assertNotIn("helloworld", plan2["runtime_cells"])
            self.assertIn(base_cid, plan2["cached_skipped"])
            self.assertIn(dev_cid, plan2["cached_skipped"])


class TestStage0SwarmInfra(unittest.TestCase):
    def test_all_langs_pass_manifest_and_assurance_gate(self) -> None:
        rep = gate.check_manifests(None, None)
        self.assertTrue(rep["passed"], rep["errors"])
        self.assertGreaterEqual(len(rep["checked_langs"]), 17)

    def test_runner_reliability_helpers(self) -> None:
        caps = runner.HostCaps(
            machine={},
            load1=0.2,
            temp_sensor=None,
            temp_c=None,
            freq_sensor=None,
            throttle_sensor=None,
            taskset_path=None,
            pin_cpus="",
            pin0_cpu=0,
            use_systemd=False,
            systemd_no_expand=False,
            use_pmu=True,
            use_pmu_extended=False,
            pmu_mode="split",
            strip_path=None,
            disp_bin=None,
        )
        self.assertEqual(runner._pmu_group_for_round(caps, 0), "core4")
        self.assertEqual(runner._pmu_group_for_round(caps, 1), "aux4")
        self.assertEqual(runner._pmu_group_for_round(caps, 2), "core4")

        caps.pmu_mode = "legacy6"
        self.assertEqual(runner._pmu_group_for_round(caps, 1), "core6")

        # Tight samples do not need extra rounds; noisy samples do.
        self.assertFalse(runner._block_needs_more_rounds({"a": [1000, 1002, 999, 1001, 1000]}, 2.0))
        self.assertTrue(runner._block_needs_more_rounds({"a": [1000, 1450, 820, 1300, 900]}, 2.0))

        # JIT tail CV distinguishes converged vs still-warming series.
        converged = runner._jit_tail_cv_pct([5000, 2200, 1100, 1010, 1005, 1002, 1004, 1001])
        warming = runner._jit_tail_cv_pct([5000, 4000, 3000, 2200, 1800, 1400, 1100, 900])
        self.assertIsNotNone(converged)
        self.assertIsNotNone(warming)
        assert converged is not None and warming is not None
        self.assertLess(converged, 1.0)
        self.assertGreater(warming, 10.0)

    def test_measure_non_multiplexed_pmu_groups(self) -> None:
        with tempfile.TemporaryDirectory(prefix="bench_pmu4_") as td:
            mbin = runner._compile_measure_helper(Path(td))
            for grp, req_key, null_key in (
                ("core4", "cache_misses", "cache_references"),
                ("aux4", "cache_references", "cache_misses"),
            ):
                proc = subprocess.run(
                    [str(mbin), "--pmu-group", grp, "--", sys.executable, "-c", "sum(i*i for i in range(50000))"],
                    capture_output=True,
                    text=True,
                    check=True,
                    timeout=30,
                )
                data = json.loads(proc.stdout.strip().splitlines()[-1])
                self.assertEqual(data["exit_code"], 0)
                pmu = data["pmu"]
                self.assertIsNone(pmu[null_key])
                if pmu["pmu_hw_active"] > 0:
                    self.assertEqual(pmu["pmu_hw_active"], 4)
                    self.assertIsNotNone(pmu[req_key])
                    self.assertGreaterEqual(pmu["pmu_min_coverage"], 0.99)

    def test_tier5_sanitizer_catches_seeded_ub_and_passes_clean_c(self) -> None:
        c_lang = schema.load_lang(schema.LANGS_DIR / "c")
        gcc_b = c_lang.backends["gcc"]
        opt_p = gcc_b.profiles["opt"]
        if schema.probe_backend(c_lang, gcc_b) is None:
            self.skipTest("gcc not available")

        # 1. Clean C helloworld passes Tier 5 sanitizer build + execution.
        rep_clean = verify.run_verification(
            langs=["c"],
            backends=["gcc"],
            tasks=["helloworld"],
            tracks=["strict-algo"],
            profiles=["opt"],
            tiers={1, 5},
            fuzz_count=2,
        )
        self.assertTrue(rep_clean["all_passed"], rep_clean)
        t5 = rep_clean["results"][0]["tiers"]["5"]
        self.assertTrue(t5["applicable"])
        self.assertTrue(t5["passed"])

        # 2. Seeded signed-overflow UB C program is caught by Tier 5 ASan+UBSan.
        with tempfile.TemporaryDirectory(prefix="bench_ub_seed_") as td:
            wd = Path(td)
            src = wd / "main.c"
            src.write_text(
                "#include <limits.h>\n#include <stdio.h>\n"
                "int main(void) { volatile int x = INT_MAX; int y = x + 1; printf(\"%d\\n\", y); return 0; }\n"
            )
            fake_impl = schema.ImplSpec(
                lang="c", task="helloworld", track="strict-algo", root_dir=wd, entry=src, sources=[src]
            )
            applicable, ok_b, _, rcmd, renv, berr = verify.build_sanitizer_impl(
                c_lang, gcc_b, opt_p, fake_impl, wd / "run", disp_bin=None, mem_max="1G", timeout_s=30
            )
            self.assertTrue(applicable)
            self.assertTrue(ok_b, berr)
            ok_run, _, err_run = verify.execute_vector(
                rcmd, "", b"", cwd=wd / "run", mem_max="1G", timeout_s=15, extra_env=renv
            )
            self.assertFalse(ok_run, "UBSan must abort on signed integer overflow")
            self.assertIn("78", err_run)

    def test_queue_host_gating_and_exclusive_lock(self) -> None:
        import fcntl
        import measure_queue as bq  # type: ignore[import-not-found]

        ok, reasons = bq.check_host_ready(
            {"load1": 0.4, "mem_avail_mb": 8192, "governor": "performance"},
            max_load=1.0,
            min_free_mem_mb=2048,
            allow_powersave=False,
        )
        self.assertTrue(ok, reasons)

        ok_bad, reasons_bad = bq.check_host_ready(
            {"load1": 3.5, "mem_avail_mb": 512, "governor": "powersave"},
            max_load=1.0,
            min_free_mem_mb=2048,
            allow_powersave=False,
        )
        self.assertFalse(ok_bad)
        self.assertEqual(len(reasons_bad), 3)

        with tempfile.TemporaryDirectory(prefix="bench_queue_lock_") as td:
            lp = Path(td) / "m.lock"
            logp = Path(td) / "q.jsonl"
            with lp.open("a+") as fh:
                fcntl.flock(fh.fileno(), fcntl.LOCK_EX)
                try:
                    rc = bq.run_serialized(
                        [sys.executable, "-c", "print('hi')"],
                        lock_path=lp,
                        log_path=logp,
                        allow_noisy=True,
                        nonblocking_lock=True,
                    )
                    self.assertEqual(rc, 3)
                finally:
                    fcntl.flock(fh.fileno(), fcntl.LOCK_UN)

            rc_ok = bq.run_serialized(
                [sys.executable, "-c", "print('hi')"],
                lock_path=lp,
                log_path=logp,
                allow_noisy=True,
                nonblocking_lock=True,
            )
            self.assertEqual(rc_ok, 0)
            self.assertTrue(logp.is_file())

    def test_assurance_model_ordering_and_invariants(self) -> None:
        assurance_dir = schema.SUITE_ROOT / "assurance"
        if str(assurance_dir) not in sys.path:
            sys.path.insert(0, str(assurance_dir))
        import score as assur_score  # type: ignore[import-not-found]

        out = assur_score.score_suite()
        self.assertTrue(out["calibration_present"])
        langs = out["languages"]
        profs = out["profiles"]
        self.assertGreaterEqual(len(langs), 17)
        for lid, rec in langs.items():
            self.assertGreater(rec["assurance"], 0.0, lid)
            self.assertLessEqual(rec["assurance"], 100.0, lid)
            self.assertLessEqual(rec["assurance_lo"], rec["assurance"], lid)
            self.assertLessEqual(rec["assurance"], rec["assurance_hi"], lid)

        # Structural ordering emerges organically from language safety, TCB size, and formal proofs.
        self.assertGreater(profs["disp:disp:verified"]["assurance"], profs["lean4:lean:verified"]["assurance"])
        self.assertGreater(profs["lean4:lean:verified"]["assurance"], profs["rust:rustc:dev"]["assurance"])
        self.assertGreater(profs["rust:rustc:dev"]["assurance"], profs["go:go:dev"]["assurance"])
        self.assertGreater(profs["go:go:dev"]["assurance"], profs["c:gcc:opt"]["assurance"])
        self.assertGreater(profs["c:gcc:opt"]["assurance"], profs["c:gcc:unsafe"]["assurance"])
        self.assertGreater(profs["zig:zig:opt"]["assurance"], profs["zig:zig:unsafe"]["assurance"])

        # Unproved code stays capped below max_unproved_score even with optimistic AI audit,
        # while higher Astra/Neon disagreement widens the credible interval.
        c_lang = schema.load_lang(schema.SUITE_ROOT / "langs" / "c")
        gcc = c_lang.backends["gcc"]
        clean_agree = assur_score.compute_cell_assurance(
            lang_assurance=c_lang.assurance,
            backend_assurance=gcc.assurance,
            tier1_3_passed=True,
            tier5_sanitizer_passed=True,
            panel_review={"p_defect": 0.001, "agreement": 0.98, "disagreement": 0.02, "calibrated": True, "critical_findings": 0},
        )
        clean_disagree = assur_score.compute_cell_assurance(
            lang_assurance=c_lang.assurance,
            backend_assurance=gcc.assurance,
            tier1_3_passed=True,
            tier5_sanitizer_passed=True,
            panel_review={"p_defect": 0.001, "agreement": 0.40, "disagreement": 0.60, "calibrated": True, "critical_findings": 0},
        )
        san_fail = assur_score.compute_cell_assurance(
            lang_assurance=c_lang.assurance,
            backend_assurance=gcc.assurance,
            tier1_3_passed=True,
            tier5_sanitizer_passed=False,
        )
        self.assertLessEqual(clean_agree["assurance"], 86.0)
        self.assertGreater(
            clean_disagree["assurance_hi"] - clean_disagree["assurance_lo"],
            clean_agree["assurance_hi"] - clean_agree["assurance_lo"],
        )
        self.assertLess(san_fail["assurance"], profs["c:gcc:opt"]["assurance"])

    def test_assurance_review_validation_cache_and_calibration(self) -> None:
        assurance_dir = schema.SUITE_ROOT / "assurance"
        if str(assurance_dir) not in sys.path:
            sys.path.insert(0, str(assurance_dir))
        import review as ai_review  # type: ignore[import-not-found]

        # Validation accepts valid payload with grounded line numbers and rejects out-of-range lines.
        valid = {
            "case_id": "test-cell",
            "p_defect": 0.08,
            "confidence": 0.9,
            "verdict": "clean",
            "hazards": {c: 0.02 for c in ai_review.HAZARD_CATEGORIES},
            "findings": [{"category": "memory_ub", "severity": "low", "line": 3, "summary": "Pointer arithmetic looks safe."}],
            "rationale": "Clean C implementation matching spec.",
        }
        self.assertEqual(ai_review.validate_review_payload(valid, max_line=10), [])
        bad_line = dict(valid, findings=[{"category": "memory_ub", "severity": "high", "line": 99, "summary": "Ghost line."}])
        self.assertTrue(len(ai_review.validate_review_payload(bad_line, max_line=10)) > 0)

        # Cache round-trip + calibrated Astra/Neon panel combination.
        cal_path = assurance_dir / "calibration.json"
        self.assertTrue(cal_path.is_file())
        cal = json.loads(cal_path.read_text(encoding="utf-8"))
        self.assertEqual(cal["n_calibration_cases"], 50)
        self.assertIn("gpt-6.3-astra", cal["per_model"])
        self.assertIn("gemini-4-neon", cal["per_model"])
        self.assertGreaterEqual(cal["panel"]["roc_auc"], 0.90)

        with tempfile.TemporaryDirectory(prefix="bench_rev_cache_") as td:
            rdir = Path(td)
            for model_id, p in [("gpt-6.3-astra", 0.12), ("gemini-4-neon", 0.04)]:
                ck = ai_review.review_cache_key(
                    source_sha256="a" * 64,
                    spec_sha256="b" * 64,
                    oracle_sha256="c" * 64,
                    backend_id="gcc",
                    profile_name="opt",
                    model_id=model_id,
                )
                ai_review.save_review(ck, dict(valid, model_id=model_id, p_defect=p), reviews_dir=rdir)
            loaded = ai_review.load_cached_reviews(
                source_sha256="a" * 64,
                spec_sha256="b" * 64,
                oracle_sha256="c" * 64,
                backend_id="gcc",
                profile_name="opt",
                reviews_dir=rdir,
            )
            self.assertEqual(len(loaded), 2)
            panel = ai_review.combine_panel_reviews(loaded, cal)
            self.assertTrue(panel["calibrated"])
            self.assertEqual(panel["n_models"], 2)
            self.assertGreater(panel["p_defect"], 0.0)
            self.assertLess(panel["p_defect"], 0.5)

        # Verify 50-case blind calibration set integrity on disk.
        manifest = json.loads((assurance_dir / "calibration_set" / "manifest.json").read_text(encoding="utf-8"))
        cases = manifest["cases"]
        self.assertEqual(len(cases), 50)
        self.assertEqual(sum(1 for c in cases if c["has_bug"]), 25)
        self.assertEqual(sum(1 for c in cases if not c["has_bug"]), 25)
        for c in cases:
            self.assertTrue((assurance_dir / "calibration_set" / c["source_file"]).is_file(), c["source_file"])

    def test_optional_tasks_latency_stats_and_runtime_aa_scorecard(self) -> None:
        """Optional domain tasks stay out of Pareto nTasks, latency_stats flow to suite JSON, and runtime AA dominates compile-only AA."""
        with tempfile.TemporaryDirectory(prefix="bench_opt_lat_") as td:
            root = Path(td)
            runs_dir = root / "runs"
            out_dir = root / "merged"
            suite_out = root / "bench-suite.json"
            mach = {"slug": "baremetal-x64", "arch": "x86_64", "cpu_model": "Test CPU", "env_class": "baremetal"}

            # Campaign 1: Runtime campaign with core task (nbody) for gcc+rust AND optional task (http_loopback) for gcc ONLY, plus CLEAN A/A twins.
            rt_rows = []
            for blk in range(2):
                for rnd in range(3):
                    g_nb = _make_trial("nbody:c:gcc:opt:strict-algo", "nbody", "c", "gcc", "opt", "strict-algo", block=blk, rnd=rnd, wall_ms=10.0)
                    r_nb = _make_trial("nbody:rust:rustc:opt:strict-algo", "nbody", "rust", "rustc", "opt", "strict-algo", block=blk, rnd=rnd, wall_ms=10.2)
                    g_nb_twin = dict(g_nb, is_aa_twin=True, wall_ns=10_020_000 if rnd % 2 == 0 else 9_980_000)
                    g_http = _make_trial("http_loopback:c:gcc:opt:strict-algo", "http_loopback", "c", "gcc", "opt", "strict-algo", block=blk, rnd=rnd, wall_ms=50.0)
                    g_http["latency_stats"] = {"p50_us": 20.0 + rnd, "p95_us": 35.0 + rnd, "p99_us": 42.5 + rnd, "req_per_sec": 80000.0}
                    rt_rows.extend([g_nb, g_nb_twin, r_nb, g_http])
                rt_rows.append(_make_trial("nbody:c:gcc:opt:strict-algo", "nbody", "c", "gcc", "opt", "strict-algo", kind="compile", phase="cold-build", block=blk, rnd=0, wall_ms=100.0))
                rt_rows.append(_make_trial("nbody:rust:rustc:opt:strict-algo", "nbody", "rust", "rustc", "opt", "strict-algo", kind="compile", phase="cold-build", block=blk, rnd=0, wall_ms=200.0))
            _write_campaign(
                runs_dir,
                "baremetal-x64",
                "20261231T010000Z-rt",
                mach,
                rt_rows,
                {
                    "nbody:c:gcc:opt:strict-algo": {"verified": True, "gz_bytes": 500},
                    "nbody:rust:rustc:opt:strict-algo": {"verified": True, "gz_bytes": 520},
                    "http_loopback:c:gcc:opt:strict-algo": {"verified": True, "gz_bytes": 900},
                },
                recorded_at="2026-12-31T01:00:00Z",
                workload="bench",
            )

            # Campaign 2: Compile-only (--skip-runtime) stress campaign with noisy A/A twins.
            comp_rows = []
            for blk in range(2):
                for rnd in range(3):
                    c_main = _make_trial("scale_funcs:c:gcc:opt:strict-algo", "scale_funcs", "c", "gcc", "opt", "strict-algo", kind="compile", phase="cold-build", block=blk, rnd=rnd, wall_ms=100.0)
                    c_main["scale_n"] = 32
                    c_twin = dict(c_main, is_aa_twin=True, wall_ns=150_000_000 if rnd % 2 == 0 else 70_000_000)
                    comp_rows.extend([c_main, c_twin])
            _write_campaign(
                runs_dir,
                "baremetal-x64",
                "20261231T020000Z-scale",
                mach,
                comp_rows,
                {"scale_funcs:c:gcc:opt:strict-algo": {"verified": True}},
                recorded_at="2026-12-31T02:00:00Z",
                workload="bench",
            )

            aggregate.aggregate_runs(runs_dir, out_dir, force_recompute=True, bootstrap_iters=200, export_status_suite=suite_out)
            suite = json.loads(suite_out.read_text())

            # Runtime AA verdict (CLEAN) is not clobbered by compile-only stress shard.
            self.assertEqual(suite["machineScorecard"][0]["noiseVerdict"], "CLEAN")

            # Pareto evaluates core (non-optional) tasks so Rust (nbody only) has nTasks=1 == core_tasks and is eligible.
            pareto_by_id = {p["id"]: p for p in suite["pareto"]}
            self.assertEqual(pareto_by_id["gcc:opt"]["nTasks"], 1)
            self.assertEqual(pareto_by_id["rustc:opt"]["nTasks"], 1)

            # http_loopback is exported with optional=True and latencyStats on both cell and variant.
            http_row = next(r for r in suite["runtimeMatrix"] if r["task"] == "http_loopback")
            self.assertTrue(http_row.get("optional"))
            self.assertAlmostEqual(http_row["cells"]["gcc"]["latencyStats"]["p99Us"], 43.5, places=1)
            self.assertAlmostEqual(http_row["variants"][0]["latencyStats"]["reqPerSec"], 80000.0, places=0)

    def test_pair_gcc_and_delta_status_suite_merge(self) -> None:
        """--pair-gcc injects c:gcc:opt:strict-algo for tuned/dev/verified shards, and merge_status_suite upgrades cleanly."""
        import io
        from contextlib import redirect_stdout
        import runner  # type: ignore[import-not-found]
        with tempfile.TemporaryDirectory() as td:
            out = Path(td) / "dry"
            buf = io.StringIO()
            with redirect_stdout(buf):
                rc = runner.main([
                    "--langs", "c",
                    "--tracks", "tuned",
                    "--profiles", "opt",
                    "--tasks", "nbody",
                    "--pair-gcc",
                    "--dry-run",
                    "--out-dir", str(out),
                ])
            self.assertEqual(rc, 0)
            raw_out = buf.getvalue()
            plan = json.loads(raw_out[raw_out.index("{"):])
            self.assertIn("nbody:c:gcc:opt:strict-algo", plan["runtime_cells"]["nbody"])
            self.assertTrue(any(":tuned:" in c for c in plan["runtime_cells"]["nbody"]))

        base = {
            "schema": "bench-suite-status-v1",
            "workload": "bench",
            "generatedAt": "2026-12-31T01:00:00Z",
            "latestRecordedAt": "2026-12-31T01:00:00Z",
            "gitRev": "a" * 40,
            "totalTrials": 100,
            "nMachines": 2,
            "nCampaigns": 2,
            "primaryMachine": "baremetal-x86_64",
            "coverage": {
                "tasks": [{"id": "nbody"}, {"id": "knucleotide"}],
                "backends": [{"id": "gcc", "lang": "c", "backend": "gcc", "label": "GCC"}, {"id": "mruby", "lang": "ruby", "backend": "mruby", "label": "mruby"}],
                "tracks": ["strict-algo"],
                "profiles": ["opt"],
                "scaleSizes": [32],
                "propertiesMeasured": ["Runtime"],
            },
            "machineScorecard": [
                {"machine": "baremetal-x86_64", "arch": "x86_64", "campaigns": 1, "trials": 80, "aaHalfWidthPct": 1.0, "noiseVerdict": "CLEAN"},
                {"machine": "baremetal-aarch64", "arch": "aarch64", "campaigns": 1, "trials": 20, "aaHalfWidthPct": 0.2, "noiseVerdict": "CLEAN"},
            ],
            "rankCorrelations": [],
            "pareto": [
                {"id": "gcc:opt", "lang": "c", "backend": "gcc", "label": "GCC", "mode": "opt", "safetyTier": 0, "nTasks": 2, "verifiedTasks": 0, "geomeanRatio": 1.0, "medianCompileMs": 100.0, "medianRssMb": 2.0, "isParetoOptimal": True},
                {"id": "mruby:opt", "lang": "ruby", "backend": "mruby", "label": "mruby", "mode": "opt", "safetyTier": 1, "nTasks": 1, "verifiedTasks": 0, "geomeanRatio": 20.0, "medianCompileMs": None, "medianRssMb": 4.0, "isParetoOptimal": False},
            ],
            "runtimeMatrix": [
                {
                    "task": "nbody", "name": "N-Body", "category": "numeric", "gccMs": 10.0,
                    "cells": {"gcc": {"ms": 10.0, "ratio": 1.0, "track": "strict-algo"}, "mruby": {"ms": 200.0, "ratio": 20.0, "track": "strict-algo"}},
                    "variants": [
                        {"id": "nbody:c:gcc:opt:strict-algo", "lang": "c", "backend": "gcc", "profile": "opt", "track": "strict-algo", "ms": 10.0, "ratio": 1.0, "rssMb": 2.0},
                        {"id": "nbody:ruby:mruby:opt:strict-algo", "lang": "ruby", "backend": "mruby", "profile": "opt", "track": "strict-algo", "ms": 200.0, "ratio": 20.0, "rssMb": 4.0},
                    ],
                },
                {
                    "task": "knucleotide", "name": "k-nucleotide", "category": "numeric", "gccMs": 15.0,
                    "cells": {"gcc": {"ms": 15.0, "ratio": 1.0, "track": "strict-algo"}},
                    "variants": [
                        {"id": "knucleotide:c:gcc:opt:strict-algo", "lang": "c", "backend": "gcc", "profile": "opt", "track": "strict-algo", "ms": 15.0, "ratio": 1.0, "rssMb": 2.0},
                    ],
                },
            ],
            "pmuDispVsGcc": [],
            "crossArch": {"machines": [], "rows": []},
            "scaleFuncs": {"sizes": [32], "minTrials": 2, "metric": "cpu_ms", "rows": []},
        }
        delta = {
            "schema": "bench-suite-status-v1",
            "workload": "bench",
            "generatedAt": "2026-12-31T02:00:00Z",
            "latestRecordedAt": "2026-12-31T02:00:00Z",
            "gitRev": "b" * 40,
            "totalTrials": 20,
            "nMachines": 1,
            "nCampaigns": 1,
            "primaryMachine": "baremetal-x86_64",
            "coverage": {
                "tasks": [{"id": "knucleotide"}],
                "backends": [{"id": "gcc", "lang": "c", "backend": "gcc", "label": "GCC"}, {"id": "mruby", "lang": "ruby", "backend": "mruby", "label": "mruby"}],
                "tracks": ["strict-algo", "tuned"],
                "profiles": ["opt"],
                "scaleSizes": [],
                "propertiesMeasured": ["Runtime"],
            },
            "machineScorecard": [
                {"machine": "baremetal-x86_64", "arch": "x86_64", "campaigns": 1, "trials": 20, "aaHalfWidthPct": 1.2, "noiseVerdict": "CLEAN"},
            ],
            "rankCorrelations": [],
            "pareto": [
                {"id": "mruby:opt", "lang": "ruby", "backend": "mruby", "label": "mruby", "mode": "opt", "safetyTier": 1, "nTasks": 1, "verifiedTasks": 0, "geomeanRatio": 25.0, "medianCompileMs": None, "medianRssMb": 5.0, "isParetoOptimal": False},
            ],
            "runtimeMatrix": [
                {
                    "task": "knucleotide", "name": "k-nucleotide", "category": "numeric", "gccMs": 15.1,
                    "cells": {"gcc": {"ms": 15.1, "ratio": 1.0, "track": "strict-algo"}, "mruby": {"ms": 375.0, "ratio": 25.0, "track": "strict-algo"}},
                    "variants": [
                        {"id": "knucleotide:c:gcc:opt:strict-algo", "lang": "c", "backend": "gcc", "profile": "opt", "track": "strict-algo", "ms": 15.1, "ratio": 1.0, "rssMb": 2.0},
                        {"id": "knucleotide:ruby:mruby:opt:strict-algo", "lang": "ruby", "backend": "mruby", "profile": "opt", "track": "strict-algo", "ms": 375.0, "ratio": 25.0, "rssMb": 5.0},
                    ],
                },
            ],
            "pmuDispVsGcc": [],
            "crossArch": {"machines": [], "rows": []},
            "scaleFuncs": {"sizes": [], "minTrials": None, "metric": "cpu_ms", "rows": []},
        }
        merged = aggregate.merge_status_suite(base, delta)
        ok, reasons = aggregate.check_suite_upgrade(merged, base)
        self.assertTrue(ok, reasons)
        self.assertEqual(merged["totalTrials"], 120)
        self.assertEqual(merged["nMachines"], 2)
        kn = next(r for r in merged["runtimeMatrix"] if r["task"] == "knucleotide")
        self.assertAlmostEqual(kn["cells"]["mruby"]["ratio"], 25.0)
        mp = next(p for p in merged["pareto"] if p["id"] == "mruby:opt")
        self.assertEqual(mp["nTasks"], 2)
        self.assertAlmostEqual(mp["geomeanRatio"], math.sqrt(20.0 * 25.0), places=2)

    def test_opt_in_and_requires_gpu_backends_and_cuda_strace(self) -> None:
        all_langs = schema.load_all_langs()
        b_lang = all_langs["bend2"]
        self.assertFalse(b_lang.backends["bend2"].opt_in)
        self.assertTrue(b_lang.backends["bend2_par"].opt_in)
        self.assertFalse(b_lang.backends["bend2_par"].requires_gpu)
        self.assertTrue(b_lang.backends["bend2_cuda"].opt_in)
        self.assertTrue(b_lang.backends["bend2_cuda"].requires_gpu)

        c_lang = all_langs["c"]
        self.assertTrue(c_lang.backends["nvcc"].opt_in)
        self.assertTrue(c_lang.backends["nvcc"].requires_gpu)

        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "main.bend"
            p.write_text("import Base\n")
            strict_im = schema.ImplSpec("bend2", "helloworld", "strict-algo", Path(td), p, [p])
            par_im = schema.ImplSpec("bend2", "binarytrees", "tuned", Path(td), p, [p], variant="par", badges=["par"], backends=["bend2_par"])
            gpu_im = schema.ImplSpec("bend2", "mandelbrot", "tuned", Path(td), p, [p], variant="gpu", badges=["gpu"], backends=["bend2_cuda"])
            self.assertTrue(schema.backend_matches_impl(b_lang.backends["bend2"], strict_im))
            self.assertFalse(schema.backend_matches_impl(b_lang.backends["bend2_par"], strict_im))
            self.assertFalse(schema.backend_matches_impl(b_lang.backends["bend2_cuda"], strict_im))
            self.assertTrue(schema.backend_matches_impl(b_lang.backends["bend2_par"], par_im))
            self.assertFalse(schema.backend_matches_impl(b_lang.backends["bend2"], par_im))
            self.assertTrue(schema.backend_matches_impl(b_lang.backends["bend2_cuda"], gpu_im))
            self.assertTrue(runner._has_parallel_badge(par_im))
            self.assertTrue(runner._has_parallel_badge(gpu_im))

        with unittest.mock.patch.object(schema, "has_cuda_gpu", return_value=False):
            self.assertIsNone(schema.probe_backend(c_lang, c_lang.backends["nvcc"]))
            self.assertIsNone(schema.probe_backend(b_lang, b_lang.backends["bend2_cuda"]))

        # CUDA driver MPS control socket probe is allowed; external sockets remain forbidden.
        cuda_trace = (
            '1234 execve("./bin", ["./bin", "7"], 0x7fff) = 0\n'
            '[pid 1235] socket(AF_UNIX, SOCK_SEQPACKET|SOCK_CLOEXEC, 0) = 8\n'
            '[pid 1235] connect(8, {sa_family=AF_UNIX, sun_path="/tmp/nvidia-mps/control"}, 26) = -1 ENOENT\n'
        )
        c_cnt, c_viols = verify.analyze_strace_log(cuda_trace)
        self.assertEqual(c_cnt, 1)
        self.assertEqual(c_viols, [])


if __name__ == "__main__":
    unittest.main()
