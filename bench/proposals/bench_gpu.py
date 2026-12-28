#!/usr/bin/env python
"""GPU CUDA benchmark suite for local proposal ranking, policy beam search, and embedding retrieval.

Measures throughput (proposals/sec), batching & KV-cache speedups, GPU utilization,
unified memory headroom, and hit-rate vs deterministic local/structural orderings.
"""

from __future__ import annotations

import argparse
import gc
import json
import subprocess
import threading
from pathlib import Path
from statistics import median
from time import perf_counter_ns

import embed_rank
import laws
import propose
import rank

GROUND_TRUTH = {
    "frames": ("sacoasbc", 10),
    "reverse": ("sacsbsac", 3),
    "duplicate": ("sacsasbc", 1),
}


def read_mem_available_gib() -> float:
    for line in Path("/proc/meminfo").read_text().splitlines():
        if line.startswith("MemAvailable:"):
            return int(line.split()[1]) / (1024 * 1024)
    raise RuntimeError("MemAvailable not found in /proc/meminfo")


def read_mem_total_gib() -> float:
    for line in Path("/proc/meminfo").read_text().splitlines():
        if line.startswith("MemTotal:"):
            return int(line.split()[1]) / (1024 * 1024)
    return 0.0


def read_vm_hwm_mib() -> float:
    for line in Path("/proc/self/status").read_text().splitlines():
        if line.startswith("VmHWM:"):
            return int(line.split()[1]) / 1024.0
    return 0.0


class GpuTelemetrySampler:
    """Samples nvidia-smi GPU utilization, power, and temperature on a background thread."""

    def __init__(self, interval_s: float = 0.1):
        self.interval_s = interval_s
        self._stop = threading.Event()
        self._thread: threading.Thread | None = None
        self.samples: list[tuple[float, float, float]] = []

    def _poll(self):
        while not self._stop.is_set():
            try:
                out = subprocess.run(
                    [
                        "nvidia-smi",
                        "--query-gpu=utilization.gpu,power.draw,temperature.gpu",
                        "--format=csv,noheader,nounits",
                    ],
                    text=True,
                    capture_output=True,
                    timeout=2,
                    check=False,
                ).stdout.strip()
                if out:
                    parts = [p.strip() for p in out.splitlines()[0].split(",")]
                    if len(parts) >= 3:
                        util = float(parts[0])
                        power = float(parts[1]) if parts[1] not in ("N/A", "[N/A]") else 0.0
                        temp = float(parts[2]) if parts[2] not in ("N/A", "[N/A]") else 0.0
                        self.samples.append((util, power, temp))
            except (OSError, ValueError, subprocess.TimeoutExpired):
                pass
            self._stop.wait(self.interval_s)

    def __enter__(self):
        self.samples.clear()
        self._stop.clear()
        self._thread = threading.Thread(target=self._poll, daemon=True)
        self._thread.start()
        return self

    def __exit__(self, *_exc):
        self._stop.set()
        if self._thread is not None:
            self._thread.join(timeout=2)

    def summary(self) -> dict:
        if not self.samples:
            return dict(samples=0, gpu_util_mean_pct=None, gpu_util_peak_pct=None,
                        power_peak_w=None, temp_peak_c=None)
        utils = [s[0] for s in self.samples]
        powers = [s[1] for s in self.samples]
        temps = [s[2] for s in self.samples]
        return dict(
            samples=len(self.samples),
            gpu_util_mean_pct=round(sum(utils) / len(utils), 1),
            gpu_util_peak_pct=round(max(utils), 1),
            power_peak_w=round(max(powers), 2),
            temp_peak_c=round(max(temps), 1),
        )


def make_policy_prompts(count: int) -> list[str]:
    """Generate realistic Disp recursive optimizer prompts matching lib/legacy_compiler/flywheel/recursive.disp."""
    exclusions = ["*BOIEAL/RXM", "*B/X", "*BO/X", "*B/RXM", "*E/X", "*BOI/RX", "*BI/XM", "*BOEA/RX"]
    examples_pool = [
        "arity 1 winner B/X\narity 2 winner O/X\n",
        "arity 1 winner E/X\narity 1 winner B/R\n",
        "arity 2 winner I/X\narity 1 winner A/M\n",
        "arity 1 winner B/X\narity 2 winner L/R\n",
    ]
    prompts = []
    for i in range(count):
        excl = exclusions[i % len(exclusions)]
        ex = examples_pool[i % len(examples_pool)]
        prompts.append(
            f"Suggest 3 distinct policies, one per line. Exclude {excl}.\n"
            "Use *P/E with nonempty ordered subsets P of BOIEAL and E of RXM.\n"
            "Passes in order are base, optimize, inline, e-graph, accumulator, linear memory.\n"
            "Emitters are raw, optimized, memoized. Return only the policies.\n"
            + ex
        )
    return prompts


def rank_of(keys: list[str], target: str) -> int:
    return keys.index(target) + 1


def eval_ordering_quality(label: str, by_case: dict[str, list[str]], fuel: int = 6) -> dict:
    ranks = {}
    hits = 0
    rr_sum = 0.0
    for case, (truth, _native_rank) in GROUND_TRUTH.items():
        pos = rank_of(by_case[case], truth)
        ranks[case] = pos
        if pos <= fuel:
            hits += 1
        rr_sum += 1.0 / pos
    return dict(
        method=label,
        ranks=ranks,
        hit_at_6=hits,
        total_cases=len(GROUND_TRUTH),
        hit_rate_at_6=round(hits / len(GROUND_TRUTH), 4),
        mrr=round(rr_sum / len(GROUND_TRUTH), 4),
    )


def bench_qwen_rank(tokenizer, model, device: str, repeats: int) -> dict:
    import torch

    cases = list(GROUND_TRUTH.keys())
    sweeps = []

    # Warmup
    rank.score_candidates_loaded(tokenizer, model, device, batch=54, case="frames", kv_cache=True)
    rank.score_candidates_loaded(tokenizer, model, device, batch=16, case="frames", kv_cache=False)

    configs = [
        (False, 1),
        (False, 8),
        (False, 16),
        (False, 32),
        (False, 64),
        (False, 108),
        (False, 216),
        (True, 1),
        (True, 8),
        (True, 16),
        (True, 32),
        (True, 54),
        (True, 108),
    ]
    baseline_rankings: dict[str, list] = {}
    kv_rankings_by_batch: dict[int, dict[str, list]] = {16: {}, 54: {}, 108: {}}

    for kv_cache, batch in configs:
        if device.startswith("cuda"):
            torch.cuda.reset_peak_memory_stats(device)
        case_times_ms = []
        with GpuTelemetrySampler() as tel:
            for rep in range(repeats):
                for case in cases:
                    ranking, inf_ns = rank.score_candidates_loaded(
                        tokenizer, model, device, batch=batch, case=case, kv_cache=kv_cache
                    )
                    case_times_ms.append(inf_ns / 1e6)
                    if rep == 0 and not kv_cache and batch == 16:
                        baseline_rankings[case] = ranking
                    if rep == 0 and kv_cache and batch in kv_rankings_by_batch:
                        kv_rankings_by_batch[batch][case] = ranking
        med_ms = median(case_times_ms)
        mean_ms = sum(case_times_ms) / len(case_times_ms)
        props_per_sec = 216.0 / (med_ms / 1000.0)
        peak_alloc = torch.cuda.max_memory_allocated(device) / (1024 * 1024) if device.startswith("cuda") else 0.0
        peak_res = torch.cuda.max_memory_reserved(device) / (1024 * 1024) if device.startswith("cuda") else 0.0
        sweeps.append(dict(
            kv_cache=kv_cache,
            batch=batch,
            median_ms_per_case=round(med_ms, 2),
            mean_ms_per_case=round(mean_ms, 2),
            proposals_per_sec=round(props_per_sec, 1),
            cuda_peak_alloc_mib=round(peak_alloc, 1),
            cuda_peak_reserved_mib=round(peak_res, 1),
            telemetry=tel.summary(),
        ))

    # Sustained high-utilization run at best kv_cache config (batch=108) for telemetry accuracy.
    if device.startswith("cuda"):
        torch.cuda.reset_peak_memory_stats(device)
    sustained_cases = 24
    with GpuTelemetrySampler(0.05) as tel:
        t0 = perf_counter_ns()
        for i in range(sustained_cases):
            rank.score_candidates_loaded(
                tokenizer, model, device, batch=108, case=cases[i % len(cases)], kv_cache=True
            )
        rank._sync(torch, device)
        sustained_s = (perf_counter_ns() - t0) / 1e9
    sustained = dict(
        cases=sustained_cases,
        total_proposals=sustained_cases * 216,
        wall_s=round(sustained_s, 3),
        proposals_per_sec=round(sustained_cases * 216 / sustained_s, 1),
        cuda_peak_alloc_mib=round(torch.cuda.max_memory_allocated(device) / (1024 * 1024), 1)
        if device.startswith("cuda") else 0.0,
        telemetry=tel.summary(),
    )

    # Numerical fidelity checks separating KV-cache error (same b=16) from batch-size drift (b=54, b=108).
    def compare_rankings(target_rankings: dict[str, list]) -> dict:
        out = {}
        for case in cases:
            base_map = {k: sc for sc, (k, _, _) in baseline_rankings[case]}
            kv_map = {k: sc for sc, (k, _, _) in target_rankings[case]}
            max_diff = max(abs(base_map[k] - kv_map[k]) for k in base_map)
            base_keys = [k for _, (k, _, _) in baseline_rankings[case]]
            kv_keys = [k for _, (k, _, _) in target_rankings[case]]
            truth = GROUND_TRUTH[case][0]
            out[case] = dict(
                max_abs_logp_diff=round(max_diff, 5),
                top6_base=base_keys[:6],
                top6_kv=kv_keys[:6],
                top6_exact_match=base_keys[:6] == kv_keys[:6],
                top6_overlap=len(set(base_keys[:6]) & set(kv_keys[:6])),
                truth_rank_base=rank_of(base_keys, truth),
                truth_rank_kv=rank_of(kv_keys, truth),
            )
        return out

    fidelity_by_batch = {
        f"b{b}": compare_rankings(kv_rankings_by_batch[b])
        for b in (16, 54, 108)
    }
    kv_rankings = kv_rankings_by_batch[108]

    return dict(
        sweeps=sweeps,
        sustained_kv_b108=sustained,
        fidelity=fidelity_by_batch["b108"],
        fidelity_by_batch=fidelity_by_batch,
        rankings_kv={c: [k for _, (k, _, _) in kv_rankings[c]] for c in cases},
        rankings_base={c: [k for _, (k, _, _) in baseline_rankings[c]] for c in cases},
    )


def bench_qwen_propose(tokenizer, model, device: str, repeats: int) -> dict:
    import torch

    prompt0 = make_policy_prompts(1)[0]
    # Warmup
    propose.generate_batch_cached([prompt0], tokenizer, model, device, width=12)

    single_sweeps = []
    for beam in (8, 12, 16, 32):
        if device.startswith("cuda"):
            torch.cuda.reset_peak_memory_stats(device)
        # Baseline (no KV cache)
        base_times = []
        base_pol = None
        for _ in range(repeats):
            score_fn = propose.ranker_loaded(tokenizer, model, device, prompt0)
            propose._sync(torch, device)
            t0 = perf_counter_ns()
            base_pol = propose.generate(prompt0, score_fn, beam)
            propose._sync(torch, device)
            base_times.append((perf_counter_ns() - t0) / 1e6)

        # Optimized incremental KV cache
        kv_times = []
        kv_pol = None
        for _ in range(repeats):
            propose._sync(torch, device)
            t0 = perf_counter_ns()
            kv_pol = propose.generate_batch_cached([prompt0], tokenizer, model, device, beam)[0]
            propose._sync(torch, device)
            kv_times.append((perf_counter_ns() - t0) / 1e6)

        base_med = median(base_times)
        kv_med = median(kv_times)
        single_sweeps.append(dict(
            beam=beam,
            baseline_ms=round(base_med, 2),
            kv_cache_ms=round(kv_med, 2),
            speedup_x=round(base_med / kv_med, 2),
            kv_policies_per_sec=round(3.0 / (kv_med / 1000.0), 1),
            exact_policy_match=base_pol == kv_pol,
            baseline_policies=base_pol,
            kv_policies=kv_pol,
            cuda_peak_alloc_mib=round(torch.cuda.max_memory_allocated(device) / (1024 * 1024), 1)
            if device.startswith("cuda") else 0.0,
        ))

    # Reference policies for all 8 distinct prompt templates (unequal lengths exercise left-padding).
    distinct_prompts = make_policy_prompts(8)
    distinct_lengths = [len(propose.encode_prompt(tokenizer, p)) for p in distinct_prompts]
    ref_uncached = [
        propose.generate(p, propose.ranker_loaded(tokenizer, model, device, p), 12)
        for p in distinct_prompts
    ]
    ref_single_kv = [
        propose.generate_batch_cached([p], tokenizer, model, device, width=12)[0]
        for p in distinct_prompts
    ]

    # Multi-prompt batched KV-cache beam search sweep at beam=12.
    batch_sweeps = []
    for num_prompts in (1, 4, 8, 16, 32):
        prompts = make_policy_prompts(num_prompts)
        if device.startswith("cuda"):
            torch.cuda.reset_peak_memory_stats(device)
        times_ms = []
        out = []
        with GpuTelemetrySampler(0.05) as tel:
            for _ in range(max(repeats, 3)):
                propose._sync(torch, device)
                t0 = perf_counter_ns()
                out = propose.generate_batch_cached(prompts, tokenizer, model, device, width=12)
                propose._sync(torch, device)
                times_ms.append((perf_counter_ns() - t0) / 1e6)
                assert len(out) == num_prompts and all(len(p) == 3 for p in out)
        matched_uncached = sum(1 for i, pols in enumerate(out) if pols == ref_uncached[i % len(ref_uncached)])
        matched_single_kv = sum(1 for i, pols in enumerate(out) if pols == ref_single_kv[i % len(ref_single_kv)])
        top1_uncached = sum(1 for i, pols in enumerate(out) if pols[0] == ref_uncached[i % len(ref_uncached)][0])
        med_ms = median(times_ms)
        req_per_sec = num_prompts / (med_ms / 1000.0)
        pol_per_sec = (3 * num_prompts) / (med_ms / 1000.0)
        batch_sweeps.append(dict(
            num_prompts=num_prompts,
            beam=12,
            total_parallel_beams=num_prompts * 12,
            median_batch_ms=round(med_ms, 2),
            ms_per_prompt=round(med_ms / num_prompts, 2),
            requests_per_sec=round(req_per_sec, 1),
            proposals_per_sec=round(pol_per_sec, 1),
            top1_matched_vs_uncached=f"{top1_uncached}/{num_prompts}",
            matched_vs_uncached=f"{matched_uncached}/{num_prompts}",
            exact_match_vs_uncached=matched_uncached == num_prompts,
            matched_vs_single_kv=f"{matched_single_kv}/{num_prompts}",
            exact_match_vs_single_kv=matched_single_kv == num_prompts,
            cuda_peak_alloc_mib=round(torch.cuda.max_memory_allocated(device) / (1024 * 1024), 1)
            if device.startswith("cuda") else 0.0,
            telemetry=tel.summary(),
        ))

    single_kv_matches = sum(1 for u, s in zip(ref_uncached, ref_single_kv, strict=True) if u == s)
    return dict(
        distinct_prompt_token_lengths=distinct_lengths,
        single_kv_vs_uncached=f"{single_kv_matches}/{len(distinct_prompts)}",
        single_prompt_sweeps=single_sweeps,
        multi_prompt_batch_sweeps=batch_sweeps,
    )


def bench_minilm(model_path: Path, device: str, repeats: int) -> dict:
    import torch

    t0 = perf_counter_ns()
    tokenizer, model = embed_rank.load_encoder(model_path, device)
    embed_rank._sync(torch, device)
    setup_ms = (perf_counter_ns() - t0) / 1e6

    cases = list(GROUND_TRUTH.keys())
    # Warmup
    embed_rank.rank_equations_loaded(tokenizer, model, device, "frames", batch=216)

    rankings = {}
    eq_times = []
    for rep in range(max(repeats, 5)):
        for case in cases:
            ranking, inf_ns = embed_rank.rank_equations_loaded(tokenizer, model, device, case, batch=216)
            eq_times.append(inf_ns / 1e6)
            if rep == 0:
                rankings[case] = [k for _, (k, _, _) in ranking]
    eq_med_ms = median(eq_times)

    # Large candidate-bank retrieval sweep (4,096 candidates).
    base_texts = [f"{left} = {right}" for _, left, right in rank.candidates()]
    bank_size = 4096
    bank = [base_texts[i % len(base_texts)] + f" /* rule {i} */" for i in range(bank_size)]
    queries = [rank.prompt(c) for c in cases]
    q_emb = embed_rank.encode_texts(tokenizer, model, device, queries, batch=len(queries))

    bank_sweeps = []
    for batch in (16, 64, 256, 512, 1024):
        if device.startswith("cuda"):
            torch.cuda.reset_peak_memory_stats(device)
        times_ms = []
        with GpuTelemetrySampler(0.05) as tel:
            for _ in range(max(repeats, 3)):
                embed_rank._sync(torch, device)
                ts = perf_counter_ns()
                c_emb = embed_rank.encode_texts(tokenizer, model, device, bank, batch=batch)
                _scores = (c_emb @ q_emb.T).topk(6, dim=0)
                embed_rank._sync(torch, device)
                times_ms.append((perf_counter_ns() - ts) / 1e6)
        med_ms = median(times_ms)
        bank_sweeps.append(dict(
            bank_size=bank_size,
            batch=batch,
            median_ms=round(med_ms, 2),
            embeddings_per_sec=round(bank_size / (med_ms / 1000.0), 1),
            cuda_peak_alloc_mib=round(torch.cuda.max_memory_allocated(device) / (1024 * 1024), 1)
            if device.startswith("cuda") else 0.0,
            telemetry=tel.summary(),
        ))

    return dict(
        model=model_path.name,
        setup_ms=round(setup_ms, 1),
        eq_216_median_ms=round(eq_med_ms, 2),
        eq_216_proposals_per_sec=round(216.0 / (eq_med_ms / 1000.0), 1),
        rankings=rankings,
        bank_4096_sweeps=bank_sweeps,
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--qwen-model", type=Path, required=True, help="path to local causal LM directory")
    parser.add_argument("--embed-model", type=Path, required=True, help="path to local embedding model directory")
    parser.add_argument("--device", default="cuda")
    parser.add_argument("--repeats", type=int, default=3)
    parser.add_argument("--min-mem-gib", type=float, default=50.0,
                        help="require MemAvailable above this threshold before starting GPU runs")
    parser.add_argument("--out", type=Path, help="optional JSON output file")
    args = parser.parse_args()

    mem_before = read_mem_available_gib()
    if mem_before < args.min_mem_gib:
        raise SystemExit(
            f"refusing GPU run: MemAvailable {mem_before:.1f} GiB < {args.min_mem_gib:.1f} GiB"
        )

    import torch
    import transformers

    gpu_name = torch.cuda.get_device_name(0) if args.device.startswith("cuda") and torch.cuda.is_available() else "cpu"

    # Load Qwen once and benchmark both rank.py and propose.py.
    t0 = perf_counter_ns()
    q_tok, q_model = rank.load_model(args.qwen_model, args.device)
    rank._sync(torch, args.device)
    qwen_setup_ms = (perf_counter_ns() - t0) / 1e6
    mem_after_qwen = read_mem_available_gib()

    qwen_rank = bench_qwen_rank(q_tok, q_model, args.device, args.repeats)
    qwen_propose = bench_qwen_propose(q_tok, q_model, args.device, args.repeats)
    qwen_peaks = [
        *[s["cuda_peak_alloc_mib"] for s in qwen_rank["sweeps"]],
        qwen_rank["sustained_kv_b108"]["cuda_peak_alloc_mib"],
        *[s["cuda_peak_alloc_mib"] for s in qwen_propose["single_prompt_sweeps"]],
        *[s["cuda_peak_alloc_mib"] for s in qwen_propose["multi_prompt_batch_sweeps"]],
    ]
    qwen_mem_peak_mib = round(max(qwen_peaks, default=0.0), 1)

    # Free Qwen before loading MiniLM so memory accounting is clean.
    del q_model, q_tok
    gc.collect()
    if args.device.startswith("cuda"):
        torch.cuda.empty_cache()

    minilm = bench_minilm(args.embed_model, args.device, args.repeats)
    mem_after = read_mem_available_gib()

    # Deterministic baselines & hit-rate comparison table.
    all_keys = [k for k, _, _ in rank.candidates()]
    struct_order = sorted(all_keys, key=laws.structural)
    mixed_struct = laws.interleave(struct_order)
    cases = list(GROUND_TRUTH.keys())

    quality_table = [
        dict(
            method="native_default_order",
            ranks={c: GROUND_TRUTH[c][1] for c in cases},
            hit_at_6=sum(1 for c in cases if GROUND_TRUTH[c][1] <= 6),
            total_cases=len(cases),
            hit_rate_at_6=round(sum(1 for c in cases if GROUND_TRUTH[c][1] <= 6) / len(cases), 4),
            mrr=round(sum(1.0 / GROUND_TRUTH[c][1] for c in cases) / len(cases), 4),
        ),
        eval_ordering_quality("structural_heuristic", {c: struct_order for c in cases}),
        eval_ordering_quality("mixed_structural", {c: mixed_struct for c in cases}),
        eval_ordering_quality("qwen3_0.6b_base", qwen_rank["rankings_base"]),
        eval_ordering_quality("qwen3_0.6b_kv", qwen_rank["rankings_kv"]),
        eval_ordering_quality("mixed_qwen3_0.6b_kv",
                              {c: laws.interleave(qwen_rank["rankings_kv"][c]) for c in cases}),
        eval_ordering_quality("minilm_l6_v2", minilm["rankings"]),
        eval_ordering_quality("mixed_minilm_l6_v2",
                              {c: laws.interleave(minilm["rankings"][c]) for c in cases}),
    ]

    report = dict(
        environment=dict(
            device=args.device,
            gpu_name=gpu_name,
            torch_version=torch.__version__,
            transformers_version=transformers.__version__,
            mem_total_gib=round(read_mem_total_gib(), 2),
            mem_available_before_gib=round(mem_before, 2),
            mem_available_after_qwen_load_gib=round(mem_after_qwen, 2),
            mem_available_after_gib=round(mem_after, 2),
            process_vm_hwm_mib=round(read_vm_hwm_mib(), 1),
            qwen_cuda_peak_alloc_mib=qwen_mem_peak_mib,
        ),
        qwen_model=args.qwen_model.name,
        qwen_setup_ms=round(qwen_setup_ms, 1),
        qwen_rank=dict(
            sweeps=qwen_rank["sweeps"],
            sustained_kv_b108=qwen_rank["sustained_kv_b108"],
            fidelity=qwen_rank["fidelity"],
            fidelity_by_batch=qwen_rank["fidelity_by_batch"],
        ),
        qwen_propose=qwen_propose,
        minilm_embed=dict(
            model=minilm["model"],
            setup_ms=minilm["setup_ms"],
            eq_216_median_ms=minilm["eq_216_median_ms"],
            eq_216_proposals_per_sec=minilm["eq_216_proposals_per_sec"],
            bank_4096_sweeps=minilm["bank_4096_sweeps"],
        ),
        quality_vs_deterministic=quality_table,
    )

    payload = json.dumps(report, indent=2)
    if args.out:
        args.out.write_text(payload + "\n")
    print(payload)


if __name__ == "__main__":
    main()
