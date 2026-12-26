#!/usr/bin/env python
"""Rank the two-operator grammar from the semantics of the training functions."""

from __future__ import annotations

import argparse
import json
from collections import defaultdict
from itertools import permutations, product
from pathlib import Path
from time import perf_counter_ns


def candidates():
    """Explicit branch of Schema.space. The two possible contexts have equal prior."""
    for context, expr in (("sac", "finish(join(a, b), c)"), ("sca", "finish(c, join(a, b))")):
        for a, b, c in permutations("abc"):
            for f, g in product("osp", repeat=2):
                names = dict(o="join", s="finish", p="cons")
                yield context + f + g + a + b + c, expr, f"{names[f]}({names[g]}({a}, {b}), {c})"
                yield context + f + a + g + b + c, expr, f"{names[f]}({a}, {names[g]}({b}, {c}))"


OPERATIONS = {
    "frames": "concatenates x, the singleton [0], and y.",
    "reverse": "reverses x, then concatenates that reversed list with y.",
    "duplicate": "repeats each element of x twice in order, then concatenates the result with y.",
}


def prompt(case):
    return f"""Find a list identity valid for all lists a, b and c.
join(x, y) concatenates x and y.
finish(x, y) {OPERATIONS[case]}
cons(x, y) places the element x at the front of y.
Rewrite the given expression without building the intermediate list join(a, b).
Use each variable exactly once. Answer with just the equivalent expression."""


def _sync(torch, device: str):
    if str(device).startswith("cuda") and torch.cuda.is_available():
        torch.cuda.synchronize(device)


def _expand_kv_cache(prefix_cache, batch_size: int):
    from transformers import DynamicCache

    batch_cache = DynamicCache()
    layers = getattr(prefix_cache, "layers", None)
    if layers is not None:
        for layer_idx, layer in enumerate(layers):
            k = layer.keys.expand(batch_size, -1, -1, -1).contiguous()
            v = layer.values.expand(batch_size, -1, -1, -1).contiguous()
            batch_cache.update(k, v, layer_idx)
    else:
        for layer_idx, (k, v) in enumerate(prefix_cache):
            batch_cache.update(
                k.expand(batch_size, -1, -1, -1).contiguous(),
                v.expand(batch_size, -1, -1, -1).contiguous(),
                layer_idx,
            )
    return batch_cache


def load_model(model_path: Path, device: str):
    from transformers import AutoModelForCausalLM, AutoTokenizer

    tokenizer = AutoTokenizer.from_pretrained(model_path, local_files_only=True)
    model = AutoModelForCausalLM.from_pretrained(model_path, local_files_only=True, dtype="auto")
    model.to(device).eval()
    return tokenizer, model


def score_candidates_loaded(
    tokenizer,
    model,
    device: str,
    batch: int,
    case: str,
    kv_cache: bool = True,
):
    import torch

    rows = list(candidates())
    context = tokenizer.apply_chat_template(
        [{"role": "user", "content": prompt(case)}],
        tokenize=False,
        enable_thinking=False,
        add_generation_prompt=True,
    )
    grouped: dict[str, list[tuple[int, list[int]]]] = defaultdict(list)
    for idx, (_key, left, right) in enumerate(rows):
        suffix = tokenizer.encode(" " + right + "\n", add_special_tokens=False)
        grouped[left].append((idx, suffix))
    prefixes = {
        left: tokenizer.encode(context + left + " =", add_special_tokens=False)
        for left in grouped
    }

    scores = [0.0] * len(rows)
    _sync(torch, device)
    t0 = perf_counter_ns()
    with torch.inference_mode():
        if kv_cache:
            for left, items in grouped.items():
                prefix = prefixes[left]
                prefix_len = len(prefix)
                p_ids = torch.tensor([prefix], device=device, dtype=torch.long)
                p_out = model(p_ids, use_cache=True, logits_to_keep=1)
                first_logit = p_out.logits
                prefix_cache = p_out.past_key_values
                for i in range(0, len(items), batch):
                    group = items[i:i + batch]
                    bsz = len(group)
                    max_m = max(len(suf) for _, suf in group)
                    suf_ids = torch.tensor(
                        [suf + [0] * (max_m - len(suf)) for _, suf in group],
                        device=device,
                        dtype=torch.long,
                    )
                    mask = torch.tensor(
                        [[1.0] * len(suf) + [0.0] * (max_m - len(suf)) for _, suf in group],
                        device=device,
                        dtype=torch.float32,
                    )
                    if max_m > 1:
                        batch_cache = _expand_kv_cache(prefix_cache, bsz)
                        cpos = torch.arange(prefix_len, prefix_len + max_m - 1, device=device)
                        s_out = model(
                            suf_ids[:, :-1],
                            past_key_values=batch_cache,
                            cache_position=cpos,
                            use_cache=True,
                        )
                        logits = torch.cat([first_logit.expand(bsz, 1, -1), s_out.logits], dim=1)
                    else:
                        logits = first_logit.expand(bsz, 1, -1)
                    nll = torch.nn.functional.cross_entropy(
                        logits.float().transpose(1, 2), suf_ids, reduction="none"
                    )
                    batch_scores = (-(nll * mask).sum(dim=1)).tolist()
                    for (orig_idx, _), sc in zip(group, batch_scores, strict=True):
                        scores[orig_idx] = sc
        else:
            inputs = [(prefixes[left] + suf, len(prefixes[left]), orig_idx)
                      for left, items in grouped.items()
                      for orig_idx, suf in items]
            for i in range(0, len(inputs), batch):
                group = inputs[i:i + batch]
                longest = max(len(seq) for seq, _, _ in group)
                ids = torch.tensor(
                    [seq + [0] * (longest - len(seq)) for seq, _, _ in group],
                    device=device,
                    dtype=torch.long,
                )
                start_at = min(pos for _, pos, _ in group)
                # Causal attention cannot see the right padding. Score only the answer tokens.
                logits = model(ids[:, :-1], use_cache=False, logits_to_keep=longest - start_at).logits
                values = torch.nn.functional.cross_entropy(
                    logits.float().transpose(1, 2), ids[:, start_at:], reduction="none"
                )
                cols = torch.arange(start_at, longest, device=device).unsqueeze(0)
                starts = torch.tensor([[pos] for _, pos, _ in group], device=device)
                ends = torch.tensor([[len(seq)] for seq, _, _ in group], device=device)
                mask = ((cols >= starts) & (cols < ends)).float()
                batch_scores = (-(values * mask).sum(dim=1)).tolist()
                for (_, _, orig_idx), sc in zip(group, batch_scores, strict=True):
                    scores[orig_idx] = sc
    _sync(torch, device)
    inf_ns = perf_counter_ns() - t0
    ranking = sorted(zip(scores, rows, strict=True), reverse=True)
    return ranking, inf_ns


def rank(model_path: Path, device: str, batch: int, case: str, kv_cache: bool = True):
    start = perf_counter_ns()
    tokenizer, model = load_model(model_path, device)
    loaded = perf_counter_ns()
    ranking, inf_ns = score_candidates_loaded(tokenizer, model, device, batch, case, kv_cache=kv_cache)
    return dict(
        case=case,
        model=model_path.name,
        prompt=prompt(case),
        setup_ns=loaded - start,
        inference_ns=inf_ns,
        ranking=[
            dict(key=key, left=left, right=right, logp=score)
            for score, (key, left, right) in ranking
        ],
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--model", type=Path, required=True)
    parser.add_argument("--case", choices=OPERATIONS, default="frames")
    parser.add_argument("--device", default="cuda")
    parser.add_argument("--batch", type=int, default=54)
    parser.add_argument("--kv-cache", action=argparse.BooleanOptionalAction, default=True,
                        help="prefill shared LHS prefixes once and reuse their KV cache across batches")
    args = parser.parse_args()
    if args.batch < 1:
        parser.error("batch size must be positive")
    print(json.dumps(rank(args.model, args.device, args.batch, args.case, kv_cache=args.kv_cache), allow_nan=False))


if __name__ == "__main__":
    main()
