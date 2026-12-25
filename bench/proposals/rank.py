#!/usr/bin/env python
"""Rank the two-operator grammar from the semantics of the training functions."""

from __future__ import annotations

import argparse
import json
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


def rank(model_path: Path, device: str, batch: int, case: str):
    import torch
    from transformers import AutoModelForCausalLM, AutoTokenizer

    start = perf_counter_ns()
    tokenizer = AutoTokenizer.from_pretrained(model_path, local_files_only=True)
    model = AutoModelForCausalLM.from_pretrained(model_path, local_files_only=True, dtype="auto")
    model.to(device).eval()
    context = tokenizer.apply_chat_template(
        [{"role": "user", "content": prompt(case)}], tokenize=False, enable_thinking=False, add_generation_prompt=True)
    rows = list(candidates())
    inputs = []
    for key, left, right in rows:
        prefix = tokenizer.encode(context + left + " =", add_special_tokens=False)
        suffix = tokenizer.encode(" " + right + "\n", add_special_tokens=False)
        inputs.append((prefix + suffix, len(prefix)))
    loaded = perf_counter_ns()
    scores = []
    with torch.inference_mode():
        for i in range(0, len(rows), batch):
            group = inputs[i:i + batch]
            longest = max(len(seq) for seq, _ in group)
            ids = torch.tensor([seq + [0] * (longest - len(seq)) for seq, _ in group], device=device)
            start_at = min(pos for _, pos in group)
            # Causal attention cannot see the right padding. Score only the answer tokens.
            logits = model(ids[:, :-1], use_cache=False, logits_to_keep=longest-start_at).logits
            values = torch.nn.functional.cross_entropy(
                logits.float().transpose(1, 2), ids[:, start_at:], reduction="none")
            scores.extend(-sum(row[pos-start_at:len(seq)-start_at])
                          for row, (seq, pos) in zip(values.tolist(), group, strict=True))
    ranking = sorted(zip(scores, rows, strict=True), reverse=True)
    return dict(case=case, model=model_path.name, prompt=prompt(case), setup_ns=loaded-start, inference_ns=perf_counter_ns()-loaded,
                ranking=[dict(key=key, left=left, right=right, logp=score)
                         for score, (key, left, right) in ranking])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--model", type=Path, required=True)
    parser.add_argument("--case", choices=OPERATIONS, default="frames")
    parser.add_argument("--device", default="cuda")
    parser.add_argument("--batch", type=int, default=16)
    args = parser.parse_args()
    if args.batch < 1:
        parser.error("batch size must be positive")
    print(json.dumps(rank(args.model, args.device, args.batch, args.case), allow_nan=False))


if __name__ == "__main__":
    main()
