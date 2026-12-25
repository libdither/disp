#!/usr/bin/env python
"""Rank legal Disp optimizer policies with an offline causal language model."""

from __future__ import annotations

import argparse
import json
import re
import sys
from pathlib import Path
from time import perf_counter_ns

PASSES = "BOIEAL"
EMITTERS = "RXM"


def request(prompt: str) -> tuple[int, str]:
    match = re.match(r"Suggest ([1-5]) distinct policies, one per line\. Exclude (\S+)\.\n", prompt)
    if match:
        return int(match[1]), match[2]
    if prompt.startswith("Suggest one search policy "):
        return 1, ""
    raise ValueError("expected a recursive optimizer request")


def choices(prefix: str) -> str:
    left, slash, right = prefix[1:].partition("/")
    letters, used, end = (EMITTERS, right, "\n") if slash else (PASSES, left, "/")
    return "".join(x for x in letters if x not in used) + (end if used else "")


def generate(prompt: str, score, width: int) -> list[str]:
    """Constrain each symbol during beam search. Never interpret model text as source."""
    slots, excluded = request(prompt)
    if width <= slots:
        raise ValueError("beam must be wider than the requested batch")
    active = [(0.0, "*")]
    complete = []
    for _ in range(len(PASSES) + len(EMITTERS) + 2):
        if not active:
            break
        next_beam = []
        scores = score([prefix for _, prefix in active])
        for (base, prefix), logits in zip(active, scores, strict=True):
            for char in choices(prefix):
                entry = (base + logits[char], prefix)
                if char == "\n":
                    if prefix != excluded:
                        complete.append(entry)
                else:
                    next_beam.append((entry[0], prefix + char))
        active = sorted(next_beam, reverse=True)[:width]
    if len(complete) < slots:
        raise ValueError("insufficient proposals")
    return [policy for _, policy in sorted(complete, reverse=True)[:slots]]


def ranker(model_path: Path, device: str, prompt: str):
    import torch
    from transformers import AutoModelForCausalLM, AutoTokenizer

    tokenizer = AutoTokenizer.from_pretrained(model_path, local_files_only=True)
    model = AutoModelForCausalLM.from_pretrained(model_path, local_files_only=True, dtype="auto")
    model.to(device).eval()
    context = tokenizer.apply_chat_template(
        [{"role": "user", "content": prompt}],
        add_generation_prompt=True, tokenize=False, enable_thinking=False,
    )
    base = tokenizer.encode(context, add_special_tokens=False)
    symbols = "*" + PASSES + "/" + EMITTERS + "\n"
    ids = {}
    for symbol in symbols:
        tokens = tokenizer.encode(symbol, add_special_tokens=False)
        if len(tokens) != 1:
            raise ValueError(f"tokenizer needs one token per policy symbol, got {tokens} for {symbol!r}")
        ids[symbol] = tokens[0]

    @torch.inference_mode()
    def score(prefixes):
        encoded = torch.tensor([base + [ids[c] for c in prefix] for prefix in prefixes], device=device)
        logits = model(encoded, use_cache=False, logits_to_keep=1).logits[:, -1, list(ids.values())].float()
        valid = torch.tensor([[c in choices(prefix) for c in symbols] for prefix in prefixes], device=device)
        scores = logits.masked_fill(~valid, -torch.inf).log_softmax(dim=-1).tolist()
        return [dict(zip(symbols, row)) for row in scores]

    return score


def main():
    start = perf_counter_ns()
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--model", type=Path, required=True, help="local checkpoint directory")
    parser.add_argument("--device", default="cuda")
    parser.add_argument("--beam", type=int, default=12)
    parser.add_argument("--json", action="store_true", help="include request and cost for offline trials")
    args = parser.parse_args()
    prompt = sys.stdin.read()
    request(prompt)
    score = ranker(args.model, args.device, prompt)
    loaded = perf_counter_ns()
    policies = generate(prompt, score, args.beam)
    if args.json:
        print(json.dumps(dict(model=args.model.name, beam=args.beam, request=prompt, policies=policies,
                              setup_ns=loaded-start, inference_ns=perf_counter_ns()-loaded)))
    else:
        print(*policies, sep="\n")


if __name__ == "__main__":
    main()
