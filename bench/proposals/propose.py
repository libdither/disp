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
SYMBOLS = "*" + PASSES + "/" + EMITTERS + "\n"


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


def _sync(torch, device: str):
    if str(device).startswith("cuda") and torch.cuda.is_available():
        torch.cuda.synchronize(device)


def symbol_ids(tokenizer) -> dict[str, int]:
    ids = {}
    for symbol in SYMBOLS:
        tokens = tokenizer.encode(symbol, add_special_tokens=False)
        if len(tokens) != 1:
            raise ValueError(f"tokenizer needs one token per policy symbol, got {tokens} for {symbol!r}")
        ids[symbol] = tokens[0]
    return ids


def load_model(model_path: Path, device: str):
    from transformers import AutoModelForCausalLM, AutoTokenizer

    tokenizer = AutoTokenizer.from_pretrained(model_path, local_files_only=True)
    model = AutoModelForCausalLM.from_pretrained(model_path, local_files_only=True, dtype="auto")
    model.to(device).eval()
    return tokenizer, model


def encode_prompt(tokenizer, prompt: str) -> list[int]:
    context = tokenizer.apply_chat_template(
        [{"role": "user", "content": prompt}],
        add_generation_prompt=True,
        tokenize=False,
        enable_thinking=False,
    )
    return tokenizer.encode(context, add_special_tokens=False)


def ranker_loaded(tokenizer, model, device: str, prompt: str):
    import torch

    base = encode_prompt(tokenizer, prompt)
    ids = symbol_ids(tokenizer)
    sym_id_list = [ids[c] for c in SYMBOLS]

    @torch.inference_mode()
    def score(prefixes):
        encoded = torch.tensor([base + [ids[c] for c in prefix] for prefix in prefixes], device=device)
        logits = model(encoded, use_cache=False, logits_to_keep=1).logits[:, -1, sym_id_list].float()
        valid = torch.tensor([[c in choices(prefix) for c in SYMBOLS] for prefix in prefixes], device=device)
        scores = logits.masked_fill(~valid, -torch.inf).log_softmax(dim=-1).tolist()
        return [dict(zip(SYMBOLS, row)) for row in scores]

    return score


def ranker(model_path: Path, device: str, prompt: str):
    tokenizer, model = load_model(model_path, device)
    return ranker_loaded(tokenizer, model, device, prompt)


def generate_batch_cached(
    prompts: list[str],
    tokenizer,
    model,
    device: str,
    width: int,
) -> list[list[str]]:
    """Constrained beam search with incremental batched KV-cache decoding across 1..N prompts."""
    import torch

    if not prompts:
        return []
    parsed = [request(p) for p in prompts]
    for slots, _ in parsed:
        if width <= slots:
            raise ValueError("beam must be wider than the requested batch")

    ids = symbol_ids(tokenizer)
    sym_id_tensor = torch.tensor([ids[c] for c in SYMBOLS], device=device, dtype=torch.long)
    sym_index = {c: i for i, c in enumerate(SYMBOLS)}
    pad_id = tokenizer.pad_token_id if tokenizer.pad_token_id is not None else 0

    bases = [encode_prompt(tokenizer, p) + [ids["*"]] for p in prompts]
    num_prompts = len(prompts)
    max_len = max(len(b) for b in bases)

    # Left-pad all prompt prefills so every real prompt ends at the final column.
    padded = [[pad_id] * (max_len - len(b)) + b for b in bases]
    attn_rows = [[0] * (max_len - len(b)) + [1] * len(b) for b in bases]
    input_ids = torch.tensor(padded, device=device, dtype=torch.long)
    attn_mask = torch.tensor(attn_rows, device=device, dtype=torch.long)
    pos_ids = (attn_mask.cumsum(dim=1) - 1).clamp_min(0)

    # Active beams per prompt: list of (score, prefix, global_cache_row, next_tok_id).
    per_prompt_active: list[list[tuple[float, str]]] = [[(0.0, "*")] for _ in range(num_prompts)]
    per_prompt_complete: list[list[tuple[float, str]]] = [[] for _ in range(num_prompts)]

    with torch.inference_mode():
        out = model(
            input_ids=input_ids,
            attention_mask=attn_mask,
            position_ids=pos_ids,
            use_cache=True,
            logits_to_keep=1,
        )
        cache = out.past_key_values
        cur_pos = pos_ids[:, -1]
        step_logits = out.logits[:, -1, :].index_select(-1, sym_id_tensor).float()

        for _step in range(len(PASSES) + len(EMITTERS) + 2):
            flat_prefixes = [prefix for grp in per_prompt_active for _, prefix in grp]
            if not flat_prefixes:
                break
            valid = torch.tensor(
                [[c in choices(prefix) for c in SYMBOLS] for prefix in flat_prefixes],
                device=device,
                dtype=torch.bool,
            )
            log_probs = step_logits.masked_fill(~valid, -torch.inf).log_softmax(dim=-1).tolist()

            next_parent_rows: list[int] = []
            next_tok_ids: list[int] = []
            new_per_prompt: list[list[tuple[float, str]]] = []
            cursor = 0
            for p_idx, grp in enumerate(per_prompt_active):
                _slots, excluded = parsed[p_idx]
                candidates_next: list[tuple[float, str, int, int]] = []
                for base_score, prefix in grp:
                    row_lp = log_probs[cursor]
                    for char in choices(prefix):
                        sc = base_score + row_lp[sym_index[char]]
                        if char == "\n":
                            if prefix != excluded:
                                per_prompt_complete[p_idx].append((sc, prefix))
                        else:
                            candidates_next.append((sc, prefix + char, cursor, ids[char]))
                    cursor += 1
                candidates_next.sort(key=lambda item: (item[0], item[1]), reverse=True)
                kept = candidates_next[:width]
                new_per_prompt.append([(sc, pref) for sc, pref, _, _ in kept])
                for _, _, parent_row, tok_id in kept:
                    next_parent_rows.append(parent_row)
                    next_tok_ids.append(tok_id)

            per_prompt_active = new_per_prompt
            if not next_parent_rows:
                break

            parent_idx = torch.tensor(next_parent_rows, device=device, dtype=torch.long)
            cache.batch_select_indices(parent_idx)
            attn_mask = torch.cat(
                [attn_mask.index_select(0, parent_idx),
                 torch.ones((len(next_parent_rows), 1), device=device, dtype=torch.long)],
                dim=1,
            )
            cur_pos = cur_pos.index_select(0, parent_idx) + 1
            step_ids = torch.tensor(next_tok_ids, device=device, dtype=torch.long).unsqueeze(1)
            out = model(
                input_ids=step_ids,
                attention_mask=attn_mask,
                position_ids=cur_pos.unsqueeze(1),
                past_key_values=cache,
                use_cache=True,
                logits_to_keep=1,
            )
            cache = out.past_key_values
            step_logits = out.logits[:, -1, :].index_select(-1, sym_id_tensor).float()

    results = []
    for (slots, _), complete in zip(parsed, per_prompt_complete, strict=True):
        if len(complete) < slots:
            raise ValueError("insufficient proposals")
        results.append([policy for _, policy in sorted(complete, reverse=True)[:slots]])
    return results


def main():
    start = perf_counter_ns()
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--model", type=Path, required=True, help="local checkpoint directory")
    parser.add_argument("--device", default="cuda")
    parser.add_argument("--beam", type=int, default=12)
    parser.add_argument("--kv-cache", action=argparse.BooleanOptionalAction, default=True,
                        help="use incremental KV-cache beam decoding instead of full prefix recomputation")
    parser.add_argument("--json", action="store_true", help="include request and cost for offline trials")
    args = parser.parse_args()
    prompt = sys.stdin.read()
    request(prompt)
    tokenizer, model = load_model(args.model, args.device)
    loaded = perf_counter_ns()
    import torch
    _sync(torch, args.device)
    t0 = perf_counter_ns()
    if args.kv_cache:
        policies = generate_batch_cached([prompt], tokenizer, model, args.device, args.beam)[0]
    else:
        score = ranker_loaded(tokenizer, model, args.device, prompt)
        policies = generate(prompt, score, args.beam)
    _sync(torch, args.device)
    inf_ns = perf_counter_ns() - t0
    if args.json:
        print(json.dumps(dict(model=args.model.name, beam=args.beam, request=prompt, policies=policies,
                              setup_ns=loaded - start, inference_ns=inf_ns)))
    else:
        print(*policies, sep="\n")


if __name__ == "__main__":
    main()
