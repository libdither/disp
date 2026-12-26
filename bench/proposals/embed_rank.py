#!/usr/bin/env python
"""Batched CUDA bi-encoder embedding retrieval for Disp equation & rewrite proposals."""

from __future__ import annotations

import argparse
import json
from pathlib import Path
from time import perf_counter_ns

import rank


def _sync(torch, device: str):
    if str(device).startswith("cuda") and torch.cuda.is_available():
        torch.cuda.synchronize(device)


def mean_pool_normalize(hidden_states, attention_mask):
    """Mean-pool token embeddings with attention mask and L2-normalize (pure torch)."""
    import torch
    import torch.nn.functional as F

    hs = hidden_states.float()
    mask = attention_mask.unsqueeze(-1).to(hs.dtype)
    summed = (hs * mask).sum(dim=1)
    denom = mask.sum(dim=1).clamp(min=1e-9)
    return F.normalize(summed / denom, p=2, dim=-1)


def load_encoder(model_path: Path, device: str):
    from transformers import AutoModel, AutoTokenizer

    tokenizer = AutoTokenizer.from_pretrained(model_path, local_files_only=True)
    model = AutoModel.from_pretrained(model_path, local_files_only=True, dtype="auto")
    model.to(device).eval()
    return tokenizer, model


def encode_texts(tokenizer, model, device: str, texts: list[str], batch: int = 256):
    import torch

    chunks = []
    with torch.inference_mode():
        for i in range(0, len(texts), batch):
            encoded = tokenizer(
                texts[i:i + batch],
                padding=True,
                truncation=True,
                max_length=128,
                return_tensors="pt",
            ).to(device)
            out = model(**encoded)
            chunks.append(mean_pool_normalize(out.last_hidden_state, encoded["attention_mask"]).float())
    return torch.cat(chunks, dim=0)


def rank_equations_loaded(tokenizer, model, device: str, case: str, batch: int = 216):
    import torch

    rows = list(rank.candidates())
    query_text = rank.prompt(case)
    cand_texts = [f"{left} = {right}" for _key, left, right in rows]
    _sync(torch, device)
    t0 = perf_counter_ns()
    q_emb = encode_texts(tokenizer, model, device, [query_text], batch=1)
    c_emb = encode_texts(tokenizer, model, device, cand_texts, batch=batch)
    sims = (c_emb @ q_emb.T).squeeze(-1).tolist()
    _sync(torch, device)
    inf_ns = perf_counter_ns() - t0
    ranking = sorted(zip(sims, rows, strict=True), reverse=True)
    return ranking, inf_ns


def rank_equations(model_path: Path, device: str, case: str, batch: int = 216):
    start = perf_counter_ns()
    tokenizer, model = load_encoder(model_path, device)
    loaded = perf_counter_ns()
    ranking, inf_ns = rank_equations_loaded(tokenizer, model, device, case, batch=batch)
    return dict(
        case=case,
        model=model_path.name,
        prompt=rank.prompt(case),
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
    parser.add_argument("--case", choices=rank.OPERATIONS, default="frames")
    parser.add_argument("--device", default="cuda")
    parser.add_argument("--batch", type=int, default=216)
    args = parser.parse_args()
    if args.batch < 1:
        parser.error("batch size must be positive")
    print(json.dumps(rank_equations(args.model, args.device, args.case, args.batch), allow_nan=False))


if __name__ == "__main__":
    main()
