#!/usr/bin/env python
"""Parametric compile-stress emitter for Julia (`scale_generics`)."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

U64_MASK = (1 << 64) - 1


def seed_mask(seed: int, idx: int) -> int:
    if not seed:
        return 0
    x = ((seed * 0x9E3779B97F4A7C15) ^ ((idx + 1) * 0x517CC1B727220A95)) & U64_MASK
    return ((x ^ (x >> 29)) & U64_MASK) or 1


def u64_lit(val: int, mask: int) -> str:
    v = val & U64_MASK
    if not mask:
        return f"0x{v:016x}"
    return f"xor(0x{v ^ mask:016x}, 0x{mask:016x})"


def write_if_changed(path: Path, content: str) -> None:
    if path.exists():
        try:
            if path.read_text(encoding="utf-8") == content:
                return
        except OSError:
            pass
    path.write_text(content, encoding="utf-8")


def partition_funcs(num_funcs: int, num_modules: int) -> list[list[int]]:
    buckets: list[list[int]] = [[] for _ in range(num_modules)]
    if num_funcs <= 0:
        return buckets
    for i in range(num_funcs):
        if num_funcs >= num_modules:
            m = (i * num_modules) // num_funcs
        elif i == num_funcs - 1:
            m = num_modules - 1
        else:
            m = i
        buckets[m].append(i)
    return buckets


def emit_tag(i: int, edit: str, num_funcs: int, prefix: str, seed: int = 0) -> list[str]:
    extra = 1 if (edit == "leaf" and i == num_funcs - 1) else 0
    mask = seed_mask(seed, i)
    salt = (i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + extra) & U64_MASK
    return [
        f"struct Tag_{i} <: AbstractTag end",
        f"{prefix}salt(::Type{{Tag_{i}}}) = {u64_lit(salt, mask)}",
    ]


def emit_mod0(func_ids: list[int], num_funcs: int, num_modules: int, edit: str, seed: int = 0) -> str:
    step_c = "0x2545f4914f6cdd1d" if edit == "shared" else "0x94d049bb133111eb"
    lines = [
        "module Mod0",
        "",
        "abstract type AbstractTag end",
        "function salt end",
        "",
        f"const STEP_C = {step_c}",
        "",
        "function step(::Type{T}, acc::UInt64)::UInt64 where {T <: AbstractTag}",
        "    s = salt(T)",
        "    a = xor(acc, acc >>> 13) + s + STEP_C",
        "    b = xor(a, a << 7) * (s | UInt64(1))",
        "    return xor(b, b >>> 17)",
        "end",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_tag(i, edit, num_funcs, "", seed))
        lines.append("")
    if edit == "bad" and num_modules == 1:
        lines.append("const __bad_edit_syntax_error = (1 +")
        lines.append("")
    lines.append("end")
    lines.append("")
    return "\n".join(lines)


def emit_mod_k(mod_idx: int, num_modules: int, func_ids: list[int], num_funcs: int, edit: str, seed: int = 0) -> str:
    lines = [
        f"module Mod{mod_idx}",
        "",
        "import ..Mod0",
        "using ..Mod0: AbstractTag",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_tag(i, edit, num_funcs, "Mod0.", seed))
        lines.append("")
    if not func_ids:
        lines.append(f"const mod_{mod_idx}_marker = UInt64(1)")
        lines.append("")
    if edit == "bad" and mod_idx == num_modules - 1:
        lines.append("const __bad_edit_syntax_error = (1 +")
        lines.append("")
    lines.append("end")
    lines.append("")
    return "\n".join(lines)


def emit_main(buckets: list[list[int]], num_funcs: int) -> str:
    owner: dict[int, int] = {}
    lines: list[str] = []
    for m_idx, fids in enumerate(buckets):
        lines.append(f'include(joinpath(@__DIR__, "mod_{m_idx}.jl"))')
        for i in fids:
            owner[i] = m_idx
    lines.extend([
        "",
        "function solve(seed::UInt64)::String",
        "    acc = seed",
    ])
    for i in range(num_funcs):
        m_idx = owner[i]
        lines.append(f"    acc = xor(Mod0.step(Mod{m_idx}.Tag_{i}, acc), (acc << 1) + UInt64({i}))")
    lines.extend([
        "    return lpad(string(acc, base=16), 16, '0') * \"\\n\"",
        "end",
        "",
        "function run_main()",
        "    seed = (length(ARGS) >= 1 && !isempty(ARGS[1])) ? parse(UInt64, ARGS[1]) : UInt64(1)",
        "    write(stdout, solve(seed))",
        "end",
        "",
        "run_main()",
        "",
    ])
    return "\n".join(lines)


def main() -> None:
    parser = argparse.ArgumentParser(description="Emit Julia scale_generics compile-stress benchmark")
    parser.add_argument("--funcs", type=int, required=True, help="Number of generated tag types N")
    parser.add_argument("--modules", type=int, required=True, help="Number of modules M")
    parser.add_argument("--out-dir", type=Path, required=True, help="Output directory")
    parser.add_argument("--edit", choices=("none", "leaf", "shared", "bad"), default="none")
    parser.add_argument("--seed", type=int, default=None)
    args = parser.parse_args()

    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    num_funcs = max(1, args.funcs)
    num_modules = max(1, args.modules)
    out_dir = args.out_dir.resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    buckets = partition_funcs(num_funcs, num_modules)
    sources: list[Path] = []
    total_loc = 0

    for m_idx in range(num_modules):
        path = out_dir / f"mod_{m_idx}.jl"
        if m_idx == 0:
            content = emit_mod0(buckets[0], num_funcs, num_modules, args.edit, seed)
        else:
            content = emit_mod_k(m_idx, num_modules, buckets[m_idx], num_funcs, args.edit, seed)
        write_if_changed(path, content)
        sources.append(path)
        total_loc += sum(1 for ln in content.splitlines() if ln.strip())

    entry = out_dir / "main.jl"
    main_content = emit_main(buckets, num_funcs)
    write_if_changed(entry, main_content)
    sources.append(entry)
    total_loc += sum(1 for ln in main_content.splitlines() if ln.strip())

    manifest = {
        "entry": str(entry),
        "sources": [str(p) for p in sources],
        "funcs": num_funcs,
        "modules": num_modules,
        "loc": total_loc,
    }
    print(json.dumps(manifest))


if __name__ == "__main__":
    main()
