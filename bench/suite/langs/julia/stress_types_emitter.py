#!/usr/bin/env python
"""Parametric compile-stress emitter for Julia (`scale_types`)."""

from __future__ import annotations

import argparse
import json
from pathlib import Path

U64_MASK = (1 << 64) - 1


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


def emit_rec_and_lift(i: int, edit: str, num_funcs: int, prev_type_name: str) -> list[str]:
    extra = 1 if (edit == "leaf" and i == num_funcs - 1) else 0
    k = (i * 17 + 3 + extra) & U64_MASK
    lines = [
        f"struct Rec_{i}",
        "    inner::NodeBase",
        "end",
    ]
    if i == 0:
        lines.extend([
            "function lift_0(seed::UInt64)::Rec_0",
            "    base0 = NodeBase(seed, xor(seed, 0x5555555555555555))",
            f"    return Rec_0(combine(base0, 0x{k:016x}))",
            "end",
        ])
    else:
        lines.extend([
            f"function lift_{i}(prev::{prev_type_name})::Rec_{i}",
            f"    return Rec_{i}(combine(prev.inner, 0x{k:016x}))",
            "end",
        ])
    return lines


def emit_mod0(func_ids: list[int], num_funcs: int, num_modules: int, edit: str) -> str:
    combine_c = "0xbf58476d1ce4e5b9" if edit == "shared" else "0x9e3779b97f4a7c15"
    lines = [
        "module Mod0",
        "",
        f"const COMBINE_C = {combine_c}",
        "",
        "struct NodeBase",
        "    a::UInt64",
        "    b::UInt64",
        "end",
        "",
        "function combine(x::NodeBase, k::UInt64)::NodeBase",
        "    na = xor(x.a, x.b >>> 11) + k + COMBINE_C",
        "    nb = xor(x.b, na << 5) + (k * UInt64(3) + UInt64(1))",
        "    return NodeBase(xor(na, na >>> 17), xor(nb, nb >>> 19))",
        "end",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_rec_and_lift(i, edit, num_funcs, f"Rec_{i - 1}"))
        lines.append("")
    if edit == "bad" and num_modules == 1:
        lines.append("const __bad_edit_syntax_error = (1 +")
        lines.append("")
    lines.append("end")
    lines.append("")
    return "\n".join(lines)


def emit_mod_k(
    mod_idx: int,
    num_modules: int,
    func_ids: list[int],
    num_funcs: int,
    edit: str,
    owner: dict[int, int],
) -> str:
    lines = [
        f"module Mod{mod_idx}",
        "",
        "using ..Mod0: NodeBase, combine",
    ]
    imported_prevs: set[tuple[int, int]] = set()
    for i in func_ids:
        if i > 0 and owner[i - 1] != mod_idx:
            pm = owner[i - 1]
            if (pm, i - 1) not in imported_prevs:
                imported_prevs.add((pm, i - 1))
                lines.append(f"using ..Mod{pm}: Rec_{i - 1}")
    lines.append("")
    for i in func_ids:
        lines.extend(emit_rec_and_lift(i, edit, num_funcs, f"Rec_{i - 1}"))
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


def emit_main(buckets: list[list[int]], num_funcs: int, owner: dict[int, int]) -> str:
    lines: list[str] = []
    for m_idx in range(len(buckets)):
        lines.append(f'include(joinpath(@__DIR__, "mod_{m_idx}.jl"))')
    lines.extend([
        "",
        "function mix_node(acc::UInt64, inner::Mod0.NodeBase, idx::UInt64)::UInt64",
        "    term = xor(inner.a, (inner.b << 1) + idx)",
        "    rot = (acc << 3) | (acc >>> 61)",
        "    return xor(rot, term)",
        "end",
        "",
        "function solve(seed::UInt64)::String",
        "    acc = UInt64(0)",
        f"    r_0 = Mod{owner[0]}.lift_0(seed)",
        "    acc = mix_node(acc, r_0.inner, UInt64(0))",
    ])
    for i in range(1, num_funcs):
        m_idx = owner[i]
        lines.append(f"    r_{i} = Mod{m_idx}.lift_{i}(r_{i - 1})")
        lines.append(f"    acc = mix_node(acc, r_{i}.inner, UInt64({i}))")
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
    parser = argparse.ArgumentParser(description="Emit Julia scale_types compile-stress benchmark")
    parser.add_argument("--funcs", type=int, required=True, help="Number of generated wrapper types N")
    parser.add_argument("--modules", type=int, required=True, help="Number of modules M")
    parser.add_argument("--out-dir", type=Path, required=True, help="Output directory")
    parser.add_argument("--edit", choices=("none", "leaf", "shared", "bad"), default="none")
    args = parser.parse_args()

    num_funcs = max(1, args.funcs)
    num_modules = max(1, args.modules)
    out_dir = args.out_dir.resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    buckets = partition_funcs(num_funcs, num_modules)
    owner: dict[int, int] = {}
    for m_idx, fids in enumerate(buckets):
        for i in fids:
            owner[i] = m_idx

    sources: list[Path] = []
    total_loc = 0

    for m_idx in range(num_modules):
        path = out_dir / f"mod_{m_idx}.jl"
        if m_idx == 0:
            content = emit_mod0(buckets[0], num_funcs, num_modules, args.edit)
        else:
            content = emit_mod_k(m_idx, num_modules, buckets[m_idx], num_funcs, args.edit, owner)
        write_if_changed(path, content)
        sources.append(path)
        total_loc += sum(1 for ln in content.splitlines() if ln.strip())

    entry = out_dir / "main.jl"
    main_content = emit_main(buckets, num_funcs, owner)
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
