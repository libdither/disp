#!/usr/bin/env python3
"""Parametric compile-stress emitter for Ruby (`scale_types`)."""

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
    return ((x ^ (x >> 29)) & 0x7FFFFFFF) or 1


def int_lit(val: int, mask: int) -> str:
    if not mask:
        return str(val)
    return f"({val ^ mask} ^ {mask})"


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


def emit_rec_and_lift(i: int, edit: str, num_funcs: int, seed: int = 0) -> list[str]:
    extra = 1 if (edit == "leaf" and i == num_funcs - 1) else 0
    mask = seed_mask(seed, i)
    k = (i * 17 + 3 + extra) & U64_MASK
    k_expr = int_lit(k, mask)
    lines = [
        f"class Rec_{i}",
        "  attr_reader :inner",
        "  def initialize(inner)",
        "    @inner = inner",
        "  end",
        "end",
    ]
    if i == 0:
        lines.extend([
            "def lift_0(seed)",
            "  base0 = NodeBase.new(seed, (seed ^ 0x5555555555555555) & M64)",
            f"  Rec_0.new(combine(base0, {k_expr}))",
            "end",
        ])
    else:
        lines.extend([
            f"def lift_{i}(prev)",
            f"  Rec_{i}.new(combine(prev.inner, {k_expr}))",
            "end",
        ])
    return lines


def emit_mod0(func_ids: list[int], num_funcs: int, num_modules: int, edit: str, seed: int = 0) -> str:
    combine_c = "0xbf58476d1ce4e5b9" if edit == "shared" else "0x9e3779b97f4a7c15"
    lines = [
        "# frozen_string_literal: true",
        "",
        "M64 = 0xFFFFFFFFFFFFFFFF",
        f"COMBINE_C = {combine_c}",
        "",
        "class NodeBase",
        "  attr_reader :a, :b",
        "  def initialize(a, b)",
        "    @a = a",
        "    @b = b",
        "  end",
        "end",
        "",
        "def combine(x, k)",
        "  na = ((x.a ^ (x.b >> 11)) + k + COMBINE_C) & M64",
        "  nb = ((x.b ^ ((na << 5) & M64)) + ((k * 3 + 1) & M64)) & M64",
        "  NodeBase.new((na ^ (na >> 17)) & M64, (nb ^ (nb >> 19)) & M64)",
        "end",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_rec_and_lift(i, edit, num_funcs, seed))
        lines.append("")
    if edit == "bad" and num_modules == 1:
        lines.append("__bad_edit_syntax_error = (1 +")
        lines.append("")
    return "\n".join(lines)


def emit_mod_k(mod_idx: int, num_modules: int, func_ids: list[int], num_funcs: int, edit: str, seed: int = 0) -> str:
    lines = [
        "# frozen_string_literal: true",
        "",
        'require_relative "mod_0"',
        "",
    ]
    for i in func_ids:
        lines.extend(emit_rec_and_lift(i, edit, num_funcs, seed))
        lines.append("")
    if not func_ids:
        lines.append(f"MOD_{mod_idx}_MARKER = 1")
        lines.append("")
    if edit == "bad" and mod_idx == num_modules - 1:
        lines.append("__bad_edit_syntax_error = (1 +")
        lines.append("")
    return "\n".join(lines)


def emit_main(num_modules: int, num_funcs: int) -> str:
    lines = ["# frozen_string_literal: true", ""]
    for m_idx in range(num_modules):
        lines.append(f'require_relative "mod_{m_idx}"')
    lines.extend([
        "",
        "def mix_node(acc, inner, idx)",
        "  term = (inner.a ^ ((((inner.b << 1) & M64) + idx) & M64)) & M64",
        "  rot = (((acc << 3) & M64) | (acc >> 61)) & M64",
        "  (rot ^ term) & M64",
        "end",
        "",
        "def solve(seed)",
        "  s = seed & M64",
        "  acc = 0",
        "  r_0 = lift_0(s)",
        "  acc = mix_node(acc, r_0.inner, 0)",
    ])
    for i in range(1, num_funcs):
        lines.append(f"  r_{i} = lift_{i}(r_{i - 1})")
        lines.append(f"  acc = mix_node(acc, r_{i}.inner, {i})")
    lines.extend([
        '  format("%016x\\n", acc)',
        "end",
        "",
        "seed = (ARGV[0] && !ARGV[0].empty?) ? ARGV[0].to_i : 1",
        "$stdout.write(solve(seed))",
        "",
    ])
    return "\n".join(lines)


def main() -> None:
    parser = argparse.ArgumentParser(description="Emit Ruby scale_types compile-stress benchmark")
    parser.add_argument("--funcs", type=int, required=True, help="Number of generated wrapper types N")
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
        path = out_dir / f"mod_{m_idx}.rb"
        if m_idx == 0:
            content = emit_mod0(buckets[0], num_funcs, num_modules, args.edit, seed)
        else:
            content = emit_mod_k(m_idx, num_modules, buckets[m_idx], num_funcs, args.edit, seed)
        write_if_changed(path, content)
        sources.append(path)
        total_loc += sum(1 for ln in content.splitlines() if ln.strip())

    entry = out_dir / "main.rb"
    main_content = emit_main(num_modules, num_funcs)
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
