#!/usr/bin/env python3
"""Parametric compile-stress emitter for Node.js ESM (`scale_types`)."""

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


def bigint_lit(val: int, mask: int) -> str:
    v = val & U64_MASK
    if not mask:
        return f"{v}n"
    return f"(0x{v ^ mask:016x}n ^ 0x{mask:016x}n)"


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
    k_expr = bigint_lit(k, mask)
    lines = [
        f"export class Rec_{i} {{",
        "  constructor(inner) {",
        "    this.inner = inner;",
        "  }",
        "}",
    ]
    if i == 0:
        lines.extend([
            "export function lift_0(seed) {",
            "  const base0 = new NodeBase(seed, seed ^ 0x5555555555555555n);",
            f"  return new Rec_0(combine(base0, {k_expr}));",
            "}",
        ])
    else:
        lines.extend([
            f"export function lift_{i}(prev) {{",
            f"  return new Rec_{i}(combine(prev.inner, {k_expr}));",
            "}",
        ])
    return lines


def emit_mod0(func_ids: list[int], num_funcs: int, num_modules: int, edit: str, seed: int = 0) -> str:
    combine_c = "0xbf58476d1ce4e5b9n" if edit == "shared" else "0x9e3779b97f4a7c15n"
    lines = [
        f"const COMBINE_C = {combine_c};",
        "",
        "export class NodeBase {",
        "  constructor(a, b) {",
        "    this.a = a;",
        "    this.b = b;",
        "  }",
        "}",
        "",
        "export function combine(x, k) {",
        "  const na = BigInt.asUintN(64, (x.a ^ (x.b >> 11n)) + k + COMBINE_C);",
        "  const nb = BigInt.asUintN(64, (x.b ^ BigInt.asUintN(64, na << 5n)) + BigInt.asUintN(64, k * 3n + 1n));",
        "  return new NodeBase(",
        "    BigInt.asUintN(64, na ^ (na >> 17n)),",
        "    BigInt.asUintN(64, nb ^ (nb >> 19n)),",
        "  );",
        "}",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_rec_and_lift(i, edit, num_funcs, seed))
        lines.append("")
    if edit == "bad" and num_modules == 1:
        lines.append("export const __bad_edit_syntax_error = (1 + ;")
        lines.append("")
    return "\n".join(lines)


def emit_mod_k(mod_idx: int, num_modules: int, func_ids: list[int], num_funcs: int, edit: str, seed: int = 0) -> str:
    if 0 in func_ids:
        lines = ['import { NodeBase, combine } from "./mod_0.mjs";', ""]
    else:
        lines = ['import { combine } from "./mod_0.mjs";', ""]
    for i in func_ids:
        lines.extend(emit_rec_and_lift(i, edit, num_funcs, seed))
        lines.append("")
    if not func_ids:
        lines.append(f"export const mod_{mod_idx}_marker = 1n;")
        lines.append("")
    if edit == "bad" and mod_idx == num_modules - 1:
        lines.append("export const __bad_edit_syntax_error = (1 + ;")
        lines.append("")
    return "\n".join(lines)


def emit_main(buckets: list[list[int]], num_funcs: int) -> str:
    lines: list[str] = []
    for m_idx, fids in enumerate(buckets):
        if fids:
            imports = ", ".join(f"lift_{i}" for i in fids)
            lines.append(f'import {{ {imports} }} from "./mod_{m_idx}.mjs";')
        else:
            lines.append(f'import "./mod_{m_idx}.mjs";')
    lines.extend([
        "",
        "function mixNode(acc, inner, idx) {",
        "  const term = BigInt.asUintN(64, inner.a ^ BigInt.asUintN(64, BigInt.asUintN(64, inner.b << 1n) + idx));",
        "  const rot = BigInt.asUintN(64, BigInt.asUintN(64, acc << 3n) | (acc >> 61n));",
        "  return BigInt.asUintN(64, rot ^ term);",
        "}",
        "",
        "function solve(seed) {",
        "  const s = BigInt.asUintN(64, seed);",
        "  let acc = 0n;",
        "  const r_0 = lift_0(s);",
        "  acc = mixNode(acc, r_0.inner, 0n);",
    ])
    for i in range(1, num_funcs):
        lines.append(f"  const r_{i} = lift_{i}(r_{i - 1});")
        lines.append(f"  acc = mixNode(acc, r_{i}.inner, {i}n);")
    lines.extend([
        '  return acc.toString(16).padStart(16, "0") + "\\n";',
        "}",
        "",
        "const seed = process.argv[2] !== undefined ? BigInt(process.argv[2]) : 1n;",
        "process.stdout.write(solve(seed));",
        "",
    ])
    return "\n".join(lines)


def main() -> None:
    parser = argparse.ArgumentParser(description="Emit Node.js ESM scale_types compile-stress benchmark")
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
        path = out_dir / f"mod_{m_idx}.mjs"
        if m_idx == 0:
            content = emit_mod0(buckets[0], num_funcs, num_modules, args.edit, seed)
        else:
            content = emit_mod_k(m_idx, num_modules, buckets[m_idx], num_funcs, args.edit, seed)
        write_if_changed(path, content)
        sources.append(path)
        total_loc += sum(1 for ln in content.splitlines() if ln.strip())

    entry = out_dir / "main.mjs"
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
