#!/usr/bin/env python3
"""Parametric compile-stress emitter for Node.js ESM (`scale_generics`)."""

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


def bigint_hex_lit(val: int, mask: int) -> str:
    v = val & U64_MASK
    if not mask:
        return f"0x{v:x}n"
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


def emit_tag(i: int, edit: str, num_funcs: int, seed: int = 0) -> list[str]:
    extra = 1 if (edit == "leaf" and i == num_funcs - 1) else 0
    mask = seed_mask(seed, i)
    salt = (i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + extra) & U64_MASK
    return [
        f"export class Tag_{i} {{",
        "  static salt() {",
        f"    return {bigint_hex_lit(salt, mask)};",
        "  }",
        "}",
    ]


def emit_mod0(func_ids: list[int], num_funcs: int, num_modules: int, edit: str, seed: int = 0) -> str:
    step_c = "0x2545f4914f6cdd1dn" if edit == "shared" else "0x94d049bb133111ebn"
    lines = [
        f"const STEP_C = {step_c};",
        "",
        "export function step(TagClass, acc) {",
        "  const s = TagClass.salt();",
        "  const a = BigInt.asUintN(64, (acc ^ (acc >> 13n)) + s + STEP_C);",
        "  const b = BigInt.asUintN(64, (a ^ BigInt.asUintN(64, a << 7n)) * (s | 1n));",
        "  return BigInt.asUintN(64, b ^ (b >> 17n));",
        "}",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_tag(i, edit, num_funcs, seed))
        lines.append("")
    if edit == "bad" and num_modules == 1:
        lines.append("export const __bad_edit_syntax_error = (1 + ;")
        lines.append("")
    return "\n".join(lines)


def emit_mod_k(mod_idx: int, num_modules: int, func_ids: list[int], num_funcs: int, edit: str, seed: int = 0) -> str:
    lines: list[str] = []
    for i in func_ids:
        lines.extend(emit_tag(i, edit, num_funcs, seed))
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
        if m_idx == 0:
            names = ["step", *(f"Tag_{i}" for i in fids)]
            lines.append(f'import {{ {", ".join(names)} }} from "./mod_0.mjs";')
        elif fids:
            imports = ", ".join(f"Tag_{i}" for i in fids)
            lines.append(f'import {{ {imports} }} from "./mod_{m_idx}.mjs";')
        else:
            lines.append(f'import "./mod_{m_idx}.mjs";')
    lines.extend([
        "",
        "function solve(seed) {",
        "  let acc = BigInt.asUintN(64, seed);",
    ])
    for i in range(num_funcs):
        lines.append(
            f"  acc = BigInt.asUintN(64, step(Tag_{i}, acc) ^ BigInt.asUintN(64, BigInt.asUintN(64, acc << 1n) + {i}n));"
        )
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
    parser = argparse.ArgumentParser(description="Emit Node.js ESM scale_generics compile-stress benchmark")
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
