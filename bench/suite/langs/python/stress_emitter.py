#!/usr/bin/env python3
"""Parametric compile-stress emitter for Python (`scale_funcs`)."""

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


def emit_fn(i: int, edit: str, num_funcs: int, seed: int = 0) -> list[str]:
    extra = 1 if (edit == "leaf" and i == num_funcs - 1) else 0
    mask = seed_mask(seed, i)
    k0 = (i * 17 + 3 + extra) & U64_MASK
    k1 = (i * 31 + 7) & U64_MASK
    k2 = (i * 13 + 5) & U64_MASK
    k3 = (i * 29 + 11) & U64_MASK
    return [
        f"def fn_{i}(x: int) -> int:",
        f"    v0 = shared_mix(x, {int_lit(k0, mask)})",
        f"    v1 = ((v0 ^ (v0 >> 11)) + {k1}) & M64",
        "    if (v1 & 1) == 0:",
        f"        v2 = (((v1 + {k2}) & M64) ^ ((v1 << 5) & M64)) & M64",
        "    else:",
        f"        v2 = ((v1 ^ {k3}) + (v1 >> 3)) & M64",
        "    return (v2 ^ (v2 >> 19)) & M64",
    ]


def emit_mod0(func_ids: list[int], num_funcs: int, num_modules: int, edit: str, seed: int = 0) -> str:
    mix_c = "0xbf58476d1ce4e5b9" if edit == "shared" else "0x9e3779b97f4a7c15"
    lines = [
        "M64 = 0xFFFFFFFFFFFFFFFF",
        f"MIX_C = {mix_c}",
        "",
        "def shared_mix(x: int, k: int) -> int:",
        "    a = ((x ^ (x >> 13)) + k + MIX_C) & M64",
        "    b = ((a ^ ((a << 7) & M64)) + ((k * 3 + 1) & M64)) & M64",
        "    return (b ^ (b >> 17)) & M64",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_fn(i, edit, num_funcs, seed))
        lines.append("")
    if edit == "bad" and num_modules == 1:
        lines.append("__bad_edit_syntax_error = (1 +")
        lines.append("")
    return "\n".join(lines)


def emit_mod_k(mod_idx: int, num_modules: int, func_ids: list[int], num_funcs: int, edit: str, seed: int = 0) -> str:
    lines = [
        "from mod_0 import M64, shared_mix",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_fn(i, edit, num_funcs, seed))
        lines.append("")
    if not func_ids:
        lines.append(f"MOD_{mod_idx}_MARKER = 1")
        lines.append("")
    if edit == "bad" and mod_idx == num_modules - 1:
        lines.append("__bad_edit_syntax_error = (1 +")
        lines.append("")
    return "\n".join(lines)


def emit_main(buckets: list[list[int]], num_funcs: int) -> str:
    func_mod: dict[int, int] = {}
    lines = ["import sys"]
    for m_idx, fids in enumerate(buckets):
        lines.append(f"import mod_{m_idx}")
        for i in fids:
            func_mod[i] = m_idx
    lines.extend([
        "",
        "M64 = mod_0.M64",
        "",
        "def solve(seed: int) -> str:",
        "    m64 = M64",
        "    acc = seed & m64",
    ])
    for i in range(num_funcs):
        m = func_mod[i]
        lines.append(
            f"    acc = (mod_{m}.fn_{i}(acc) ^ ((((acc << 1) & m64) + {i}) & m64)) & m64"
        )
    lines.extend([
        '    return f"{acc:016x}\\n"',
        "",
        'if __name__ == "__main__":',
        "    seed = int(sys.argv[1]) if len(sys.argv) > 1 and sys.argv[1] else 1",
        "    sys.stdout.write(solve(seed))",
        "",
    ])
    return "\n".join(lines)


def main() -> None:
    parser = argparse.ArgumentParser(description="Emit Python scale_funcs compile-stress benchmark")
    parser.add_argument("--funcs", type=int, required=True, help="Number of generated functions N")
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
        path = out_dir / f"mod_{m_idx}.py"
        if m_idx == 0:
            content = emit_mod0(buckets[0], num_funcs, num_modules, args.edit, seed)
        else:
            content = emit_mod_k(m_idx, num_modules, buckets[m_idx], num_funcs, args.edit, seed)
        write_if_changed(path, content)
        sources.append(path)
        total_loc += sum(1 for ln in content.splitlines() if ln.strip())

    entry = out_dir / "main.py"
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
