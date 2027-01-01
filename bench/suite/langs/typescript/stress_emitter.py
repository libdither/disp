#!/usr/bin/env python
"""Emit TypeScript scale_funcs sources."""

import argparse
import json
import os
from pathlib import Path

M64 = 0xFFFFFFFFFFFFFFFF


def seed_mask(seed: int, idx: int) -> int:
    if not seed:
        return 0
    x = ((seed * 0x9E3779B97F4A7C15) ^ ((idx + 1) * 0x517CC1B727220A95)) & M64
    return ((x ^ (x >> 29)) & M64) or 1


def bigint_lit(val: int, mask: int, hex_format: bool = False) -> str:
    v = val & M64
    if not mask:
        return f"0x{v:x}n" if hex_format else f"{v}n"
    return f"(0x{v ^ mask:016x}n ^ 0x{mask:016x}n)"


def emit(shared, declaration, call, *, types=False):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--funcs", type=int, required=True)
    parser.add_argument("--modules", type=int, required=True)
    parser.add_argument("--out-dir", type=Path, required=True)
    parser.add_argument("--edit", choices=("none", "leaf", "shared", "bad"), default="none")
    parser.add_argument("--seed", type=int, default=None)
    args = parser.parse_args()
    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    n, modules = max(1, args.funcs), max(1, args.modules)
    root = args.out_dir.resolve()
    root.mkdir(parents=True, exist_ok=True)
    entry = root / "main.ts"
    files = {}
    main = [f'import * as m{m} from "./mod_{m}.ts";' for m in range(modules)]
    main.append("declare const process: { argv: string[] };")
    main.append('const seed = BigInt(process.argv[2] || "1");')
    main.append("let acc = 0n;" if types else "let acc = seed;")
    previous = 0
    for m in range(modules):
        lo, hi = m * n // modules, (m + 1) * n // modules
        lines = [shared(args.edit == "shared")] if m == 0 else ["export {};"]
        if m and lo < hi:
            lines.append('import * as shared from "./mod_0.ts";')
            if types and lo:
                lines.append(f'import type {{ Rec_{lo - 1} }} from "./mod_{previous}.ts";')
        if lo < hi:
            previous = m
        for i in range(lo, hi):
            edit = args.edit if i == n - 1 else "none"
            lines.append(declaration(i, edit, "shared." if m else "", seed_mask(seed, i)))
            main.append(call(i, m))
        files[root / f"mod_{m}.ts"] = "\n".join(lines) + "\n"
    main.append('console.log(acc.toString(16).padStart(16, "0"));')
    files[entry] = "\n".join(main) + "\n"
    for path, text in files.items():
        if not path.exists() or path.read_text() != text:
            path.write_text(text)
    sources = [str(entry)] + [str(p) for p in files if p != entry]
    loc = sum(bool(line.strip()) for text in files.values() for line in text.splitlines())
    print(json.dumps(dict(entry=str(entry), sources=sources, funcs=n, modules=modules, loc=loc)))


def shared(changed):
    c = 0xBF58476D1CE4E5B9 if changed else 0x9E3779B97F4A7C15
    return f"""export function mix(x: bigint, k: bigint): bigint {{
  const a = BigInt.asUintN(64, (x ^ (x >> 13n)) + k + 0x{c:x}n);
  const b = BigInt.asUintN(64, (a ^ (a << 7n)) + k * 3n + 1n);
  return b ^ (b >> 17n);
}}"""


def declaration(i, edit, prefix, mask=0):
    k = i * 17 + 3 + (edit == "leaf")
    arg = '"bad"' if edit == "bad" else bigint_lit(k, mask)
    return f"""export function fn_{i}(x: bigint): bigint {{
  const v0 = {prefix}mix(x, {arg});
  const v1 = BigInt.asUintN(64, (v0 ^ (v0 >> 11n)) + {i * 31 + 7}n);
  const v2 = BigInt.asUintN(64, (v1 & 1n) === 0n
    ? (v1 + {i * 13 + 5}n) ^ (v1 << 5n)
    : (v1 ^ {i * 29 + 11}n) + (v1 >> 3n));
  return v2 ^ (v2 >> 19n);
}}"""


def call(i, m):
    return f"acc = m{m}.fn_{i}(acc) ^ BigInt.asUintN(64, (acc << 1n) + {i}n);"


if __name__ == "__main__":
    emit(shared, declaration, call)
