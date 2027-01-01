#!/usr/bin/env python
"""Parametric Go compile-stress emitter for scale_funcs."""

from __future__ import annotations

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


def u64_lit(val: int, mask: int) -> str:
    v = val & M64
    if not mask:
        return str(v)
    return f"(uint64(0x{v ^ mask:016x}) ^ uint64(0x{mask:016x}))"


def write_if_changed(path: Path, content: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    if path.exists():
        try:
            if path.read_text(encoding="utf-8") == content:
                return
        except OSError:
            pass
    path.write_text(content, encoding="utf-8")


def partition(n: int, m: int) -> list[range]:
    base, rem = divmod(n, m)
    ranges: list[range] = []
    start = 0
    for k in range(m):
        sz = base + (1 if k < rem else 0)
        ranges.append(range(start, start + sz))
        start += sz
    return ranges


def emit_module(m_idx: int, mod_count: int, fn_range: range, n: int, edit: str, seed: int = 0) -> str:
    lines: list[str] = [f"package mod_{m_idx}", ""]

    if m_idx > 0 and len(fn_range) > 0:
        lines.extend(['import "stress/mod_0"', ""])

    if m_idx == 0:
        c_hex = "0xbf58476d1ce4e5b9" if edit == "shared" else "0x9e3779b97f4a7c15"
        lines.extend(
            [
                "func SharedMix(x, k uint64) uint64 {",
                f"\tconst c uint64 = {c_hex}",
                "\ta := (x ^ (x >> 13)) + k + c",
                "\tb := (a ^ (a << 7)) + (k*3 + 1)",
                "\treturn b ^ (b >> 17)",
                "}",
                "",
            ]
        )

    mix_call = "SharedMix" if m_idx == 0 else "mod_0.SharedMix"
    for i in fn_range:
        extra = 1 if (edit == "leaf" and i == n - 1) else 0
        mask = seed_mask(seed, i)
        k0 = i * 17 + 3 + extra
        k1 = i * 31 + 7
        k2 = i * 13 + 5
        k3 = i * 29 + 11
        lines.extend(
            [
                f"func Fn_{i}(x uint64) uint64 {{",
                f"\tv0 := {mix_call}(x, {u64_lit(k0, mask)})",
                f"\tv1 := (v0 ^ (v0 >> 11)) + {k1}",
                "\tvar v2 uint64",
                "\tif (v1 & 1) == 0 {",
                f"\t\tv2 = (v1 + {k2}) ^ (v1 << 5)",
                "\t} else {",
                f"\t\tv2 = (v1 ^ {k3}) + (v1 >> 3)",
                "\t}",
                "\treturn v2 ^ (v2 >> 19)",
                "}",
                "",
            ]
        )

    lines.append("func Run(acc uint64) uint64 {")
    for i in fn_range:
        lines.append(f"\tacc = Fn_{i}(acc) ^ ((acc << 1) + {i})")
    lines.extend(["\treturn acc", "}", ""])

    if m_idx == mod_count - 1 and edit == "bad":
        lines.extend(
            [
                "func BadTypeError() uint64 {",
                '\tvar broken uint64 = "intentional_compile_error"',
                "\treturn broken",
                "}",
                "",
            ]
        )

    return "\n".join(lines)


def emit_main(mod_count: int) -> str:
    lines: list[str] = [
        "package main",
        "",
        "import (",
        '\t"fmt"',
        '\t"os"',
        '\t"strconv"',
        "",
    ]
    for m_idx in range(mod_count):
        lines.append(f'\t"stress/mod_{m_idx}"')
    lines.extend(
        [
            ")",
            "",
            "func main() {",
            "\tvar seed uint64 = 1",
            '\tif len(os.Args) > 1 && os.Args[1] != "" {',
            "\t\tif v, err := strconv.ParseUint(os.Args[1], 10, 64); err == nil {",
            "\t\t\tseed = v",
            "\t\t}",
            "\t}",
            "\tacc := seed",
        ]
    )
    for m_idx in range(mod_count):
        lines.append(f"\tacc = mod_{m_idx}.Run(acc)")
    lines.extend(
        [
            '\tfmt.Printf("%016x\\n", acc)',
            "}",
            "",
        ]
    )
    return "\n".join(lines)


def main() -> int:
    ap = argparse.ArgumentParser(description="Go scale_funcs stress emitter")
    ap.add_argument("--funcs", type=int, required=True)
    ap.add_argument("--modules", type=int, required=True)
    ap.add_argument("--out-dir", required=True)
    ap.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    ap.add_argument("--seed", type=int, default=None)
    args = ap.parse_args()

    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    n = max(1, args.funcs)
    m = max(1, args.modules)
    out_dir = Path(args.out_dir).resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    write_if_changed(out_dir / "go.mod", "module stress\n\ngo 1.22\n")

    ranges = partition(n, m)
    sources: list[str] = []
    total_loc = 0

    for m_idx in range(m):
        mod_path = out_dir / f"mod_{m_idx}" / f"mod_{m_idx}.go"
        content = emit_module(m_idx, m, ranges[m_idx], n, args.edit, seed)
        write_if_changed(mod_path, content)
        sources.append(str(mod_path))
        total_loc += len(content.splitlines())

    main_path = out_dir / "main.go"
    main_content = emit_main(m)
    write_if_changed(main_path, main_content)
    sources.append(str(main_path))
    total_loc += len(main_content.splitlines())

    manifest = {
        "entry": str(main_path),
        "sources": sources,
        "funcs": n,
        "modules": m,
        "loc": total_loc,
    }
    print(json.dumps(manifest))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
