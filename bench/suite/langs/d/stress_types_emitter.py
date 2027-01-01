#!/usr/bin/env python
"""Parametric multi-module D generator for tasks/scale_types."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

M64 = 0xFFFFFFFFFFFFFFFF
COMBINE_C_NORMAL = 0x9E3779B97F4A7C15
COMBINE_C_SHARED = 0xBF58476D1CE4E5B9


def seed_mask(seed: int, idx: int) -> int:
    if not seed:
        return 0
    x = ((seed * 0x9E3779B97F4A7C15) ^ ((idx + 1) * 0x517CC1B727220A95)) & M64
    return ((x ^ (x >> 29)) & M64) or 1


def u64_lit(val: int, mask: int) -> str:
    v = val & M64
    if not mask:
        return f"{v}UL"
    return f"(0x{v ^ mask:016x}UL ^ 0x{mask:016x}UL)"


def write_if_changed(path: Path, content: str) -> bool:
    if path.exists():
        try:
            if path.read_text(encoding="utf-8") == content:
                return False
        except OSError:
            pass
    path.write_text(content, encoding="utf-8")
    return True


def count_loc(texts: list[str]) -> int:
    return sum(1 for t in texts for ln in t.splitlines() if ln.strip())


def main() -> int:
    ap = argparse.ArgumentParser(description="Emit D scale_types benchmark sources")
    ap.add_argument("--funcs", type=int, required=True)
    ap.add_argument("--modules", type=int, default=4)
    ap.add_argument("--out-dir", required=True)
    ap.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    ap.add_argument("--seed", type=int, default=None)
    args = ap.parse_args()

    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    n = max(1, args.funcs)
    m = max(1, args.modules)
    out_dir = Path(args.out_dir).resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    for old in out_dir.glob("mod_*.d"):
        try:
            idx = int(old.stem.split("_", 1)[1])
            if idx >= m:
                old.unlink()
        except (ValueError, OSError):
            pass

    owner_mod = [0] * n
    for mod_idx in range(m):
        start = (mod_idx * n) // m
        end = ((mod_idx + 1) * n) // m
        for i in range(start, end):
            owner_mod[i] = mod_idx

    shared_c = COMBINE_C_SHARED if args.edit == "shared" else COMBINE_C_NORMAL

    all_texts: list[str] = []
    d_paths: list[Path] = []

    for mod_idx in range(m):
        start = (mod_idx * n) // m
        end = ((mod_idx + 1) * n) // m
        lines = [f"module mod_{mod_idx};", ""]
        if mod_idx == 0:
            lines.extend([
                f"enum ulong COMBINE_SHARED_CONST = 0x{shared_c:016x}UL;",
                "",
                "struct NodeBase {",
                "    ulong a;",
                "    ulong b;",
                "}",
                "",
                "NodeBase combine(NodeBase x, ulong k) @safe pure nothrow @nogc {",
                "    ulong na = (x.a ^ (x.b >> 11)) + k + COMBINE_SHARED_CONST;",
                "    ulong nb = (x.b ^ (na << 5)) + (k * 3UL + 1UL);",
                "    return NodeBase(na ^ (na >> 17), nb ^ (nb >> 19));",
                "}",
                "",
            ])
        elif start < end:
            if start > 0 and owner_mod[start - 1] == 0:
                lines.append(f"import mod_0 : NodeBase, combine, Rec_{start - 1};")
            else:
                lines.append("import mod_0 : NodeBase, combine;")
                if start > 0:
                    prev_m = owner_mod[start - 1]
                    if prev_m != mod_idx:
                        lines.append(f"import mod_{prev_m} : Rec_{start - 1};")
            lines.append("")

        for i in range(start, end):
            extra = 1 if (args.edit == "leaf" and i == n - 1) else 0
            mask = seed_mask(seed, i)
            k = (i * 17 + 3 + extra) & M64
            k_expr = u64_lit(k, mask)
            is_bad = args.edit == "bad" and mod_idx == m - 1 and i == n - 1
            lines.extend([
                f"struct Rec_{i} {{",
                "    NodeBase inner;",
                "}",
            ])
            if is_bad:
                lines.extend([
                    "struct WrongRec {",
                    "    NodeBase inner;",
                    "}",
                ])
            if i == 0:
                lines.append("Rec_0 lift_0(ulong seed) @safe pure nothrow @nogc {")
                lines.append("    NodeBase base0 = NodeBase(seed, seed ^ 0x5555555555555555UL);")
                if is_bad:
                    lines.append(f"    return WrongRec(combine(base0, {k_expr}));")
                else:
                    lines.append(f"    return Rec_0(combine(base0, {k_expr}));")
                lines.extend(["}", ""])
            else:
                lines.append(f"Rec_{i} lift_{i}(Rec_{i - 1} prev) @safe pure nothrow @nogc {{")
                if is_bad:
                    lines.append(f"    return WrongRec(combine(prev.inner, {k_expr}));")
                else:
                    lines.append(f"    return Rec_{i}(combine(prev.inner, {k_expr}));")
                lines.extend(["}", ""])

        mod_text = "\n".join(lines)
        mod_path = out_dir / f"mod_{mod_idx}.d"
        write_if_changed(mod_path, mod_text)
        all_texts.append(mod_text)
        d_paths.append(mod_path)

    main_lines = [
        "import std.conv : to;",
        "import std.stdio : writefln;",
    ]
    for mod_idx in range(m):
        main_lines.append(f"import mod_{mod_idx};")
    main_lines.extend([
        "",
        "void main(string[] args) @safe {",
        "    ulong seed = (args.length > 1 && args[1].length > 0) ? to!ulong(args[1]) : 1UL;",
        "    ulong acc = 0UL;",
    ])
    for i in range(n):
        if i == 0:
            main_lines.append("    Rec_0 r_0 = lift_0(seed);")
        else:
            main_lines.append(f"    Rec_{i} r_{i} = lift_{i}(r_{i - 1});")
        main_lines.append(
            f"    acc = ((acc << 3) | (acc >> 61)) ^ (r_{i}.inner.a ^ ((r_{i}.inner.b << 1) + {i}UL));"
        )
    main_lines.extend([
        '    writefln("%016x", acc);',
        "}",
        "",
    ])
    main_text = "\n".join(main_lines)
    main_path = out_dir / "main.d"
    write_if_changed(main_path, main_text)
    all_texts.append(main_text)
    d_paths.append(main_path)

    d_paths.sort()
    manifest = {
        "entry": str(main_path),
        "sources": [str(p) for p in d_paths],
        "funcs": n,
        "modules": m,
        "loc": count_loc(all_texts),
    }
    print(json.dumps(manifest))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
