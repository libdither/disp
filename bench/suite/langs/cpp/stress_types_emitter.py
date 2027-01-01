#!/usr/bin/env python
"""Parametric multi-module C++20 nominal type-chain generator for tasks/scale_types."""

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
        return f"{v}ULL"
    return f"(0x{v ^ mask:016x}ULL ^ 0x{mask:016x}ULL)"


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
    ap = argparse.ArgumentParser(description="Emit C++ scale_types benchmark sources")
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

    for pattern in ("mod_*.cpp", "mod_*.hpp"):
        for old in out_dir.glob(pattern):
            try:
                idx = int(old.stem.split("_", 1)[1])
                if idx >= m:
                    old.unlink()
            except (ValueError, OSError):
                pass

    shared_c = COMBINE_C_SHARED if args.edit == "shared" else COMBINE_C_NORMAL

    all_texts: list[str] = []
    cpp_paths: list[Path] = []

    for mod_idx in range(m):
        start = (mod_idx * n) // m
        end = ((mod_idx + 1) * n) // m

        h_lines = [
            "#pragma once",
            "#include <cstdint>",
        ]
        if mod_idx == 0:
            h_lines.extend([
                "",
                f"inline constexpr uint64_t COMBINE_SHARED_CONST = 0x{shared_c:016x}ULL;",
                "",
                "struct NodeBase {",
                "    uint64_t a;",
                "    uint64_t b;",
                "};",
                "",
                "NodeBase combine(NodeBase x, uint64_t k);",
                "",
            ])
        else:
            h_lines.extend([f'#include "mod_{mod_idx - 1}.hpp"', ""])

        for i in range(start, end):
            h_lines.append(f"struct Rec_{i} {{ NodeBase inner; }};")
            if i == 0:
                h_lines.append("Rec_0 lift_0(uint64_t seed);")
            else:
                h_lines.append(f"Rec_{i} lift_{i}(Rec_{i - 1} prev);")
        h_lines.append("")

        h_text = "\n".join(h_lines)
        write_if_changed(out_dir / f"mod_{mod_idx}.hpp", h_text)
        all_texts.append(h_text)

        c_lines = [f'#include "mod_{mod_idx}.hpp"', ""]
        if mod_idx == 0:
            c_lines.extend([
                "NodeBase combine(NodeBase x, uint64_t k) {",
                "    uint64_t na = (x.a ^ (x.b >> 11)) + k + COMBINE_SHARED_CONST;",
                "    uint64_t nb = (x.b ^ (na << 5)) + (k * 3ULL + 1ULL);",
                "    return NodeBase{na ^ (na >> 17), nb ^ (nb >> 19)};",
                "}",
                "",
            ])

        for i in range(start, end):
            extra = 1 if (args.edit == "leaf" and i == n - 1) else 0
            mask = seed_mask(seed, i)
            k = (i * 17 + 3 + extra) & M64
            k_expr = u64_lit(k, mask)
            is_bad = args.edit == "bad" and mod_idx == m - 1 and i == n - 1
            if is_bad:
                c_lines.append("struct WrongRec { NodeBase inner; };")
            if i == 0:
                c_lines.append("Rec_0 lift_0(uint64_t seed) {")
                c_lines.append("    NodeBase base0{seed, seed ^ 0x5555555555555555ULL};")
                if is_bad:
                    c_lines.append(f"    WrongRec bad{{combine(base0, {k_expr})}};")
                    c_lines.append("    return bad;")
                else:
                    c_lines.append(f"    return Rec_0{{combine(base0, {k_expr})}};")
                c_lines.extend(["}", ""])
            else:
                c_lines.append(f"Rec_{i} lift_{i}(Rec_{i - 1} prev) {{")
                if is_bad:
                    c_lines.append(f"    WrongRec bad{{combine(prev.inner, {k_expr})}};")
                    c_lines.append("    return bad;")
                else:
                    c_lines.append(f"    return Rec_{i}{{combine(prev.inner, {k_expr})}};")
                c_lines.extend(["}", ""])

        c_text = "\n".join(c_lines)
        c_path = out_dir / f"mod_{mod_idx}.cpp"
        write_if_changed(c_path, c_text)
        all_texts.append(c_text)
        cpp_paths.append(c_path)

    main_lines = [
        "#include <cstdio>",
        "#include <cstdlib>",
    ]
    for mod_idx in range(m):
        main_lines.append(f'#include "mod_{mod_idx}.hpp"')
    main_lines.extend([
        "",
        "int main(int argc, char **argv) {",
        "    uint64_t seed = (argc > 1 && argv[1][0] != '\\0') ? static_cast<uint64_t>(std::strtoull(argv[1], nullptr, 10)) : 1ULL;",
        "    uint64_t acc = 0ULL;",
    ])
    for i in range(n):
        if i == 0:
            main_lines.append("    Rec_0 r_0 = lift_0(seed);")
        else:
            main_lines.append(f"    Rec_{i} r_{i} = lift_{i}(r_{i - 1});")
        main_lines.append(
            f"    acc = ((acc << 3) | (acc >> 61)) ^ (r_{i}.inner.a ^ ((r_{i}.inner.b << 1) + {i}ULL));"
        )
    main_lines.extend([
        '    std::printf("%016llx\\n", static_cast<unsigned long long>(acc));',
        "    return 0;",
        "}",
        "",
    ])
    main_text = "\n".join(main_lines)
    main_path = out_dir / "main.cpp"
    write_if_changed(main_path, main_text)
    all_texts.append(main_text)
    cpp_paths.append(main_path)

    cpp_paths.sort()
    manifest = {
        "entry": str(main_path),
        "sources": [str(p) for p in cpp_paths],
        "funcs": n,
        "modules": m,
        "loc": count_loc(all_texts),
    }
    print(json.dumps(manifest))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
