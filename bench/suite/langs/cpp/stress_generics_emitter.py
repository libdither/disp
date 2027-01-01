#!/usr/bin/env python
"""Parametric multi-module C++20 template/concept generator for tasks/scale_generics."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

M64 = 0xFFFFFFFFFFFFFFFF
STEP_C_NORMAL = 0x94D049BB133111EB
STEP_C_SHARED = 0x2545F4914F6CDD1D
SALT_MUL = 0x9E3779B97F4A7C15
SALT_ADD = 0xBF58476D1CE4E5B9


def seed_mask(seed: int, idx: int) -> int:
    if not seed:
        return 0
    x = ((seed * 0x9E3779B97F4A7C15) ^ ((idx + 1) * 0x517CC1B727220A95)) & M64
    return ((x ^ (x >> 29)) & M64) or 1


def u64_hex_lit(val: int, mask: int) -> str:
    v = val & M64
    if not mask:
        return f"0x{v:016x}ULL"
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
    ap = argparse.ArgumentParser(description="Emit C++ scale_generics benchmark sources")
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

    shared_c = STEP_C_SHARED if args.edit == "shared" else STEP_C_NORMAL

    all_texts: list[str] = []
    cpp_paths: list[Path] = []

    for mod_idx in range(m):
        start = (mod_idx * n) // m
        end = ((mod_idx + 1) * n) // m

        h_lines = [
            "#pragma once",
            "#include <concepts>",
            "#include <cstdint>",
        ]
        if mod_idx == 0:
            h_lines.extend([
                "",
                "template <typename T>",
                "concept Salt = requires {",
                "    { T::salt() } -> std::same_as<uint64_t>;",
                "};",
                "",
                f"inline constexpr uint64_t STEP_SHARED_CONST = 0x{shared_c:016x}ULL;",
                "",
                "template <Salt T>",
                "uint64_t step(uint64_t acc) {",
                "    uint64_t s = T::salt();",
                "    uint64_t a = (acc ^ (acc >> 13)) + s + STEP_SHARED_CONST;",
                "    uint64_t b = (a ^ (a << 7)) * (s | 1ULL);",
                "    return b ^ (b >> 17);",
                "}",
                "",
            ])
        else:
            h_lines.extend(['#include "mod_0.hpp"', ""])

        for i in range(start, end):
            h_lines.extend([
                f"struct Tag_{i} {{ static uint64_t salt(); }};",
                f"uint64_t run_step_{i}(uint64_t acc);",
            ])
        h_lines.append("")

        h_text = "\n".join(h_lines)
        write_if_changed(out_dir / f"mod_{mod_idx}.hpp", h_text)
        all_texts.append(h_text)

        c_lines = [f'#include "mod_{mod_idx}.hpp"', ""]
        for i in range(start, end):
            extra = 1 if (args.edit == "leaf" and i == n - 1) else 0
            mask = seed_mask(seed, i)
            salt = (i * SALT_MUL + SALT_ADD + extra) & M64
            c_lines.extend([
                f"uint64_t Tag_{i}::salt() {{ return {u64_hex_lit(salt, mask)}; }}",
                f"uint64_t run_step_{i}(uint64_t acc) {{ return step<Tag_{i}>(acc); }}",
                "",
            ])

        if args.edit == "bad" and mod_idx == m - 1:
            c_lines.extend([
                "struct BadTag { static const char *salt() { return \"bad\"; } };",
                "uint64_t broken_generic_edit(uint64_t acc) {",
                "    return step<BadTag>(acc);",
                "}",
                "",
            ])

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
        "    uint64_t acc = (argc > 1 && argv[1][0] != '\\0') ? static_cast<uint64_t>(std::strtoull(argv[1], nullptr, 10)) : 1ULL;",
    ])
    for i in range(n):
        main_lines.append(f"    acc = run_step_{i}(acc) ^ ((acc << 1) + {i}ULL);")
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
