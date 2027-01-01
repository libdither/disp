#!/usr/bin/env python
"""Parametric multi-module C generator for tasks/scale_generics."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

from stress_funcs_emitter import literal

M64 = 0xFFFFFFFFFFFFFFFF
STEP_C_NORMAL = 0x94D049BB133111EB
STEP_C_SHARED = 0x2545F4914F6CDD1D
SALT_MUL = 0x9E3779B97F4A7C15
SALT_ADD = 0xBF58476D1CE4E5B9
GENERIC_CHUNK = 8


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
    ap = argparse.ArgumentParser(description="Emit C scale_generics benchmark sources")
    ap.add_argument("--funcs", type=int, required=True)
    ap.add_argument("--modules", type=int, default=4)
    ap.add_argument("--out-dir", required=True)
    ap.add_argument("--seed", type=int, default=os.getenv("DISP_STRESS_SEED", "0"))
    ap.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    args = ap.parse_args()

    n = max(1, args.funcs)
    m = max(1, args.modules)
    out_dir = Path(args.out_dir).resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    for pattern in ("mod_*.c", "mod_*.h"):
        for old in out_dir.glob(pattern):
            try:
                idx = int(old.stem.split("_", 1)[1])
                if idx >= m:
                    old.unlink()
            except (ValueError, OSError):
                pass

    shared_c = STEP_C_SHARED if args.edit == "shared" else STEP_C_NORMAL

    all_texts: list[str] = []
    c_paths: list[Path] = []
    tag_dispatch: dict[int, str] = {}

    for mod_idx in range(m):
        start = (mod_idx * n) // m
        end = ((mod_idx + 1) * n) // m
        guard = f"SCALE_GENERICS_MOD_{mod_idx}_H"

        h_lines = [
            f"#ifndef {guard}",
            f"#define {guard}",
            "#include <stdint.h>",
        ]
        if mod_idx == 0:
            h_lines.extend([
                "",
                f"#define STEP_SHARED_CONST ((uint64_t)0x{shared_c:016x}ULL)",
                "",
                "#define DEFINE_STEP(TagType) \\",
                "    uint64_t step_##TagType(TagType tag, uint64_t acc) { \\",
                "        (void)tag; \\",
                "        uint64_t s = salt_##TagType(); \\",
                "        uint64_t a = (acc ^ (acc >> 13)) + s + STEP_SHARED_CONST; \\",
                "        uint64_t b = (a ^ (a << 7)) * (s | (uint64_t)1ULL); \\",
                "        return b ^ (b >> 17); \\",
                "    }",
                "",
            ])
        else:
            h_lines.extend(['#include "mod_0.h"', ""])

        for i in range(start, end):
            h_lines.extend([
                f"typedef struct Tag_{i} {{ uint64_t dummy; }} Tag_{i};",
                f"uint64_t salt_Tag_{i}(void);",
                f"uint64_t step_Tag_{i}(Tag_{i} tag, uint64_t acc);",
            ])

        if start < end:
            h_lines.append("")
            g_idx = 0
            for g_start in range(start, end, GENERIC_CHUNK):
                g_end = min(end, g_start + GENERIC_CHUNK)
                macro_name = f"STEP_DISPATCH_m{mod_idx}_g{g_idx}"
                h_lines.append(f"#define {macro_name}(tag, acc) _Generic((tag), \\")
                for i in range(g_start, g_end):
                    comma = "," if i + 1 < g_end else ""
                    h_lines.append(f"    Tag_{i}: step_Tag_{i}{comma} \\")
                    tag_dispatch[i] = macro_name
                h_lines.append(")((tag), (acc))")
                g_idx += 1

        h_lines.extend(["", "#endif", ""])
        h_text = "\n".join(h_lines)
        write_if_changed(out_dir / f"mod_{mod_idx}.h", h_text)
        all_texts.append(h_text)

        c_lines = [f'#include "mod_{mod_idx}.h"', ""]
        for i in range(start, end):
            extra = 1 if (args.edit == "leaf" and i == n - 1) else 0
            salt = (i * SALT_MUL + SALT_ADD + extra) & M64
            c_lines.extend([
                f"uint64_t salt_Tag_{i}(void) {{ return (uint64_t){literal(salt, args.seed, hex_format=True)}; }}",
                f"DEFINE_STEP(Tag_{i})",
                "",
            ])

        if args.edit == "bad" and mod_idx == m - 1:
            c_lines.extend([
                "typedef struct BadTag { uint64_t dummy; } BadTag;",
                "uint64_t broken_generic_edit(uint64_t acc) {",
                "    BadTag bad = {0};",
                f"    return _Generic((bad), Tag_{n - 1}: step_Tag_{n - 1})(bad, acc);",
                "}",
                "",
            ])

        c_text = "\n".join(c_lines)
        c_path = out_dir / f"mod_{mod_idx}.c"
        write_if_changed(c_path, c_text)
        all_texts.append(c_text)
        c_paths.append(c_path)

    main_lines = [
        "#include <stdio.h>",
        "#include <stdlib.h>",
    ]
    for mod_idx in range(m):
        main_lines.append(f'#include "mod_{mod_idx}.h"')
    main_lines.extend([
        "",
        "int main(int argc, char **argv) {",
        "    uint64_t acc = (argc > 1 && argv[1][0] != '\\0') ? (uint64_t)strtoull(argv[1], NULL, 10) : (uint64_t)1ULL;",
    ])
    for i in range(n):
        macro_name = tag_dispatch[i]
        main_lines.append(
            f"    {{ Tag_{i} tag = {{0}}; acc = {macro_name}(tag, acc) ^ ((acc << 1) + (uint64_t){i}ULL); }}"
        )
    main_lines.extend([
        '    printf("%016llx\\n", (unsigned long long)acc);',
        "    return 0;",
        "}",
        "",
    ])
    main_text = "\n".join(main_lines)
    main_path = out_dir / "main.c"
    write_if_changed(main_path, main_text)
    all_texts.append(main_text)
    c_paths.append(main_path)

    c_paths.sort()
    manifest = {
        "entry": str(main_path),
        "sources": [str(p) for p in c_paths],
        "funcs": n,
        "modules": m,
        "loc": count_loc(all_texts),
    }
    print(json.dumps(manifest))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
