#!/usr/bin/env python
"""Parametric multi-module C generator for tasks/scale_funcs."""

from __future__ import annotations

import argparse
import json
from pathlib import Path

M64 = 0xFFFFFFFFFFFFFFFF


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
    ap = argparse.ArgumentParser(description="Emit C scale_funcs benchmark sources")
    ap.add_argument("--funcs", type=int, required=True)
    ap.add_argument("--modules", type=int, default=4)
    ap.add_argument("--out-dir", required=True)
    ap.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    args = ap.parse_args()

    n = max(1, args.funcs)
    m = max(1, args.modules)
    out_dir = Path(args.out_dir).resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    # Remove stale module files if --modules shrunk on an existing directory.
    for old in out_dir.glob("mod_*.c"):
        try:
            idx = int(old.stem.split("_", 1)[1])
            if idx >= m:
                old.unlink()
        except (ValueError, OSError):
            pass

    shared_const = "0xbf58476d1ce4e5b9ULL" if args.edit == "shared" else "0x9e3779b97f4a7c15ULL"

    hdr_lines = [
        "#ifndef SCALE_FUNCS_COMMON_H",
        "#define SCALE_FUNCS_COMMON_H",
        "#include <stdint.h>",
        "",
        f"#define SHARED_CONST ((uint64_t){shared_const})",
        "",
        "uint64_t shared_mix(uint64_t x, uint64_t k);",
    ]
    for i in range(n):
        hdr_lines.append(f"uint64_t fn_{i}(uint64_t x);")
    hdr_lines.extend(["", "#endif", ""])
    hdr_text = "\n".join(hdr_lines)
    write_if_changed(out_dir / "common.h", hdr_text)

    all_texts: list[str] = [hdr_text]
    c_paths: list[Path] = []

    for mod_idx in range(m):
        start = (mod_idx * n) // m
        end = ((mod_idx + 1) * n) // m
        lines = ['#include "common.h"', ""]
        if mod_idx == 0:
            lines.extend([
                "uint64_t shared_mix(uint64_t x, uint64_t k) {",
                "    uint64_t a = (x ^ (x >> 13)) + k + SHARED_CONST;",
                "    uint64_t b = (a ^ (a << 7)) + (k * (uint64_t)3ULL + (uint64_t)1ULL);",
                "    return b ^ (b >> 17);",
                "}",
                "",
            ])
        for i in range(start, end):
            extra = 1 if (args.edit == "leaf" and i == n - 1) else 0
            k0 = (i * 17 + 3 + extra) & M64
            k1 = (i * 31 + 7) & M64
            k2 = (i * 13 + 5) & M64
            k3 = (i * 29 + 11) & M64
            lines.extend([
                f"uint64_t fn_{i}(uint64_t x) {{",
                f"    uint64_t v0 = shared_mix(x, (uint64_t){k0}ULL);",
                f"    uint64_t v1 = (v0 ^ (v0 >> 11)) + (uint64_t){k1}ULL;",
                "    uint64_t v2;",
                "    if ((v1 & (uint64_t)1ULL) == 0) {",
                f"        v2 = (v1 + (uint64_t){k2}ULL) ^ (v1 << 5);",
                "    } else {",
                f"        v2 = (v1 ^ (uint64_t){k3}ULL) + (v1 >> 3);",
                "    }",
                "    return v2 ^ (v2 >> 19);",
                "}",
                "",
            ])
        if args.edit == "bad" and mod_idx == m - 1:
            lines.extend([
                "uint64_t broken_leaf_edit(uint64_t x) {",
                "    return undefined_symbol_scale_funcs(x) + ;",
                "}",
                "",
            ])
        mod_text = "\n".join(lines)
        mod_path = out_dir / f"mod_{mod_idx}.c"
        write_if_changed(mod_path, mod_text)
        all_texts.append(mod_text)
        c_paths.append(mod_path)

    main_lines = [
        "#include <stdio.h>",
        "#include <stdlib.h>",
        '#include "common.h"',
        "",
        "int main(int argc, char **argv) {",
        "    uint64_t acc = (argc > 1) ? (uint64_t)strtoull(argv[1], NULL, 10) : (uint64_t)1ULL;",
    ]
    for i in range(n):
        main_lines.append(f"    acc = fn_{i}(acc) ^ ((acc << 1) + (uint64_t){i}ULL);")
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
