#!/usr/bin/env python
"""Parametric Dart generics compile-stress emitter (`scale_generics`)."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

M64 = (1 << 64) - 1


def seed_mask(seed: int, idx: int) -> int:
    if not seed:
        return 0
    x = ((seed * 0x9E3779B97F4A7C15) ^ ((idx + 1) * 0x517CC1B727220A95)) & M64
    return ((x ^ (x >> 29)) & 0x7FFFFFFF) or 1


def hex_lit(val: int, mask: int) -> str:
    v = val & M64
    if not mask:
        return f"0x{v:016x}"
    return f"(0x{v ^ mask:016x} ^ 0x{mask:016x})"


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


def emit_module(m_idx: int, mod_count: int, tag_range: range, n: int, edit: str, seed: int = 0) -> str:
    lines: list[str] = []
    if m_idx == 0:
        c_hex = "0x2545f4914f6cdd1d" if edit == "shared" else "0x94d049bb133111eb"
        lines.extend([
            "abstract interface class Salt {",
            "  int salt();",
            "}",
            "",
            f"const int stepC = {c_hex};",
            "",
            "int step<T extends Salt>(T tag, int acc) {",
            "  final int s = tag.salt();",
            "  final int a = (acc ^ (acc >>> 13)) + s + stepC;",
            "  final int b = (a ^ (a << 7)) * (s | 1);",
            "  return b ^ (b >>> 17);",
            "}",
            "",
            "final class Box<T extends Salt> {",
            "  final T tag;",
            "  const Box(this.tag);",
            "  int apply(int acc) => step<T>(tag, acc);",
            "}",
            "",
        ])
    else:
        lines.extend([
            "import 'mod_0.dart';",
            "",
        ])

    for i in tag_range:
        extra = 1 if (edit == "leaf" and i == n - 1) else 0
        mask = seed_mask(seed, i)
        salt = (i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + extra) & M64
        lines.extend([
            f"final class Tag_{i} implements Salt {{",
            f"  const Tag_{i}();",
            f"  @override",
            f"  int salt() => {hex_lit(salt, mask)};",
            "}",
            "",
        ])

    lines.append("int run(int acc) {")
    for i in tag_range:
        lines.append(
            f"  acc = const Box<Tag_{i}>(Tag_{i}()).apply(acc) ^ ((acc << 1) + {i});"
        )
    lines.extend(["  return acc;", "}", ""])

    if m_idx == mod_count - 1 and edit == "bad":
        lines.extend([
            "final class BadTag { const BadTag(); }",
            "",
            "int badGenericError() => step<BadTag>(const BadTag(), 0);",
            "",
        ])

    return "\n".join(lines)


def emit_main(mod_count: int) -> str:
    lines: list[str] = ["import 'dart:io';"]
    for m_idx in range(mod_count):
        lines.append(f"import 'mod_{m_idx}.dart' as mod_{m_idx};")
    lines.extend([
        "",
        "String hex64(int v) {",
        "  final hi = (v >>> 32).toRadixString(16).padLeft(8, '0');",
        "  final lo = (v & 0xffffffff).toRadixString(16).padLeft(8, '0');",
        "  return '$hi$lo';",
        "}",
        "",
        "int parseU64(String s) {",
        "  int v = 0;",
        "  for (int idx = 0; idx < s.length; idx++) {",
        "    final d = s.codeUnitAt(idx) - 48;",
        "    if (d >= 0 && d <= 9) {",
        "      v = v * 10 + d;",
        "    }",
        "  }",
        "  return v;",
        "}",
        "",
        "void main(List<String> args) {",
        "  int acc = (args.isNotEmpty && args[0].isNotEmpty) ? parseU64(args[0]) : 1;",
    ])
    for m_idx in range(mod_count):
        lines.append(f"  acc = mod_{m_idx}.run(acc);")
    lines.extend([
        "  stdout.write('${hex64(acc)}\\n');",
        "}",
        "",
    ])
    return "\n".join(lines)


def main() -> int:
    ap = argparse.ArgumentParser(description="Dart scale_generics stress emitter")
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

    ranges = partition(n, m)
    sources: list[str] = []
    total_loc = 0

    for m_idx in range(m):
        mod_path = out_dir / f"mod_{m_idx}.dart"
        content = emit_module(m_idx, m, ranges[m_idx], n, args.edit, seed)
        write_if_changed(mod_path, content)
        sources.append(str(mod_path))
        total_loc += sum(1 for ln in content.splitlines() if ln.strip())

    main_path = out_dir / "main.dart"
    main_content = emit_main(m)
    write_if_changed(main_path, main_content)
    sources.append(str(main_path))
    total_loc += sum(1 for ln in main_content.splitlines() if ln.strip())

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
