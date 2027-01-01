#!/usr/bin/env python
"""Parametric Dart nominal-type compile-stress emitter (`scale_types`)."""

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
        return f"0x{v:x}"
    return f"(0x{v ^ mask:x} ^ 0x{mask:x})"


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


def emit_module(m_idx: int, mod_count: int, rec_range: range, n: int, edit: str, seed: int = 0) -> str:
    lines: list[str] = []
    if m_idx == 0:
        c_hex = "0xbf58476d1ce4e5b9" if edit == "shared" else "0x9e3779b97f4a7c15"
        lines.extend([
            f"const int combineC = {c_hex};",
            "",
            "final class NodeBase {",
            "  final int a;",
            "  final int b;",
            "  const NodeBase(this.a, this.b);",
            "}",
            "",
            "NodeBase combine(int a, int b, int k) {",
            "  final int na = (a ^ (b >>> 11)) + k + combineC;",
            "  final int nb = (b ^ (na << 5)) + (k * 3 + 1);",
            "  return NodeBase(na ^ (na >>> 17), nb ^ (nb >>> 19));",
            "}",
            "",
        ])
    else:
        lines.append("import 'mod_0.dart';")
        if len(rec_range) > 0 and m_idx > 1:
            lines.append(f"import 'mod_{m_idx - 1}.dart' as prev_mod;")
        lines.append("")

    for i in rec_range:
        lines.extend([
            f"final class Rec_{i} {{",
            "  final NodeBase inner;",
            f"  const Rec_{i}(this.inner);",
            "}",
            "",
        ])

    for i in rec_range:
        extra = 1 if (edit == "leaf" and i == n - 1) else 0
        mask = seed_mask(seed, i)
        k = (i * 17 + 3 + extra) & M64
        if i == 0:
            lines.extend([
                "Rec_0 lift_0(int seed) {",
                f"  return Rec_0(combine(seed, seed ^ 0x5555555555555555, {hex_lit(k, mask)}));",
                "}",
                "",
            ])
        else:
            prev_ty = f"Rec_{i - 1}"
            if i == rec_range.start and m_idx > 1:
                prev_ty = f"prev_mod.Rec_{i - 1}"
            lines.extend([
                f"Rec_{i} lift_{i}({prev_ty} prev) {{",
                f"  return Rec_{i}(combine(prev.inner.a, prev.inner.b, {hex_lit(k, mask)}));",
                "}",
                "",
            ])

    if len(rec_range) > 0:
        start = rec_range.start
        last = rec_range.stop - 1
        lines.extend([
            "final class RunResult {",
            f"  final Rec_{last} rec;",
            "  final int acc;",
            "  const RunResult(this.rec, this.acc);",
            "}",
            "",
        ])
        if m_idx == 0:
            lines.append("RunResult run(int seed) {")
            lines.append("  int acc = 0;")
        else:
            prev_ty = f"Rec_{start - 1}" if m_idx == 1 else f"prev_mod.Rec_{start - 1}"
            lines.append(f"RunResult run({prev_ty} prev, int acc) {{")

        for i in rec_range:
            if i == 0:
                lines.append("  final Rec_0 r0 = lift_0(seed);")
            elif i == start:
                lines.append(f"  final Rec_{i} r{i} = lift_{i}(prev);")
            else:
                lines.append(f"  final Rec_{i} r{i} = lift_{i}(r{i - 1});")
            lines.append(f"  final int term_{i} = r{i}.inner.a ^ ((r{i}.inner.b << 1) + {i});")
            lines.append(f"  acc = ((acc << 3) | (acc >>> 61)) ^ term_{i};")
        lines.extend([f"  return RunResult(r{last}, acc);", "}", ""])
    else:
        lines.extend([
            "int runEmpty(int acc) => acc;",
            "",
        ])

    if m_idx == mod_count - 1 and edit == "bad":
        if len(rec_range) > 0:
            last = rec_range.stop - 1
            lines.extend([
                "final class BadRec {",
                "  final NodeBase inner;",
                "  const BadRec(this.inner);",
                "}",
                "",
                f"BadRec badTypeMismatch(Rec_{last} x) => x;",
                "",
            ])
        else:
            lines.extend([
                "final class BadRecA { final int v; const BadRecA(this.v); }",
                "final class BadRecB { final int v; const BadRecB(this.v); }",
                "BadRecB badTypeMismatch(BadRecA x) => x;",
                "",
            ])

    return "\n".join(lines)


def emit_main(ranges: list[range]) -> str:
    mod_count = len(ranges)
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
        "  final int seed = (args.isNotEmpty && args[0].isNotEmpty) ? parseU64(args[0]) : 1;",
        "  final r0 = mod_0.run(seed);",
        "  int acc = r0.acc;",
    ])
    for m_idx in range(1, mod_count):
        if len(ranges[m_idx]) > 0:
            lines.append(f"  final r{m_idx} = mod_{m_idx}.run(r{m_idx - 1}.rec, acc);")
            lines.append(f"  acc = r{m_idx}.acc;")
        else:
            lines.append(f"  acc = mod_{m_idx}.runEmpty(acc);")
    lines.extend([
        "  stdout.write('${hex64(acc)}\\n');",
        "}",
        "",
    ])
    return "\n".join(lines)


def main() -> int:
    ap = argparse.ArgumentParser(description="Dart scale_types stress emitter")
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
    main_content = emit_main(ranges)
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
