#!/usr/bin/env python
"""Parametric C# nominal type-chain compile-stress emitter for scale_types."""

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
        return f"{v}UL"
    return f"(0x{v ^ mask:016x}UL ^ 0x{mask:016x}UL)"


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
    lines: list[str] = [f"public static class Mod{m_idx}", "{"]

    if m_idx == 0:
        c_hex = "0xbf58476d1ce4e5b9UL" if edit == "shared" else "0x9e3779b97f4a7c15UL"
        lines.extend(
            [
                "    public readonly struct NodeBase",
                "    {",
                "        public readonly ulong A;",
                "        public readonly ulong B;",
                "        public NodeBase(ulong a, ulong b) { A = a; B = b; }",
                "    }",
                "",
                "    public static NodeBase Combine(NodeBase x, ulong k)",
                "    {",
                f"        const ulong c = {c_hex};",
                "        ulong na = (x.A ^ (x.B >> 11)) + k + c;",
                "        ulong nb = (x.B ^ (na << 5)) + (k * 3UL + 1UL);",
                "        return new NodeBase(na ^ (na >> 17), nb ^ (nb >> 19));",
                "    }",
                "",
            ]
        )

    node_base_type = "NodeBase" if m_idx == 0 else "Mod0.NodeBase"
    combine_call = "Combine" if m_idx == 0 else "Mod0.Combine"

    if len(rec_range) > 0:
        start = rec_range.start
        last = rec_range.stop - 1
        for i in rec_range:
            extra = 1 if (edit == "leaf" and i == n - 1) else 0
            mask = seed_mask(seed, i)
            lines.extend(
                [
                    f"    public readonly struct Rec_{i}",
                    "    {",
                    f"        public readonly {node_base_type} Inner;",
                    f"        public Rec_{i}({node_base_type} inner) {{ Inner = inner; }}",
                    "    }",
                    "",
                ]
            )
            if i == 0:
                lines.extend(
                    [
                        "    public static Rec_0 Lift_0(ulong seed)",
                        "    {",
                        "        var base0 = new NodeBase(seed, seed ^ 0x5555555555555555UL);",
                        f"        return new Rec_0(Combine(base0, {u64_lit(3 + extra, mask)}));",
                        "    }",
                        "",
                    ]
                )
            else:
                prev_type = f"Mod{m_idx - 1}.Rec_{i - 1}" if i == start else f"Rec_{i - 1}"
                lines.extend(
                    [
                        f"    public static Rec_{i} Lift_{i}({prev_type} prev)",
                        "    {",
                        f"        return new Rec_{i}({combine_call}(prev.Inner, {u64_lit(i * 17 + 3 + extra, mask)}));",
                        "    }",
                        "",
                    ]
                )

        lines.extend(
            [
                "    public readonly struct RunResult",
                "    {",
                f"        public readonly Rec_{last} Rec;",
                "        public readonly ulong Acc;",
                f"        public RunResult(Rec_{last} rec, ulong acc) {{ Rec = rec; Acc = acc; }}",
                "    }",
                "",
            ]
        )

        if m_idx == 0:
            lines.extend(
                [
                    "    public static RunResult Run(ulong seed)",
                    "    {",
                    "        ulong acc = 0UL;",
                ]
            )
        else:
            lines.extend(
                [
                    f"    public static RunResult Run(Mod{m_idx - 1}.Rec_{start - 1} prev, ulong acc)",
                    "    {",
                ]
            )

        for i in rec_range:
            if i == 0:
                lines.append("        var r0 = Lift_0(seed);")
            elif i == start:
                lines.append(f"        var r{i} = Lift_{i}(prev);")
            else:
                lines.append(f"        var r{i} = Lift_{i}(r{i - 1});")
            lines.extend(
                [
                    f"        ulong term_{i} = r{i}.Inner.A ^ ((r{i}.Inner.B << 1) + {i}UL);",
                    f"        acc = ((acc << 3) | (acc >> 61)) ^ term_{i};",
                ]
            )
        lines.extend([f"        return new RunResult(r{last}, acc);", "    }", ""])
    else:
        lines.extend(
            [
                "    public static ulong Run(ulong acc) => acc;",
                "",
            ]
        )

    if m_idx == mod_count - 1 and edit == "bad":
        if len(rec_range) > 0:
            last = rec_range.stop - 1
            lines.extend(
                [
                    "    public readonly struct BadRec",
                    "    {",
                    f"        public readonly {node_base_type} Inner;",
                    f"        public BadRec({node_base_type} inner) {{ Inner = inner; }}",
                    "    }",
                    "",
                    f"    public static BadRec BadTypeMismatch(Rec_{last} x) => x;",
                    "",
                ]
            )
        else:
            lines.extend(
                [
                    "    public readonly struct BadRecA { public readonly ulong V; public BadRecA(ulong v) { V = v; } }",
                    "    public readonly struct BadRecB { public readonly ulong V; public BadRecB(ulong v) { V = v; } }",
                    "    public static BadRecB BadTypeMismatch(BadRecA x) => x;",
                    "",
                ]
            )

    lines.append("}")
    lines.append("")
    return "\n".join(lines)


def emit_main(ranges: list[range]) -> str:
    mod_count = len(ranges)
    lines: list[str] = [
        "using System;",
        "using System.Globalization;",
        "",
        "class Program",
        "{",
        "    static void Main(string[] args)",
        "    {",
        "        ulong seed = 1UL;",
        "        if (args.Length > 0 && !string.IsNullOrEmpty(args[0]))",
        "        {",
        "            if (ulong.TryParse(args[0], NumberStyles.Integer, CultureInfo.InvariantCulture, out ulong v))",
        "                seed = v;",
        "        }",
        "        var r0 = Mod0.Run(seed);",
        "        ulong acc = r0.Acc;",
    ]
    for m_idx in range(1, mod_count):
        if len(ranges[m_idx]) > 0:
            lines.append(f"        var r{m_idx} = Mod{m_idx}.Run(r{m_idx - 1}.Rec, acc);")
            lines.append(f"        acc = r{m_idx}.Acc;")
        else:
            lines.append(f"        acc = Mod{m_idx}.Run(acc);")
    lines.extend(
        [
            '        Console.Write(acc.ToString("x16", CultureInfo.InvariantCulture) + "\\n");',
            "    }",
            "}",
            "",
        ]
    )
    return "\n".join(lines)


def main() -> int:
    ap = argparse.ArgumentParser(description="C# scale_types stress emitter")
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
        mod_path = out_dir / f"mod_{m_idx}.cs"
        content = emit_module(m_idx, m, ranges[m_idx], n, args.edit, seed)
        write_if_changed(mod_path, content)
        sources.append(str(mod_path))
        total_loc += len(content.splitlines())

    main_path = out_dir / "Program.cs"
    main_content = emit_main(ranges)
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
