#!/usr/bin/env python
"""Parametric Go nominal type-chain compile-stress emitter for scale_types."""

from __future__ import annotations

import argparse
import json
from pathlib import Path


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


def emit_module(m_idx: int, mod_count: int, rec_range: range, n: int, edit: str) -> str:
    lines: list[str] = [f"package mod_{m_idx}", ""]

    if m_idx > 0 and len(rec_range) > 0:
        if m_idx == 1:
            lines.extend(['import "stress/mod_0"', ""])
        else:
            lines.extend(
                [
                    "import (",
                    '\t"stress/mod_0"',
                    f'\t"stress/mod_{m_idx - 1}"',
                    ")",
                    "",
                ]
            )

    if m_idx == 0:
        c_hex = "0xbf58476d1ce4e5b9" if edit == "shared" else "0x9e3779b97f4a7c15"
        lines.extend(
            [
                "type NodeBase struct {",
                "\tA uint64",
                "\tB uint64",
                "}",
                "",
                "func Combine(x NodeBase, k uint64) NodeBase {",
                f"\tconst c uint64 = {c_hex}",
                "\tna := (x.A ^ (x.B >> 11)) + k + c",
                "\tnb := (x.B ^ (na << 5)) + (k*3 + 1)",
                "\treturn NodeBase{",
                "\t\tA: na ^ (na >> 17),",
                "\t\tB: nb ^ (nb >> 19),",
                "\t}",
                "}",
                "",
            ]
        )

    node_base_type = "NodeBase" if m_idx == 0 else "mod_0.NodeBase"
    combine_call = "Combine" if m_idx == 0 else "mod_0.Combine"

    if len(rec_range) > 0:
        start = rec_range.start
        last = rec_range.stop - 1
        for i in rec_range:
            extra = 1 if (edit == "leaf" and i == n - 1) else 0
            lines.extend(
                [
                    f"type Rec_{i} struct {{",
                    f"\tInner {node_base_type}",
                    "}",
                    "",
                ]
            )
            if i == 0:
                lines.extend(
                    [
                        "func Lift_0(seed uint64) Rec_0 {",
                        "\tbase0 := NodeBase{A: seed, B: seed ^ 0x5555555555555555}",
                        f"\treturn Rec_0{{Inner: Combine(base0, {3 + extra})}}",
                        "}",
                        "",
                    ]
                )
            else:
                prev_type = f"mod_{m_idx - 1}.Rec_{i - 1}" if i == start else f"Rec_{i - 1}"
                lines.extend(
                    [
                        f"func Lift_{i}(prev {prev_type}) Rec_{i} {{",
                        f"\treturn Rec_{i}{{Inner: {combine_call}(prev.Inner, {i * 17 + 3 + extra})}}",
                        "}",
                        "",
                    ]
                )

        if m_idx == 0:
            lines.extend(
                [
                    f"func Run(seed uint64) (Rec_{last}, uint64) {{",
                    "\tvar acc uint64",
                    "\tvar term, rot uint64",
                ]
            )
        else:
            lines.extend(
                [
                    f"func Run(prev mod_{m_idx - 1}.Rec_{start - 1}, acc uint64) (Rec_{last}, uint64) {{",
                    "\tvar term, rot uint64",
                ]
            )

        for i in rec_range:
            if i == 0:
                lines.append("\tr0 := Lift_0(seed)")
            elif i == start:
                lines.append(f"\tr{i} := Lift_{i}(prev)")
            else:
                lines.append(f"\tr{i} := Lift_{i}(r{i - 1})")
            lines.extend(
                [
                    f"\tterm = r{i}.Inner.A ^ ((r{i}.Inner.B << 1) + {i})",
                    "\trot = (acc << 3) | (acc >> 61)",
                    "\tacc = rot ^ term",
                ]
            )
        lines.extend([f"\treturn r{last}, acc", "}", ""])
    else:
        lines.extend(
            [
                "func Run(acc uint64) uint64 {",
                "\treturn acc",
                "}",
                "",
            ]
        )

    if m_idx == mod_count - 1 and edit == "bad":
        if len(rec_range) > 0:
            last = rec_range.stop - 1
            lines.extend(
                [
                    "type BadRec struct {",
                    f"\tInner {node_base_type}",
                    "}",
                    "",
                    f"func BadTypeMismatch(x Rec_{last}) BadRec {{",
                    "\treturn x",
                    "}",
                    "",
                ]
            )
        else:
            lines.extend(
                [
                    "type BadRecA struct{ V uint64 }",
                    "type BadRecB struct{ V uint64 }",
                    "",
                    "func BadTypeMismatch(x BadRecA) BadRecB {",
                    "\treturn x",
                    "}",
                    "",
                ]
            )

    return "\n".join(lines)


def emit_main(ranges: list[range]) -> str:
    mod_count = len(ranges)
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
            "\tr0, acc := mod_0.Run(seed)",
        ]
    )
    last_non_empty = 0
    for m_idx in range(1, mod_count):
        if len(ranges[m_idx]) > 0:
            lines.append(f"\tr{m_idx}, acc := mod_{m_idx}.Run(r{m_idx - 1}, acc)")
            last_non_empty = m_idx
        else:
            lines.append(f"\tacc = mod_{m_idx}.Run(acc)")
    lines.extend(
        [
            f"\t_ = r{last_non_empty}",
            '\tfmt.Printf("%016x\\n", acc)',
            "}",
            "",
        ]
    )
    return "\n".join(lines)


def main() -> int:
    ap = argparse.ArgumentParser(description="Go scale_types stress emitter")
    ap.add_argument("--funcs", type=int, required=True)
    ap.add_argument("--modules", type=int, required=True)
    ap.add_argument("--out-dir", required=True)
    ap.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    args = ap.parse_args()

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
        content = emit_module(m_idx, m, ranges[m_idx], n, args.edit)
        write_if_changed(mod_path, content)
        sources.append(str(mod_path))
        total_loc += len(content.splitlines())

    main_path = out_dir / "main.go"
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
