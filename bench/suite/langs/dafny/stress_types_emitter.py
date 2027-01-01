#!/usr/bin/env python
"""Parametric Dafny nominal type-chain + proof-leaf compile-stress emitter for scale_types."""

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
    return ((x ^ (x >> 29)) & 0x7FFFFFFF) or 1


def bv64_lit(val: int, mask: int) -> str:
    v = val & M64
    if not mask:
        return str(v)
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


def emit_module(m_idx: int, mod_count: int, rec_range: range, n: int, edit: str, seed: int = 0) -> str:
    lines: list[str] = [f"module Mod{m_idx} {{"]
    if m_idx > 0:
        lines.append("  import Mod0")
        if len(rec_range) > 0 and m_idx - 1 > 0:
            lines.append(f"  import Mod{m_idx - 1}")
        lines.append("")

    if m_idx == 0:
        c_hex = "0xbf58476d1ce4e5b9" if edit == "shared" else "0x9e3779b97f4a7c15"
        lines.extend(
            [
                "  datatype NodeBase = NodeBase(a: bv64, b: bv64)",
                "",
                "  function Combine(x: NodeBase, k: bv64): NodeBase {",
                f"    var c: bv64 := {c_hex};",
                "    var na: bv64 := (x.a ^ (x.b >> 11)) + k + c;",
                "    var nb: bv64 := (x.b ^ (na << 5)) + (k * 3 + 1);",
                "    NodeBase(na ^ (na >> 17), nb ^ (nb >> 19))",
                "  }",
                "",
            ]
        )

    nb_ty = "NodeBase" if m_idx == 0 else "Mod0.NodeBase"
    comb_call = "Combine" if m_idx == 0 else "Mod0.Combine"

    if len(rec_range) > 0:
        start = rec_range.start
        last = rec_range.stop - 1
        for i in rec_range:
            extra = 1 if (edit == "leaf" and i == n - 1) else 0
            mask = seed_mask(seed, i)
            k_val = i * 17 + 3 + extra
            k_expr = bv64_lit(k_val, mask)
            lines.append(f"  datatype Rec_{i} = Rec_{i}(inner: {nb_ty})")
            if i == 0:
                lines.extend(
                    [
                        "  function Lift_0(seed: bv64): Rec_0 {",
                        f"    var base0 := {nb_ty}(seed, seed ^ 0x5555555555555555);",
                        f"    Rec_0({comb_call}(base0, {k_expr}))",
                        "  }",
                    ]
                )
            else:
                prev_ty = f"Mod{m_idx - 1}.Rec_{i - 1}" if i == start else f"Rec_{i - 1}"
                lines.extend(
                    [
                        f"  function Lift_{i}(prev: {prev_ty}): Rec_{i} {{",
                        f"    Rec_{i}({comb_call}(prev.inner, {k_expr}))",
                        "  }",
                    ]
                )
            lines.extend(
                [
                    f"  const Tag_{i}: nat := {k_val}",
                    f"  lemma Leaf_{i}(nb: {nb_ty})",
                    f"    ensures Rec_{i}(nb).inner == nb && Tag_{i} > 0",
                    "  {}",
                    "",
                ]
            )

        lines.append(f"  datatype RunResult = RunResult(rec: Rec_{last}, acc: bv64)")
        lines.append("")
        if m_idx == 0:
            lines.extend(
                [
                    "  method Run(seed: bv64) returns (res: RunResult) {",
                    "    var acc: bv64 := 0;",
                ]
            )
        else:
            lines.extend(
                [
                    f"  method Run(prev: Mod{m_idx - 1}.Rec_{start - 1}, acc0: bv64) returns (res: RunResult) {{",
                    "    var acc: bv64 := acc0;",
                ]
            )

        for i in rec_range:
            if i == 0:
                lines.append("    var r_0 := Lift_0(seed);")
            elif i == start:
                lines.append(f"    var r_{i} := Lift_{i}(prev);")
            else:
                lines.append(f"    var r_{i} := Lift_{i}(r_{i - 1});")
            lines.append(f"    var term_{i}: bv64 := r_{i}.inner.a ^ ((r_{i}.inner.b << 1) + {i});")
            lines.append(f"    acc := ((acc << 3) | (acc >> 61)) ^ term_{i};")
        lines.extend([f"    res := RunResult(r_{last}, acc);", "  }", ""])
    else:
        lines.extend(["  method Run(acc0: bv64) returns (acc: bv64) { acc := acc0; }", ""])

    if m_idx == mod_count - 1 and edit == "bad":
        if len(rec_range) > 0:
            last = rec_range.stop - 1
            lines.extend(
                [
                    f"  datatype BadRec = BadRec(inner: {nb_ty})",
                    f"  function BadTypeMismatch(x: Rec_{last}): BadRec {{ x }}",
                    "",
                ]
            )
        else:
            lines.extend(
                [
                    "  datatype BadRecA = BadRecA(v: bv64)",
                    "  datatype BadRecB = BadRecB(v: bv64)",
                    "  function BadTypeMismatch(x: BadRecA): BadRecB { x }",
                    "",
                ]
            )

    lines.append("}")
    lines.append("")
    return "\n".join(lines)


def emit_main(ranges: list[range]) -> str:
    mod_count = len(ranges)
    lines: list[str] = [
        "function ParseSeed(s: string): bv64 {",
        "  ParseSeedAux(s, 0, 0)",
        "}",
        "",
        "function ParseSeedAux(s: string, i: nat, acc: bv64): bv64",
        "  decreases |s| - i",
        "{",
        "  if i >= |s| then acc",
        "  else if '0' <= s[i] <= '9' then",
        "    ParseSeedAux(s, i + 1, acc * 10 + ((s[i] as int - '0' as int) as bv64))",
        "  else acc",
        "}",
        "",
        "method PrintHex16(v: bv64) {",
        '  var hex := "0123456789abcdef";',
        "  var s := new char[16];",
        "  var i := 0;",
        "  while i < 16 {",
        "    var shift := (15 - i) * 4;",
        "    var nib := ((v >> shift) & 0xf) as int;",
        "    s[i] := hex[nib];",
        "    i := i + 1;",
        "  }",
        '  print s[..], "\\n";',
        "}",
        "",
        "method Main(args: seq<string>) {",
        "  var seed: bv64 := 1;",
        "  if |args| > 1 && |args[1]| > 0 {",
        "    seed := ParseSeed(args[1]);",
        "  }",
        "  var r0 := Mod0.Run(seed);",
        "  var acc: bv64 := r0.acc;",
    ]
    for m_idx in range(1, mod_count):
        if len(ranges[m_idx]) > 0:
            lines.append(f"  var r{m_idx} := Mod{m_idx}.Run(r{m_idx - 1}.rec, acc);")
            lines.append(f"  acc := r{m_idx}.acc;")
        else:
            lines.append(f"  acc := Mod{m_idx}.Run(acc);")
    lines.extend(["  PrintHex16(acc);", "}", ""])
    return "\n".join(lines)


def main() -> int:
    ap = argparse.ArgumentParser(description="Dafny scale_types stress emitter")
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
        mod_path = out_dir / f"mod_{m_idx}.dfy"
        content = emit_module(m_idx, m, ranges[m_idx], n, args.edit, seed)
        write_if_changed(mod_path, content)
        sources.append(str(mod_path))
        total_loc += len(content.splitlines())

    main_path = out_dir / "Main.dfy"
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
