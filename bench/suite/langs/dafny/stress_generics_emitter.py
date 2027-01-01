#!/usr/bin/env python
"""Parametric Dafny generics compile-stress emitter for scale_generics."""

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


def bv64_hex_lit(val: int, mask: int) -> str:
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
    lines: list[str] = [f"module Mod{m_idx} {{"]
    if m_idx > 0:
        lines.append("  import Mod0")
        lines.append("")

    if m_idx == 0:
        c_hex = "0x2545f4914f6cdd1d" if edit == "shared" else "0x94d049bb133111eb"
        lines.extend(
            [
                "  function Step<T>(tag: T, extract: T -> bv64, acc: bv64): bv64 {",
                "    var s: bv64 := extract(tag);",
                f"    var c: bv64 := {c_hex};",
                "    var a: bv64 := (acc ^ (acc >> 13)) + s + c;",
                "    var b: bv64 := (a ^ (a << 7)) * (s | 1);",
                "    b ^ (b >> 17)",
                "  }",
                "",
            ]
        )

    for i in tag_range:
        extra = 1 if (edit == "leaf" and i == n - 1) else 0
        mask = seed_mask(seed, i)
        salt = (i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + extra) & M64
        lines.extend(
            [
                f"  datatype Tag_{i} = Tag_{i} {{",
                f"    function Salt(): bv64 {{ {bv64_hex_lit(salt, mask)} }}",
                "  }",
                "",
            ]
        )

    step_call = "Step" if m_idx == 0 else "Mod0.Step"
    lines.extend(["  method Run(acc0: bv64) returns (acc: bv64) {", "    acc := acc0;"])
    for i in tag_range:
        lines.append(f"    acc := {step_call}<Tag_{i}>(Tag_{i}, (t: Tag_{i}) => t.Salt(), acc) ^ ((acc << 1) + {i});")
    lines.extend(["  }", ""])

    if m_idx == mod_count - 1 and edit == "bad":
        lines.extend(
            [
                "  datatype BadTag = BadTag",
                f"  function BadGenericError(): bv64 {{ {step_call}<BadTag>(BadTag, (t: BadTag) => t.Salt(), 0) }}",
                "",
            ]
        )

    lines.append("}")
    lines.append("")
    return "\n".join(lines)


def emit_main(mod_count: int) -> str:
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
        "  var acc: bv64 := seed;",
    ]
    for m_idx in range(mod_count):
        lines.append(f"  acc := Mod{m_idx}.Run(acc);")
    lines.extend(["  PrintHex16(acc);", "}", ""])
    return "\n".join(lines)


def main() -> int:
    ap = argparse.ArgumentParser(description="Dafny scale_generics stress emitter")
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
    main_content = emit_main(m)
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
