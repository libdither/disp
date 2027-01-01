#!/usr/bin/env python
"""Generate Gleam nominal type-chain compile-stress sources for scale_types."""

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


def int_lit(val: int, mask: int) -> str:
    if not mask:
        return str(val)
    return f"{val + mask} - {mask}"

BIT_FFI = """@external(erlang, "erlang", "band")
fn band(a: Int, b: Int) -> Int

@external(erlang, "erlang", "bxor")
fn bxor(a: Int, b: Int) -> Int

@external(erlang, "erlang", "bsl")
fn bsl(a: Int, b: Int) -> Int

@external(erlang, "erlang", "bsr")
fn bsr(a: Int, b: Int) -> Int

const mask = 0xffffffffffffffff
"""


def write_if_changed(path: Path, text: str) -> None:
    if path.is_file() and path.read_text(encoding="utf-8") == text:
        return
    path.write_text(text, encoding="utf-8")


def partition(n: int, m: int) -> list[tuple[int, int]]:
    base, rem = divmod(n, m)
    ranges: list[tuple[int, int]] = []
    cur = 0
    for idx in range(m):
        cnt = base + (1 if idx < rem else 0)
        ranges.append((cur, cur + cnt))
        cur += cnt
    return ranges


def render_module(
    j: int,
    start: int,
    end: int,
    owner: list[int],
    n: int,
    m: int,
    edit: str,
    seed: int = 0,
) -> str:
    lines: list[str] = []
    needed_mods: set[int] = set()
    if j > 0:
        needed_mods.add(0)
    if start > 0 and start < end:
        prev_m = owner[start - 1]
        if prev_m != j:
            needed_mods.add(prev_m)
    for mod in sorted(needed_mods):
        lines.append(f"import mod_{mod}")

    if j == 0:
        lines.append(BIT_FFI)
        c = 0xBF58476D1CE4E5B9 if edit == "shared" else 0x9E3779B97F4A7C15
        lines.append(
            f"""pub type NodeBase {{
  NodeBase(a: Int, b: Int)
}}

pub fn combine(x: NodeBase, k: Int) -> NodeBase {{
  let na = band(bxor(x.a, bsr(x.b, 11)) + k + 0x{c:x}, mask)
  let nb = band(bxor(x.b, band(bsl(na, 5), mask)) + band(k * 3 + 1, mask), mask)
  NodeBase(a: bxor(na, bsr(na, 17)), b: bxor(nb, bsr(nb, 19)))
}}
"""
        )

    nb_ty = "NodeBase" if j == 0 else "mod_0.NodeBase"
    comb_fn = "combine" if j == 0 else "mod_0.combine"

    for i in range(start, end):
        lines.append(f"pub type Rec{i} {{\n  Rec{i}(inner: {nb_ty})\n}}\n")
        extra = 1 if (edit == "leaf" and i == n - 1) else 0
        mask = seed_mask(seed, i)
        if i == 0:
            k0 = (3 + extra) & M64
            lines.append(
                f"""pub fn lift_0(seed: Int) -> Rec0 {{
  let base0 = NodeBase(a: seed, b: bxor(seed, 0x5555555555555555))
  Rec0(inner: {comb_fn}(base0, {int_lit(k0, mask)}))
}}
"""
            )
        else:
            ki = (i * 17 + 3 + extra) & M64
            prev_m = owner[i - 1]
            prev_ty = f"Rec{i - 1}" if prev_m == j else f"mod_{prev_m}.Rec{i - 1}"
            lines.append(
                f"""pub fn lift_{i}(prev: {prev_ty}) -> Rec{i} {{
  Rec{i}(inner: {comb_fn}(prev.inner, {int_lit(ki, mask)}))
}}
"""
            )

    if edit == "bad" and j == m - 1:
        rec0_ty = "Rec0" if j == 0 else "mod_0.Rec0"
        lines.append(
            f"""pub type BadNominal {{
  BadNominal(inner: {nb_ty})
}}

pub fn bad_nominal_mismatch(x: BadNominal) -> {rec0_ty} {{
  x
}}
"""
        )

    return "\n".join(lines) + "\n"


def render_main(ranges: list[tuple[int, int]], owner: list[int], n: int) -> str:
    used_mods = sorted({owner[i] for i in range(n)} | {0})
    lines = [f"import mod_{j}" for j in used_mods]
    lines.append(
        """
@external(erlang, "io", "put_chars")
fn put_chars(s: String) -> Nil

@external(erlang, "erlang", "binary_to_integer")
fn str_to_int(s: String) -> Int

@external(erlang, "erlang", "integer_to_binary")
fn int_to_base(x: Int, base: Int) -> String

@external(erlang, "string", "lowercase")
fn lowercase(s: String) -> String

@external(erlang, "erlang", "byte_size")
fn byte_size(s: String) -> Int

@external(erlang, "erlang", "band")
fn band(a: Int, b: Int) -> Int

@external(erlang, "erlang", "bor")
fn bor(a: Int, b: Int) -> Int

@external(erlang, "erlang", "bxor")
fn bxor(a: Int, b: Int) -> Int

@external(erlang, "erlang", "bsl")
fn bsl(a: Int, b: Int) -> Int

@external(erlang, "erlang", "bsr")
fn bsr(a: Int, b: Int) -> Int

const mask = 0xffffffffffffffff

fn fold_node(acc: Int, nb: mod_0.NodeBase, i: Int) -> Int {
  let term = bxor(nb.a, band(band(bsl(nb.b, 1), mask) + i, mask))
  let rot = bor(band(bsl(acc, 3), mask), bsr(acc, 61))
  bxor(rot, term)
}

fn pad_hex(s: String) -> String {
  case byte_size(s) < 16 {
    True -> pad_hex("0" <> s)
    False -> s
  }
}

pub fn main(args: List(String)) -> Nil {
  let seed = case args {
    [a, ..] -> band(str_to_int(a), mask)
    [] -> 1
  }
  let acc = 0"""
    )
    for i in range(n):
        m_i = owner[i]
        if i == 0:
            lines.append(f"  let r_0 = mod_{m_i}.lift_0(seed)")
        else:
            lines.append(f"  let r_{i} = mod_{m_i}.lift_{i}(r_{i - 1})")
        lines.append(f"  let acc = fold_node(acc, r_{i}.inner, {i})")
    lines.append('  put_chars(pad_hex(lowercase(int_to_base(acc, 16))) <> "\\n")')
    lines.append("}")
    return "\n".join(lines) + "\n"


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--funcs", type=int, required=True)
    ap.add_argument("--modules", type=int, required=True)
    ap.add_argument("--out-dir", type=Path, required=True)
    ap.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    ap.add_argument("--seed", type=int, default=None)
    args = ap.parse_args()

    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    n, m = max(1, args.funcs), max(1, args.modules)
    root = args.out_dir.resolve()
    root.mkdir(parents=True, exist_ok=True)

    ranges = partition(n, m)
    owner = [0] * n
    for j, (s, e) in enumerate(ranges):
        for i in range(s, e):
            owner[i] = j

    sources: list[str] = []
    loc = 0

    def emit_file(name: str, text: str) -> None:
        nonlocal loc
        path = root / f"{name}.gleam"
        write_if_changed(path, text)
        sources.append(str(path))
        loc += len(text.splitlines())

    for j, (s, e) in enumerate(ranges):
        text = render_module(j, s, e, owner, n, m, args.edit, seed)
        emit_file(f"mod_{j}", text)

    emit_file("main", render_main(ranges, owner, n))
    print(json.dumps({"entry": sources[-1], "sources": sources, "funcs": n, "modules": m, "loc": loc}))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
