#!/usr/bin/env python
"""Generate Gleam parametric generics compile-stress sources for scale_generics."""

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


def hex_lit(val: int, mask: int) -> str:
    if not mask:
        return f"0x{val:x}"
    return f"bxor(0x{val ^ mask:x}, 0x{mask:x})"

BIT_FFI = """@external(erlang, "erlang", "band")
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
"""


def write_if_changed(path: Path, text: str) -> None:
    if path.is_file() and path.read_text(encoding="utf-8") == text:
        return
    path.write_text(text, encoding="utf-8")


def render_module(j: int, indices: range, shared: bool, leaf: int, bad: bool, seed: int = 0) -> str:
    lines: list[str] = []
    if j > 0:
        lines.append("import mod_0")
    lines.append(BIT_FFI)

    if j == 0:
        c = 0x2545F4914F6CDD1D if shared else 0x94D049BB133111EB
        lines.append(
            f"""pub type Salt(t) {{
  Salt(tag: t, salt: fn(t) -> Int)
}}

pub fn step(acc: Int, desc: Salt(t)) -> Int {{
  let s = desc.salt(desc.tag)
  let a = band(bxor(acc, bsr(acc, 13)) + s + 0x{c:x}, mask)
  let b = band(bxor(a, band(bsl(a, 7), mask)) * bor(s, 1), mask)
  bxor(b, bsr(b, 17))
}}
"""
        )

    salt_ctor = "Salt" if j == 0 else "mod_0.Salt"
    step_call = "step" if j == 0 else "mod_0.step"

    for i in indices:
        extra = 1 if i == leaf else 0
        mask = seed_mask(seed, i)
        salt_i = (i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + extra) & M64
        lines.append(
            f"""pub type Tag{i} {{
  Tag{i}
}}

fn salt_{i}(_t: Tag{i}) -> Int {{
  {hex_lit(salt_i, mask)}
}}

fn step_{i}(acc: Int) -> Int {{
  {step_call}(acc, {salt_ctor}(Tag{i}, salt_{i}))
}}
"""
        )

    if bad:
        lines.append(
            f"""fn bad_generic() -> Int {{
  {step_call}(1, {salt_ctor}(123, fn(_s: String) -> Int {{ 0 }}))
}}
"""
        )

    lines.append("pub fn run(acc: Int) -> Int {")
    for i in indices:
        lines.append(f"  let acc = bxor(step_{i}(acc), band(band(bsl(acc, 1), mask) + {i}, mask))")
    lines.append("  acc")
    lines.append("}")
    return "\n".join(lines) + "\n"


def render_main(mod_count: int) -> str:
    lines = [f"import mod_{j}" for j in range(mod_count)]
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

fn pad_hex(s: String) -> String {
  case byte_size(s) < 16 {
    True -> pad_hex("0" <> s)
    False -> s
  }
}

pub fn main(args: List(String)) -> Nil {
  let acc = case args {
    [a, ..] -> band(str_to_int(a), 0xffffffffffffffff)
    [] -> 1
  }"""
    )
    for j in range(mod_count):
        lines.append(f"  let acc = mod_{j}.run(acc)")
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
    sources: list[str] = []
    loc = 0

    def emit_file(name: str, text: str) -> None:
        nonlocal loc
        path = root / f"{name}.gleam"
        write_if_changed(path, text)
        sources.append(str(path))
        loc += len(text.splitlines())

    size, extra = divmod(n, m)
    start = 0
    for j in range(m):
        end = start + size + (1 if j < extra else 0)
        text = render_module(
            j,
            range(start, end),
            args.edit == "shared",
            n - 1 if args.edit == "leaf" else -1,
            j == m - 1 and args.edit == "bad",
            seed,
        )
        emit_file(f"mod_{j}", text)
        start = end

    emit_file("main", render_main(m))
    print(json.dumps({"entry": sources[-1], "sources": sources, "funcs": n, "modules": m, "loc": loc}))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
