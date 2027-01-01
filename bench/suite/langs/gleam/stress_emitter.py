#!/usr/bin/env python
"""Generate Gleam compile-stress sources for scale_funcs, preserving untouched timestamps."""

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
    return f"bxor({val ^ mask}, {mask})"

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


def render_module(j: int, indices: range, shared: bool, leaf: int, bad: bool, seed: int = 0) -> str:
    lines: list[str] = []
    if j > 0:
        lines.append("import mod_0")
    lines.append(BIT_FFI)

    if j == 0:
        c = 0xBF58476D1CE4E5B9 if shared else 0x9E3779B97F4A7C15
        lines.append(
            f"""pub fn shared_mix(x: Int, k: Int) -> Int {{
  let a = band(bxor(x, bsr(x, 13)) + k + 0x{c:x}, mask)
  let b = band(bxor(a, band(bsl(a, 7), mask)) + band(k * 3 + 1, mask), mask)
  bxor(b, bsr(b, 17))
}}
"""
        )

    mix_call = "shared_mix" if j == 0 else "mod_0.shared_mix"
    for i in indices:
        extra = 1 if i == leaf else 0
        mask = seed_mask(seed, i)
        k0 = (i * 17 + 3 + extra) & M64
        k1 = (i * 31 + 7) & M64
        k2 = (i * 13 + 5) & M64
        k3 = (i * 29 + 11) & M64
        lines.append(
            f"""fn fn_{i}(x: Int) -> Int {{
  let v0 = {mix_call}(x, {int_lit(k0, mask)})
  let v1 = band(bxor(v0, bsr(v0, 11)) + {k1}, mask)
  let v2 = case band(v1, 1) {{
    0 -> band(bxor(band(v1 + {k2}, mask), band(bsl(v1, 5), mask)), mask)
    _ -> band(bxor(v1, {k3}) + bsr(v1, 3), mask)
  }}
  bxor(v2, bsr(v2, 19))
}}
"""
        )

    if bad:
        lines.append('fn broken() -> Int {\n  "intentional_type_error"\n}\n')

    lines.append("pub fn run(acc: Int) -> Int {")
    for i in indices:
        lines.append(f"  let acc = bxor(fn_{i}(acc), band(band(bsl(acc, 1), mask) + {i}, mask))")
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
