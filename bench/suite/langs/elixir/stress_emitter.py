#!/usr/bin/env python
"""Generate Elixir compile-stress sources, preserving untouched file timestamps."""

import argparse
import json
import os
from pathlib import Path


def seed_mask(seed: int, idx: int) -> int:
    if not seed:
        return 0
    x = ((seed * 0x9E3779B97F4A7C15) ^ ((idx + 1) * 0x517CC1B727220A95)) & 0xFFFFFFFFFFFFFFFF
    return ((x ^ (x >> 29)) & 0x7FFFFFFF) or 1


def lit(val: int, mask: int) -> str:
    if not mask:
        return str(val)
    return f"bxor({val ^ mask}, {mask})"


def emit(module_source, main_source):
    parser = argparse.ArgumentParser()
    parser.add_argument("--funcs", type=int, required=True)
    parser.add_argument("--modules", type=int, required=True)
    parser.add_argument("--out-dir", type=Path, required=True)
    parser.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    parser.add_argument("--seed", type=int, default=None)
    args = parser.parse_args()
    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    n, m = max(1, args.funcs), max(1, args.modules)
    root = args.out_dir.resolve()
    root.mkdir(parents=True, exist_ok=True)
    sources = []
    loc = 0

    def write(name, text):
        nonlocal loc
        path = root / f"{name}.ex"
        if not path.exists() or path.read_text() != text:
            path.write_text(text)
        sources.append(str(path))
        loc += len(text.splitlines())

    size, extra = divmod(n, m)
    start = 0
    for j in range(m):
        end = start + size + (j < extra)
        indices = range(start, end)
        text = module_source(j, indices, args.edit == "shared", n - 1 if args.edit == "leaf" else -1,
                             j == m - 1 and args.edit == "bad", seed)
        write(f"Mod{j}", text)
        start = end
    write("Main", main_source(min(n, m)))
    print(json.dumps(dict(entry=sources[-1], sources=sources, funcs=n, modules=m, loc=loc)))


def module(j, indices, shared, leaf, bad, seed=0):
    code = [f"defmodule Mod{j} do", "  import Bitwise", "  @mask 0xffffffffffffffff"]
    if j == 0:
        c = "0xbf58476d1ce4e5b9" if shared else "0x9e3779b97f4a7c15"
        code.append(f"""  def mix(x, k) do
    a = band(bxor(x, x >>> 13) + k + {c}, @mask)
    b = band(bxor(a, a <<< 7) + k * 3 + 1, @mask)
    bxor(b, b >>> 17)
  end
""")
    for i in indices:
        mask = seed_mask(seed, i)
        k0 = lit(17 * i + 3 + (i == leaf), mask)
        code.append(f"""  def fn_{i}(x) do
    a = Mod0.mix(x, {k0})
    b = band(bxor(a, a >>> 11) + {31*i+7}, @mask)
    c = if band(b, 1) == 0 do
      band(bxor(b + {13*i+5}, b <<< 5), @mask)
    else
      band(bxor(b, {29*i+11}) + (b >>> 3), @mask)
    end
    bxor(c, c >>> 19)
  end
""")
    if bad:
        code.append("  def broken(), do: undefined_function()")
    code.append("  def run(acc) do")
    for i in indices:
        code.append(f"    acc = bxor(fn_{i}(acc), band((acc <<< 1) + {i}, @mask))")
    return "\n".join(code) + "\n    acc\n  end\nend\n"


def main_source(count):
    lines = ["defmodule Main do", "  def main(args) do",
             '    acc = String.to_integer(List.first(args, "1"))']
    for j in range(count):
        lines.append(f"    acc = Mod{j}.run(acc)")
    lines.append('    acc |> Integer.to_string(16) |> String.downcase() |> String.pad_leading(16, "0") |> IO.puts()')
    return "\n".join(lines) + "\n  end\nend\n"


if __name__ == "__main__":
    emit(module, main_source)
