"""Shared multi-file protocol and 64-bit operations for CakeML stress programs."""

import argparse
import json
import os
from pathlib import Path
import random


PRELUDE = """val word = Word64.fromInt;
val int = Word64.toInt;
val xor = Word64.xorb;
val plus = Word64.+;
fun left x k = Word64.<< x (word k);
fun right x k = Word64.>> x (word k);
fun mix x k = xor x (right x k);
fun triple k = plus (plus k (left k 1)) (word 1);
val seed = word (case CommandLine.arguments () of [] => 1 | s::_ => Option.valOf (Int.fromString s));
"""
OUTPUT = r"""fun hex x n digits =
  if n = 0 then String.implode digits
  else hex (right x 4) (n-1) (String.sub "0123456789abcdef" (int x mod 16)::digits);
print (hex acc 16 [] ^ "\n");
"""


def word_lit(value, mask):
    v = value & 0xFFFFFFFFFFFFFFFF
    if not mask:
        return f"word {v}"
    m = mask & 0xFFFFFFFFFFFFFFFF
    return f"(xor (word {v ^ m}) (word {m}))"


def emit(shared, block, bad):
    parser = argparse.ArgumentParser()
    parser.add_argument("--funcs", required=True, type=int)
    parser.add_argument("--modules", required=True, type=int)
    parser.add_argument("--out-dir", required=True, type=Path)
    parser.add_argument("--edit", choices=("none", "leaf", "shared", "bad"), default="none")
    parser.add_argument("--seed", type=int, default=os.environ.get("DISP_STRESS_SEED", "0"))
    args = parser.parse_args()
    n, m = max(1, args.funcs), max(1, args.modules)
    rng = random.Random(args.seed)
    root = args.out_dir.resolve()
    root.mkdir(parents=True, exist_ok=True)
    sources = []
    loc = 0

    def write(name, content):
        nonlocal loc
        path = root / name
        if not path.exists() or path.read_text() != content:
            path.write_text(content)
        sources.append(str(path))
        loc += content.count("\n")

    for j in range(m):
        text = PRELUDE + shared(args.edit == "shared") if j == 0 else ""
        for i in range(j * n // m, (j + 1) * n // m):
            mask = rng.getrandbits(64) if args.seed else 0
            extra = 1 if (args.edit == "leaf" and i == n - 1) else 0
            text += block(i, extra, mask)
        if args.edit == "bad" and j == m - 1:
            text += bad + "\n"
        write(f"mod_{j:04d}.cml", text)
    write("main.cml", OUTPUT)
    print(json.dumps(dict(entry=sources[-1], sources=sources, funcs=n, modules=m, loc=loc)))
