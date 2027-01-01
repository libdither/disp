"""Bend compile-stress generator. One shared module, M partitions and an entry."""
import argparse
import json
import os
from pathlib import Path
import random

GOLD = 0x9E3779B97F4A7C15
ALT = 0xBF58476D1CE4E5B9
IMPORT = "import Base\nimport ./wide.bend as W\n"


def word(x):
    return f"W.W{{{(x >> 32) & 0xffffffff}, {x & 0xffffffff}}}"


def shared(kind, constant):
    if kind == "types":
        return f"""
type Node is Data:
  Node{{a: W.Wide, b: W.Wide}}

def combine(node: Node, +k: W.Wide) -> Node:
  Node{{a, +b}} = node
  +x = W.plus(W.plus(W.xor(a, W.right(b, 11n)), k), {constant})
  +y = W.plus(W.xor(b, W.left(x, 5n)), W.plus(W.times(k, W.small(3)), W.small(1)))
  Node{{W.xor(x, W.right(x, 17n)), W.xor(y, W.right(y, 19n))}}

def fold(node: Node, acc: W.Wide, i: W.Wide) -> W.Wide:
  Node{{a, b}} = node
  W.xor(W.rotate(acc, 3n), W.xor(a, W.plus(W.left(b, 1n), i)))
"""
    if kind == "generics":
        start = """def step(-T: Data, salt: T -> W.Wide, tag: T, +x: W.Wide) -> W.Wide:
  +k = salt(tag)"""
        mix = "W.times(W.xor(a, W.left(a, 7n)), W.odd(k))"
    else:
        start = "def mix(+x: W.Wide, +k: W.Wide) -> W.Wide:"
        mix = "W.plus(W.xor(a, W.left(a, 7n)), W.plus(W.times(k, W.small(3)), W.small(1)))"
    return f"""
{start}
  +a = W.plus(W.plus(W.xor(x, W.right(x, 13n)), k), {constant})
  +b = {mix}
  W.xor(b, W.right(b, 17n))
"""


def emit(kind):
    parser = argparse.ArgumentParser()
    parser.add_argument("--funcs", type=int, required=True)
    parser.add_argument("--modules", type=int, default=1)
    parser.add_argument("--out-dir", type=Path, required=True)
    parser.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    parser.add_argument("--seed", type=int, default=int(os.getenv("DISP_STRESS_SEED") or 0))
    args = parser.parse_args()
    n, m = max(1, args.funcs), max(1, args.modules)
    directory = args.out_dir.resolve()
    directory.mkdir(parents=True, exist_ok=True)
    rng = random.Random(args.seed)

    def literal(value):
        mask = rng.getrandbits(64)
        return f"W.xor({word(value ^ mask)}, {word(mask)})"

    c = ALT if args.edit == "shared" else GOLD
    if kind == "generics":
        c = 0x2545F4914F6CDD1D if args.edit == "shared" else 0x94D049BB133111EB
    files = {"wide": Path(__file__).with_name("wide.bend").read_text()}
    entry = IMPORT
    prev = None
    calls = []
    for part in range(m):
        prefix = "S." if part else ""
        src = IMPORT
        if part:
            src += "import ./mod0.bend as S\n"
        else:
            src += shared(kind, literal(c))
        entry += f"import ./mod{part}.bend as M{part}\n"
        for i in range(part * n // m, (part + 1) * n // m):
            extra = int(args.edit == "leaf" and i == n - 1)
            k = literal(i * 17 + 3 + extra)
            if kind == "types":
                if i == 0:
                    inp = "+seed: W.Wide"
                    node = f"{prefix}Node{{seed, W.xor(seed, {word(0x5555555555555555)})}}"
                else:
                    ref = ""
                    if prev != part:
                        if prev:
                            src += f"import ./mod{prev}.bend as P\n"
                        ref = "P." if prev else "S."
                    inp = f"prior: {ref}Rec{i-1}"
                    node = f"{ref}unwrap{i-1}(prior)"
                src += f"""
type Rec{i} is Data:
  R{i}{{inner: {prefix}Node}}

def unwrap{i}(v: Rec{i}) -> {prefix}Node:
  R{i}{{node}} = v
  node

def lift{i}({inp}) -> Rec{i}:
  R{i}{{{prefix}combine({node}, {k})}}

def roundtrip{i}(v: {prefix}Node) -> {{unwrap{i}(R{i}{{v}}) == v : {prefix}Node}}:
  {{==}}
"""
                arg = f"r{i-1}" if i else "seed"
                calls.extend([f"+r{i} = M{part}.lift{i}({arg})",
                              f"+node{i} = M{part}.unwrap{i}(r{i})",
                              f"-proof{i} = M{part}.roundtrip{i}(node{i})",
                              f"acc = M0.fold(node{i}, acc, W.small({i}))"])
            else:
                if kind == "generics":
                    src += f"""
type Tag{i} is Data:
  T{i}{{}}

def salt{i}(tag: Tag{i}) -> W.Wide:
  {literal(i * GOLD + ALT + extra)}

def fn{i}(x: W.Wide) -> W.Wide:
  {prefix}step(Tag{i}, salt{i}, T{i}{{}}, x)
"""
                else:
                    src += f"""
def fn{i}(x: W.Wide) -> W.Wide:
  +v = {prefix}mix(x, {k})
  +a = W.plus(W.xor(v, W.right(v, 11n)), {literal(i*31+7)})
  +b = Bool.pick(W.Wide, U32.is_even(W.low(a)),
    W.xor(W.plus(a, {literal(i*13+5)}), W.left(a, 5n)),
    W.plus(W.xor(a, {literal(i*29+11)}), W.right(a, 3n)))
  W.xor(b, W.right(b, 19n))
"""
                calls.append(f"+acc = W.xor(M{part}.fn{i}(acc), W.plus(W.left(acc, 1n), W.small({i})))")
            prev = part
        if part == m - 1 and args.edit == "bad":
            src += '\ndef broken() -> W.Wide:\n  "wrong type"\n'
        files[f"mod{part}"] = src
    start = "acc = W.small(0)" if kind == "types" else "+acc = seed"
    entry += f"\ndef run(seed: W.Wide) -> W.Wide:\n  {start}\n"
    entry += "".join(f"  {call}\n" for call in calls)
    files["main"] = entry + """  acc

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    IO.print(W.hex(run(W.seed(args))))
"""
    paths = []
    for name, text in files.items():
        path = directory / f"{name}.bend"
        if not path.exists() or path.read_text() != text:
            path.write_text(text)
        paths.append(str(path))
    print(json.dumps(dict(entry=paths[-1], sources=paths, funcs=n, modules=m,
                          loc=sum(len(text.splitlines()) for text in files.values()))))
