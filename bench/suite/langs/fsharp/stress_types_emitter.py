#!/usr/bin/env python
# Supports --seed / DISP_STRESS_SEED via stress_common.emit.
from stress_common import emit, seed_mask, u64_lit


def module(j, indices, shared, leaf, bad, seed=0):
    code = [f"module Mod{j}", ""]
    if j == 0:
        c = "0xbf58476d1ce4e5b9" if shared else "0x9e3779b97f4a7c15"
        code.append(f"""type NodeBase = {{ A: uint64; B: uint64 }}
let combine (x: NodeBase) k =
    let a = (x.A ^^^ (x.B >>> 11)) + k + {c}UL
    let b = (x.B ^^^ (a <<< 5)) + (k * 3UL + 1UL)
    {{ A = a ^^^ (a >>> 17); B = b ^^^ (b >>> 19) }}
""")
    else:
        code.append("open Mod0")
    for i in indices:
        prev = f"Rec_{i-1}"
        if i == 0:
            prev = "uint64"
        elif i == indices.start:
            prev = f"Mod{j-1}.{prev}"
        x = "{ A = p; B = p ^^^ 0x5555555555555555UL }" if i == 0 else "p.Inner"
        code.append(f"type Rec_{i} = {{ Inner: NodeBase }}")
        k0 = u64_lit(17 * i + 3 + (i == leaf), seed_mask(seed, i))
        code.append(f"let lift_{i} (p: {prev}) : Rec_{i} = {{ Inner = combine {x} {k0} }}")
    if bad:
        code.append("type Other = { Inner: NodeBase }\nlet broken (x: Rec_0) : Other = x")
    if indices:
        code.append("let run prev (initial: uint64) =\n    let mutable acc = initial")
        for i in indices:
            arg = "prev" if i == indices.start else f"r{i-1}"
            code.append(f"    let r{i} = lift_{i} {arg}")
            code.append(f"    let term{i} = r{i}.Inner.A ^^^ ((r{i}.Inner.B <<< 1) + {i}UL)")
            code.append(f"    acc <- ((acc <<< 3) ||| (acc >>> 61)) ^^^ term{i}")
        code.append(f"    r{indices.stop-1}, acc")
    return "\n".join(code) + "\n"


def main_source(count):
    lines = ["module Main", "", "[<EntryPoint>]", "let main (args: string[]) =",
             "    let seed = if args.Length = 0 then 1UL else uint64 args[0]",
             "    let r0, a0 = Mod0.run seed 0UL"]
    for j in range(1, count):
        lines.append(f"    let r{j}, a{j} = Mod{j}.run r{j-1} a{j-1}")
    return "\n".join(lines) + f'\n    printfn "%016x" a{count-1}\n    0\n'


if __name__ == "__main__":
    emit(module, main_source)
