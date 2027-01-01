#!/usr/bin/env python
# Supports --seed / DISP_STRESS_SEED via stress_common.emit.
from stress_common import emit, main_source, seed_mask, u64_lit


def module(j, indices, shared, leaf, bad, seed=0):
    code = [f"module Mod{j}", ""]
    if j == 0:
        c = "0x2545f4914f6cdd1d" if shared else "0x94d049bb133111eb"
        code.append(f"""type Salt = abstract member Value: uint64
let step<'T when 'T :> Salt> (tag: 'T) (x: uint64) =
    let s = tag.Value
    let a = (x ^^^ (x >>> 13)) + s + {c}UL
    let b = (a ^^^ (a <<< 7)) * (s ||| 1UL)
    b ^^^ (b >>> 17)
""")
    else:
        code.append("open Mod0")
    for i in indices:
        salt = (i * 0x9e3779b97f4a7c15 + 0xbf58476d1ce4e5b9 + (i == leaf)) % 2**64
        code.append(f"type Tag_{i}() =\n    interface Salt with member _.Value = {u64_lit(salt, seed_mask(seed, i))}")
    if bad:
        code.append("let broken = step<int> 1 0UL")
    code.append("let run (seed: uint64) =\n    let mutable acc = seed")
    for i in indices:
        code.append(f"    acc <- step<Tag_{i}> (Tag_{i}()) acc ^^^ ((acc <<< 1) + {i}UL)")
    return "\n".join(code) + "\n    acc\n"


if __name__ == "__main__":
    emit(module, main_source)
