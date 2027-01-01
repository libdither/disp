#!/usr/bin/env python
# Supports --seed / DISP_STRESS_SEED via stress_common.emit.
from stress_common import emit, main_source, seed_mask, u64_lit


def module(j, indices, shared, leaf, bad, seed=0):
    code = [f"module Mod{j}", ""]
    if j == 0:
        c = "0xbf58476d1ce4e5b9" if shared else "0x9e3779b97f4a7c15"
        code.append(f"""let mix (x: uint64) k =
    let a = (x ^^^ (x >>> 13)) + k + {c}UL
    let b = (a ^^^ (a <<< 7)) + (k * 3UL + 1UL)
    b ^^^ (b >>> 17)
""")
    else:
        code.append("open Mod0")
    for i in indices:
        k0 = u64_lit(17 * i + 3 + (i == leaf), seed_mask(seed, i))
        code.append(f"""let fn_{i} x =
    let a = mix x {k0}
    let b = (a ^^^ (a >>> 11)) + {31*i+7}UL
    let c =
        if (b &&& 1UL) = 0UL then (b + {13*i+5}UL) ^^^ (b <<< 5)
        else (b ^^^ {29*i+11}UL) + (b >>> 3)
    c ^^^ (c >>> 19)
""")
    if bad:
        code.append('let broken: uint64 = "bad"')
    code.append("let run (seed: uint64) =\n    let mutable acc = seed")
    for i in indices:
        code.append(f"    acc <- fn_{i} acc ^^^ ((acc <<< 1) + {i}UL)")
    return "\n".join(code) + "\n    acc\n"


if __name__ == "__main__":
    emit(module, main_source)
