#!/usr/bin/env python
# Supports --seed / DISP_STRESS_SEED via stress_common.emit.
from stress_common import emit, main_source, seed_mask, u64_lit


def module(j, indices, shared, leaf, bad, seed=0):
    code = [f"object Mod{j} {{"]
    if j == 0:
        c = "0xbf58476d1ce4e5b9" if shared else "0x9e3779b97f4a7c15"
        code.append(f"""    fun mix(x: ULong, k: ULong): ULong {{
        val a = (x xor (x shr 13)) + k + {c}uL
        val b = (a xor (a shl 7)) + (k * 3uL + 1uL)
        return b xor (b shr 17)
    }}""")
    for i in indices:
        k0 = u64_lit(17 * i + 3 + (i == leaf), seed_mask(seed, i))
        code.append(f"""    fun fn_{i}(x: ULong): ULong {{
        val a = Mod0.mix(x, {k0})
        val b = (a xor (a shr 11)) + {31*i+7}uL
        val c = if ((b and 1uL) == 0uL) (b + {13*i+5}uL) xor (b shl 5)
                else (b xor {29*i+11}uL) + (b shr 3)
        return c xor (c shr 19)
    }}""")
    if bad:
        code.append('    val broken: ULong = "bad"')
    code.append("    fun run(seed: ULong): ULong {\n        var acc = seed")
    for i in indices:
        code.append(f"        acc = fn_{i}(acc) xor ((acc shl 1) + {i}uL)")
    return "\n".join(code) + "\n        return acc\n    }\n}\n"


if __name__ == "__main__":
    emit(module, main_source)
