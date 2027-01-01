#!/usr/bin/env python
# Supports --seed / DISP_STRESS_SEED via stress_common.emit.
from stress_common import emit, main_source, seed_mask, u64_lit


def module(j, indices, shared, leaf, bad, seed=0):
    code = [f"object Mod{j} {{"]
    if j == 0:
        c = "0x2545f4914f6cdd1d" if shared else "0x94d049bb133111eb"
        code.append(f"""    interface Salt {{ val salt: ULong }}
    fun <T : Salt> step(tag: T, x: ULong): ULong {{
        val s = tag.salt
        val a = (x xor (x shr 13)) + s + {c}uL
        val b = (a xor (a shl 7)) * (s or 1uL)
        return b xor (b shr 17)
    }}""")
    for i in indices:
        salt = (i * 0x9e3779b97f4a7c15 + 0xbf58476d1ce4e5b9 + (i == leaf)) % 2**64
        code.append(f"    class Tag_{i} : Mod0.Salt {{ override val salt = {u64_lit(salt, seed_mask(seed, i))} }}")
    if bad:
        code.append("    val broken = Mod0.step<Int>(1, 0uL)")
    code.append("    fun run(seed: ULong): ULong {\n        var acc = seed")
    for i in indices:
        code.append(f"        acc = Mod0.step<Tag_{i}>(Tag_{i}(), acc) xor ((acc shl 1) + {i}uL)")
    return "\n".join(code) + "\n        return acc\n    }\n}\n"


if __name__ == "__main__":
    emit(module, main_source)
