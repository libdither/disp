#!/usr/bin/env python
# Supports --seed / DISP_STRESS_SEED via stress_common.emit.
from stress_common import emit, seed_mask, u64_lit


def module(j, indices, shared, leaf, bad, seed=0):
    code = [f"object Mod{j} {{"]
    if j == 0:
        c = "0xbf58476d1ce4e5b9" if shared else "0x9e3779b97f4a7c15"
        code.append(f"""    class NodeBase(val a: ULong, val b: ULong)
    fun combine(x: NodeBase, k: ULong): NodeBase {{
        val a = (x.a xor (x.b shr 11)) + k + {c}uL
        val b = (x.b xor (a shl 5)) + (k * 3uL + 1uL)
        return NodeBase(a xor (a shr 17), b xor (b shr 19))
    }}""")
    if bad:
        code.append("    class Other(val inner: Mod0.NodeBase)\n    fun broken(x: Mod0.Rec_0): Other = x")
    first = "ULong" if j == 0 else f"Mod{j-1}.Rec_{indices.start-1}"
    for i in indices:
        prev = first if i == indices.start else f"Rec_{i-1}"
        x = "Mod0.NodeBase(p, p xor 0x5555555555555555uL)" if i == 0 else "p.inner"
        code.append(f"    class Rec_{i}(val inner: Mod0.NodeBase)")
        k0 = u64_lit(17 * i + 3 + (i == leaf), seed_mask(seed, i))
        code.append(f"    fun lift_{i}(p: {prev}) = Rec_{i}(Mod0.combine({x}, {k0}))")
    if indices:
        code.append(f"    fun run(prev: {first}, initial: ULong): Pair<Rec_{indices.stop-1}, ULong> {{")
        code.append("        var acc = initial")
        for i in indices:
            arg = "prev" if i == indices.start else f"r{i-1}"
            code.append(f"        val r{i} = lift_{i}({arg})")
            code.append(f"        acc = acc.rotateLeft(3) xor r{i}.inner.a xor ((r{i}.inner.b shl 1) + {i}uL)")
        code.append(f"        return Pair(r{indices.stop-1}, acc)\n    }}")
    return "\n".join(code) + "\n}\n"


def main_source(count):
    lines = ["fun main(args: Array<String>) {", "    val seed = args.firstOrNull()?.toULong() ?: 1uL",
             "    val r0 = Mod0.run(seed, 0uL)"]
    for j in range(1, count):
        lines.append(f"    val r{j} = Mod{j}.run(r{j-1}.first, r{j-1}.second)")
    lines.append(f"    println(r{count-1}.second.toString(16).padStart(16, '0'))")
    return "\n".join(lines) + "\n}\n"


if __name__ == "__main__":
    emit(module, main_source)
