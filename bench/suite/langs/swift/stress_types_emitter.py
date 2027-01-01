#!/usr/bin/env python
"""Emit Swift scale_types sources (supports --seed / DISP_STRESS_SEED)."""

from stress_emitter import emit, u64_lit


def shared(changed):
    c = 0xBF58476D1CE4E5B9 if changed else 0x9E3779B97F4A7C15
    return f"""struct NodeBase {{ let a, b: UInt64 }}
func combine(_ x: NodeBase, _ k: UInt64) -> NodeBase {{
    let a = (x.a ^ (x.b >> 11)) &+ k &+ 0x{c:x}
    let b = (x.b ^ (a << 5)) &+ (k &* 3 &+ 1)
    return NodeBase(a: a ^ (a >> 17), b: b ^ (b >> 19))
}}
"""


def declaration(i, edit, mask=0):
    k = i * 17 + 3 + (edit == "leaf")
    arg = f"Rec_{i - 1}" if i else "UInt64"
    base = "prev.inner" if i else "NodeBase(a: prev, b: prev ^ 0x5555555555555555)"
    value = "prev" if edit == "bad" else f"Rec_{i}(inner: combine({base}, {u64_lit(k, mask)}))"
    return f"""struct Rec_{i} {{ let inner: NodeBase }}
func lift_{i}(_ prev: {arg}) -> Rec_{i} {{ {value} }}
"""


def call(i):
    arg = f"r_{i - 1}" if i else "seed"
    return f"""let r_{i} = lift_{i}({arg})
let term_{i} = r_{i}.inner.a ^ ((r_{i}.inner.b << 1) &+ {i})
acc = ((acc << 3) | (acc >> 61)) ^ term_{i}"""


if __name__ == "__main__":
    emit(shared, declaration, call, types=True)
