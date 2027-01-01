#!/usr/bin/env python
"""Emit Nim scale_types sources (supports --seed / DISP_STRESS_SEED)."""

from stress_emitter import emit, u64_lit


def shared(changed):
    c = 0xBF58476D1CE4E5B9 if changed else 0x9E3779B97F4A7C15
    return f"""type NodeBase* = object
  a*, b*: uint64

proc combine*(x: NodeBase, k: uint64): NodeBase =
  let na = (x.a xor (x.b shr 11)) + k + 0x{c:x}'u64
  let nb = (x.b xor (na shl 5)) + (k * 3 + 1)
  NodeBase(a: na xor (na shr 17), b: nb xor (nb shr 19))
"""


def declaration(i, edit, mask=0):
    k = i * 17 + 3 + (edit == "leaf")
    arg = f"Rec_{i - 1}" if i else "uint64"
    base = "prev.inner" if i else "NodeBase(a: prev, b: prev xor 0x5555555555555555'u64)"
    value = "prev" if edit == "bad" else f"Rec_{i}(inner: combine({base}, {u64_lit(k, mask)}))"
    return f"""type Rec_{i}* = object
  inner*: NodeBase

proc lift_{i}*(prev: {arg}): Rec_{i} =
  {value}
"""


def call(i):
    arg = f"r_{i - 1}" if i else "seed"
    return f"""let r_{i} = lift_{i}({arg})
let term_{i} = r_{i}.inner.a xor ((r_{i}.inner.b shl 1) + {i}'u64)
acc = ((acc shl 3) or (acc shr 61)) xor term_{i}"""


if __name__ == "__main__":
    emit(shared, declaration, call, types=True)
