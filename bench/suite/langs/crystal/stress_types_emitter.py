#!/usr/bin/env python
"""Emit Crystal scale_types sources (supports --seed / DISP_STRESS_SEED)."""

from stress_emitter import emit, u64_lit


def shared(changed):
    c = 0xBF58476D1CE4E5B9 if changed else 0x9E3779B97F4A7C15
    return f"""record NodeBase, a : UInt64, b : UInt64

def combine(x : NodeBase, k : UInt64)
  na = (x.a ^ (x.b >> 11)) &+ k &+ 0x{c:x}_u64
  nb = (x.b ^ (na << 5)) &+ (k &* 3_u64 &+ 1_u64)
  NodeBase.new(na ^ (na >> 17), nb ^ (nb >> 19))
end
"""


def declaration(i, edit, mask=0):
    k = i * 17 + 3 + (edit == "leaf")
    arg = f"Rec_{i - 1}" if i else "UInt64"
    base = "prev.inner" if i else "NodeBase.new(prev, prev ^ 0x5555555555555555_u64)"
    value = "prev" if edit == "bad" else f"Rec_{i}.new(combine({base}, {u64_lit(k, mask)}))"
    return f"""record Rec_{i}, inner : NodeBase

def lift_{i}(prev : {arg}) : Rec_{i}
  {value}
end
"""


def call(i):
    arg = f"r_{i - 1}" if i else "seed"
    return f"""r_{i} = lift_{i}({arg})
term = r_{i}.inner.a ^ ((r_{i}.inner.b << 1) &+ {i}_u64)
acc = ((acc << 3) | (acc >> 61)) ^ term"""


if __name__ == "__main__":
    emit(shared, declaration, call, types=True)
