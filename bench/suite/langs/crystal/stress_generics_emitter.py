#!/usr/bin/env python
"""Emit Crystal scale_generics sources (supports --seed / DISP_STRESS_SEED)."""

from stress_emitter import emit, u64_lit


def shared(changed):
    c = 0x2545F4914F6CDD1D if changed else 0x94D049BB133111EB
    return f"""def step(acc : UInt64, tag : T.class) forall T
  s = T.salt
  a = (acc ^ (acc >> 13)) &+ s &+ 0x{c:x}_u64
  b = (a ^ (a << 7)) &* (s | 1_u64)
  b ^ (b >> 17)
end
"""


def declaration(i, edit, mask=0):
    salt = (i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + (edit == "leaf")) % (1 << 64)
    value = '"bad"' if edit == "bad" else u64_lit(salt, mask, hex_format=True)
    return f"""struct Tag_{i}
  def self.salt : UInt64
    {value}
  end
end
"""


def call(i):
    return f"acc = step(acc, Tag_{i}) ^ ((acc << 1) &+ {i}_u64)"


if __name__ == "__main__":
    emit(shared, declaration, call)
