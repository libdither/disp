#!/usr/bin/env python
"""Emit Nim scale_generics sources."""

from stress_emitter import emit


def shared(changed):
    c = 0x2545F4914F6CDD1D if changed else 0x94D049BB133111EB
    return f"""proc step*[T](acc: uint64): uint64 =
  mixin salt
  let s = salt(T)
  let a = (acc xor (acc shr 13)) + s + 0x{c:x}'u64
  let b = (a xor (a shl 7)) * (s or 1)
  b xor (b shr 17)
"""


def declaration(i, edit):
    salt = (i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + (edit == "leaf")) % (1 << 64)
    value = '"bad"' if edit == "bad" else f"0x{salt:x}'u64"
    return f"""type Tag_{i}* = object
proc salt*(t: typedesc[Tag_{i}]): uint64 = {value}
"""


def call(i):
    return f"acc = step[Tag_{i}](acc) xor ((acc shl 1) + {i}'u64)"


if __name__ == "__main__":
    emit(shared, declaration, call)
