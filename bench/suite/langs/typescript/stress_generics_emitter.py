#!/usr/bin/env python
"""Emit TypeScript scale_generics sources (supports --seed / DISP_STRESS_SEED)."""

from stress_emitter import bigint_lit, emit


def shared(changed):
    c = 0x2545F4914F6CDD1D if changed else 0x94D049BB133111EB
    return f"""export interface Salt {{ salt(): bigint }}
export function step<T extends Salt>(acc: bigint, tag: T): bigint {{
  const s = tag.salt();
  const a = BigInt.asUintN(64, (acc ^ (acc >> 13n)) + s + 0x{c:x}n);
  const b = BigInt.asUintN(64, (a ^ (a << 7n)) * (s | 1n));
  return b ^ (b >> 17n);
}}"""


def declaration(i, edit, prefix, mask=0):
    salt = (i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + (edit == "leaf")) % (1 << 64)
    value = '"bad"' if edit == "bad" else bigint_lit(salt, mask, hex_format=True)
    return f"""export class Tag_{i} implements {prefix}Salt {{
  declare private brand: void;
  salt() {{ return {value}; }}
}}"""


def call(i, m):
    return f"acc = m0.step<m{m}.Tag_{i}>(acc, new m{m}.Tag_{i}()) ^ BigInt.asUintN(64, (acc << 1n) + {i}n);"


if __name__ == "__main__":
    emit(shared, declaration, call)
