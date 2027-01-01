#!/usr/bin/env python
"""Emit TypeScript scale_types sources (supports --seed / DISP_STRESS_SEED)."""

from stress_emitter import bigint_lit, emit


def shared(changed):
    c = 0xBF58476D1CE4E5B9 if changed else 0x9E3779B97F4A7C15
    return f"""export interface NodeBase {{ a: bigint; b: bigint }}
export function combine(x: NodeBase, k: bigint): NodeBase {{
  const a = BigInt.asUintN(64, (x.a ^ (x.b >> 11n)) + k + 0x{c:x}n);
  const b = BigInt.asUintN(64, (x.b ^ (a << 5n)) + k * 3n + 1n);
  return {{ a: a ^ (a >> 17n), b: b ^ (b >> 19n) }};
}}"""


def declaration(i, edit, prefix, mask=0):
    k = i * 17 + 3 + (edit == "leaf")
    arg = f"Rec_{i - 1}" if i else "bigint"
    base = "prev.inner" if i else "{ a: prev, b: prev ^ 0x5555555555555555n }"
    value = base if edit == "bad" else f"new Rec_{i}({prefix}combine({base}, {bigint_lit(k, mask)}))"
    return f"""export class Rec_{i} {{
  declare private brand: void;
  readonly inner: {prefix}NodeBase;
  constructor(inner: {prefix}NodeBase) {{ this.inner = inner; }}
}}
export function lift_{i}(prev: {arg}): Rec_{i} {{ return {value}; }}"""


def call(i, m):
    arg = f"r_{i - 1}" if i else "seed"
    return f"""const r_{i} = m{m}.lift_{i}({arg});
const term_{i} = r_{i}.inner.a ^ BigInt.asUintN(64, (r_{i}.inner.b << 1n) + {i}n);
acc = BigInt.asUintN(64, (acc << 3n) | (acc >> 61n)) ^ term_{i};"""


if __name__ == "__main__":
    emit(shared, declaration, call, types=True)
