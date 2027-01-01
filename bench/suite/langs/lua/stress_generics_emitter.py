#!/usr/bin/env python
"""Parametric compile-stress emitter for Lua / LuaJIT (`scale_generics`)."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

U64_MASK = (1 << 64) - 1


def seed_mask(seed: int, idx: int) -> int:
    if not seed:
        return 0
    x = ((seed * 0x9E3779B97F4A7C15) ^ ((idx + 1) * 0x517CC1B727220A95)) & U64_MASK
    return ((x ^ (x >> 29)) & 0x3FFFFFFF) or 1


def num_lit(val: int, mask: int) -> str:
    if not mask:
        return str(val)
    return f"({val + mask} - {mask})"


def write_if_changed(path: Path, content: str) -> None:
    if path.exists():
        try:
            if path.read_text(encoding="utf-8") == content:
                return
        except OSError:
            pass
    path.write_text(content, encoding="utf-8")


def partition_funcs(num_funcs: int, num_modules: int) -> list[list[int]]:
    buckets: list[list[int]] = [[] for _ in range(num_modules)]
    if num_funcs <= 0:
        return buckets
    for i in range(num_funcs):
        if num_funcs >= num_modules:
            m = (i * num_modules) // num_funcs
        elif i == num_funcs - 1:
            m = num_modules - 1
        else:
            m = i
        buckets[m].append(i)
    return buckets


def split_u64(v: int) -> tuple[int, int]:
    v &= U64_MASK
    return (v >> 32) & 0xFFFFFFFF, v & 0xFFFFFFFF


LUA_U64_HELPERS = """local floor = math.floor
local U32 = 4294967296

local XOR4 = {
  0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,
  1,0,3,2,5,4,7,6,9,8,11,10,13,12,15,14,
  2,3,0,1,6,7,4,5,10,11,8,9,14,15,12,13,
  3,2,1,0,7,6,5,4,11,10,9,8,15,14,13,12,
  4,5,6,7,0,1,2,3,12,13,14,15,8,9,10,11,
  5,4,7,6,1,0,3,2,13,12,15,14,9,8,11,10,
  6,7,4,5,2,3,0,1,14,15,12,13,10,11,8,9,
  7,6,5,4,3,2,1,0,15,14,13,12,11,10,9,8,
  8,9,10,11,12,13,14,15,0,1,2,3,4,5,6,7,
  9,8,11,10,13,12,15,14,1,0,3,2,5,4,7,6,
  10,11,8,9,14,15,12,13,2,3,0,1,6,7,4,5,
  11,10,9,8,15,14,13,12,3,2,1,0,7,6,5,4,
  12,13,14,15,8,9,10,11,4,5,6,7,0,1,2,3,
  13,12,15,14,9,8,11,10,5,4,7,6,1,0,3,2,
  14,15,12,13,10,11,8,9,6,7,4,5,2,3,0,1,
  15,14,13,12,11,10,9,8,7,6,5,4,3,2,1,0,
}

local function bxor32(a, b)
  local r = 0
  local p = 1
  for _ = 1, 8 do
    local na = a % 16
    local nb = b % 16
    r = r + XOR4[na * 16 + nb + 1] * p
    a = floor(a / 16)
    b = floor(b / 16)
    p = p * 16
  end
  return r
end

local function add64(aHi, aLo, bHi, bLo)
  local lo = aLo + bLo
  local c = 0
  if lo >= U32 then
    lo = lo - U32
    c = 1
  end
  local hi = (aHi + bHi + c) % U32
  return hi, lo
end

local function mul64(aHi, aLo, bHi, bLo)
  local a0 = aLo % 65536
  local a1 = floor(aLo / 65536)
  local b0 = bLo % 65536
  local b1 = floor(bLo / 65536)
  local p00 = a0 * b0
  local p01 = a0 * b1
  local p10 = a1 * b0
  local p11 = a1 * b1
  local mid = floor(p00 / 65536) + (p01 % 65536) + (p10 % 65536)
  local lo = (p00 % 65536) + (mid % 65536) * 65536
  local ah0 = aHi % 65536
  local ah1 = floor(aHi / 65536)
  local bh0 = bHi % 65536
  local bh1 = floor(bHi / 65536)
  local c1 = ah0 * b0 + ((ah0 * b1 + ah1 * b0) % 65536) * 65536
  local c2 = a0 * bh0 + ((a0 * bh1 + a1 * bh0) % 65536) * 65536
  local hi = (p11 + floor(p01 / 65536) + floor(p10 / 65536) + floor(mid / 65536) + c1 + c2) % U32
  return hi, lo
end

local function xor64(aHi, aLo, bHi, bLo)
  return bxor32(aHi, bHi), bxor32(aLo, bLo)
end

local function shl64(hi, lo, p, q)
  return (hi % q) * p + floor(lo / q), (lo % q) * p
end

local function shr64(hi, lo, p, q)
  return floor(hi / p), floor(lo / p) + (hi % p) * q
end
"""


def emit_tag(i: int, edit: str, num_funcs: int, seed: int = 0) -> list[str]:
    extra = 1 if (edit == "leaf" and i == num_funcs - 1) else 0
    mask = seed_mask(seed, i)
    s_hi, s_lo = split_u64(i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + extra)
    return [
        f"M.Tag_{i} = {{ salt = function() return {s_hi}, {num_lit(s_lo, mask)} end }}",
    ]


def emit_mod0(func_ids: list[int], num_funcs: int, num_modules: int, edit: str, seed: int = 0) -> str:
    c_hi, c_lo = split_u64(0x2545F4914F6CDD1D if edit == "shared" else 0x94D049BB133111EB)
    lines = [
        "local M = {}",
        LUA_U64_HELPERS,
        f"local STEP_C_HI = {c_hi}",
        f"local STEP_C_LO = {c_lo}",
        "",
        "function M.step(tag, accHi, accLo)",
        "  local sHi, sLo = tag.salt()",
        "  local r13Hi, r13Lo = shr64(accHi, accLo, 8192, 524288)",
        "  local tHi, tLo = xor64(accHi, accLo, r13Hi, r13Lo)",
        "  local aHi, aLo = add64(tHi, tLo, sHi, sLo)",
        "  aHi, aLo = add64(aHi, aLo, STEP_C_HI, STEP_C_LO)",
        "  local l7Hi, l7Lo = shl64(aHi, aLo, 128, 33554432)",
        "  local axHi, axLo = xor64(aHi, aLo, l7Hi, l7Lo)",
        "  local sOddLo = (sLo % 2 == 0) and (sLo + 1) or sLo",
        "  local bHi, bLo = mul64(axHi, axLo, sHi, sOddLo)",
        "  local r17Hi, r17Lo = shr64(bHi, bLo, 131072, 32768)",
        "  return xor64(bHi, bLo, r17Hi, r17Lo)",
        "end",
        "",
        "M.add64 = add64",
        "M.xor64 = xor64",
        "M.shl64 = shl64",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_tag(i, edit, num_funcs, seed))
    if func_ids:
        lines.append("")
    if edit == "bad" and num_modules == 1:
        lines.append("local __bad_edit_syntax_error = (1 +")
        lines.append("")
    lines.append("return M")
    lines.append("")
    return "\n".join(lines)


def emit_mod_k(mod_idx: int, num_modules: int, func_ids: list[int], num_funcs: int, edit: str, seed: int = 0) -> str:
    lines = ["local M = {}", ""]
    for i in func_ids:
        lines.extend(emit_tag(i, edit, num_funcs, seed))
    if not func_ids:
        lines.append(f"M.mod_{mod_idx}_marker = 1")
    lines.append("")
    if edit == "bad" and mod_idx == num_modules - 1:
        lines.append("local __bad_edit_syntax_error = (1 +")
        lines.append("")
    lines.append("return M")
    lines.append("")
    return "\n".join(lines)


def emit_main(buckets: list[list[int]], num_funcs: int) -> str:
    owner: dict[int, int] = {}
    lines = [
        'local dir = (arg and arg[0] or ""):match("^(.*[/\\\\])") or "./"',
        'package.path = dir .. "?.lua;" .. package.path',
        "local mods = {}",
    ]
    for m_idx, fids in enumerate(buckets):
        lines.append(f'mods[{m_idx}] = require("mod_{m_idx}")')
        for i in fids:
            owner[i] = m_idx
    lines.extend([
        "local step = mods[0].step",
        "local add64 = mods[0].add64",
        "local xor64 = mods[0].xor64",
        "local shl64 = mods[0].shl64",
        "",
        "local function parse_u64(s)",
        "  local hi, lo = 0, 0",
        "  local U32 = 4294967296",
        "  local floor = math.floor",
        "  for idx = 1, #s do",
        "    local d = s:byte(idx) - 48",
        "    if d >= 0 and d <= 9 then",
        "      local nlo = lo * 10 + d",
        "      local carry = floor(nlo / U32)",
        "      lo = nlo - carry * U32",
        "      hi = (hi * 10 + carry) % U32",
        "    end",
        "  end",
        "  return hi, lo",
        "end",
        "",
        "local function solve(seedHi, seedLo)",
        "  local accHi, accLo = seedHi, seedLo",
        "  local fHi, fLo, l1Hi, l1Lo, tHi, tLo",
    ])
    for i in range(num_funcs):
        m_idx = owner[i]
        i_hi, i_lo = split_u64(i)
        lines.append(f"  fHi, fLo = step(mods[{m_idx}].Tag_{i}, accHi, accLo)")
        lines.append("  l1Hi, l1Lo = shl64(accHi, accLo, 2, 2147483648)")
        lines.append(f"  tHi, tLo = add64(l1Hi, l1Lo, {i_hi}, {i_lo})")
        lines.append("  accHi, accLo = xor64(fHi, fLo, tHi, tLo)")
    lines.extend([
        '  return string.format("%08x%08x\\n", accHi, accLo)',
        "end",
        "",
        "local raw = arg and arg[1]",
        "local sHi, sLo = 0, 1",
        'if raw and raw ~= "" then',
        "  sHi, sLo = parse_u64(raw)",
        "end",
        "io.write(solve(sHi, sLo))",
        "",
    ])
    return "\n".join(lines)


def main() -> None:
    parser = argparse.ArgumentParser(description="Emit Lua scale_generics compile-stress benchmark")
    parser.add_argument("--funcs", type=int, required=True, help="Number of generated tag types N")
    parser.add_argument("--modules", type=int, required=True, help="Number of modules M")
    parser.add_argument("--out-dir", type=Path, required=True, help="Output directory")
    parser.add_argument("--edit", choices=("none", "leaf", "shared", "bad"), default="none")
    parser.add_argument("--seed", type=int, default=None)
    args = parser.parse_args()

    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    num_funcs = max(1, args.funcs)
    num_modules = max(1, args.modules)
    out_dir = args.out_dir.resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    buckets = partition_funcs(num_funcs, num_modules)
    sources: list[Path] = []
    total_loc = 0

    for m_idx in range(num_modules):
        path = out_dir / f"mod_{m_idx}.lua"
        if m_idx == 0:
            content = emit_mod0(buckets[0], num_funcs, num_modules, args.edit, seed)
        else:
            content = emit_mod_k(m_idx, num_modules, buckets[m_idx], num_funcs, args.edit, seed)
        write_if_changed(path, content)
        sources.append(path)
        total_loc += sum(1 for ln in content.splitlines() if ln.strip())

    entry = out_dir / "main.lua"
    main_content = emit_main(buckets, num_funcs)
    write_if_changed(entry, main_content)
    sources.append(entry)
    total_loc += sum(1 for ln in main_content.splitlines() if ln.strip())

    manifest = {
        "entry": str(entry),
        "sources": [str(p) for p in sources],
        "funcs": num_funcs,
        "modules": num_modules,
        "loc": total_loc,
    }
    print(json.dumps(manifest))


if __name__ == "__main__":
    main()
