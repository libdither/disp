#!/usr/bin/env python
"""Parametric compile-stress emitter for Lua / LuaJIT (`scale_types`)."""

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

local function xor64(aHi, aLo, bHi, bLo)
  return bxor32(aHi, bHi), bxor32(aLo, bLo)
end

local function shl64(hi, lo, p, q)
  return (hi % q) * p + floor(lo / q), (lo % q) * p
end

local function shr64(hi, lo, p, q)
  return floor(hi / p), floor(lo / p) + (hi % p) * q
end

local function rotl3(hi, lo)
  local rLo = (lo % 536870912) * 8 + floor(hi / 536870912)
  local rHi = (hi % 536870912) * 8 + floor(lo / 536870912)
  return rHi, rLo
end

local function mul3p1(kHi, kLo)
  local hi2, lo2 = add64(kHi, kLo, kHi, kLo)
  local hi3, lo3 = add64(hi2, lo2, kHi, kLo)
  return add64(hi3, lo3, 0, 1)
end
"""


def emit_rec_and_lift(i: int, edit: str, num_funcs: int, seed: int = 0) -> list[str]:
    extra = 1 if (edit == "leaf" and i == num_funcs - 1) else 0
    mask = seed_mask(seed, i)
    k_hi, k_lo = split_u64(i * 17 + 3 + extra)
    k_lo_expr = num_lit(k_lo, mask)
    lines = [
        f"M.Rec_{i}_mt = {{ __name = 'Rec_{i}' }}",
    ]
    if i == 0:
        lines.extend([
            "function M.lift_0(sHi, sLo)",
            "  local bHi, bLo = xor64(sHi, sLo, 1431655765, 1431655765)",
            "  local base0 = { aHi = sHi, aLo = sLo, bHi = bHi, bLo = bLo }",
            f"  return setmetatable({{ inner = combine(base0, {k_hi}, {k_lo_expr}) }}, M.Rec_0_mt)",
            "end",
        ])
    else:
        lines.extend([
            f"function M.lift_{i}(prev)",
            f"  return setmetatable({{ inner = combine(prev.inner, {k_hi}, {k_lo_expr}) }}, M.Rec_{i}_mt)",
            "end",
        ])
    return lines


def emit_mod0(func_ids: list[int], num_funcs: int, num_modules: int, edit: str, seed: int = 0) -> str:
    c_hi, c_lo = split_u64(0xBF58476D1CE4E5B9 if edit == "shared" else 0x9E3779B97F4A7C15)
    lines = [
        "local M = {}",
        LUA_U64_HELPERS,
        f"local COMBINE_C_HI = {c_hi}",
        f"local COMBINE_C_LO = {c_lo}",
        "",
        "local function combine(x, kHi, kLo)",
        "  local r11Hi, r11Lo = shr64(x.bHi, x.bLo, 2048, 2097152)",
        "  local t1Hi, t1Lo = xor64(x.aHi, x.aLo, r11Hi, r11Lo)",
        "  local naHi, naLo = add64(t1Hi, t1Lo, kHi, kLo)",
        "  naHi, naLo = add64(naHi, naLo, COMBINE_C_HI, COMBINE_C_LO)",
        "  local l5Hi, l5Lo = shl64(naHi, naLo, 32, 134217728)",
        "  local t2Hi, t2Lo = xor64(x.bHi, x.bLo, l5Hi, l5Lo)",
        "  local k3Hi, k3Lo = mul3p1(kHi, kLo)",
        "  local nbHi, nbLo = add64(t2Hi, t2Lo, k3Hi, k3Lo)",
        "  local r17Hi, r17Lo = shr64(naHi, naLo, 131072, 32768)",
        "  local r19Hi, r19Lo = shr64(nbHi, nbLo, 524288, 8192)",
        "  local faHi, faLo = xor64(naHi, naLo, r17Hi, r17Lo)",
        "  local fbHi, fbLo = xor64(nbHi, nbLo, r19Hi, r19Lo)",
        "  return { aHi = faHi, aLo = faLo, bHi = fbHi, bLo = fbLo }",
        "end",
        "",
        "M.combine = combine",
        "M.add64 = add64",
        "M.xor64 = xor64",
        "M.shl64 = shl64",
        "M.rotl3 = rotl3",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_rec_and_lift(i, edit, num_funcs, seed))
        lines.append("")
    if edit == "bad" and num_modules == 1:
        lines.append("local __bad_edit_syntax_error = (1 +")
        lines.append("")
    lines.append("return M")
    lines.append("")
    return "\n".join(lines)


def emit_mod_k(mod_idx: int, num_modules: int, func_ids: list[int], num_funcs: int, edit: str, seed: int = 0) -> str:
    lines = [
        'local mod_0 = require("mod_0")',
        "local combine = mod_0.combine",
        "local xor64 = mod_0.xor64",
        "local M = {}",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_rec_and_lift(i, edit, num_funcs, seed))
        lines.append("")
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
        "local add64 = mods[0].add64",
        "local xor64 = mods[0].xor64",
        "local shl64 = mods[0].shl64",
        "local rotl3 = mods[0].rotl3",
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
        "local function mix_node(accHi, accLo, inner, idxHi, idxLo)",
        "  local b1Hi, b1Lo = shl64(inner.bHi, inner.bLo, 2, 2147483648)",
        "  local sHi, sLo = add64(b1Hi, b1Lo, idxHi, idxLo)",
        "  local tHi, tLo = xor64(inner.aHi, inner.aLo, sHi, sLo)",
        "  local rHi, rLo = rotl3(accHi, accLo)",
        "  return xor64(rHi, rLo, tHi, tLo)",
        "end",
        "",
        "local function solve(sHi, sLo)",
        "  local accHi, accLo = 0, 0",
        f"  local r = mods[{owner[0]}].lift_0(sHi, sLo)",
        "  accHi, accLo = mix_node(accHi, accLo, r.inner, 0, 0)",
    ])
    for i in range(1, num_funcs):
        m_idx = owner[i]
        i_hi, i_lo = split_u64(i)
        lines.append(f"  r = mods[{m_idx}].lift_{i}(r)")
        lines.append(f"  accHi, accLo = mix_node(accHi, accLo, r.inner, {i_hi}, {i_lo})")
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
    parser = argparse.ArgumentParser(description="Emit Lua scale_types compile-stress benchmark")
    parser.add_argument("--funcs", type=int, required=True, help="Number of generated wrapper types N")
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
