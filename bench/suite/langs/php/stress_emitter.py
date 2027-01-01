#!/usr/bin/env python
"""Parametric compile-stress emitter for PHP (`scale_funcs`)."""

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
    return ((x ^ (x >> 29)) & 0x7FFFFFFF) or 1


def int_lit(val: int, mask: int) -> str:
    if not mask:
        return str(val)
    return f"({val ^ mask} ^ {mask})"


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


def emit_fn(i: int, edit: str, num_funcs: int, seed: int = 0) -> list[str]:
    extra = 1 if (edit == "leaf" and i == num_funcs - 1) else 0
    mask = seed_mask(seed, i)
    k0_h, k0_l = split_u64(i * 17 + 3 + extra)
    k1_h, k1_l = split_u64(i * 31 + 7)
    k2_h, k2_l = split_u64(i * 13 + 5)
    k3_h, k3_l = split_u64(i * 29 + 11)
    return [
        f"function fn_{i}(int $xh, int $xl): array {{",
        f"    [$v0h, $v0l] = shared_mix($xh, $xl, {k0_h}, {int_lit(k0_l, mask)});",
        "    $s11h = $v0h >> 11;",
        "    $s11l = (($v0l >> 11) | ($v0h << 21)) & 0xFFFFFFFF;",
        f"    $lo = ($v0l ^ $s11l) + {k1_l};",
        f"    $v1h = (($v0h ^ $s11h) + {k1_h} + ($lo >> 32)) & 0xFFFFFFFF;",
        "    $v1l = $lo & 0xFFFFFFFF;",
        "    if (($v1l & 1) === 0) {",
        f"        $lo2 = $v1l + {k2_l};",
        f"        $ah = ($v1h + {k2_h} + ($lo2 >> 32)) & 0xFFFFFFFF;",
        "        $al = $lo2 & 0xFFFFFFFF;",
        "        $sh5h = (($v1h << 5) | ($v1l >> 27)) & 0xFFFFFFFF;",
        "        $sh5l = ($v1l << 5) & 0xFFFFFFFF;",
        "        $v2h = $ah ^ $sh5h;",
        "        $v2l = $al ^ $sh5l;",
        "    } else {",
        f"        $xh2 = $v1h ^ {k3_h};",
        f"        $xl2 = $v1l ^ {k3_l};",
        "        $s3h = $v1h >> 3;",
        "        $s3l = (($v1l >> 3) | ($v1h << 29)) & 0xFFFFFFFF;",
        "        $lo2 = $xl2 + $s3l;",
        "        $v2h = ($xh2 + $s3h + ($lo2 >> 32)) & 0xFFFFFFFF;",
        "        $v2l = $lo2 & 0xFFFFFFFF;",
        "    }",
        "    $s19h = $v2h >> 19;",
        "    $s19l = (($v2l >> 19) | ($v2h << 13)) & 0xFFFFFFFF;",
        "    return [$v2h ^ $s19h, $v2l ^ $s19l];",
        "}",
    ]


def emit_mod0(func_ids: list[int], num_funcs: int, num_modules: int, edit: str, seed: int = 0) -> str:
    mc_h, mc_l = split_u64(0xBF58476D1CE4E5B9 if edit == "shared" else 0x9E3779B97F4A7C15)
    lines = [
        "<?php",
        f"const MIX_CH = {mc_h};",
        f"const MIX_CL = {mc_l};",
        "",
        "function shared_mix(int $xh, int $xl, int $kh, int $kl): array {",
        "    $s13h = $xh >> 13;",
        "    $s13l = (($xl >> 13) | ($xh << 19)) & 0xFFFFFFFF;",
        "    $alo = ($xl ^ $s13l) + $kl + MIX_CL;",
        "    $ah = (($xh ^ $s13h) + $kh + MIX_CH + ($alo >> 32)) & 0xFFFFFFFF;",
        "    $al = $alo & 0xFFFFFFFF;",
        "    $sh7h = (($ah << 7) | ($al >> 25)) & 0xFFFFFFFF;",
        "    $sh7l = ($al << 7) & 0xFFFFFFFF;",
        "    $k3lo = $kl * 3 + 1;",
        "    $k3h = ($kh * 3 + ($k3lo >> 32)) & 0xFFFFFFFF;",
        "    $k3l = $k3lo & 0xFFFFFFFF;",
        "    $blo = ($al ^ $sh7l) + $k3l;",
        "    $bh = (($ah ^ $sh7h) + $k3h + ($blo >> 32)) & 0xFFFFFFFF;",
        "    $bl = $blo & 0xFFFFFFFF;",
        "    $s17h = $bh >> 17;",
        "    $s17l = (($bl >> 17) | ($bh << 15)) & 0xFFFFFFFF;",
        "    return [$bh ^ $s17h, $bl ^ $s17l];",
        "}",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_fn(i, edit, num_funcs, seed))
        lines.append("")
    if edit == "bad" and num_modules == 1:
        lines.append("$__bad_edit_syntax_error = (1 + ;")
        lines.append("")
    return "\n".join(lines)


def emit_mod_k(mod_idx: int, num_modules: int, func_ids: list[int], num_funcs: int, edit: str, seed: int = 0) -> str:
    lines = [
        "<?php",
        "require_once __DIR__ . '/mod_0.php';",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_fn(i, edit, num_funcs, seed))
        lines.append("")
    if not func_ids:
        lines.append(f"const MOD_{mod_idx}_MARKER = 1;")
        lines.append("")
    if edit == "bad" and mod_idx == num_modules - 1:
        lines.append("$__bad_edit_syntax_error = (1 + ;")
        lines.append("")
    return "\n".join(lines)


def emit_main(buckets: list[list[int]], num_funcs: int) -> str:
    lines = ["<?php"]
    for m_idx in range(len(buckets)):
        lines.append(f"require_once __DIR__ . '/mod_{m_idx}.php';")
    lines.extend([
        "",
        "function parse_u64(string $s): array {",
        "    $h = 0;",
        "    $l = 0;",
        "    $len = strlen($s);",
        "    for ($idx = 0; $idx < $len; $idx++) {",
        "        $d = ord($s[$idx]) - 48;",
        "        if ($d >= 0 && $d <= 9) {",
        "            $nl = $l * 10 + $d;",
        "            $c = $nl >> 32;",
        "            $l = $nl & 0xFFFFFFFF;",
        "            $h = ($h * 10 + $c) & 0xFFFFFFFF;",
        "        }",
        "    }",
        "    return [$h, $l];",
        "}",
        "",
        "function solve(int $sh, int $sl): string {",
        "    $ah = $sh;",
        "    $al = $sl;",
    ])
    for i in range(num_funcs):
        ih, il = split_u64(i)
        lines.append(f"    [$fh, $fl] = fn_{i}($ah, $al);")
        lines.append("    $sh1h = (($ah << 1) | ($al >> 31)) & 0xFFFFFFFF;")
        lines.append("    $sh1l = ($al << 1) & 0xFFFFFFFF;")
        lines.append(f"    $tlo = $sh1l + {il};")
        lines.append(f"    $th = ($sh1h + {ih} + ($tlo >> 32)) & 0xFFFFFFFF;")
        lines.append("    $tl = $tlo & 0xFFFFFFFF;")
        lines.append("    $ah = $fh ^ $th;")
        lines.append("    $al = $fl ^ $tl;")
    lines.extend([
        "    return sprintf(\"%08x%08x\\n\", $ah, $al);",
        "}",
        "",
        "$raw = ($argc > 1 && $argv[1] !== '') ? $argv[1] : '1';",
        "[$sh, $sl] = parse_u64($raw);",
        "echo solve($sh, $sl);",
        "",
    ])
    return "\n".join(lines)


def main() -> None:
    parser = argparse.ArgumentParser(description="Emit PHP scale_funcs compile-stress benchmark")
    parser.add_argument("--funcs", type=int, required=True, help="Number of generated functions N")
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
        path = out_dir / f"mod_{m_idx}.php"
        if m_idx == 0:
            content = emit_mod0(buckets[0], num_funcs, num_modules, args.edit, seed)
        else:
            content = emit_mod_k(m_idx, num_modules, buckets[m_idx], num_funcs, args.edit, seed)
        write_if_changed(path, content)
        sources.append(path)
        total_loc += sum(1 for ln in content.splitlines() if ln.strip())

    entry = out_dir / "main.php"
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
