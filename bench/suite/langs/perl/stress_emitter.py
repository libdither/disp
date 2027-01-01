#!/usr/bin/env python
"""Parametric compile-stress emitter for Perl (`scale_funcs`)."""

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


def hex_lit(val: int, mask: int) -> str:
    if not mask:
        return f"0x{val:x}"
    return f"(0x{val ^ mask:x} ^ 0x{mask:x})"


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


def emit_fn(i: int, edit: str, num_funcs: int, seed: int = 0) -> list[str]:
    extra = 1 if (edit == "leaf" and i == num_funcs - 1) else 0
    mask = seed_mask(seed, i)
    k0 = (i * 17 + 3 + extra) & U64_MASK
    k1 = (i * 31 + 7) & U64_MASK
    k2 = (i * 13 + 5) & U64_MASK
    k3 = (i * 29 + 11) & U64_MASK
    return [
        f"sub fn_{i} {{",
        "    use integer;",
        "    my ($x) = @_;",
        f"    my $v0 = Mod_0::shared_mix($x, {hex_lit(k0, mask)});",
        f"    my $v1 = ($v0 ^ (($v0 >> 11) & 0x001fffffffffffff)) + 0x{k1:x};",
        "    my $v2;",
        "    if (($v1 & 1) == 0) {",
        f"        $v2 = ($v1 + 0x{k2:x}) ^ ($v1 << 5);",
        "    } else {",
        f"        $v2 = ($v1 ^ 0x{k3:x}) + (($v1 >> 3) & 0x1fffffffffffffff);",
        "    }",
        "    return $v2 ^ (($v2 >> 19) & 0x00001fffffffffff);",
        "}",
    ]


def emit_mod0(func_ids: list[int], num_funcs: int, num_modules: int, edit: str, seed: int = 0) -> str:
    mix_c = "0xbf58476d1ce4e5b9" if edit == "shared" else "0x9e3779b97f4a7c15"
    lines = [
        "package Mod_0;",
        "use strict;",
        "use warnings;",
        "no warnings 'portable';",
        "",
        f"my $MIX_C = {mix_c};",
        "",
        "sub shared_mix {",
        "    use integer;",
        "    my ($x, $k) = @_;",
        "    my $a = ($x ^ (($x >> 13) & 0x0007ffffffffffff)) + $k + $MIX_C;",
        "    my $b = ($a ^ ($a << 7)) + ($k * 3 + 1);",
        "    return $b ^ (($b >> 17) & 0x00007fffffffffff);",
        "}",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_fn(i, edit, num_funcs, seed))
        lines.append("")
    if edit == "bad" and num_modules == 1:
        lines.append("my $__bad_edit_syntax_error = (1 + ;")
        lines.append("")
    lines.append("1;")
    lines.append("")
    return "\n".join(lines)


def emit_mod_k(mod_idx: int, num_modules: int, func_ids: list[int], num_funcs: int, edit: str, seed: int = 0) -> str:
    lines = [
        f"package Mod_{mod_idx};",
        "use strict;",
        "use warnings;",
        "no warnings 'portable';",
        "use Mod_0;",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_fn(i, edit, num_funcs, seed))
        lines.append("")
    if not func_ids:
        lines.append(f"our $MOD_{mod_idx}_MARKER = 1;")
        lines.append("")
    if edit == "bad" and mod_idx == num_modules - 1:
        lines.append("my $__bad_edit_syntax_error = (1 + ;")
        lines.append("")
    lines.append("1;")
    lines.append("")
    return "\n".join(lines)


def emit_main(buckets: list[list[int]], num_funcs: int) -> str:
    func_mod: dict[int, int] = {}
    lines = [
        "use strict;",
        "use warnings;",
        "no warnings 'portable';",
    ]
    for m_idx, fids in enumerate(buckets):
        lines.append(f"use Mod_{m_idx};")
        for i in fids:
            func_mod[i] = m_idx
    lines.extend([
        "",
        "sub parse_u64 {",
        "    use integer;",
        "    my ($s) = @_;",
        "    my $v = 0;",
        "    for my $ch (split //, $s) {",
        "        my $d = ord($ch) - 48;",
        "        if ($d >= 0 && $d <= 9) {",
        "            $v = $v * 10 + $d;",
        "        }",
        "    }",
        "    return $v;",
        "}",
        "",
        "sub solve {",
        "    my ($seed) = @_;",
        "    my $acc = $seed;",
        "    {",
        "        use integer;",
    ])
    for i in range(num_funcs):
        m = func_mod[i]
        lines.append(f"        $acc = Mod_{m}::fn_{i}($acc) ^ (($acc << 1) + {i});")
    lines.extend([
        "    }",
        '    return sprintf("%016x\\n", $acc);',
        "}",
        "",
        "my $raw = (@ARGV && defined($ARGV[0]) && $ARGV[0] ne '') ? $ARGV[0] : '1';",
        "print solve(parse_u64($raw));",
        "",
    ])
    return "\n".join(lines)


def main() -> None:
    parser = argparse.ArgumentParser(description="Emit Perl scale_funcs compile-stress benchmark")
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
        path = out_dir / f"Mod_{m_idx}.pm"
        if m_idx == 0:
            content = emit_mod0(buckets[0], num_funcs, num_modules, args.edit, seed)
        else:
            content = emit_mod_k(m_idx, num_modules, buckets[m_idx], num_funcs, args.edit, seed)
        write_if_changed(path, content)
        sources.append(path)
        total_loc += sum(1 for ln in content.splitlines() if ln.strip())

    entry = out_dir / "main.pl"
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
