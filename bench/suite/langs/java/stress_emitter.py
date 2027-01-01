#!/usr/bin/env python
"""Parametric Java compile-stress emitter for scale_funcs."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

M64 = 0xFFFFFFFFFFFFFFFF


def seed_mask(seed: int, idx: int) -> int:
    if not seed:
        return 0
    x = ((seed * 0x9E3779B97F4A7C15) ^ ((idx + 1) * 0x517CC1B727220A95)) & M64
    return ((x ^ (x >> 29)) & 0x7FFFFFFF) or 1


def i64_lit(val: int, mask: int) -> str:
    v = val & M64
    if not mask:
        return f"{v}L"
    return f"(0x{v ^ mask:016x}L ^ 0x{mask:016x}L)"


def write_if_changed(path: Path, content: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    if path.exists():
        try:
            if path.read_text(encoding="utf-8") == content:
                return
        except OSError:
            pass
    path.write_text(content, encoding="utf-8")


def partition(n: int, m: int) -> list[range]:
    base, rem = divmod(n, m)
    ranges: list[range] = []
    start = 0
    for k in range(m):
        sz = base + (1 if k < rem else 0)
        ranges.append(range(start, start + sz))
        start += sz
    return ranges


def emit_module(m_idx: int, mod_count: int, fn_range: range, n: int, edit: str, seed: int = 0) -> str:
    lines: list[str] = [f"public final class Mod{m_idx} {{", ""]

    if m_idx == 0:
        c_hex = "0xbf58476d1ce4e5b9L" if edit == "shared" else "0x9e3779b97f4a7c15L"
        lines.extend(
            [
                "    public static long sharedMix(long x, long k) {",
                f"        long c = {c_hex};",
                "        long a = (x ^ (x >>> 13)) + k + c;",
                "        long b = (a ^ (a << 7)) + (k * 3L + 1L);",
                "        return b ^ (b >>> 17);",
                "    }",
                "",
            ]
        )

    mix_call = "sharedMix" if m_idx == 0 else "Mod0.sharedMix"
    for i in fn_range:
        extra = 1 if (edit == "leaf" and i == n - 1) else 0
        mask = seed_mask(seed, i)
        k0 = i * 17 + 3 + extra
        k1 = i * 31 + 7
        k2 = i * 13 + 5
        k3 = i * 29 + 11
        lines.extend(
            [
                f"    public static long fn_{i}(long x) {{",
                f"        long v0 = {mix_call}(x, {i64_lit(k0, mask)});",
                f"        long v1 = (v0 ^ (v0 >>> 11)) + {k1}L;",
                "        long v2;",
                "        if ((v1 & 1L) == 0L) {",
                f"            v2 = (v1 + {k2}L) ^ (v1 << 5);",
                "        } else {",
                f"            v2 = (v1 ^ {k3}L) + (v1 >>> 3);",
                "        }",
                "        return v2 ^ (v2 >>> 19);",
                "    }",
                "",
            ]
        )

    lines.append("    public static long run(long acc) {")
    for i in fn_range:
        lines.append(f"        acc = fn_{i}(acc) ^ ((acc << 1) + {i}L);")
    lines.extend(["        return acc;", "    }", ""])

    if m_idx == mod_count - 1 and edit == "bad":
        lines.extend(
            [
                "    public static long badTypeError() {",
                '        long broken = "intentional_compile_error";',
                "        return broken;",
                "    }",
                "",
            ]
        )

    lines.append("}")
    lines.append("")
    return "\n".join(lines)


def emit_main(mod_count: int) -> str:
    lines: list[str] = [
        "import java.util.Locale;",
        "",
        "public final class Main {",
        "    public static void main(String[] args) {",
        "        long seed = 1L;",
        "        if (args.length > 0 && !args[0].isEmpty()) {",
        "            try {",
        "                seed = Long.parseUnsignedLong(args[0]);",
        "            } catch (NumberFormatException ignored) {",
        "            }",
        "        }",
        "        long acc = seed;",
    ]
    for m_idx in range(mod_count):
        lines.append(f"        acc = Mod{m_idx}.run(acc);")
    lines.extend(
        [
            '        System.out.printf(Locale.ROOT, "%016x\\n", acc);',
            "    }",
            "}",
            "",
        ]
    )
    return "\n".join(lines)


def main() -> int:
    ap = argparse.ArgumentParser(description="Java scale_funcs stress emitter")
    ap.add_argument("--funcs", type=int, required=True)
    ap.add_argument("--modules", type=int, required=True)
    ap.add_argument("--out-dir", required=True)
    ap.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    ap.add_argument("--seed", type=int, default=None)
    args = ap.parse_args()

    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    n = max(1, args.funcs)
    m = max(1, args.modules)
    out_dir = Path(args.out_dir).resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    ranges = partition(n, m)
    sources: list[str] = []
    total_loc = 0

    for m_idx in range(m):
        mod_path = out_dir / f"Mod{m_idx}.java"
        content = emit_module(m_idx, m, ranges[m_idx], n, args.edit, seed)
        write_if_changed(mod_path, content)
        sources.append(str(mod_path))
        total_loc += len(content.splitlines())

    main_path = out_dir / "Main.java"
    main_content = emit_main(m)
    write_if_changed(main_path, main_content)
    sources.append(str(main_path))
    total_loc += len(main_content.splitlines())

    manifest = {
        "entry": str(main_path),
        "sources": sources,
        "funcs": n,
        "modules": m,
        "loc": total_loc,
    }
    print(json.dumps(manifest))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
