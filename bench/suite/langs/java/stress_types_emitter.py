#!/usr/bin/env python
"""Parametric Java nominal type-chain compile-stress emitter for scale_types."""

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


def emit_module(m_idx: int, mod_count: int, rec_range: range, n: int, edit: str, seed: int = 0) -> str:
    lines: list[str] = [f"public final class Mod{m_idx} {{", ""]

    if m_idx == 0:
        c_hex = "0xbf58476d1ce4e5b9L" if edit == "shared" else "0x9e3779b97f4a7c15L"
        lines.extend(
            [
                "    public static final class NodeBase {",
                "        public final long a;",
                "        public final long b;",
                "        public NodeBase(long a, long b) { this.a = a; this.b = b; }",
                "    }",
                "",
                "    public static NodeBase combine(NodeBase x, long k) {",
                f"        long c = {c_hex};",
                "        long na = (x.a ^ (x.b >>> 11)) + k + c;",
                "        long nb = (x.b ^ (na << 5)) + (k * 3L + 1L);",
                "        return new NodeBase(na ^ (na >>> 17), nb ^ (nb >>> 19));",
                "    }",
                "",
            ]
        )

    node_base_type = "NodeBase" if m_idx == 0 else "Mod0.NodeBase"
    combine_call = "combine" if m_idx == 0 else "Mod0.combine"

    if len(rec_range) > 0:
        start = rec_range.start
        last = rec_range.stop - 1
        for i in rec_range:
            extra = 1 if (edit == "leaf" and i == n - 1) else 0
            mask = seed_mask(seed, i)
            lines.extend(
                [
                    f"    public static final class Rec_{i} {{",
                    f"        public final {node_base_type} inner;",
                    f"        public Rec_{i}({node_base_type} inner) {{ this.inner = inner; }}",
                    "    }",
                    "",
                ]
            )
            if i == 0:
                lines.extend(
                    [
                        "    public static Rec_0 lift_0(long seed) {",
                        "        NodeBase base0 = new NodeBase(seed, seed ^ 0x5555555555555555L);",
                        f"        return new Rec_0(combine(base0, {i64_lit(3 + extra, mask)}));",
                        "    }",
                        "",
                    ]
                )
            else:
                prev_type = f"Mod{m_idx - 1}.Rec_{i - 1}" if i == start else f"Rec_{i - 1}"
                lines.extend(
                    [
                        f"    public static Rec_{i} lift_{i}({prev_type} prev) {{",
                        f"        return new Rec_{i}({combine_call}(prev.inner, {i64_lit(i * 17 + 3 + extra, mask)}));",
                        "    }",
                        "",
                    ]
                )

        lines.extend(
            [
                "    public static final class RunResult {",
                f"        public final Rec_{last} rec;",
                "        public final long acc;",
                f"        public RunResult(Rec_{last} rec, long acc) {{ this.rec = rec; this.acc = acc; }}",
                "    }",
                "",
            ]
        )

        if m_idx == 0:
            lines.extend(
                [
                    "    public static RunResult run(long seed) {",
                    "        long acc = 0L;",
                ]
            )
        else:
            lines.extend(
                [
                    f"    public static RunResult run(Mod{m_idx - 1}.Rec_{start - 1} prev, long acc) {{",
                ]
            )

        for i in rec_range:
            if i == 0:
                lines.append("        Rec_0 r0 = lift_0(seed);")
            elif i == start:
                lines.append(f"        Rec_{i} r{i} = lift_{i}(prev);")
            else:
                lines.append(f"        Rec_{i} r{i} = lift_{i}(r{i - 1});")
            lines.extend(
                [
                    f"        long term_{i} = r{i}.inner.a ^ ((r{i}.inner.b << 1) + {i}L);",
                    f"        acc = ((acc << 3) | (acc >>> 61)) ^ term_{i};",
                ]
            )
        lines.extend([f"        return new RunResult(r{last}, acc);", "    }", ""])
    else:
        lines.extend(
            [
                "    public static long run(long acc) {",
                "        return acc;",
                "    }",
                "",
            ]
        )

    if m_idx == mod_count - 1 and edit == "bad":
        if len(rec_range) > 0:
            last = rec_range.stop - 1
            lines.extend(
                [
                    "    public static final class BadRec {",
                    f"        public final {node_base_type} inner;",
                    f"        public BadRec({node_base_type} inner) {{ this.inner = inner; }}",
                    "    }",
                    "",
                    f"    public static BadRec badTypeMismatch(Rec_{last} x) {{",
                    "        return x;",
                    "    }",
                    "",
                ]
            )
        else:
            lines.extend(
                [
                    "    public static final class BadRecA { public final long v; public BadRecA(long v) { this.v = v; } }",
                    "    public static final class BadRecB { public final long v; public BadRecB(long v) { this.v = v; } }",
                    "    public static BadRecB badTypeMismatch(BadRecA x) { return x; }",
                    "",
                ]
            )

    lines.append("}")
    lines.append("")
    return "\n".join(lines)


def emit_main(ranges: list[range]) -> str:
    mod_count = len(ranges)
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
        "        Mod0.RunResult r0 = Mod0.run(seed);",
        "        long acc = r0.acc;",
    ]
    for m_idx in range(1, mod_count):
        if len(ranges[m_idx]) > 0:
            lines.append(f"        Mod{m_idx}.RunResult r{m_idx} = Mod{m_idx}.run(r{m_idx - 1}.rec, acc);")
            lines.append(f"        acc = r{m_idx}.acc;")
        else:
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
    ap = argparse.ArgumentParser(description="Java scale_types stress emitter")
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
    main_content = emit_main(ranges)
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
