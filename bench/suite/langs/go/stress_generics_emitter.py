#!/usr/bin/env python
"""Parametric Go generics compile-stress emitter for scale_generics."""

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
    return ((x ^ (x >> 29)) & M64) or 1


def u64_hex_lit(val: int, mask: int) -> str:
    v = val & M64
    if not mask:
        return f"0x{v:016x}"
    return f"(uint64(0x{v ^ mask:016x}) ^ uint64(0x{mask:016x}))"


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


def emit_tags_module(m_idx: int, tag_range: range, n: int, edit: str, seed: int = 0) -> str:
    lines: list[str] = [f"package mod_{m_idx}", ""]

    if m_idx == 0:
        c_hex = "0x2545f4914f6cdd1d" if edit == "shared" else "0x94d049bb133111eb"
        lines.extend(
            [
                "type Salt interface {",
                "\tSalt() uint64",
                "}",
                "",
                f"const StepC uint64 = {c_hex}",
                "",
            ]
        )

    for i in tag_range:
        extra = 1 if (edit == "leaf" and i == n - 1) else 0
        mask = seed_mask(seed, i)
        salt = (i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + extra) & M64
        lines.extend(
            [
                f"type Tag_{i} struct{{}}",
                "",
                f"func (Tag_{i}) Salt() uint64 {{ return {u64_hex_lit(salt, mask)} }}",
                "",
            ]
        )

    return "\n".join(lines)


def emit_run_module(m_idx: int, mod_count: int, tag_range: range, edit: str, *, gccgo: bool) -> str:
    tag_line = "//go:build gccgo" if gccgo else "//go:build !gccgo"
    lines: list[str] = [tag_line, "", f"package mod_{m_idx}", ""]

    needs_bad = m_idx == mod_count - 1 and edit == "bad"
    if m_idx > 0 and (len(tag_range) > 0 or needs_bad):
        lines.extend(['import "stress/mod_0"', ""])

    if m_idx == 0:
        if gccgo:
            lines.extend(
                [
                    "func Step(tag Salt, acc uint64) uint64 {",
                    "\ts := tag.Salt()",
                    "\ta := (acc ^ (acc >> 13)) + s + StepC",
                    "\tb := (a ^ (a << 7)) * (s | 1)",
                    "\treturn b ^ (b >> 17)",
                    "}",
                    "",
                ]
            )
        else:
            lines.extend(
                [
                    "func Step[T Salt](acc uint64) uint64 {",
                    "\tvar tag T",
                    "\ts := tag.Salt()",
                    "\ta := (acc ^ (acc >> 13)) + s + StepC",
                    "\tb := (a ^ (a << 7)) * (s | 1)",
                    "\treturn b ^ (b >> 17)",
                    "}",
                    "",
                ]
            )

    step_call = "Step" if m_idx == 0 else "mod_0.Step"
    lines.append("func Run(acc uint64) uint64 {")
    for i in tag_range:
        if gccgo:
            lines.append(f"\tacc = {step_call}(Tag_{i}{{}}, acc) ^ ((acc << 1) + {i})")
        else:
            lines.append(f"\tacc = {step_call}[Tag_{i}](acc) ^ ((acc << 1) + {i})")
    lines.extend(["\treturn acc", "}", ""])

    if needs_bad:
        bad_call = f"{step_call}(BadTag{{}}, 0)" if gccgo else f"{step_call}[BadTag](0)"
        lines.extend(
            [
                "type BadTag struct{}",
                "",
                "func BadGenericError() uint64 {",
                f"\treturn {bad_call}",
                "}",
                "",
            ]
        )

    return "\n".join(lines)


def emit_main(mod_count: int) -> str:
    lines: list[str] = [
        "package main",
        "",
        "import (",
        '\t"fmt"',
        '\t"os"',
        '\t"strconv"',
        "",
    ]
    for m_idx in range(mod_count):
        lines.append(f'\t"stress/mod_{m_idx}"')
    lines.extend(
        [
            ")",
            "",
            "func main() {",
            "\tvar seed uint64 = 1",
            '\tif len(os.Args) > 1 && os.Args[1] != "" {',
            "\t\tif v, err := strconv.ParseUint(os.Args[1], 10, 64); err == nil {",
            "\t\t\tseed = v",
            "\t\t}",
            "\t}",
            "\tacc := seed",
        ]
    )
    for m_idx in range(mod_count):
        lines.append(f"\tacc = mod_{m_idx}.Run(acc)")
    lines.extend(
        [
            '\tfmt.Printf("%016x\\n", acc)',
            "}",
            "",
        ]
    )
    return "\n".join(lines)


def main() -> int:
    ap = argparse.ArgumentParser(description="Go scale_generics stress emitter")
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

    write_if_changed(out_dir / "go.mod", "module stress\n\ngo 1.22\n")

    ranges = partition(n, m)
    sources: list[str] = []
    total_loc = 0

    for m_idx in range(m):
        mod_dir = out_dir / f"mod_{m_idx}"
        tags_path = mod_dir / f"mod_{m_idx}.go"
        tags_content = emit_tags_module(m_idx, ranges[m_idx], n, args.edit, seed)
        write_if_changed(tags_path, tags_content)
        sources.append(str(tags_path))
        total_loc += len(tags_content.splitlines())

        gc_path = mod_dir / "run_gc.go"
        gc_content = emit_run_module(m_idx, m, ranges[m_idx], args.edit, gccgo=False)
        write_if_changed(gc_path, gc_content)
        sources.append(str(gc_path))
        total_loc += len(gc_content.splitlines())

        gccgo_path = mod_dir / "run_gccgo.go"
        gccgo_content = emit_run_module(m_idx, m, ranges[m_idx], args.edit, gccgo=True)
        write_if_changed(gccgo_path, gccgo_content)
        sources.append(str(gccgo_path))

    main_path = out_dir / "main.go"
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
