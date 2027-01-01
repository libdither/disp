#!/usr/bin/env python
"""Generate Chez Scheme compile-stress sources, preserving untouched file timestamps."""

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


def lit(val: int, mask: int) -> str:
    if not mask:
        return str(val)
    return f"(bitwise-xor {val ^ mask} {mask})"


def write_if_changed(path: Path, text: str) -> None:
    if path.is_file() and path.read_text(encoding="utf-8") == text:
        return
    path.write_text(text, encoding="utf-8")


def render_module(j: int, indices: range, shared: bool, leaf: int, bad: bool, seed: int = 0) -> str:
    exports = [f"run-mod-{j}"]
    if j == 0:
        exports.insert(0, "shared-mix")
    imports = ["(chezscheme)"]
    if j > 0:
        imports.append("(mod_0)")

    lines = [
        f"(library (mod_{j})",
        f"  (export {' '.join(exports)})",
        f"  (import {' '.join(imports)})",
        "  (define m64 #xffffffffffffffff)",
    ]

    if j == 0:
        c = 0xBF58476D1CE4E5B9 if shared else 0x9E3779B97F4A7C15
        lines.extend(
            [
                "  (define (shared-mix x k)",
                f"    (let* ((a (bitwise-and (+ (bitwise-xor x (bitwise-arithmetic-shift-right x 13)) k #x{c:x}) m64))",
                "           (b (bitwise-and (+ (bitwise-xor a (bitwise-and (bitwise-arithmetic-shift-left a 7) m64))",
                "                              (bitwise-and (+ (* k 3) 1) m64)) m64)))",
                "      (bitwise-xor b (bitwise-arithmetic-shift-right b 17))))",
            ]
        )

    for i in indices:
        extra = 1 if i == leaf else 0
        mask = seed_mask(seed, i)
        k0 = (i * 17 + 3 + extra) & M64
        k1 = (i * 31 + 7) & M64
        k2 = (i * 13 + 5) & M64
        k3 = (i * 29 + 11) & M64
        lines.extend(
            [
                f"  (define (fn-{i} x)",
                f"    (let* ((v0 (shared-mix x {lit(k0, mask)}))",
                f"           (v1 (bitwise-and (+ (bitwise-xor v0 (bitwise-arithmetic-shift-right v0 11)) {k1}) m64))",
                "           (v2 (if (zero? (bitwise-and v1 1))",
                f"                   (bitwise-and (bitwise-xor (bitwise-and (+ v1 {k2}) m64) (bitwise-and (bitwise-arithmetic-shift-left v1 5) m64)) m64)",
                f"                   (bitwise-and (+ (bitwise-xor v1 {k3}) (bitwise-arithmetic-shift-right v1 3)) m64))))",
                "      (bitwise-xor v2 (bitwise-arithmetic-shift-right v2 19))))",
            ]
        )

    if bad:
        lines.append("  (define (broken) (let ((123 456)) 123))")

    lines.append(f"  (define (run-mod-{j} acc)")
    for i in indices:
        lines.append(
            f"    (set! acc (bitwise-xor (fn-{i} acc) "
            f"(bitwise-and (+ (bitwise-and (bitwise-arithmetic-shift-left acc 1) m64) {i}) m64)))"
        )
    lines.append("    acc))")
    return "\n".join(lines) + "\n"


def render_main(mod_count: int) -> str:
    imports = " ".join(f"(mod_{j})" for j in range(mod_count))
    lines = [
        f"(import (chezscheme) {imports})",
        "(define (hex16 n)",
        "  (let* ((s (string-downcase (number->string n 16)))",
        "         (pad (- 16 (string-length s))))",
        "    (if (> pad 0) (string-append (make-string pad #\\0) s) s)))",
        "(let* ((args (cdr (command-line)))",
        "       (acc (bitwise-and (if (null? args) 1 (string->number (car args))) #xffffffffffffffff)))",
    ]
    for j in range(mod_count):
        lines.append(f"  (set! acc (run-mod-{j} acc))")
    lines.append("  (display (hex16 acc))")
    lines.append("  (newline))")
    return "\n".join(lines) + "\n"


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--funcs", type=int, required=True)
    ap.add_argument("--modules", type=int, required=True)
    ap.add_argument("--out-dir", type=Path, required=True)
    ap.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    ap.add_argument("--seed", type=int, default=None)
    args = ap.parse_args()

    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    n, m = max(1, args.funcs), max(1, args.modules)
    root = args.out_dir.resolve()
    root.mkdir(parents=True, exist_ok=True)
    sources: list[str] = []
    loc = 0

    def emit_file(name: str, ext: str, text: str) -> None:
        nonlocal loc
        path = root / f"{name}.{ext}"
        write_if_changed(path, text)
        sources.append(str(path))
        loc += len(text.splitlines())

    size, extra = divmod(n, m)
    start = 0
    for j in range(m):
        end = start + size + (1 if j < extra else 0)
        text = render_module(
            j,
            range(start, end),
            args.edit == "shared",
            n - 1 if args.edit == "leaf" else -1,
            j == m - 1 and args.edit == "bad",
            seed,
        )
        emit_file(f"mod_{j}", "sls", text)
        start = end

    emit_file("main", "ss", render_main(m))
    print(json.dumps({"entry": sources[-1], "sources": sources, "funcs": n, "modules": m, "loc": loc}))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
