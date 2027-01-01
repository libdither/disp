#!/usr/bin/env python
"""Generate Common Lisp compile-stress sources, preserving untouched file timestamps."""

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
    return f"(logxor {val ^ mask} {mask})"


def write_if_changed(path: Path, text: str) -> None:
    if path.is_file() and path.read_text(encoding="utf-8") == text:
        return
    path.write_text(text, encoding="utf-8")


def render_module(j: int, indices: range, shared: bool, leaf: int, bad: bool, seed: int = 0) -> str:
    lines: list[str] = [f";; mod_{j}"]
    if j == 0:
        c = 0xBF58476D1CE4E5B9 if shared else 0x9E3779B97F4A7C15
        lines.extend(
            [
                "(defun shared-mix (x k)",
                "  (declare (type (unsigned-byte 64) x k))",
                "  (let* ((a (logand (+ (logxor x (ash x -13)) k "
                f"#x{c:x}) #xffffffffffffffff))",
                "         (b (logand (+ (logxor a (logand (ash a 7) #xffffffffffffffff)) "
                "(logand (+ (* k 3) 1) #xffffffffffffffff)) #xffffffffffffffff)))",
                "    (logxor b (ash b -17))))",
                "",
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
                f"(defun fn-{i} (x)",
                "  (declare (type (unsigned-byte 64) x))",
                f"  (let* ((v0 (shared-mix x {lit(k0, mask)}))",
                f"         (v1 (logand (+ (logxor v0 (ash v0 -11)) {k1}) #xffffffffffffffff))",
                "         (v2 (if (zerop (logand v1 1))",
                f"                 (logand (logxor (logand (+ v1 {k2}) #xffffffffffffffff) "
                "(logand (ash v1 5) #xffffffffffffffff)) #xffffffffffffffff)",
                f"                 (logand (+ (logxor v1 {k3}) (ash v1 -3)) #xffffffffffffffff))))",
                "    (logxor v2 (ash v2 -19))))",
                "",
            ]
        )

    if bad:
        lines.append("(defun broken () (let ((123 456)) 123))")
        lines.append("")

    lines.append(f"(defun run-mod-{j} (acc)")
    lines.append("  (declare (type (unsigned-byte 64) acc))")
    for i in indices:
        lines.append(
            f"  (setf acc (logxor (fn-{i} acc) "
            f"(logand (+ (logand (ash acc 1) #xffffffffffffffff) {i}) #xffffffffffffffff)))"
        )
    lines.append("  acc)")
    return "\n".join(lines) + "\n"


def render_main(mod_count: int) -> str:
    lines = [
        "(defun main ()",
        "  (let* ((arg (second sb-ext:*posix-argv*))",
        "         (acc (logand (if arg (parse-integer arg) 1) #xffffffffffffffff)))",
        "    (declare (type (unsigned-byte 64) acc))",
    ]
    for j in range(mod_count):
        lines.append(f"    (setf acc (run-mod-{j} acc))")
    lines.append('    (format t "~(~16,\'0x~)~%" acc)))')
    lines.append("(main)")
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

    def emit_file(name: str, text: str) -> None:
        nonlocal loc
        path = root / f"{name}.lisp"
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
        emit_file(f"mod_{j}", text)
        start = end

    emit_file("main", render_main(m))
    print(json.dumps({"entry": sources[-1], "sources": sources, "funcs": n, "modules": m, "loc": loc}))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
