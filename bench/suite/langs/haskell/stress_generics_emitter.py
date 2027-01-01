#!/usr/bin/env python
"""Parametric Haskell typeclass compile-stress emitter for `scale_generics`."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

M64 = 0xFFFFFFFFFFFFFFFF
CHUNK_SIZE = 64


def seed_mask(seed: int, idx: int) -> int:
    if not seed:
        return 0
    x = ((seed * 0x9E3779B97F4A7C15) ^ ((idx + 1) * 0x517CC1B727220A95)) & M64
    return ((x ^ (x >> 29)) & M64) or 1


def w64_lit(val: int, mask: int) -> str:
    v = val & M64
    if not mask:
        return f"0x{v:016x}"
    return f"(0x{v ^ mask:016x} `xor` 0x{mask:016x})"


def write_if_changed(path: Path, content: str) -> None:
    if path.is_file():
        try:
            if path.read_text(encoding="utf-8") == content:
                return
        except OSError:
            pass
    path.write_text(content, encoding="utf-8")


def partition(n: int, m: int) -> list[tuple[int, int]]:
    return [((idx * n) // m, ((idx + 1) * n) // m) for idx in range(m)]


def render_module(mod_idx: int, start: int, end: int, n: int, m: int, edit: str, seed: int = 0) -> str:
    lines: list[str] = [
        "{-# LANGUAGE BangPatterns #-}",
        f"module Mod{mod_idx} where",
        "",
        "import Data.Bits (shiftL, shiftR, xor, (.|.))",
        "import Data.Word (Word64)",
    ]
    if mod_idx > 0:
        lines.append("import Mod0 (Salt(..), step)")
    lines.append("")

    if mod_idx == 0:
        c = 0x2545F4914F6CDD1D if edit == "shared" else 0x94D049BB133111EB
        lines.extend([
            "class Salt t where",
            "  salt :: t -> Word64",
            "",
            "{-# INLINE step #-}",
            "step :: Salt t => t -> Word64 -> Word64",
            "step tag !acc =",
            "  let !s = salt tag",
            f"      !a = (acc `xor` shiftR acc 13) + s + 0x{c:016x}",
            "      !b = (a `xor` shiftL a 7) * (s .|. 1)",
            "  in b `xor` shiftR b 17",
            "",
        ])

    for i in range(start, end):
        extra = 1 if (edit == "leaf" and i == n - 1) else 0
        mask = seed_mask(seed, i)
        salt_i = (i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + extra) & M64
        lines.extend([
            f"data Tag_{i} = Tag_{i}",
            f"instance Salt Tag_{i} where",
            f"  salt _ = {w64_lit(salt_i, mask)}",
            f"runStep_{i} :: Word64 -> Word64",
            f"runStep_{i} !acc = step Tag_{i} acc",
            "",
        ])

    if edit == "bad" and mod_idx == m - 1:
        lines.extend([
            "data BadTag = BadTag",
            "brokenGenericEdit :: Word64 -> Word64",
            "brokenGenericEdit !acc = step BadTag acc",
            "",
        ])

    return "\n".join(lines) + "\n"


def render_main(ranges: list[tuple[int, int]], n: int) -> str:
    owner: list[int] = [0] * n
    used_mods: set[int] = set()
    for mod_idx, (start, end) in enumerate(ranges):
        for i in range(start, end):
            owner[i] = mod_idx
            used_mods.add(mod_idx)

    lines: list[str] = [
        "{-# LANGUAGE BangPatterns #-}",
        "module Main where",
        "",
        "import Data.Bits (shiftL, xor)",
        "import Data.Word (Word64)",
        "import System.Environment (getArgs)",
        "import Text.Printf (printf)",
    ]
    for mod_idx in sorted(used_mods):
        lines.append(f"import qualified Mod{mod_idx}")
    lines.append("")

    chunks: list[int] = []
    for c_start in range(0, n, CHUNK_SIZE):
        c_end = min(n, c_start + CHUNK_SIZE)
        cid = len(chunks)
        chunks.append(cid)
        lines.append(f"runChunk_{cid} :: Word64 -> Word64")
        lines.append(f"runChunk_{cid} !acc0 =")
        prev = "acc0"
        for idx, i in enumerate(range(c_start, c_end), start=1):
            cur = f"a{idx}"
            m_idx = owner[i]
            prefix = "  let " if idx == 1 else "      "
            lines.append(
                f"{prefix}!{cur} = Mod{m_idx}.runStep_{i} {prev} `xor` (shiftL {prev} 1 + 0x{i:x})"
            )
            prev = cur
        lines.append(f"  in {prev}")
        lines.append("")

    lines.extend([
        "parseU64 :: String -> Word64",
        'parseU64 "" = 1',
        "parseU64 s = read s",
        "",
        "main :: IO ()",
        "main = do",
        "  args <- getArgs",
        "  let !seed = case args of",
        "        (s:_) -> parseU64 s",
        "        []    -> 1",
    ])
    prev = "seed"
    for idx, cid in enumerate(chunks, start=1):
        cur = f"c{idx}"
        lines.append(f"      !{cur} = runChunk_{cid} {prev}")
        prev = cur
    lines.append(f'  printf "%016x\\n" {prev}')
    return "\n".join(lines) + "\n"


def main() -> int:
    ap = argparse.ArgumentParser(description="Haskell scale_generics stress emitter")
    ap.add_argument("--funcs", type=int, required=True)
    ap.add_argument("--modules", type=int, required=True)
    ap.add_argument("--out-dir", required=True)
    ap.add_argument("--edit", choices=("none", "leaf", "shared", "bad"), default="none")
    ap.add_argument("--seed", type=int, default=None)
    args = ap.parse_args()

    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    n = max(1, args.funcs)
    m = max(1, args.modules)
    out_dir = Path(args.out_dir).resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    for old in out_dir.glob("Mod*.hs"):
        try:
            idx = int(old.stem[3:])
            if idx >= m:
                old.unlink()
        except (ValueError, OSError):
            pass

    ranges = partition(n, m)
    sources: list[Path] = []
    total_loc = 0

    for mod_idx, (start, end) in enumerate(ranges):
        src = render_module(mod_idx, start, end, n, m, args.edit, seed)
        mod_path = out_dir / f"Mod{mod_idx}.hs"
        write_if_changed(mod_path, src)
        sources.append(mod_path)
        total_loc += src.count("\n")

    main_src = render_main(ranges, n)
    main_path = out_dir / "Main.hs"
    write_if_changed(main_path, main_src)
    sources.append(main_path)
    total_loc += main_src.count("\n")

    print(
        json.dumps(
            {
                "entry": str(main_path),
                "sources": [str(p) for p in sources],
                "funcs": n,
                "modules": m,
                "loc": total_loc,
            }
        )
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
