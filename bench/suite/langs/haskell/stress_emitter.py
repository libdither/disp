#!/usr/bin/env python
"""Parametric Haskell compile-stress emitter for `scale_funcs`."""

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
        return f"0x{v:x}"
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
        "import Data.Bits (shiftL, shiftR, xor, (.&.))",
        "import Data.Word (Word64)",
    ]
    if mod_idx > 0:
        lines.append("import Mod0 (sharedMix)")
    lines.append("")

    if mod_idx == 0:
        c = 0xBF58476D1CE4E5B9 if edit == "shared" else 0x9E3779B97F4A7C15
        lines.extend([
            "sharedMix :: Word64 -> Word64 -> Word64",
            "sharedMix !x !k =",
            f"  let !a = (x `xor` shiftR x 13) + k + 0x{c:016x}",
            "      !b = (a `xor` shiftL a 7) + (k * 3 + 1)",
            "  in b `xor` shiftR b 17",
            "",
        ])

    for i in range(start, end):
        extra = 1 if (edit == "leaf" and i == n - 1) else 0
        mask = seed_mask(seed, i)
        k0 = (i * 17 + 3 + extra) & M64
        k1 = (i * 31 + 7) & M64
        k2 = (i * 13 + 5) & M64
        k3 = (i * 29 + 11) & M64
        lines.extend([
            f"fn_{i} :: Word64 -> Word64",
            f"fn_{i} !x =",
            f"  let !v0 = sharedMix x {w64_lit(k0, mask)}",
            f"      !v1 = (v0 `xor` shiftR v0 11) + 0x{k1:x}",
            "      !v2 =",
            "        if (v1 .&. 1) == 0",
            f"          then (v1 + 0x{k2:x}) `xor` shiftL v1 5",
            f"          else (v1 `xor` 0x{k3:x}) + shiftR v1 3",
            "  in v2 `xor` shiftR v2 19",
            "",
        ])

    if edit == "bad" and mod_idx == m - 1:
        lines.extend([
            "badTypeError :: Word64",
            'badTypeError = "intentional_compile_error"',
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
                f"{prefix}!{cur} = Mod{m_idx}.fn_{i} {prev} `xor` (shiftL {prev} 1 + 0x{i:x})"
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
    ap = argparse.ArgumentParser(description="Haskell scale_funcs stress emitter")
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
