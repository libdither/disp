#!/usr/bin/env python
"""Parametric Haskell nominal type-chain compile-stress emitter for `scale_types`."""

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


def render_module(
    mod_idx: int,
    start: int,
    end: int,
    owner: list[int],
    n: int,
    m: int,
    edit: str,
    seed: int = 0,
) -> str:
    lines: list[str] = [
        "{-# LANGUAGE BangPatterns #-}",
        f"module Mod{mod_idx} where",
        "",
        "import Data.Bits (shiftL, shiftR, xor)",
        "import Data.Word (Word64)",
    ]
    needed_mods: set[int] = set()
    if mod_idx > 0:
        needed_mods.add(0)
    if start < end and start > 0:
        prev_mod = owner[start - 1]
        if prev_mod != mod_idx:
            needed_mods.add(prev_mod)
    if edit == "bad" and mod_idx == m - 1:
        rec0_mod = owner[0]
        if rec0_mod != mod_idx:
            needed_mods.add(rec0_mod)
    for dep in sorted(needed_mods):
        lines.append(f"import Mod{dep}")
    lines.append("")

    if mod_idx == 0:
        c = 0xBF58476D1CE4E5B9 if edit == "shared" else 0x9E3779B97F4A7C15
        lines.extend([
            "data NodeBase = NodeBase { nbA :: !Word64, nbB :: !Word64 }",
            "",
            "combine :: NodeBase -> Word64 -> NodeBase",
            "combine (NodeBase !xa !xb) !k =",
            f"  let !na = (xa `xor` shiftR xb 11) + k + 0x{c:016x}",
            "      !nb = (xb `xor` shiftL na 5) + (k * 3 + 1)",
            "  in NodeBase (na `xor` shiftR na 17) (nb `xor` shiftR nb 19)",
            "",
        ])

    for i in range(start, end):
        lines.append(f"newtype Rec_{i} = Rec_{i} NodeBase")
        mask = seed_mask(seed, i)
        if i == 0:
            extra = 1 if (edit == "leaf" and n == 1) else 0
            k0 = (3 + extra) & M64
            lines.extend([
                "lift_0 :: Word64 -> Rec_0",
                "lift_0 !seed =",
                "  let !base0 = NodeBase seed (seed `xor` 0x5555555555555555)",
                f"  in Rec_0 (combine base0 {w64_lit(k0, mask)})",
                "",
            ])
        else:
            extra = 1 if (edit == "leaf" and i == n - 1) else 0
            ki = (i * 17 + 3 + extra) & M64
            lines.extend([
                f"lift_{i} :: Rec_{i - 1} -> Rec_{i}",
                f"lift_{i} (Rec_{i - 1} !inner) = Rec_{i} (combine inner {w64_lit(ki, mask)})",
                "",
            ])

    if edit == "bad" and mod_idx == m - 1:
        lines.extend([
            "newtype BadNominal = BadNominal NodeBase",
            "badNominalMismatch :: BadNominal -> Rec_0",
            "badNominalMismatch x = x",
            "",
        ])

    return "\n".join(lines) + "\n"


def render_main(owner: list[int], n: int) -> str:
    used_mods = sorted(set(owner) | {0})
    lines: list[str] = [
        "{-# LANGUAGE BangPatterns #-}",
        "module Main where",
        "",
        "import Data.Bits (shiftL, shiftR, xor, (.|.))",
        "import Data.Word (Word64)",
        "import System.Environment (getArgs)",
        "import Text.Printf (printf)",
    ]
    for mod_idx in used_mods:
        lines.append(f"import qualified Mod{mod_idx}")
    lines.append("")
    lines.extend([
        "stepAcc :: Word64 -> Mod0.NodeBase -> Word64 -> Word64",
        "stepAcc !acc (Mod0.NodeBase !a !b) !idx =",
        "  let !term = a `xor` (shiftL b 1 + idx)",
        "      !rot = shiftL acc 3 .|. shiftR acc 61",
        "  in rot `xor` term",
        "",
    ])

    chunks: list[tuple[int, int, int]] = []
    for c_start in range(0, n, CHUNK_SIZE):
        c_end = min(n, c_start + CHUNK_SIZE)
        cid = len(chunks)
        chunks.append((cid, c_start, c_end))
        last_i = c_end - 1
        last_m = owner[last_i]
        if c_start == 0:
            m0 = owner[0]
            lines.append(f"runChunk_{cid} :: Word64 -> (Word64, Mod{last_m}.Rec_{last_i})")
            lines.append(f"runChunk_{cid} !seed =")
            lines.append(f"  let !r_0 = Mod{m0}.lift_0 seed")
            lines.append(f"      !(Mod{m0}.Rec_0 n_0) = r_0")
            lines.append("      !a_0 = stepAcc 0 n_0 0")
            start_i = 1
        else:
            prev_i = c_start - 1
            prev_m = owner[prev_i]
            lines.append(
                f"runChunk_{cid} :: Word64 -> Mod{prev_m}.Rec_{prev_i} -> (Word64, Mod{last_m}.Rec_{last_i})"
            )
            lines.append(f"runChunk_{cid} !a_{prev_i} !r_{prev_i} =")
            start_i = c_start

        for idx, i in enumerate(range(start_i, c_end)):
            m_idx = owner[i]
            prefix = "  let " if (c_start > 0 and idx == 0) else "      "
            lines.append(f"{prefix}!r_{i} = Mod{m_idx}.lift_{i} r_{i - 1}")
            lines.append(f"      !(Mod{m_idx}.Rec_{i} n_{i}) = r_{i}")
            lines.append(f"      !a_{i} = stepAcc a_{i - 1} n_{i} 0x{i:x}")

        lines.append(f"  in (a_{last_i}, r_{last_i})")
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
        "      (!acc0, !r0) = runChunk_0 seed",
    ])
    prev_acc = "acc0"
    prev_r = "r0"
    for cid, _, _ in chunks[1:]:
        na = f"acc{cid}"
        nr = f"r{cid}"
        lines.append(f"      (!{na}, !{nr}) = runChunk_{cid} {prev_acc} {prev_r}")
        prev_acc = na
        prev_r = nr
    lines.append(f'  {prev_r} `seq` printf "%016x\\n" {prev_acc}')
    return "\n".join(lines) + "\n"


def main() -> int:
    ap = argparse.ArgumentParser(description="Haskell scale_types stress emitter")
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
    owner: list[int] = [0] * n
    for mod_idx, (start, end) in enumerate(ranges):
        for i in range(start, end):
            owner[i] = mod_idx

    sources: list[Path] = []
    total_loc = 0

    for mod_idx, (start, end) in enumerate(ranges):
        src = render_module(mod_idx, start, end, owner, n, m, args.edit, seed)
        mod_path = out_dir / f"Mod{mod_idx}.hs"
        write_if_changed(mod_path, src)
        sources.append(mod_path)
        total_loc += src.count("\n")

    main_src = render_main(owner, n)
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
