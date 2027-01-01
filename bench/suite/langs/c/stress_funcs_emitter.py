#!/usr/bin/env python
"""Seed the legacy function generator before its write-if-changed comparison."""

import argparse
import os
import re
import sys

import stress_emitter


def literal(value: int, seed: int, hex_format: bool = False) -> str:
    if not seed:
        return (f"0x{value:016x}" if hex_format else str(value)) + "ULL"
    mask = (seed * 0x9E3779B9) & 0xFFFFFFFF
    return f"(0x{value ^ mask:016x}ULL ^ 0x{mask:08x}ULL)"


if __name__ == "__main__":
    parser = argparse.ArgumentParser(add_help=False)
    parser.add_argument("--seed", type=int, default=os.getenv("DISP_STRESS_SEED", "0"))
    args, sys.argv[1:] = parser.parse_known_args()
    write = stress_emitter.write_if_changed

    def write_seeded(path, content):
        content = re.sub(r'(shared_mix\(x, \(uint64_t\))(\d+)ULL', lambda m: m[1] + literal(int(m[2]), args.seed), content)
        return write(path, content)

    if args.seed:
        stress_emitter.write_if_changed = write_seeded
    raise SystemExit(stress_emitter.main())
