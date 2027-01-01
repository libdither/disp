#!/usr/bin/env python
"""Seed the legacy function generator before its write-if-changed comparison."""

import argparse
import os
import re
import sys

import stress_emitter


def literal(value: int, seed: int, ref: str) -> str:
    if not seed:
        return f'{ref}("{value:x}")'
    mask = (seed * 0x9E3779B9) & 0xFFFFFFFF
    return f'U64.bit_xor({ref}("{value ^ mask:x}"), {ref}("{mask:x}"))'


if __name__ == "__main__":
    parser = argparse.ArgumentParser(add_help=False)
    parser.add_argument("--seed", type=int, default=os.getenv("DISP_STRESS_SEED", "0"))
    args, sys.argv[1:] = parser.parse_known_args()
    write = stress_emitter.write_if_changed

    def write_seeded(path, content):
        content = re.sub(r'(raw let k0_\d+ := )([\w.]+)\("([0-9a-f]+)"\)', lambda m: m[1] + literal(int(m[3], 16), args.seed, m[2]), content)
        return write(path, content)

    if args.seed:
        stress_emitter.write_if_changed = write_seeded
    raise SystemExit(stress_emitter.main())
