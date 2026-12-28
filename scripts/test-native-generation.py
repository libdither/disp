#!/usr/bin/env python
"""Compare the native ELF auditor with independently constructed changes and corruptions."""

import argparse
import os
from pathlib import Path
import struct
import subprocess
import tempfile
from time import monotonic

ROOT = Path(__file__).resolve().parents[1]

PRELUDE = '''raw open use raw "lib/prelude.disp"
raw open use raw "lib/list.disp"
raw open use raw "lib/io.disp"
raw open use raw "lib/legacy_compiler/flywheel/elf_audit.disp"
raw open use raw "lib/wasm/u64.disp"
raw open use raw "lib/search/trial.disp"

raw let eff_bind := IO.bind
raw let w := U64.of_nat
raw let memo := pair(w(128), [(w(3), Cost.parse("4194368"), w(16), w(1)),
    (w(4), Cost.parse("4194384"), w(24), w(2))])
raw let code := pair(w(192), [(w(3), Cost.parse("4194432"), w(16), w(257)),
    (w(4), Cost.parse("4194440"), w(24), Cost.parse("65538"))])
raw let rec verify := {cases} =>
    if (cases.is_nil) { IO.print("verified") }
    else {
        let (kind, path, idx, name, receipt, expected) := cases.head
        let table := if (kind == "memo") { memo } else { code }
        result <- image_audit(kind, path, table, idx, name, kind, [receipt])
        if (result == expected) { verify(cases.tail) }
        else {
            _ <- IO.eprint(path)
            IO.exit(1)
        }
    }
'''


def fixtures(directory):
    cases = []

    def add(kind, after, idx, name, ref=b"", body=b"", receipt="", accepted=False):
        path = f"trial-{len(cases)}"
        (directory / path).write_bytes(after)
        if kind == "x86":
            (directory / f"{path}.raw.{name}").write_bytes(ref)
            (directory / f"{path}.checked.{name}").write_bytes(body)
        cases.append(f'("{kind}", "{path}", {idx}, "{name}", "{receipt}", {str(accepted).lower()})')

    row = struct.Struct("<4Q")
    before = bytearray(256)
    before[:6] = b"\x7fELF\x02\x01"
    before[18:20] = b">\x00"
    row.pack_into(before, 128, 3, 0x400040, 16, 1)
    row.pack_into(before, 160, 4, 0x400050, 24, 2)
    (directory / "memo").write_bytes(before)
    changed = before.copy()
    changed[128 + 25] = 1
    add("memo", changed, 0, "unary", accepted=True)
    add("memo", changed, 1, "binary")
    for index in (0, 64, 128, 144, 152, 153, 184, 240):
        tampered = changed.copy()
        tampered[index] ^= 1
        add("memo", tampered, 0, "unary")

    image = bytearray(288)
    image[:6] = before[:6]
    image[18:20] = before[18:20]
    image[120] = 0xe9
    struct.pack_into("<I", image, 121, 144 - 125)
    image[128:144] = b"ABCDEFGHabcdefgh"
    row.pack_into(image, 192, 3, 0x400080, 16, 0x101)
    row.pack_into(image, 224, 4, 0x400088, 24, 0x10002)
    (directory / "x86").write_bytes(image)
    for idx, name in enumerate(["lex", "print"]):
        offset = 128 + 8 * idx
        ref = image[offset:offset + 8]
        receipt = f"verified {name} {idx + 1} {idx}"
        after = image.copy()
        after[offset:offset + 8] = b"new" + b"\xcc" * 5
        add("x86", after, idx, name, ref, b"new", receipt, True)
        for index in (0, 128, 135, 136, 143, 160, 192, 216, 225, 275):
            tampered = after.copy()
            tampered[index] ^= 1
            add("x86", tampered, idx, name, ref, b"new", receipt)
        for original, body, evidence in ((b"forged", b"new", receipt), (ref, b"", receipt),
                                         (ref, b"too large", receipt), (ref, b"new", ""),
                                         (ref, b"new", "verified lex 3 4")):
            add("x86", after, idx, name, original, body, evidence)
    return cases


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    compiler = parser.parse_args().compiler.resolve()
    start = monotonic()
    with tempfile.TemporaryDirectory() as tmp:
        cases = fixtures(Path(tmp))
        source = PRELUDE + "raw main := verify([\n" + ",\n".join(cases) + "])"
        result = subprocess.run([compiler, "run", "--raw", "--allow-all-io", "-e", source],
                                cwd=tmp, text=True, capture_output=True, timeout=150,
                                env=dict(os.environ, DISP_ROOT=str(ROOT), PATH="/nonexistent"))
        if result.returncode or result.stdout != "verified\n":
            raise SystemExit(f"native audit failure {result.returncode}: {result.stdout} {result.stderr}")
    print(f"{len(cases)} native ELF audit cases passed in {monotonic() - start:.2f}s")


if __name__ == "__main__":
    main()
