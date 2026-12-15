#!/usr/bin/env python
"""Negative controls for a fitted proof guide. Use a private copy for every mutation."""

import argparse
import hashlib
import os
import shutil
import subprocess
import tempfile
from pathlib import Path
from time import perf_counter

from study import ROOT, fields, require


def put(store, kind, data):
    identity = hashlib.sha256(kind.encode() + b":" + data).hexdigest()
    (store / identity).write_bytes(data)
    return identity


def check(compiler, source):
    with tempfile.TemporaryDirectory(prefix="proof-check-") as scratch:
        directory = Path(scratch)
        state = directory / "store"
        shutil.copytree(source, state)
        equations = (state / "equations").read_text()
        pointer = state / f"proofs-{equations}"
        original = pointer.read_text()
        manifest = (state / original).read_text().splitlines()
        rows = [line.split() for line in manifest[1:]]
        require(manifest[0] == equations and len(rows) == 4, "expected the four-law guide")
        target = "--target=bench/transfer/dev/paired.disp:paired"
        output = directory / "test"
        base = [compiler.resolve(), "opt", "--recursive", "--derive", f"--state-dir={state}"]

        def run(label, *args, error=None):
            start = perf_counter()
            test = subprocess.run(
                [*base, *args],
                cwd=ROOT,
                env=dict(os.environ, DISP_ROOT=str(ROOT)),
                text=True,
                capture_output=True,
                timeout=300,
                check=False,
            )
            if error:
                require(test.returncode and error in test.stderr, f"{label} failed {test!r}")
                require(not output.exists(), f"{label} installed a worker")
            else:
                require(test.returncode == 0, f"{label} failed {test!r}")
            print(f"{label} passed in {perf_counter() - start:.3f} s", flush=True)
            return fields(test.stdout)

        def switch(parent, entries):
            lines = [parent] + [" ".join(row) for row in entries]
            data = ("\n".join(lines) + "\n").encode()
            pointer.write_text(put(state, "proof-strategies-v2", data))

        run("unknown proof method", "--proof-strategy=template", target, error="incompatible")
        run(
            "duplicate method", "--proof-strategy=full", "--proof-strategy=auto", target, error="incompatible"
        )
        run("expired", "--time-ms=0", target, f"--out={output}", error="expired")
        run("cannot apply training graph", "--target=bench/transfer/train/quote.disp:quote", error="reused")
        run(
            "cannot fit on validation",
            "--proof-strategy=learn",
            "--train-target=bench/transfer/validate/frame.disp:framed",
            "--validation-target=bench/transfer/train/punctuate.disp:annotate",
            error="expected approved train graph",
        )
        run(
            "exhausted",
            "--proof-strategy=learn",
            "--fuel=1",
            "--train-target=bench/transfer/train/quote.disp:quote",
            "--validation-target=bench/transfer/validate/skip.disp:nonzero_back",
            error="exhausted",
        )
        require(pointer.read_text() == original, "a rejected fit changed the active guide")
        pointer.write_text("../other")
        run("bad pointer", "--info", error="invalid object id")
        pointer.write_text(original)
        (state / original).write_bytes(b"corrupt")
        run("bad guide digest", "--info", error="corrupt object")
        (state / original).write_bytes((source / original).read_bytes())
        switch("0" * 64, rows)
        run("different equation ledger", "--info", error="invalid proof history")
        switch(equations, rows + [rows[0]])
        run("duplicate law", "--info", error="invalid proof history")
        altered = [list(row) for row in rows]
        altered[0][2] = rows[0][1]
        switch(equations, altered)
        run("reused validation graph", "--info", error="invalid proof history")
        altered[0][2] = rows[1][2]
        switch(equations, altered)
        run("wrong law", "--info", error="invalid proof history")
        altered = [list(row) for row in rows]
        altered[0][7] = str(int(altered[0][6]) + 1)
        switch(equations, altered)
        run("higher validation cost", "--info", error="invalid proof history")
        altered = [list(row) for row in rows]
        altered[0][-1] = rows[1][-1]
        switch(equations, altered)
        run("cross-law template", "--info", error="corrupt object")
        pointer.write_text(original)
        template = rows[0][-1]
        (state / template).write_bytes(b"corrupt")
        run("bad template digest", "--info", error="corrupt object")
        (state / template).write_bytes((source / template).read_bytes())

        # Keep shape, parent, digest and all declared hit counts correct.
        # A syntactically well-formed leaf cannot discharge these proof goals.
        altered = [list(row) for row in rows]
        for row in altered:
            codes = (state / row[-1]).read_bytes().split(b"\xff")
            fake = b"\xff".join(code.partition(b"\xfe")[0] + b"\xfe\x02" if code else b"" for code in codes)
            row[-1] = put(state, f"proof-template-v2:{equations}:{row[0]}", fake)
        switch(equations, altered)
        run("valid envelope", "--info")
        full = directory / "full"
        reference = run("forced full", target, "--proof-strategy=full", f"--out={full}")
        actual = run("reject false proof and recover", target, f"--out={output}")
        require(int(actual["fallbacks"]) == 2 and int(actual["restored"]) == 0, "accepted a false proof")
        require(actual["graph"] == reference["graph"] and actual["valid"] == "2", "changed installation")
        require(output.read_bytes() == full.read_bytes(), "different executable after fallback")
        require((state / "equations").read_text() == equations, "proof fitting changed the equations")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--compiler", type=Path, required=True)
    parser.add_argument("--state-dir", type=Path, required=True)
    args = parser.parse_args()
    check(args.compiler, args.state_dir)
