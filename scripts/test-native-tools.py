#!/usr/bin/env python
"""Exercise deterministic test discovery, failure reports and native Wasm products."""

import argparse
import os
from pathlib import Path
import re
from shutil import which
import subprocess
from tempfile import TemporaryDirectory
from time import monotonic

ROOT = Path(__file__).resolve().parents[1]


def command(exe, cwd, args, expected=0, contains="", path="/nonexistent"):
    start = monotonic()
    r = subprocess.run([exe, *args], cwd=cwd, text=True, capture_output=True, timeout=120,
                       env={"DISP_ROOT": str(ROOT), "PATH": path})
    print(args[:2], r.returncode, f"{monotonic()-start:.3f}s", flush=True)
    if r.returncode != expected or contains not in r.stdout + r.stderr:
        raise AssertionError((args, r.returncode, r.stdout, r.stderr))
    return r.stdout


def test_discovery(compiler, tmp):
    def run(*args, **kw):
        return command(compiler, tmp, ["test", "--profile", *args], **kw)

    directory = tmp / "suite"
    directory.mkdir()
    files = [f"suite/{name}.test.disp" for name in ("a", "ab", "b", "c", "z")]
    for path in reversed(files):
        (tmp / path).write_text("test t = t\n")
    (directory / "dependency.disp").write_text("test t = t(t)\n")
    (directory / "kernel.lock.json").write_text("{}")
    (directory / "LICENSE").write_text("fixture")
    (directory / "docs.v1").mkdir()
    (directory / "docs.v1/README").write_text("fixture")
    run("suite", "suite/LICENSE", expected=1, contains="cannot list")
    for part in range(3):
        out = run(f"--shard={part + 1}/3", "suite")
        if re.findall(r"^PASS (\S+)", out, re.M) != files[part::3]:
            raise AssertionError(out)
    for shard in ("-1/2", "a/2", "0/3", "2/1", "1/0", "1/2/3", "1/65536", "4/"):
        run(f"--shard={shard}", "suite", expected=2, contains="expected one --shard")
    run("--shard=1/2", "--shard=1/2", "suite", expected=2, contains="expected one --shard")
    run("--shard=6/6", "suite", expected=2, contains="no tests selected")
    run("--raw", "--verify", "suite", expected=2, contains="cannot use")
    run("--typo", "suite", expected=2, contains="invalid test argument")
    run("suite", "missing", expected=1, contains="cannot list")
    (directory / "c.test.disp").write_text("test t = t\n\n// comment\ntest t = t(t)\n")
    run("suite", expected=1, contains="suite/c.test.disp:4: test #2 failed")


def wasm(compiler, tmp, engine):
    source = tmp / "square.disp"
    source.write_text('''raw open use raw "lib/prelude.disp"
raw open use raw "lib/wasm/isa.disp"
raw sum := WFunc.new(2, 0, 0, [WInstr.LGet(0), WInstr.LGet(1), WInstr.Add])
raw main := WModule.new([sum, WFunc.new(2, 0, 0, [
    WInstr.LGet(0), WInstr.LGet(0), WInstr.Mul,
    WInstr.LGet(1), WInstr.LGet(1), WInstr.Mul, WInstr.Call(0)])], 1)
''')
    binary = tmp / "square.wasm"
    command(compiler, tmp, ["build", "--raw", "--target=wasm", "-o", binary, source])
    for x, y in [(0, 0), (3, 4), (13, 20), (2**31, 1)]:
        args = [str(x), str(y)]
        direct = command(engine, tmp, ["--invoke", "run", binary, *args])
        stdin = command(compiler, tmp, ["wasm-run", source, "main", *args], path=str(engine.parent))
        if direct.strip() != str(x*x + y*y) or direct != stdin:
            raise AssertionError((x, y, direct, stdin))
    command(compiler, tmp, ["wasm-run", source, "missing"], expected=1, contains="missing export")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("--wasmtime", type=Path, default=which("wasmtime"))
    args = parser.parse_args()
    if not args.wasmtime:
        parser.error("Wasmtime is required for these tests")
    with TemporaryDirectory(prefix="disp-tools-") as temp:
        test_discovery(args.compiler.resolve(), Path(temp))
        wasm(args.compiler.resolve(), Path(temp), args.wasmtime.resolve())
    print("Native test runner and Wasmtime checks passed")
