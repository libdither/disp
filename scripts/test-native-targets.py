#!/usr/bin/env python
"""Exercise the native encoders and run their products without the compiler."""
import argparse
from pathlib import Path
import platform
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]
HOST = platform.machine()
MACHINE = {"x86_64": 62, "aarch64": 183}[HOST]


def expect(name, actual, expected):
    if actual != expected:
        raise AssertionError(f"{name}: got {actual!r}, expected {expected!r}")


def exercise(folder):
    def run(name, *args, stdin=b""):
        path = folder / "out" / name
        with path.open("rb") as data:
            expect(name, data.read(4), b"\x7fELF")
            data.seek(18)
            expect(name, int.from_bytes(data.read(2), "little"), MACHINE)
        path.chmod(0o700)
        start = time.monotonic()
        proc = subprocess.run([path, *args], env={}, cwd=folder, capture_output=True,
                              check=True, input=stdin, timeout=15)
        print(f"{name} {time.monotonic() - start:.3f}s, {len(proc.stdout)} bytes", flush=True)
        return proc.stdout

    expect("vector", run("vector").strip(), b"520")
    expect("input", run("input", stdin=b"hello disp!\n"), b"HELLO DISP!\n")
    n, total = map(int, run("threads").split())
    if not 1 <= n <= 8:
        raise AssertionError(f"unexpected thread count {n}")
    expect("threads", total, n * (n + 1) * 5)
    expect("sieve", run("sieve", "10000").strip(), b"1229")
    expect("fannkuch", run("fannkuch", "7"), b"228\nPfannkuchen(7) = 16\n")
    expect("pidigits", run("pidigits", "30").strip(), b"314159265358979323846264338327")
    bitmap = run("mandelbrot", "200")
    expect("mandelbrot", bitmap[:11], b"P4\n200 200\n")
    expect("mandelbrot", len(bitmap), 5011)
    expect("spectralnorm", run("spectralnorm", "100").strip(), b"1.274219991")
    expect("nbody", run("nbody", "1000"), b"-0.169075164\n-0.169087605\n")
    expect("binarytrees", run("binarytrees", "10"), (
        b"stretch tree of depth 11\t check: 4095\n"
        b"1024\t trees of depth 4\t check: 31744\n"
        b"256\t trees of depth 6\t check: 32512\n"
        b"64\t trees of depth 8\t check: 32704\n"
        b"16\t trees of depth 10\t check: 32752\n"
        b"long lived tree of depth 10\t check: 2047\n"))
    tiny = run("fasta", "1000")
    expect("fasta", len(tiny), 10245)
    expect("fasta", tiny[:23], b">ONE Homo sapiens alu\nG")
    rev = run("revcomp", stdin=tiny)
    expect("revcomp", len(rev), 10245)
    expect("revcomp", rev[:23], b">ONE Homo sapiens alu\nC")
    large = run("fasta", "25000")
    for name, checks in [
        ("knucleotide", [b"A 30.279\nT 30.113\nG 19.835\nC 19.773\n",
                         b"1474\tGGT\n459\tGGTA\n49\tGGTATT\n1\tGGTATTTTAATT\n1\tGGTATTTTAATTTATAGT\n"]),
        ("regexredux", [b"agggtaaa|tttaccct 2\n", b"agg[act]taaa|ttta[agt]cct 27\n",
                        b"\n254245\n250000\n136381\n"])
    ]:
        result = run(name, stdin=large)
        for sample in checks:
            if sample not in result:
                raise AssertionError(f"{name}: missing {sample!r} in {result!r}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="disp-targets-") as work:
        folder = Path(work)
        (folder / "out").mkdir()
        start = time.monotonic()
        subprocess.run([args.compiler.resolve(), "run", "--raw", "--allow-write=out",
                        ROOT / "test/native/programs.disp", "--", HOST], env={"DISP_ROOT": str(ROOT)},
                       cwd=folder, check=True, timeout=1200)
        print(f"emitted programs in {time.monotonic() - start:.2f}s")
        exercise(folder)
