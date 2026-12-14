#!/usr/bin/env python
"""Time checked native code generation and execution. Run through scripts/capped.sh."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
from resource import getrusage, RUSAGE_CHILDREN
from statistics import median
import subprocess
from tempfile import TemporaryDirectory
from time import perf_counter_ns

ROOT = Path(__file__).resolve().parents[1]
HOST = {"x86_64": "x86-elf", "aarch64": "aarch64-elf"}[platform.machine()]
MACHINES = {"x86-elf": 62, "aarch64-elf": 183}
TEXT = "abbcEFGHijklmnoPqRstuvwxyz012345"
# (export, result mode, input trees, expected status, expected stdout)
CASES = [
    ("scan", "nat", [14, TEXT, 0], ord(TEXT[-1]), b""),
    ("rebuild", "str", [18, TEXT], 0, TEXT[::-1].encode()),
    ("branch", "nat", [24, 3, 42], 42, b""),
]
# Full stdout for short results, SHA-256 for large ones. Regex-redux consumes the FASTA output.
PROGRAMS = [
    ("sieve", 20000000, b"1270607\n"),
    ("fannkuch", 10, b"73196\nPfannkuchen(10) = 38\n"),
    ("spectralnorm", 1000, b"1.274224148\n"),
    ("nbody", 500000, b"-0.169075164\n-0.169096567\n"),
    ("binarytrees", 16, "3b9e63e2b3523d282d08c35b889a2343c0ee7a24a2540ce6a41bc58f782cd7ff"),
    ("mandelbrot", 1200, "8a2422b8741166385dda8ec45ca01731699d382c5eb7a5b8852bd1c439fc25f4"),
    ("pidigits", 1000, "295f746faabb8aa916b56fbab05ddd7cfe787d2fff704e4af0f4f898338c38e3"),
    ("fasta", 500000, "1dc21045102d2131a8ad4ee8cc426053b17bde4fe108539af7da33eb317fca93"),
    ("regexredux", None, "dd7aecb6cd9a7fdce36fd86d8a7e1c06a1dd8bfa6209e43aea3dd0e0f3a82947"),
]


def child_cpu():
    usage = getrusage(RUSAGE_CHILDREN)
    return usage.ru_utime + usage.ru_stime


def timed(cmd, *, cwd=ROOT, stdin=None, status=0, output=None):
    cpu = child_cpu()
    start = perf_counter_ns()
    p = subprocess.run(cmd, cwd=cwd, input=stdin, capture_output=True, timeout=600)
    ms = (perf_counter_ns() - start) / 1e6
    cpu_ms = (child_cpu() - cpu) * 1000
    actual = hashlib.sha256(p.stdout).hexdigest() if isinstance(output, str) else p.stdout
    if p.returncode != status or (output is not None and actual != output):
        raise RuntimeError((cmd, p.returncode, actual, p.stderr))
    return round(ms, 3), round(cpu_ms, 3)


def compile_both(args, tmp, name, options, samples):
    targets = [HOST] if args.native_only else list(MACHINES)
    builds = {target: [] for target in targets}
    build_cpu = {target: [] for target in targets}
    digests = {}
    # Alternate targets on the same compiler. Discard one warm-up per target.
    for trial in range(samples + 1):
        for target in targets[::1 if trial % 2 else -1]:
            path = tmp / target
            path.unlink(missing_ok=True)
            ms, cpu_ms = timed([args.compiler, options[0], f"--target={target}", *options[1:], "-o", path])
            image = path.read_bytes()
            if (image[:6] != b"\x7fELF\x02\x01" or int.from_bytes(image[18:20], "little") != MACHINES[target]
                    or not os.access(path, os.X_OK)):
                raise ValueError(f"wrong ELF target for {name} on {target}")
            digest = hashlib.sha256(image).hexdigest()
            if digest != digests.setdefault(target, digest):
                raise ValueError(f"nondeterministic code for {name} on {target}")
            if trial:
                builds[target].append(ms)
                build_cpu[target].append(cpu_ms)
    print(name, "median CPU ms per build", {t: round(median(v), 3) for t, v in build_cpu.items()}, flush=True)
    return dict(build_ms=builds, build_cpu_ms=build_cpu, sha256=digests,
                bytes={t: (tmp / t).stat().st_size for t in targets})


def execute(name, cmd, runs, **kwargs):
    timed(cmd, **kwargs)
    wall, cpu = zip(*(timed(cmd, **kwargs) for _ in range(runs)))
    print(name, "median CPU ms per run", round(median(cpu), 3), flush=True)
    return dict(run_ms=wall, run_cpu_ms=cpu)


def measure(args, tmp):
    results = {}
    for entry, mode, inputs, status, output in CASES:
        options = ["build", "--raw", "bench/native.disp", f"--entry={entry}", f"--mode={mode}"]
        options.extend(f"--arg={x}" if isinstance(x, str) else f"--nat-arg={x}" for x in inputs)
        if args.no_opt:
            options.append("--no-opt")
        info = compile_both(args, tmp, entry, options, args.builds)
        info.update(execute(entry, [tmp / HOST], args.runs, status=status, output=output))
        results[entry] = info
    if args.self_builds:
        results["self-build"] = compile_both(args, tmp, "self-build", ["self-build"], args.self_builds)
    return results


def programs(args, tmp):
    folder = tmp / "out"
    folder.mkdir()
    timed([args.compiler, "run", "--raw", "--allow-write=out",
           ROOT / "test/native/programs.disp", "--", platform.machine()], cwd=tmp)
    results = {}
    fasta = None
    for name, n, expected in PROGRAMS:
        path = folder / name
        path.chmod(0o700)
        cmd = [path, str(n)] if n is not None else [path]
        stdin = fasta if name == "regexredux" else None
        info = execute(name, cmd, args.runs, cwd=tmp, stdin=stdin, output=expected)
        info.update(bytes=path.stat().st_size, sha256=hashlib.sha256(path.read_bytes()).hexdigest())
        results[name] = info
        if name == "fasta":
            fasta = subprocess.check_output(cmd, cwd=tmp, timeout=30)
    return results


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path, help="standalone native compiler")
    allowed = os.sched_getaffinity(0)
    parser.add_argument("--cpu", type=int, default=min(allowed),
                        help="pin compiler and programs to one CPU (default: first allowed CPU)")
    parser.add_argument("--builds", type=int, default=5)
    parser.add_argument("--runs", type=int, default=11)
    parser.add_argument("--native-only", action="store_true", help="omit cross-compilation")
    parser.add_argument("--no-opt", action="store_true", help="time unchecked lowering for the tree programs")
    parser.add_argument("--self-builds", type=int, default=0, help="also time this many full self-builds per target")
    parser.add_argument("--programs", action="store_true", help="also execute the word and vector benchmarks")
    parser.add_argument("--json", type=Path)
    args = parser.parse_args()
    if min(args.runs, args.builds) < 1 or args.self_builds < 0:
        parser.error("sample counts must be positive, or zero to omit self-builds")
    if args.cpu not in allowed:
        parser.error(f"CPU {args.cpu} is outside the process affinity mask")
    os.sched_setaffinity(0, {args.cpu})
    args.compiler = args.compiler.resolve()
    os.environ["DISP_ROOT"] = str(ROOT)
    print(f"host {HOST}, CPU {args.cpu}, {args.builds} builds per target, {args.runs} native runs", flush=True)
    with TemporaryDirectory(prefix="disp-bench-") as directory:
        report = dict(host=HOST, no_opt=args.no_opt, affinity=sorted(os.sched_getaffinity(0)),
                      compiler_sha256=hashlib.sha256(args.compiler.read_bytes()).hexdigest(),
                      results=measure(args, Path(directory)))
        if args.programs:
            report["programs"] = programs(args, Path(directory))
    if args.json:
        args.json.write_text(json.dumps(report, indent=2) + "\n")
