"""Build freestanding programs, check complete stdout, optionally time pinned controls."""

import argparse
import hashlib
import itertools
import json
import os
import random
import shutil
import statistics
import struct
import subprocess
import tempfile
import time
from concurrent.futures import ThreadPoolExecutor
from contextlib import ExitStack
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
GAMES = json.loads((HERE / "games.json").read_text())
THREADS = str(len(os.sched_getaffinity(0)))
ENV = {"OMP_DYNAMIC": "FALSE", "OMP_NUM_THREADS": THREADS, "RAYON_NUM_THREADS": THREADS, "LANG": "C"}
FASTA = {GAMES["fasta"][size]: digest for size, digest in GAMES["fasta"]["stdout"].items()}
FASTA[5000000] = "97197f5957a12f8a859ba7edff6d97994daa18afacd77db21fa68c6f2e447e38"


def digest(stream):
    stream.seek(0)
    return hashlib.file_digest(stream, "sha256").hexdigest()


def compile_program(compiler, source, target, *flags, error=None):
    start = time.monotonic()
    p = subprocess.run(
        [compiler, "build", "--mode=staged", source, f"--out={target}", *flags],
        cwd=target.parent,
        env={"DISP_ROOT": str(ROOT), "PATH": ""},
        capture_output=True,
        check=False,
        timeout=180,
    )
    if error is not None:
        if p.returncode == 0 or error not in p.stderr or target.exists():
            raise AssertionError(f"expected failure {error!r} from {source.name}: {p}")
        return
    if p.returncode != 0:
        raise ValueError(f"{source.name}: {p.stderr.decode(errors='replace')}")
    data = target.read_bytes()
    # EXEC, x86-64, exactly one RX PT_LOAD, with the entry in its file-backed bytes.
    if (
        data[:6] != b"\x7fELF\x02\x01"
        or struct.unpack_from("<HH", data, 16) != (2, 62)
        or struct.unpack_from("<HH", data, 54) != (56, 1)
        or struct.unpack_from("<II", data, 64) != (1, 5)
        or struct.unpack_from("<QQ", data, 24) != (0x400078, 64)
        or struct.unpack_from("<Q", data, 96)[0] != len(data)
        or len(data) <= 120
    ):
        raise ValueError(f"{target.name} is not a standalone Disp ELF")
    print(f"built {target.name:18} {len(data):6} B  {time.monotonic() - start:.2f}s", flush=True)


def compile_all(compiler, folder, names, jobs):
    def build(name):
        compile_program(compiler, HERE / f"{name}.disp", folder / name)

    with ThreadPoolExecutor(jobs) as pool:
        list(pool.map(build, names))


def memory_file():
    return os.fdopen(os.memfd_create("games"), "w+b")


def invoke(program, language, arg, source, dest, expected):
    cmd = [program]
    if language == "c" and program.name == "fannkuchredux":
        cmd += ["-t", THREADS]
    if arg is not None:
        cmd.append(str(arg))
    source.seek(0)
    start = time.perf_counter_ns()
    p = subprocess.run(
        cmd,
        cwd=program.parent,
        env=ENV,
        stdin=source,
        stdout=dest,
        stderr=subprocess.PIPE,
        check=False,
        timeout=120,
    )
    ns = time.perf_counter_ns() - start
    if p.returncode:
        raise RuntimeError(f"{cmd} exited {p.returncode}: {p.stderr[:200]!r}")
    actual = digest(dest)
    if actual != expected:
        raise ValueError(f"{cmd} stdout SHA-256 {actual}, expected {expected}")
    return ns


def prepare_inputs(folder, sizes):
    for n in sorted(sizes):
        with open(os.devnull, "rb") as source, (folder / f"input{n}").open("w+b") as dest:
            invoke(folder / "fasta", "disp", n, source, dest, FASTA[n])


def compare(programs, name, size, source, rounds, rng):
    # Verify all three first. Balance ordering within each group of six blocks.
    spec = GAMES[name]

    def sample(language):
        with memory_file() as dest:
            return invoke(programs[language] / name, language, spec[size], source, dest, spec["stdout"][size])

    for language in programs:
        sample(language)
    blocks = []
    for _ in range(rounds // 6):
        orders = list(itertools.permutations(programs))
        rng.shuffle(orders)
        for order in orders:
            blocks.append({lang: sample(lang) for lang in order})
    return blocks


def run(args, folder):
    names = args.only or list(GAMES)
    sizes = ["small", "full"] if args.full else ["small"]
    inputs = {GAMES[name]["stdin"][size] for name in names if "stdin" in GAMES[name] for size in sizes}
    compile_all(
        args.compiler.resolve(), folder, sorted(set(names) | ({"fasta"} if inputs else set())), args.jobs
    )
    prepare_inputs(folder, inputs)
    programs = {"disp": folder}
    report = {
        "cpu": next(
            line.split(":")[1].strip()
            for line in Path("/proc/cpuinfo").read_text().splitlines()
            if line.startswith("model name")
        ),
        "cpus": int(THREADS),
        "rounds": args.rounds,
        "stdout": "memfd",
        "measurements_ns": {},
    }
    if args.controls:
        programs.update({lang: args.controls.resolve() / lang for lang in ("c", "rust")})
        report["versions"] = json.loads((args.controls / "versions.json").read_text())
    rng = random.Random(731)
    for size, name in itertools.product(sizes, names):
        n = GAMES[name].get("stdin", {}).get(size)
        modes = ["file", "memfd"] if n and size == "full" and args.rounds else ["file"]
        for mode in modes:
            label = f"{name}/{mode}" if n else name
            with ExitStack() as stack:
                source = stack.enter_context(open(folder / f"input{n}" if n else os.devnull, "rb"))
                if mode == "memfd":
                    buf = stack.enter_context(memory_file())
                    shutil.copyfileobj(source, buf, 1 << 20)
                    source = buf
                blocks = compare(programs, name, size, source, args.rounds if size == "full" else 0, rng)
            msg = f"{label:20} {size} stdout OK"
            if blocks:
                report["measurements_ns"][label] = blocks
                medians = {k: statistics.median(b[k] for b in blocks) / 1e6 for k in programs}
                msg += "  " + "  ".join(f"{k} {v:.2f} ms" for k, v in medians.items())
                msg += f"  faster control / Disp {min(medians['c'], medians['rust']) / medians['disp']:.2f}x"
            print(msg, flush=True)
    if args.json:
        args.json.write_text(json.dumps(report, indent=2) + "\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path, help="native Disp compiler")
    parser.add_argument("--jobs", type=int, default=2, help="concurrent builds (measurements always serial)")
    parser.add_argument("--only", nargs="+", choices=list(GAMES))
    parser.add_argument("--full", action="store_true", help="also verify performance-size outputs")
    parser.add_argument("--controls", type=Path, help="directory produced by controls.py")
    parser.add_argument("--rounds", type=int, default=0, help="balanced full-size comparison, multiple of 6")
    parser.add_argument("--json", type=Path, help="raw times for each process in execution order")
    opts = parser.parse_args()
    if opts.rounds and (not opts.controls or not opts.full or opts.rounds < 0 or opts.rounds % 6):
        parser.error("timing needs --controls, --full and a positive multiple of 6 rounds")
    with tempfile.TemporaryDirectory(prefix="games-") as tmp:
        run(opts, Path(tmp))
