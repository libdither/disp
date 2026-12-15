#!/usr/bin/env python
"""Freeze, compile and time a structural transfer experiment. Run under scripts/capped.sh."""

import argparse
import importlib.util
import json
import os
import random
import shutil
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor
from hashlib import sha256
from pathlib import Path
from statistics import median
from time import perf_counter_ns

sys.dont_write_bytecode = True
HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
TRAIN = ("quote:quote", "punctuate:annotate", "echo:echo")
VALIDATION = ("skip:nonzero_back", "frame:framed", "label:tagged")
MODES = {"plain": 0, "cold": 1, "learned": 1, "four": 4, "full": 512}
LIMIT_MS = 600_000
PAIRS = 15
SEED = 61803


def digest(path):
    return sha256(path.read_bytes()).hexdigest()


def save(path, data):
    path.write_text(json.dumps(data, sort_keys=True, indent=2) + "\n")


def read(path):
    return json.loads(path.read_text())


def require(condition, message):
    if not condition:
        raise ValueError(message)


def invoke(command, timeout, data=b""):
    start = perf_counter_ns()
    run = subprocess.run(
        command,
        check=False,
        input=data,
        capture_output=True,
        timeout=timeout,
        cwd=ROOT,
        env=dict(os.environ, DISP_ROOT=str(ROOT)),
    )
    elapsed = perf_counter_ns() - start
    if run.returncode:
        raise RuntimeError(
            f"{Path(command[0]).name} exited {run.returncode} {run.stderr.decode(errors='replace')[-700:]}"
        )
    return run.stdout, run.stderr, elapsed


def fields(line):
    return dict(word.split("=", 1) for word in line.split() if "=" in word)


def version(directory):
    key = invoke([ROOT / "scripts/compiler-key.sh"], 60)[0].decode().strip()
    return {
        "compiler": digest(directory / "disp"),
        "inputs": key,
        "runner": digest(Path(__file__)),
        "protocol": digest(HERE / "PROTOCOL.md"),
        "training": {
            str(p.relative_to(HERE)): digest(p)
            for part in ("train", "validate")
            for p in (HERE / part).glob("*.disp")
        },
    }


def optimize(directory, store, args):
    cmd = [
        directory / "disp",
        "opt",
        "--recursive",
        "--derive",
        f"--state-dir={store}",
        f"--time-ms={LIMIT_MS}",
        *args,
    ]
    out, _, elapsed = invoke(cmd, LIMIT_MS // 1000 + 180)
    return out.decode().strip().splitlines(), elapsed


def freeze(directory, compiler):
    directory.mkdir(parents=True, exist_ok=False)
    shutil.copy2(compiler, directory / "disp")
    version0 = version(directory)
    options = []
    for kind, folder, specs in (("train", "train", TRAIN), ("validation", "validate", VALIDATION)):
        for spec in specs:
            stem, entry = spec.split(":")
            options.append(f"--{kind}-target={HERE / folder / stem}.disp:{entry}")
    store = directory / "store"
    lines, elapsed = optimize(directory, store, options)
    reload, _ = optimize(directory, store, ["--info"])
    require(reload == [lines[-1]], "store did not survive reload")
    examples = [dict(fields(line), phase=line.split()[0]) for line in lines[:-1]]
    require(len({row["program"] for row in examples}) == len(TRAIN) + len(VALIDATION), "duplicate example")
    require(version(directory) == version0, "inputs changed during training")
    result = {
        "version": version0,
        "examples": examples,
        "active": fields(lines[-1]),
        "train_ns": elapsed,
        "objects": {f.name: digest(f) for f in store.iterdir() if f.is_file()},
    }
    save(directory / "freeze.json", result)
    print(*lines, sep="\n")
    print(f"Training took {elapsed / 1e9:.2f} s")


def verify(directory):
    frozen = read(directory / "freeze.json")
    require(frozen["version"] == version(directory), "frozen compiler, training or protocol changed")
    files = {f.name: digest(f) for f in (directory / "store").iterdir() if f.is_file()}
    require(files == frozen["objects"], "frozen state changed")
    return frozen


def load_suite(name):
    source = HERE / name / "cases.py"
    spec = importlib.util.spec_from_file_location("cases", source)
    suite = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(suite)
    return suite.cases()


def paths(name, cases):
    return {
        str(path.relative_to(HERE)): digest(path)
        for path in [
            HERE / name / "cases.py",
            HERE / "trees.py",
            *(HERE / name / f"{case.name}.disp" for case in cases),
        ]
    }


def check_specs(directory, name, cases):
    # Independently interpret the checked sources on small values, before optimization.
    from trees import literal

    files = []
    checks = directory / "checks" / name
    checks.mkdir(parents=True, exist_ok=True)
    for case in cases:
        source = HERE / name / f"{case.name}.disp"
        program = [f'open use "{ROOT}/lib/surface.disp"', f'open use "{source}"']
        for args, expected in case.checks:
            inputs = ", ".join(map(literal, args))
            program.append(f"test {case.name}({inputs}) = {literal(expected)}")
        example = checks / f"{case.name}.test.disp"
        example.write_text("\n".join(program) + "\n")
        files.append(example)
    run = subprocess.run(
        [directory / "disp", "test", "--profile", *files],
        cwd=ROOT,
        text=True,
        check=False,
        capture_output=True,
        env=dict(os.environ, DISP_ROOT=str(ROOT)),
        timeout=1200,
    )
    print(run.stdout, end="")
    times = []
    for line in run.stderr.splitlines():
        if line.startswith("test_ns "):
            src, i, start, end = line[8:].rsplit(" ", 3)
            times.append(((int(end) - int(start)) / 1e6, Path(src).name, i))
        else:
            print(line)
    for ms, file, i in sorted(times, reverse=True)[:5]:
        print(f"{file} test {i} took {ms:.1f} ms")
    require(
        not run.returncode and len(times) == sum(len(case.checks) for case in cases),
        "source interpretation or check failed",
    )


def compile_one(directory, name, case, mode, frozen):
    path = directory / name / case.name / mode
    record = path / "build.json"
    if record.exists():
        result = read(record)
        require("error" in result or digest(path / "run") == result["elf"], "stored executable changed")
        return result
    path.mkdir(parents=True, exist_ok=True)
    store = path / "state"
    if mode == "learned":
        shutil.copytree(directory / "store", store, dirs_exist_ok=True)
    target = HERE / name / f"{case.name}.disp"
    try:
        lines, elapsed = optimize(
            directory,
            store,
            [f"--target={target}:{case.name}", f"--fuel={MODES[mode]}", f"--out={path / 'run'}"],
        )
        stats = fields(lines[-1])
        require(
            stats["state"] == (frozen["active"]["equations"] if mode == "learned" else "-"),
            "state mismatch",
        )
        require(stats["program"] not in {r["program"] for r in frozen["examples"]}, "reused example")
        for field in (
            "attempts",
            "valid",
            "refused",
            "sites",
            "prepare_ns",
            "search_ns",
            "proof_ns",
            "emit_ns",
            "builtin",
        ):
            stats[field] = int(stats[field])
        require(stats["attempts"] <= stats["sites"] * MODES[mode], "budget exceeded")
        require(stats["proof_ns"] <= stats["search_ns"], "invalid proof timer")
        result = dict(stats, elapsed_ns=elapsed, elf=digest(path / "run"))
        print(
            f"{case.name:18} {mode:7} {stats['law']:25} {stats['attempts']:4} trials "
            f"{stats['search_ns'] / 1e9:7.2f} s search, {elapsed / 1e9:7.2f} s total",
            flush=True,
        )
    except (ValueError, RuntimeError, subprocess.TimeoutExpired) as error:
        result = {"error": str(error).replace(str(directory), "<run>").replace(str(ROOT), "<repo>")}
        print(case.name, mode, result, flush=True)
    save(record, result)
    return result


def build(directory, name, cases, workers):
    frozen = verify(directory)
    folder = directory / name
    folder.mkdir(exist_ok=True)
    sources = paths(name, cases)
    manifest = folder / "inputs.json"
    if manifest.exists():
        require(sources == read(manifest), "test sources changed after compilation began")
    else:
        save(manifest, sources)
    jobs = [(case, mode) for case in cases for mode in MODES]
    random.Random(SEED).shuffle(jobs)
    with ThreadPoolExecutor(max_workers=workers) as pool:
        list(pool.map(lambda job: compile_one(directory, name, *job, frozen), jobs))
    verify(directory)
    require(sources == paths(name, cases), "suite changed while compiling")


def execute(exe, payload, expected, instrumented):
    command = [exe, "--cycles"] if instrumented else [exe]
    out, _, elapsed = invoke(command, 45, payload)
    if instrumented:
        ticks, sep, out = out.partition(b"\n")
        require(sep and ticks.isdigit() and int(ticks) > 0, "invalid timer output")
        elapsed = int(ticks)
    if out != expected:
        index = next(
            (i for i, (a, b) in enumerate(zip(out, expected)) if a != b), min(len(out), len(expected))
        )
        raise ValueError(f"{exe.parent.name} mismatch at byte {index}, lengths {len(out)}/{len(expected)}")
    return elapsed


def compare(runs, reference):
    before, after = runs[reference], runs["learned"]
    ratios = [x / y for x, y in zip(before, after, strict=True)]
    wins = sum(r > 1 for r in ratios)
    ratio = median(ratios)
    return {"ratio": round(ratio, 5), "faster": wins, "win": ratio >= 1.20 and wins * 5 >= 4 * len(ratios)}


def run_case(folder, case, builds):
    from trees import encode

    require(all("error" not in b for b in builds.values()), "incomplete compilation")
    require(len({b["program"] for b in builds.values()}) == 1, "different base programs")
    require(builds["plain"]["graph"] == builds["plain"]["program"], "incorrect baseline")
    require(builds["cold"]["sites"] == builds["learned"]["sites"], "site count changed")
    images = {}
    aliases = {}
    for mode in MODES:
        exe = folder / mode / "run"
        item = builds[mode]
        require(digest(exe) == item["elf"], "executable changed")
        # Equal graphs have the same source handle, emitter and runner.
        alias = images.setdefault(item["graph"], mode)
        require(item["elf"] == builds[alias]["elf"], "non-deterministic emission")
        aliases[mode] = alias
    modes = list(images.values())
    for args, expected in case.checks:
        payload, want = b"".join(map(encode, args)), encode(expected)
        for mode in modes:
            for instrumented in (False, True):
                execute(folder / mode / "run", payload, want, instrumented)
    results = {}
    rng = random.Random(f"{SEED}/{case.name}")
    for size, args, expected in case.workloads:
        payload, want = b"".join(map(encode, args)), encode(expected)
        sample = {
            "input_bytes": len(payload),
            "output_bytes": len(want),
            "input_hash": sha256(payload).hexdigest(),
            "output_hash": sha256(want).hexdigest(),
        }
        for metric in ("ticks", "wall_ns"):
            series = {mode: [] for mode in modes}
            for pair in range(PAIRS):
                if pair % 2 == 0:
                    rng.shuffle(modes)
                else:
                    modes.reverse()
                for mode in modes:
                    value = execute(folder / mode / "run", payload, want, metric == "ticks")
                    series[mode].append(value)
            all_runs = {mode: series[aliases[mode]] for mode in MODES}
            sample[metric] = {
                "raw": series,
                "comparison": {m: compare(all_runs, m) for m in MODES if m != "learned"},
            }
        results[str(size)] = sample
    return {
        "aliases": aliases,
        "samples": results,
        "large": str(case.workloads[-1][0]),
        "checks": len(case.checks),
        "binaries": len(modes),
    }


def measure(directory, name, cases, cpu):
    frozen = verify(directory)
    folder = directory / name
    sources = read(folder / "inputs.json")
    require(sources == paths(name, cases), "benchmark inputs changed")
    os.sched_setaffinity(0, [cpu])
    model = next(
        s.split(":", 1)[1].strip()
        for s in Path("/proc/cpuinfo").read_text().splitlines()
        if s.startswith("model name")
    )
    report = {
        "suite": name,
        "freeze": frozen,
        "cpu": model,
        "affinity": cpu,
        "pairs": PAIRS,
        "seed": SEED,
        "sources": sources,
        "limits": MODES,
        "timeout_ms": LIMIT_MS,
        "cases": {},
    }
    seen = {row["program"] for row in frozen["examples"]}
    for other in directory.glob("*/results.json"):
        if other.parent != folder:
            seen.update(
                row["builds"]["plain"]["program"]
                for row in read(other)["cases"].values()
                if "program" in row["builds"]["plain"]
            )
    for case in cases:
        path = folder / case.name
        builds = {m: read(path / m / "build.json") for m in MODES}
        result = {"group": case.group, "description": case.description, "builds": builds}
        try:
            identity = builds["plain"].get("program")
            require(identity and identity not in seen, "duplicate or missing program")
            seen.add(identity)
            result.update(run_case(path, case, builds))
        except (ValueError, RuntimeError, subprocess.TimeoutExpired) as error:
            result["error"] = str(error).replace(str(directory), "<run>").replace(str(ROOT), "<repo>")
        report["cases"][case.name] = result
        print(case.name, result.get("error") or outcome(result), flush=True)
        save(folder / "partial.json", report)
    verify(directory)
    require(sources == paths(name, cases), "benchmark inputs changed while measuring")
    (folder / "partial.json").replace(folder / "results.json")
    summary(report)


def outcome(row):
    if "error" in row:
        return row["error"]
    data = row["samples"][row["large"]]
    ticks = data["ticks"]["comparison"]
    wall = data["wall_ns"]["comparison"]
    return (
        f"vs compiler {ticks['plain']['ratio']:.2f}x, fresh {ticks['cold']['ratio']:.2f}x, "
        f"four {ticks['four']['ratio']:.2f}x, full {ticks['full']['ratio']:.2f}x, "
        f"wall vs compiler {wall['plain']['ratio']:.2f}x"
    )


def summary(report):
    groups = {}
    for name, row in report["cases"].items():
        totals = groups.setdefault(row["group"], [0, 0, 0])
        totals[2] += 1
        print(f"{name:20} {outcome(row)}")
        if "error" not in row:
            ticks = row["samples"][row["large"]]["ticks"]["comparison"]
            totals[0] += ticks["plain"]["win"]
            totals[1] += ticks["plain"]["win"] and ticks["cold"]["win"]
    for group, (baseline, causal, total) in groups.items():
        print(f"{group:18} compiler {baseline}/{total}, equal-budget transfer {causal}/{total}")
    passed = sum(n >= 2 for _, n, _ in groups.values()) >= 2
    print("Transfer threshold", "met" if passed else "missed")


def main():
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("action", choices=["freeze", "check", "build", "measure", "summary"])
    cli.add_argument("directory", type=Path)
    cli.add_argument("--compiler", type=Path, help="packed optimizer to freeze")
    cli.add_argument("--suite", choices=["holdout", "confirmation", "dev"], default="holdout")
    cli.add_argument("--jobs", type=int, default=1, help="parallel compiler processes, never timers")
    cli.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    args = cli.parse_args()
    directory = args.directory.resolve()
    if args.action == "freeze":
        if not args.compiler:
            cli.error("freeze requires --compiler")
        freeze(directory, args.compiler.resolve())
    elif args.action == "summary":
        summary(read(directory if directory.is_file() else directory / args.suite / "results.json"))
    else:
        cases = load_suite(args.suite)
        require(len({c.name for c in cases}) == len(cases), "duplicate case name")
        if args.action == "check":
            check_specs(directory, args.suite, cases)
        elif args.action == "build":
            build(directory, args.suite, cases, args.jobs)
        else:
            measure(directory, args.suite, cases, args.cpu)


if __name__ == "__main__":
    main()
