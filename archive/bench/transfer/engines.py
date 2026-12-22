#!/usr/bin/env python
"""Measure search work and the two native evaluator routines separately from the main proof trial."""

import argparse
import gzip
import json
import os
import shutil
import struct
import subprocess
from pathlib import Path

import audit
import proof_trials as trial
import replication
import study
from study import HERE, digest, fields, read, require, save

ARCHIVE = HERE / "results/engines.json.gz"
GUIDE = HERE / "results/guide-control.json.gz"
CONTROL = "b5d39f1498a9288fa26252da4cfd924bfcd3448ff099bce05c2ddb0aa0472ffb"
OPTIMIZER = "44c0c3559c5929906c373f42b3fc60050b879b68513602e7240850009babe84b"
HARNESS = HERE / "entries.gdb"
SLOTS = ("sha256_hex", "auto_search_run", "m_steps_env_go")


def layout(image, views):
    # Addresses and immediate fields are specific to the two digest-pinned images.
    def word(offset):
        return struct.unpack_from("<Q", image, offset)[0]

    require(image[:6] == b"\x7fELF\x02\x01" and image[120] == 0xE9, "different entry")
    start = 125 + struct.unpack_from("<i", image, 121)[0]
    data = start + 943
    table = data + word(start + 714)
    dag = data + word(start + 439)
    require(word(start + 684) == views and dag == table + 32 * views, "wrong native slots")
    slots = list(struct.iter_unpack("<4Q", image[table:dag]))
    startup = bytearray(image[start:data])
    for field in (439, 684, 714):
        startup[field : field + 8] = bytes(8)
    return image[125:start], startup, image[data:table], slots, image[dag:]


def same_program(control, compiler):
    require(digest(control) == CONTROL and digest(compiler) == OPTIMIZER, "different optimizer images")
    a, boot, data, slots, dag = layout(control.read_bytes(), 15)
    b, other, extended, native, graph = layout(compiler.read_bytes(), 17)
    require(boot == other and dag == graph, "different startup or program")
    require(slots == native[:15] and extended.startswith(data), "different native tables")
    require(b.startswith(a) and native[15][1] == 0x400000 + 125 + len(a), "different code")
    probes = [native[i][1] for i in (8, 15, 16)]
    require(str(probes) in HARNESS.read_text(), "observer differs from slot addresses")
    print("Identical runtime, first 15 slots and packed program,", len(dag), "program bytes")


def make_control(work, lean, compiler):
    """Change only the builder's list of native views, then repack the unchanged source."""
    require(digest(compiler) == OPTIMIZER, "need the original 17-view optimizer")
    require(not work.is_relative_to(study.ROOT), "use scratch outside the repository")
    work.mkdir(parents=True)
    source = work / "builder-input"
    for name in ("lib", "core", "scripts"):
        shutil.copytree(study.ROOT / name, source / name, ignore=shutil.ignore_patterns("__pycache__"))
    cli = source / "lib/frontend/cli.disp"
    text = cli.read_text()
    line = "let views := if (native) { cli_view_names(pack) } else { [] }"
    require(text.count(line) == 1, "different builder")
    cli.write_text(text.replace(line, line.replace("cli_view_names(pack)", "CLI_SELF_JIT_TARGETS")))

    def build(root, program, target, flags=()):
        subprocess.run(
            [program, "self-build", *flags, "-o", target],
            cwd=root,
            env=dict(os.environ, DISP_ROOT=str(root)),
            check=True,
            timeout=1800,
        )
        target.chmod(0o755)

    builder = work / "builder"
    control = work / "control"
    build(source, lean, builder)
    build(study.ROOT, builder, control, ["--with-optimizer"])
    same_program(control, compiler)
    print("Verified 15-view control", control)


def prepare(source, output, control=None):
    original = source / "extended"
    frozen = study.verify(original)
    fitted = read(original / "fit.json")
    report = audit.audit(read(original / "proofs/results.json"))
    require(report["freeze"] == frozen and report["suite"] == "proofs", "wrong original run")
    guide = trial.validate_fit(fitted, frozen)
    require(frozen["version"]["compiler"] == OPTIMIZER, "different optimized compiler")
    output.mkdir(parents=True)
    for label in ("regular", "native") if control else ("native",):
        dest = output / label
        dest.mkdir()
        compiler = control if label == "regular" else original / "disp"
        require(digest(compiler) == (CONTROL if label == "regular" else OPTIMIZER), "different compiler")
        shutil.copy2(compiler, dest / "disp")
        trial.restore(dest / "guided", fitted, frozen)
    if control:
        same_program(control, original / "disp")
    return report, guide


def counters(folder, case, method, where):
    out = folder / method
    require(digest(where / "disp") == OPTIMIZER, "profile addresses apply only to the measured build")
    command = [
        "gdb",
        "-nx",
        "-q",
        "-batch",
        "-x",
        HARNESS,
        "--args",
        where / "disp",
        "opt",
        "--recursive",
        "--derive",
        f"--state-dir={where / 'guided'}",
        f"--time-ms={study.LIMIT_MS}",
        f"--target={HERE / 'proofs' / case.name}.disp:{case.name}",
        "--fuel=1",
        f"--proof-strategy={method}",
        f"--out={out}",
    ]
    stdout, _, elapsed = study.invoke(command, 1200)
    lines = stdout.decode().splitlines()
    require(any("exited normally" in s for s in lines), "incomplete monitored build")
    row = fields(next(s for s in lines if s.startswith("program=")))
    for key, value in row.items():
        if key in trial.NUMERIC or key.endswith("_ns"):
            row[key] = int(value)
    counts = list(map(int, next(s for s in lines if s.startswith("CALLS ")).split()[1:]))
    return dict(row, elapsed_ns=elapsed, elf=digest(out), counters=dict(zip(SLOTS, counts, strict=True)))


def profile(source, output):
    report, guide = prepare(source, output)
    for i, c in enumerate(trial.subjects()):
        dest = output / c.name
        dest.mkdir()
        order = ("auto", "full") if i % 2 == 0 else ("full", "auto")
        pair = {method: counters(dest, c, method, output / "native") for method in order}
        save(dest / "observations.json", pair)
        trial.check_pair(pair, report["cases"][c.name]["builds"]["learned"], guide)
        print(c.name, *(pair[m]["counters"] for m in ("full", "auto")), flush=True)


def compare(source, output, control, cpu):
    report, _ = prepare(source, output, control)
    os.sched_setaffinity(0, {cpu})
    save(output / "core.json", cpu)
    cases = trial.subjects()
    runs = {}
    for r in range(trial.ROUNDS):
        for i, c in enumerate(cases if r % 2 == 0 else reversed(cases)):
            dest = output / c.name
            dest.mkdir(exist_ok=True)
            order = ["native", "regular"] if i % 2 == 0 else ["regular", "native"]
            pair = {"order": order}
            for variant in order:
                pair[variant] = trial.compile_one(output / variant, c, "full", dest / variant)
            runs.setdefault(c.name, []).append(pair)
            save(dest / "pairs.json", runs[c.name])
            check_pair(pair, report["cases"][c.name]["builds"]["learned"])
            print(r + 1, c.name, *(pair[k]["proof_ns"] for k in ("regular", "native")), flush=True)


def check_pair(pair, base):
    fast, slow = pair["native"], pair["regular"]
    trial.check_pair({"auto": fast, "full": slow}, base, "-")
    require(
        all(fast[k] == slow[k] for k in ("proof_ops", "proof_method", "restored", "fallbacks")),
        "changed prover",
    )


def collect(directory):
    profiles = directory / "profile"
    timings = directory / "timings"
    return {
        "harness": digest(HARNESS),
        "cpu": read(timings / "core.json"),
        "control": digest(timings / "regular/disp"),
        "compiler": digest(timings / "native/disp"),
        "driver": digest(profiles / "native/disp"),
        "counts": {c.name: read(profiles / c.name / "observations.json") for c in trial.subjects()},
        "times": {c.name: read(timings / c.name / "pairs.json") for c in trial.subjects()},
    }


def check(data, reference):
    require(data["harness"] == digest(HARNESS), "changed profiler")
    require(
        data["control"] == CONTROL and data["compiler"] == data["driver"] == OPTIMIZER,
        "wrong optimizer control",
    )
    trial.check(reference)
    report = reference["native"]
    guide = trial.validate_fit(reference["fit"], report["freeze"])
    require(report["freeze"]["version"]["compiler"] == OPTIMIZER, "different guided run")
    require(set(data["counts"]) == set(data["times"]) == set(report["cases"]), "omitted program")
    summary = {}
    for i, c in enumerate(trial.subjects()):
        name = c.name
        base = report["cases"][name]["builds"]["learned"]
        pair = data["counts"][name]
        trial.check_pair(pair, base, guide)
        for m in ("auto", "full"):
            for k in ("restored", "fallbacks", "proof_ops", "proof_method"):
                require(pair[m][k] == reference["runs"][name][0][m][k], "different profile decision")
            values = pair[m]["counters"]
            require(set(values) == set(SLOTS), "missing counter")
            require(values["sha256_hex"] > 0 and min(values.values()) >= 0, "bad counters")
        runs = data["times"][name]
        require(len(runs) == trial.ROUNDS, "missing native pair")
        for r, item in enumerate(runs):
            expected = ["native", "regular"] if (i + r) % 2 == 0 else ["regular", "native"]
            require(item["order"] == expected, "different native run order")
            check_pair(item, base)
        mapped = [{"auto": item["native"], "full": item["regular"]} for item in runs]
        summary[name] = {
            "calls": {k: [pair[m]["counters"][k] for m in ("full", "auto")] for k in SLOTS},
            **{k: trial.metric(mapped, k) for k in trial.METRICS},
        }
    return summary


def archive(path=ARCHIVE):
    with gzip.open(path, "rt") as stream:
        return json.load(stream)


def describe(results):
    for name, s in results.items():
        print(
            name,
            *s["calls"].values(),
            *(round(s[k]["ratio"], 2) if s[k]["ratio"] else "-" for k in trial.METRICS),
        )
    for slot in SLOTS:
        full, auto = (sum(s["calls"][slot][i] for s in results.values()) for i in (0, 1))
        print(slot, "full", full, "auto", auto)
    for metric in trial.METRICS:
        print(
            metric,
            sum(s[metric]["win"] for s in results.values()),
            "wins",
            sum(s[metric]["loss"] for s in results.values()),
            "losses",
        )


def guide_control(source, dest, control, cpu):
    """Repeat the *same* paired guide trial without the two native proof routines."""
    report, guide = prepare(source, dest, control)
    where = dest / "regular"
    fitted = read(source / "extended/fit.json")
    pairs = trial.paired(where, report, fitted, cpu)
    require(digest(where / "disp") == CONTROL, "changed control compiler")
    return {"compiler": CONTROL, "cpu": cpu, "guide": guide, "runs": pairs}


def check_control(data, reference):
    original = trial.check(reference)
    native = reference["native"]["freeze"]
    require(data["compiler"] == CONTROL and native["version"]["compiler"] == OPTIMIZER, "wrong proof engine")
    require(data["guide"] == trial.validate_fit(reference["fit"], native), "different guide")
    require(type(data["cpu"]) is int and data["cpu"] >= 0, "invalid core")
    result = trial.check(dict(reference, runs=data["runs"]))
    for name, row in result.items():
        require(
            all(row[k] == original[name][k] for k in ("restored", "fallbacks", "ops", "full_ops", "method")),
            "proof choice changed with engine",
        )
        for current, old in zip(data["runs"][name], reference["runs"][name], strict=True):
            for m in ("auto", "full"):
                require(
                    current[m]["elapsed_ns"] != old[m]["elapsed_ns"]
                    or current[m]["proof_ns"] != old[m]["proof_ns"],
                    "reused native timing",
                )
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    group = parser.add_mutually_exclusive_group()
    for name in ("profile", "compare", "pack", "archive", "make-control", "guide"):
        group.add_argument("--" + name, type=Path)
    parser.add_argument("--study", type=Path)
    parser.add_argument("--save", type=Path)
    parser.add_argument("--lean", type=Path)
    parser.add_argument("--optimizer", type=Path)
    parser.add_argument("--control", type=Path)
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    args = parser.parse_args()
    if args.guide:
        if not (args.study and args.control and args.save):
            parser.error("--guide requires --study, --control and --save")
        data = guide_control(args.study.resolve(), args.guide.resolve(), args.control.resolve(), args.cpu)
        result = check_control(data, trial.collect(args.study.resolve()))
        for key in trial.METRICS:
            print(key, trial.scores(result, key))
        with args.save.open("xb") as stream:
            stream.write(replication.compress(data))
        require(archive(args.save) == data, "different archive")
        return
    if args.save and not args.pack:
        parser.error("--save requires --pack")
    if args.make_control:
        if not (args.lean and args.optimizer):
            parser.error("--make-control requires --lean and --optimizer")
        make_control(args.make_control.resolve(), args.lean.resolve(), args.optimizer.resolve())
    elif args.profile or args.compare:
        if not args.study:
            parser.error("--study requires the proof trial directory")
        if args.profile:
            profile(args.study.resolve(), args.profile.resolve() / "profile")
        else:
            if not args.control:
                parser.error("--compare requires --control")
            compare(
                args.study.resolve(), args.compare.resolve() / "timings", args.control.resolve(), args.cpu
            )
    else:
        data = collect(args.pack.resolve()) if args.pack else archive(args.archive or ARCHIVE)
        reference = trial.collect(args.study.resolve()) if args.study else trial.archive()
        describe(check(data, reference))
        if args.save:
            with args.save.open("xb") as stream:
                stream.write(replication.compress(data))
            require(archive(args.save) == data, "saved data changed")


if __name__ == "__main__":
    main()
