#!/usr/bin/env python
"""Export installed kernel proofs, then check them against the source in an independent process."""

import argparse
import base64
import os
import shutil
import subprocess
from pathlib import Path
from time import monotonic

import audit
import chain_trials
import frozen
import replication
import study
from study import HERE, ROOT, digest, fields, require
from trees import encode

ARCHIVE = HERE / "results/witnesses.json.gz"
PROOFS = "70dcc902f791b22c0d9e6be71be106e7bceb024f8ae846d840f6313c2e23a697"
OBSERVER = "684a778ccd033622f289cb3db73696ff9c83459532b5a39432568435ef10f1e7"
CHECKER = "2a2a18457ac7a713bd7be3c47eb858470f1643fcf2045f2f9255497a60922475"


def copy_source(source, entry, version="helpers"):
    frozen.compiler_source(source, version)
    directory = source / "bench/transfer"
    directory.mkdir(parents=True)
    shutil.copy2(HERE / entry, directory)


def recorder(source, builder, version="helpers"):
    copy_source(source, "record.disp", version)
    path = source / "lib/flywheel/derive/cli.disp"
    hook = "DerivedCode.write(path, target, evidence, graph) }"
    new = """DerivedCode.write(path, target, evidence, graph) }
		_ <- if (path.is_nil) { IO.pure(t) } else { write_proofs(path, id, code, evidence) }"""
    code = path.read_text()
    require(code.count(hook) == 1, "wrong installation site")
    path.write_text('raw open use raw "../../../bench/transfer/record.disp"\n' + code.replace(hook, new))
    return pack(source, builder, source / "optimizer")


def pack(source, builder, target):
    subprocess.run(
        [builder, "self-build", "--with-optimizer", "-o", target],
        cwd=source,
        env=dict(os.environ, DISP_ROOT=str(source)),
        timeout=1400,
        check=True,
    )
    target.chmod(0o755)
    print(target.name, digest(target), flush=True)
    return target


def build(output, builder):
    require(not output.exists(), "choose a fresh output file")
    # Use the normal compiler packer for its checked native proof interpreter.
    # Its only entry point is the verifier. The packer never gets a target or a proof.
    source = output.parent / "checker-source"
    copy_source(source, "replay.disp")
    (source / "lib/flywheel/meta_standalone.disp").write_text(
        'raw open use raw "../../bench/transfer/replay.disp"\nraw meta_optimizer_main := main\n'
    )
    return pack(source, builder, output)


def spec(name, suite="windows"):
    return f"bench/transfer/{suite}/{name}.disp:{name}"


def run(command, error=None):
    start = monotonic()
    p = subprocess.run(
        command,
        cwd=ROOT,
        env={"PWD": str(ROOT), "DISP_ROOT": str(ROOT), "PATH": "/nonexistent"},
        capture_output=True,
        text=True,
        timeout=900,
        check=False,
    )
    print(Path(command[0]).name, command[1], p.returncode, f"{monotonic() - start:.2f}s", flush=True)
    if error is not None:
        require(
            p.returncode == 1 and p.stderr.strip() == "disp opt: " + error, f"unexpected error {p.stderr}"
        )
        return {}
    require(p.returncode == 0 and not p.stderr, f"unexpected failure {p.stderr}")
    return fields(p.stdout)


def parse(payload, expected):
    """Check framing and correspondence to the measured path, independently of proof validity."""
    header, src, dest, rest = payload.split(b"\n", 3)
    require(
        header == b"disp-proof-1"
        and src.decode() == expected["program"]
        and dest.decode() == expected["graph"],
        "different program pair",
    )
    start = len(payload) - len(rest)
    seen = []
    segments = []
    while start < len(payload):
        pending = 1
        while pending:
            require(start < len(payload) and payload[start] <= 2, "incorrect slot encoding")
            pending += payload[start] - 1
            start += 1
        end = payload.index(255, start)
        seen.append(payload[start:end].decode("ascii"))
        start = end + 1
        count = 0
        while start < len(payload) and payload[start] != 255:
            end = payload.index(255, start)
            segments.append((start, end))
            count += 1
            start = end + 1
        require(count > 0 and start < len(payload), "missing proof")
        start += 1
    require(seen == [law for law in expected["law"].split(",") if law != "-"], "different proof chain")
    require(len(seen) == expected["valid"], "step count changed")
    return segments


def decode(record):
    data = base64.b64decode(record["data"], validate=True)
    require(audit.sha(data) == record["sha256"], "changed proof bytes")
    return data


def check(data, reference, observer=OBSERVER, corpus=PROOFS):
    require(data["recorder"] == observer and data["checker"] == CHECKER, "different proof tools")
    require(set(data["cases"]) == set(reference["cases"]), "missing proof bundle")
    result = {}
    proofs = bytearray()
    for name, item in sorted(data["cases"].items()):
        b = reference["cases"][name]["builds"]["learned"]
        payload = decode(item)
        proofs.extend(payload)
        obligations = parse(payload, b)
        require(item["elf"] == b["elf"], "different executable")
        result[name] = {"bytes": len(payload), "steps": b["valid"], "obligations": len(obligations)}
    require(audit.sha(proofs) == corpus, "different proof corpus")
    return result


def record(program, work, reference, *, suite="windows", observer=OBSERVER, files=None):
    require(digest(program) == observer, "unexpected recorder")
    state = work / "store"
    state.mkdir()
    if files is None:
        files = audit.ledger(reference["freeze"])
    for key, payload in files.items():
        (state / key).write_bytes(payload)
    cases = {}
    for name, row in reference["cases"].items():
        output = work / name
        expected = row["builds"]["learned"]
        result = run(
            [
                program,
                "opt",
                "--recursive",
                "--derive",
                f"--state-dir={state}",
                "--fuel=1",
                f"--target={spec(name, suite)}",
                f"--out={output}",
            ]
        )
        require(
            all(
                str(expected[k]) == result[k]
                for k in (
                    "program",
                    "graph",
                    "law",
                    "feature",
                    "attempts",
                    "rank",
                    "proof_ops",
                    "state",
                    "proof_state",
                )
            ),
            "different search",
        )
        payload = output.with_suffix(".proof").read_bytes()
        parse(payload, expected)
        require(digest(output) == expected["elf"], "observer changed executable")
        cases[name] = {
            "data": base64.b64encode(payload).decode("ascii"),
            "sha256": audit.sha(payload),
            "elf": digest(output),
        }
        print(name, len(payload), "bytes", flush=True)
    require({p.name: p.read_bytes() for p in state.iterdir()} == files, "changed equation history")
    return {"recorder": digest(program), "checker": CHECKER, "cases": cases}


def verify(program, work, reference, data, name=None, *, suite="windows", observer=OBSERVER, corpus=PROOFS):
    require(digest(program) == CHECKER, "unexpected checker")
    checks = check(data, reference, observer, corpus)
    available = chain_trials.subjects(suite) if suite == "windows" else study.load_suite(suite)
    subjects = [case for case in available if name in (None, case.name) and case.name in checks]
    require(subjects, "unknown program")
    examined = verified = runs = 0
    for case in subjects:
        folder = work / case.name
        folder.mkdir(parents=True)
        proof = folder / "steps"
        output = folder / "run"
        item = data["cases"][case.name]
        proof.write_bytes(decode(item))
        row = reference["cases"][case.name]["builds"]["learned"]
        result = run([program, spec(case.name, suite), proof, folder / "scratch", output])
        require(
            result == {"program": row["program"], "graph": row["graph"], "checked": str(row["valid"])},
            "incorrect replay",
        )
        require(digest(output) == row["elf"], "replay changed executable")
        for args, expected in case.checks + [(args, out) for _, args, out in case.workloads]:
            for instrumented in (False, True):
                study.execute(output, b"".join(map(encode, args)), encode(expected), instrumented)
                runs += 1
        verified += checks[case.name]["steps"]
        examined += checks[case.name]["obligations"]
    print(
        f"{len(subjects)} identical executables, {verified} verified steps, "
        f"{examined} declaration proofs and {runs} outputs",
        flush=True,
    )


def attacks(program, root, data, reference, *, suite="windows", subject="deadline", other="priority_job"):
    """Submit a syntactically valid but wrong final proof as well as malformed data."""
    require(digest(program) == CHECKER, "unexpected checker")
    row = reference["cases"][subject]["builds"]["learned"]
    original = decode(data["cases"][subject])
    start, end = parse(original, row)[-1]
    head, source, dest, steps = original.split(b"\n", 3)
    prefix = b"\n".join([head, source, dest, b""])
    law = row["law"].split(",")[0].encode("ascii")
    substituted = steps[steps.index(law) :]
    invalid = "invalid proof data"
    tests = [
        ("version", original[1:], "invalid proof header"),
        ("other", decode(data["cases"][other]), "different source program"),
        ("result", original.replace(dest, b"0" * 64, 1), "different result program"),
        ("slot", prefix + bytes([1, 0]) + substituted, invalid),
        ("key", prefix + steps.replace(law, b"z" * len(law), 1), invalid),
        ("truncated", original[:-1], invalid),
        ("missing", original[:start] + original[end:], invalid),
        ("code", original[:start] + bytes([0]) + original[end:], invalid),
        ("proof", original[:start] + bytes([2]) + original[end:], "invalid worker evidence"),
    ]
    for name, payload, reason in tests:
        directory = root / name
        directory.mkdir(parents=True)
        proof = directory / "steps"
        proof.write_bytes(payload)
        output = directory / "run"
        run([program, spec(subject, suite), proof, directory / "scratch", output], reason)
        require(not output.exists(), "invalid input produced an executable")
        print(name, reason, flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("work", type=Path, help="new directory for this run")
    parser.add_argument("--compiler", type=Path, default=ROOT / "bin/disp")
    parser.add_argument("--windows", type=Path, default=chain_trials.WINDOWS)
    parser.add_argument("--record", action="store_true", help="regenerate all witnesses in a private build")
    parser.add_argument("--case", help="replay one program")
    parser.add_argument("--negative", action="store_true", help="add invalid proof controls")
    args = parser.parse_args()
    reports = chain_trials.archive(args.windows)
    chain_trials.check(reports)
    reference = reports[0]
    if args.case and args.case not in reference["cases"]:
        parser.error("unknown program")
    builder = args.compiler.resolve()
    if builder == (ROOT / "bin/disp").resolve():
        builder = Path(subprocess.check_output([builder, "--compiler-path"], text=True, timeout=1600).strip())
    work = args.work.resolve()
    work.mkdir(parents=True)
    if args.record:
        instrumented = recorder(work / "source", builder)
        data = record(instrumented, work, reference)
        check(data, reference)
        (work / ARCHIVE.name).write_bytes(replication.compress(data))
        if ARCHIVE.exists():
            require(data == chain_trials.archive(ARCHIVE), "saved proofs changed")
    else:
        data = chain_trials.archive(ARCHIVE)
    program = build(work / "replay", builder)
    verify(program, work / "positive", reference, data, args.case)
    if args.negative:
        attacks(program, work / "negative", data, reference)


if __name__ == "__main__":
    main()
