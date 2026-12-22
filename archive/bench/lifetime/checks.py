"""Exercise the public process boundary, including paid failures and restart after refusal."""

import subprocess
from dataclasses import replace
from pathlib import Path
from sys import argv
from tempfile import TemporaryDirectory
from time import monotonic

from episodes import IMAGES, T, chain, development, encode, make
from measure import DEADLINE, check_executable, invoke, require, sha, split_image


def checks(exe, cwd, mode):
    program = [exe, "--native"] if mode == "native" else [exe]
    p = IMAGES["agent"]
    job = development()[0]
    empty = (T, T)
    simple = replace(job, private=encode(chain([empty])), sizes=(0,))
    count = 0

    def reject(request, state, last=None):
        nonlocal count
        child = subprocess.run(
            program,
            input=request + state,
            cwd=cwd,
            env={},
            capture_output=True,
            timeout=DEADLINE[mode],
            check=True,
        )
        header, sep, after = child.stdout.partition(b"\n")
        require(
            not child.stderr and sep and after == state and header.split()[-1] == b"invalid",
            f"expected refusal preserving state, got {child.stdout[:120]}",
        )
        if mode == "reference" and last:
            require(header.split()[-2].startswith(last + b"="), f"unexpected failure stage {header!r}")
        count += 1

    reject(bytes.fromhex("0200020000"), b"\0")
    reject(b"\2" + job.public + encode(chain([T])), p)
    reject(b"\2" + job.public + encode(T), p)
    for state in (b"", b"\0\0", b"\1", b"\3", b"\1\1\1\0", b"\1" * 96 + b"\0"):
        reject(simple.packet, state, b"load")
    reject(b"\2" + job.public + encode(chain([empty] * 33)), b"\0", b"run")

    # The same public input, different private data and use counts. Only service cost may change.
    a = invoke(exe, mode, cwd, job, p)
    b = invoke(exe, mode, cwd, replace(simple, private=encode(chain([empty] * 2)), sizes=(0, 0)), p)
    q = bytes.fromhex(a["state"])
    require(q != p and a["state"] == b["state"] and a["action"] == b["action"], "private input leak")
    if mode == "reference":
        require(
            a["steps"][:3] + a["steps"][-2:] == b["steps"][:3] + b["steps"][-2:],
            "unexpected non-service work",
        )

    # A wrong expected result on a later use must prevent the second update.
    later = development()[1]
    wrong = (T, chain([T]))
    reject(b"\2" + later.public + encode(chain([empty, wrong])), q, b"run")
    c = invoke(exe, mode, cwd, later, q)
    require(c["state"] != a["state"], "failed recovery")

    # Two practices agree about the current key but disagree on the other key.
    # Only the updater differs until a third practice uses it. Then a fresh answer differs.
    shared = make("common-practice", "test", False, False, (True, True), practice=True)
    branch = invoke(exe, mode, cwd, shared, q)
    r1, r2 = (bytes.fromhex(x["state"]) for x in (c, branch))
    require(c["action"] == branch["action"] and r1 != r2, "second decision")
    require(split_image(r1)[:4] == split_image(r2)[:4], "unrelated definitions changed")
    third = make("third-practice", "test", False, False, (False, True), practice=True)
    next_rows = [invoke(exe, mode, cwd, third, image) for image in (r1, r2)]
    require(next_rows[0]["action"] == next_rows[1]["action"], "updater affected current service")
    unseen = development()[2]
    last = [invoke(exe, mode, cwd, unseen, bytes.fromhex(x["state"])) for x in next_rows]
    require([x["action"] for x in last] == ["right", "left"], "updater never affected later service")
    rows = [a, b, c, branch, *next_rows, *last]
    print(mode, count, "refusals and", len(rows), "accepted requests")
    return [(x["action"], x["state"]) for x in rows]


def compare_meters(exe, standard, cwd):
    """Require identical receipts, including all phase costs, on ordinary and refused jobs."""
    require(
        sha(standard.read_bytes()) == "b561df13939b06d2afc74a8e9710d7709974b98d35f6c42ea3a43660bbfc95cb",
        "unexpected Evaluator.machine control",
    )
    jobs = development()
    image = IMAGES["agent"]

    def compare(job, state):
        def run(program):
            process = subprocess.run(
                [program],
                input=job.packet + state,
                cwd=cwd,
                env={},
                capture_output=True,
                check=True,
                timeout=DEADLINE["reference"],
            )
            require(not process.stderr, "unexpected driver warning")
            return process.stdout

        result = run(exe)
        require(run(standard) == result, "disagreement with Evaluator.machine")
        return result.split(b"\n", 1)

    for job in jobs:
        header, image = compare(job, image)
        require(b"total=" in header, "practice refused")
    for name in ("source", "sample", "fixed-0"):
        require(b"total=" in compare(jobs[-1], IMAGES[name])[0], "control refused")
    for bad in (b"\3", b"\1" * 96 + b"\0", b"\2\0", IMAGES["agent"] + b"\0"):
        header, after = compare(jobs[2], bad)
        require(header.endswith(b"invalid") and bad == after, "expected refusal")
    print("Meters agree on 7 services and 4 refusals")


if __name__ == "__main__":
    binary = Path(argv[1]).resolve()
    check_executable(binary)
    start = monotonic()
    with TemporaryDirectory() as wd:
        if len(argv) == 3:
            compare_meters(binary, Path(argv[2]).resolve(), wd)
        else:
            require(
                checks(binary, wd, "native") == checks(binary, wd, "reference"), "inconsistent modes"
            )
        require(not list(Path(wd).iterdir()), "undeclared file")
    print(f"{monotonic() - start:.2f}s")
