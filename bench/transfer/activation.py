#!/usr/bin/env python
"""Select new native compiler entries in a disposable optimizer.

Keep the production compiler and its fixed native table intact. Disp chooses,
builds, cross-checks and persists its own new entries. This driver reconstructs
the decisions, matches code to a second packing with x86 translation validation
and tests the frozen compiler in native_trials.py. No test result can enter selection.
"""

import argparse
import os
import shutil
import subprocess
from pathlib import Path

import audit
import engines
import frozen
import policies
import study
import witness
from study import HERE, ROOT, digest, require

ARCHIVE = HERE / "results/activation.json.gz"
CHECKER = "bbdbf7d1e59d727a3f0520a36a238274ebb85e9c412de5401898bea01c51d97b"
PARENT = "50b377660c081a4cf450d49ed7535209b591ac265da176cd45d009c819649738"
KEY = "e218ac0ea49b636e8258edeb8f516be1acc682a39120cd98c4a6970eb8ae9ddf"
PROCEDURE = "b9ec2158f2076ca5ac1207a8049febf8c43838f02ff4d72b11ecf3ea4415140b"
CHOICES = ["x86_emit_fo_mod_opt", "x86_emit_fo_mod_memo", "x86_verify_opt_emit", "x86_verify_opt_emit_memo"]
TASKS = [
    "bench/transfer/train/quote.disp:quote",
    "bench/transfer/validate/skip.disp:nonzero_back",
    "bench/transfer/validate/frame.disp:framed",
]
PACK = """raw dispatch_pack := {path, extras} => {
	r <- cli_build_views(path, pair([], []), {_, _cache} => IO.pure([]), [], true,
		cli_view_names(true) ++ extras)
	if (r.fst != "Ok") { cli_die(1, r.snd) } else {
		status <- IO.chmod_exec(path)
		if (status.fst != "Ok") { cli_die(1, status.snd) } else { IO.print(r.snd.fst) }
	}
}
"""
ENTRY = """if (raw_mem(["learn-view", "test-view", "build-view"], argv.head)) { view_search(argv) }
	else if (argv.head == "view-profile") {
		r <- IO.perform("Runtime", "profile_to", argv.tail.head)
		if (r.fst != "Ok") { IO.exit(1) } else {
			started <- IO.monotonic_ns
			meta_recursive_cli(argv.tail.tail, started)
		}
	}
	else"""
# For the second build only. This packing compiler has neither the candidate
# emitter nor its validator activated. It produces the same child as the trial
# by loading the unmodified experimental sources from a separate directory.
VERIFY = """
					_ <- if (raw_mem(cli_view_names(true), nm)) { IO.pure(t) } else {
						let ((tramp, fns), tc) := x86_fo_mod_pseudos(fo)
						if (tc != tcs || not(x86_verify_lower_mod(fo, tramp, map(fns, pair_fst), bytes, tcs))) {
							cli_die(1, raw_append("invalid lowering: ", nm))
						} else { IO.print(raw_append("verified ", nm)) }
					}"""


def checking_builder(source, lean):
    # A private packer activates the ordinary lowering checker, so its
    # instruction decoder can run without filling the interpreter stack.
    witness.copy_source(source, "view_search.disp")
    path = source / "lib/frontend/cli.disp"
    text = path.read_text()
    hook = "if (native) { cli_view_names(pack) }"
    gate = "CompilerWork.prover(nm) && certify_extraction("
    require(text.count(hook) == text.count(gate) == 1, "different builder")
    code = text.replace(hook, 'if (native) { cli_view_names(pack) ++ ["x86_verify_lower_mod_core"] }')
    path.write_text(
        code.replace(
            gate, "(CompilerWork.prover(nm) || not(raw_mem(cli_view_names(true), nm))) && certify_extraction("
        )
    )
    return witness.pack(source, lean, source / "builder")


def build(source, builder, verify=False):
    witness.copy_source(source, "view_search.disp")
    folder = source / "bench/transfer"
    require(digest(folder / "view_search.disp") == PROCEDURE, "unexpected search")
    for sub in ("train", "validate"):
        shutil.copytree(HERE / sub, folder / sub)
    cli = source / "lib/frontend/cli.disp"
    gate = "CompilerWork.prover(nm) && certify_extraction("
    text = cli.read_text()
    require(text.count(gate) == 1, "missing certificate check")
    extra = "(CompilerWork.prover(nm) || not(raw_mem(cli_view_names(true), nm))) && certify_extraction("
    cli.write_text(text.replace(gate, extra) + "\n" + PACK)
    meta = source / "lib/flywheel/meta_standalone.disp"
    hook = 'if (not(argv.is_nil) && argv.head == "evolve")'
    include = 'raw open use raw "../../bench/transfer/view_search.disp"\n'
    meta.write_text(include + meta.read_text().replace(hook, ENTRY + " " + hook))
    require(frozen.key(source) == KEY, "wrong trial source")
    if verify:
        builder = checking_builder(source.parent / "checking-builder", builder)
        hook = "let (bytes, tcs) := x86_emit_fo_mod(fo)"
        require(cli.read_text().count(hook) == 1, "missing emission")
        cli.write_text(cli.read_text().replace(hook, hook + VERIFY))
    image = witness.pack(source, builder, source / ("checker" if verify else "parent"))
    require(digest(image) == (CHECKER if verify else PARENT), "wrong parent")
    return image


def decision(lines, parent=PARENT, previous="-", active=()):
    """Replay candidate ranking, admission and forecast from the paired observations."""
    seq = iter(lines)

    def pop(verb, *prefix):
        words = next(seq).split()
        n = 1 + len(prefix)
        require(words[:n] == [verb, *prefix], "unexpected trial event " + " ".join(words))
        return words[n:]

    expected, uses = pop("base", parent)
    require(audit.valid_digest(expected) and uses == "1000", "wrong target or forecast")
    time = 0
    rows = {}

    def sample(name, task, ref=None):
        nonlocal time
        calls, cycles, image = pop("profile", name, task)
        require(audit.valid_digest(image) and (not ref or ref == image), "different program")
        require(int(calls) >= 0 and int(cycles) >= 0, "bad counters")
        if not int(calls):
            return {"calls": 0, "saving_ns": 0, "image": image}
        gain, *raw = pop("measure", name, task, image)
        pairs = [list(map(int, pair.split("/"))) for pair in raw]
        stats = policies.assess(pairs)
        require(stats["saving_ns"] == int(gain), "wrong gate")
        time += sum(map(sum, pairs))
        return dict(stats, image=image, calls=int(calls), cycles=int(cycles))

    for name in CHOICES:
        if name in active:
            continue
        cost, key = pop("candidate", name)
        require(audit.valid_digest(key) and int(cost) > 0, "wrong build")
        time += int(cost)
        rows[name] = dict(sample(name, TASKS[0], expected), compiler=key, build_ns=int(cost))
    win = max(rows, key=lambda k: rows[k]["saving_ns"])
    outcome = {
        "candidates": rows,
        "compiler": parent,
        "pointer": previous,
        "active": list(active),
        "action": "retain",
    }
    if rows[win]["saving_ns"]:
        key = rows[win]["compiler"]
        require(not pop("selected", win, key), "wrong selection")
        (rebuilt,) = pop("same", key)
        tests = pop("tests", "core/kernel.test.disp")
        require(len(tests) == 2 and min(map(int, [rebuilt, *tests])) > 0, "invalid reproduction")
        time += int(rebuilt) + sum(map(int, tests))
        valid = [sample(win, task) for task in TASKS[1:]]
        require(len({expected, *(r["image"] for r in valid)}) == 3, "repeated admission program")
        cost, *gains = map(int, pop("validation"))
        require(gains == [r["saving_ns"] for r in valid] and cost >= time, "different admission data")
        outcome.update(selected=win, validation=valid, cost_ns=cost)
        if min(gains) > 0 and cost < int(uses) * sum(gains):
            names = [*active, win]
            body = "\n".join([previous, key, *names, ""])
            pointer = audit.sha(b"trial-compiler-views-1:" + body.encode())
            require(not pop("saved", pointer, key), "different selection object")
            outcome.update(compiler=key, pointer=pointer, active=names, action="adopt", body=body)
    if outcome["action"] == "retain":
        (cost,) = pop("retained", parent)
        require(int(cost) >= time and int(cost) == outcome.get("cost_ns", int(cost)), "inconsistent cost")
        outcome["cost_ns"] = int(cost)
    require(not list(seq), "unexpected trial output")
    return outcome


def image_check(parent, child, count):
    a, startup, data, slots, dag = engines.layout(parent.read_bytes(), 17)
    b, other, more, native, body = engines.layout(child.read_bytes(), 17 + count)
    require(digest(parent) == PARENT and count > 0, "wrong parent")
    require(startup == other and dag == body, "different program")
    require(slots == native[:17] and more.startswith(data), "different existing entries")
    require(b.startswith(a) and native[17][1] == 0x400000 + 125 + len(a), "different code")
    return {
        "original": len(a),
        "added": len(b) - len(a),
        "dag": len(dag),
        "slots": native[17:],
        "size": child.stat().st_size,
    }


def steps(logs):
    results = []
    for lines in logs:
        if not results:
            results.append(decision(lines))
        else:
            prior = results[-1]
            require(prior["action"] == "adopt" and len(results) < 2, "unexpected generation")
            results.append(decision(lines, prior["compiler"], prior["pointer"], prior["active"]))
    return results


def current(parent, state, logs):
    exe = parent
    require(digest(parent) == PARENT, "different parent")
    for trial in steps(logs):
        if trial["action"] == "adopt":
            name = trial["selected"]
            require((state / trial["pointer"]).read_text() == trial["body"], "bad selection object")
            exe = state / ("tool-" + name)
            image_check(parent, exe, len(trial["active"]))
        require(digest(exe) == trial["compiler"], "wrong child")
    if logs:
        key = steps(logs)[-1]["pointer"]
        file = state / "chosen"
        require((file.read_text() if file.exists() else "-") == key, "wrong saved compiler")
    return exe


def run(exe, root, args, timeout=15000, error=None):
    p = subprocess.run(
        [exe, *args],
        cwd=root,
        timeout=timeout,
        capture_output=True,
        check=False,
        text=True,
        env={"DISP_ROOT": str(root), "PWD": str(root), "PATH": "/nonexistent"},
    )
    if error is not None:
        require(p.returncode == 1 and p.stderr.strip() == "disp opt: " + error, "wrong failure: " + p.stderr)
    else:
        require(p.returncode == 0 and not p.stderr, "compiler failed: " + p.stdout + p.stderr)
    return p.stdout.splitlines()


def learn(parent, state, cpu, logs=None):
    logs = [] if logs is None else logs
    require(frozen.key(parent.parent) == KEY, "different source")
    os.sched_setaffinity(0, {cpu})
    exe = current(parent, state, logs)
    while len(logs) < 2 and (not logs or steps(logs)[-1]["action"] == "adopt"):
        lines = run(exe, parent.parent, ["learn-view", state, "1000", *TASKS])
        print(*lines, sep="\n", flush=True)
        logs.append(lines)
        study.save(state / "events.json", logs)
        exe = current(parent, state, logs)
    return logs


PROOFS = [
    "lib/x86/proofs_tv.test.disp",
    "lib/x86/proofs_fo.test.disp",
    "lib/x86/proofs_opt.test.disp",
]


def validate(parent, state, checker, logs, out):
    """Rebuild the final executable using the parent and a separate decoding build."""
    exe = current(parent, state, logs)
    trials = steps(logs)
    final = trials[-1]
    body = {"trials": logs, "parent": PARENT, "procedure": PROCEDURE, "key": KEY}
    names = final["active"]
    if names:
        root = parent.parent
        require(
            frozen.key(root) == KEY and digest(root / "bench/transfer/view_search.disp") == PROCEDURE,
            "changed experiment",
        )
        child = final["compiler"]
        file = state / "checked"
        require(not file.exists(), "use a new directory")
        require(digest(checker) == CHECKER, "wrong lowering checker")
        result = run(checker, root, ["build-view", file, *names])
        require(
            result[:-1] == ["verified " + name for name in names] and int(result[-1]) == file.stat().st_size,
            "missing translation validation",
        )
        require(digest(file) == child, "different checked compiler")
        print(*result, sep="\n", flush=True)
        replay = run(parent, root, ["test-view", state])
        require(len(replay) == 1 and replay[0].split()[:2] == ["same", child], "replay failed")
        require(not (state / "reproduction").exists(), "left a candidate behind")
        # These probes point to copies. A prior compiler cannot extend someone
        # else's chain. A corrupt recipe cannot supply the list of extra slots.
        import tempfile

        with tempfile.TemporaryDirectory(dir=state) as tmp:
            copy = Path(tmp)
            pointer = final["pointer"]
            (copy / "chosen").write_text(pointer)
            f = copy / pointer
            f.write_text((state / pointer).read_text())
            run(
                parent, root, ["learn-view", copy, "1000", *TASKS], error="wrong compiler for this generation"
            )
            f.write_bytes(f.read_bytes() + b"x")
            run(parent, root, ["test-view", copy], error="corrupt object")
            for bad in ((names[0], names[0]), ("unknown",)):
                run(parent, root, ["build-view", copy / "bad", *bad], error="invalid view list")
            require(set(copy.iterdir()) == {copy / "chosen", f}, "invalid input emitted a file")
        tests = run(parent, ROOT, ["test", *PROOFS])
        require(tests == run(exe, ROOT, ["test", *PROOFS]), "different backend tests")
        body.update(
            checked=digest(file),
            checker=digest(checker),
            validation=result,
            tests=tests,
            layout=image_check(parent, exe, len(names)),
            replay=replay[0],
        )
        print(*tests, sep="\n")
    check(body)
    study.save(out, body)


def check(record):
    require(
        record["key"] == KEY
        and record["parent"] == PARENT
        and record["procedure"] == PROCEDURE
        and digest(HERE / "view_search.disp") == PROCEDURE,
        "wrong selection procedure",
    )
    trials = steps(record["trials"])
    require(len(trials) == 2 or (len(trials) == 1 and trials[0]["action"] == "retain"), "early stop")
    final = trials[-1]
    if final["active"]:
        require(record["checked"] == final["compiler"] and record["checker"] == CHECKER, "wrong rebuild")
        same, image, elapsed = record["replay"].split()
        require(same == "same" and image == record["checked"] and int(elapsed) > 0, "wrong replay")
        detail = record["layout"]
        names = final["active"]
        require(
            len(detail["slots"]) == len(names) and min(detail[k] for k in ("added", "dag", "original")) > 0,
            "wrong native layout",
        )
        require(
            record["validation"] == [*("verified " + n for n in names), str(detail["size"])]
            and detail["size"] > detail["added"] + detail["original"],
            "incomplete validation",
        )
        require(
            [row[3] % 256 for row in detail["slots"]]
            == [1 if n.startswith("x86_emit") else 3 for n in names],
            "wrong arities",
        )
        tests = record["tests"]
        require(len(tests) == 4 and "3 file(s) ok, 0 failed" in tests[-1], "no backend parity")
        for name, line in zip(PROOFS, tests[:-1], strict=True):
            require(line.startswith("PASS " + name + " ("), "wrong backend test")
    return trials


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("work", type=Path)
    p.add_argument("--lean", type=Path, required=True)
    p.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    args = p.parse_args()
    root = args.work.resolve()
    parent = build(root / "source", args.lean.resolve())
    state = root / "state"
    logs = learn(parent, state, args.cpu)
    checker = build(root / "validation", args.lean.resolve(), True)
    validate(parent, state, checker, logs, root / "selection.json")


if __name__ == "__main__":
    main()
