#!/usr/bin/env python
"""Black-box tests of a compiler built with self-build --with-optimizer."""

import fcntl
import hashlib
import os
import re
import struct
import subprocess
import sys
import time
from pathlib import Path
from tempfile import TemporaryDirectory

ROOT = Path(__file__).resolve().parents[1]


def put(directory, kind, value):
    data = value.encode()
    key = hashlib.sha256(kind.encode() + b":" + data).hexdigest()
    (directory / key).write_bytes(data)
    return key


def main(compiler, tmp):
    def run(*args, error=None, external=False, cwd=ROOT):
        start = time.monotonic()
        env = {"PWD": str(cwd), "DISP_ROOT": str(cwd), "PATH": os.environ["PATH"] if external else "/nonexistent"}
        if args[0] == "profile":
            env["DISP_MOD_CACHE"] = "0"
        p = subprocess.run([compiler, *args], text=True, capture_output=True, env=env, cwd=cwd, timeout=150, check=False)
        log = p.stdout + p.stderr
        print(args[0], args[-1], p.returncode, f"{time.monotonic() - start:.2f}s", flush=True)
        if error is None:
            assert p.returncode == 0, log
        else:
            assert p.returncode == 1 and error in log, (args, error, log)
        return log

    # Profiling a real proof must execute both the search and checker loops.
    counters = tmp / "proof-counters"
    suite = "lib/prover/elim.test.disp"
    assert f"PASS {suite}" in run("profile", counters, "test", "--verify", "--profile", suite)
    # CompilerWork.symbolic ends with typed_tail, auto_search_run, invert_base, learn_sequence_base.
    checker, search = list(struct.iter_unpack("<4Q", counters.read_bytes()))[-4:-2]
    for calls, cycles, _, traps in (search, checker):
        assert calls and cycles and not traps, (search, checker)

    store = tmp / "search"

    def opt(*args, **kw):
        return run("opt", "--recursive", f"--state-dir={store}", *args, **kw)

    assert "policy=*BOIEAL/RXM" in opt("--info")
    opt("--rollback", error="no parent")
    opt("--info", "--rollback", error="incompatible options")
    opt("--fuel=18446744073709551616", error="invalid number")
    opt("--time-ms=-1", error="invalid number")
    opt("--replay=bad", "--llm=echo", error="incompatible options")
    opt("--llm-arg=x", error="incompatible options")
    opt("--external-only", error="incompatible options")
    opt("--external-only", "--target=bad", error="incompatible options")
    opt("--target=bad", "--train-target=bad", error="incompatible options")
    opt("--target=bad", "--out=a", "--target=other", error="exactly one")
    fd = os.open(store, os.O_RDONLY | os.O_DIRECTORY)
    try:
        fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
        opt("--info", error="store locked")
    finally:
        os.close(fd)

    # Typed exports resolve through the checked frontend. Both optimizer
    # paths must identify the same input, and neither may expose a local.
    module = tmp / "typed.disp"
    text = f'''open use "{ROOT}/lib/surface.disp"
let hidden : Nat -> Nat := {{n}} => succ(n)
visible : Nat -> Nat := {{n}} => hidden(n)
'''
    module.write_text(text)
    target = f"--target={module}:visible"
    typed = tmp / "typed-store"

    def resolve(*args, **kw):
        return run("opt", "--recursive", f"--state-dir={typed}", *args, **kw)

    log = resolve(target)
    view = re.search(r"view=([0-9a-f]{64})", log)
    assert view, log
    graph = (typed / view[1]).read_text().splitlines()[0]
    baseline = resolve("--derive", "--fuel=0", target)
    assert "program=" + graph in baseline and "graph=" + graph in baseline, baseline
    seen = (typed / "seen").read_text()
    resolve(f"--target={module}:hidden", error="missing export")
    module.write_text(text + "bad : Empty := t\n")
    resolve(target, error="kernel verification failed: bad")
    assert not (typed / "active").exists() and (typed / "seen").read_text() == seen

    train = "--train-target=lib/data/parser.disp:p_err"
    valid = "--validation-target=lib/raw_util.disp:raw_len"
    hold = ["--heldout-target=lib/nat.disp:Nat.dist", "--heldout-target=lib/nat.disp:Nat.dbl"]
    alias = tmp / "renamed.disp"
    alias.write_bytes((ROOT / "lib/data/parser.disp").read_bytes().replace(b'p_err', b'renamed_problem')
                      .replace(b'use raw "', f'use raw "{ROOT}/lib/data/'.encode()).replace(b'use "', f'use "{ROOT}/lib/data/'.encode()))
    opt(train, valid, f"--heldout-target={alias}:renamed_problem", hold[1], error="reused problem")
    assert not (store / "seen").exists()
    # The model is a local fixture. No model process or external command may run during replay.
    model = tmp / "fixture"
    model.write_text('#!/usr/bin/env sh\nset -eu\ngrep -q "^arity .* winner " || exit 2\nprintf "%s\\n" "$1"\n')
    model.chmod(0o700)
    observed = opt(train, valid, *hold, "--fuel=12", f"--llm={model}", "--llm-arg=*BA/X",
                   error="reason=exhausted", external=True)
    response = re.search(r"response ([0-9a-f]{64}) accepted for validation", observed)
    assert response, observed
    key = response[1]
    replay = "--replay=" + key
    assert not (store / "active").exists()
    opt(train, valid, *hold, "--fuel=1", error="reused problem")
    fresh = ["--heldout-target=lib/raw_util.disp:raw_nat_add", "--heldout-target=lib/raw_util.disp:raw_rev"]
    # The same training trace produces exactly three local challengers. The external arm
    # must supply all three, with no fallback when a batch is malformed.
    def batch(directory, targets, *options, error="reason=exhausted", external=False):
        return run("opt", "--recursive", f"--state-dir={directory}", train, valid, *targets, "--fuel=12",
                   "--external-only", *options, error=error, external=external)

    external = tmp / "external"
    accepted = batch(external, hold, f"--llm={model}", "--llm-arg=*E/X\n*E/R\n*B/X", external=True)
    batch_id = re.search(r"response ([0-9a-f]{64}) accepted for validation", accepted)
    assert batch_id and not (external / "active").exists(), accepted
    for i, answer in enumerate(("*B/X", "*E/X\n*E/R\n*E/X", "*E/X\n*E/R\n*BOIEAL/RXM", "*E/X\n*E/R\n*?/X")):
        invalid = tmp / f"invalid-{i}"
        failed = batch(invalid, hold, f"--llm={model}", "--llm-arg=" + answer,
                       error="invalid external policy batch", external=True)
        assert " rejected" in failed and "proposal " not in failed and not (invalid / "active").exists()
    model.unlink()
    replayed = batch(external, fresh, "--replay=" + batch_id[1])
    assert batch_id[0] in replayed, replayed
    mismatch = tmp / "mismatch"
    mismatch.mkdir()
    (mismatch / key).write_bytes((store / key).read_bytes())
    batch(mismatch, hold, replay, error="response belongs to a different request")
    log = opt(train, valid, *fresh, replay, "--fuel=12", error="reason=exhausted")
    assert response[0] in log, log
    (store / key).write_text("changed")
    others = ["--heldout-target=lib/list.disp:reverse", "--heldout-target=lib/raw_util.disp:raw_nat_mul"]
    opt(train, valid, *others, replay, "--fuel=12", error="corrupt object")

    # Construct storage fixtures independently so the test never depends on which timer sample won.
    desc = "parent=- policy=*B/X reason="
    keys = [c * 64 for c in "abcd"]
    ledger = put(store, "history", "".join(k + "\n" for k in keys[2:] + keys[:2]))
    measurements = [
        desc, f"history={ledger}", "prior=-", "setup_ns=100",
        f"training x={keys[0]}", f"validation y={keys[1]}", f"heldout z={keys[2]} w={keys[3]}",
        f"train x choices=BX bytes=400 sha256={keys[0]} search_ns=15", "response=local",
        f"reference y choices=BX bytes=400 sha256={keys[1]} search_ns=15",
        "proposal *B/X validation_ns=10", "selected *B/X",
    ]
    for task in ("z", "w"):
        for i in range(5):
            measurements.append(f"pair {task} old_ns=100 new_ns=80 old_first={1-i%2} identical={keys[0]}")
        measurements.append(f"transfer {task} median_saving_ns=20")

    active = store / "active"

    def activate(rows, cost=1999):
        evidence = put(store, "measurements", "\n".join(rows) + "\n")
        decision = (f"promoted reason= cost_ns={cost} saving_ns=40 expected_uses=50 "
                    f"remaining=300 measurements={evidence}")
        report = put(store, "experiment", f"{decision}\n{desc}\n{evidence}\n")
        policy = put(store, "policy", f"-\n*B/X\n{report}\n")
        active.write_text(policy)
        return evidence, report, policy

    activate([desc])
    opt("--info", error="wrong measurements")
    activate(measurements[:-6])
    opt("--info", error="invalid policy trial")
    activate(measurements, cost=2000)
    opt("--info", error="invalid policy trial")
    evidence, report, policy = activate(measurements)
    assert "policy=*B/X" in opt("--info")
    out = tmp / "verified"
    target = "--target=lib/nat.disp:Nat.dbl"
    opt(target, "--fuel=0", f"--out={out}", error="unsolved")
    assert not out.exists()
    assert "choices=BX" in opt(target, f"--out={out}")
    assert len(out.read_bytes()) and Path(str(out) + ".constants").read_bytes().split(b"\n", 1)[0].isdigit()
    assert "choices=BX" in opt("--target=lib/legacy_compiler/flywheel/policy.disp:Policy.rank")
    (store / evidence).write_bytes(b"spoiled")
    opt("--info", error="corrupt object")
    put(store, "measurements", "\n".join(measurements) + "\n")
    wrong = put(store, "policy", f"-\n*A/X\n{report}\n")
    active.write_text(wrong)
    opt("--info", error="unrelated policy evidence")
    active.write_text(policy)
    assert "restored *BOIEAL/RXM" in opt("--rollback")
    assert active.read_text() == "-"
    active.write_text("../untrusted")
    opt("--info", error="invalid object id")

    # Fixed receipts make this a deterministic replay test, independent of CPU timings.
    rules = tmp / "equations"
    rules.mkdir()
    flags = ("opt", "--recursive", "--derive", f"--state-dir={rules}")
    subject = "--target=test/fixtures/optimizer/pattern_end.disp:pattern_end"
    opt("--law=sacoasbc", error="incompatible options")
    run(*flags, subject, "--law=sacoasbc", error="expected distinct training laws")
    pair = ("--train-target=bench/proposals/frames.disp:frame",
            "--validation-target=bench/proposals/frames.disp:block")
    run(*flags, *pair, "--law=sacoasbc", "--law=sacoasbc", error="expected distinct training laws")
    run(*flags, *pair, "--fuel=2", "--law=sacoasbc", error="expected one law per attempt")
    run(*flags, *pair, "--law=not-a-law", error="law outside target grammar")
    assert not (rules / "equations").exists()
    trial = tmp / "proposed"
    log = run(*flags[:-1], f"--state-dir={trial}", *pair, "--law=sacsasbc", "--law=sacoasbc")
    assert "law=sacoasbc " in log.splitlines()[0] and " attempts=2 " in log, log
    assert " attempts=1 " in log.splitlines()[1], log
    cold = run(*flags, subject, "--fuel=1")
    assert "law=- " in cold and "attempts=1 " in cold, cold
    training = "train " + "0" * 64 + " c00100001 sacoasbc 40 20\n"
    validation = "validate " + "1" * 64 + " c00100001 sacoasbc 60 25\n"
    active = put(rules, "derived-equations-v1", validation + training)
    pointer = rules / "equations"
    pointer.write_text(active)
    assert "c00100001=sacoasbc" in run(*flags, "--info")
    exe = tmp / "terminated"
    learned = run(*flags, subject, "--fuel=1", f"--out={exe}")
    assert "law=sacoasbc " in learned and "rank=1 " in learned and "valid=1 " in learned, learned
    # Both the producer and consumer decrease on their second argument.
    # Empty frame, one token [1], empty trailer. Expect [1, 0, 0].
    result = subprocess.run([exe], input=bytes([0, 2, 2, 0, 0, 0, 0]), capture_output=True,
                            env={"PATH": "/nonexistent"}, timeout=15, check=True)
    assert result.stdout == bytes([2, 2, 0, 0, 2, 0, 2, 0, 0]) and pointer.read_text() == active

    def check_chain(name, laws, examples):
        target = f"--target=test/fixtures/optimizer/{name}.disp:{name}"
        log = run(*flags, target, "--fuel=1", f"--out={exe}")
        fields = dict(part.split("=", 1) for part in log.splitlines()[-1].split())
        assert fields["law"].split(",") == laws and fields["rank"].split(",") == ["1"] * len(laws), log
        assert fields["attempts"] == fields["valid"] == str(len(laws)) and fields["refused"] == "0", log
        for payload, expected in examples:
            for options in ([], ["--cycles"]):
                output = subprocess.run([exe, *options], input=bytes(payload), capture_output=True,
                                        env={"PATH": "/nonexistent"}, timeout=15, check=True).stdout
                if options:
                    cycles, output = output.split(b"\n", 1)
                    assert int(cycles) > 0
                assert output == bytes(expected)

    # A typed map supplies a closed projection. Check a nonempty page and an empty trailer.
    check_chain("suffix_mapped", ["compose", "sacoasbc"], [
        ([2, 2, 0, 2, 2, 1, 0, 0, 0, 0, 0], [2, 1, 0, 2, 0, 0]),
    ])
    # An additional validated equation can consume a newly generated worker.
    train_fold = "train " + "2" * 64 + " c11000001 sacsbsac 70 25\n"
    valid_fold = "validate " + "3" * 64 + " c11000001 sacsbsac 60 20\n"
    combined = put(rules, "derived-equations-v1", valid_fold + train_fold + validation + training)
    pointer.write_text(combined)
    check_chain("framed_size", ["sacoasbc", "sacoasbc", "sacsbsac"], [
        ([0, 0, 0], [0]),
        ([2, 2, 2, 0, 0, 0, 0, 0, 0], [1, 0]),
    ])
    assert pointer.read_text() == combined
    # Two calls to the same reader. Only the producer's use of state distinguishes them.
    entries = [
        ("train", "f101101001", "sacsasbc"), ("validate", "f101101001", "sacsasbc"),
        ("train", "f001101011", "sacpasbc"), ("validate", "f001101011", "sacpasbc"),
    ]
    rows = [f"{phase} {str(i) * 64} {feature} {law} 60 20\n"
            for i, (phase, feature, law) in enumerate(entries, 4)]
    split = put(rules, "derived-equations-v1", "".join(reversed(rows)))
    pointer.write_text(split)
    check_chain("registry", ["sacsasbc", "sacpasbc"], [
        ([0, 0], [2, 0, 0]),
        ([2, 2, 0, 2, 0, 0, 2, 2, 2, 0, 0, 0, 0, 0], [2, 2, 0, 2, 2, 0, 0, 0, 2, 2, 0, 0, 0]),
    ])
    assert pointer.read_text() == split
    pointer.write_text(active)
    (rules / active).write_text(training)
    run(*flags, "--info", error="corrupt object")

    # A compiler manifest binds sources and the actual executable, even on a fresh launch.
    for name in ["lib/input.disp", "core/kernel.lock.json", "core/power_kernels.lock.json", "scripts/native-view.disp"]:
        path = tmp / name
        path.parent.mkdir(exist_ok=True)
        path.write_text("fixture")
    # Drive two real compiler trials against a tiny selector. The child has
    # no compatible view. Only a completed search for the chosen slot counts.
    (tmp / "lib/frontend").mkdir()
    (tmp / "lib/legacy_compiler/flywheel").mkdir(parents=True)
    (tmp / "lib/frontend/cli.disp").write_text("raw cli_main := {args} => args\n")
    (tmp / "lib/legacy_compiler/flywheel/meta_standalone.disp").write_text("raw meta_optimizer_main := {args} => args\n")
    selector = tmp / "scripts/native-view.disp"
    fixture = f'''raw open use raw "{ROOT}/lib/prelude.disp"
raw open use raw "{ROOT}/lib/list.disp"
raw open use raw "{ROOT}/lib/io.disp"
raw open use raw "{ROOT}/lib/legacy_compiler/flywheel/generation.disp"
raw let eff_bind := IO.bind
raw select_checked_views := {{_art, _out, targets}} => {{
    _ <- IO.eprint(generation_no_fit(targets.head.fst))
    IO.exit(generation_no_fit_exit)
}}
'''
    selector.write_text(fixture)
    refusals = tmp / "declined"
    chosen = set()
    for _ in range(2):
        output = run("evolve", f"--state-dir={refusals}", "--strategy=x86", cwd=tmp,
                     error="no verified replacement fits")
        parent = (refusals / "compiler-active").read_text()
        key = (refusals / "compiler-latest").read_text()
        record = (refusals / key).read_bytes()
        assert hashlib.sha256(b"compiler-trial:" + record).hexdigest() == key
        base_id, candidate_id, training, decision = record.decode().splitlines()
        name = training.split()[2]
        assert (base_id, candidate_id) == (parent, "-")
        assert name not in chosen and training.split()[:2] == ["training", "x86"]
        assert re.fullmatch(r"rejected cost_ns=[1-9]\d* reason=no verified replacement fits the slot and constants for "
                            + re.escape(name), decision) and decision in output
        assert (refusals / f"rejected-{parent}-x86-{name}").read_text() == key
        chosen.add(name)
    selector.write_text(fixture.replace("targets.head.fst", '"inherited_view"'))
    broken = tmp / "failed"
    run("evolve", f"--state-dir={broken}", "--strategy=x86", cwd=tmp, error="self-build failed")
    assert not (broken / "compiler-latest").exists() and not list(broken.glob("rejected-*"))

    generations = tmp / "generations"

    def evolve(*args, **kw):
        return run("evolve", f"--state-dir={generations}", *args, cwd=tmp, **kw)

    evolve("--workload=other", error="invalid compiler trial options")
    evolve("--workload=proof", "--workload=lint", error="duplicate option")
    evolve("--workload=proof", "--strategy=memo", error="proof views are not unary")
    initial = Path(evolve("--info").split("active ")[1].strip())
    assert initial.read_bytes() == compiler.read_bytes()
    evolve("--rollback", error="no parent")
    evolve("--fuel=1", error="need one build")
    # Create a complete evidence chain independently of the native encoder. Alter
    # each link and check that a restart or rollback fails before switching pointers.
    pointer = generations / "compiler-active"
    base = pointer.read_text()
    manifest = (generations / base).read_text().splitlines()
    abi, image, sources, cpu = manifest[:4]
    assert image == hashlib.sha256(compiler.read_bytes()).hexdigest()
    trial = [
        base, image,
        "training memo disp_lex calls=18 cycles=987654 allocations=127 traps=0",
        "promoted cost_ns=199 saving_ns=20 expected_uses=10",
        "build_ns=2", "replay_ns=3 core_ns=2/3",
    ]
    for path in ("lib/tools", "lib/legacy_compiler/flywheel"):
        trial += [f"profile {path} executions=18/9 hits=9",
                  f"{path} old/new_ns 100/90 100/90 100/90 100/90 100/90 saving_ns=10"]

    def candidate(rows):
        evidence = put(generations, "compiler-trial", "\n".join(rows) + "\n")
        fields = [abi, image, sources, cpu, base, evidence, "--memoize=disp_lex", "--with-optimizer"]
        return put(generations, "compiler", "\n".join(fields) + "\n"), evidence

    child, evidence = candidate(trial)
    pointer.write_text(child)
    assert "active " in evolve("--info")
    for key in (child, evidence, sources, base):
        obj = generations / key
        original = obj.read_bytes()
        obj.write_bytes(original + b"!")
        evolve("--rollback", error="corrupt object")
        assert pointer.read_text() == child
        obj.write_bytes(original)
    for index in (0, 1, 2, 3, 4, 5, 6, 7, 8, 9):
        broken, _ = candidate(trial[:index] + trial[index + 1:])
        pointer.write_text(broken)
        evolve("--info", error="unrelated compiler evidence")
        assert pointer.read_text() == broken
    pointer.write_text(child)
    assert "restored " in evolve("--rollback")
    assert pointer.read_text() == base
    (tmp / "lib/input.disp").write_text("changed")
    evolve("--info", error="source or CPU changed")
    (tmp / "lib/input.disp").write_text("fixture")
    with initial.open("r+b") as f:
        f.write(b"!")
    evolve("--info", error="compiler hash mismatch")


if __name__ == "__main__":
    with TemporaryDirectory() as temp:
        main(Path(sys.argv[1]).resolve(), Path(temp))
    print("Native optimizer fixtures passed")
