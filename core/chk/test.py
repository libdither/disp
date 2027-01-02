#!/usr/bin/env python
"""Check that ref_eval, disp_chk and min_kernel under disp give one verdict on every certificate.

Certificates come from corpus.disp and core/kernel.test.disp. On seeded mutations of small accepted ones, only the two
C checkers are compared.
"""

import argparse
from concurrent.futures import ThreadPoolExecutor
import hashlib
import os
from pathlib import Path
import random
import re
import shlex
import struct
import subprocess
from tempfile import TemporaryDirectory
import time

from export_certs import LEAF, LOCK, MAGIC, PRELUDE, ROOT, STEM_LEAF, build, write_kernel

HERE = Path(__file__).resolve().parent
CHECKERS = ("ref_eval", "disp_chk")
ACCEPT, REJECT, BAD_INPUT = 0, 1, 2
CFLAGS = "-std=c11 -O2 -Wall -Wextra -Wpedantic -Werror".split()
OPERATIONS = {0, 1, 2, 3, 4, 6, 7, 8, 9, 10, 11, 13, 14, 15, 16, 17, 18}

SHARDS = 8  # Fixed, so that every run makes the same mutations.
ROWS = re.findall(r"^(?:raw\s+)?H_(\w+)(?:\s*:[^=]+)?\s*:=", (ROOT / "core/kernel.disp").read_text(), re.M)

# The suite runs on core/kernel.disp. Translation drops operation 12 (MemoEval), so a proof with one useless bad
# step can become valid. Operation 16 (WRecOp) names type programs whose trees differ between the two kernels.
EXPECTED_ACCEPT, EXPECTED_REJECT = 12, 16

# Redefinitions that make the kernel suite build certificates where it would have checked them.
HARVEST = f"""
let Translator := use "{ROOT}/lib/checkers/prod_translator.disp"
let MinK := use raw "{ROOT}/core/min_kernel.disp"
let dispatch_row := {{row}} => row
{"".join(f"let H_{row} := ROW_{row}{chr(10)}" for row in ROWS)}let check_eff := {{row, T, v, pf}} => Cert.new(row, [], T, v, pf)
let check_cert := {{c}} => c
let eff_engine := {{_handler, _branch, _req}} => false
let replay_entries := {{row, deps, entries, proofs}} =>
	if let Stem(c) = Auto.pack_cert(row, deps, entries, proofs) {{ c }} else {{ false }}
let harvest := {{c}} =>
	if (is_fork(c) && is_fork(c.snd) && is_fork(c.snd.snd) && is_fork(c.snd.snd.snd)) {{
		let cert := Translator.D_prod(c)
		(cert, MinK.check_cert(cert), c)
	}} else {{ t }}
"""


def statement_end(text, at):
    """The newline that ends a statement, outside brackets, strings and comments."""
    depth = 0
    while True:
        if text[at] == '"':
            at = text.index('"', at + 1)
        elif text.startswith("//", at):
            at = text.index("\n", at) - 1
        elif text[at] in "([{":
            depth += 1
        elif text[at] in ")]}":
            depth -= 1
        elif text[at] == "\n" and depth == 0 and text[at - 1] != "=":
            return at
        at += 1


def kernel_suite(shard, shards):
    """The kernel suite as a module that exports [(certificate, verdict)] for its Boolean tests."""
    text = (ROOT / "core/kernel.test.disp").read_text() + "\n"
    head = text.index("\n", text.index("let Surface := "))
    kept, names, at, count = [text[:head], HARVEST], {}, head, 0
    for m in re.finditer(r"^test ", text, re.M):
        if m.start() < at:
            continue
        kept.append(text[at:m.start()])
        at = statement_end(text, m.start())
        verdict = re.search(r" = (true|false)\s*(//.*)?$", text[m.end():at])
        if verdict:
            count += 1
            if count % shards == shard:
                line = text.count("\n", 0, m.start()) + 1
                name = f"{'accept' if verdict[1] == 'true' else 'reject'}_kernel_test_{line}"
                names[name] = name
                kept.append(f"let {name} := harvest({text[m.end():m.end() + verdict.start()]})")
    source = "".join([*kept, text[at:]]).replace("Auto.replay_entries(", "replay_entries(")
    source = re.sub(r'\b(use(?: raw)?) "(\.\./)?', lambda m: f'{m[1]} "{ROOT}/{"" if m[2] else "core/"}', source)
    source = source.replace(f'"{ROOT}/core/{ROOT}', f'"{ROOT}')
    return re.sub(r"^(?=let |open |rec |\w+ *:=)", "raw ", source, flags=re.M), names


def corpus(shard, shards):
    path = HERE / "corpus.disp"
    names = re.findall(r"^raw ((?:accept|reject)_\w+) :=", path.read_text(), re.M)[shard::shards]
    source = f'{PRELUDE}raw open use raw "{path}"\nraw let MinK := use raw "{ROOT}/core/min_kernel.disp"\n'
    return source, {name: f"({name}, MinK.check_cert({name}), {name})" for name in names}


def export(compiler, out, job):
    """Export one shard as {name: (dag, root, verdict of min_kernel under disp)}, and list unexpected verdicts."""
    make, shard, shards = job
    source, entries = make(shard, shards)
    dag, root = build(compiler, f"{source}\nraw certs := [{', '.join(entries.values())}]\n", "certs")
    found, wrong = {}, []
    for name, entry in zip(entries, dag.items(root), strict=True):
        if entry == LEAF and make is kernel_suite:
            continue  # The test compares something other than a certificate.
        cert, rest = dag.nodes[entry]
        verdict, original = dag.nodes[rest]
        accepted = verdict == LEAF
        exception = EXPECTED_ACCEPT if accepted else EXPECTED_REJECT
        if accepted != name.startswith("accept_") and (make is corpus or exception not in operations(dag, original)):
            wrong.append(name)
        (out / f"{name}.dcert").write_bytes(dag.encode(cert))
        found[name] = dag, cert, accepted
    return found, wrong


def operations(dag, cert):
    """Every operation number in the proof of a certificate."""
    proof = cert
    for _ in range(4):
        proof = dag.nodes[proof][1]
    found, pending, seen = set(), [proof], set()
    while pending:
        tree = pending.pop()
        if tree in seen or len(dag.nodes[tree]) != 2:
            continue
        seen.add(tree)
        head, rest = dag.nodes[tree]
        pending.append(rest)
        if len(dag.nodes[head]) == 2 and dag.nodes[head][0] == LEAF and len(dag.nodes[dag.nodes[head][1]]) == 2:
            code, n = dag.nodes[dag.nodes[head][1]][0], 0
            while len(dag.nodes[code]) == 2 and dag.nodes[code][0] == LEAF:
                code, n = dag.nodes[code][1], n + 1
            found.add(n)
        else:
            pending.append(head)
    return found


def mutate(rng, dag, cert):
    """Replace one random subtree of the row, claim or proof."""
    path, tree = [], cert
    while dag.nodes[tree] and (len(path) < 2 or rng.random() < 0.93):
        side = rng.randrange(len(dag.nodes[tree])) if rng.random() < 0.5 else len(dag.nodes[tree]) - 1
        path.append((tree, side))
        tree = dag.nodes[tree][side]
    donors = [LEAF, STEM_LEAF, dag.add(LEAF, tree), *dag.nodes[tree], rng.randrange(1, len(dag.nodes))]
    new = rng.choice(donors)
    for parent, side in reversed(path):
        children = list(dag.nodes[parent])
        children[side] = new
        new = dag.add(*children)
    return new


def stem_modes(dag, row):
    """Every tier mode `t(tier)`, which only `check_power_cert` accepts, and some malformed modes."""
    tier = LEAF
    for n in range(11):
        yield f"tier_{n}", dag.add(tier)
        tier = dag.add(LEAF, tier)
    yield "stem", dag.add(STEM_LEAF)
    yield "pair", dag.add(dag.add(row, LEAF))
    yield "list", dag.add(LEAF, dag.add(STEM_LEAF))


def stem_mode_files(out, certs, names):
    """Put each mode on an accepted certificate, and on a dependency of one whose untouched copy is still accepted."""
    controls, rejects = [], []

    def write(name, dag, cert, into):
        (out / f"{name}.dcert").write_bytes(dag.encode(cert))
        into.append(out / f"{name}.dcert")

    for name in names:
        dag, cert, _ = certs[name]
        row, body = dag.nodes[cert]
        _, claim = dag.nodes[body]
        importing = lambda dep: dag.add(row, dag.add(dag.add(dep, LEAF), claim))
        write(f"import_{name}", dag, importing(cert), controls)
        for label, mode in stem_modes(dag, row):
            changed = dag.add(mode, body)
            write(f"{label}_{name}", dag, changed, rejects)
            write(f"import_{label}_{name}", dag, importing(changed), rejects)
    return controls, rejects


def run(command, limit=600):
    return subprocess.run([ROOT / "scripts/capped.sh", *map(str, command)], capture_output=True, text=True, timeout=limit)


def verdicts(checker, kernel, paths):
    done = run([checker, kernel, LOCK, *paths])
    lines = [line.split() for line in done.stdout.splitlines()]
    assert [line[1] for line in lines] == [str(p) for p in paths], f"{checker.name} stopped early: {done.stderr}"
    accepted = {Path(line[1]).stem: line[0] == "ACCEPT" for line in lines}
    assert done.returncode == (ACCEPT if all(accepted.values()) else REJECT), done.returncode
    return accepted, {Path(line[1]).stem: line[2:] for line in lines}


def tree_hash(dag, root):
    hashes = {}
    for tree in range(1, root + 1):
        parts = ["LSF"[len(dag.nodes[tree])], *(hashes[c] for c in dag.nodes[tree])]
        hashes[tree] = hashlib.sha256(":".join(parts).encode()).hexdigest()
    return hashes[root]


def malformed_files(good):
    word = lambda tag, a, b=0: struct.pack("<Q", tag | a << 2 | b << 33)
    return {
        "empty": b"", "no_magic": good[8:], "bad_magic": b"DCERT2" + good[6:], "no_nodes": MAGIC, "cut_word": good[:-3],
        "self_reference": MAGIC + word(2, 1, 3), "forward_reference": MAGIC + word(2, 4, 1) + word(1, 1),
        "null_child": MAGIC + word(1, 0), "stem_with_two_children": MAGIC + word(1, 1, 1),
        "fork_with_one_child": MAGIC + word(2, 1), "unknown_tag": MAGIC + word(3, 1, 1), "zero_tag": MAGIC + word(0, 1),
    }


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("compiler", type=Path, nargs="?", default=ROOT / "bin/disp")
    p.add_argument("--jobs", type=int, default=min(4, os.cpu_count() or 1))
    p.add_argument("--mutants", type=int, default=400)
    p.add_argument("--keep", type=Path, help="keep the exported files here")
    args = p.parse_args()
    compiler, cc = args.compiler.resolve(), shlex.split(os.environ.get("CC", "cc"))
    start = time.monotonic()
    report = lambda text: print(f"{time.monotonic() - start:6.1f}s  {text}", flush=True)

    with TemporaryDirectory(prefix="disp-chk-") as tmp, ThreadPoolExecutor(args.jobs) as pool:
        out = args.keep or Path(tmp)
        out.mkdir(parents=True, exist_ok=True)
        for name in CHECKERS:
            subprocess.run([*cc, *CFLAGS, "-o", out / name, HERE / f"{name}.c"], check=True)
        kernel = out / "kernel.dcert"
        write_kernel(compiler, kernel)

        jobs = [(make, i, SHARDS) for make in (kernel_suite, corpus) for i in range(SHARDS)]
        certs, wrong = {}, []
        for found, disagreements in pool.map(lambda job: export(compiler, out, job), jobs):
            certs |= found
            wrong += disagreements
        assert not wrong, f"min_kernel under disp disagrees on {wrong}"
        used = set().union(*(operations(dag, cert) for dag, cert, accepted in certs.values() if accepted))
        assert used >= OPERATIONS, f"no accepted certificate uses operations {OPERATIONS - used}"
        report(f"exported {len(certs)} certificates that match min_kernel under disp")

        rng = random.Random(1)
        small = sorted(name for name in certs if certs[name][2] and (out / f"{name}.dcert").stat().st_size < 8000)
        mutants, seen = [], {(out / f"{name}.dcert").read_bytes() for name in small}
        while len(mutants) < args.mutants:
            dag, cert, _ = certs[rng.choice(small)]
            changed = mutate(rng, dag, cert)
            data = None if changed in (LEAF, STEM_LEAF) else dag.encode(changed)
            if data and data not in seen:
                seen.add(data)
                mutants.append(f"mutant_{len(mutants)}")
                (out / f"{mutants[-1]}.dcert").write_bytes(data)

        names = sorted([*certs, *mutants], key=lambda n: hashlib.sha256(n.encode()).digest())
        batches = [[out / f"{n}.dcert" for n in names[i::4 * args.jobs]] for i in range(4 * args.jobs)]
        results = {}
        for checker in CHECKERS:
            results[checker], claims = {}, {}
            for accepted, claim in pool.map(lambda batch: verdicts(out / checker, kernel, batch), batches):
                results[checker] |= accepted
                claims |= claim
            wrong = [name for name in certs if results[checker][name] != certs[name][2]]
            assert not wrong, f"{checker} is wrong on {wrong}"
            for name in small[:5]:
                dag, cert, _ = certs[name]
                _, rest = dag.nodes[dag.nodes[cert][1]]
                ty, tail = dag.nodes[rest]
                want = [f"type={tree_hash(dag, ty)}", f"value={tree_hash(dag, dag.nodes[tail][0])}"]
                assert claims[name] == want, f"{checker} prints the wrong claim for {name}"
            report(f"{checker} agrees on all of them")
        ref, chk = (results[c] for c in CHECKERS)
        different = [name for name in mutants if ref[name] != chk[name]]
        assert not different, f"checkers disagree on {different}"
        report(f"both agree on {len(mutants)} mutants ({sum(ref[m] for m in mutants)} accepted)")

        controls, rejects = stem_mode_files(out, certs, small[:5])
        for checker in CHECKERS:
            for paths, want in ((controls, True), (rejects, False)):
                accepted, _ = verdicts(out / checker, kernel, paths)
                assert set(accepted.values()) == {want}, f"{checker} is wrong on {[n for n in accepted if accepted[n] != want]}"
        report(f"both reject {len(rejects)} certificates with a tier or malformed mode")

        good = (out / f"{small[0]}.dcert").read_bytes()
        for name, data in malformed_files(good).items():
            path = out / f"{name}.dcert"
            path.write_bytes(data)
            for checker in CHECKERS:
                assert run([out / checker, kernel, LOCK, path]).returncode == BAD_INPUT, f"{checker} read {name}"
        cert, long_hashes = out / f"{small[0]}.dcert", out / "lock.json"
        long_hashes.write_text(re.sub(r'([0-9a-f]{64})"', r'\g<1>0"', LOCK.read_text()))
        for checker in CHECKERS:
            for inputs in ((cert, LOCK), (kernel, long_hashes)):
                assert run([out / checker, *inputs, cert]).returncode == BAD_INPUT, f"{checker} ran with {inputs}"
        report("both refuse malformed files and a kernel that does not match the lock")


if __name__ == "__main__":
    main()
