#!/usr/bin/env python
"""Check a freshly bootstrapped compiler. Use scripts/capped.sh locally."""
import argparse
from pathlib import Path
import os
import resource
import subprocess
import sys
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]


def check(exe, args, reject=None, expected_exit=1, **env):
    start = time.monotonic()
    command = ["test", "--profile", *args[1:]] if args[0] == "test" else args
    result = subprocess.run([exe, *command], env=dict(os.environ, DISP_ROOT=str(ROOT), **env),
                            cwd=ROOT, text=True, capture_output=True, timeout=3600)
    elapsed = time.monotonic() - start
    rss = resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss
    print(f"{' '.join(map(str, args))} {elapsed:.2f}s, child peak so far {rss / 1024:.0f} MiB", flush=True)
    print(result.stdout, end="")
    tests = []
    verifs = []
    for line in result.stderr.splitlines():
        if line.startswith("test_ns "):
            path, index, begin, end = line[8:].rsplit(" ", 3)
            tests.append(((int(end) - int(begin)) / 1e6, path, index))
        elif line.startswith("verify_ns "):
            parts = line[10:].rsplit(" ", 8)
            if len(parts) == 9:
                vpath, decl, t0, t_search, t_init, t_done, n_deps, used_extra, stage = parts
                verifs.append(((int(t_done) - int(t0)) / 1e6, (int(t_search) - int(t0)) / 1e6,
                               (int(t_init) - int(t_search)) / 1e6, (int(t_done) - int(t_init)) / 1e6,
                               vpath, decl, n_deps, used_extra, stage))
        elif line.startswith("verify_edges_ns "):
            pass
        else:
            print(line)
    for ms, path, i in sorted(tests, reverse=True):
        print(f"  {path} test {i} {ms:.3f} ms")
    for total_ms, s_ms, i_ms, e_ms, vpath, decl, n_deps, used_extra, stage in sorted(verifs, reverse=True)[:5]:
        print(f"  verify {vpath}:{decl} total={total_ms:.1f}ms (search={s_ms:.1f} check={i_ms:.1f} extra={e_ms:.1f} deps={n_deps} extra_src={used_extra} stage={stage})")
    if reject is not None:
        if result.returncode != expected_exit or reject not in result.stderr:
            raise RuntimeError(f"expected rejection naming {reject!r}, got {result.returncode}")
    elif result.returncode:
        raise RuntimeError(f"exit {result.returncode} on {args}")
    elif args[0] == "test":
        for path in args[1:]:
            if str(path).startswith("--"):
                continue
            if f"PASS {path} (" not in result.stdout + result.stderr:
                raise RuntimeError(f"no result for {path}")
    return tests


def fixtures(exe):
    with tempfile.TemporaryDirectory() as tmp:
        bad = Path(tmp) / "bad.disp"
        root = Path(tmp) / "root.test.disp"
        root.write_text('open use "lib/surface.disp"\n'
                        'idU : Unit -> Unit := {x} => x\n'
                        'test idU(t) = t\n')
        before = resource.getrusage(resource.RUSAGE_CHILDREN)
        tests = check(exe, ["test", "--verify", root], DISP_MEMO_CACHE="0", DISP_MOD_CACHE="0")
        after = resource.getrusage(resource.RUSAGE_CHILDREN)
        cpu = (after.ru_utime - before.ru_utime) + (after.ru_stime - before.ru_stime)
        print(f"Cold surface import took {cpu:.3f} CPU seconds", flush=True)
        if len(tests) != 1:
            raise RuntimeError("missing cold import test profile")
        bad.write_text(f'open use "{ROOT}/lib/surface.disp"\nbad_nat : Nat := false\n')
        check(exe, [bad])
        check(exe, ["--verify", bad], "bad_nat")
        root.write_text('open use "bad.disp"\n')
        check(exe, ["test", root], "bad_nat")
        root.write_text('open use raw "bad.disp"\ntest t = t\n')
        if len(check(exe, ["test", root])) != 1:
            raise RuntimeError("missing native test profile")
        bad.write_text("x := t(t)\n")
        guard = (f'open use raw "{ROOT}/lib/prelude.disp"\n'
                 'freeze := {_o, _r} => pair("Err", "frozen")\n')
        for first in ("", 'open use "bad.disp"\n'):
            root.write_text(guard + first + 'guard(freeze) x := t\nopen use "bad.disp"\n')
            check(exe, ["test", root], "rejected by its guard: frozen")
        check(exe, ["self-build", "--no-x86-opt", "--x86=disp_lex", "-o", root],
              "unknown compiler view", 2)
        check(exe, ["self-build", "--memoize=disp_lex:*B/X", "-o", root], "invalid memoized view", 2)
        check(exe, ["self-build", "--x86=disp_lex:*Z/X", "-o", root], "invalid compiler policy", 2)
        for option in ("--memoize=", "--x86="):
            check(exe, ["self-build", option + "missing", "-o", root], "unknown compiler view", 2)
            check(exe, ["self-build", option + "disp_lex", option + "disp_lex", "-o", root],
                  "duplicate compiler view", 2)
        root.write_text(f'open use "{ROOT}/lib/surface.disp"\n'
                        f'open use "{ROOT}/lib/option.disp"\n'
                        'let bad : Nat -> Option(Nat) := {n} => Some(n?)\n')
        check(exe, ["test", root], "Nat.and_then")
        records = (f'open use raw "{ROOT}/lib/prelude.disp"\n'
                   'record meter_new :: {ops : Tree, fuel : Tree} -> Meter\n'
                   'record outcome_new :: {state : Meter, extra : Tree} -> Outcome\n'
                   'Other.ops := {x} => x.snd\nOther.state := {x} => x.snd\n')
        root.write_text(records + 'let pick := {x} => { let o := outcome_new(meter_new(x, t), t); o.state.ops }\n'
                        'test pick(t(t)) = t(t)\n')
        check(exe, ["test", root])
        root.write_text(records + 'bad := {x} => x.ops\n')
        check(exe, ["test", root], "is ambiguous")
        if len(check(exe, ["test", "--verify", "examples/stage2-syntax/demo_ml.disp"])) != 5:
            raise RuntimeError("the cross-syntax example must execute five checks")
        check(exe, ["test", "core/kernel.test.disp", "core/power_kernels.test.disp"])
        check(exe, ["test", "lib/frontend/module.test.disp", "lib/frontend/parse.test.disp",
                    "lib/tests/native_sugar.test.disp", "lib/tests/generation.test.disp",
                    "lib/legacy_compiler/flywheel/evidence.test.disp", "lib/search/trial.test.disp", "lib/legacy_compiler/flywheel/policy.test.disp"])
        driver_fixture(exe, Path(tmp))


def driver_fixture(exe, tmp):
    """Exercise the real Disp driver with deterministic measurements, including a losing trial."""
    host = tmp / "measure"
    host.write_text('''#!/usr/bin/env bash
set -eu
echo "$*" >> "$0.log"
case "$1" in
  train) printf 'empty 1 0 9999999999 0 free free\nlex 1 18 9123456789 0 busy free' ;;
  build) test "$2" = x86 && test "$3" = lex ;;
  replay|check|profile) ;;
  pair) printf '700000000 500000000' ;;
  cost) printf '300000000000' ;;
  *) exit 1 ;;
esac
''')
    host.chmod(0o700)
    args = ["run", "--raw", "--allow-all-io", "test/generation-fixture.disp", "--", host, "auto"]
    trace = tmp / "measure.log"
    expected = ["train lib/frontend", "build x86 lex", "replay", "check"]
    for path in ("lib/tools", "lib/legacy_compiler/flywheel"):
        expected.append("profile " + path)
        expected.extend(f"pair {path} {side}" for side in ("old", "new", "old", "new", "old"))
    for uses, accepted in (("1000", True), ("750", False)):
        trace.write_text("")
        result = subprocess.run([exe, *args, uses], cwd=ROOT, capture_output=True, text=True, timeout=60)
        if trace.read_text().splitlines() != [*expected, "cost"]:
            raise RuntimeError(f"unexpected experiment requests: {result.stderr}")
        if accepted:
            if result.returncode or result.stdout.splitlines() != ["Proposing x86 for lex", "promote"]:
                raise RuntimeError(f"driver failed to promote: {result.stderr}")
        elif result.returncode != 1 or "uneconomic gain" not in result.stderr or "promote" in result.stdout:
            raise RuntimeError("driver failed to reject a break-even replacement")


# Approximate seconds on the reference machine. These weights only schedule work.
# New suites are always discovered. A single long proof gets a shard to itself.
WEIGHTS = {
    "compiler/compile_ok": 2500, "tests/bridge_ua_binnat": 1042, "search/repr_binnat": 746, "tests/cart_s1": 620,
    "tests/presheaf_ext": 597, "x86/proofs": 416, "x86/proofs_opt": 412, "x86/proofs_fo": 402,
    "x86/proofs_pcm": 387, "tests/cart_glue": 360, "tests/presheaf": 333,
    "tests/cubical": 296, "tests/groupoid": 255, "gpu/proofs": 250, "wasm/proofs_loops": 246,
    "wasm/proofs": 236, "tests/cart_ua": 230, "search/repr_difflist": 222,
    "tests/flywheel_closed": 191, "search/scorer": 174, "tests/presheaf_laws": 138,
    "bench/verify_pilot": 123, "tests/cart_cubical": 120, "search/refine": 119, "domain": 104,
    "legacy_compiler/flywheel/kernel_cert": 82, "tests/per": 60, "frontend/binding_filter": 180,
    "wire/bit_proof": 310, "wire/x86_loop_proof": 310, "wire/search": 230,
    "wire/evolve": 205, "wire/array_sum": 190, "wire/sum4": 185, "wire/synth_cert": 175,
    "wire/bit_laws": 100, "wire/rt_fork": 90, "wire/code_slot": 80, "wire/sym_gate": 65, "wire/rev": 65,
    "wire/sym_bool": 55, "wire/higher_order": 45, "wire/x86_regalloc": 45,
    "test/algebra.cases": 550, "test/checked.cases": 105, "test/guards.cases": 91,
    "test/methods.cases": 205, "test/trust.cases": 235, "test/hosted.cases": 125,
}


def suite_cost(path):
    return WEIGHTS.get(path.removeprefix("lib/").removesuffix(".test.disp"), 23)


def partitions(files, n):
    bins = [[] for _ in range(n)]
    load = [0] * n
    for path in sorted(files, key=lambda x: (-suite_cost(x), x)):
        i = min(range(n), key=load.__getitem__)
        bins[i].append(path)
        load[i] += suite_cost(path)
    return bins


def suites():
    files = [str(p.relative_to(ROOT)) for base in ("core", "lib")
             for p in (ROOT / base).rglob("*.test.disp")]
    files.extend(str(p.relative_to(ROOT)) for p in (ROOT / "test").glob("*.cases"))
    files.append("GRADUAL.disp")
    return files


def load_selected_suites(files_file: Path) -> list[str]:
    known = set(suites())
    selected = []
    seen = set()
    for raw in files_file.read_text(encoding="utf-8").splitlines():
        path = raw.strip()
        if not path:
            continue
        if path not in known:
            raise ValueError(f"unknown suite in {files_file}: {path!r}")
        if path not in seen:
            seen.add(path)
            selected.append(path)
    if not selected:
        raise ValueError(f"empty suite list in {files_file}")
    return selected


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("--shard", help="zero-based i/n over the library and checked source cases")
    parser.add_argument("--files-file", type=Path,
                        help="newline-delimited subset of known suites to partition and run with --shard")
    args = parser.parse_args()
    exe = args.compiler.resolve()
    if args.shard is None:
        if args.files_file is not None:
            parser.error("--files-file requires --shard")
        fixtures(exe)
        files = suites()
        for n in (1, 12, 14, len(files)):
            shards = partitions(files, n)
            if (not all(shards) or sorted(p for shard in shards for p in shard) != sorted(set(files))
                    or shards != partitions(reversed(files), n)):
                raise RuntimeError("incomplete, duplicated or unstable test shards")
    else:
        i, n = map(int, args.shard.split("/"))
        files = load_selected_suites(args.files_file) if args.files_file is not None else suites()
        if not 0 <= i < n <= len(files):
            parser.error("invalid or empty shard")
        for path in partitions(files, n)[i]:
            if path.endswith(".cases"):
                subprocess.run([sys.executable, "scripts/test-native-cases.py", exe, path], cwd=ROOT, check=True)
            else:
                check(exe, ["test", path])


if __name__ == "__main__":
    main()
