#!/usr/bin/env python
"""Check a freshly bootstrapped compiler. Use scripts/capped.sh locally."""
import argparse
from pathlib import Path
import os
import resource
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]


def check(exe, args, reject=None, expected_exit=1):
    start = time.monotonic()
    command = ["test", "--profile", *args[1:]] if args[0] == "test" else args
    result = subprocess.run([exe, *command], env=dict(os.environ, DISP_ROOT=str(ROOT)),
                            cwd=ROOT, text=True, capture_output=True, timeout=1200)
    elapsed = time.monotonic() - start
    rss = resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss
    print(f"{' '.join(map(str, args))} {elapsed:.2f}s, child peak so far {rss / 1024:.0f} MiB", flush=True)
    print(result.stdout, end="")
    tests = []
    for line in result.stderr.splitlines():
        if line.startswith("test_ns "):
            path, index, begin, end = line[8:].rsplit(" ", 3)
            tests.append(((int(end) - int(begin)) / 1e6, path, index))
        else:
            print(line)
    for ms, path, i in sorted(tests, reverse=True):
        print(f"  {path} test {i} {ms:.3f} ms")
    if reject is not None:
        if result.returncode != expected_exit or reject not in result.stderr:
            raise RuntimeError(f"expected rejection naming {reject!r}, got {result.returncode}")
    elif result.returncode:
        raise RuntimeError(f"exit {result.returncode} on {args}")
    elif args[0] == "test":
        for path in args[1:]:
            if f"PASS {path} (" not in result.stdout + result.stderr:
                raise RuntimeError(f"no result for {path}")
    return tests


def fixtures(exe):
    with tempfile.TemporaryDirectory() as tmp:
        bad = Path(tmp) / "bad.disp"
        root = Path(tmp) / "root.test.disp"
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
        check(exe, ["self-build", "--memoize=missing", "-o", root], "unknown compiler view", 2)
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
        check(exe, ["test", "core/kernel.test.disp", "core/power_kernels.test.disp"])
        check(exe, ["test", "lib/frontend/module.test.disp", "lib/frontend/parse.test.disp",
                    "lib/tests/native_sugar.test.disp"])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("--shard", help="zero-based i/n over the complete library")
    args = parser.parse_args()
    exe = args.compiler.resolve()
    if args.shard is None:
        fixtures(exe)
    else:
        i, n = map(int, args.shard.split("/"))
        files = sorted(str(p.relative_to(ROOT)) for p in (ROOT / "lib").rglob("*.test.disp"))
        if not 0 <= i < n <= len(files):
            parser.error("invalid or empty shard")
        for path in files[i::n]:
            check(exe, ["test", path])


if __name__ == "__main__":
    main()
