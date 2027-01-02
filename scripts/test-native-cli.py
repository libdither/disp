#!/usr/bin/env python
"""Exercise the native command line and its products outside the checkout."""

import hashlib
import os
import re
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory
import threading
from time import monotonic

ROOT = Path(__file__).resolve().parents[1]
IO = '''raw open use raw "lib/prelude.disp"
raw open use raw "lib/io.disp"
raw let eff_bind := IO.bind
'''
HELLO = '''open use "lib/surface.disp"
open use "lib/io.disp"
main : IO(Unit) := IO.bind(IO.args, {argv} =>
    IO.print(if (argv.is_nil) { "Hello, world!" } else { argv.head }))
'''
GREET = '''open use "lib/surface.disp"
open use "lib/list.disp"
rec greet_cat : List(Nat) -> List(Nat) -> List(Nat) := {xs, ys} =>
    if (xs.is_nil) { ys } else { cons(xs.head, greet_cat(xs.tail, ys)) }
greet : List(Nat) -> List(Nat) := {name} => greet_cat("Hello, ", name)
'''
IO_JIT = IO + '''raw open use raw "lib/list.disp"
raw let rec rev_drop_nl := {xs, acc} =>
    if (xs.is_nil) { acc }
    else {
        let c := xs.head
        if (c == 10) { rev_drop_nl(xs.tail, acc) }
        else { rev_drop_nl(xs.tail, cons(c, acc)) }
    }
raw solve := {xs} => rev_drop_nl(xs, [])
raw main := {
    args <- IO.args
    data <- if (args.is_nil) { IO.read_all } else { IO.pure(args.head) }
    IO.write_stdout(solve(data))
}
'''
IO_BUFIO = IO + '''raw open use raw "lib/list.disp"
raw open use raw "lib/wasm/u64.disp"
raw open use raw "lib/data/u64_ops.disp"
raw open use raw "lib/data/array.disp"
raw open use raw "lib/data/bytes.disp"
raw fill_wb := {k, out} => {
    let b1 := Array.set8(out, 0u, 87u)
    let b2 := Array.set8(b1, 1u, k)
    let b3 := Array.set8(b2, 2u, 10u)
    (3u, b3)
}
raw fill_ovf := {n, out} => {
    let out1 := Array.set8(out, 0u, 65u)
    (n, out1)
}
raw pipe_ovf := {n, inp, _, out} => {
    let out1 := Array.set8(out, 0u, Array.get8(inp, 0u))
    (n, out1)
}
raw scan_wsb := {_, inp, len} =>
    if (U64.is_zero(len)) { "0" }
    else { Bytes.u64_to_str(len + Array.get8(inp, 0u)) }
raw let rec up_go := {inp, i, n, out} =>
    if (U64.eq(i, n)) { (n, out) }
    else {
        let c := Array.get8(inp, i)
        let u := if (97u <= c && c <= 122u) { c - 32u } else { c }
        let out1 := Array.set8(out, i, u)
        up_go(inp, i + 1u, n, out1)
    }
raw pipe_up := {_, inp, len, out} => up_go(inp, 0u, len, out)
raw rec stream_wb := {rem, ch} =>
    if (is_zero(rem)) { IO.pure(t) }
    else {
        _ <- IO.write_buf(4u, ch, fill_wb)
        stream_wb(nat_pred(rem), ch + 1u)
    }
raw main := {
    args <- IO.args
    let mode := if (args.is_nil) { "wb" } else { args.head }
    if (mode == "wb") { IO.write_buf(4u, 65u, fill_wb) }
    else if (mode == "wsb") {
        res <- IO.with_stdin_buf(t, scan_wsb)
        IO.print(res)
    } else if (mode == "psb") {
        IO.pipe_stdin_buf(16u, t, pipe_up)
    } else if (mode == "psb0") {
        IO.pipe_stdin_buf(0u, t, pipe_up)
    } else if (mode == "wb_ovf") {
        IO.write_buf(1u, 9u, fill_ovf)
    } else if (mode == "wb_fb_ovf") {
        IO.write_buf(1u, 9u, {n, out} => fill_ovf(n, out))
    } else if (mode == "psb_ovf") {
        IO.pipe_stdin_buf(1u, 9u, pipe_ovf)
    } else if (mode == "psb_fb_ovf") {
        IO.pipe_stdin_buf(1u, 9u, {n, inp, len, out} => pipe_ovf(n, inp, len, out))
    } else if (mode == "wfb_ovf") {
        r <- IO.write_file_buf("box/ovf.out", 1u, 9u, fill_ovf)
        IO.print(r.fst)
    } else if (mode == "wfb_fb_ovf") {
        r <- IO.write_file_buf("box/fb_ovf.out", 1u, 9u, {n, out} => fill_ovf(n, out))
        IO.print(r.fst)
    } else if (mode == "wfb") {
        r <- IO.write_file_buf("box/buf.out", 4u, 67u, fill_wb)
        IO.print(r.fst)
    } else if (mode == "rfb") {
        r <- IO.with_file_buf("box/buf.out", t, scan_wsb)
        IO.print(if (r.fst == "Ok") { r.snd } else { r.fst })
    } else if (mode == "stream") {
        stream_wb(3, 65u)
    } else {
        IO.write_buf(4u, 66u, {k, out} => fill_wb(k, out))
    }
}
'''
PARTIAL = IO + '''raw open use raw "lib/list.disp"
raw open use raw "lib/x86/isa.disp"
raw open use raw "lib/x86/emit.disp"
raw open use raw "lib/wasm/u64.disp"
raw main := {
    let a := x86_emit_instr([])
    let b := a(0)
    first <- IO.pack_elf_dag("prefix.dag", [a])
    let code := b(XInstr.Ret)
    next <- IO.pack_elf_dag("suffix.dag", [b, a])
    let ids := next.snd.snd
    let valid := first.fst == "Ok" && next.fst == "Ok" &&
        ids.head != U64.of_nat(1) && ids.tail.head != U64.of_nat(1) &&
        ids.head != ids.tail.head && code == [195]
    IO.print(if (valid) { "forced" } else { "invalid" })
}
'''
WEAK_MEMO = IO + '''raw open use raw "lib/list.disp"
raw let rec rev := {xs, acc} =>
    if (xs.is_nil) { acc } else { rev(xs.tail, cons(xs.head, acc)) }
raw let work := {xs} => rev(xs, []).head == 250
raw main := {
    _ <- IO.perform("Runtime", "profile_to", "counters")
    args <- IO.args
    file <- IO.read_file("input")
    let keep := if (args.head == "drop") { [] } else { file.snd }
    _ <- IO.print(if (work(file.snd)) { "yes" } else { "no" })
    _ <- if (args.head == "reset") { IO.perform("Runtime", "reset_memo", t) } else { IO.gc_tick }
    again <- IO.read_file(if (args.head == "drop") { "changed" } else { "input" })
    let xs := if (again.fst == "Ok" && not(keep.is_nil)) { keep } else { again.snd }
    IO.print(if (work(xs)) { "yes" } else { "no" })
}
'''
BYTE_EQUALITY = IO + '''raw open use raw "lib/list.disp"
raw let rec check_bytes := {xs, ys, n} =>
    if (xs.is_nil) { ys.is_nil && n == 256 }
    else {
        xs.head == n && xs.head != succ(n) && xs.head != ys.head && xs.head != 256 &&
            check_bytes(xs.tail, ys.tail, succ(n))
    }
raw main := {
    asc <- IO.read_file("ascending")
    block <- IO.read_file("repeated")
    reset <- IO.perform("Runtime", "reset_memo", t)
    desc <- IO.read_file("descending")
    copy <- IO.write_file("copy", block.snd)
    let valid := block.fst == "Ok" && copy.fst == "Ok" &&
        asc.fst == "Ok" && reset.fst == "Ok" && desc.fst == "Ok" &&
        check_bytes(asc.snd, desc.snd, 0)
    IO.print(if (valid) { "equal" } else { "invalid" })
}
'''
ADD = '''raw open use raw "lib/prelude.disp"
raw open use raw "lib/wasm/isa.disp"
raw main := WFunc.new(2, 0, 0, [WInstr.LGet(0), WInstr.LGet(1), WInstr.Add])
'''


def checked_imports(tmp, run):
    def write(name, src):
        (tmp / name).write_text('open use "lib/surface.disp"\n' + src)

    # Both paths share nat. The private triple consumes a qualified export,
    # and the public result uses the other path through an open import.
    write("left.disp", '''open use "lib/nat.disp"
rec le_refl : {n : Nat} -> Eq(Nat.le(n, n), true) :=>
    if (is_zero(n)) { qed } else { le_refl(nat_pred(n)) }
''')
    write("right.disp", '''open use "lib/nat.disp"
rec mul : {a : Nat, b : Nat} -> Nat :=>
    if (is_zero(a)) { zero } else { Nat.add(b, mul(nat_pred(a), b)) }
''')
    write("diamond.disp", '''open use "left.disp"
let right := use "right.disp"
let triple : Nat -> Nat := {n} => right.mul(n, 3)
result : Nat := seq(le_refl(3), triple(4))
test result = 12
''')
    run("test", "--verify", "diamond.disp")

    # Canonicalizing a captured constructor must not walk its entire payload.
    (tmp / "huge.disp").write_text('''raw open use raw "lib/prelude.disp"
raw giant := 500000
raw boxed := t(giant)
raw giant_pair := t(giant, t)
''')
    (tmp / "capture.disp").write_text('''open use raw "lib/prelude.disp"
open use raw "huge.disp"
test is_succ(giant) = true
test is_succ(boxed.fst) = true
test is_leaf(giant_pair.snd) = true
''')
    run("test", "--profile", "capture.disp", extra={"DISP_MOD_CACHE": "0"})

    write("workers.disp", '''raw open use raw "lib/prelude.disp"
let privateVal : Nat := 0
unrelated : Nat := 1
raw rec copy : Nat -> Nat := {n} => if (is_zero(n)) { 0 } else { succ(copy(nat_pred(n))) }
wrapped : Nat -> Nat := {n} => succ(copy(n))
''')
    good = '''open use "workers.disp"
let original := use raw "workers.disp"
good : Nat -> Nat := {n} => wrapped(n)
test original.copy = copy
'''
    write("caller.disp", good)
    run("test", "--verify", "caller.disp")
    write("caller.disp", good + "bad : Empty := t\n")
    run("--verify", "caller.disp", code=1, error="kernel verification failed: bad")

    # Missing `_names` entries must fail fast with a hint naming the omitted typed helper.
    write("opaque_lib.disp", '''raw open use raw "lib/prelude.disp"
raw open use raw "lib/nat.disp"
raw rec opaque_id := {n} => if (is_zero(n)) { 0 } else { succ(opaque_id(nat_pred(n))) }
opaque_id_tot : Nat -> Nat := opaque_id
''')
    write("missing_names.disp", '''raw open use raw "lib/prelude.disp"
raw open use raw "lib/nat.disp"
raw open use "opaque_lib.disp"
bad_opaque : {n : Nat} -> Eq(opaque_id(n), opaque_id(n)) := {_n} => qed
''')
    run("--verify", "missing_names.disp", code=1,
        error="kernel verification failed: bad_opaque (missing typing facts in scope — add to _names: opaque_id_tot)")

    # Resuming after a verified prefix and diagnosing from scratch must agree.
    errors = "left_bad : Empty := t\nkeep : Nat := x\nright_bad : Empty := t\n"
    prefix = 'open use raw "lib/prover/tactics.disp"\nlet x : Nat := 16\n'
    for witness in ("x", "16 by p_check(1)"):
        write("failed.disp", prefix + f"consumer : Nat := {witness}\n" + errors)
        run("test", "--verify", "--profile", "failed.disp", code=1,
            error="kernel verification failed: left_bad, right_bad\n")

    # Reading the raw artifact first must not discharge the checked import.
    write("dual.disp", "raw impossible : Empty := t\n")
    write("reimport.disp", 'let early := use raw "dual.disp"\ntest early.impossible = t\n')
    run("test", "--verify", "reimport.disp")
    write("reimport.disp", 'let early := use raw "dual.disp"\nopen use "dual.disp"\n')
    run("--verify", "reimport.disp", code=1, error="kernel verification failed: impossible")

    write("base.disp", '''open use raw "lib/guards.disp"
guard(fn_equiv_guard(Nat)) rec copy : Nat -> Nat := {n} =>
    if (is_zero(n)) { zero } else { succ(copy(nat_pred(n))) }
''')
    for body, expected in [("n", {}), ("succ(n)", dict(code=1, error="rejected by its guard"))]:
        write("replace.disp", '''open use "base.disp"
let candidate : Nat -> Nat := {n} => ''' + body + '''
let rec same := {n} => if (is_zero(n)) { qed } else { same(nat_pred(n)) }
copy := { new := candidate; proof := same }
''')
        run("--verify", "replace.disp", **expected)

    write("fold.disp", '''open use raw "lib/guards.disp"
let elab_settings := cons(pair("seed_row", ROW_ELIM), elab_settings)
guard(fn_equiv_guard(Nat)) copy : Nat -> Nat :=
    tree_rec(0, t, {_l, r, _il, ir} => succ(ir(pair(r, qed))))
''')
    for row, body in [("ROW_ELIM", "n"), ("ROW_FULL", "n"), ("ROW_ELIM", "succ(n)")]:
        write("guarded.disp", '''open use "fold.disp"
let elab_settings := cons(pair("seed_row", ''' + row + '''), elab_settings)
let candidate : Nat -> Nat := {n} => ''' + body + '''
let same := tree_rec(qed, t, {_l, r, _il, ir} => ir(pair(r, qed)))
copy := { new := candidate; proof := same }
test copy(3) = 3
''')
        expected = {} if row == "ROW_ELIM" and body == "n" else dict(code=1, error="rejected by its guard")
        run("test", "--verify", "guarded.disp", **expected)


def stdin_verify_session(tmp, compiler, env, run):
    for argv, message in [
        (["test", "--stdin"], "--stdin requires --verify"),
        (["test", "--raw", "--stdin"], "--stdin requires --verify"),
        (["test", "--raw", "--verify", "--stdin"], "cannot use --raw and --verify together"),
        (["test", "--verify", "--stdin", "--shard=1/1"], "--stdin cannot be combined with --shard"),
        (["test", "--verify", "--stdin", "diamond.disp"], "--stdin does not accept path arguments"),
        (["test", "--verify", "--proof-policy=bogus", "diamond.disp"], "invalid proof policy scope"),
        (["test", "--verify", "--proof-policy=full|badshare", "diamond.disp"], "invalid proof policy share mode"),
        (["test", "--verify", "--proof-policy=full|auto|badextra", "diamond.disp"], "invalid proof policy extra-dep mode"),
    ]:
        run(*argv, code=2, error=message)

    def write(name, src):
        path = tmp / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text('open use "lib/surface.disp"\n' + src)

    def run_session(steps, expected_code, *args, extra=None):
        proc = subprocess.Popen(
            [compiler, "test", "--verify", "--stdin", "--profile", *args],
            stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, cwd=tmp, env=env | (extra or {}),
        )
        stderr_lines = []

        def drain():
            assert proc.stderr is not None
            for line in proc.stderr:
                stderr_lines.append(line)

        t = threading.Thread(target=drain, daemon=True)
        t.start()
        try:
            assert proc.stdin is not None and proc.stdout is not None
            for fn, path, expected in steps:
                if fn is not None:
                    fn()
                proc.stdin.write(path + "\n")
                proc.stdin.flush()
                got = proc.stdout.readline()
                if got.rstrip("\n") != expected:
                    raise AssertionError(f"stdin session expected {expected!r}, got {got!r}; stderr={''.join(stderr_lines)}")
            proc.stdin.write("\n")
            proc.stdin.flush()
            proc.stdin.close()
            code = proc.wait(timeout=60)
            t.join(timeout=10)
            if code != expected_code:
                raise AssertionError(f"stdin session exit {code} != {expected_code}; stderr={''.join(stderr_lines)}")
            return "".join(stderr_lines)
        finally:
            if proc.poll() is None:
                proc.kill()
                proc.wait(timeout=10)

    write("s_dep.disp", "val : Nat := 1\n")
    write("s_r1.disp", 'open use "s_dep.disp"\ntest val = 1\n')
    write("s_r2.disp", 'open use "s_dep.disp"\ntest val = 1\ntest succ(val) = 2\n')
    write("s_bad.disp", 'open use "s_dep.disp"\nbad : Empty := t\n')
    write("s_fail.disp", 'open use "s_dep.disp"\ntest val = 2\n')
    write("s_r3.disp", 'open use "s_dep.disp"\ntest val = 2\n')
    write("s_wrap.disp", 'open use "lib/nat.disp"\nwrap_sum : Nat := Nat.add(1, 2)\n')
    write("s_shadow.disp", 'open use "s_wrap.disp"\ntest wrap_sum = 3\n')

    # Clean all-pass session exits 0, emits per-test and per-decl verify_ns lines, and caches s_dep on request 2.
    err_ok = run_session([
        (None, "s_r1.disp", "RESULT 1 PASS 1 0 s_r1.disp"),
        (None, "s_r2.disp", "RESULT 2 PASS 2 0 s_r2.disp"),
    ], expected_code=0)
    if "test_ns s_r1.disp 1 " not in err_ok or "test_ns s_r2.disp 2 " not in err_ok:
        raise AssertionError(f"missing stdin profile lines: {err_ok}")
    dep_verifs = [ln for ln in err_ok.splitlines() if ln.startswith("verify_ns s_dep.disp val ")]
    if len(dep_verifs) != 1:
        raise AssertionError(f"expected s_dep.disp:val verified once across warm session, got {dep_verifs!r}")

    # Direct-first proof policy produces identical verified results on valid fixtures.
    run("test", "--verify", "--profile", "--proof-policy=direct:0:0,closure:0:0,full|full_share|stage_first", "s_r1.disp")

    # Mixed session verifies failed root isolation, source edit, resolution shadowing, and deletion invalidation.
    def edit_dep():
        write("s_dep.disp", "val : Nat := 2\n")

    def add_shadow():
        write("lib/nat.disp", "bad_shadow : Empty := t\n")

    def drop_shadow():
        (tmp / "lib/nat.disp").unlink()
        (tmp / "lib").rmdir()

    def delete_dep():
        (tmp / "s_dep.disp").unlink()

    err_mix = run_session([
        (None, "s_r1.disp", "RESULT 1 PASS 1 0 s_r1.disp"),
        (None, "s_bad.disp", "RESULT 2 FAIL 0 0 s_bad.disp"),
        (None, "s_fail.disp", "RESULT 3 FAIL 0 1 s_fail.disp"),
        (edit_dep, "s_r3.disp", "RESULT 4 PASS 1 0 s_r3.disp"),
        (None, "s_shadow.disp", "RESULT 5 PASS 1 0 s_shadow.disp"),
        (add_shadow, "s_shadow.disp", "RESULT 6 FAIL 0 0 s_shadow.disp"),
        (drop_shadow, "s_shadow.disp", "RESULT 7 PASS 1 0 s_shadow.disp"),
        (delete_dep, "s_r3.disp", "RESULT 8 FAIL 0 0 s_r3.disp"),
    ], expected_code=1)
    if "bad_shadow" not in err_mix or "cannot read" not in err_mix:
        raise AssertionError(f"missing expected invalidation diagnostics: {err_mix}")

    for name in ("one.disp", "two.disp"):
        write(name, "answer : Nat := 2\ntest answer = 2\n")
    err = run_session([
        (None, "one.disp", "RESULT 1 PASS 1 0 one.disp"),
        (None, "two.disp", "RESULT 2 PASS 1 0 two.disp"),
    ], expected_code=0)
    if "verify_reuse two.disp 1 0 1 0" not in err:
        raise AssertionError(("reused a different root", err))
    run("test", "--verify", "--stdin", stdin="one.disp\none.disp\n\n",
        output="RESULT 1 PASS 1 0 one.disp\nRESULT 2 PASS 1 0 one.disp\n")

    for path in ("older/a.disp", "current/b.disp"):
        write(path, "x : Nat := 1\ntest x = 1\n")
    err = run_session([
        (None, "older/a.disp", "RESULT 1 PASS 1 0 older/a.disp"),
        (None, "current/b.disp", "RESULT 2 PASS 1 0 current/b.disp"),
        (lambda: write("older/lib/surface.disp", "broken : Empty := t\n"),
         "current/b.disp", "RESULT 3 PASS 1 0 current/b.disp"),
    ], expected_code=0)
    if "verify_reuse current/b.disp 1 1 0 1" not in err:
        raise AssertionError(("an obsolete root resolution evicted the current batch", err))

    # A checked module can reach its own raw exports through another module.
    # This is how the standard library loads list operations from the surface barrel.
    write("dual-mode.disp", 'raw r := t\nopen use "mixed.disp"\ntest b = 1\n')
    write("mixed.disp", 'let raw_a := use raw "dual-mode.disp"\nb : Nat := 1\n')
    write("seed.disp", 'open use "mixed.disp"\ntest b = 1\n')
    err = run_session([
        (None, "seed.disp", "RESULT 1 PASS 1 0 seed.disp"),
        (None, "dual-mode.disp", "RESULT 2 PASS 1 0 dual-mode.disp"),
    ], expected_code=0, extra={"DISP_MOD_CACHE": "0"})
    if err.count("verify_ns mixed.disp b ") != 1:
        raise AssertionError(("unnecessary recheck through a raw import", err))

    cached_import_context(tmp, write, run)
    incremental_roots(write, run_session)


def cached_import_context(tmp, write, run):
    # The given's default imports B. B can load A with a fill, but importing B from unfilled A cycles.
    write("cycle-a.disp", 'given X : Any := use "cycle-b.disp"\na : Nat := 1\ntest a = 1\n')
    write("cycle-b.disp", 'let held := use "cycle-a.disp" { X := 1 }\nb : Nat := 1\n')
    write("cycle-seed.disp", 'open use "cycle-b.disp"\ntest b = 1\n')
    (tmp / "aliases").mkdir()
    absolute = tmp / "absolute.disp"
    write(absolute.name, f'given X : Any := use "{absolute}" {{ X := t }}\nx : Nat := 1\ntest x = 1\n')
    cache = {"DISP_MOD_CACHE_DIR": str(tmp / "context-cache")}
    flags = ("test", "--verify", "--profile")
    for enabled in ("0", "1"):
        env = cache | {"DISP_MOD_CACHE": enabled}
        run(*flags, "--stdin", stdin=("cycle-seed.disp\n./cycle-a.disp\naliases/../cycle-a.disp\n"
                                     "cycle-a.disp\nabsolute.disp\ncycle-seed.disp\n\n"),
            output=("RESULT 1 PASS 1 0 cycle-seed.disp\nRESULT 2 FAIL 0 0 ./cycle-a.disp\n"
                    "RESULT 3 FAIL 0 0 aliases/../cycle-a.disp\nRESULT 4 FAIL 0 0 cycle-a.disp\n"
                    "RESULT 5 FAIL 0 0 absolute.disp\nRESULT 6 PASS 1 0 cycle-seed.disp\n"),
            code=1, error="cycle-b.disp: import cycle: cycle-a.disp", extra=env)
        run(*flags, "./absolute.disp", code=1, error=f"import cycle: {absolute}", extra=env)
        run(*flags, "cycle-a.disp", code=1, error="cycle-b.disp: import cycle: cycle-a.disp", extra=env)
        run(*flags, "cycle-seed.disp", "cycle-a.disp", code=1,
            error="cycle-b.disp: import cycle: cycle-a.disp", extra=env)

    write("limited.disp", "ident : Nat -> Nat := {n} => n\n")
    write("use-limited.disp", 'open use "limited.disp"\ntest ident(2) = 2\n')
    run(*flags, "use-limited.disp", extra=cache)
    strict = "full:0:1"
    reason = "limited.disp: kernel verification failed"
    run(*flags, "--proof-policy=" + strict, "use-limited.disp", code=1, error=reason, extra=cache)
    env = cache | {"DISP_PROOF_POLICY": strict}
    run(*flags, "use-limited.disp", code=1, error=reason, extra=env)
    run(*flags, "--proof-policy=full", "use-limited.disp", extra=env)


def incremental_roots(write, run_session):
    root = "edited root.disp"

    def check(edits, *args):
        steps, expected = [], []
        failed = False
        for i, (source, result, counts) in enumerate(edits, 1):
            update = source if callable(source) else lambda src=source: write(root, src)
            steps.append((update, root, f"RESULT {i} {result} {root}"))
            failed |= result.startswith("FAIL")
            if counts is not None:
                total, hits, prefix = counts
                expected.append((total, hits, total - hits, prefix))
        err = run_session(steps, int(failed), *args)
        actual = [tuple(map(int, line.rsplit(" ", 4)[1:])) for line in err.splitlines()
                  if line.startswith(f"verify_reuse {root} ")]
        if actual != expected:
            raise AssertionError(("wrong root reuse", expected, actual, err))
        return err

    # A failed kernel check or test equation must leave the last passing revision intact.
    seed = "let x : Nat := 1\ny : Nat := x\ntest y = 1\n"
    more = seed + "z : Nat := succ(y)\ntest z = 2\n"
    changed = more.replace("succ(y)", "y")
    err = check([
        (seed, "PASS 1 0", (2, 0, 0)),
        (seed, "PASS 1 0", (2, 2, 2)),
        (more, "PASS 2 0", (3, 2, 2)),
        (more.replace("z : Nat", "z : Empty"), "FAIL 0 0", None),
        (more + "bad_a : Empty := t\nbad_b : Empty := t\n", "FAIL 0 0", None),
        (more, "PASS 2 0", (3, 3, 3)),
        (changed, "FAIL 1 1", (3, 2, 2)),
        (more, "PASS 2 0", (3, 3, 3)),
        (changed.replace("z = 2", "z = 1"), "PASS 2 0", (3, 2, 2)),
        (seed, "PASS 1 0", (2, 2, 2)),
    ])
    if not all(msg in err for msg in ("kernel verification failed: z", "bad_a, bad_b", "test #2 failed")):
        raise AssertionError(("wrong failure on root edit", err))
    if err.count(f"test_ns {root} 1 ") != 10 or err.count(f"verify_ns {root} x ") != 1:
        raise AssertionError(("tests must rerun and hits must skip search", err))

    # Equal values with different explicit proofs. Changing just the read
    # must relink z. Changing the proof on x must also relink its consumer.
    proofs = ('open use raw "lib/prover/tactics.disp"\n'
              'x : Nat := 1 by p_check(128)\ny : Nat := 1 by p_check(256)\nz : Nat := x\n')
    other = proofs.replace("z : Nat := x", "z : Nat := y")
    err = check([
        (proofs, "PASS 0 0", (3, 0, 0)),
        (other, "PASS 0 0", (3, 2, 2)),
        (proofs, "PASS 0 0", (3, 2, 2)),
        (proofs.replace("128", "129"), "PASS 0 0", (3, 1, 0)),
        (proofs.replace("128", "0"), "FAIL 0 0", None),
        (proofs.replace("128", "129"), "PASS 0 0", (3, 3, 3)),
    ])
    if "kernel verification failed: x" not in err:
        raise AssertionError(("invalid explicit proof accepted", err))

    # An explicit proof can use an earlier certificate without referring to its source name.
    imports = 'open use raw "lib/prover/tactics.disp"\n'
    premise, consumer = "let premise : Nat := 16\n", "consumer : Nat := 16 by p_check(1)\n"
    err = check([
        (imports + premise + consumer, "PASS 0 0", (2, 0, 0)),
        (imports + premise.replace("16", "15") + consumer, "FAIL 0 0", None),
        (imports + consumer + premise, "FAIL 0 0", None),
        (imports + premise + consumer, "PASS 0 0", (2, 2, 2)),
    ])
    if err.count("kernel verification failed: consumer") != 2 or " 1 2 by\n" not in err:
        raise AssertionError(("incorrect implicit certificate selection", err))

    # The consumer reads no name from the premise. Replay finds it by looking
    # for the identity function in the pool of previously verified certificates.
    setup = """open use raw "core/kernel.disp"
open use raw "core/sym_machine.disp"
let F := Fn(Unit, Unit)
let pure_pf := ProofOp.Pure_Check(128)
let pi_pf := ProofOp.Pi_Check(128).with_k(pure_pf)
let apply_pf := {fn} => {
    let sig := (v_conc(Unit), v_fork(v_leaf, v_conc(Unit)))
    let app := ProofOp.Pi_App(v_conc(fn), sig, v_sym(0), 128)
    ProofOp.Pi_Check(128).with_k(app.with_k((pure_pf, pure_pf)))
}
"""
    premise = "let subject : F := {x} => x by pi_pf\n"
    consumer = "consumer : F := {x} => x by apply_pf({z} => z)\n"
    err = check([
        (setup + premise + consumer, "PASS 0 0", (2, 0, 0)),
        (setup + premise.replace("{x} => x", "{_x} => t") + consumer, "FAIL 0 0", None),
        (setup + consumer + premise, "FAIL 0 0", None),
        (setup + consumer, "FAIL 0 0", None),
        (setup + premise + consumer, "PASS 0 0", (2, 2, 2)),
    ])
    if err.count("kernel verification failed: consumer") != 3:
        raise AssertionError(("stale implicit dependency", err))

    # A bundle can put an explicit witness around the internal hint label.
    # Preserve the stream's full environment by checking these batches cold.
    def bundled(name):
        return (setup + "let one : Nat := 1\n" + f"let name := {name}\n"
                'export bundle([bundle_entry(name, {x} => x, ("Some", F), [])])\n')

    wrapped = bundled('t(((t("CutHint"), "hint"), pi_pf))')
    check([
        (wrapped, "PASS 0 0", (2, 0, 0)),
        (wrapped + "next : F := {x} => x\n", "PASS 0 0", (3, 0, 0)),
        (wrapped, "PASS 0 0", (2, 0, 0)),
    ])

    frozen = "guard(freeze) x : Nat := 1\nx := 1\ntest x = 1\n"
    hint = "n : Nat := (t : Unit)\nm : Nat := n\ntest m = 0\n"
    err = check([
        (frozen, "PASS 1 0", (1, 0, 0)),
        (frozen.replace("x := 1", "x := 2"), "FAIL 0 0", None),
        (frozen, "PASS 1 0", (1, 1, 1)),
        (hint, "PASS 1 0", (3, 0, 0)),
        (hint.replace("Unit", "Empty"), "FAIL 0 0", None),
        (hint, "PASS 1 0", (3, 3, 3)),
    ])
    if "rejected by its guard: frozen" not in err or "kernel verification failed: n" not in err:
        raise AssertionError(("guard or inline annotation bypassed", err))

    mutual = """mutual {
    a : Nat -> Nat := {n} => if (is_zero(n)) { 0 } else { b(0) }
    b : Nat -> Nat := {n} => if (is_zero(n)) { 1 } else { a(0) }
}
test a(1) = 1
"""
    changed = mutual.replace("{ 1 }", "{ 2 }").replace("a(1) = 1", "a(1) = 2")
    check([
        (mutual, "PASS 1 0", (2, 0, 0)),
        (mutual, "PASS 1 0", (2, 2, 2)),
        (changed, "PASS 1 0", (2, 0, 0)),
        (mutual.replace("{ 1 }", "{ false }"), "FAIL 0 0", None),
        (changed, "PASS 1 0", (2, 2, 2)),
    ])

    ident = "let id : Nat -> Nat := {n} => n\ntest id(2) = 2\n"
    check([
        (seed, "PASS 1 0", (2, 0, 0)),
        (seed.replace("let x", "x"), "PASS 1 0", (2, 1, 0)),
        (seed, "PASS 1 0", (2, 1, 0)),
        ('let elab_settings := cons(("seed_depth", 6), elab_settings)\n' + seed, "PASS 1 0", (2, 0, 0)),
        ('let elab_settings := cons(("seed_fuel", 0), elab_settings)\n' + seed, "FAIL 0 0", None),
        (ident, "PASS 1 0", (1, 0, 0)),
        ('let elab_settings := cons(("seed_row", ROW_PURE), elab_settings)\n' + ident, "FAIL 0 0", None),
        ('let elab_settings := cons(("seed_eff_root", t), elab_settings)\n' + ident, "FAIL 0 0", None),
        (ident, "PASS 1 0", (1, 1, 1)),
    ])

    # Direct search can skip y across changes to x, but it still reads prior cut hints.
    branch = "x : Nat := 1\ny : Bool := false\nz : Nat := x\n"
    edit = branch.replace(":= 1", ":= 2")
    hinted = "let id := {n} => n\nlet marker : Unit := (id : Unit -> Unit)(0)\ntail : Nat := 2\n"
    # Only the label changes, leaving the type, value and certificate identical.
    tagged = bundled('(t("CutHint"), "hint")') + "tail : Nat := 2\n"
    plain = bundled('"hint"') + "tail : Nat := 2\n"
    check([
        (branch, "PASS 0 0", (3, 0, 0)),
        (edit, "PASS 0 0", (3, 1, 0)),
        (hinted, "PASS 0 0", (3, 0, 0)),
        (hinted.replace("Unit -> Unit", "Nat -> Nat"), "PASS 0 0", (3, 0, 0)),
        (plain, "PASS 0 0", (3, 0, 0)),
        (tagged, "PASS 0 0", (3, 1, 1)),
        (plain, "PASS 0 0", (3, 1, 1)),
    ], "--proof-policy=direct,closure,full")
    check([
        (branch, "PASS 0 0", (3, 0, 0)),
        (edit, "PASS 0 0", (3, 0, 0)),
    ], "--proof-policy=direct:0:1,full:0:1,direct")

    # A source mismatch invalidates the whole session, even if the edited
    # dependency elaborates to the same value or the root fails to verify.
    importing = 'open use "edit_dep.disp"\nq : Nat := x\nproof : Eq(q, 1) := qed\n'

    def dependency(source):
        def update():
            write("edit_dep.disp", source)
            write(root, importing)
        return update

    err = check([
        (dependency("x : Nat := 1\n"), "PASS 0 0", (2, 0, 0)),
        (importing, "PASS 0 0", (2, 2, 2)),
        (dependency("x : Nat := 1 // edit\n"), "PASS 0 0", (2, 0, 0)),
        (dependency("x : Nat := 2\n"), "FAIL 0 0", None),
        (dependency("x : Nat := 1\n"), "PASS 0 0", (2, 0, 0)),
    ])
    if "kernel verification failed: proof" not in err:
        raise AssertionError(("stale imported dependency", err))


def persistent_mod_cache_and_opaque(tmp, compiler, env, run):
    """Exercise Runtime.load_elf_dag, name-tagged opaque Eq theorems, and persistent disk caching."""
    # 1. Runtime.load_elf_dag roundtrip + negative validation checks
    dag_ok = tmp / "ldag_ok.dag"
    dag_empty = tmp / "ldag_empty.dag"
    dag_trunc = tmp / "ldag_trunc.dag"
    dag_badtag = tmp / "ldag_badtag.dag"
    dag_oob = tmp / "ldag_oob.dag"
    dag_missing = tmp / "ldag_missing.dag"
    dag_trunc.write_bytes(b"\x01\x02\x03")
    dag_badtag.write_bytes((3).to_bytes(8, "little"))
    dag_oob.write_bytes(((5 << 2) | 1).to_bytes(8, "little"))
    emp_sha = list(hashlib.sha256(b"").digest())
    trunc_sha = list(hashlib.sha256(b"\x01\x02\x03").digest())
    trunc_mask2_sha = list(hashlib.sha256(b"\x00\x00\x03").digest())
    ldag_prog = IO + f'''raw open use raw "lib/list.disp"
raw open use raw "lib/raw_util.disp"
raw open use raw "lib/wasm/u64.disp"
raw let sample := ("Tag", [1, 2, 3, 42], (t, t(t), (t(t), t)))
raw main := {{
    r1 <- IO.pack_elf_dag("{dag_ok}", [sample])
    let (k1, rids1) := r1.snd
    l1 <- IO.load_elf_dag("{dag_ok}", rids1.head)
    r2 <- IO.pack_elf_dag("{dag_empty}", [t, t(t)])
    let (_k2, rids2) := r2.snd
    l2a <- IO.load_elf_dag("{dag_empty}", rids2.head)
    l2b <- IO.load_elf_dag("{dag_empty}", rids2.tail.head)
    n0 <- IO.load_elf_dag("{dag_ok}", U64.zero)
    n1 <- IO.load_elf_dag("{dag_ok}", U64.add(k1, U64.of_nat(3)))
    n2 <- IO.load_elf_dag("{dag_trunc}", U64.one)
    n3 <- IO.load_elf_dag("{dag_badtag}", U64.of_nat(3))
    n4 <- IO.load_elf_dag("{dag_oob}", U64.of_nat(3))
    n5 <- IO.load_elf_dag("{dag_missing}", U64.one)
    n6 <- IO.load_elf_dag("{dag_ok}", ("bad", t))
    ls1 <- IO.load_elf_dag_sha("{dag_ok}", rids1.head, k1)
    dag_rf <- IO.read_file_sha("{dag_ok}", U64.zero)
    ls_badk <- IO.load_elf_dag_sha("{dag_ok}", rids1.head, U64.add(k1, U64.one))
    ls_emp <- IO.load_elf_dag_sha("{dag_empty}", rids2.head, U64.zero)
    rf_sha <- IO.read_file_sha("{dag_trunc}", U64.zero)
    rf_mask2 <- IO.read_file_sha("{dag_trunc}", U64.of_nat(2))
    rf_badp <- IO.read_file_sha("{dag_trunc}", U64.of_nat(99))
    let ls_ok := ls1.fst == "Ok" && ls1.snd.fst == sample &&
        dag_rf.fst == "Ok" && ls1.snd.snd == dag_rf.snd.snd &&
        ls_badk.fst == "Err" && ls_emp.fst == "Ok" && ls_emp.snd.fst == t && ls_emp.snd.snd == {emp_sha} &&
        rf_sha.fst == "Ok" && rf_sha.snd.fst == [1, 2, 3] && rf_sha.snd.snd == {trunc_sha} &&
        rf_mask2.fst == "Ok" && rf_mask2.snd.fst == [1, 2, 3] && rf_mask2.snd.snd == {trunc_mask2_sha} &&
        rf_badp.fst == "Err"
    let ok := r1.fst == "Ok" && l1.fst == "Ok" && l1.snd == sample && ls_ok &&
        l2a.fst == "Ok" && l2a.snd == t && l2b.fst == "Ok" && l2b.snd == t(t) &&
        n0.fst == "Err" && n1.fst == "Err" && n2.fst == "Err" &&
        n3.fst == "Err" && n4.fst == "Err" && n5.fst == "Err" && n6.fst == "Err"
    IO.print(if (ok) {{ "ldag_ok" }} else {{ "ldag_bad" }})
}}
'''
    run("run", "--raw", "--allow-all-io", "-e", ldag_prog, output="ldag_ok\n")

    # 1b. Forced copying GC (reset_memo) with surviving JIT partial (tree_eq(true))
    # verifies gc_copies >= 1 via Runtime.profile_to AND preserves ROOT_MEMO & equality.
    prof_file = tmp / "gc_part_prof.bin"
    gc_part_prog = IO + f'''raw open use raw "lib/prelude.disp"
raw let eq_true := tree_eq(true)
raw main := {{
    _ <- IO.perform("Runtime", "profile_to", "{prof_file}")
    let before := eq_true(true) && not(eq_true(false))
    _ <- IO.perform("Runtime", "reset_memo", t)
    _ <- IO.perform("Runtime", "reset_memo", t)
    let after := eq_true(true) && not(eq_true(false)) && tree_eq([1, 2], [1, 2]) && not(tree_eq([1, 2], [1, 3]))
    IO.print(if (before && after) {{ "gc_part_ok" }} else {{ "gc_part_bad" }})
}}
'''
    run("run", "--raw", "--allow-all-io", "-e", gc_part_prog, output="gc_part_ok\n")
    prof_bytes = prof_file.read_bytes()
    if len(prof_bytes) < 32:
        raise AssertionError(("missing Runtime.profile_to output", len(prof_bytes)))
    gc_copies = int.from_bytes(prof_bytes[8:16], "little")
    if gc_copies < 1:
        raise AssertionError(("expected at least 1 copying GC with surviving partial", gc_copies))

    # 2. Persistent verified-module disk cache + opaque non-rec Eq theorems
    cdir = tmp / "mod_cache_v1"
    cenv = env | {"DISP_MOD_CACHE": "1", "DISP_MOD_CACHE_DIR": str(cdir)}
    off_env = env | {"DISP_MOD_CACHE": "0", "DISP_MOD_CACHE_DIR": str(cdir)}

    def run_v(path, cur_env=cenv):
        p = subprocess.run([compiler, "test", "--verify", "--profile", str(path)],
                           text=True, capture_output=True, env=cur_env, cwd=tmp, timeout=210)
        decls = [ln[10:].rsplit(" ", 8)[0:2] for ln in p.stderr.splitlines() if ln.startswith("verify_ns ")]
        return p, decls

    mc_mod = tmp / "mc_mod.disp"
    mc_mod.write_text('''open use "lib/surface.disp"
let elab_settings := cons(("seed_row", [Cap.Pi]), elab_settings)
mc_val : Nat := 7
mc_refl_a : {x : Nat} -> Eq(x, x) := {x} => qed
mc_refl_b : {x : Nat} -> Eq(x, x) := {x} => qed
mc_caller : {x : Nat} -> Eq(x, x) := {x} => mc_refl_a(x)
''')
    mc_use = tmp / "mc_use.test.disp"
    mc_use.write_text(f'''open use "lib/surface.disp"
open use "{mc_mod}"
open use raw "core/sym_machine.disp"
root_refl : {{x : Nat}} -> Eq(x, x) := {{x}} => mc_caller(x)
test mc_val = 7
test mc_refl_a(0) = t
test mc_refl_b(0) = t
test root_refl(0) = t
test is_fix_val(v_conc(mc_refl_a)) = true
test (mc_refl_a == mc_refl_b) = false
''')
    p1, d1 = run_v(mc_use)
    if p1.returncode != 0 or not any(d[1] == "mc_val" for d in d1):
        raise AssertionError(("cold fill failed", p1.returncode, p1.stdout, p1.stderr, d1))
    if not list(cdir.glob("*.meta")) or not list(cdir.glob("*.dag")):
        raise AssertionError("persistent cache wrote no .meta/.dag files")

    # Warm hit in a fresh process: mc_mod is NOT re-verified, root_refl IS verified.
    p2, d2 = run_v(mc_use)
    if p2.returncode != 0 or any(d[1] == "mc_val" for d in d2) or not any(d[1] == "root_refl" for d in d2):
        raise AssertionError(("warm hit did not reuse mc_mod", p2.returncode, d2, p2.stderr))

    # Tampered target importing cached mc_mod must still fail kernel verification
    # (both ordinary bad Nat AND false opaque Eq theorem under Pi-only row).
    mc_bad = tmp / "mc_bad.test.disp"
    mc_bad.write_text(f'''open use "lib/surface.disp"
open use "{mc_mod}"
lie_val : Nat := false
''')
    p_bad, _ = run_v(mc_bad)
    if p_bad.returncode == 0 or "lie_val" not in p_bad.stderr:
        raise AssertionError(("tampered target was not rejected", p_bad.returncode, p_bad.stderr))
    mc_bad_eq = tmp / "mc_bad_eq.test.disp"
    mc_bad_eq.write_text(f'''open use "lib/surface.disp"
open use "{mc_mod}"
let elab_settings := cons(("seed_row", [Cap.Pi]), elab_settings)
lie_eq : {{x : Nat}} -> Eq(x, succ(x)) := {{x}} => qed
''')
    p_bad_eq, _ = run_v(mc_bad_eq)
    if p_bad_eq.returncode == 0 or "lie_eq" not in p_bad_eq.stderr:
        raise AssertionError(("false opaque Eq theorem was not rejected", p_bad_eq.returncode, p_bad_eq.stderr))

    # Edit imported module -> invalidates cache and detects both value change and ill-typed edit.
    mc_mod.write_text(mc_mod.read_text().replace("mc_val : Nat := 7", "mc_val : Nat := 8"))
    p_edit, d_edit = run_v(mc_use)
    if p_edit.returncode == 0 or not any(d[1] == "mc_val" for d in d_edit):
        raise AssertionError(("edit did not invalidate cache", p_edit.returncode, d_edit))
    mc_mod.write_text(mc_mod.read_text().replace("mc_val : Nat := 8", "mc_val : Nat := false"))
    p_ill, _ = run_v(mc_use)
    if p_ill.returncode == 0 or "mc_val" not in p_ill.stderr:
        raise AssertionError(("ill-typed edit did not fail", p_ill.returncode, p_ill.stderr))

    # Restore valid mc_mod, warm cache, corrupt all .dag files -> must detect SHA mismatch and recover.
    mc_mod.write_text(mc_mod.read_text().replace("mc_val : Nat := false", "mc_val : Nat := 7"))
    p_ok, _ = run_v(mc_use)
    if p_ok.returncode != 0:
        raise AssertionError(("restore failed", p_ok.returncode, p_ok.stderr))
    for dag_f in cdir.glob("*.dag"):
        dag_f.write_bytes(b"CORRUPTED")
    p_rec, d_rec = run_v(mc_use)
    if p_rec.returncode != 0 or not any(d[1] == "mc_val" for d in d_rec):
        raise AssertionError(("corrupt .dag fallback failed", p_rec.returncode, d_rec, p_rec.stderr))
    # Regenerated .dag must overwrite the corrupted copy so the next run hits cache cleanly.
    p_rec2, d_rec2 = run_v(mc_use)
    if p_rec2.returncode != 0 or any(d[1] == "mc_val" for d in d_rec2):
        raise AssertionError(("corrupt .dag was not healed on rewrite", p_rec2.returncode, d_rec2, p_rec2.stderr))

    # Truncated and tampered .meta files must be rejected and recompiled.
    mc_metas = [m for m in cdir.glob("*.meta") if f"P\t0\t{mc_mod.name}" in m.read_text().splitlines()]
    if not mc_metas:
        raise AssertionError("missing checked .meta entry for mc_mod")
    orig_meta = mc_metas[0].read_text()
    mc_metas[0].write_text("\n".join(orig_meta.splitlines()[:-1]) + "\n")
    p_trunc_m, d_trunc_m = run_v(mc_use)
    if p_trunc_m.returncode != 0 or not any(d[1] == "mc_val" for d in d_trunc_m):
        raise AssertionError(("truncated .meta was accepted", p_trunc_m.returncode, d_trunc_m))
    bad_meta = "f" * 64 + orig_meta[64:]
    mc_metas[0].write_text(bad_meta)
    p_tamp_m, d_tamp_m = run_v(mc_use)
    if p_tamp_m.returncode != 0 or not any(d[1] == "mc_val" for d in d_tamp_m):
        raise AssertionError(("tampered .meta digest was accepted", p_tamp_m.returncode, d_tamp_m))

    # Shadowing invalidation: local lib/option.disp shadows distribution lib/option.disp.
    shad = tmp / "mc_shad"
    shad.mkdir()
    (shad / "m.disp").write_text('open use "lib/surface.disp"\nopen use "lib/option.disp"\nsh_v : Bool := Option.is_some(Some(1))\n')
    (shad / "t.test.disp").write_text('open use "lib/surface.disp"\nopen use "m.disp"\ntest sh_v = true\n')
    p_sh1, _ = run_v(shad / "t.test.disp")
    if p_sh1.returncode != 0:
        raise AssertionError(("shadow baseline failed", p_sh1.returncode, p_sh1.stderr))
    (shad / "lib").mkdir()
    (shad / "lib" / "option.disp").write_text('open use "lib/surface.disp"\nbad_sh : Nat := false\n')
    p_sh2, _ = run_v(shad / "t.test.disp")
    if p_sh2.returncode == 0 or "bad_sh" not in p_sh2.stderr:
        raise AssertionError(("shadow did not invalidate cache", p_sh2.returncode, p_sh2.stderr))

    # Raw module disk caching: caches raw mode ("P\t1\t"), invalidates on edit,
    # and NEVER satisfies a checked import ("P\t0\t") of the same file.
    mc_raw = tmp / "mc_raw_only.disp"
    mc_raw.write_text('open use "lib/surface.disp"\nraw raw_tag := t\nbad_for_checked : Nat := false\n')
    mc_raw_use = tmp / "mc_raw_use.test.disp"
    mc_raw_use.write_text(f'open use "lib/surface.disp"\nopen use raw "{mc_raw}"\ntest raw_tag = t\n')
    p_r1, _ = run_v(mc_raw_use)
    if p_r1.returncode != 0:
        raise AssertionError(("raw cache cold fill failed", p_r1.returncode, p_r1.stderr))
    raw_metas = [m for m in cdir.glob("*.meta") if f"P\t1\t{mc_raw.name}" in m.read_text().splitlines()]
    if not raw_metas:
        raise AssertionError("raw import did not write a P\\t1\\t cache entry")
    p_r2, _ = run_v(mc_raw_use)
    if p_r2.returncode != 0:
        raise AssertionError(("raw cache warm hit failed", p_r2.returncode, p_r2.stderr))
    mc_raw_chk = tmp / "mc_raw_as_chk.test.disp"
    mc_raw_chk.write_text(f'open use "lib/surface.disp"\nopen use "{mc_raw}"\ntest raw_tag = t\n')
    p_rchk, _ = run_v(mc_raw_chk)
    if p_rchk.returncode == 0 or "bad_for_checked" not in p_rchk.stderr:
        raise AssertionError(("raw cache entry bypassed checked verification", p_rchk.returncode, p_rchk.stderr))
    mc_raw.write_text(mc_raw.read_text().replace("raw raw_tag := t", "raw raw_tag := t(t)"))
    p_redit, _ = run_v(mc_raw_use)
    if p_redit.returncode == 0:
        raise AssertionError(("raw cache did not invalidate on edit", p_redit.returncode, p_redit.stdout))

    # DISP_MOD_CACHE=0 bypasses the warm disk cache completely.
    p_off, d_off = run_v(mc_use, cur_env=off_env)
    if p_off.returncode != 0 or not any(d[1] == "mc_val" for d in d_off):
        raise AssertionError(("DISP_MOD_CACHE=0 did not bypass cache", p_off.returncode, d_off))


def exercise(compiler, tmp):
    seen = {}
    for name, label in re.findall(r"^raw let (LBL_\w+) := (\d+)", (ROOT / "lib/x86/elf64.disp").read_text(), re.M):
        if label in seen:
            raise AssertionError(f"duplicate assembly label {label}: {name} and {seen[label]}")
        seen[label] = name
    env = dict(DISP_ROOT=str(ROOT), PATH="/nonexistent", FIXTURE="provided")

    def run(*args, exe=compiler, code=0, output=None, error=None, stdin="", extra=None):
        start = monotonic()
        p = subprocess.run([exe, *args], input=stdin, text=True, capture_output=True,
                           env=env | (extra or {}), cwd=tmp, timeout=210)
        print(f"{exe.name} {str(args[0])[:30] if args else ''} {monotonic()-start:.3f}s", flush=True)
        if (p.returncode != code or (output is not None and p.stdout != output)
                or (error is not None and error not in p.stderr)):
            raise AssertionError((args, p.returncode, p.stdout, p.stderr))
        return p.stdout

    def raw(body, *args, **kwargs):
        return run("run", "--raw", "-e", IO + "raw main := " + body, *args, **kwargs)

    def build(src, out, *args):
        path = tmp / out
        run("build", "-e", src, "-o", out, *args)
        image = path.read_bytes()
        if not image.startswith(b"\x7fELF") or not os.access(path, os.X_OK):
            raise AssertionError(f"missing executable {path}")
        return path

    if "disp build" not in run("--help"):
        raise AssertionError("missing command list")
    for argv, message in [
        (["run", "a", "b"], "duplicate input"),
        (["run", "-e", "t", "file"], "expected one source"),
        (["run", "file", "--allow-all-io=false"], "invalid option"),
        (["run", "file", "--record-io=a", "--replay-io=b"], "choose record"),
        (["build", "--target=undefined", "file"], "unsupported build target"),
        (["build", "--raw", "--certify", "file"], "cannot request certification"),
    ]:
        run(*argv, code=2, error=message)

    checked_imports(tmp, run)
    stdin_verify_session(tmp, compiler, env, run)
    persistent_mod_cache_and_opaque(tmp, compiler, env, run)

    # Both a checked root and a standalone IO image must see only their own arguments.
    run("run", ROOT / "examples/hello.disp", output="Hello, world!\n")
    run("run", ROOT / "examples/echo.disp", stdin="checked\nignored\n", output="checked\n")
    (tmp / "hello.disp").write_text(HELLO)
    run("run", "hello.disp", "--", "passed", output="passed\n")
    loop = IO + "raw rec forever := {n} => forever(succ(n))\nraw main := forever(t)\n"
    run("run", "--raw", "-e", loop, code=1, error="disp: evaluator stack limit")
    show = IO + 'raw let r_n := 42\nraw r_text := "abc"\nraw main := IO.print("effect")\n'
    run("--print=r_*,r_n", "--raw", "-e", show, output='r_n = 42\nr_text = "abc"\n')
    run("run", "--print", "missing", "--raw", "-e", show, code=1, error="missing binding")
    run("run", "--print=main", "--entry=main", "-e", show, code=2, error="printing bindings")
    bad = HELLO[:HELLO.index("IO.bind")] + "42\n"
    run("-e", bad, code=1, error="main")
    hello = build(HELLO, "hello", "--certify")
    run(exe=hello, output="Hello, world!\n")
    run("native", exe=hello, output="native\n")
    run("legacy", code=2, error="usage: disp legacy")
    run("legacy", "nope", code=2, error="unknown subcommand")
    run("legacy", "build", "-e", HELLO, "-o", "hello_legacy")
    run("legacy-ok", exe=tmp / "hello_legacy", output="legacy-ok\n")
    io_jit_out = run("build", "--raw", "-e", IO_JIT, "-o", "io_jit")
    if "1 @x86 views" not in io_jit_out:
        raise AssertionError(f"expected --mode=io to embed user @x86 view: {io_jit_out!r}")
    io_jit = tmp / "io_jit"
    run("ab\ncd", exe=io_jit, output="dcba")
    run(exe=io_jit, stdin="AC\nGT\n", output="TGCA")
    io_bufio_out = run("build", "--raw", "-e", IO_BUFIO, "-o", "io_bufio")
    if "5 @x86 views" not in io_bufio_out:
        raise AssertionError(f"expected --mode=io to embed 5 BufIO @x86 views: {io_bufio_out!r}")
    io_bufio = tmp / "io_bufio"
    run("wb", exe=io_bufio, output="WA\n")
    run("wsb", exe=io_bufio, stdin="abc", output="100\n")
    run("psb", exe=io_bufio, stdin="hi!\n", output="HI!\n")
    run("psb0", exe=io_bufio, stdin="auto-sized!\n", output="AUTO-SIZED!\n")
    run("wb_ovf", exe=io_bufio, code=125, output="")
    run("wb_fb_ovf", exe=io_bufio, code=125, output="")
    run("psb_ovf", exe=io_bufio, stdin="x", code=125, output="")
    run("psb_fb_ovf", exe=io_bufio, stdin="x", code=125, output="")
    run("run", "--raw", "-e", IO_BUFIO, "--", "wb_ovf", code=125, output="")
    run("run", "--raw", "-e", IO_BUFIO, "--", "psb_ovf", stdin="x", code=125, output="")
    run("fb", exe=io_bufio, output="WB\n")
    run("stream", exe=io_bufio, output="WA\nWB\nWC\n")
    (tmp / "box").mkdir(exist_ok=True)
    run("wfb", exe=io_bufio, code=1, error="capability denied")
    io_bufio_fs = build(IO_BUFIO, "io_bufio_fs", "--raw", "--allow-read=box", "--allow-write=box")
    run("wfb", exe=io_bufio_fs, output="Ok\n")
    if (tmp / "box" / "buf.out").read_text() != "WC\n":
        raise AssertionError(f"unexpected write_file_buf content: {(tmp / 'box' / 'buf.out').read_text()!r}")
    run("wfb_ovf", exe=io_bufio_fs, output="Err\n")
    if (tmp / "box" / "ovf.out").exists():
        raise AssertionError("write_file_buf created file on out_len > cap_bytes overflow")
    run("wfb_fb_ovf", exe=io_bufio_fs, output="Err\n")
    if (tmp / "box" / "fb_ovf.out").exists():
        raise AssertionError("write_file_buf fallback created file on out_len > cap_bytes overflow")
    run("run", "--raw", "--allow-write=box", "-e", IO_BUFIO, "--", "wfb_ovf", output="Err\n")
    if (tmp / "box" / "ovf.out").exists():
        raise AssertionError("disp run write_file_buf created file on out_len > cap_bytes overflow")
    run("rfb", exe=io_bufio_fs, output="90\n")
    run("rfb", exe=io_bufio, code=1, error="capability denied")
    greeter = build(GREET, "greet", "--entry=greet", "--mode=str", "--arg=world!\n", "--certify")
    run(exe=greeter, output="Hello, world!\n")
    if not 1000 < greeter.stat().st_size < 32768:
        raise AssertionError("unexpected size for native tree entry")
    inc = 'raw open use raw "lib/prelude.disp"\nraw increment := {x} => succ(x)'
    four = build(inc, "four", "--raw", "--entry=increment", "--mode=nat", "--nat-arg=3")
    run(exe=four, code=4, output="")
    (tmp / "ascending").write_bytes(bytes(range(256)))
    (tmp / "descending").write_bytes(bytes(reversed(range(256))))
    # Cons cells with identical left children and right ids 2,391,411 apart
    # collide in the same 22-bit bucket for some starting ids. Keep the whole
    # chain live across collection. A signature alone would truncate the file.
    repeated = bytes(2_400_000) + b"tail"
    (tmp / "repeated").write_bytes(repeated)
    run(exe=build(BYTE_EQUALITY, "compare", "--raw", "--allow-all-io"), output="equal\n")
    assert (tmp / "copy").read_bytes() == repeated
    # Each reversal crosses the collection threshold. Reading through IO
    # twice keeps the applications separate even under constant folding.
    (tmp / "input").write_bytes(bytes(range(251)) * 140)
    (tmp / "changed").write_bytes(bytes(reversed(range(251))) * 140)
    memo = build(WEAK_MEMO, "memo", "--raw", "--allow-all-io")
    for mode, copies in (("keep", 1), ("drop", 2), ("reset", 3)):
        expected = "yes\nno\n" if mode == "drop" else "yes\nyes\n"
        run(mode, exe=memo, output=expected, extra={"DISP_ELF_GC_THRESHOLD": "200000"})
        # The second counter is Cheney collections. A live input hits after
        # one copy. A dead input needs fresh work. Reset also forces a copy.
        actual = int.from_bytes((tmp / "counters").read_bytes()[8:16], "little")
        assert actual == copies, (mode, actual, copies)
    run("run", "--raw", "--allow-all-io", "-e", PARTIAL, output="forced\n")
    run("build", "--raw", "-e", ADD, "--target=wasm", "-o", "add.wasm")
    if (tmp / "add.wasm").read_bytes()[:8] != b"\0asm\1\0\0\0":
        raise AssertionError("invalid Wasm header")
    desc = run("build", "--raw", "-e", inc, "--entry=increment", "--emit-dag", "-o", "inc.dag")
    size = (tmp / "inc.dag").stat().st_size
    # The canonical image reserves ids 1 (leaf) and 2 (succ), with no payload.
    if not desc.startswith("root 2\n") or size != 0:
        raise AssertionError((size, desc))
    desc = run("build", "--raw", "-e", ADD, "--emit-dag", "-o", "add.dag")
    size = (tmp / "add.dag").stat().st_size
    if not desc.startswith("root ") or size % 8 or not 3 <= int(desc.split()[1]) < 3 + size // 8:
        raise AssertionError((size, desc))

    # Scoped paths, stdin, environment and replay. No dependency on a host executor.
    (tmp / "box").mkdir(exist_ok=True)
    (tmp / "box" / "in").write_text("content")
    (tmp / "outside").write_text("private")
    (tmp / "box" / "link").symlink_to(tmp / "outside")
    read = 'IO.bind(IO.read_file("{}"), {{r}} => IO.print(r.fst))'
    raw(read.format("box/in"), code=1, error="capability denied")
    raw(read.format("box/in"), "--allow-read=box", output="Ok\n")
    raw(read.format("box/../outside"), "--allow-read=box", code=1, error="capability denied")
    raw(read.format("outside"), "--allow-read=out", code=1, error="capability denied")
    raw(read.format("box/link"), "--allow-read=box", output="Err\n")
    raw('IO.bind(IO.write_file("box/link", "test"), {r} => IO.print(r.fst))',
        "--allow-write=box", output="Err\n")
    if (tmp / "outside").read_text() != "private":
        raise AssertionError("scoped write followed a symlink")
    env_read = 'IO.bind(IO.get_env("FIXTURE"), {r} => IO.print(r.snd))'
    raw(env_read, "--allow-env=FIX", code=1, error="capability denied")
    raw(env_read, "--allow-env=FIXTURE", output="provided\n")
    raw("IO.bind(IO.read_line, IO.print)", stdin="line\nnext\n", output="line\n")
    raw("IO.bind(IO.read_all, IO.write_stdout)", stdin="one\ntwo", output="one\ntwo")
    raw('IO.bind(IO.write_stdout("abc"), {n} => IO.print(if (n == 3) { "ok" } else { "wrong" }))',
        output="abcok\n")
    body = 'IO.bind(IO.write_file("box/out", "ok"), {r} => IO.print(r.fst))'
    raw(body, "--allow-write=box", "--record-io=events", output="Ok\n")
    if (tmp / "box/out").read_text() != "ok":
        raise AssertionError("missing write")
    (tmp / "box/out").unlink()
    raw(body, "--replay-io=events", output="")
    if (tmp / "box/out").exists():
        raise AssertionError("replay repeated a side effect")
    raw(body.replace('"ok"', '"no"'), "--replay-io=events", code=1, error="mismatch")
    log = tmp / "events"
    events = log.read_bytes()
    log.write_bytes(events[:-1])
    raw(body, "--replay-io=events", code=1, error="mismatch")
    log.write_bytes(events + b"\0")
    raw(body, "--replay-io=events", code=1, error="unconsumed")
    print("Native CLI fixtures passed")


if __name__ == "__main__":
    with TemporaryDirectory(prefix="disp-cli-") as temp:
        exercise(Path(sys.argv[1]).resolve(), Path(temp))
