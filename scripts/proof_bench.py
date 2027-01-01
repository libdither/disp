#!/usr/bin/env python
"""Benchmark verified declarations and edits in a native Disp session."""

from __future__ import annotations

import argparse
from collections import Counter
import json
import os
from pathlib import Path
import re
import select
import statistics
import subprocess
import tempfile
from time import monotonic, perf_counter_ns

from perf import parse_stderr_telemetry, rel_path

ROOT = Path(__file__).resolve().parents[1]
DISP = Path(os.environ.get("DISP_NATIVE") or ROOT / ".disp-cache/native/disp")


class VerifySession:
    """Read both streams in order so each RESULT ends exactly one request's profile."""

    def __init__(self, disp: Path, root: Path = ROOT, policy: str = "", cache_dir: Path | None = None,
                 mod_cache: bool = True, req_timeout_s: int = 180, session_timeout_s: int = 900,
                 mem_max: str = "3G", swap_max: str = "256M"):
        self.root = Path(root).resolve()
        self.env = dict(os.environ, DISP_ROOT=str(self.root), DISP_MOD_CACHE="1" if mod_cache else "0",
                        DISP_MEM_MAX=mem_max, DISP_SWAP_MAX=swap_max, DISP_TIMEOUT="0")
        if cache_dir is not None:
            self.env["DISP_MOD_CACHE_DIR"] = str(Path(cache_dir).resolve())
        self.cmd = [str(ROOT / "scripts/capped.sh"), "timeout", "--kill-after=5s", str(session_timeout_s),
                    str(Path(disp).resolve()), "test", "--verify", "--stdin", "--profile"]
        if policy:
            self.cmd.append(f"--proof-policy={policy}")
        self.req_timeout_s = req_timeout_s
        self.ordinal = 0
        self.rejected = False
        self.peak_rss_mb = None

    def __enter__(self):
        self.proc = subprocess.Popen(self.cmd, cwd=self.root, env=self.env, stdin=subprocess.PIPE,
                                     stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        return self

    def _reap(self) -> int:
        if self.proc.returncode is None:
            _, status, usage = os.wait4(self.proc.pid, 0)
            self.proc.returncode = os.waitstatus_to_exitcode(status)
            self.peak_rss_mb = round(usage.ru_maxrss / 1024, 1)
        return self.proc.returncode

    def _read(self, deadline: float) -> bytes:
        remaining = deadline - monotonic()
        if remaining <= 0 or not select.select([self.proc.stdout], [], [], remaining)[0]:
            raise TimeoutError(f"verification timed out at request {self.ordinal}")
        chunk = os.read(self.proc.stdout.fileno(), 65536)
        if not chunk and self._reap() == 124:
            raise TimeoutError(f"verification session exceeded its limit at request {self.ordinal}")
        return chunk

    def request(self, path: str | Path) -> dict:
        name = str(path)
        if not name or "\n" in name or "\r" in name:
            raise ValueError("expected a nonempty, single-line file name")
        self.ordinal += 1
        start = perf_counter_ns()
        deadline = monotonic() + self.req_timeout_s
        try:
            self.proc.stdin.write(os.fsencode(name) + b"\n")
            self.proc.stdin.flush()
        except BrokenPipeError:
            if self._reap() == 124:
                raise TimeoutError(f"verification session expired before request {self.ordinal}") from None
            raise RuntimeError(f"verification session exited with {self.proc.returncode}") from None
        buf = b""
        lines = []
        while True:
            chunk = self._read(deadline)
            if not chunk:
                raise RuntimeError(f"session exited with {self.proc.returncode} before RESULT {self.ordinal}: "
                                   f"{lines[-5:]} {buf!r}")
            *complete, buf = (buf + chunk).split(b"\n")
            for i, data in enumerate(complete):
                line = data.decode()
                if not line.startswith("RESULT "):
                    lines.append(line)
                    continue
                fields = line.split(" ", 5)
                if (len(fields) != 6 or fields[1] != str(self.ordinal) or fields[5] != name
                        or fields[2] not in ("PASS", "FAIL") or not all(x.isdecimal() for x in fields[3:5])
                        or (fields[2] == "PASS" and fields[4] != "0") or i + 1 != len(complete) or buf):
                    raise RuntimeError(f"unexpected RESULT {self.ordinal} for {name!r}: {line!r}")
                ok = fields[2] == "PASS"
                self.rejected |= not ok
                return dict(ok=ok, tests_passed=int(fields[3]), tests_failed=int(fields[4]),
                            wall_ns=perf_counter_ns() - start, lines=lines)

    def __exit__(self, exc_type, exc, tb):
        try:
            if exc_type is None:
                self.proc.stdin.close()
                trailing = self._read(monotonic() + 30)
                if trailing or self.proc.returncode != int(self.rejected):
                    raise RuntimeError(f"unexpected session exit {self.proc.returncode}: {trailing[:500]!r}")
        finally:
            if self.proc.returncode is None:
                self.proc.terminate()
                self._reap()
            self.proc.stdout.close()
            self.proc.stdin.close()


def profile_request(session: VerifySession, path: str) -> dict:
    result = session.request(path)
    profile = parse_stderr_telemetry(result.pop("lines"))
    top = profile["top_decls"]
    slowest = None
    if top:
        row = top[0]
        slowest = dict(row, decl=f"{Path(row['module']).name}:{row['decl']}")
    return dict(result, path=path, error="\n".join(profile["stderr_tail"]) if not result["ok"] else None,
                wall_s=round(result["wall_ns"] / 1e9, 5), decls=profile["decls"],
                target_decls=profile["by_module"].get(rel_path(path), {}).get("decls", 0),
                search_ms=profile["search_s"] * 1000, check_ms=profile["check_s"] * 1000,
                extra_ms=profile["extra_s"] * 1000, stages=profile["stage_counts"], slowest=slowest,
                reuse=profile.get("reuse"))


def eval_cohort(disp: Path, policy: str, cohort_name: str, modules: list[str],
                req_timeout_s: int = 180, session_timeout_s: int = 900,
                preload: list[str] | None = None, mod_cache: bool = True,
                cache_dir: Path | None = None) -> dict:
    t0 = perf_counter_ns()
    per_mod = []
    preload_res = []
    all_ok = True
    error = None
    try:
        with VerifySession(disp, policy=policy, req_timeout_s=req_timeout_s, session_timeout_s=session_timeout_s,
                          mod_cache=mod_cache, cache_dir=cache_dir) as sess:
            for p in (preload or []):
                r = profile_request(sess, p)
                preload_res.append(r)
                if not r["ok"]:
                    all_ok = False
                    error = f"preload {p}: {r.get('error')}"
                    break
            if all_ok:
                for m in modules:
                    r = profile_request(sess, m)
                    per_mod.append(r)
                    if not r["ok"]:
                        all_ok = False
                        error = f"{m}: {r.get('error')}"
                        break
    except (OSError, RuntimeError, ValueError) as exc:
        all_ok = False
        error = str(exc)

    total_wall_s = (perf_counter_ns() - t0) / 1e9
    target_wall_s = sum(r["wall_s"] for r in per_mod)
    stages = Counter()
    for r in per_mod:
        stages.update(r.get("stages", {}))
    return {
        "cohort": cohort_name,
        "policy": policy,
        "ok": all_ok,
        "error": error,
        "wall_s": round(target_wall_s if preload else total_wall_s, 4),
        "session_wall_s": round(total_wall_s, 4),
        "preload_wall_s": round(sum(r["wall_s"] for r in preload_res), 4),
        "decls": sum(r.get("decls", 0) for r in per_mod),
        "target_decls": sum(r.get("target_decls", 0) for r in per_mod),
        "search_ms": round(sum(r.get("search_ms", 0.0) for r in per_mod), 2),
        "check_ms": round(sum(r.get("check_ms", 0.0) for r in per_mod), 2),
        "extra_ms": round(sum(r.get("extra_ms", 0.0) for r in per_mod), 2),
        "stages": dict(stages),
        "modules": per_mod,
    }


def eval_warm_single_change(disp: Path, policy: str, req_timeout_s: int = 240,
                            mod_cache: bool = True, cache_dir: Path | None = None) -> dict:
    """Measure independent new proofs against preloaded imports."""
    with tempfile.TemporaryDirectory(prefix="proof-warm-") as td:
        td_path = Path(td)

        def imports(*names: str) -> str:
            return "".join(f'open use "{ROOT}/lib/{name}.disp"\n' for name in names)

        word = imports("surface", "wire/word_laws")
        bit = word + imports("wire/bit_laws")
        bridge = bit + imports("wire/bit_expr", "wire/graph", "wire/bit_cong", "wire/bit_specs")
        warmup = td_path / "00_warmup.disp"
        warmup.write_text(bridge + "test 1 = 1\n")
        preload = [str(warmup)]
        snippets = [
            (
                "exp_xor_comm",
                bridge + '''let bx : BitExpr := BitExpr.BVar(0)
let e1 : BitExpr := BitExpr.BXor(bx, clear_lsb_expr)
let e2 : BitExpr := BitExpr.BXor(clear_lsb_expr, bx)
exp_sq : {d : Nat} -> SimSquare(Nat -> Word(d), Word(d), BitExpr, Nat -> Word(d), Word(d),
    {rho} => bit_eval(d, rho, e1), {rho} => rho,
    {code, rho} => bit_eval(d, rho, code), {_rho, v} => v, e2) :=
    {d} => bit_sim_square(d, e1, e2, {rho} => bit_xor_swap(d, rho, bx, bx, clear_lsb_expr, clear_lsb_expr,
        bit_refl_sound(d, rho, bx), bit_refl_sound(d, rho, clear_lsb_expr)))
test 1 = 1
''',
            ),
            (
                "exp_and_comm",
                bridge + '''let bx : BitExpr := BitExpr.BVar(0)
let e1 : BitExpr := BitExpr.BAnd(bx, isolate_lsb_expr)
let e2 : BitExpr := BitExpr.BAnd(isolate_lsb_expr, bx)
exp_sq : {d : Nat} -> SimSquare(Nat -> Word(d), Word(d), BitExpr, Nat -> Word(d), Word(d),
    {rho} => bit_eval(d, rho, e1), {rho} => rho,
    {code, rho} => bit_eval(d, rho, code), {_rho, v} => v, e2) :=
    {d} => bit_sim_square(d, e1, e2, {rho} => bit_and_swap(d, rho, bx, bx, isolate_lsb_expr, isolate_lsb_expr,
        bit_refl_sound(d, rho, bx), bit_refl_sound(d, rho, isolate_lsb_expr)))
test 1 = 1
''',
            ),
            (
                "exp_nested_xor_and",
                bridge + '''let bx : BitExpr := BitExpr.BVar(0)
let x1 : BitExpr := BitExpr.BXor(bx, clear_lsb_expr)
let x2 : BitExpr := BitExpr.BXor(clear_lsb_expr, bx)
let a1 : BitExpr := BitExpr.BAnd(bx, isolate_lsb_expr)
let a2 : BitExpr := BitExpr.BAnd(isolate_lsb_expr, bx)
let e1 : BitExpr := BitExpr.BAdd(x1, a1)
let e2 : BitExpr := BitExpr.BAdd(x2, a2)
exp_sq : {d : Nat} -> SimSquare(Nat -> Word(d), Word(d), BitExpr, Nat -> Word(d), Word(d),
    {rho} => bit_eval(d, rho, e1), {rho} => rho,
    {code, rho} => bit_eval(d, rho, code), {_rho, v} => v, e2) :=
    {d} => bit_sim_square(d, e1, e2, {rho} => bit_add_cong(d, rho,
        x1, x2, a1, a2,
        bit_xor_swap(d, rho, bx, bx, clear_lsb_expr, clear_lsb_expr, bit_refl_sound(d, rho, bx), bit_refl_sound(d, rho, clear_lsb_expr)),
        bit_and_swap(d, rho, bx, bx, isolate_lsb_expr, isolate_lsb_expr, bit_refl_sound(d, rho, bx), bit_refl_sound(d, rho, isolate_lsb_expr))))
test 1 = 1
''',
            ),
            (
                "exp_word_plus_comm3",
                word + '''plus3_swap : {d : Nat, a : Word(d), b : Word(d), c : Word(d)} ->
    Eq(plus(d, plus(d, a, b), c), plus(d, c, plus(d, b, a))) :=>
    seq(plus_comm(d, plus(d, a, b), c), seq(plus_comm(d, a, b), qed))
test 1 = 1
''',
            ),
            (
                "exp_word_zero_lr",
                word + '''plus_zero_both : {d : Nat, a : Word(d)} ->
    Eq(plus(d, zeros(d), plus(d, a, zeros(d))), a) :=>
    seq(plus_zero_r(d, a), seq(plus_zero_l(d, a), qed))
test 1 = 1
''',
            ),
            (
                "exp_bit_sub_cancel_comm",
                bit + '''sub_cancel_comm : {d : Nat, a : Word(d), b : Word(d)} ->
    Eq(bsub(d, plus(d, b, a), b), a) :=>
    seq(plus_comm(d, b, a), seq(bsub_add_cancel(d, a, b), qed))
test 1 = 1
''',
            ),
        ]
        paths = []
        for nm, src in snippets:
            p = td_path / f"{nm}.disp"
            p.write_text(src)
            paths.append(str(p))
        res = eval_cohort(disp, policy, "warm_single_proof", paths,
                          req_timeout_s=req_timeout_s, session_timeout_s=max(600, req_timeout_s + 60), preload=preload,
                          mod_cache=mod_cache, cache_dir=cache_dir)
        if res["ok"] and not all(row["target_decls"] for row in res["modules"]):
            res.update(ok=False, error="missing root verification profile")
        n = len(paths)
        mean_s = res["wall_s"] / n if n and res["ok"] else 0.0
        res["mean_single_proof_s"] = round(mean_s, 4)
        res["verified_experiments_per_hour"] = round(3600.0 / mean_s, 1) if mean_s > 0 else 0.0
        # Also measure fresh-process single-proof throughput backed by the persistent disk cache.
        if mod_cache and res["ok"]:
            fresh_runs = []
            env = dict(os.environ, DISP_ROOT=str(ROOT), DISP_MOD_CACHE="1",
                       DISP_MEM_MAX="3G", DISP_SWAP_MAX="256M", DISP_TIMEOUT="0")
            if cache_dir is not None:
                env["DISP_MOD_CACHE_DIR"] = str(cache_dir)
            for p in paths:
                t0 = perf_counter_ns()
                try:
                    r = subprocess.run(
                        [str(ROOT / "scripts/capped.sh"), "timeout", "--kill-after=5s", str(req_timeout_s),
                         str(disp), "test", "--verify", "--profile",
                         *([f"--proof-policy={policy}"] if policy else []), p],
                        cwd=ROOT, env=env, text=True, capture_output=True, check=False,
                        timeout=req_timeout_s + 30,
                    )
                    w_s = (perf_counter_ns() - t0) / 1e9
                    fresh_runs.append({"path": p, "ok": r.returncode == 0, "rc": r.returncode, "wall_s": round(w_s, 4)})
                except subprocess.TimeoutExpired:
                    w_s = (perf_counter_ns() - t0) / 1e9
                    fresh_runs.append({"path": p, "ok": False, "rc": 124, "error": f"timeout>{req_timeout_s + 30}s", "wall_s": round(w_s, 4)})
            fresh_ok = all(fr["ok"] for fr in fresh_runs)
            res["fresh_disk_cache_ok"] = fresh_ok
            res["ok"] = res["ok"] and fresh_ok
            res["fresh_disk_cache_runs"] = fresh_runs
            if fresh_ok:
                f_mean = sum(fr["wall_s"] for fr in fresh_runs) / len(fresh_runs)
                res["fresh_disk_cache_mean_s"] = round(f_mean, 4)
                res["fresh_disk_cache_exp_per_hour"] = round(3600.0 / f_mean, 1) if f_mean > 0 else 0.0
        return res


EDIT_POINTS = {
    "lib/x86/verify_laws.disp": "x86_decode_nop_law :",
    "lib/meta/guarded.disp": "stream_refute :",
    "lib/eq.disp": "impl Nat {",
}


def edit_pair(root: Path, name: str) -> tuple[str, str]:
    path = root / name
    source = re.sub(r'^(open use (?:raw )?")([^"]+)"',
                    lambda m: m[1] + str((path.parent / m[2]).resolve()) + '"',
                    path.read_text(), flags=re.MULTILINE)
    marker = "\n" + EDIT_POINTS[name]
    if source.count(marker) != 1:
        raise ValueError(f"edit point changed in {name}")
    return source[:source.index(marker) + 1], source


def check_edit(session: VerifySession, path: Path, text: str) -> dict:
    path.write_text(text)
    row = profile_request(session, str(path))
    if not row["ok"]:
        raise RuntimeError(f"{path}: {row['error']}")
    return row


def measure_edits(disp: Path, root: Path, repeats: int, policy: str, cache_dir: Path | None,
                  mod_cache: bool, timeout_s: int) -> dict:
    """Time restoring each file's final declaration or block, excluding preload and writes."""
    results = {}
    with tempfile.TemporaryDirectory(prefix="proof-edits-") as tmp:
        for name in EDIT_POINTS:
            before, after = edit_pair(root, name)
            path = Path(tmp) / Path(name).name
            with VerifySession(disp, root=root, policy=policy, cache_dir=cache_dir,
                               mod_cache=mod_cache, req_timeout_s=timeout_s) as session:
                initial = check_edit(session, path, before)
                samples = []
                for i in range(repeats):
                    if i:
                        check_edit(session, path, before)
                    row = check_edit(session, path, after)
                    if row["target_decls"] == 0:
                        raise RuntimeError(f"{name}: no verification profile for the restored entry")
                    samples.append(row)
                unchanged = check_edit(session, path, after)
            results[name] = dict(initial=initial, edits=samples, unchanged=unchanged,
                                 peak_rss_mb=session.peak_rss_mb,
                                 median_s=statistics.median(r["wall_s"] for r in samples))
    return dict(ok=True, modules=results, policy=policy or "default",
                median_s=statistics.median(m["median_s"] for m in results.values()))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--disp", type=Path, default=DISP)
    parser.add_argument("--mode", choices=("warm", "edit"), default="edit")
    parser.add_argument("--repeat", type=int, default=3, help="restorations per module in edit mode")
    parser.add_argument("--policy", default="")
    parser.add_argument("--timeout-s", type=int, default=180)
    parser.add_argument("--cold-imports", action="store_true")
    parser.add_argument("--cache-dir", type=Path)
    args = parser.parse_args()
    if args.repeat < 1 or args.timeout_s < 1:
        parser.error("repeat and timeout must be positive")
    cache = args.cache_dir.resolve() if args.cache_dir else None
    if args.mode == "warm":
        result = eval_warm_single_change(args.disp.resolve(), args.policy, args.timeout_s, not args.cold_imports, cache)
    else:
        result = measure_edits(args.disp.resolve(), ROOT, args.repeat, args.policy, cache,
                               not args.cold_imports, args.timeout_s)
    print(json.dumps(result, indent=2))
    return 0 if result["ok"] else 1


if __name__ == "__main__":
    raise SystemExit(main())
