"""Alternate live Fan editing sessions on one CPU. AnTT rebuilds core analysis on every change."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import signal
import subprocess
import tempfile
from contextlib import contextmanager
from pathlib import Path
from time import perf_counter_ns

from compare import check_antt, upstream
from corpus import Revision, revisions
from run import CAPPED, DEFAULT_DISP, ROOT, plan, prime_cache, run_case, sha256_file


def core_edits(source: str, width: int) -> dict[str, str]:
    """Give each generated step the same argument as Disp so the leaf edit preserves its callers."""
    head, sep, fields = source.partition("\nall :")
    head = re.sub(r"(?m)^(step\d+ : )", r"\1(x : ℕ) → ", head)
    head = re.sub(r"(?m)^(step\d+ = )", r"\1λ x. ", head)
    fields = re.sub(r"\bstep\d+\b", r"(\g<0> zero)", fields)
    base = head + sep + fields
    mid = width // 2
    name = f"step{mid}"
    step = re.search(rf"(?m)^{name} : .*\n{name} = .*", head)
    add = re.search(r"(?m)^add = .*", head)
    if not sep or not step or not add:
        raise ValueError("unexpected upstream Fan layout")
    leaf = step[0]
    three = "suc (suc (suc zero))"
    general = leaf.replace(") (suc zero)", ") (suc x)").replace(three, three.replace("zero", "x"))
    wrong = leaf.replace(f"({three})", f"(suc ({three}))")
    shared = "add = λ m. elim ℕ {0} (λ _. ℕ → ℕ) (λ n. n) (λ _ f n. f (suc n)) m"
    join = fields.replace(f"s{mid} : ", f"s{mid} : (x : ℕ) → ").replace(f"s{mid} = ", f"s{mid} = λ x. ")
    edits = {
        "base": base,
        "append": base + leaf.replace(name, f"step{width}") + "\n",
        "leaf": base.replace(leaf, general),
        "shared": base.replace(add[0], shared),
        "join": head + sep + join.replace(f"({name} zero)", f"({name} x)"),
        "bad-append": base + wrong.replace(name, f"step{width}") + "\n",
        "bad-leaf": base.replace(leaf, wrong),
        "bad-shared": base.replace(add[0], add[0].replace("suc ih", "ih")),
        "bad-join": base.replace(f"s{mid} = ⟨j⟩ ({name} zero)", f"s{mid} = ⟨j⟩ ⟨i⟩ zero"),
    }
    if len(set(edits.values())) != len(edits):
        raise ValueError("upstream Fan edit did not change the source")
    return edits


def workload(source: Path, case: str) -> dict:
    if not re.fullmatch(r"fan:[1-9][0-9]*", case):
        raise ValueError("expected fan:N with positive N")
    disp = revisions(case)
    texts = core_edits(upstream(source, case), int(case.split(":")[1]))
    names = {"fan_add": "add", "join": "all"}
    core = {}
    for edit, rev in disp.items():
        other = Revision(texts[edit], names.get(rev.reject, rev.reject))
        if other.members != [names.get(name, name) for name in rev.members]:
            raise ValueError(f"mismatched declarations in {case} {edit}")
        core[edit] = other
    # AnTT suppresses identical didChange notifications. Omit them from both sessions.
    return {system: [(e, r) for e, r in plan(items, "warm", False) if e != "unchanged"]
            for system, items in (("disp", disp), ("antt", core))}


def frame(method: str, params, **extra) -> bytes:
    data = json.dumps(dict(jsonrpc="2.0", method=method, params=params, **extra), ensure_ascii=False).encode()
    return f"Content-Length: {len(data)}\r\n\r\n".encode() + data


def exchange(proc, request: bytes) -> dict:
    proc.stdin.write(request)
    proc.stdin.flush()
    header = re.fullmatch(rb"Content-Length: (\d+)\r\n", proc.stdout.readline(80))
    if not header or proc.stdout.readline(3) != b"\r\n":
        raise ValueError("missing or malformed AnTT response header")
    body = proc.stdout.read(int(header[1]))
    if len(body) != int(header[1]):
        raise ValueError("truncated AnTT response")
    msg = json.loads(body)
    if not isinstance(msg, dict) or msg.get("jsonrpc") != "2.0" or "error" in msg:
        raise ValueError(f"AnTT protocol error: {msg}")
    return msg


def call(proc, number: int, method: str, params):
    msg = exchange(proc, frame(method, params, id=number))
    if type(msg.get("id")) is not int or msg["id"] != number or "result" not in msg or "method" in msg:
        raise ValueError(f"expected {method} response {number}, got {msg}")
    return msg["result"]


def analyze(proc, uri: str, version: int, edit: str, rev: Revision) -> dict:
    doc = {"uri": uri, "version": version}
    if version == 1:
        request = frame("textDocument/didOpen", {"textDocument": dict(doc, languageId="antt", text=rev.source)})
    else:
        request = frame("textDocument/didChange", {"textDocument": doc, "contentChanges": [{"text": rev.source}]})
    start = perf_counter_ns()
    msg = exchange(proc, request)
    wall_s = (perf_counter_ns() - start) / 1e9
    params = msg.get("params", {})
    if (msg.get("method") != "textDocument/publishDiagnostics" or "id" in msg
            or not isinstance(params, dict) or params.get("uri") != uri
            or params.get("version", version) != version or not isinstance(params.get("diagnostics"), list)):
        raise ValueError(f"expected diagnostics for {uri} version {version}, got {msg}")

    # The synchronous server omits versions. Require a numbered lookup between publications.
    name = "add" if rev.reject else rev.members[-1]
    line = rev.source.count("\n", 0, rev.source.index(f"\n{name} :")) + 1
    position = {"line": line, "character": 0}
    found = call(proc, version, "textDocument/definition", {"textDocument": {"uri": uri}, "position": position})
    span = {"start": position, "end": {"line": line, "character": len(name)}}
    if found != [{"uri": uri, "range": span}]:
        raise ValueError(f"expected definition of {name} at {position}, got {found}")
    diags = params["diagnostics"]
    expected = "reject" if rev.reject else "accept"
    match diags:
        case []:
            verdict = "accept"
        case [{"source": "antt", "severity": 1, "code": "BoundaryMismatch", "message": str()}]:
            verdict = "reject"
        case _:
            verdict = "error"
    # The generated data declaration is additional to the named definitions in Revision.members.
    row = {
        "edit": edit, "expected": expected, "verdict": verdict, "wall_s": wall_s, "ok": verdict == expected,
        "members": len(rev.members) + 1, "source_sha256": hashlib.sha256(rev.source.encode()).hexdigest(),
    }
    if diags:
        row["diagnostic"] = diags[0]
    if verdict != expected:
        row.update(error=f"expected {expected}, got {verdict}")
    elif rev.reject and not diags[0]["message"].startswith(f"in the body of `{rev.reject}`:"):
        row.update(ok=False, error=f"expected boundary mismatch in {rev.reject}")
    return row


@contextmanager
def deadline(seconds: int):
    def expired(*_):
        raise TimeoutError("AnTT request timed out")

    previous = signal.signal(signal.SIGALRM, expired)
    signal.alarm(seconds)
    try:
        yield
    finally:
        signal.alarm(0)
        signal.signal(signal.SIGALRM, previous)


def lsp(args, path: Path, requests: list):
    env = dict(os.environ, DISP_MEM_MAX=args.mem_max, DISP_SWAP_MAX="128M", DISP_TIMEOUT="0")
    cmd = [CAPPED, "timeout", "--kill-after=5s", str(args.timeout * (len(requests) + 2)), args.antt, "lsp"]
    with subprocess.Popen(cmd, env=env, cwd=path.parent, stdin=subprocess.PIPE, stdout=subprocess.PIPE) as proc:
        try:
            with deadline(args.timeout):
                call(proc, 0, "initialize", {"capabilities": {}})
                proc.stdin.write(frame("initialized", {}))
                proc.stdin.flush()
            for version, (edit, rev) in enumerate(requests, 1):
                try:
                    with deadline(args.timeout):
                        row = analyze(proc, path.as_uri(), version, edit, rev)
                except (ValueError, OSError) as exc:
                    raise RuntimeError(f"AnTT request {version} ({edit}): {exc}") from exc
                yield row
            with deadline(args.timeout):
                call(proc, len(requests) + 1, "shutdown", None)
                proc.stdin.write(frame("exit", None))
                proc.stdin.close()
                if proc.stdout.read() or proc.wait() != 0:
                    raise ValueError("unexpected AnTT session exit")
        finally:
            if proc.poll() is None:
                proc.terminate()


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--antt", type=Path, required=True)
    parser.add_argument("--source", type=Path, required=True, help="trusted local AnTT checkout")
    parser.add_argument("--disp", type=Path, default=DEFAULT_DISP)
    parser.add_argument("--root", type=Path, default=ROOT)
    parser.add_argument("--case", action="append", help="repeatable, defaults to fan:16 and fan:256")
    parser.add_argument("--repeat", type=int, default=2, help="alternating pairs per case")
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    parser.add_argument("--timeout", type=int, default=90, help="seconds per request")
    parser.add_argument("--mem-max", default="1750M")
    parser.add_argument("--policy", default=os.environ.get("DISP_PROOF_POLICY", ""))
    args = parser.parse_args()
    args.antt, args.disp = args.antt.resolve(), args.disp.resolve()
    args.root, args.source = args.root.resolve(), args.source.resolve()
    for exe in (args.disp, args.antt):
        if not exe.is_file() or not os.access(exe, os.X_OK):
            parser.error(f"no executable at {exe}")
    if min(args.repeat, args.timeout) < 1 or args.cpu not in os.sched_getaffinity(0):
        parser.error("need positive repeat and timeout and an available CPU")
    os.sched_setaffinity(0, {args.cpu})
    settings = {"cpu": args.cpu, "mode": "warm", "timeout_s": args.timeout, "mem_max": args.mem_max}
    meta = settings
    ok = True
    try:
        hashes = {"disp": sha256_file(args.disp), "antt": sha256_file(args.antt)}
        cases = {case: workload(args.source, case) for case in args.case or ("fan:16", "fan:256")}
        with tempfile.TemporaryDirectory(prefix="disp-edits-") as tmp:
            path, other, cache = (Path(tmp) / name for name in ("Root.test.disp", "Root.core.antt", "cache"))
            cache.mkdir()
            error = prime_cache(args, path, cache)
            if error:
                raise ValueError(error)
            for case, pair in cases.items():
                meta = dict(settings, case=case, system="antt", mode="control")
                other.write_text(pair["antt"][0][1].source)
                control = check_antt(args, case, other)
                if not control["ok"]:
                    raise ValueError(f"{case} AnTT base control failed: {control}")
                for trial in range(1, args.repeat + 1):
                    for system in (("antt", "disp") if trial % 2 else ("disp", "antt")):
                        meta = dict(settings, case=case, system=system, trial=trial, compiler_sha256=hashes[system],
                                    policy=args.policy if system == "disp" else None)
                        rows = (lsp(args, other, pair[system]) if system == "antt"
                                else run_case(args, case, "warm", path, cache, pair[system]))
                        for ordinal, row in enumerate(rows, 1):
                            ok &= row["ok"]
                            if system == "antt" and row["edit"] == "base":
                                row["cli_control"] = {
                                    "members": control["members"], "steps": control["steps"],
                                    "join_body_reads": control["body_reads"]["all"],
                                }
                            if ordinal <= len(pair[system]):
                                row["source_bytes"] = len(pair[system][ordinal - 1][1].source.encode())
                            print(json.dumps(dict(meta, request=ordinal, **row)), flush=True)
    except (OSError, ValueError, RuntimeError, subprocess.SubprocessError) as exc:
        print(json.dumps(dict(meta, ok=False, error=str(exc))), flush=True)
        return 1
    return int(not ok)


if __name__ == "__main__":
    raise SystemExit(main())
