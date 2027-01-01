#!/usr/bin/env python
"""Minimal continuous driver for `lib/search/opt_loop.disp` (works on x86-64 and ARM64 hosts).

All purity checking, candidate ranking, target prioritization, staged testing/step counting,
nested `Search.ask` proof repair, and `core/kernel.disp` guard verification live inside native
Disp (`lib/search/opt_loop.disp`). This thin driver manages state files, pluggable proposers
(`inbox:<dir>`, local GPU `llm:<model>`, `hybrid:<dir>:<model>`, or `cmd:<path>`), and
continuous looping with zero `bwrap`.
"""

from __future__ import annotations

import argparse
import datetime as dt
import hashlib
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import os
from pathlib import Path
import re
import secrets
import shutil
import subprocess
import sys
import tempfile
import threading
import time
from typing import Any

ROOT = Path(__file__).resolve().parents[1]
OPT_LOOP_DISP = ROOT / "lib/search/opt_loop.disp"
DEFAULT_TARGETS = ROOT / "bench/opt-targets.json"


def utc_now() -> str:
    return dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def safe_name(name: str) -> str:
    return re.sub(r"[^A-Za-z0-9._-]+", "_", name)


def resolve_disp(explicit: str | None) -> Path:
    if explicit:
        p = Path(explicit).expanduser().resolve()
        if not p.is_file():
            raise SystemExit(f"disp binary not found: {p}")
        return p
    local = ROOT / ".disp-cache/native/disp"
    if local.is_file():
        return local
    out = subprocess.check_output([str(ROOT / "bin/disp"), "--compiler-path"], cwd=ROOT, text=True).strip()
    return Path(out).resolve()


def run_disp_cmd(
    disp: Path,
    args: list[str],
    *,
    mod_cache_dir: Path,
    mem_max: str = "5G",
    timeout_s: int = 300,
    stdin_text: str = "",
) -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    env["DISP_ROOT"] = str(ROOT)
    env["DISP_MOD_CACHE"] = "1"
    env["DISP_MOD_CACHE_DIR"] = str(mod_cache_dir)
    env["DISP_MEM_MAX"] = env.get("DISP_MEM_MAX") or mem_max
    env["DISP_SWAP_MAX"] = env.get("DISP_SWAP_MAX", "256M")
    env["DISP_TIMEOUT"] = str(timeout_s)
    cmd = [str(ROOT / "scripts/capped.sh"), str(disp), *args] if env.get("DISP_NO_CAP") != "1" else [str(disp), *args]
    return subprocess.run(cmd, cwd=ROOT, env=env, input=stdin_text, capture_output=True, text=True, timeout=timeout_s + 15)


def measure_baseline(disp: Path, target: dict[str, Any], *, mod_cache_dir: Path, work_dir: Path) -> int:
    src = "\n".join([
        'open use "lib/surface.disp"',
        f'open use "{target["module_path"]}"',
        target.get("extra_imports", ""),
        'open use "lib/meta/growth.disp"',
        f's_steps := steps_of({target["base_bench_expr"]}, {target["step_cap"]})',
    ])
    p = work_dir / f"base_{safe_name(target['name'])}.disp"
    p.write_text(src + "\n", encoding="utf-8")
    r = run_disp_cmd(disp, ["run", "--print=s_*", str(p)], mod_cache_dir=mod_cache_dir, timeout_s=120)
    m = re.search(r's_steps\s*=\s*\("Some",\s*(\d+)\)', r.stdout)
    if r.returncode == 0 and m:
        return int(m.group(1))
    # Cap-exceeded baseline (e.g., string-tag enum comparison > step_cap) starts at cap + 1.
    return int(target["step_cap"]) + 1


def write_target_spec(path: Path, target: dict[str, Any]) -> None:
    lines = [
        target["name"],
        target["module_path"],
        target.get("extra_imports", "").replace("\n", " "),
        target["orig_ref"],
        target["bench_expr"],
        str(target["step_cap"]),
        target["test_expr"],
        target["sanity_tests"].replace("\n", "; "),
    ]
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")


def load_or_init_stats(
    state_dir: Path,
    targets: list[dict[str, Any]],
    disp: Path,
    mod_cache_dir: Path,
) -> dict[str, dict[str, int]]:
    stats_path = state_dir / "stats.json"
    stats: dict[str, dict[str, int]] = json.loads(stats_path.read_text(encoding="utf-8")) if stats_path.is_file() else {}
    changed = False
    with tempfile.TemporaryDirectory(prefix="opt-base-") as td:
        for t in targets:
            nm = t["name"]
            if nm not in stats:
                base = measure_baseline(disp, t, mod_cache_dir=mod_cache_dir, work_dir=Path(td))
                stats[nm] = {
                    "base_steps": base,
                    "cur_steps": base,
                    "avg_verify_ms": 1500,
                    "misses": 0,
                    "weight": int(t.get("weight", 1)),
                    "promotions": 0,
                }
                changed = True
                print(f"[init] {nm}: baseline={base} steps", flush=True)
    if changed:
        stats_path.write_text(json.dumps(stats, indent=2) + "\n", encoding="utf-8")
    return stats


def pick_target_via_disp(disp: Path, stats: dict[str, dict[str, int]], state_dir: Path, mod_cache_dir: Path) -> str:
    tsv = state_dir / "targets.tsv"
    rows = [
        f"{nm}\t{st['cur_steps']}\t{st['base_steps']}\t{st['avg_verify_ms']}\t{st['misses']}\t{st['weight']}"
        for nm, st in stats.items()
    ]
    tsv.write_text("\n".join(rows) + "\n", encoding="utf-8")
    r = run_disp_cmd(
        disp,
        ["run", "--raw", "--allow-all-io", str(OPT_LOOP_DISP), "--", "pick", str(tsv)],
        mod_cache_dir=mod_cache_dir,
        timeout_s=60,
    )
    if r.returncode != 0 or not r.stdout.strip():
        raise RuntimeError(f"opt_loop.disp pick failed: {r.stderr or r.stdout}")
    return r.stdout.strip().splitlines()[-1].split("\t")[0]


def extract_disp_blocks(text: str) -> list[str]:
    cleaned = re.sub(r"<think>.*?</think>", "", text, flags=re.S).strip()
    blocks = re.findall(r"```(?:disp)?\s*\n(.*?)```", cleaned, flags=re.S)
    if blocks:
        return [b.strip() for b in blocks if b.strip()]
    return [cleaned] if cleaned else []


DISP_FEWSHOT_EXAMPLE = """Disp optimization idioms (pure Disp only):
1. Structural recursion on `List` / `Nat`: replace `rfold`/`filter`/`find`/`is_nil`+`head`+`tail` with a single `triage(leaf_val, {_} => ..., {h, tl} => ..., x)` loop. Always put the recursion argument FIRST in `let rec f := {xs, acc} => ...`.
2. `Enum` values are pairs `(tag_string, payload)` where strings are lists of ASCII byte Nats (e.g., `"Ok"` has len 2, `"Err"` len 3, `"Left"` len 4, `"Right"` len 5). Checking `is_leaf(tag.snd.snd)` or chaining `triage` on `tag` avoids O(len) string `==` (~20,000 steps -> ~15 steps).
3. Proofs (`cand_proof`) use `t` for reflexivity (`Eq(a, a)`), case-split with `if (...) { ... } else { ... }`, and structural induction (`let rec cand_proof := {xs} => if (xs.is_nil) { t } else { cand_proof(xs.tail) }`).

Example A (recursive `List.len`):
```disp
let LT := List(Any)
let rec len_fast : LT -> Nat := {xs} =>
	triage(zero, {_} => zero, {_h, tl} => succ(len_fast(tl)), xs)
let cand_new : LT -> Nat := len_fast
let rec cand_proof : {xs : LT} -> Eq(cand_new(xs), List.len(xs)) := {xs} =>
	if (xs.is_nil) { t } else { cand_proof(xs.tail) }
```

Example B (`Enum` tag-length dispatch for `Result.or`, where `"Ok"` has len 2 and `"Err"` has len 3):
```disp
let cand_new : Result(Any, Any) -> Result(Any, Any) -> Result(Any, Any) :=
	{res, alt} => if (is_leaf(res.fst.snd.snd)) { res } else { alt }
let cand_proof := {res, _alt} => if (res.fst == "Ok") { t } else { t }
```
"""


class LocalLLMProposer:
    """Lazy-loaded PyTorch/Transformers proposer for local CUDA/CPU inference (zero API keys)."""

    def __init__(self, model_path: str, samples: int = 3, max_new_tokens: int = 512) -> None:
        self.model_path = model_path
        self.samples = samples
        self.max_new_tokens = max_new_tokens
        self._tok: Any = None
        self._model: Any = None

    def _load(self) -> None:
        if self._model is not None:
            return
        import torch
        from transformers import AutoModelForCausalLM, AutoTokenizer

        self._tok = AutoTokenizer.from_pretrained(self.model_path)
        self._model = AutoModelForCausalLM.from_pretrained(
            self.model_path,
            dtype=torch.bfloat16 if torch.cuda.is_available() else torch.float32,
            device_map="auto" if torch.cuda.is_available() else None,
        )
        self._model.eval()

    def _generate(self, prompt: str, temps: list[float]) -> list[str]:
        self._load()
        import torch

        msgs = [{"role": "user", "content": prompt}]
        if hasattr(self._tok, "apply_chat_template"):
            try:
                rendered = self._tok.apply_chat_template(
                    msgs, tokenize=False, add_generation_prompt=True, enable_thinking=False
                )
            except TypeError:
                rendered = self._tok.apply_chat_template(msgs, tokenize=False, add_generation_prompt=True)
        else:
            rendered = prompt
        inp = self._tok(rendered, return_tensors="pt").to(self._model.device)
        out_cands: list[str] = []
        for temp in temps:
            with torch.no_grad():
                gen = self._model.generate(
                    **inp,
                    max_new_tokens=self.max_new_tokens,
                    do_sample=True,
                    temperature=temp,
                    top_p=0.92,
                    pad_token_id=self._tok.eos_token_id,
                )
            reply = self._tok.decode(gen[0][inp["input_ids"].shape[1] :], skip_special_tokens=True)
            out_cands.extend(extract_disp_blocks(reply))
        return out_cands

    def propose(self, target: dict[str, Any], incumbent_src: str, cur_steps: int, history_tail: str) -> list[str]:
        mod_src = (ROOT / target["module_path"]).read_text(encoding="utf-8")[:2600]
        prompt = (
            "Write a faster pure Disp replacement (`cand_new`) and machine-checked equivalence proof (`cand_proof`) for "
            f"`{target['name']}` (current best: {cur_steps} steps; must strictly beat {cur_steps}).\n"
            "Syntax rules (strict):\n"
            "- Definitions use `:=` (NEVER `=`). Lambdas use `{x, y} => body`.\n"
            "- Define `cand_new` (with an explicit type annotation matching the guard) and `cand_proof`.\n"
            "- NO `use`, `open`, `raw`, `guard`, `IO`, `Eff`, `export`, `test`, or `#syntax`.\n"
            "- Only reference bindings already exported by `lib/surface.disp` and "
            f"`{target['module_path']}` (do NOT reference undefined names from the examples).\n"
            f"{DISP_FEWSHOT_EXAMPLE}"
            f"Target behavioral check: `{target['test_expr']}`\n"
            f"Target benchmark: `steps_of({target['bench_expr']}, {target['step_cap']})`\n"
            f"Module `{target['module_path']}`:\n```disp\n{mod_src}\n```\n"
            + (f"Current incumbent (beat {cur_steps} steps!):\n```disp\n{incumbent_src}\n```\n" if incumbent_src else "")
            + (f"Recent attempt feedback (avoid repeating these errors):\n{history_tail}\n" if history_tail else "")
            + "Reply ONLY with one ```disp ... ``` block defining `cand_new` and `cand_proof`."
        )
        return self._generate(prompt, [0.2, 0.55, 0.85][: self.samples])

    def repair_proof(self, req_text: str) -> str:
        prompt = (
            "The candidate `cand_new` below passed all behavioral tests and reduced step count, "
            "but `core/kernel.disp` rejected `cand_proof`.\n"
            "Keep `cand_new` unchanged and repair ONLY `cand_proof` (and proof helper lemmas).\n"
            "Use `:=` for definitions, NO `use`/`open`/`raw`/`guard`/`IO`/`test`.\n"
            f"{DISP_FEWSHOT_EXAMPLE}"
            f"{req_text}\n"
            "Reply ONLY with one ```disp ... ``` block defining `cand_new` and the repaired `cand_proof`."
        )
        blocks = self._generate(prompt, [0.2])
        return blocks[0] if blocks else ""


def start_repair_bridge(proposer: LocalLLMProposer, state_dir: Path) -> tuple[ThreadingHTTPServer, str]:
    """Expose `proposer.repair_proof` over localhost so `Search.ask` reuses loaded GPU weights."""
    token = secrets.token_hex(16)

    class Handler(BaseHTTPRequestHandler):
        def log_message(self, fmt: str, *a: Any) -> None:
            return

        def do_POST(self) -> None:
            if self.headers.get("X-Repair-Token") != token:
                self.send_response(403)
                self.end_headers()
                return
            length = int(self.headers.get("Content-Length", "0"))
            body = self.rfile.read(length).decode("utf-8", errors="replace")
            reply = proposer.repair_proof(body)
            payload = reply.encode("utf-8")
            self.send_response(200)
            self.send_header("Content-Length", str(len(payload)))
            self.end_headers()
            self.wfile.write(payload)

    srv = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
    port = srv.server_address[1]
    threading.Thread(target=srv.serve_forever, daemon=True).start()
    helper = state_dir / "repair_bridge.py"
    helper.write_text(
        f"#!{sys.executable}\n"
        "import sys, urllib.request\n"
        "data = sys.stdin.read().encode('utf-8')\n"
        f"req = urllib.request.Request('http://127.0.0.1:{port}/', data=data, headers={{'X-Repair-Token': {token!r}}})\n"
        "with urllib.request.urlopen(req, timeout=120) as resp:\n"
        "    sys.stdout.write(resp.read().decode('utf-8', errors='replace'))\n",
        encoding="utf-8",
    )
    helper.chmod(0o700)
    return srv, str(helper)


def collect_inbox_candidates(
    inbox_dir: Path,
    target_name: str,
    seen_hashes: set[str],
    *,
    max_batch: int = 0,
) -> list[tuple[str, str]]:
    tdir = inbox_dir / safe_name(target_name)
    if not tdir.is_dir():
        return []
    out: list[tuple[str, str]] = []
    for p in sorted(tdir.glob("*.disp")):
        txt = p.read_text(encoding="utf-8")
        h = hashlib.sha256(txt.encode("utf-8")).hexdigest()[:16]
        if h not in seen_hashes:
            out.append((p.name, txt))
            if max_batch > 0 and len(out) >= max_batch:
                break
    return out


def run_one_round(
    *,
    round_idx: int,
    disp: Path,
    target: dict[str, Any],
    stats: dict[str, dict[str, int]],
    state_dir: Path,
    mod_cache_dir: Path,
    candidates: list[str],
    repair_cmd: str,
) -> bool:
    nm = target["name"]
    st = stats[nm]
    if not candidates:
        st["misses"] += 1
        return False

    with tempfile.TemporaryDirectory(prefix="opt-round-", dir=state_dir) as td:
        wdir = Path(td)
        spec_p = wdir / "spec.tsv"
        write_target_spec(spec_p, target)
        cand_paths: list[str] = []
        for i, src in enumerate(candidates):
            cp = wdir / f"cand_{i:02d}.disp"
            cp.write_text(src + "\n", encoding="utf-8")
            cand_paths.append(str(cp))

        args = [
            "run", "--raw", "--allow-all-io", str(OPT_LOOP_DISP), "--", "round",
            str(disp), str(wdir), str(spec_p),
            str(st["cur_steps"]), str(st["avg_verify_ms"]),
            repair_cmd or "-",
            *cand_paths,
        ]
        r = run_disp_cmd(disp, args, mod_cache_dir=mod_cache_dir, timeout_s=300)
        hist_file = state_dir / "history" / f"{safe_name(nm)}.log"
        hist_file.parent.mkdir(parents=True, exist_ok=True)
        attempts = [ln for ln in r.stdout.splitlines() if ln.startswith("ATTEMPT\t")]
        if attempts:
            with hist_file.open("a", encoding="utf-8") as hf:
                for ln in attempts:
                    hf.write(f"[{utc_now()} r={round_idx}] {ln[:240]}\n")

        winner_line = next((ln for ln in r.stdout.splitlines() if ln.startswith("WINNER\t")), None)
        if r.returncode == 0 and winner_line:
            _, steps_s, vms_s, decls_s = winner_line.split("\t")[:4]
            new_steps, vms, decls = int(steps_s), int(vms_s), int(decls_s)
            prev_steps = st["cur_steps"]
            win_src = (wdir / "winner.disp").read_text(encoding="utf-8")
            wsha = hashlib.sha256(win_src.encode("utf-8")).hexdigest()[:16]
            win_dir = state_dir / "winners"
            win_dir.mkdir(parents=True, exist_ok=True)
            (win_dir / f"{safe_name(nm)}.disp").write_text(win_src, encoding="utf-8")
            (win_dir / f"{safe_name(nm)}.r{round_idx}.{new_steps}.disp").write_text(win_src, encoding="utf-8")

            st["cur_steps"] = new_steps
            st["avg_verify_ms"] = (st["avg_verify_ms"] + max(1, vms)) // 2
            st["misses"] = 0
            st["promotions"] += 1

            ledger = state_dir / "ledger.tsv"
            if not ledger.is_file():
                ledger.write_text("ts\tround\ttarget\tbase_steps\tprev_steps\tnew_steps\tspeedup\tverify_ms\tdecls\tsha\n", encoding="utf-8")
            ratio = st["base_steps"] / max(1, new_steps)
            with ledger.open("a", encoding="utf-8") as lf:
                lf.write(f"{utc_now()}\t{round_idx}\t{nm}\t{st['base_steps']}\t{prev_steps}\t{new_steps}\t{ratio:.2f}x\t{vms}\t{decls}\t{wsha}\n")
            print(
                f"[round {round_idx}] PROMOTED {nm}: {prev_steps} -> {new_steps} steps "
                f"({ratio:.2f}x vs base {st['base_steps']}), verify={vms}ms, decls={decls}, sha={wsha}",
                flush=True,
            )
            return True

        st["misses"] += 1
        print(
            f"[round {round_idx}] no promotion on {nm} ({len(candidates)} cands, "
            f"misses={st['misses']}, cur={st['cur_steps']}): {(r.stdout or r.stderr).strip().splitlines()[-1] if (r.stdout or r.stderr).strip() else 'empty'}",
            flush=True,
        )
        return False


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--disp", default="", help="Path to native disp compiler binary")
    ap.add_argument("--targets", type=Path, default=DEFAULT_TARGETS)
    ap.add_argument("--only", default="", help="Comma-separated target names to restrict to")
    ap.add_argument("--state-dir", type=Path, default=None)
    ap.add_argument("--mod-cache-dir", type=Path, default=None)
    ap.add_argument("--proposer", default="inbox", help="inbox:<dir> | llm:<model_path> | hybrid:<dir>:<model_path> | cmd:<executable>")
    ap.add_argument("--repair-cmd", default="", help="Optional proof-repair executable for Search.ask")
    ap.add_argument("--auto-repair", action="store_true", help="Reuse loaded llm proposer via localhost bridge for Search.ask")
    ap.add_argument("--repair-llm", default="", help="One-shot proof-repair mode reading Search.ask request from stdin")
    ap.add_argument("--samples", type=int, default=3, help="Candidates per round for llm proposer")
    ap.add_argument("--inbox-batch", type=int, default=0, help="Max unseen inbox candidates per round (0 = all)")
    ap.add_argument("--rounds", type=int, default=1, help="Number of rounds (0 = continuous)")
    ap.add_argument("--sleep", type=float, default=2.0, help="Seconds to sleep when idle in continuous mode")
    args = ap.parse_args()

    if args.repair_llm:
        req_text = sys.stdin.read()
        out = LocalLLMProposer(args.repair_llm, samples=1).repair_proof(req_text)
        if out:
            print(out)
        return 0

    if args.state_dir is None:
        ap.error("--state-dir is required unless --repair-llm is set")

    disp = resolve_disp(args.disp or None)
    state_dir = args.state_dir.expanduser().resolve()
    state_dir.mkdir(parents=True, exist_ok=True)
    mod_cache_dir = (args.mod_cache_dir or (state_dir / "mod-cache")).expanduser().resolve()
    mod_cache_dir.mkdir(parents=True, exist_ok=True)

    raw_targets = json.loads(args.targets.read_text(encoding="utf-8"))["targets"]
    if args.only:
        want = {x.strip() for x in args.only.split(",") if x.strip()}
        raw_targets = [t for t in raw_targets if t["name"] in want]
    if not raw_targets:
        raise SystemExit("no targets selected")
    by_name = {t["name"]: t for t in raw_targets}

    stats = load_or_init_stats(state_dir, raw_targets, disp, mod_cache_dir)
    seen_path = state_dir / "seen.json"
    seen_hashes: set[str] = set(json.loads(seen_path.read_text(encoding="utf-8"))) if seen_path.is_file() else set()

    llm_proposer: LocalLLMProposer | None = None
    inbox_dir: Path | None = None
    if args.proposer.startswith("llm:"):
        llm_proposer = LocalLLMProposer(args.proposer[4:], samples=args.samples)
    elif args.proposer.startswith("inbox:"):
        inbox_dir = Path(args.proposer[6:]).expanduser().resolve()
    elif args.proposer.startswith("hybrid:"):
        rest = args.proposer[7:]
        dir_part, _, model_part = rest.partition(":")
        if not dir_part or not model_part:
            raise SystemExit("hybrid proposer syntax: hybrid:<inbox_dir>:<model_path>")
        inbox_dir = Path(dir_part).expanduser().resolve()
        llm_proposer = LocalLLMProposer(model_part, samples=args.samples)
    elif not args.proposer.startswith("cmd:"):
        raise SystemExit(f"unknown proposer: {args.proposer}")

    repair_srv: ThreadingHTTPServer | None = None
    repair_cmd = args.repair_cmd
    if args.auto_repair and not repair_cmd and llm_proposer is not None:
        repair_srv, repair_cmd = start_repair_bridge(llm_proposer, state_dir)

    round_idx = 0
    try:
        while args.rounds == 0 or round_idx < args.rounds:
            round_idx += 1
            chosen_name = pick_target_via_disp(disp, stats, state_dir, mod_cache_dir)
            target = by_name[chosen_name]
            st = stats[chosen_name]
            win_file = state_dir / "winners" / f"{safe_name(chosen_name)}.disp"
            inc_src = win_file.read_text(encoding="utf-8") if win_file.is_file() else ""
            hist_file = state_dir / "history" / f"{safe_name(chosen_name)}.log"
            hist_tail = "\n".join(hist_file.read_text(encoding="utf-8").splitlines()[-6:]) if hist_file.is_file() else ""

            cands: list[str] = []
            if inbox_dir is not None:
                picked_items = collect_inbox_candidates(inbox_dir, chosen_name, seen_hashes, max_batch=args.inbox_batch)
                if not picked_items:
                    for alt_nm in sorted(by_name, key=lambda n: -stats[n]["cur_steps"]):
                        picked_items = collect_inbox_candidates(inbox_dir, alt_nm, seen_hashes, max_batch=args.inbox_batch)
                        if picked_items:
                            chosen_name = alt_nm
                            target = by_name[chosen_name]
                            st = stats[chosen_name]
                            win_file = state_dir / "winners" / f"{safe_name(chosen_name)}.disp"
                            inc_src = win_file.read_text(encoding="utf-8") if win_file.is_file() else ""
                            hist_file = state_dir / "history" / f"{safe_name(chosen_name)}.log"
                            hist_tail = "\n".join(hist_file.read_text(encoding="utf-8").splitlines()[-6:]) if hist_file.is_file() else ""
                            break
                if picked_items:
                    for _fname, txt in picked_items:
                        h = hashlib.sha256(txt.encode("utf-8")).hexdigest()[:16]
                        seen_hashes.add(h)
                        cands.append(txt)
                elif llm_proposer is None:
                    if args.rounds == 0:
                        time.sleep(args.sleep)
                        round_idx -= 1
                        continue
                    print(f"[round {round_idx}] inbox empty, stopping", flush=True)
                    break
            if not cands and llm_proposer is not None:
                cands = llm_proposer.propose(target, inc_src, st["cur_steps"], hist_tail)
            elif not cands and args.proposer.startswith("cmd:"):
                cmd_path = args.proposer[4:]
                payload = json.dumps({"target": target, "incumbent": inc_src, "cur_steps": st["cur_steps"], "history": hist_tail})
                pr = subprocess.run([cmd_path, chosen_name], input=payload, capture_output=True, text=True, timeout=120)
                if pr.returncode == 0:
                    cands = extract_disp_blocks(pr.stdout)

            run_one_round(
                round_idx=round_idx,
                disp=disp,
                target=target,
                stats=stats,
                state_dir=state_dir,
                mod_cache_dir=mod_cache_dir,
                candidates=cands,
                repair_cmd=repair_cmd,
            )
            (state_dir / "stats.json").write_text(json.dumps(stats, indent=2) + "\n", encoding="utf-8")
            seen_path.write_text(json.dumps(sorted(seen_hashes)) + "\n", encoding="utf-8")
    finally:
        if repair_srv is not None:
            repair_srv.shutdown()
            repair_srv.server_close()

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
