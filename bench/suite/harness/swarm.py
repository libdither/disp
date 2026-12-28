#!/usr/bin/env python
"""CLI for swarm-parallel language onboarding: zero-leak prompt bundles & 4-tier verification gates."""

from __future__ import annotations

import argparse
import base64
import json
from pathlib import Path
import subprocess
import sys
from typing import Any

if __package__ in (None, ""):
    _HARNESS_DIR = Path(__file__).resolve().parent
    if str(_HARNESS_DIR) not in sys.path:
        sys.path.insert(0, str(_HARNESS_DIR))
    import schema  # type: ignore[import-not-found]
    import verify  # type: ignore[import-not-found]
else:
    from . import schema, verify

TRACK_RULES: dict[str, str] = {
    "strict-algo": (
        "- Implement the EXACT algorithm specified in spec.md (single-threaded, deterministic).\n"
        "- `badges` in `impl.toml` MUST be empty (`badges = []`).\n"
        "- No inline assembly, SIMD intrinsics, threads/OpenMP, unsafe escapes, or external FFI.\n"
        "- Linked shared libraries must stay within `policy.allowed_shared_libs_strict`.\n"
        "- Output must match the reference oracle byte-for-byte on all unseen inputs."
    ),
    "idiomatic-safe": (
        "- Write idiomatic, memory-safe code in the target language without `unsafe` or banned FFI.\n"
        "- `badges` in `impl.toml` MUST be empty (`badges = []`).\n"
        "- Do not match any pattern in `policy.idiomatic_safe_ban`.\n"
        "- Output must match the reference oracle on all unseen inputs."
    ),
    "verified": (
        "- Provide a formally verified / proof-carrying implementation (`is_verified_source = true`).\n"
        "- Must satisfy all `strict-algo` constraints plus the backend's `verified` profile checks.\n"
        "- No `unsafe`, no banned patterns, and full parity with the reference oracle."
    ),
    "tuned": (
        "- Performance-tuned implementation permitted to use SIMD, parallelism, or language-specific optimizations.\n"
        "- Every optimization escape MUST be honestly declared in `impl.toml` `badges` (e.g. `[\"simd\", \"par:4\"]`).\n"
        "- Output must still match the reference oracle across all unseen edge cases and fuzz seeds."
    ),
}


def build_prompt_bundle(
    lang: str,
    task: str,
    track: str,
    *,
    langs_dir: Path | None = None,
    tasks_dir: Path | None = None,
) -> str:
    """Build a self-contained LLM worker brief using ONLY spec.md, lang.toml, and public vectors."""
    if track not in schema.VALID_TRACKS:
        raise ValueError(f"Unknown track {track!r}; expected one of {schema.VALID_TRACKS}")

    l_dir = (langs_dir or schema.LANGS_DIR) / lang
    t_dir = (tasks_dir or schema.TASKS_DIR) / task
    if not (l_dir / "lang.toml").is_file():
        raise FileNotFoundError(f"Language manifest not found: {l_dir / 'lang.toml'}")
    if not (t_dir / "task.toml").is_file():
        raise FileNotFoundError(f"Task manifest not found: {t_dir / 'task.toml'}")

    lang_spec = schema.load_lang(l_dir)
    task_spec = schema.load_task(t_dir)
    lang_toml_raw = (l_dir / "lang.toml").read_text()
    spec_md = task_spec.spec_path.read_text() if task_spec.spec_path.is_file() else ""

    # Strictly invoke ONLY `--split public` — never read oracle.py or call `--split holdout`.
    pub_cmd = [sys.executable, str(task_spec.oracle_path), "vectors", "--split", "public"]
    proc = subprocess.run(pub_cmd, capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise RuntimeError(f"Failed to fetch public vectors from {task_spec.oracle_path}: {proc.stderr.strip()}")
    public_vectors: list[dict[str, Any]] = json.loads(proc.stdout)

    # Render readable vector summaries (never referencing holdout vectors).
    vec_previews: list[dict[str, Any]] = []
    for v in public_vectors:
        item = {
            "arg": v.get("arg", ""),
            "stdin_b64": v.get("stdin_b64", ""),
            "expected_sha256": v.get("expected_sha256", ""),
            "desc": v.get("desc", ""),
        }
        if v.get("expected_b64"):
            raw = base64.b64decode(v["expected_b64"])
            if len(raw) <= 256:
                try:
                    item["expected_preview"] = raw.decode("ascii")
                except UnicodeDecodeError:
                    item["expected_bytes_len"] = len(raw)
            else:
                item["expected_bytes_len"] = len(raw)
        vec_previews.append(item)

    policy_lines: list[str] = []
    if track in ("strict-algo", "verified") and lang_spec.policy.strict_algo_ban:
        policy_lines.append(f"- Banned patterns (`strict_algo_ban`): `{lang_spec.policy.strict_algo_ban}`")
    if track == "idiomatic-safe" and lang_spec.policy.idiomatic_safe_ban:
        policy_lines.append(f"- Banned patterns (`idiomatic_safe_ban`): `{lang_spec.policy.idiomatic_safe_ban}`")
    if track in ("strict-algo", "verified") and lang_spec.policy.allowed_shared_libs_strict:
        policy_lines.append(
            f"- Allowed ELF `NEEDED` libraries: `{lang_spec.policy.allowed_shared_libs_strict}`"
        )
    if track == "idiomatic-safe" and lang_spec.policy.allowed_shared_libs_idiomatic:
        policy_lines.append(
            f"- Allowed ELF `NEEDED` libraries: `{lang_spec.policy.allowed_shared_libs_idiomatic}`"
        )
    policy_block = "\n".join(policy_lines) if policy_lines else "- No extra regex bans declared in lang.toml."

    ext = lang_spec.source_extensions[0] if lang_spec.source_extensions else ".txt"
    entry_name = f"main{ext}"
    impl_rel = f"bench/suite/impls/{lang}/{task}/{track}"

    sections = [
        f"# Benchmark Onboarding Worker Brief: `{lang}` / `{task}` (`{track}`)",
        "",
        "## Assignment",
        f"- **Language**: `{lang_spec.label}` (`{lang_spec.id}`, family=`{lang_spec.family}`, runtime=`{lang_spec.runtime_kind}`)",
        f"- **Task**: `{task_spec.name}` (`{task_spec.id}`, category=`{task_spec.category}`, compare=`{task_spec.compare_mode}`)",
        f"- **Track**: `{track}`",
        f"- **Target Directory**: `{impl_rel}/`",
        "",
        "## Track Constraints & Policy",
        TRACK_RULES[track],
        policy_block,
        "",
        "## Required Deliverables",
        f"Create `{impl_rel}/impl.toml` and `{impl_rel}/{entry_name}` (plus any helper modules):",
        "```toml",
        f'entry = "{entry_name}"',
        f'sources = ["{entry_name}"]',
        f'tracks = ["{track}"]',
        "badges = []",
        f"is_verified_source = {'true' if track == 'verified' else 'false'}",
        "```",
        "",
        "## Task Specification (`spec.md`)",
        spec_md.strip(),
        "",
        f"## Language Manifest (`langs/{lang}/lang.toml`)",
        "```toml",
        lang_toml_raw.strip(),
        "```",
        "",
        "## Public Verification Vectors (`public` split ONLY)",
        "Your implementation will also be audited against hidden edge cases, seeded differential fuzzing,",
        "cross-profile equivalence (`dev`/`opt`/`max`), ELF shared-library rules, and strace syscall checks.",
        "```json",
        json.dumps(vec_previews, indent=2),
        "```",
        "",
        "## Gate Command",
        f"```bash",
        f"python bench/suite/harness/swarm.py gate --lang {lang} --tasks {task} --tracks {track}",
        f"```",
        "",
    ]
    return "\n".join(sections)


def run_gate(
    lang: str,
    *,
    tasks: list[str] | None = None,
    tracks: list[str] | None = None,
    backends: list[str] | None = None,
    profiles: list[str] | None = None,
    tiers: set[int] | None = None,
    fuzz_seed: int = 42,
    fuzz_count: int = 12,
    scale_n: int = 64,
    mem_max: str = "2G",
    timeout_s: int = 60,
    strict_strace: bool = False,
    jobs: int = 1,
) -> tuple[bool, dict[str, Any], str]:
    """Run verify.py across all 4 tiers for a language and format ACCEPT/REJECT summary."""
    report = verify.run_verification(
        langs=[lang],
        backends=backends,
        tasks=tasks,
        tracks=tracks,
        profiles=profiles,
        tiers=tiers if tiers is not None else {0, 1, 2, 3, 4},
        fuzz_seed=fuzz_seed,
        fuzz_count=fuzz_count,
        scale_n=scale_n,
        mem_max=mem_max,
        timeout_s=timeout_s,
        strict_strace=strict_strace,
        jobs=jobs,
    )

    n_checked = len(report["results"]) + len(report["scale_funcs_emitter"])
    accepted = bool(report["all_passed"]) and n_checked > 0

    lines: list[str] = [
        f"=== SWARM GATE SUMMARY: lang={lang} ===",
        f"{'TARGET':48} {'T0':>4} {'T1':>4} {'T2':>4} {'T3':>4} {'T4':>4} {'VERDICT':>8}",
        "-" * 84,
    ]

    t4_by_key = {
        (t4["task"], t4["lang"], t4["backend"], t4["track"]): t4
        for t4 in report.get("tier4_profile_equiv", [])
    }

    for r in report["results"]:
        def _t(k: str) -> str:
            if k not in r["tiers"]:
                return "-"
            return "OK" if r["tiers"][k]["passed"] else "FAIL"

        t4_rec = t4_by_key.get((r["task"], r["lang"], r["backend"], r["track"]))
        t4_s = "-" if t4_rec is None else ("OK" if t4_rec["passed"] else "FAIL")
        diff_rec = report.get("differential_fuzz", {}).get(r["task"])
        diff_ok = True if diff_rec is None else bool(diff_rec["passed"])
        row_ok = bool(r["passed"]) and (t4_rec is None or t4_rec["passed"]) and diff_ok
        verdict = "ACCEPT" if row_ok else "REJECT"
        lines.append(
            f"{r['cell_id'][:48]:48} {_t('0'):>4} {_t('1'):>4} {_t('2'):>4} {_t('3'):>4} {t4_s:>4} {verdict:>8}"
        )
        if not row_ok:
            if r.get("build_error"):
                lines.append(f"  reason: {r['build_error']}")
            for tk, td in r["tiers"].items():
                for err in td.get("errors", [])[:3]:
                    lines.append(f"  [T{tk}] {err}")
            if t4_rec and not t4_rec["passed"]:
                for err in t4_rec.get("errors", [])[:3]:
                    lines.append(f"  [T4] {err}")

    for sr in report.get("scale_funcs_emitter", []):
        verdict = "ACCEPT" if sr["passed"] else "REJECT"
        stask = sr.get("task", "scale_funcs")
        target = f"{stask}:{sr['lang']}:{sr['backend']}:{sr['profile']} (N={sr['scale_n']})"
        lines.append(f"{target[:48]:48} {'-':>4} {'-':>4} {'-':>4} {'-':>4} {'-':>4} {verdict:>8}")
        for err in sr.get("errors", [])[:3]:
            lines.append(f"  [{stask}] {err}")

    if n_checked == 0:
        lines.append("  (no runnable implementations or backends found for this filter)")
    lines.append("-" * 84)
    lines.append(f"GATE VERDICT ({lang}): {'ACCEPT' if accepted else 'REJECT'}")
    return accepted, report, "\n".join(lines)


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Swarm onboarding prompt-bundle & verification gate CLI.")
    sub = ap.add_subparsers(dest="cmd", required=True)

    p_pb = sub.add_parser("prompt-bundle", help="Emit zero-holdout LLM worker brief")
    p_pb.add_argument("--lang", required=True)
    p_pb.add_argument("--task", required=True)
    p_pb.add_argument("--track", required=True, choices=schema.VALID_TRACKS)
    p_pb.add_argument("--out", type=Path, default=None)

    p_gate = sub.add_parser("gate", help="Run 4-tier verification gate for a language")
    p_gate.add_argument("--lang", required=True)
    p_gate.add_argument("--tasks", default=None)
    p_gate.add_argument("--tracks", default=None)
    p_gate.add_argument("--backends", default=None)
    p_gate.add_argument("--profiles", default=None)
    p_gate.add_argument("--tiers", default="0,1,2,3,4")
    p_gate.add_argument("--fuzz-seed", type=int, default=42)
    p_gate.add_argument("--fuzz-count", type=int, default=12)
    p_gate.add_argument("--scale-n", type=int, default=64)
    p_gate.add_argument("--mem-max", default="2G")
    p_gate.add_argument("--timeout", type=int, default=60)
    p_gate.add_argument("--json", dest="json_path", type=Path, default=None)
    p_gate.add_argument("--strict-strace", action="store_true")
    p_gate.add_argument("-j", "--jobs", type=int, default=1)

    args = ap.parse_args(argv)
    if args.cmd == "prompt-bundle":
        bundle = build_prompt_bundle(args.lang, args.task, args.track)
        if args.out is not None:
            args.out.parent.mkdir(parents=True, exist_ok=True)
            args.out.write_text(bundle)
            print(f"Wrote prompt bundle -> {args.out}")
        else:
            sys.stdout.write(bundle)
        return 0

    tiers = {int(x.strip()) for x in args.tiers.split(",") if x.strip()}
    accepted, report, table = run_gate(
        args.lang,
        tasks=verify.parse_csv_arg(args.tasks),
        tracks=verify.parse_csv_arg(args.tracks),
        backends=verify.parse_csv_arg(args.backends),
        profiles=verify.parse_csv_arg(args.profiles),
        tiers=tiers,
        fuzz_seed=args.fuzz_seed,
        fuzz_count=args.fuzz_count,
        scale_n=args.scale_n,
        mem_max=args.mem_max,
        timeout_s=args.timeout,
        strict_strace=args.strict_strace,
        jobs=args.jobs,
    )
    print(table)
    if args.json_path is not None:
        args.json_path.parent.mkdir(parents=True, exist_ok=True)
        args.json_path.write_text(json.dumps(report, indent=2) + "\n")
    return 0 if accepted else 1


if __name__ == "__main__":
    raise SystemExit(main())
