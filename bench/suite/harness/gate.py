#!/usr/bin/env python
"""One-command swarm worker acceptance gate for bench/suite/.

Validates schema & assurance metadata, per-language shell.nix presence/eval,
zero-trust verification Tiers 0-6 (including ASan+UBSan and single-file leaf-edit
isolation), BENCH_ITERS JIT harness protocol, and strict git file ownership.
"""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
from typing import Any

if __package__ in (None, ""):
    _HARNESS_DIR = Path(__file__).resolve().parent
    if str(_HARNESS_DIR) not in sys.path:
        sys.path.insert(0, str(_HARNESS_DIR))
    import schema  # type: ignore[import-not-found]
    import verify  # type: ignore[import-not-found]
else:
    from . import schema, verify

VALID_MEMORY_MODELS = {"manual-ub", "manual-checked", "gc", "ownership-affine", "verified-kernel"}
VALID_TYPE_SOUNDNESS = {"dynamic", "weak-static", "sound-static", "dependent-verified"}
VALID_NULL_SAFETY = {"nullable-ub", "nullable-runtime", "option-typed"}
VALID_INT_OVERFLOW = {"signed-ub", "wrapping", "checked-trap", "arbitrary-precision"}
VALID_RACE_FREEDOM = {"unchecked", "gc-safe-races", "static-send-sync", "pure-or-verified"}
VALID_COMPILER_VERIFIED = {"mechanized", "small-kernel", "mature-audited", "experimental-or-jit"}
VALID_MISCOMPILE_CLASS = {"verified", "minimal", "low", "moderate", "elevated"}
VALID_UB_CHECKS = {"none", "partial", "full"}
ITER_NS_RE = re.compile(r"^\s*ITER_NS\s+([0-9]+(?:\.[0-9]+)?)\s*$")


def check_manifests(
    langs_filter: list[str] | None,
    backends_filter: list[str] | None,
) -> dict[str, Any]:
    """Validate lang.toml assurance metadata, shell.nix presence, and impl.toml discovery."""
    errors: list[str] = []
    warnings: list[str] = []
    all_langs = schema.load_all_langs()
    checked_langs: list[str] = []

    for lid, lang in sorted(all_langs.items()):
        if langs_filter and lid not in langs_filter:
            continue
        checked_langs.append(lid)
        shell_nix = lang.root_dir / "shell.nix"
        if not shell_nix.is_file():
            errors.append(f"{lid}: missing pluggable {shell_nix.relative_to(schema.REPO_ROOT)}")

        la = lang.assurance
        if la.memory_model not in VALID_MEMORY_MODELS:
            errors.append(f"{lid}: invalid assurance.memory_model={la.memory_model!r}")
        if la.type_soundness not in VALID_TYPE_SOUNDNESS:
            errors.append(f"{lid}: invalid assurance.type_soundness={la.type_soundness!r}")
        if la.null_safety not in VALID_NULL_SAFETY:
            errors.append(f"{lid}: invalid assurance.null_safety={la.null_safety!r}")
        if la.int_overflow not in VALID_INT_OVERFLOW:
            errors.append(f"{lid}: invalid assurance.int_overflow={la.int_overflow!r}")
        if la.race_freedom not in VALID_RACE_FREEDOM:
            errors.append(f"{lid}: invalid assurance.race_freedom={la.race_freedom!r}")

        raw_toml = (lang.root_dir / "lang.toml").read_text()
        if "[assurance]" not in raw_toml:
            errors.append(f"{lid}: lang.toml missing explicit [assurance] section")

        for bid, bspec in sorted(lang.backends.items()):
            if backends_filter and bid not in backends_filter:
                continue
            if f"[backends.{bid}.assurance]" not in raw_toml:
                errors.append(f"{lid}:{bid}: lang.toml missing explicit [backends.{bid}.assurance] section")
            ba = bspec.assurance
            if ba.compiler_verified not in VALID_COMPILER_VERIFIED:
                errors.append(f"{lid}:{bid}: invalid compiler_verified={ba.compiler_verified!r}")
            if ba.tcb_loc <= 0:
                errors.append(f"{lid}:{bid}: tcb_loc must be > 0 (got {ba.tcb_loc})")
            if ba.known_miscompile_class not in VALID_MISCOMPILE_CLASS:
                errors.append(f"{lid}:{bid}: invalid known_miscompile_class={ba.known_miscompile_class!r}")
            for pid, pspec in sorted(bspec.profiles.items()):
                if pspec.ub_checks_enabled not in VALID_UB_CHECKS:
                    errors.append(f"{lid}:{bid}:{pid}: invalid ub_checks_enabled={pspec.ub_checks_enabled!r}")

    if langs_filter:
        missing = sorted(set(langs_filter) - set(checked_langs))
        if missing:
            errors.append(f"unknown language(s): {', '.join(missing)}")

    return {
        "passed": len(errors) == 0,
        "checked_langs": checked_langs,
        "errors": errors,
        "warnings": warnings,
    }


def check_jit_harnesses(
    *,
    langs_filter: list[str] | None,
    backends_filter: list[str] | None,
    tasks_filter: list[str] | None,
    tracks_filter: list[str] | None,
    mem_max: str,
    timeout_s: int,
    jit_iters: int = 3,
) -> dict[str, Any]:
    """Verify BENCH_ITERS=<N> protocol on every selected impl declaring jit_harness=true."""
    all_langs = schema.load_all_langs()
    all_tasks = schema.load_all_tasks()
    impls = schema.discover_impls(langs=langs_filter, tasks=tasks_filter, tracks=tracks_filter)
    disp_bin = schema.resolve_disp_binary() if any(i.lang == "disp" for i in impls) else None

    checked: list[dict[str, Any]] = []
    errors: list[str] = []

    for impl in impls:
        if not impl.jit_harness:
            continue
        lang = all_langs.get(impl.lang)
        task = all_tasks.get(impl.task)
        if lang is None or task is None or task.kind != "runtime":
            continue
        pub_vecs = verify.invoke_oracle_vectors(task.oracle_path, "public")
        if not pub_vecs:
            continue
        arg, stdin_b, exp_sha, exp_b = verify._decode_vector(pub_vecs[0])

        for bid, bspec in sorted(lang.backends.items()):
            if backends_filter and bid not in backends_filter:
                continue
            if not schema.backend_matches_impl(bspec, impl):
                continue
            if schema.probe_backend(lang, bspec) is None:
                continue
            p_spec = bspec.profiles.get("opt") or next(
                (p for p in bspec.profiles.values() if p.run_jit_warmup_cmd), None
            )
            if p_spec is None or not p_spec.run_jit_warmup_cmd:
                continue

            cid = schema.make_cell_id(task.id, lang.id, bid, p_spec.name, impl.track, impl.variant)
            with tempfile.TemporaryDirectory(prefix=f"bench_gate_jit_{task.id}_") as td:
                wd = Path(td)
                ok_b, out_p, _, _, berr = verify.build_impl(
                    lang, bspec, p_spec, impl, wd, disp_bin=disp_bin, mem_max=mem_max, timeout_s=timeout_s
                )
                if not ok_b:
                    msg = f"{cid}: JIT build failed: {berr}"
                    errors.append(msg)
                    checked.append({"cell_id": cid, "passed": False, "error": msg})
                    continue

                staged_entry, staged_sources, eff_src_dir = verify._stage_sources(impl, wd / "src")
                jcmd = schema.expand_template(
                    p_spec.run_jit_warmup_cmd,
                    src=staged_entry,
                    srcs=staged_sources,
                    src_dir=eff_src_dir,
                    out=out_p,
                    build_dir=wd / "build",
                    disp_bin=disp_bin,
                    extra_flags=impl.extra_flags if impl.track == "tuned" else [],
                    iters=jit_iters,
                    task_args=[arg] if arg != "" else [],
                )
                jenv = verify._expand_env(
                    dict(p_spec.env), build_dir=wd / "build", src_dir=eff_src_dir, disp_bin=disp_bin
                )
                jenv["BENCH_ITERS"] = str(jit_iters)
                try:
                    proc = verify.run_capped(
                        jcmd, cwd=wd, stdin_bytes=stdin_b if stdin_b else None, mem_max=mem_max, timeout_s=timeout_s, extra_env=jenv
                    )
                except subprocess.TimeoutExpired:
                    msg = f"{cid}: JIT run timed out after {timeout_s}s"
                    errors.append(msg)
                    checked.append({"cell_id": cid, "passed": False, "error": msg})
                    continue

                iter_vals = [
                    float(m.group(1))
                    for ln in proc.stderr.decode("utf-8", errors="replace").splitlines()
                    if (m := ITER_NS_RE.match(ln))
                ]
                if proc.returncode != 0:
                    msg = f"{cid}: JIT exited {proc.returncode}"
                    errors.append(msg)
                    checked.append({"cell_id": cid, "passed": False, "error": msg})
                    continue
                if len(iter_vals) != jit_iters or any(v <= 0 for v in iter_vals):
                    msg = f"{cid}: expected {jit_iters} positive ITER_NS lines on stderr, got {len(iter_vals)}"
                    errors.append(msg)
                    checked.append({"cell_id": cid, "passed": False, "error": msg})
                    continue
                matched, dmsg = verify.compare_output(proc.stdout, exp_sha, exp_b, task.compare_mode, task.float_rtol)
                if not matched:
                    msg = f"{cid}: JIT stdout mismatch: {dmsg}"
                    errors.append(msg)
                    checked.append({"cell_id": cid, "passed": False, "error": msg})
                    continue
                checked.append({"cell_id": cid, "passed": True, "iters": len(iter_vals)})

    return {"passed": len(errors) == 0, "checked": checked, "errors": errors}


def check_nix_shells(langs_filter: list[str] | None) -> dict[str, Any]:
    """Evaluate flake devShell outputs for selected languages without building packages."""
    all_langs = schema.load_all_langs()
    targets = sorted(langs_filter) if langs_filter else sorted(all_langs.keys())
    errors: list[str] = []
    checked: list[str] = []
    flake_ref = f"path:{schema.SUITE_ROOT}"
    for lid in targets:
        cmd = [
            "nix",
            "eval",
            "--extra-experimental-features",
            "nix-command flakes",
            "--no-write-lock-file",
            f"{flake_ref}#devShells.x86_64-linux.{lid}.name",
        ]
        try:
            proc = subprocess.run(cmd, capture_output=True, text=True, timeout=60)
        except Exception as exc:
            errors.append(f"nix eval {lid} failed: {exc}")
            continue
        if proc.returncode != 0:
            errors.append(f"nix eval {lid} exited {proc.returncode}: {proc.stderr.strip()[:200]}")
        else:
            checked.append(lid)
    return {"passed": len(errors) == 0, "checked": checked, "errors": errors}


def check_ownership(base_ref: str, allow_prefixes: list[str]) -> dict[str, Any]:
    """Verify modified/untracked files stay strictly inside the worker's allowed path prefixes."""
    if not allow_prefixes:
        return {"passed": True, "changed_files": [], "violations": [], "errors": []}
    norm_prefixes = [p.strip("/") + "/" if not p.endswith("/") and not Path(schema.REPO_ROOT / p).is_file() else p.lstrip("/") for p in allow_prefixes]
    diff_cmd = ["git", "-C", str(schema.REPO_ROOT), "diff", "--name-only", base_ref]
    untracked_cmd = ["git", "-C", str(schema.REPO_ROOT), "ls-files", "--others", "--exclude-standard"]
    changed: set[str] = set()
    for cmd in (diff_cmd, untracked_cmd):
        proc = subprocess.run(cmd, capture_output=True, text=True, timeout=30)
        if proc.returncode != 0:
            return {
                "passed": False,
                "changed_files": [],
                "violations": [],
                "errors": [f"{' '.join(cmd)} failed: {proc.stderr.strip()[:200]}"],
            }
        for ln in proc.stdout.splitlines():
            s = ln.strip()
            if s:
                changed.add(s)

    violations: list[str] = []
    for rel in sorted(changed):
        allowed = any(rel == ap.rstrip("/") or rel.startswith(ap) for ap in norm_prefixes)
        if not allowed:
            violations.append(rel)
    errors = [f"disallowed edit outside ownership prefixes ({', '.join(norm_prefixes)}): {v}" for v in violations]
    return {
        "passed": len(violations) == 0,
        "changed_files": sorted(changed),
        "violations": violations,
        "errors": errors,
    }


def _check_mutation(impl: schema.ImplSpec, backend: schema.BackendSpec, mem_max: str) -> dict[str, Any]:
    mutation = impl.negative_mutation
    assert mutation is not None
    profile = backend.profiles.get(mutation.profile)
    if profile is None or not profile.build_cmd:
        raise ValueError(f"missing {mutation.profile} build command")
    disp_bin = schema.resolve_disp_binary() if impl.lang == "disp" else None
    root = impl.root_dir.resolve()
    template = profile.multi_build_cmd if len(impl.sources) > 1 and profile.multi_build_cmd else profile.build_cmd
    # Require a successful control build in the same environment before crediting a rejection.
    for mutate in (False, True):
        with tempfile.TemporaryDirectory(prefix="bench_gate_proof_") as td:
            wd = Path(td)
            src = wd / "src"
            shutil.copytree(root, src)
            build = wd / "build"
            build.mkdir()
            if mutate:
                target = src / mutation.file
                original = target.read_text()
                count = original.count(mutation.find)
                if not count:
                    raise ValueError("mutation text missing from staged source")
                target.write_text(original.replace(mutation.find, mutation.replace))
            cmd = schema.expand_template(
                template, src=src / impl.entry.relative_to(root),
                srcs=[src / s.relative_to(root) for s in impl.sources], src_dir=src,
                out=build / "bench", build_dir=build, disp_bin=disp_bin,
            )
            env = verify._expand_env(
                {**backend.cache_env, **profile.env, "DISP_MOD_CACHE": "0", "DISP_VIEW_CACHE": "0"},
                build_dir=build, src_dir=src, disp_bin=disp_bin,
            )
            proc = verify.run_capped(cmd, cwd=wd, mem_max=mem_max, timeout_s=mutation.timeout_s, extra_env=env)
            rc = proc.returncode
            diagnostic = (proc.stdout + proc.stderr).decode(errors="replace").strip()[:500]
            if not mutate and rc:
                raise ValueError(f"control build exited {rc}: {diagnostic}")
            if mutate:
                if rc == 0:
                    raise ValueError("checker accepted mutated proof")
                if rc < 0 or rc >= 124:
                    raise ValueError(f"abnormal checker exit {rc}: {diagnostic}")
                return {"replacements": count, "exit_code": rc, "diagnostic": diagnostic}


def tier6_negative_mutation(
    langs: list[str] | None, backends: list[str] | None, tasks: list[str] | None,
    tracks: list[str] | None, mem_max: str,
) -> dict[str, Any]:
    specs = schema.load_all_langs()
    checked: list[dict[str, Any]] = []
    errors: list[str] = []
    for impl in schema.discover_impls(langs=langs, tasks=tasks, tracks=tracks):
        if impl.track != "verified" or not impl.negative_mutation:
            continue
        for bid, backend in specs[impl.lang].backends.items():
            if (backends and bid not in backends) or not schema.backend_matches_impl(backend, impl):
                continue
            cid = schema.make_cell_id(impl.task, impl.lang, bid, impl.negative_mutation.profile, impl.track, impl.variant)
            try:
                result = _check_mutation(impl, backend, mem_max)
                checked.append({"cell_id": cid, "passed": True, **result})
            except (OSError, ValueError, subprocess.TimeoutExpired) as exc:
                errors.append(f"{cid}: {exc}")
                checked.append({"cell_id": cid, "passed": False, "error": str(exc)})
    return {"passed": not errors, "checked": checked, "errors": errors}


def run_gate(
    *,
    langs: list[str] | None = None,
    backends: list[str] | None = None,
    tasks: list[str] | None = None,
    tracks: list[str] | None = None,
    profiles: list[str] | None = None,
    tiers: set[int] | None = None,
    fuzz_seed: int = 42,
    fuzz_count: int = 12,
    scale_n: int = 16,
    mem_max: str = "2G",
    timeout_s: int = 60,
    jobs: int = 2,
    skip_verify: bool = False,
    skip_tier6: bool = False,
    check_nix: bool = False,
    base_ref: str | None = None,
    allow_prefixes: list[str] | None = None,
) -> dict[str, Any]:
    manifest_rep = check_manifests(langs, backends)
    nix_rep = check_nix_shells(langs) if check_nix else {"passed": True, "skipped": True, "checked": [], "errors": []}
    own_rep = (
        check_ownership(base_ref, allow_prefixes)
        if (base_ref and allow_prefixes)
        else {"passed": True, "skipped": True, "changed_files": [], "violations": [], "errors": []}
    )
    if skip_verify:
        ver_rep: dict[str, Any] = {"all_passed": True, "skipped": True, "results": []}
        jit_rep: dict[str, Any] = {"passed": True, "skipped": True, "checked": [], "errors": []}
    else:
        ver_rep = verify.run_verification(
            langs=langs,
            backends=backends,
            tasks=tasks,
            tracks=tracks,
            profiles=profiles,
            tiers=tiers if tiers is not None else {0, 1, 2, 3, 4, 5},
            fuzz_seed=fuzz_seed,
            fuzz_count=fuzz_count,
            scale_n=scale_n,
            mem_max=mem_max,
            timeout_s=timeout_s,
            jobs=jobs,
        )
        jit_rep = check_jit_harnesses(
            langs_filter=langs,
            backends_filter=backends,
            tasks_filter=tasks,
            tracks_filter=tracks,
            mem_max=mem_max,
            timeout_s=timeout_s,
        )

    mutation_rep = (
        {"passed": True, "skipped": True, "checked": [], "errors": []}
        if skip_verify or skip_tier6
        else tier6_negative_mutation(langs, backends, tasks, tracks, mem_max)
    )
    all_passed = bool(
        mutation_rep["passed"] and manifest_rep["passed"]
        and nix_rep["passed"]
        and own_rep["passed"]
        and ver_rep["all_passed"]
        and jit_rep["passed"]
    )
    return {
        "all_passed": all_passed,
        "manifests": manifest_rep,
        "nix_shells": nix_rep,
        "ownership": own_rep,
        "verification": ver_rep,
        "jit_protocol": jit_rep,
        "tier6_negative_mutation": mutation_rep,
    }


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Swarm worker acceptance gate for bench/suite/.")
    ap.add_argument("--langs", help="Comma-separated language IDs")
    ap.add_argument("--backends", help="Comma-separated backend IDs")
    ap.add_argument("--tasks", help="Comma-separated task IDs")
    ap.add_argument("--tracks", help="Comma-separated tracks")
    ap.add_argument("--profiles", help="Comma-separated profiles")
    ap.add_argument("--tiers", default="0,1,2,3,4,5", help="Verification tiers (default: 0,1,2,3,4,5)")
    ap.add_argument("--fuzz-seed", type=int, default=42)
    ap.add_argument("--fuzz-count", type=int, default=12)
    ap.add_argument("--scale-n", type=int, default=16)
    ap.add_argument("--mem-max", default="2G")
    ap.add_argument("--timeout", type=int, default=60)
    ap.add_argument("-j", "--jobs", type=int, default=2)
    ap.add_argument("--skip-tier6", action="store_true", help="Skip verified proof rejection checks")
    ap.add_argument("--skip-verify", action="store_true", help="Check manifests/nix/ownership only")
    ap.add_argument("--check-nix", action="store_true", help="Evaluate flake devShells for selected languages")
    ap.add_argument("--base-ref", default="origin/main", help="Git ref for ownership check (default: origin/main)")
    ap.add_argument("--allow-prefix", action="append", default=[], help="Allowed repo-relative path prefix for ownership check")
    ap.add_argument("--json", dest="json_path", type=Path, help="Write JSON report")
    args = ap.parse_args(argv)

    tiers = {int(x.strip()) for x in args.tiers.split(",") if x.strip()}
    rep = run_gate(
        langs=verify.parse_csv_arg(args.langs),
        backends=verify.parse_csv_arg(args.backends),
        tasks=verify.parse_csv_arg(args.tasks),
        tracks=verify.parse_csv_arg(args.tracks),
        profiles=verify.parse_csv_arg(args.profiles),
        tiers=tiers,
        fuzz_seed=args.fuzz_seed,
        fuzz_count=args.fuzz_count,
        scale_n=args.scale_n,
        mem_max=args.mem_max,
        timeout_s=args.timeout,
        jobs=args.jobs,
        skip_verify=args.skip_verify,
        skip_tier6=args.skip_tier6,
        check_nix=args.check_nix,
        base_ref=args.base_ref if args.allow_prefix else None,
        allow_prefixes=args.allow_prefix,
    )

    print(f"manifests:    {'PASS' if rep['manifests']['passed'] else 'FAIL'} ({len(rep['manifests']['checked_langs'])} lang(s))")
    for err in rep["manifests"]["errors"][:8]:
        print(f"  [FAIL] {err}")
    if not rep["nix_shells"].get("skipped"):
        print(f"nix_shells:   {'PASS' if rep['nix_shells']['passed'] else 'FAIL'} ({len(rep['nix_shells']['checked'])} evaluated)")
        for err in rep["nix_shells"]["errors"][:8]:
            print(f"  [FAIL] {err}")
    if not rep["ownership"].get("skipped"):
        print(f"ownership:    {'PASS' if rep['ownership']['passed'] else 'FAIL'} ({len(rep['ownership']['changed_files'])} changed)")
        for err in rep["ownership"]["errors"][:8]:
            print(f"  [FAIL] {err}")
    if not rep["verification"].get("skipped"):
        print(verify.format_report(rep["verification"]))
    if not rep["jit_protocol"].get("skipped"):
        print(f"jit_protocol: {'PASS' if rep['jit_protocol']['passed'] else 'FAIL'} ({len(rep['jit_protocol']['checked'])} checked)")
        for err in rep["jit_protocol"]["errors"][:8]:
            print(f"  [FAIL] {err}")
    mutations = rep["tier6_negative_mutation"]
    if not mutations.get("skipped"):
        print(f"tier6:        {'PASS' if mutations['passed'] else 'FAIL'} ({len(mutations['checked'])} checked)")
        for err in mutations["errors"][:8]:
            print(f"  [FAIL] {err}")
    print(f"\nGATE: {'PASS' if rep['all_passed'] else 'FAIL'}")

    if args.json_path:
        args.json_path.parent.mkdir(parents=True, exist_ok=True)
        args.json_path.write_text(json.dumps(rep, indent=2) + "\n")
    return 0 if rep["all_passed"] else 1


if __name__ == "__main__":
    raise SystemExit(main())
