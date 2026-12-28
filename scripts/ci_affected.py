#!/usr/bin/env python
"""Transitive use-graph PR test selection for Disp CI (fail-closed).

Parses `use` / `open use` / `open use raw` and `#syntax` edges across `core/`, `lib/`,
`test/`, `examples/stage2-syntax/`, `GRADUAL.disp`, and `IDEAS.disp` to select the exact
transitive reverse-dependent library suites, shard count, and tool suites for a PR.

Soundness guarantee: any global/compiler/core/workflow trigger, unknown script, symlinked
import target, parse error, empty/unknown push diff, or non-PR/non-push event (`workflow_dispatch`,
`schedule`) fails closed to the full 14-shard library suite and all 4 tool suites. On `push` to
`main`, any code change also fails closed to the full suite; only strictly non-code pushes (docs,
`website/`, `research/`, or fast Python tooling) skip native jobs.
"""

from __future__ import annotations

import argparse
from collections import deque
import hashlib
import importlib.util
import json
import math
from pathlib import Path
import posixpath
import re
import subprocess
import sys
from typing import Any

ROOT = Path(__file__).resolve().parents[1]

MAX_SHARDS = 14
TARGET_SHARD_COST = 300
ALL_TOOL_SUITES = ("command", "proofs", "targets", "optimizer")

COMPILER_ROOTS = (
    "lib/frontend/cli.disp",
    "lib/legacy_compiler/flywheel/meta_standalone.disp",
    "lib/legacy_compiler/flywheel/core_extract.disp",
    "lib/legacy_compiler/fo_x86.disp",
    "lib/x86/elf64.disp",
    "scripts/native-view.disp",
)

STAGE0_RE = re.compile(
    r"^(?:boot/|scripts/(?:bootstrap|compiler-key|capped)\.sh$|"
    r"scripts/compiler-inputs\.awk$|\.github/workflows/(?:test|nightly)\.yml$)"
)

WEBSITE_RE = re.compile(
    r"^(?:website/|research/awesome-langs/|lib/.*\.disp$|core/.*\.disp$|"
    r"core/[^/]*\.lock\.json$|IDEAS\.disp$|archive/live-kernel/.*\.disp$|"
    r"examples/[^/]+\.disp$|bench/clbg/.*\.disp$|"
    r"scripts/web-compiler\.|scripts/web-kernels\.disp$|.*\.typ$|"
    r"\.github/workflows/(?:test|website-check)\.yml$)"
)

GLOBAL_FULL_PREFIXES = (
    "boot/",
    "bin/",
    "core/",
    "lib/frontend/",
)

GLOBAL_FULL_EXACT = frozenset({
    "lib/guards.disp",
    "lib/cert.disp",
    "lib/theories/auto.disp",
    "scripts/bootstrap.sh",
    "scripts/capped.sh",
    "scripts/compiler-key.sh",
    "scripts/compiler-inputs.awk",
    "scripts/native-check.py",
    "scripts/native-view.disp",
    "scripts/test-native-cases.py",
    "scripts/ci_affected.py",
    ".github/workflows/test.yml",
    ".github/workflows/nightly.yml",
})

# Pure-Python or standalone developer/research scripts that do NOT require a native
# compiler build. Changes here still run fast Python/shell unit tests in `changes`.
FAST_PYTHON_SCRIPTS = frozenset({
    "scripts/README.md",
    "scripts/awesome-scores.py",
    "scripts/bench-clbg.py",
    "scripts/bench-kernel.py",
    "scripts/bench-layer2-checker.py",
    "scripts/dev-server.sh",
    "scripts/doc-links.py",
    "scripts/experiment.sh",
    "scripts/measure-elf.c",
    "scripts/opt-loop.py",
    "scripts/optimizer-study.py",
    "scripts/perf.py",
    "scripts/probe.sh",
    "scripts/proof_bench.py",
    "scripts/repo-hygiene.py",
    "scripts/rsi-pair-bench.py",
    "scripts/rss_run.py",
    "scripts/scratch_lint.py",
    "scripts/serve.py",
    "scripts/survey-drift.py",
    "scripts/survey-probe.sh",
    "scripts/sync-examples.py",
    "scripts/test-bootstrap-seed.sh",
    "scripts/test-compiler-key.sh",
    "scripts/test-proof-bench.py",
    "scripts/test_ci_affected.py",
    "scripts/test_opt_loop.py",
    "scripts/verify-proofs.sh",
    "scripts/verify-source.sh",
})

# Non-code paths that never affect native-bootstrap, native-library, or native-tools.
NON_CODE_PREFIXES = (
    "website/",
    "research/",
    "archive/",
    "editors/",
    "bench/",
    ".github/",
)

NON_CODE_EXACT = frozenset({
    ".gitignore",
    ".gitattributes",
    ".ignore",
    "LICENSE",
    "shell.nix",
})

BOOT_ROOTS = (
    "core/kernel.disp",
    "core/power_kernels.disp",
    "lib/theories/recursor_cases.disp",
    "lib/theories/refinement_cases.disp",
    "lib/crypto/sha256.test.disp",
    "lib/wasm/emit.test.disp",
    "lib/nat.disp",
    "lib/list.disp",
)

COMMAND_ROOTS = (
    "examples/stage2-syntax/demo_ml.disp",
    "examples/hello.disp",
    "examples/echo.disp",
    "test/generation-fixture.disp",
    "lib/theories/tactics.disp",
    "lib/legacy_compiler/flywheel/evidence.test.disp",
    "lib/legacy_compiler/flywheel/policy.test.disp",
    "lib/search/trial.test.disp",
    "lib/tests/generation.test.disp",
    "lib/tests/native_sugar.test.disp",
    "lib/array.disp",
    "lib/bytes.disp",
    "lib/u64_ops.disp",
    "lib/hashmap.disp",
)

TARGETS_ROOTS = (
    "test/x86/programs.disp",
    "test/gpu/programs.disp",
    "lib/wasm/isa.disp",
)

OPTIMIZER_ROOTS = (
    "lib/theories/elim.test.disp",
    "bench/proposals/frames.disp",
    "lib/legacy_compiler/flywheel/elf_audit.disp",
    "lib/legacy_compiler/flywheel/policy.disp",
    "lib/search/trial.disp",
    "lib/parser.disp",
)

COMMAND_SCRIPT_TRIGGERS = frozenset({
    "scripts/test-native-cli.py",
})

TARGETS_SCRIPT_TRIGGERS = frozenset({
    "scripts/test-native-tools.py",
    "scripts/test-native-targets.py",
    "scripts/test-gpu-vulkan.py",
})

OPTIMIZER_SCRIPT_TRIGGERS = frozenset({
    "scripts/test-native-generation.py",
    "scripts/test-native-optimizer.py",
})

PROOFS_SCRIPT_TRIGGERS = frozenset({
    "scripts/web-compiler.py",
    "scripts/web-compiler.disp",
})


class ParseError(ValueError):
    """Raised on unparseable Disp syntax or unsupported #syntax dialects (triggers fail-closed)."""


def _load_native_check_weights() -> dict[str, int]:
    spec = importlib.util.spec_from_file_location("_disp_native_check", ROOT / "scripts/native-check.py")
    if spec is None or spec.loader is None:
        raise RuntimeError("cannot load scripts/native-check.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return dict(mod.WEIGHTS)


WEIGHTS: dict[str, int] = _load_native_check_weights()


def suite_cost(path: str) -> int:
    return WEIGHTS.get(path.removeprefix("lib/").removesuffix(".test.disp"), 23)


def normalize_relpath(raw: str) -> str:
    p = raw.strip().replace("\\", "/")
    while p.startswith("./"):
        p = p[2:]
    return p


def _parse_syntax_header(text: str, *, strict: bool) -> tuple[str | None, str]:
    """Return `(dialect_spec, body)` if `text` starts with `#syntax "..."`, else `(None, text)`."""
    idx = 0
    n = len(text)
    while idx < n:
        while idx < n and text[idx] in " \t\r\n":
            idx += 1
        if text.startswith("//", idx):
            nl = text.find("\n", idx)
            idx = n if nl == -1 else nl + 1
            continue
        break
    if not text.startswith("#syntax", idx):
        return None, text
    nl = text.find("\n", idx)
    header_line = text[idx:] if nl == -1 else text[idx:nl]
    body = "" if nl == -1 else text[nl + 1:]
    # Strip trailing // line comment on the #syntax line
    rest = header_line[len("#syntax"):].lstrip(" \t")
    if not rest.startswith('"'):
        if strict:
            raise ParseError(f"invalid #syntax header: {header_line!r}")
        return "", body
    end_q = rest.find('"', 1)
    if end_q == -1:
        if strict:
            raise ParseError(f"unclosed #syntax header: {header_line!r}")
        return "", body
    spec = rest[1:end_q]
    trailing = rest[end_q + 1:].strip()
    if trailing and not trailing.startswith(("//", ";")):
        if strict:
            raise ParseError(f"unexpected trailing tokens after #syntax header: {header_line!r}")
        return "", body
    if not spec:
        if strict:
            raise ParseError("empty #syntax header")
        return "", body
    return spec, body


def tokenize_disp(text: str) -> list[tuple[str, str]]:
    """Tokenize Disp source skipping comments, strings, and char literals cleanly."""
    tokens: list[tuple[str, str]] = []
    i = 0
    n = len(text)
    while i < n:
        ch = text[i]
        if ch in " \t\r\n":
            i += 1
            continue
        if ch == "/" and i + 1 < n and text[i + 1] == "/":
            nl = text.find("\n", i + 2)
            i = n if nl == -1 else nl + 1
            continue
        if ch == "/" and i + 1 < n and text[i + 1] == "*":
            end = text.find("*/", i + 2)
            if end == -1:
                raise ParseError("unclosed block comment")
            i = end + 2
            continue
        if ch == '"':
            # Disp strings are verbatim with no backslash escapes (lib/frontend/parse.disp).
            end = text.find('"', i + 1)
            if end == -1:
                raise ParseError("unclosed string literal")
            tokens.append(("str", text[i + 1:end]))
            i = end + 1
            continue
        if ch == "'":
            if i + 3 < n and text[i + 1] == "\\" and text[i + 3] == "'":
                tokens.append(("chr", text[i:i + 4]))
                i += 4
                continue
            if i + 2 < n and text[i + 1] != "\n" and text[i + 2] == "'":
                tokens.append(("chr", text[i:i + 3]))
                i += 3
                continue
            raise ParseError("unclosed character literal")
        if ch.isalpha() or ch == "_":
            j = i + 1
            while j < n and (text[j].isalnum() or text[j] == "_"):
                j += 1
            tokens.append(("id", text[i:j]))
            i = j
            continue
        tokens.append(("sym", ch))
        i += 1
    return tokens


def _extract_disp_imports(text: str) -> list[str]:
    tokens = tokenize_disp(text)
    deps: list[str] = []
    n = len(tokens)
    for i, (kind, val) in enumerate(tokens):
        if kind != "id" or val != "use":
            continue
        if i > 0 and tokens[i - 1] == ("sym", "."):
            continue
        j = i + 1
        if j < n and tokens[j] == ("id", "raw"):
            j += 1
        if j < n and tokens[j][0] == "str":
            deps.append(tokens[j][1])
        else:
            raise ParseError(f"unexpected token after `use`: {tokens[j] if j < n else 'EOF'}")
    return deps


def _extract_ml_imports(text: str) -> list[str]:
    """Extract `open [raw] "..."` and `use [raw] "..."` imports from `#syntax "ml"` modules."""
    deps: list[str] = []
    i = 0
    n = len(text)
    tokens: list[tuple[str, str]] = []
    while i < n:
        ch = text[i]
        if ch in " \t\r\n":
            i += 1
            continue
        if ch == "-" and i + 1 < n and text[i + 1] == "-":
            nl = text.find("\n", i + 2)
            i = n if nl == -1 else nl + 1
            continue
        if ch == '"':
            end = text.find('"', i + 1)
            if end == -1:
                raise ParseError("unclosed ML string literal")
            tokens.append(("str", text[i + 1:end]))
            i = end + 1
            continue
        if ch.isalpha() or ch == "_":
            j = i + 1
            while j < n and (text[j].isalnum() or text[j] in "_'"):
                j += 1
            tokens.append(("id", text[i:j]))
            i = j
            continue
        tokens.append(("sym", ch))
        i += 1
    m = len(tokens)
    for idx, (kind, val) in enumerate(tokens):
        if kind == "id" and val == "open":
            j = idx + 1
            if j < m and tokens[j] == ("id", "raw"):
                j += 1
            if j < m and tokens[j][0] == "str":
                deps.append(tokens[j][1])
        elif kind == "id" and val == "use":
            if idx > 0 and tokens[idx - 1] == ("sym", "."):
                continue
            j = idx + 1
            if j < m and tokens[j] == ("id", "raw"):
                j += 1
            if j < m and tokens[j][0] == "str":
                deps.append(tokens[j][1])
            else:
                raise ParseError(f"unexpected ML token after `use`: {tokens[j] if j < m else 'EOF'}")
    return deps


def _extract_sexp_imports(text: str) -> list[str]:
    """Extract `(use "...")` / `(use-raw "...")` imports from `#syntax "sexp"` modules."""
    deps: list[str] = []
    tokens: list[tuple[str, str]] = []
    i = 0
    n = len(text)
    while i < n:
        ch = text[i]
        if ch in " \t\r\n":
            i += 1
            continue
        if ch == ";":
            nl = text.find("\n", i + 1)
            i = n if nl == -1 else nl + 1
            continue
        if ch in "()":
            tokens.append(("sym", ch))
            i += 1
            continue
        if ch == '"':
            end = text.find('"', i + 1)
            if end == -1:
                raise ParseError("unclosed sexp string literal")
            tokens.append(("str", text[i + 1:end]))
            i = end + 1
            continue
        j = i + 1
        while j < n and text[j] not in ' \t\r\n();"':
            j += 1
        tokens.append(("id", text[i:j]))
        i = j
    m = len(tokens)
    for idx, (kind, val) in enumerate(tokens):
        if kind == "id" and val in ("use", "use-raw") and idx > 0 and tokens[idx - 1] == ("sym", "("):
            if idx + 1 < m and tokens[idx + 1][0] == "str":
                deps.append(tokens[idx + 1][1])
            else:
                raise ParseError(f"unexpected sexp token after `{val}`: {tokens[idx + 1] if idx + 1 < m else 'EOF'}")
    return deps


def _reject_symlink_components(rel_norm: str, repo_root: Path, base_rel: str) -> None:
    cur = repo_root
    for part in rel_norm.split("/"):
        if not part or part == ".":
            continue
        cur = cur / part
        if cur.is_symlink():
            raise ParseError(f"symlinked import path component {rel_norm} from {base_rel}")
    root_resolved = repo_root.resolve()
    if cur.exists():
        try:
            cur.resolve().relative_to(root_resolved)
        except ValueError as exc:
            raise ParseError(f"resolved import {rel_norm} escapes repo root") from exc


def resolve_import_path(base_rel: str, req: str, repo_root: Path, *, is_cases: bool = False) -> str:
    """Resolve an import target relative to `base_rel`, matching `lib/frontend/loader.disp`."""
    req = req.strip()
    if not req or req.startswith("/") or "\n" in req or "\r" in req:
        raise ParseError(f"unsupported import path {req!r} in {base_rel}")
    if is_cases:
        if req.startswith(("lib/", "core/")):
            norm = posixpath.normpath(req)
        else:
            norm = posixpath.normpath(posixpath.join("test/fixtures", req))
    else:
        base_dir = posixpath.dirname(base_rel)
        local = posixpath.normpath(posixpath.join(base_dir, req)) if base_dir else posixpath.normpath(req)
        if req.startswith(("lib/", "core/")):
            if not local.startswith("..") and (repo_root / local).exists():
                norm = local
            else:
                norm = posixpath.normpath(req)
        else:
            norm = local
    if norm == ".." or norm.startswith("../") or norm.startswith("/"):
        raise ParseError(f"import {req!r} from {base_rel} escapes repo root: {norm}")
    _reject_symlink_components(norm, repo_root, base_rel)
    return norm


def resolve_syntax_spec(base_rel: str, spec: str, repo_root: Path, *, is_cases: bool = False) -> tuple[str, str | None]:
    """Return `(dialect_kind, resolved_dep_or_None)` for a `#syntax "<spec>"` header."""
    if spec == "disp":
        return "disp", None
    if spec in ("sexp", "ml"):
        return spec, f"lib/syntax/{spec}.disp"
    resolved = resolve_import_path(base_rel, spec, repo_root, is_cases=is_cases)
    if resolved == "lib/syntax/ml.disp" or resolved.endswith("/ml.disp"):
        return "ml", resolved
    if resolved == "lib/syntax/sexp.disp" or resolved.endswith("/sexp.disp"):
        return "sexp", resolved
    return "unknown", resolved


def extract_file_deps(rel_path: str, text: str, repo_root: Path, *, strict: bool = True, is_cases: bool = False) -> set[str]:
    """Parse direct `#syntax` and `use` dependencies from a Disp/ML/Sexp snippet."""
    deps: set[str] = set()
    spec, body = _parse_syntax_header(text, strict=strict)
    dialect = "disp"
    if spec:
        dialect, syn_dep = resolve_syntax_spec(rel_path, spec, repo_root, is_cases=is_cases)
        if syn_dep is not None:
            deps.add(syn_dep)
        if dialect == "unknown":
            if not body.strip():
                return deps
            if strict:
                raise ParseError(f"unsupported #syntax dialect {spec!r} in {rel_path}")
            # For reject cases testing invalid #syntax targets, also extract any .disp strings conservatively.
            for m in re.finditer(r'"([^"\n]+\.disp)"', body):
                try:
                    deps.add(resolve_import_path(rel_path, m.group(1), repo_root, is_cases=is_cases))
                except ParseError:
                    pass
            return deps
    try:
        if dialect == "ml":
            raw_reqs = _extract_ml_imports(body)
        elif dialect == "sexp":
            raw_reqs = _extract_sexp_imports(body)
        else:
            raw_reqs = _extract_disp_imports(body)
    except ParseError:
        if strict:
            raise
        raw_reqs = [m.group(1) for m in re.finditer(r'"([^"\n]+\.disp)"', body)]
    for req in raw_reqs:
        try:
            deps.add(resolve_import_path(rel_path, req, repo_root, is_cases=is_cases))
        except ParseError:
            if strict:
                raise
    return deps


def extract_cases_deps(rel_path: str, text: str, repo_root: Path) -> set[str]:
    """Parse dependencies across all `/// accept` and `/// reject` sections of a `.cases` file."""
    sections: list[tuple[bool, str]] = []
    cur_accept: bool | None = None
    cur_lines: list[str] = []
    for lineno, line in enumerate(text.splitlines(keepends=True), 1):
        if line.startswith("/// "):
            if cur_accept is not None:
                sections.append((cur_accept, "".join(cur_lines)))
            spec = line[4:].strip()
            if spec == "accept":
                cur_accept = True
            elif spec.startswith("reject "):
                cur_accept = False
            else:
                raise ParseError(f"{rel_path}:{lineno}: invalid case header {spec!r}")
            cur_lines = []
        elif cur_accept is not None:
            cur_lines.append(line)
        elif line.strip():
            raise ParseError(f"{rel_path}:{lineno}: content before first case header")
    if cur_accept is not None:
        sections.append((cur_accept, "".join(cur_lines)))
    if not sections:
        raise ParseError(f"{rel_path}: no test cases found")
    deps: set[str] = set()
    for is_accept, body in sections:
        deps.update(extract_file_deps(rel_path, body, repo_root, strict=is_accept, is_cases=True))
    return deps


def discover_suites(repo_root: Path) -> list[str]:
    """Discover the exact same library/cases/GRADUAL suites as `scripts/native-check.py`."""
    files = [
        p.relative_to(repo_root).as_posix()
        for base in ("core", "lib")
        if (repo_root / base).is_dir()
        for p in (repo_root / base).rglob("*.test.disp")
    ]
    if (repo_root / "test").is_dir():
        files.extend(p.relative_to(repo_root).as_posix() for p in (repo_root / "test").glob("*.cases"))
    if (repo_root / "GRADUAL.disp").is_file():
        files.append("GRADUAL.disp")
    return sorted(set(files))


def build_dependency_graph(repo_root: Path) -> tuple[dict[str, set[str]], dict[str, set[str]]]:
    """Build `(forward_deps, reverse_deps)` across all tracked Disp/cases files in the repo."""
    candidates: set[str] = set()
    for base in ("core", "lib", "test", "examples/stage2-syntax"):
        d = repo_root / base
        if d.is_dir():
            for p in d.rglob("*.disp"):
                if not p.name.startswith("__site_example_"):
                    candidates.add(p.relative_to(repo_root).as_posix())
    if (repo_root / "test").is_dir():
        for p in (repo_root / "test").glob("*.cases"):
            candidates.add(p.relative_to(repo_root).as_posix())
    for extra in (
        "GRADUAL.disp",
        "IDEAS.disp",
        "scripts/native-view.disp",
        "scripts/web-compiler.disp",
        "examples/hello.disp",
        "examples/echo.disp",
        "bench/proposals/frames.disp",
    ):
        if (repo_root / extra).is_file():
            candidates.add(extra)

    forward: dict[str, set[str]] = {}
    reverse: dict[str, set[str]] = {}

    for rel in sorted(candidates):
        full = repo_root / rel
        if full.is_symlink():
            raise ParseError(f"symlinked source file in graph: {rel}")
        text = full.read_text(encoding="utf-8")
        if rel.endswith(".cases"):
            deps = extract_cases_deps(rel, text, repo_root)
        else:
            deps = extract_file_deps(rel, text, repo_root, strict=True, is_cases=False)
        forward[rel] = deps
        reverse.setdefault(rel, set())
        for dep in deps:
            reverse.setdefault(dep, set()).add(rel)

    return forward, reverse


def transitive_closure(graph: dict[str, set[str]], seeds: list[str] | tuple[str, ...] | set[str]) -> set[str]:
    visited: set[str] = set()
    q: deque[str] = deque()
    for s in seeds:
        if s not in visited:
            visited.add(s)
            q.append(s)
    while q:
        cur = q.popleft()
        for nxt in graph.get(cur, ()):
            if nxt not in visited:
                visited.add(nxt)
                q.append(nxt)
    return visited


def compute_shard_count(files: list[str], *, full: bool) -> int:
    if not files:
        return 0
    if full:
        return min(MAX_SHARDS, len(files))
    total = sum(suite_cost(p) for p in files)
    return min(MAX_SHARDS, len(files), max(1, math.ceil(total / TARGET_SHARD_COST)))


def _is_non_code_path(path: str) -> bool:
    if path.startswith("archive/live-kernel/") and path.endswith(".disp"):
        return False
    if path in NON_CODE_EXACT or path.startswith(NON_CODE_PREFIXES):
        return True
    if path.endswith((".md", ".typ")):
        return True
    return False


# Strict allowlist of paths permitted to skip native CI jobs on `push` to `main`.
# Every snapshot input (`archive/live-kernel/*.disp`, `lib/`, `core/`, `IDEAS.disp`,
# `scripts/web-compiler.*`), `examples/`, `bench/`, `test/`, `boot/`, `GRADUAL.disp`,
# and `.github/` are intentionally excluded so pushes touching them always run full CI
# and update `seed-latest`.
PUSH_SKIP_PREFIXES = (
    "website/",
    "research/",
    "editors/",
    "scripts/rsi/",
)


def _is_push_skip_allowed(path: str) -> bool:
    if path.startswith("archive/live-kernel/"):
        return False
    if path.startswith(PUSH_SKIP_PREFIXES) or path.startswith("archive/"):
        return True
    if path in NON_CODE_EXACT or path in FAST_PYTHON_SCRIPTS:
        return True
    if path.endswith((".md", ".typ")):
        return True
    return False


def compute_stdlib_key(forward: dict[str, set[str]] | None, repo_root: Path) -> str:
    """Hash the exact live transitive closure of `lib/std.disp` for `disp-stdlib-mod-v1` caching."""
    h = hashlib.sha256()
    if forward is not None and "lib/std.disp" in forward:
        paths = sorted(transitive_closure(forward, ["lib/std.disp"]))
    else:
        paths = sorted(
            p.relative_to(repo_root).as_posix()
            for base in ("core", "lib")
            if (repo_root / base).is_dir()
            for p in (repo_root / base).rglob("*.disp")
            if p.is_file() and not p.is_symlink()
        )
    for rel in paths:
        full = repo_root / rel
        if not full.is_file():
            continue
        h.update(rel.encode("utf-8") + b"\0" + hashlib.sha256(full.read_bytes()).digest() + b"\0")
    return h.hexdigest()[:24]


def _full_result(
    *,
    reason: str,
    boot: bool,
    stage0: bool,
    website: bool,
    all_suites: list[str],
    stdlib_key: str,
) -> dict[str, Any]:
    shard_count = compute_shard_count(all_suites, full=True)
    return {
        "mode": "full",
        "reason": reason,
        "code": True,
        "boot": boot,
        "stage0": stage0,
        "website": website,
        "run_library": bool(all_suites),
        "library_files": all_suites,
        "shards": list(range(shard_count)) if shard_count else [0],
        "shard_count": max(1, shard_count),
        "run_tools": True,
        "tool_suites": list(ALL_TOOL_SUITES),
        "build_snap": True,
        "stdlib_key": stdlib_key,
    }


def _classify_changed_path(
    p: str,
    *,
    repo_root: Path,
    reverse: dict[str, set[str]],
    all_suites_set: set[str],
    cmd_deps: set[str],
    tgt_deps: set[str],
    opt_deps: set[str],
    affected_suites: set[str],
    tool_suites: set[str],
) -> tuple[str | None, bool]:
    """Classify one changed path; returns `(fail_closed_reason_or_None, saw_fast_python)`."""
    if p.startswith("scripts/rsi/") or p in FAST_PYTHON_SCRIPTS:
        return None, True
    if p in COMMAND_SCRIPT_TRIGGERS:
        tool_suites.add("command")
        return None, False
    if p in TARGETS_SCRIPT_TRIGGERS:
        tool_suites.add("targets")
        return None, False
    if p in OPTIMIZER_SCRIPT_TRIGGERS:
        tool_suites.add("optimizer")
        return None, False
    if p in PROOFS_SCRIPT_TRIGGERS:
        tool_suites.add("proofs")
        return None, False
    if p.startswith("scripts/"):
        return f"unknown script trigger: {p}", False

    if p.startswith("archive/live-kernel/") and p.endswith(".disp"):
        # Direct `vfs_hash()` input to `website/static/kernel.snap`; always rebuild/verify snapshot.
        tool_suites.add("proofs")
        return None, False
    if p.startswith("bench/antt/"):
        tool_suites.add("command")
        return None, False
    if p == "bench/proposals/frames.disp":
        tool_suites.add("optimizer")
        return None, False
    if _is_non_code_path(p):
        return None, False

    if p.startswith(("lib/", "test/", "examples/")) or p in ("GRADUAL.disp", "IDEAS.disp"):
        if p.startswith("lib/"):
            if p.endswith(".md"):
                return None, False
            if not p.endswith(".disp"):
                return f"unknown lib asset trigger: {p}", False
            tool_suites.add("proofs")
            if p.startswith("lib/legacy_compiler/flywheel/"):
                tool_suites.add("optimizer")
            if p.startswith("lib/gpu/"):
                tool_suites.add("targets")
            if not (repo_root / p).exists() and not p.endswith(".test.disp"):
                return f"deleted library module: {p}", False
        elif p.startswith(("test/x86/", "test/gpu/")):
            tool_suites.add("targets")
        elif p == "test/generation-fixture.disp":
            tool_suites.add("command")
        elif p.startswith("test/fixtures/optimizer/"):
            tool_suites.add("optimizer")
        elif p.startswith("examples/stage2-syntax/") or p in ("examples/hello.disp", "examples/echo.disp"):
            tool_suites.add("command")
        elif p.startswith("examples/"):
            if p.endswith((".disp", ".md")):
                return None, False
            return f"unknown example asset trigger: {p}", False
        elif p.startswith("test/") and not (p.endswith(".cases") or p.endswith(".disp")):
            if p.endswith(".md"):
                return None, False
            return f"unknown test asset trigger: {p}", False
        elif (p == "GRADUAL.disp" or p.endswith(".cases")) and not (repo_root / p).exists():
            # Deleted suite: still run proofs/native verification instead of silently skipping.
            tool_suites.add("proofs")
        elif p == "IDEAS.disp":
            tool_suites.add("proofs")

        for dep_suite in transitive_closure(reverse, [p]):
            if dep_suite in all_suites_set:
                affected_suites.add(dep_suite)
        if p in cmd_deps:
            tool_suites.add("command")
        if p in tgt_deps:
            tool_suites.add("targets")
        if p in opt_deps:
            tool_suites.add("optimizer")
        return None, False

    return f"unknown changed path: {p}", False


def analyze_changes(
    changed_files: list[str],
    *,
    event_name: str = "pull_request",
    repo_root: Path = ROOT,
    graph: tuple[dict[str, set[str]], dict[str, set[str]]] | None = None,
) -> dict[str, Any]:
    """Compute minimal sound CI execution plan for `changed_files`."""
    all_suites = discover_suites(repo_root)

    # Reject control characters or non-UTF-8 surrogates in changed paths immediately (fail closed).
    if any(ord(ch) < 0x20 or ord(ch) == 0x7F or 0xDC80 <= ord(ch) <= 0xDCFF for raw in changed_files for ch in raw):
        return _full_result(
            reason="control or non-UTF-8 byte in changed path",
            boot=True,
            stage0=True,
            website=True,
            all_suites=all_suites,
            stdlib_key=compute_stdlib_key(graph[0] if graph is not None else None, repo_root),
        )

    norm_files = sorted({normalize_relpath(p) for p in changed_files if normalize_relpath(p)})

    # Build full dependency graph when needed; ANY parse error fails closed to full (with boot=True).
    fwd_rev: tuple[dict[str, set[str]], dict[str, set[str]]] | None = graph
    graph_err: str | None = None
    if fwd_rev is None:
        try:
            fwd_rev = build_dependency_graph(repo_root)
        except (ParseError, OSError, UnicodeDecodeError) as exc:
            graph_err = str(exc)

    stdlib_key = compute_stdlib_key(fwd_rev[0] if fwd_rev is not None else None, repo_root)

    # workflow_dispatch, schedule, or any event other than pull_request/push: always full.
    if event_name not in ("pull_request", "push"):
        stage0 = any(STAGE0_RE.match(p) for p in norm_files)
        return _full_result(
            reason=f"full sweep for event {event_name}",
            boot=True,
            stage0=stage0,
            website=True,
            all_suites=all_suites,
            stdlib_key=stdlib_key,
        )

    stage0 = any(STAGE0_RE.match(p) for p in norm_files)
    website = any(WEBSITE_RE.match(p) for p in norm_files)
    boot = any(p.startswith(("boot/", "core/")) for p in norm_files)
    if fwd_rev is not None:
        boot_deps = transitive_closure(fwd_rev[0], [r for r in BOOT_ROOTS if r in fwd_rev[0]])
        boot = boot or any(p in boot_deps for p in norm_files)

    if not norm_files:
        if event_name == "push":
            return _full_result(
                reason="full sweep for push without verified diff range",
                boot=True,
                stage0=True,
                website=True,
                all_suites=all_suites,
                stdlib_key=stdlib_key,
            )
        return {
            "mode": "none",
            "reason": "no changed files",
            "code": False,
            "boot": False,
            "stage0": False,
            "website": False,
            "run_library": False,
            "library_files": [],
            "shards": [0],
            "shard_count": 1,
            "run_tools": False,
            "tool_suites": ["proofs"],
            "build_snap": False,
            "stdlib_key": stdlib_key,
        }

    for p in norm_files:
        if p in GLOBAL_FULL_EXACT or p.startswith(GLOBAL_FULL_PREFIXES):
            return _full_result(
                reason=f"global trigger: {p}",
                boot=True if event_name == "push" else (boot or (graph_err is not None)),
                stage0=stage0,
                website=True if event_name == "push" else website,
                all_suites=all_suites,
                stdlib_key=stdlib_key,
            )

    if fwd_rev is None:
        return _full_result(
            reason=f"fail-closed graph parse error: {graph_err}",
            boot=True,
            stage0=stage0,
            website=True if event_name == "push" else website,
            all_suites=all_suites,
            stdlib_key=stdlib_key,
        )

    forward, reverse = fwd_rev
    compiler_inputs = transitive_closure(forward, [r for r in COMPILER_ROOTS if r in forward])
    for p in norm_files:
        if p in compiler_inputs:
            return _full_result(
                reason=f"compiler input changed: {p}",
                boot=True if event_name == "push" else boot,
                stage0=stage0,
                website=True if event_name == "push" else website,
                all_suites=all_suites,
                stdlib_key=stdlib_key,
            )

    cmd_deps = transitive_closure(forward, [r for r in COMMAND_ROOTS if r in forward])
    tgt_deps = transitive_closure(forward, [r for r in TARGETS_ROOTS if r in forward])
    opt_roots = [*OPTIMIZER_ROOTS, *[k for k in forward if k.startswith("test/fixtures/optimizer/")]]
    opt_deps = transitive_closure(forward, [r for r in opt_roots if r in forward])

    all_suites_set = set(all_suites)
    affected_suites: set[str] = set()
    tool_suites: set[str] = set()
    saw_fast_python = False

    for p in norm_files:
        fail_reason, is_fast_py = _classify_changed_path(
            p,
            repo_root=repo_root,
            reverse=reverse,
            all_suites_set=all_suites_set,
            cmd_deps=cmd_deps,
            tgt_deps=tgt_deps,
            opt_deps=opt_deps,
            affected_suites=affected_suites,
            tool_suites=tool_suites,
        )
        if fail_reason is not None:
            return _full_result(
                reason=fail_reason,
                boot=True if event_name == "push" else boot,
                stage0=stage0,
                website=True if event_name == "push" else website,
                all_suites=all_suites,
                stdlib_key=stdlib_key,
            )
        saw_fast_python = saw_fast_python or is_fast_py

    ordered_suites = sorted(affected_suites)
    ordered_tools = [t for t in ALL_TOOL_SUITES if t in tool_suites]
    run_library = bool(ordered_suites)
    run_tools = bool(ordered_tools)
    code = run_library or run_tools

    # On `push` to `main`, only skip native CI if EVERY changed file is explicitly allowlisted
    # as non-code/non-snapshot; everything else fails closed to full verification + publish-seed.
    if event_name == "push":
        disallowed = [p for p in norm_files if not _is_push_skip_allowed(p)]
        if code or boot or stage0 or disallowed:
            why = (
                f"full sweep for push to main ({disallowed[0]})"
                if disallowed
                else "full sweep for code push to main"
            )
            return _full_result(
                reason=why,
                boot=True,
                stage0=stage0,
                website=True,
                all_suites=all_suites,
                stdlib_key=stdlib_key,
            )

    shard_count = compute_shard_count(ordered_suites, full=False) if run_library else 0
    build_snap = code and (website or "proofs" in tool_suites)

    if code:
        mode = "targeted"
        reason = f"targeted PR selection ({len(ordered_suites)} suites, {shard_count} shard(s), tools={ordered_tools})"
    elif saw_fast_python:
        mode = "python_only"
        reason = f"pure Python/tooling {event_name} (fast tests in changes; native jobs skipped)"
    else:
        mode = "none"
        reason = f"docs/website/non-code {event_name} (native jobs skipped)"

    return {
        "mode": mode,
        "reason": reason,
        "code": code,
        "boot": boot,
        "stage0": stage0,
        "website": website,
        "run_library": run_library,
        "library_files": ordered_suites,
        "shards": list(range(shard_count)) if shard_count else [0],
        "shard_count": max(1, shard_count),
        "run_tools": run_tools,
        "tool_suites": ordered_tools if ordered_tools else ["proofs"],
        "build_snap": build_snap,
        "stdlib_key": stdlib_key,
    }


def write_github_outputs(result: dict[str, Any], out_path: Path) -> None:
    lines = [
        f"mode={result['mode']}",
        f"code={'true' if result['code'] else 'false'}",
        f"boot={'true' if result['boot'] else 'false'}",
        f"stage0={'true' if result['stage0'] else 'false'}",
        f"website={'true' if result['website'] else 'false'}",
        f"run_library={'true' if result['run_library'] else 'false'}",
        f"run_tools={'true' if result['run_tools'] else 'false'}",
        f"build_snap={'true' if result['build_snap'] else 'false'}",
        f"shards={json.dumps(result['shards'], separators=(',', ':'))}",
        f"shard_count={result['shard_count']}",
        f"tool_suites={json.dumps(result['tool_suites'], separators=(',', ':'))}",
        f"library_files={json.dumps(result['library_files'], separators=(',', ':')) if result['mode'] == 'targeted' else ''}",
        f"stdlib_key={result['stdlib_key']}",
    ]
    with out_path.open("a", encoding="utf-8") as f:
        for line in lines:
            f.write(line + "\n")


def _git_diff_files(base: str, head: str, repo_root: Path) -> list[str]:
    out = subprocess.check_output(
        ["git", "-c", "core.quotePath=false", "diff", "--no-renames", "--name-only", "-z", base, head],
        cwd=repo_root,
    )
    return [chunk.decode("utf-8", errors="surrogateescape") for chunk in out.split(b"\0") if chunk]


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--event", default="pull_request", help="GitHub event name (pull_request, push, workflow_dispatch)")
    ap.add_argument("--repo-root", type=Path, default=ROOT)
    ap.add_argument("--files-file", type=Path, help="File listing changed paths (one per line, or NUL-delimited with --null)")
    ap.add_argument("--null", action="store_true", help="Read --files-file as NUL-delimited paths (matching git diff -z)")
    ap.add_argument("--git-diff", nargs=2, metavar=("BASE", "HEAD"), help="Compute changed paths via git diff BASE HEAD")
    ap.add_argument("--github-output", type=Path, help="Append GitHub Actions outputs to this file")
    ap.add_argument("--json", action="store_true", help="Print JSON summary to stdout")
    ap.add_argument("files", nargs="*", help="Changed paths (optional positional arguments)")
    args = ap.parse_args(argv)

    repo_root = args.repo_root.resolve()
    changed: list[str] = list(args.files)
    if args.files_file is not None:
        if args.null:
            raw = args.files_file.read_bytes()
            changed.extend(chunk.decode("utf-8", errors="surrogateescape") for chunk in raw.split(b"\0") if chunk)
        else:
            changed.extend(ln.strip() for ln in args.files_file.read_text(encoding="utf-8").splitlines() if ln.strip())
    if args.git_diff is not None:
        changed.extend(_git_diff_files(args.git_diff[0], args.git_diff[1], repo_root))

    res = analyze_changes(changed, event_name=args.event, repo_root=repo_root)
    if args.github_output is not None:
        write_github_outputs(res, args.github_output)
    if args.json:
        print(json.dumps(res, indent=2))
    else:
        print(f"ci_affected: mode={res['mode']} code={res['code']} boot={res['boot']} "
              f"stage0={res['stage0']} website={res['website']} "
              f"library={len(res['library_files']) if res['run_library'] else 0} "
              f"shards={res['shard_count'] if res['run_library'] else 0} "
              f"tools={res['tool_suites'] if res['run_tools'] else []} "
              f"({res['reason']})")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
