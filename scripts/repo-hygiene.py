#!/usr/bin/env python
"""Repository hygiene gate for CI and local checks.

Fails if:
1. Any tracked file matches `.gitignore` (`git ls-files -c -i --exclude-standard`).
2. Any committed `.pdf` has a tracked sibling `.typ` source.
3. Any tracked file exceeds `MAX_TRACKED_BYTES` (2 MiB) unless allowlisted.
4. Any local link or `#anchor` in active guides or plans is broken.
5. Any file under `lib/wire/` or `lib/compiler/` transitively imports `lib/legacy_compiler/`.
"""

from pathlib import Path
import re
import subprocess
import sys

ROOT = Path(__file__).resolve().parent.parent
MAX_TRACKED_BYTES = 2 * 1024 * 1024
LARGE_FILE_ALLOWLIST: set[str] = set()

ACTIVE_DOCS = [
    "README.md",
    "GOALS.md",
    "TYPE_SYSTEM_GOALS.md",
    "SUBSTRATE_GOALS.md",
    "CATEGORICAL_SOUNDNESS_PLAN.md",
    "COMPILER_PLAN.md",
    "CONTINUOUS_RSI.md",
    "FOUNDATIONS.md",
    "REVIEW_RUBRIC.md",
    "PEDAGOGY_RUBRIC.md",
    "scripts/README.md",
    "core/chk/README.md",
    "bench/antt/README.md",
    "bench/assoc/README.md",
    "bench/clbg/README.md",
    "bench/proposals/README.md",
    "bench/suite/README.md",
    "bench/suite/SCHEMA.md",
    "bench/wire/GPU_OPT_RESULTS.md",
    "research/LINEAR_EFFECT_WIRING.md",
    "research/LOB_AND_CURRY.md",
    "research/CLAIMS_OVER_TREES.md",
    "research/SIGNAL_FABRIC.md",
]

# User-facing docs, Typst specs, and website pedagogy sources where inline code
# paths (`core/...`, `lib/...`, etc.) must point to real tracked/existing files.
PEDAGOGY_PATH_DOCS = [
    "README.md",
    "GOALS.md",
    "TYPE_SYSTEM_GOALS.md",
    "SUBSTRATE_GOALS.md",
    "FOUNDATIONS.md",
    "REVIEW_RUBRIC.md",
    "PEDAGOGY_RUBRIC.md",
    "SYNTAX.typ",
    "TYPE_SYSTEM.typ",
    "website/src/lib/playground/RUBRIC.md",
    "website/src/lib/playground/curriculum.ts",
    "website/src/routes/+page.svelte",
]

INLINE_REPO_PATH_RES = (
    re.compile(
        r"`((?:core|lib|scripts|examples|test|bench|boot|research|archive|website)"
        r"/[A-Za-z0-9_./-]+\.(?:disp|py|sh|md|typ|lean|v|c|h|rs|cases|json|ts|mts|svelte))`"
    ),
    re.compile(
        r"<code>((?:core|lib|scripts|examples|test|bench|boot|research|archive|website)"
        r"/[A-Za-z0-9_./-]+\.(?:disp|py|sh|md|typ|lean|v|c|h|rs|cases|json|ts|mts|svelte))</code>"
    ),
)

LEGACY = "lib/legacy_compiler/"
LEGACY_FREE = ("lib/wire/", "lib/compiler/")


def git_lines(*args: str) -> list[str]:
    out = subprocess.check_output(["git", *args], cwd=ROOT, text=True)
    return [line for line in out.splitlines() if line]


def import_closure(root: str, sources: list[str]) -> list[str] | None:
    """Files reachable from `root`, or None when an import cannot be followed."""
    run = subprocess.run(["awk", "-f", "scripts/compiler-inputs.awk", root], cwd=ROOT, text=True,
                         input="\n".join(sources) + "\n", capture_output=True)
    return run.stdout.split("\0")[:-1] if run.returncode == 0 else None


def legacy_import_errors(sources: list[str]) -> list[str]:
    errors = []
    for root in (s for s in sources if s.startswith(LEGACY_FREE)):
        closure = import_closure(root, sources)
        if closure is None:
            errors.append(f"cannot resolve the imports of {root}")
        else:
            errors.extend(f"{root} transitively imports {dep}" for dep in closure if dep.startswith(LEGACY))
    return errors


def heading_slugs(path: Path) -> set[str]:
    slugs: set[str] = set()
    counts: dict[str, int] = {}
    in_code = False
    for line in path.read_text(errors="ignore").splitlines():
        if line.strip().startswith("```"):
            in_code = not in_code
            continue
        if in_code:
            continue
        for m in re.finditer(r'<a\s+id="([^"]+)"', line):
            slugs.add(m.group(1))
        m = re.match(r"^#{1,6}\s+(.*)$", line)
        if not m:
            continue
        raw = m.group(1).strip()
        raw = re.sub(r"\[([^\]]+)\]\([^)]+\)", r"\1", raw)
        raw = re.sub(r"`([^`]+)`", r"\1", raw)
        # Match GitHub's github-slugger: drop non-word/space/hyphen, map each space to '-'.
        cleaned = re.sub(r"[^\w\s-]", "", raw.lower(), flags=re.UNICODE).strip()
        slug = re.sub(r" ", "-", cleaned)
        collapsed = re.sub(r"\s+", "-", cleaned)
        for base in ({slug, collapsed}):
            if base in counts:
                counts[base] += 1
                slugs.add(f"{base}-{counts[base]}")
            else:
                counts[base] = 0
                slugs.add(base)
    return slugs


def main() -> int:
    errors: list[str] = []

    ignored_tracked = git_lines("ls-files", "-c", "-i", "--exclude-standard")
    for path in ignored_tracked:
        errors.append(f"tracked file matches .gitignore: {path}")

    tracked = set(git_lines("ls-files"))
    for path in sorted(tracked):
        if path.endswith(".pdf") and (path[:-4] + ".typ") in tracked:
            errors.append(f"committed PDF duplicates tracked .typ source: {path}")
        if path not in LARGE_FILE_ALLOWLIST:
            fp = ROOT / path
            if fp.is_file() and not fp.is_symlink():
                size = fp.stat().st_size
                if size > MAX_TRACKED_BYTES:
                    mb = size / (1024 * 1024)
                    limit_mb = MAX_TRACKED_BYTES / (1024 * 1024)
                    errors.append(f"tracked file exceeds {limit_mb:.0f} MiB limit ({mb:.2f} MiB): {path}")

    slug_cache: dict[Path, set[str]] = {}
    for rel in ACTIVE_DOCS:
        doc = ROOT / rel
        if not doc.exists():
            continue
        in_code = False
        for lineno, line in enumerate(doc.read_text(errors="ignore").splitlines(), 1):
            if line.strip().startswith("```"):
                in_code = not in_code
                continue
            if in_code:
                continue
            for m in re.finditer(r"(?<!!)\[[^\]]+\]\(([^)]+)\)", line):
                url = m.group(1).strip()
                if url.startswith(("http://", "https://", "mailto:")):
                    continue
                target, _, frag = url.partition("#")
                tp = doc if not target else (doc.parent / target).resolve()
                if not tp.exists():
                    errors.append(f"{rel}:{lineno}: broken link target {url}")
                elif frag and tp.is_file() and tp.suffix == ".md":
                    slugs = slug_cache.setdefault(tp, heading_slugs(tp))
                    if frag not in slugs:
                        errors.append(f"{rel}:{lineno}: broken markdown anchor {url}")

    path_docs: list[Path] = [ROOT / rel for rel in PEDAGOGY_PATH_DOCS]
    learn_dir = ROOT / "website/src/lib/learn"
    if learn_dir.is_dir():
        path_docs.extend(sorted(p for p in learn_dir.rglob("*") if p.is_file()))
    for doc in path_docs:
        if not doc.exists():
            continue
        rel = doc.relative_to(ROOT).as_posix()
        in_code = False
        for lineno, line in enumerate(doc.read_text(errors="ignore").splitlines(), 1):
            if line.strip().startswith("```"):
                in_code = not in_code
                continue
            if in_code:
                continue
            for rx in INLINE_REPO_PATH_RES:
                for m in rx.finditer(line):
                    ref = m.group(1)
                    if not (ROOT / ref).exists():
                        errors.append(f"{rel}:{lineno}: broken inline repo path {ref}")

    sources = git_lines("ls-files", "--cached", "--others", "--exclude-standard", "*.disp")
    errors.extend(legacy_import_errors([s for s in sources if (ROOT / s).is_file()]))

    if errors:
        for err in errors:
            print(f"repo-hygiene: {err}", file=sys.stderr)
        return 1
    print(f"repo-hygiene: ok ({len(tracked)} tracked files, {len(ACTIVE_DOCS)} active docs checked)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
