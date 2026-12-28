#!/usr/bin/env python
"""Multi-machine benchmark shard collection and safe import CLI for bench/suite/.

Subcommands:
  run <host> [--transport ssh|spark-run] [--work-name ...] [--remote-timeout 1800] [runner args...]
      Sync the repository to a remote Linux host, execute `bench/suite/harness/runner.py`
      remotely, and stream the resulting shard back via `tar` for validated import.

  spark <host> [runner args...]
      Backwards-compatible alias for `run <host> --transport spark-run`.

  import <dir_or_zip> [...]
      Validate and import downloaded CI artifact shard(s) (directories, .zip,
      or .tar/.tar.gz archives) into `bench/suite/runs/` without overwriting
      differing existing shards. Supports both `raw.jsonl` and `raw.jsonl.gz`.

  init-data-branch <dir>
      Write/refresh the orphan `bench-data` branch README.md and PR shard
      validation workflow inside `<dir>`.
"""

from __future__ import annotations

import argparse
from datetime import datetime, timezone
import gzip
import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import sys
import tarfile
import tempfile
from typing import Any
import zipfile
import zlib

HARNESS_DIR = Path(__file__).resolve().parent
if str(HARNESS_DIR) not in sys.path:
    sys.path.insert(0, str(HARNESS_DIR))

from schema import REPO_ROOT, RUNS_DIR, find_raw_jsonl, iter_raw_jsonl, sha256_file  # noqa: E402

SAFE_SEG_RE = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._-]{0,127}$")
SAFE_HOST_RE = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._:@-]{0,127}$")
VALID_KINDS = frozenset({"compile", "runtime", "jit_iter", "aa_control"})
VALID_PHASES = frozenset(
    {
        "cold-build",
        "cold-disk",
        "incr-unchanged",
        "incr-leaf",
        "incr-shared",
        "check",
        "bad-edit",
        "exec",
    }
)
REQUIRED_RAW_KEYS = frozenset(
    {
        "kind",
        "phase",
        "cell_id",
        "task",
        "lang",
        "backend",
        "profile",
        "track",
        "block",
        "round",
        "order_in_round",
        "env_pad_bytes",
        "is_aa_twin",
        "exit_code",
    }
)


class ShardValidationError(ValueError):
    """Raised when a run shard fails SCHEMA.md section 5 validation."""


class ShardConflictError(RuntimeError):
    """Raised when importing a shard would overwrite a differing existing shard."""


def _validate_safe_segment(value: Any, field_name: str) -> str:
    if not isinstance(value, str) or not value or not SAFE_SEG_RE.match(value) or value in (".", ".."):
        raise ShardValidationError(f"invalid {field_name!r}: {value!r}")
    return value


def _validate_safe_host(host: str) -> str:
    if not host or not SAFE_HOST_RE.match(host) or host.startswith("-"):
        raise ShardValidationError(f"invalid remote host: {host!r}")
    return host


def validate_shard_dir(shard_dir: Path) -> tuple[str, str, dict[str, Any], int]:
    """Validate manifest.json + raw.jsonl[.gz] in shard_dir against SCHEMA.md v1.

    Returns (machine_slug, campaign_id, manifest_dict, row_count).
    """
    manifest_path = shard_dir / "manifest.json"
    raw_path = find_raw_jsonl(shard_dir)
    if not manifest_path.is_file():
        raise ShardValidationError(f"missing manifest.json in {shard_dir}")
    if raw_path is None:
        raise ShardValidationError(f"missing raw.jsonl or raw.jsonl.gz in {shard_dir}")

    try:
        manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
    except Exception as exc:
        raise ShardValidationError(f"malformed manifest.json in {shard_dir}: {exc}") from exc

    if not isinstance(manifest, dict):
        raise ShardValidationError(f"manifest.json must be a JSON object in {shard_dir}")
    if manifest.get("schema_version") != 1:
        raise ShardValidationError(
            f"unsupported schema_version={manifest.get('schema_version')!r} in {manifest_path}"
        )

    campaign_id = _validate_safe_segment(manifest.get("campaign_id"), "campaign_id")
    if not isinstance(manifest.get("recorded_at"), str) or not manifest["recorded_at"].strip():
        raise ShardValidationError(f"missing recorded_at in {manifest_path}")

    machine = manifest.get("machine")
    if not isinstance(machine, dict):
        raise ShardValidationError(f"manifest.machine must be an object in {manifest_path}")
    machine_slug = _validate_safe_segment(machine.get("slug"), "machine.slug")

    for dict_key in ("config", "toolchains", "cells"):
        if not isinstance(manifest.get(dict_key), dict):
            raise ShardValidationError(f"manifest.{dict_key} must be an object in {manifest_path}")

    row_count = 0
    try:
        for lineno, s in iter_raw_jsonl(raw_path):
            try:
                row = json.loads(s)
            except json.JSONDecodeError as exc:
                raise ShardValidationError(f"{raw_path}:{lineno}: invalid JSON: {exc}") from exc
            if not isinstance(row, dict):
                raise ShardValidationError(f"{raw_path}:{lineno}: row must be a JSON object")
            missing = REQUIRED_RAW_KEYS - row.keys()
            if missing:
                raise ShardValidationError(
                    f"{raw_path}:{lineno}: missing required key(s): {', '.join(sorted(missing))}"
                )
            if row["kind"] not in VALID_KINDS:
                raise ShardValidationError(f"{raw_path}:{lineno}: invalid kind={row['kind']!r}")
            if row["phase"] not in VALID_PHASES:
                raise ShardValidationError(f"{raw_path}:{lineno}: invalid phase={row['phase']!r}")
            if not isinstance(row["is_aa_twin"], bool):
                raise ShardValidationError(
                    f"{raw_path}:{lineno}: is_aa_twin must be bool, got {type(row['is_aa_twin']).__name__}"
                )
            if not isinstance(row["exit_code"], int) or isinstance(row["exit_code"], bool):
                raise ShardValidationError(f"{raw_path}:{lineno}: exit_code must be int")
            row_count += 1
    except ShardValidationError:
        raise
    except (OSError, gzip.BadGzipFile, EOFError, zlib.error) as exc:
        raise ShardValidationError(f"{raw_path}: unreadable/corrupt raw file: {exc}") from exc

    summary_path = shard_dir / "summary.json"
    if summary_path.is_file():
        try:
            s_obj = json.loads(summary_path.read_text(encoding="utf-8"))
            if not isinstance(s_obj, dict):
                raise ShardValidationError(f"{summary_path} must be a JSON object")
        except ShardValidationError:
            raise
        except Exception as exc:
            raise ShardValidationError(f"malformed summary.json in {shard_dir}: {exc}") from exc

    return machine_slug, campaign_id, manifest, row_count


def _safe_extract_zip(zip_path: Path, dest_dir: Path) -> None:
    dest_resolved = dest_dir.resolve()
    with zipfile.ZipFile(zip_path, "r") as zf:
        for info in zf.infolist():
            member_path = Path(info.filename)
            if member_path.is_absolute() or ".." in member_path.parts:
                raise ShardValidationError(f"unsafe zip member path: {info.filename!r}")
            target = (dest_resolved / member_path).resolve()
            if not target.is_relative_to(dest_resolved):
                raise ShardValidationError(f"zip member escapes extraction dir: {info.filename!r}")
            if info.is_dir():
                target.mkdir(parents=True, exist_ok=True)
            else:
                target.parent.mkdir(parents=True, exist_ok=True)
                with zf.open(info, "r") as src_f, target.open("wb") as dst_f:
                    shutil.copyfileobj(src_f, dst_f)


def _safe_extract_tar(tar_path: Path, dest_dir: Path) -> None:
    dest_resolved = dest_dir.resolve()
    with tarfile.open(tar_path, "r:*") as tf:
        for member in tf.getmembers():
            member_path = Path(member.name)
            if member_path.is_absolute() or ".." in member_path.parts:
                raise ShardValidationError(f"unsafe tar member path: {member.name!r}")
            target = (dest_resolved / member_path).resolve()
            if not target.is_relative_to(dest_resolved):
                raise ShardValidationError(f"tar member escapes extraction dir: {member.name!r}")
            if member.isdir():
                target.mkdir(parents=True, exist_ok=True)
            elif member.isfile():
                target.parent.mkdir(parents=True, exist_ok=True)
                src_f = tf.extractfile(member)
                if src_f is None:
                    continue
                with src_f, target.open("wb") as dst_f:
                    shutil.copyfileobj(src_f, dst_f)
            else:
                raise ShardValidationError(f"unsupported non-file tar member: {member.name!r}")


def _discover_shard_dirs(root: Path) -> list[Path]:
    found: list[Path] = []
    if (root / "manifest.json").is_file() and find_raw_jsonl(root) is not None:
        return [root]
    for dirpath, dirnames, filenames in os.walk(root):
        dirnames.sort()
        if "manifest.json" in filenames and ("raw.jsonl" in filenames or "raw.jsonl.gz" in filenames):
            found.append(Path(dirpath))
            dirnames[:] = []  # Do not descend inside a shard directory.
    return sorted(found)


DEFAULT_MAX_SHARD_FILE_BYTES = 2 * 1024 * 1024  # Matches scripts/repo-hygiene.py 2 MiB tracked cap.

BENCH_DATA_README = """# Disp Benchmark Data (`bench-data`)

Accumulated multi-machine benchmark shards and merged reports for the Disp cross-compiler benchmark suite (`bench/suite/` on `main`). This is an orphan branch so historical measurement data accumulates without bloating `main`.

## Layout

- `runs/<machine_slug>/<campaign_id>/manifest.json` — machine, toolchain, config, and verified cell metadata (`SCHEMA.md` v1)
- `runs/<machine_slug>/<campaign_id>/raw.jsonl.gz` — gzip-compressed raw trial ledger (~10–50 KB per shard)
- `runs/<machine_slug>/<campaign_id>/summary.json` — hierarchical bootstrap CIs, PMU metrics, and ambiguity diagnostics
- `merged/merged.json` & `merged/report.html` — cross-machine aggregation and standalone HTML report across all accumulated shards

## Weekly CI Accumulation

The `.github/workflows/bench-suite.yml` workflow on `main` runs on `x86_64` and `aarch64`, imports the compressed shards here via `remote.py import --compress`, regenerates `merged/`, and commits them back to `bench-data`.

## Contributing a Machine Shard

1. From `main`, run the suite with compression enabled:
   ```bash
   nix develop ./bench/suite -c python bench/suite/harness/runner.py \\
     --workload bench --blocks 5 --rounds 5 --compress-raw \\
     --machine-slug <your-machine-slug>
   ```
2. Validate your shard locally:
   ```bash
   python bench/suite/harness/remote.py import --dry-run --require-compressed \\
     --max-file-bytes 2097152 bench/suite/runs/<your-machine-slug>/<campaign_id>
   ```
3. Open a pull request targeting the `bench-data` branch adding only `runs/<your-machine-slug>/<campaign_id>/{manifest.json,raw.jsonl.gz,summary.json}`.
   The `Validate Shard PR` workflow checks append-only paths, 2 MiB file limits, gzip compression, SCHEMA v1 validity, and clean aggregation.
"""

BENCH_DATA_VALIDATE_WORKFLOW = """name: Validate Shard PR

on:
  pull_request:
    branches: [bench-data]

permissions:
  contents: read

jobs:
  validate:
    name: Validate contributed benchmark shards
    runs-on: ubuntu-latest
    timeout-minutes: 15
    steps:
      - name: Checkout PR data branch
        uses: actions/checkout@v7
        with:
          path: pr-data
          fetch-depth: 0

      - name: Checkout trusted harness from main
        uses: actions/checkout@v7
        with:
          ref: main
          path: main-harness
          sparse-checkout: |
            bench/suite/harness
            bench/suite/tasks
            bench/suite/langs

      - name: Enforce append-only runs/ diff and file size limits
        env:
          BASE_SHA: ${{ github.event.pull_request.base.sha }}
        run: |
          set -euo pipefail
          python3 - "$BASE_SHA" <<'PY'
          import os, re, subprocess, sys
          from pathlib import Path

          base_sha = sys.argv[1]
          repo = Path("pr-data")
          out = subprocess.check_output(
              ["git", "-C", str(repo), "diff", "--name-status", "--no-renames", f"{base_sha}...HEAD"],
              text=True,
          )
          allowed_re = re.compile(
              r"^runs/[A-Za-z0-9][A-Za-z0-9._-]{0,127}/[A-Za-z0-9][A-Za-z0-9._-]{0,127}/"
              r"(?:manifest\\.json|raw\\.jsonl\\.gz|summary\\.json)$"
          )
          max_bytes = 2 * 1024 * 1024
          added_shards = set()
          errors = []
          for line in out.splitlines():
              if not line.strip():
                  continue
              status, path = line.split("\\t", 1)
              if status != "A":
                  errors.append(f"non-append change rejected ({status}): {path}")
                  continue
              if not allowed_re.match(path):
                  errors.append(f"disallowed path or uncompressed raw file: {path}")
                  continue
              full = repo / path
              size = full.stat().st_size
              if size > max_bytes:
                  errors.append(f"file exceeds 2 MiB limit ({size} bytes): {path}")
              added_shards.add(str(Path(path).parent))
          if not added_shards and not errors:
              errors.append("PR adds no benchmark shards under runs/<machine_slug>/<campaign_id>/")
          for shard in sorted(added_shards):
              if not (repo / shard / "manifest.json").is_file():
                  errors.append(f"missing manifest.json in {shard}")
              if not (repo / shard / "raw.jsonl.gz").is_file():
                  errors.append(f"missing raw.jsonl.gz in {shard}")
          if errors:
              for err in errors:
                  print(f"ERROR: {err}", file=sys.stderr)
              sys.exit(1)
          print(f"Diff policy OK: {len(added_shards)} new compressed shard(s) added.")
          PY

      - name: Validate SCHEMA v1 shards and test aggregation
        run: |
          set -euo pipefail
          tmp_dir="$(mktemp -d)"
          trap 'rm -rf "$tmp_dir"' EXIT
          python3 main-harness/bench/suite/harness/remote.py import \\
            --dry-run --require-compressed --max-file-bytes 2097152 \\
            --runs-dir "$tmp_dir/runs" pr-data/runs
          python3 main-harness/bench/suite/harness/aggregate.py \\
            --runs-dir pr-data/runs --out-dir "$tmp_dir/merged" --bootstrap-iters 200
"""


def _raw_content_sha256(path: Path) -> str:
    """Hash logical (uncompressed) JSONL bytes so raw.jsonl and raw.jsonl.gz compare cleanly."""
    h = hashlib.sha256()
    opener = gzip.open if path.suffix == ".gz" else open
    with opener(path, "rb") as fh:
        while chunk := fh.read(65536):
            h.update(chunk)
    return h.hexdigest()


def _compact_json_bytes(path: Path) -> bytes:
    """Serialize JSON compactly (no indentation whitespace) for size-capped bench-data imports."""
    obj = json.loads(path.read_text(encoding="utf-8"))
    return (json.dumps(obj, separators=(",", ":")) + "\n").encode("utf-8")


def _gzip_copy(src: Path, dst: Path) -> None:
    """Deterministically gzip src to dst (mtime=0 for reproducible bytes)."""
    with src.open("rb") as fin, dst.open("wb") as raw_out:
        with gzip.GzipFile(filename="", mode="wb", fileobj=raw_out, compresslevel=6, mtime=0) as gz:
            shutil.copyfileobj(fin, gz)


def init_bench_data_branch(root: Path, *, write_workflow: bool = True) -> dict[str, str]:
    """Ensure orphan bench-data branch scaffolding (README.md, optional validator workflow, dirs) exists."""
    root = root.resolve()
    (root / "runs").mkdir(parents=True, exist_ok=True)
    (root / "merged").mkdir(parents=True, exist_ok=True)
    readme_path = root / "README.md"
    readme_path.write_text(BENCH_DATA_README, encoding="utf-8")
    out: dict[str, str] = {"readme": str(readme_path)}
    if write_workflow:
        wf_dir = root / ".github" / "workflows"
        wf_dir.mkdir(parents=True, exist_ok=True)
        wf_path = wf_dir / "validate-shard.yml"
        wf_path.write_text(BENCH_DATA_VALIDATE_WORKFLOW, encoding="utf-8")
        out["workflow"] = str(wf_path)
    return out


def import_shard_dir(
    shard_dir: Path,
    *,
    runs_dir: Path = RUNS_DIR,
    dry_run: bool = False,
    resummarize: bool = False,
    compress: bool = False,
    require_compressed: bool = False,
    max_file_bytes: int | None = None,
) -> dict[str, Any]:
    """Validate and safely install one shard into runs_dir/<slug>/<campaign_id>."""
    machine_slug, campaign_id, _manifest, row_count = validate_shard_dir(shard_dir)
    src_raw = find_raw_jsonl(shard_dir)
    assert src_raw is not None
    if require_compressed and src_raw.name != "raw.jsonl.gz":
        raise ShardValidationError(
            f"uncompressed {src_raw.name} rejected by --require-compressed in {shard_dir} "
            "(re-run with --compress-raw or import with --compress)"
        )
    if max_file_bytes is not None:
        manifest_size = (shard_dir / "manifest.json").stat().st_size
        if manifest_size > max_file_bytes:
            raise ShardValidationError(
                f"manifest.json exceeds {max_file_bytes} bytes ({manifest_size}) in {shard_dir}"
            )
        summary_src = shard_dir / "summary.json"
        if summary_src.is_file() and not resummarize:
            sum_size = len(_compact_json_bytes(summary_src)) if compress else summary_src.stat().st_size
            if sum_size > max_file_bytes:
                raise ShardValidationError(
                    f"summary.json exceeds {max_file_bytes} bytes ({sum_size}) in {shard_dir}"
                )
        if not (compress and src_raw.name == "raw.jsonl"):
            raw_size = src_raw.stat().st_size
            if raw_size > max_file_bytes:
                raise ShardValidationError(
                    f"{src_raw.name} exceeds {max_file_bytes} bytes ({raw_size}) in {shard_dir}"
                )

    dest_dir = (runs_dir / machine_slug / campaign_id).resolve()

    if dest_dir.exists():
        existing_manifest = dest_dir / "manifest.json"
        existing_raw = find_raw_jsonl(dest_dir)
        if (
            existing_manifest.is_file()
            and existing_raw is not None
            and sha256_file(existing_manifest) == sha256_file(shard_dir / "manifest.json")
            and _raw_content_sha256(existing_raw) == _raw_content_sha256(src_raw)
        ):
            if resummarize and not dry_run:
                _try_summarize(dest_dir)
            return {
                "status": "identical",
                "machine_slug": machine_slug,
                "campaign_id": campaign_id,
                "dest": str(dest_dir),
                "rows": row_count,
            }
        raise ShardConflictError(
            f"refusing to overwrite differing existing shard at {dest_dir} "
            f"(source: {shard_dir})"
        )

    if dry_run:
        if compress and src_raw.name == "raw.jsonl" and max_file_bytes is not None:
            with tempfile.NamedTemporaryFile(prefix="disp-bench-gz-", suffix=".gz") as tmp_gz:
                _gzip_copy(src_raw, Path(tmp_gz.name))
                gz_size = Path(tmp_gz.name).stat().st_size
                if gz_size > max_file_bytes:
                    raise ShardValidationError(
                        f"compressed raw.jsonl.gz exceeds {max_file_bytes} bytes ({gz_size}) in {shard_dir}"
                    )
        return {
            "status": "would_import",
            "machine_slug": machine_slug,
            "campaign_id": campaign_id,
            "dest": str(dest_dir),
            "rows": row_count,
        }

    dest_dir.parent.mkdir(parents=True, exist_ok=True)
    stage_dir = Path(tempfile.mkdtemp(prefix=f".import-{campaign_id}-", dir=dest_dir.parent))
    try:
        shutil.copy2(shard_dir / "manifest.json", stage_dir / "manifest.json")
        if compress and src_raw.name == "raw.jsonl":
            dst_raw = stage_dir / "raw.jsonl.gz"
            _gzip_copy(src_raw, dst_raw)
            if max_file_bytes is not None and dst_raw.stat().st_size > max_file_bytes:
                raise ShardValidationError(
                    f"compressed raw.jsonl.gz exceeds {max_file_bytes} bytes ({dst_raw.stat().st_size}) in {shard_dir}"
                )
        else:
            shutil.copy2(src_raw, stage_dir / src_raw.name)
        if (shard_dir / "summary.json").is_file() and not resummarize:
            if compress:
                (stage_dir / "summary.json").write_bytes(_compact_json_bytes(shard_dir / "summary.json"))
            else:
                shutil.copy2(shard_dir / "summary.json", stage_dir / "summary.json")
        os.rename(stage_dir, dest_dir)
    except Exception:
        shutil.rmtree(stage_dir, ignore_errors=True)
        raise

    if resummarize or not (dest_dir / "summary.json").is_file():
        _try_summarize(dest_dir)
        if compress and (dest_dir / "summary.json").is_file():
            (dest_dir / "summary.json").write_bytes(_compact_json_bytes(dest_dir / "summary.json"))
    if max_file_bytes is not None and (dest_dir / "summary.json").is_file():
        sum_size = (dest_dir / "summary.json").stat().st_size
        if sum_size > max_file_bytes:
            shutil.rmtree(dest_dir, ignore_errors=True)
            raise ShardValidationError(
                f"generated summary.json exceeds {max_file_bytes} bytes ({sum_size}) for {dest_dir}"
            )

    return {
        "status": "imported",
        "machine_slug": machine_slug,
        "campaign_id": campaign_id,
        "dest": str(dest_dir),
        "rows": row_count,
    }


def _try_summarize(shard_dir: Path) -> None:
    try:
        from stats import summarize_campaign  # type: ignore[import-not-found]

        summarize_campaign(shard_dir)
    except ImportError:
        pass
    except Exception as exc:
        print(f"[remote] WARN summarize_campaign failed for {shard_dir}: {exc}", file=sys.stderr)


def _extract_flag_value(args: list[str], flag: str) -> str | None:
    for i, tok in enumerate(args):
        if tok == flag and i + 1 < len(args):
            return args[i + 1]
        if tok.startswith(flag + "="):
            return tok.split("=", 1)[1]
    return None


def _default_work_name() -> str:
    raw = f"disp-bench-{REPO_ROOT.name}"
    cleaned = re.sub(r"[^A-Za-z0-9._-]+", "-", raw).strip("-")
    return cleaned or "disp-bench"


def _sync_repo_ssh(host: str, remote_dir: str) -> int:
    mkdir_res = subprocess.run(
        ["ssh", host, f"mkdir -p {shlex.quote(remote_dir)}"],
        cwd=REPO_ROOT,
    )
    if mkdir_res.returncode != 0:
        return mkdir_res.returncode

    if shutil.which("rsync"):
        rsync_cmd = [
            "rsync",
            "-az",
            "--delete",
            "--exclude=.git/",
            "--exclude=node_modules/",
            "--exclude=bench/suite/runs/",
            "--exclude=.disp-cache/",
            "--exclude=.disp-test-cache/",
            "--exclude=target/",
            f"{REPO_ROOT}/",
            f"{host}:{remote_dir}/",
        ]
        res = subprocess.run(rsync_cmd, cwd=REPO_ROOT)
        return res.returncode

    tar_cmd = [
        "tar",
        "--exclude=.git",
        "--exclude=node_modules",
        "--exclude=bench/suite/runs",
        "--exclude=.disp-cache",
        "--exclude=.disp-test-cache",
        "--exclude=target",
        "-cf",
        "-",
        ".",
    ]
    ssh_cmd = ["ssh", host, f"tar -xf - -C {shlex.quote(remote_dir)}"]
    p_tar = subprocess.Popen(tar_cmd, cwd=REPO_ROOT, stdout=subprocess.PIPE)
    p_ssh = subprocess.Popen(ssh_cmd, stdin=p_tar.stdout)
    assert p_tar.stdout is not None
    p_tar.stdout.close()
    rc_ssh = p_ssh.wait()
    rc_tar = p_tar.wait()
    return rc_ssh if rc_ssh != 0 else rc_tar


def cmd_run(
    argv: list[str],
    *,
    default_transport: str = "ssh",
    prog: str = "remote.py run",
) -> int:
    ap = argparse.ArgumentParser(
        prog=prog,
        description="Sync repository, run bench/suite/harness/runner.py on a remote host, and import the resulting shard.",
    )
    ap.add_argument("host", help="Target remote hostname (or user@host for ssh transport)")
    ap.add_argument(
        "--transport",
        choices=("ssh", "spark-run"),
        default=default_transport,
        help=f"Remote transport backend (default: {default_transport})",
    )
    ap.add_argument(
        "--work-name",
        default=_default_work_name(),
        help="Remote work directory name (passed to spark-run --name, or subdirectory under --remote-dir for ssh)",
    )
    ap.add_argument(
        "--remote-dir",
        default=None,
        help="Remote workspace path for ssh transport (default: disp-bench/<work-name> under remote $HOME)",
    )
    ap.add_argument(
        "--runs-dir",
        type=Path,
        default=RUNS_DIR,
        help="Local runs/ directory to import the pulled shard into",
    )
    ap.add_argument(
        "--remote-timeout",
        type=int,
        default=1800,
        help="Remote hard timeout in seconds (prevents orphaned remote jobs on disconnect; default 1800)",
    )
    ns, runner_args = ap.parse_known_args(argv)
    if runner_args and runner_args[0] == "--":
        runner_args = runner_args[1:]

    try:
        _validate_safe_host(ns.host)
        _validate_safe_segment(ns.work_name, "work_name")
    except ShardValidationError as exc:
        print(f"[remote] ERROR: {exc}", file=sys.stderr)
        return 2

    transport = ns.transport
    if transport == "spark-run":
        if not shutil.which("spark-run"):
            print("[remote] ERROR: 'spark-run' not found on PATH", file=sys.stderr)
            return 2
    else:
        if not shutil.which("ssh"):
            print("[remote] ERROR: 'ssh' not found on PATH", file=sys.stderr)
            return 2

    if _extract_flag_value(runner_args, "--out-dir") is not None:
        print(
            f"[remote] ERROR: do not pass --out-dir to `{prog}`; "
            "shards are placed in bench/suite/runs/<machine_slug>/<campaign_id>/",
            file=sys.stderr,
        )
        return 2

    slug = _extract_flag_value(runner_args, "--machine-slug")
    if slug is None:
        host_part = ns.host.split("@")[-1]
        slug = re.sub(r"[^A-Za-z0-9._-]+", "-", host_part).strip("-") or "remote-host"
        runner_args = ["--machine-slug", slug, *runner_args]
    _validate_safe_segment(slug, "machine_slug")

    campaign_id = _extract_flag_value(runner_args, "--campaign-id")
    if campaign_id is None:
        stamp = datetime.now(timezone.utc).strftime("%Y%m%dT%H%M%SZ")
        campaign_id = f"{stamp}-{slug}"
        runner_args = ["--campaign-id", campaign_id, *runner_args]
    _validate_safe_segment(campaign_id, "campaign_id")

    is_dry_run = "--dry-run" in runner_args
    r_timeout = max(0, int(ns.remote_timeout))
    rel_shard = f"{slug}/{campaign_id}"

    if transport == "spark-run":
        remote_script = (
            f'PY=$(command -v python3 || command -v python); '
            f'if [ "{r_timeout}" -gt 0 ] && command -v timeout >/dev/null 2>&1; then '
            f'exec timeout --kill-after=10 "{r_timeout}s" "$PY" bench/suite/harness/runner.py "$@"; '
            f'else exec "$PY" bench/suite/harness/runner.py "$@"; fi'
        )
        remote_py_cmd = ["sh", "-c", remote_script, "runner", *runner_args]
        run_cmd = ["spark-run", ns.host, "--name", ns.work_name, "--", *remote_py_cmd]
        print(
            f"[remote] syncing and running on {ns.host} via spark-run "
            f"(work={ns.work_name}, campaign={campaign_id})",
            file=sys.stderr,
        )
        res = subprocess.run(run_cmd, cwd=REPO_ROOT)
        if res.returncode != 0:
            return res.returncode
        if is_dry_run:
            return 0
        pull_cmd = [
            "spark-run",
            ns.host,
            "--no-sync",
            "--name",
            ns.work_name,
            "--",
            "tar",
            "-C",
            "bench/suite/runs",
            "-czf",
            "-",
            rel_shard,
        ]
    else:
        remote_dir = ns.remote_dir or f"disp-bench/{ns.work_name}"
        print(
            f"[remote] syncing repo to {ns.host}:{remote_dir} via ssh (campaign={campaign_id})",
            file=sys.stderr,
        )
        sync_rc = _sync_repo_ssh(ns.host, remote_dir)
        if sync_rc != 0:
            return sync_rc

        quoted_args = " ".join(shlex.quote(a) for a in runner_args)
        remote_cmd = (
            f"cd {shlex.quote(remote_dir)} && "
            f"PY=$(command -v python3 || command -v python) && "
            f"if [ {r_timeout} -gt 0 ] && command -v timeout >/dev/null 2>&1; then "
            f'exec timeout --kill-after=10 "{r_timeout}s" "$PY" bench/suite/harness/runner.py {quoted_args}; '
            f'else exec "$PY" bench/suite/harness/runner.py {quoted_args}; fi'
        )
        print(f"[remote] running on {ns.host} via ssh (campaign={campaign_id})", file=sys.stderr)
        res = subprocess.run(["ssh", ns.host, remote_cmd], cwd=REPO_ROOT)
        if res.returncode != 0:
            return res.returncode
        if is_dry_run:
            return 0
        pull_cmd = [
            "ssh",
            ns.host,
            f"tar -C {shlex.quote(remote_dir + '/bench/suite/runs')} -czf - {shlex.quote(rel_shard)}",
        ]

    print(f"[remote] pulling bench/suite/runs/{rel_shard} from {ns.host}", file=sys.stderr)

    with tempfile.TemporaryDirectory(prefix="disp-bench-remote-pull-") as td:
        td_path = Path(td)
        tar_path = td_path / "shard.tar.gz"
        with tar_path.open("wb") as tar_fh:
            pull_proc = subprocess.run(
                pull_cmd,
                cwd=REPO_ROOT,
                stdout=tar_fh,
                stderr=subprocess.PIPE,
            )
        if pull_proc.returncode != 0:
            err_msg = pull_proc.stderr.decode("utf-8", errors="replace").strip()
            print(f"[remote] ERROR pulling shard from {ns.host}: {err_msg}", file=sys.stderr)
            return pull_proc.returncode

        extract_dir = td_path / "extracted"
        extract_dir.mkdir()
        try:
            _safe_extract_tar(tar_path, extract_dir)
            pulled_shard = extract_dir / slug / campaign_id
            result = import_shard_dir(pulled_shard, runs_dir=ns.runs_dir)
        except (ShardValidationError, ShardConflictError, tarfile.TarError) as exc:
            print(f"[remote] ERROR importing pulled shard: {exc}", file=sys.stderr)
            return 1

    print(json.dumps(result, indent=2))
    return 0


def cmd_spark(argv: list[str]) -> int:
    """Backwards-compatible alias for `remote.py run --transport spark-run`."""
    return cmd_run(argv, default_transport="spark-run", prog="remote.py spark")


def cmd_import(argv: list[str]) -> int:
    ap = argparse.ArgumentParser(
        prog="remote.py import",
        description="Safely validate and import benchmark run shard(s) from directories or archives.",
    )
    ap.add_argument("sources", nargs="+", type=Path, help="Shard directory, parent dir, .zip, or .tar.gz")
    ap.add_argument("--runs-dir", type=Path, default=RUNS_DIR, help="Destination runs/ directory")
    ap.add_argument("--dry-run", action="store_true", help="Validate without writing into runs/")
    ap.add_argument("--resummarize", action="store_true", help="Recompute summary.json via stats.py")
    ap.add_argument("--compress", action="store_true", help="Compress plain raw.jsonl into raw.jsonl.gz on import")
    ap.add_argument(
        "--require-compressed",
        action="store_true",
        help="Reject shards that use uncompressed raw.jsonl instead of raw.jsonl.gz",
    )
    ap.add_argument(
        "--max-file-bytes",
        type=int,
        default=None,
        help="Fail if any shard file exceeds this byte limit (e.g. 2097152 for 2 MiB)",
    )
    args = ap.parse_args(argv)

    results: list[dict[str, Any]] = []
    errors: list[str] = []

    with tempfile.TemporaryDirectory(prefix="disp-bench-import-") as td:
        tmp_root = Path(td)
        shard_dirs: list[Path] = []
        for idx, src in enumerate(args.sources):
            src_resolved = src.resolve()
            if not src_resolved.exists():
                errors.append(f"source not found: {src}")
                continue
            if src_resolved.is_dir():
                found = _discover_shard_dirs(src_resolved)
                if not found:
                    errors.append(f"no shard (manifest.json + raw.jsonl[.gz]) found under {src}")
                shard_dirs.extend(found)
            elif zipfile.is_zipfile(src_resolved):
                ex = tmp_root / f"zip_{idx}"
                ex.mkdir()
                try:
                    _safe_extract_zip(src_resolved, ex)
                except (ShardValidationError, zipfile.BadZipFile) as exc:
                    errors.append(f"{src}: {exc}")
                    continue
                found = _discover_shard_dirs(ex)
                if not found:
                    errors.append(f"no shard found in zip archive {src}")
                shard_dirs.extend(found)
            elif tarfile.is_tarfile(src_resolved):
                ex = tmp_root / f"tar_{idx}"
                ex.mkdir()
                try:
                    _safe_extract_tar(src_resolved, ex)
                except (ShardValidationError, tarfile.TarError) as exc:
                    errors.append(f"{src}: {exc}")
                    continue
                found = _discover_shard_dirs(ex)
                if not found:
                    errors.append(f"no shard found in tar archive {src}")
                shard_dirs.extend(found)
            else:
                errors.append(f"unsupported archive/file type: {src}")

        for sdir in shard_dirs:
            try:
                res = import_shard_dir(
                    sdir,
                    runs_dir=args.runs_dir,
                    dry_run=args.dry_run,
                    resummarize=args.resummarize,
                    compress=args.compress,
                    require_compressed=args.require_compressed,
                    max_file_bytes=args.max_file_bytes,
                )
                results.append(res)
            except (ShardValidationError, ShardConflictError) as exc:
                errors.append(str(exc))

    output = {"imported": results, "errors": errors}
    print(json.dumps(output, indent=2))
    return 1 if errors else 0


def cmd_init_data_branch(argv: list[str]) -> int:
    ap = argparse.ArgumentParser(
        prog="remote.py init-data-branch",
        description="Write/refresh orphan bench-data branch README.md and PR shard validation workflow.",
    )
    ap.add_argument("target_dir", type=Path, help="Checked-out bench-data worktree directory")
    ap.add_argument(
        "--no-workflow",
        action="store_true",
        help="Skip writing .github/workflows/validate-shard.yml (required for GITHUB_TOKEN pushes without workflows scope)",
    )
    args = ap.parse_args(argv)
    written = init_bench_data_branch(args.target_dir, write_workflow=not args.no_workflow)
    print(json.dumps(written, indent=2))
    return 0


def main(argv: list[str] | None = None) -> int:
    raw_argv = list(sys.argv[1:] if argv is None else argv)
    if not raw_argv or raw_argv[0] in ("-h", "--help"):
        print(
            "usage: remote.py {run,spark,import,init-data-branch} ...\n\n"
            "subcommands:\n"
            "  run <host> [--transport ssh|spark-run] [runner args...]  Sync, run remotely, and pull shard via tar\n"
            "  spark <host> [runner args...]                            Alias for 'run --transport spark-run'\n"
            "  import <dir_or_zip> [...]                                Validate and import CI artifact shard(s)\n"
            "  init-data-branch <dir>                                   Write bench-data README and PR validator workflow\n"
        )
        return 0
    sub = raw_argv[0]
    rest = raw_argv[1:]
    if sub == "run":
        return cmd_run(rest, default_transport="ssh", prog="remote.py run")
    if sub == "spark":
        return cmd_spark(rest)
    if sub == "import":
        return cmd_import(rest)
    if sub == "init-data-branch":
        return cmd_init_data_branch(rest)
    print(
        f"remote.py: unknown subcommand {sub!r} (expected 'run', 'spark', 'import', or 'init-data-branch')",
        file=sys.stderr,
    )
    return 2


if __name__ == "__main__":
    raise SystemExit(main())
