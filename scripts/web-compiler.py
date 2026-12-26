#!/usr/bin/env python
"""Package the native frontend and its verified modules for the browser worker."""

import argparse
import gzip
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys
from tempfile import NamedTemporaryFile, TemporaryDirectory
from urllib.error import HTTPError, URLError
from urllib.request import urlopen

ROOT = Path(__file__).resolve().parents[1]
SOURCE = Path(__file__).with_suffix(".disp").resolve()
OUTPUT = ROOT / "website/static/kernel.snap"
DEFAULT_SEED_URL = "https://github.com/libdither/disp/releases/download/seed-latest"
SHA256_RE = re.compile(r"^[0-9a-f]{64}$")


def vfs_hash():
    files = [ROOT / "IDEAS.disp", *(ROOT / "core").glob("*.lock.json")]
    for directory in ("lib", "core", "archive/live-kernel"):
        files.extend((ROOT / directory).rglob("*.disp"))
    digest = hashlib.sha256()
    for p in sorted(files, key=str):
        if not p.name.startswith("__site_example_"):
            digest.update(f"/{p.relative_to(ROOT).as_posix()}\0".encode() + p.read_bytes() + b"\0")
    return digest.hexdigest()


def pack(data, roots):
    header = {
        "version": 2, "vfs": vfs_hash(), "source": hashlib.sha256(SOURCE.read_bytes()).hexdigest(),
        "roots": roots, "sha256": hashlib.sha256(data).hexdigest(),
    }
    return json.dumps(header, separators=(",", ":")).encode() + b"\n" + gzip.compress(data, mtime=0)


def check(image):
    if b"\n" not in image:
        raise ValueError("stale or invalid playground image. Run scripts/web-compiler.py --ensure")
    line, payload = image.split(b"\n", 1)
    try:
        header = json.loads(line)
        data = gzip.decompress(payload)
    except (ValueError, OSError, EOFError) as exc:
        raise ValueError("stale or invalid playground image. Run scripts/web-compiler.py --ensure") from exc
    roots = header.get("roots") if isinstance(header, dict) else None
    if (not isinstance(roots, list) or len(data) % 8 or len(roots) != 9
            or any(not isinstance(n, int) or isinstance(n, bool) or not 1 <= n < 3 + len(data) // 8 for n in roots)
            or pack(data, roots).split(b"\n", 1)[0] != line):
        raise ValueError("stale or invalid playground image. Run scripts/web-compiler.py --ensure")
    print(f"Playground frontend and library verified ({len(data)//8} shared nodes)")
    return header


def write_atomic(path: Path, data: bytes) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp_path = None
    try:
        with NamedTemporaryFile(prefix=f".{path.name}.", dir=path.parent, delete=False) as tmp:
            tmp_path = Path(tmp.name)
            tmp.write(data)
            tmp.flush()
        os.chmod(tmp_path, 0o644)
        os.replace(tmp_path, path)
    except Exception:
        if tmp_path is not None:
            tmp_path.unlink(missing_ok=True)
        raise


def _fetch_bytes(url: str, timeout: int = 30) -> bytes:
    with urlopen(url, timeout=timeout) as resp:
        return resp.read()


def try_download_seed(seed_url: str, timeout: int = 30) -> bytes | None:
    """Download kernel.snap + kernel.snap.sha256 from seed_url and verify both SHA-256 and check()."""
    if not seed_url.startswith(("https://", "http://", "file://")):
        print("web-compiler: unsupported seed URL scheme; will build locally", file=sys.stderr)
        return None
    base = seed_url.rstrip("/")
    try:
        sha_raw = _fetch_bytes(f"{base}/kernel.snap.sha256", timeout=timeout).decode("utf-8", errors="strict")
    except (URLError, OSError, UnicodeDecodeError, ValueError) as exc:
        if isinstance(exc, HTTPError):
            exc.close()
        print(f"web-compiler: seed checksum unavailable ({exc}); will build locally", file=sys.stderr)
        return None
    parts = sha_raw.strip().split()
    expected_sha = parts[0].lower() if parts else ""
    if not SHA256_RE.match(expected_sha):
        print("web-compiler: malformed seed kernel.snap.sha256; will build locally", file=sys.stderr)
        return None
    try:
        image = _fetch_bytes(f"{base}/kernel.snap", timeout=timeout)
    except (URLError, OSError, ValueError) as exc:
        if isinstance(exc, HTTPError):
            exc.close()
        print(f"web-compiler: seed download failed ({exc}); will build locally", file=sys.stderr)
        return None
    got_sha = hashlib.sha256(image).hexdigest()
    if got_sha != expected_sha:
        print(f"web-compiler: seed SHA-256 mismatch (got {got_sha}, expected {expected_sha}); will build locally",
              file=sys.stderr)
        return None
    try:
        check(image)
    except ValueError:
        print("web-compiler: seed kernel.snap does not match current VFS/source; will build locally", file=sys.stderr)
        return None
    return image


def build_image(compiler: Path) -> tuple[bytes, dict]:
    with TemporaryDirectory(prefix="disp-web-") as tmp:
        dag, ids = Path(tmp) / "trees", Path(tmp) / "roots"
        before = vfs_hash()
        # Match the worker's cwd-relative keys, in-memory manifests and default proof policy.
        env = dict(os.environ, DISP_ROOT=str(ROOT), DISP_MOD_CACHE="0", DISP_PROOF_POLICY="")
        subprocess.run([compiler, "run", "--raw", "--allow-all-io", SOURCE, "--", dag, ids],
                       cwd=ROOT, env=env, check=True)
        data = pack(dag.read_bytes(), [int(i) for i in ids.read_text().split()])
        fresh = check(data)
        if vfs_hash() != before:
            raise ValueError("library changed during compilation")
        return data, fresh


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--compiler", type=Path, help="native compiler to build or reproduce the image")
    parser.add_argument("--out", type=Path, default=OUTPUT)
    parser.add_argument("--check", action="store_true")
    parser.add_argument("--ensure", action="store_true",
                        help="reuse valid local image or verified seed-latest asset; otherwise build")
    parser.add_argument("--no-download", action="store_true",
                        help="skip seed-latest download during --ensure (same as DISP_NO_SEED_DOWNLOAD=1)")
    parser.add_argument("--seed-url", default=os.environ.get("DISP_SEED_URL") or DEFAULT_SEED_URL,
                        help="base URL for rolling seed-latest release assets")
    args = parser.parse_args()
    if args.check and args.ensure:
        parser.error("--check and --ensure are mutually exclusive")
    if args.check:
        if not args.out.is_file():
            raise ValueError(f"missing playground image at {args.out}. Run scripts/web-compiler.py --ensure")
        stored = check(args.out.read_bytes())
        if args.compiler is None:
            return
    if args.ensure:
        if args.out.is_file():
            try:
                check(args.out.read_bytes())
                return
            except (ValueError, OSError):
                print(f"web-compiler: existing {args.out} is stale or invalid; refreshing", file=sys.stderr)
        no_download = args.no_download or os.environ.get("DISP_NO_SEED_DOWNLOAD") == "1"
        if not no_download and args.seed_url:
            downloaded = try_download_seed(args.seed_url)
            if downloaded is not None:
                write_atomic(args.out, downloaded)
                print(f"Downloaded verified playground image from {args.seed_url}")
                return
    compiler = (args.compiler or ROOT / "bin/disp").resolve()
    data, fresh = build_image(compiler)
    if args.check:
        # The header binds every root and the SHA-256 of the uncompressed DAG.
        if fresh != stored:
            raise ValueError("the native compiler did not reproduce the stored image")
    else:
        write_atomic(args.out, data)


if __name__ == "__main__":
    main()
