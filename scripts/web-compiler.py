#!/usr/bin/env python
"""Package the native frontend and its verified modules for the browser worker."""

import argparse
import gzip
import hashlib
import http.client
import json
import os
import platform
from pathlib import Path
import re
import subprocess
import sys
from tempfile import NamedTemporaryFile, TemporaryDirectory
from urllib.error import HTTPError, URLError
from urllib.request import urlopen
import zlib

ROOT = Path(__file__).resolve().parents[1]
SOURCE = Path(__file__).with_suffix(".disp").resolve()
SCRIPT = Path(__file__).resolve()
OUTPUT = ROOT / "website/static/kernel.snap"
DEFAULT_SEED_URL = "https://github.com/libdither/disp/releases/download/seed-latest"
SEED_ASSET = "disp-native-linux-x86_64"
SHA256_RE = re.compile(r"^[0-9a-f]{64}\Z")
MANIFEST_KEY_RE = re.compile(r"^[a-z][a-z0-9_]*\Z")


def vfs_hash():
    files = [ROOT / "IDEAS.disp", *(ROOT / "core").glob("*.lock.json")]
    for directory in ("lib", "core", "archive/live-kernel"):
        files.extend((ROOT / directory).rglob("*.disp"))
    digest = hashlib.sha256()
    for p in sorted(files, key=str):
        if not p.name.startswith("__site_example_"):
            digest.update(f"/{p.relative_to(ROOT).as_posix()}\0".encode() + p.read_bytes() + b"\0")
    return digest.hexdigest()


def snapshot_cache_key() -> str:
    """Content key binding the playground VFS, web-compiler.disp, and packaging script."""
    src_hash = hashlib.sha256(SOURCE.read_bytes()).hexdigest()
    py_hash = hashlib.sha256(SCRIPT.read_bytes()).hexdigest()
    return f"{vfs_hash()[:32]}-{src_hash[:16]}-{py_hash[:16]}"


def pack(data, roots):
    header = {
        "version": 2, "vfs": vfs_hash(), "source": hashlib.sha256(SOURCE.read_bytes()).hexdigest(),
        "script": hashlib.sha256(SCRIPT.read_bytes()).hexdigest(),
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
    except (ValueError, OSError, EOFError, zlib.error) as exc:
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
    except (URLError, OSError, UnicodeDecodeError, ValueError, http.client.HTTPException) as exc:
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
    except (URLError, OSError, ValueError, http.client.HTTPException) as exc:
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


def _compiler_works(path: Path) -> bool:
    if not (path.is_file() and os.access(path, os.X_OK)):
        return False
    try:
        p = subprocess.run([str(path), "--help"], capture_output=True, timeout=15)
        return p.returncode == 0
    except (OSError, subprocess.SubprocessError):
        return False


def _parse_seed_manifest(raw: bytes) -> dict[str, str] | None:
    try:
        text = raw.decode("utf-8", errors="strict")
    except UnicodeDecodeError:
        return None
    fields: dict[str, str] = {}
    for line in text.splitlines():
        if not line:
            continue
        if "=" not in line:
            return None
        k, v = line.split("=", 1)
        if not MANIFEST_KEY_RE.match(k) or k in fields:
            return None
        fields[k] = v
    if fields.get("version") != "1":
        return None
    for req in ("sources", "gz_sha256", "bin_sha256"):
        if not SHA256_RE.match(fields.get(req, "")):
            return None
    return fields


def try_download_seed_compiler(
    seed_url: str,
    dest: Path,
    *,
    expected_sources: str | None = None,
    timeout: int = 60,
) -> Path | None:
    """Download and manifest-verify the rolling seed-latest native compiler binary."""
    if not seed_url.startswith(("https://", "file://")):
        return None
    if not seed_url.startswith("file://") and (platform.system() != "Linux" or platform.machine() != "x86_64"):
        return None
    base = seed_url.rstrip("/")
    try:
        manifest_raw = _fetch_bytes(f"{base}/{SEED_ASSET}.manifest", timeout=min(timeout, 30))
    except (URLError, OSError, ValueError, http.client.HTTPException) as exc:
        if isinstance(exc, HTTPError):
            exc.close()
        return None
    fields = _parse_seed_manifest(manifest_raw)
    if fields is None:
        print("web-compiler: malformed seed compiler manifest; falling back to bin/disp", file=sys.stderr)
        return None
    if expected_sources is not None and fields["sources"] != expected_sources:
        print("web-compiler: seed compiler sources key does not match current tree; falling back to bin/disp",
              file=sys.stderr)
        return None
    try:
        gz_bytes = _fetch_bytes(f"{base}/{SEED_ASSET}.gz", timeout=timeout)
    except (URLError, OSError, ValueError, http.client.HTTPException) as exc:
        if isinstance(exc, HTTPError):
            exc.close()
        return None
    if hashlib.sha256(gz_bytes).hexdigest() != fields["gz_sha256"]:
        print("web-compiler: seed compiler archive SHA-256 mismatch; falling back to bin/disp", file=sys.stderr)
        return None
    try:
        bin_bytes = gzip.decompress(gz_bytes)
    except (OSError, EOFError, zlib.error):
        return None
    if hashlib.sha256(bin_bytes).hexdigest() != fields["bin_sha256"]:
        print("web-compiler: seed compiler binary SHA-256 mismatch; falling back to bin/disp", file=sys.stderr)
        return None
    dest.write_bytes(bin_bytes)
    os.chmod(dest, 0o755)
    if not _compiler_works(dest):
        dest.unlink(missing_ok=True)
        return None
    return dest


def _current_compiler_key() -> str | None:
    key_sh = ROOT / "scripts/compiler-key.sh"
    if not key_sh.is_file():
        return None
    try:
        out = subprocess.check_output([str(key_sh)], cwd=ROOT, text=True, timeout=30).strip()
        return out if SHA256_RE.match(out) else None
    except (OSError, subprocess.SubprocessError):
        return None


def _candidate_matches_sources(cand: Path, cur_key: str) -> bool:
    sidecar = Path(f"{cand}.sources")
    if not sidecar.is_file():
        return False
    try:
        got = sidecar.read_text(encoding="utf-8", errors="strict").strip()
    except (OSError, UnicodeDecodeError):
        return False
    if got != cur_key:
        return False
    fp_sidecar = Path(f"{cand}.fixpoint")
    if fp_sidecar.is_file():
        try:
            want_sha = fp_sidecar.read_text(encoding="utf-8", errors="strict").strip()
            if not SHA256_RE.match(want_sha):
                return False
            actual_sha = hashlib.sha256(cand.read_bytes()).hexdigest()
        except (OSError, UnicodeDecodeError):
            return False
        if actual_sha != want_sha:
            return False
    return True


def _shared_cache_dir() -> Path:
    disp_cache = os.environ.get("DISP_CACHE_DIR")
    if disp_cache:
        return Path(disp_cache)
    xdg_cache = os.environ.get("XDG_CACHE_HOME")
    base = Path(xdg_cache) if xdg_cache else (Path.home() / ".cache")
    return base / "disp/native"


def build_image_ensure(seed_url: str, no_download: bool) -> tuple[bytes, dict]:
    """Build kernel.snap using an exact-key cached/seed compiler first, falling back to bin/disp."""
    disp_native = os.environ.get("DISP_NATIVE")
    if disp_native:
        return build_image(Path(disp_native).resolve(), no_download=no_download)
    if os.environ.get("DISP_BOOTSTRAP_FROM_STAGE0") == "1":
        return build_image((ROOT / "bin/disp").resolve(), no_download=no_download)
    cur_key = _current_compiler_key()
    if cur_key is not None:
        shared_dir = _shared_cache_dir()
        candidates = [
            shared_dir / "keyed" / cur_key / "disp",
            ROOT / "bin/disp-native",
            shared_dir / "seed-latest",
            ROOT / ".disp-cache/native/disp",
        ]
        seen: set[Path] = set()
        for cand in candidates:
            if not _candidate_matches_sources(cand, cur_key):
                continue
            try:
                resolved = cand.resolve()
            except OSError:
                continue
            if resolved in seen:
                continue
            seen.add(resolved)
            if _compiler_works(resolved):
                try:
                    return build_image(resolved, no_download=no_download)
                except (OSError, ValueError, subprocess.SubprocessError) as exc:
                    print(f"web-compiler: cached compiler {cand} failed ({exc}); trying next", file=sys.stderr)
        if not no_download and seed_url:
            with TemporaryDirectory(prefix="disp-web-seed-") as tmp:
                seed_bin = try_download_seed_compiler(
                    seed_url,
                    Path(tmp) / "disp-seed",
                    expected_sources=cur_key,
                )
                if seed_bin is not None:
                    try:
                        return build_image(seed_bin, no_download=no_download)
                    except (OSError, ValueError, subprocess.SubprocessError) as exc:
                        print(f"web-compiler: seed compiler failed ({exc}); falling back to bin/disp", file=sys.stderr)
    return build_image((ROOT / "bin/disp").resolve(), no_download=no_download)


def build_image(compiler: Path, *, no_download: bool = False, timeout: int = 600) -> tuple[bytes, dict]:
    with TemporaryDirectory(prefix="disp-web-") as tmp:
        dag, ids = Path(tmp) / "trees", Path(tmp) / "roots"
        before = vfs_hash()
        # Match the worker's cwd-relative keys, in-memory manifests and default proof policy.
        env = dict(os.environ, DISP_ROOT=str(ROOT), DISP_MOD_CACHE="0", DISP_PROOF_POLICY="")
        if no_download:
            env["DISP_NO_SEED_DOWNLOAD"] = "1"
        subprocess.run([compiler, "run", "--raw", "--allow-all-io", SOURCE, "--", dag, ids],
                       cwd=ROOT, env=env, check=True, timeout=timeout)
        data = pack(dag.read_bytes(), [int(i) for i in ids.read_text().split()])
        fresh = check(data)
        if vfs_hash() != before:
            raise ValueError("library changed during compilation")
        return data, fresh


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--compiler", type=Path, help="native compiler to build or reproduce the image")
    parser.add_argument("--out", type=Path, default=OUTPUT)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--check", action="store_true")
    mode.add_argument("--ensure", action="store_true",
                      help="reuse valid local image or verified seed-latest asset; otherwise build")
    mode.add_argument("--print-key", action="store_true",
                      help="print content-addressed cache key for the current VFS, web-compiler.disp, and web-compiler.py")
    parser.add_argument("--no-download", action="store_true",
                        help="skip seed-latest download during --ensure (same as DISP_NO_SEED_DOWNLOAD=1)")
    parser.add_argument("--seed-url", default=os.environ.get("DISP_SEED_URL") or DEFAULT_SEED_URL,
                        help="base URL for rolling seed-latest release assets")
    args = parser.parse_args()
    if args.print_key:
        if args.compiler is not None or args.no_download:
            parser.error("--print-key cannot be combined with --compiler or --no-download")
        print(snapshot_cache_key())
        return
    no_download = args.no_download or os.environ.get("DISP_NO_SEED_DOWNLOAD") == "1"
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
        if not no_download and args.seed_url:
            downloaded = try_download_seed(args.seed_url)
            if downloaded is not None:
                write_atomic(args.out, downloaded)
                print(f"Downloaded verified playground image from {args.seed_url}")
                return
        if args.compiler is None:
            data, _fresh = build_image_ensure(args.seed_url, no_download)
            write_atomic(args.out, data)
            return
    compiler = (args.compiler or ROOT / "bin/disp").resolve()
    data, fresh = build_image(compiler, no_download=no_download)
    if args.check:
        # The header binds every root and the SHA-256 of the uncompressed DAG.
        if fresh != stored:
            raise ValueError("the native compiler did not reproduce the stored image")
    else:
        write_atomic(args.out, data)


if __name__ == "__main__":
    main()
