"""Pack, install and verify the Rattle x86-64 Linux benchmark toolchain."""

import argparse
import ctypes
import hashlib
import io
import json
import os
import shutil
import subprocess
import tarfile
import tempfile
import urllib.request
from pathlib import Path

MANIFEST = "TOOLCHAIN_MANIFEST.json"
COMPILER = "bin/rattle"
CRATES = {"core", "os", "access", "global", "heap", "alloc", "std"}
ROOTS = ("bin", "logic-src", "stdlib-fast", "stdlib-proved")
BLOCK = 1024 * 1024


def default_dir():
    cache = os.environ.get("XDG_CACHE_HOME") or Path.home() / ".cache"
    return Path(
        os.environ.get("RATTLE_TOOLCHAIN_DIR") or Path(cache) / "disp-rattle-toolchain"
    )


def digest(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def validate(root):
    def require(name):
        path = root / name
        if not path.is_file() or not path.stat().st_size:
            raise ValueError(f"missing or empty {name}")
        return path

    if not os.access(require(COMPILER), os.X_OK):
        raise ValueError(f"{COMPILER} is not executable")
    proved = "stdlib-proved"
    meta = json.loads(require(f"{proved}/manifest.json").read_text())
    if set(meta["stdlib_order"]) != CRATES or len(meta["stdlib_order"]) != len(CRATES):
        raise ValueError("expected the seven Rattle stdlib crates")
    for crate in CRATES:
        for ext in ("rti", "rtc", "rtb", "rtg", "rts", "rto"):
            require(f"stdlib-fast/{crate}.{ext}")
        for ext in (
            "contracts",
            "contracts.below",
            "contracts.layouts",
            "contracts.records",
            "theorem",
        ):
            require(f"{proved}/{crate}.{ext}")
    for prefix, key in (("", "logic_libs"), ("linux_", "linux_libs")):
        index = require(f"{proved}/{prefix}logic.hashes")
        rows = [line.split() for line in index.read_text().splitlines() if line.strip()]
        if (
            not rows
            or any(len(row) < 3 for row in rows)
            or [row[0] for row in rows] != meta[key]
        ):
            raise ValueError(f"invalid logic index {index}")
        checked = root / proved / f"checked_{prefix}logic"
        if not any(checked.glob("*.oantt")):
            raise ValueError(f"missing checked logic in {checked}")
        for library, _, *modules in rows:
            if not library.isidentifier():
                raise ValueError(f"invalid library {library!r}")
            for module in modules:
                if ".." in Path(module).parts or not module.endswith(".antt"):
                    raise ValueError(f"invalid module {module!r}")
                require(f"logic-src/{library}/src/{module}")


def files(root, packing=False):
    def walk(directory):
        for path in directory.iterdir():
            if path.is_symlink():
                raise ValueError(f"unexpected symlink {path}")
            if path.is_dir():
                if (
                    packing
                    and directory == root / "stdlib-proved"
                    and path.name.endswith((".contracts.cache", ".theorem.cache"))
                ):
                    continue
                yield from walk(path)
            elif path.is_file():
                yield path.relative_to(root).as_posix()
            else:
                raise ValueError(f"unexpected file type {path}")

    if packing:
        for name in ROOTS:
            path = root / name
            if path.is_symlink() or not path.is_dir():
                raise ValueError(f"expected directory {path}")
            yield from walk(path)
    else:
        yield from (name for name in walk(root) if name != MANIFEST)


def inventory(root, packing=False):
    names = sorted(files(root, packing))
    validate(root)
    hashes = {name: digest(root / name) for name in names}
    return {
        "schema_version": 1,
        "rattle_sha256": hashes[COMPILER],
        "file_count": len(names),
        "total_bytes": sum((root / name).stat().st_size for name in names),
        "files": hashes,
    }


def pack(src, out):
    if out.name.endswith(".tar.zst") and not shutil.which("zstd"):
        out = out.with_suffix(".xz")
        print(f"zstd unavailable, using {out}")
    if out.name.endswith(".tar.zst"):
        command = ["zstd", "-q", "-19", "-T4", "-c"]
    elif out.name.endswith(".tar.xz"):
        command = ["xz", "-6", "-T1", "-c"]
    else:
        raise ValueError("output must end in .tar.zst or .tar.xz")
    if out.resolve().is_relative_to(src.resolve()):
        raise ValueError("write the bundle outside the source directory")
    meta = inventory(src, packing=True)
    manifest = (json.dumps(meta, sort_keys=True, indent=2) + "\n").encode()
    out.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=out.parent) as tmp:
        bundle = Path(tmp) / out.name
        with (
            bundle.open("wb") as dest,
            subprocess.Popen(command, stdin=subprocess.PIPE, stdout=dest) as proc,
        ):
            with (
                proc.stdin,
                tarfile.open(fileobj=proc.stdin, mode="w|", bufsize=BLOCK) as tar,
            ):
                for name in sorted([MANIFEST, *meta["files"]]):
                    # Fresh TarInfo defaults to numeric uid/gid 0, empty names and mtime 0.
                    info = tarfile.TarInfo(name)
                    info.mode = 0o755 if name == COMPILER else 0o644
                    if name == MANIFEST:
                        info.size = len(manifest)
                        tar.addfile(info, io.BytesIO(manifest))
                    else:
                        info.size = (src / name).stat().st_size
                        with (src / name).open("rb") as stream:
                            tar.addfile(info, stream)
            if proc.wait():
                raise ValueError(f"{command[0]} compression failed")
        bundle.replace(out)
    print(f"{out}  {out.stat().st_size} bytes  sha256={digest(out)}")
    print(f"{meta['file_count']} payload files, {meta['total_bytes']} bytes")


def verify(root):
    manifest = root / MANIFEST
    if manifest.is_symlink() or not manifest.is_file():
        raise ValueError(f"missing regular file {manifest}")
    expected = json.loads(manifest.read_text())
    if not isinstance(expected, dict) or expected.get("schema_version") != 1:
        raise ValueError("unsupported toolchain manifest")
    actual = inventory(root)
    if actual != expected:
        hashes = expected.get("files")
        if isinstance(hashes, dict):
            for name in sorted(hashes.keys() | actual["files"].keys()):
                if hashes.get(name) != actual["files"].get(name):
                    raise ValueError(f"missing, extra or corrupt file: {name}")
        raise ValueError("incorrect manifest metadata")
    print(
        f"Verified {actual['file_count']} files, rattle sha256={actual['rattle_sha256']}"
    )


def unpack(bundle, root):
    with bundle.open("rb", buffering=0) as stream:
        magic = stream.read(6)
        stream.seek(0)
        if magic.startswith(b"\x28\xb5\x2f\xfd"):
            codec = "zstd"
        elif magic == b"\xfd7zXZ\x00":
            codec = "xz"
        else:
            raise ValueError("expected a zstd or xz bundle")
        with subprocess.Popen(
            [codec, "-dc"], stdin=stream, stdout=subprocess.PIPE
        ) as proc:
            with (
                proc.stdout,
                tarfile.open(fileobj=proc.stdout, mode="r|", bufsize=BLOCK) as tar,
            ):
                for info in tar:
                    name = Path(info.name)
                    if (
                        not info.isfile()
                        or name.is_absolute()
                        or ".." in name.parts
                        or not name.parts
                        or (info.name != MANIFEST and name.parts[0] not in ROOTS)
                    ):
                        raise ValueError(f"unexpected archive member {info.name!r}")
                    path = root / name
                    path.parent.mkdir(parents=True, exist_ok=True)
                    with tar.extractfile(info) as source, path.open("xb") as target:
                        shutil.copyfileobj(source, target, BLOCK)
                    path.chmod(info.mode & 0o755)
                # Consume the trailer so the decoder also checks its frame checksum.
                while proc.stdout.read(BLOCK):
                    pass
            if proc.wait():
                raise ValueError(f"{codec} decompression failed")


def publish(staged, dest):
    if not dest.exists():
        staged.rename(dest)
        return
    if any(dest.iterdir()) and not (dest / MANIFEST).is_file():
        raise ValueError(f"refusing to replace unmanaged directory {dest}")
    # Linux renameat2(RENAME_EXCHANGE) keeps an existing installation available.
    libc = ctypes.CDLL(None, use_errno=True)
    at_fdcwd, rename_exchange = -100, 2
    if libc.renameat2(
        at_fdcwd, os.fsencode(staged), at_fdcwd, os.fsencode(dest), rename_exchange
    ):
        err = ctypes.get_errno()
        raise OSError(err, os.strerror(err), dest)


def install(bundle, dest, sha256):
    if dest.is_symlink():
        raise ValueError(f"refusing to replace symlink {dest}")
    dest.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=dest.parent) as tmp:
        if bundle.startswith(("https://", "http://", "file://")):
            archive = Path(tmp) / "download"
            with (
                urllib.request.urlopen(bundle, timeout=60) as response,
                archive.open("wb") as out,
            ):
                shutil.copyfileobj(response, out, BLOCK)
        else:
            archive = Path(bundle)
        if sha256 is not None and digest(archive) != sha256.lower():
            raise ValueError("archive SHA256 mismatch")
        staged = Path(tmp) / "toolchain"
        staged.mkdir()
        unpack(archive, staged)
        verify(staged)
        publish(staged, dest)
    print(f"Installed in {dest}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    packer = commands.add_parser(
        "pack", help="create a reproducible .tar.zst or .tar.xz"
    )
    packer.add_argument("--src", type=Path, required=True)
    packer.add_argument("--out", type=Path, required=True)
    installer = commands.add_parser(
        "install", help="verify and atomically install a bundle"
    )
    installer.add_argument("bundle")
    installer.add_argument("--dest", type=Path)
    installer.add_argument("--sha256", help="expected archive SHA256 in hex")
    checker = commands.add_parser("verify", help="verify an installed toolchain")
    checker.add_argument("--dir", type=Path)
    args = parser.parse_args()
    try:
        if args.command == "pack":
            pack(args.src, args.out)
        elif args.command == "install":
            install(args.bundle, args.dest or default_dir(), args.sha256)
        else:
            verify(args.dir or default_dir())
    except (
        OSError,
        EOFError,
        ValueError,
        KeyError,
        TypeError,
        tarfile.TarError,
    ) as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    main()
