"""Small fixture tests for the bundle format and installer."""

import io
import json
import os
import tarfile
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest.mock import patch

from bench.suite.langs.rattle import package_toolchain as pkg


class ToolchainTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.enterContext(redirect_stdout(io.StringIO()))
        self.src = Path(tmp.name) / "src"
        self.dest = Path(tmp.name) / "dest"
        self.archive = Path(tmp.name) / "bundle.tar.xz"

        def write(name, data="data"):
            path = self.src / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(data)
            return path

        write("bin/rattle").chmod(0o755)
        for crate in pkg.CRATES:
            for ext in ("rti", "rtc", "rtb", "rtg", "rts", "rto"):
                write(f"stdlib-fast/{crate}.{ext}")
            for ext in (
                "contracts",
                "contracts.below",
                "contracts.layouts",
                "contracts.records",
                "theorem",
            ):
                write(f"stdlib-proved/{crate}.{ext}")
        meta = {
            "stdlib_order": sorted(pkg.CRATES),
            "logic_libs": ["lib"],
            "linux_libs": ["lib"],
        }
        write("stdlib-proved/manifest.json", json.dumps(meta))
        write("logic-src/lib/src/Lib.antt")
        for prefix in ("", "linux_"):
            write(f"stdlib-proved/{prefix}logic.hashes", "lib hash Lib.antt\n")
            write(f"stdlib-proved/checked_{prefix}logic/lib.oantt")
        for step in ("contracts", "theorem"):
            write(f"stdlib-proved/std.{step}.cache/scratch")

    def test_roundtrip(self):
        pkg.pack(self.src, self.archive)
        sha = pkg.digest(self.archive)
        self.dest.mkdir()
        pkg.install(self.archive.as_uri(), self.dest, sha)
        self.assertFalse(list(self.dest.rglob("*.cache")))
        pkg.pack(self.dest, self.archive)
        self.assertEqual(pkg.digest(self.archive), sha)
        compiler = self.dest / "bin/rattle"
        compiler.chmod(0o644)
        with self.assertRaisesRegex(ValueError, "executable"):
            pkg.verify(self.dest)
        pkg.install(str(self.archive), self.dest, sha)
        compiler.write_bytes(b"changed")
        with self.assertRaisesRegex(ValueError, "bin/rattle"):
            pkg.verify(self.dest)

    def test_failed_install_preserves_previous_version(self):
        pkg.pack(self.src, self.archive)
        pkg.install(str(self.archive), self.dest, None)
        with self.assertRaisesRegex(ValueError, "SHA256"):
            pkg.install(str(self.archive), self.dest, "0" * 64)
        with tarfile.open(self.archive, "w:xz") as tar:
            tar.addfile(tarfile.TarInfo("../outside"))
        with self.assertRaisesRegex(ValueError, "unexpected archive member"):
            pkg.install(str(self.archive), self.dest, None)
        self.assertFalse((self.dest.parent / "outside").exists())
        pkg.verify(self.dest)

    def test_missing_module(self):
        (self.src / "logic-src/lib/src/Lib.antt").unlink()
        with self.assertRaisesRegex(ValueError, "Lib.antt"):
            pkg.pack(self.src, self.archive)
        self.assertFalse(self.archive.exists())

    def test_default_directory(self):
        with patch.dict(
            os.environ, XDG_CACHE_HOME=str(self.src), RATTLE_TOOLCHAIN_DIR=""
        ):
            self.assertEqual(pkg.default_dir(), self.src / "disp-rattle-toolchain")
            os.environ["RATTLE_TOOLCHAIN_DIR"] = str(self.dest)
            self.assertEqual(pkg.default_dir(), self.dest)
