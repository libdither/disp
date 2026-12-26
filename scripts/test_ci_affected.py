#!/usr/bin/env python
"""Unit tests for transitive CI test selection, workflow check gate jq logic, and web-compiler --ensure."""

from __future__ import annotations

import hashlib
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import importlib.util
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import threading
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

import ci_affected as ca


def _load_module(name: str, rel_path: str):
    spec = importlib.util.spec_from_file_location(name, ROOT / rel_path)
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


native_check = _load_module("_test_native_check", "scripts/native-check.py")
web_compiler = _load_module("_test_web_compiler", "scripts/web-compiler.py")


class TestDepParser(unittest.TestCase):
    def test_disp_comments_strings_and_char_literals(self) -> None:
        with tempfile.TemporaryDirectory(prefix="disp-ci-parse-") as td:
            root = Path(td)
            (root / "lib").mkdir()
            src = (
                '// open use "ignored_line.disp"\n'
                '/* open use raw "ignored_block.disp" */\n'
                'open use "real_a.disp"\n'
                'raw open use raw "real_b.disp"\n'
                'let M := use "real_c.disp" { x := 1 }\n'
                'let s := "open use raw fake_in_str.disp"\n'
                "let q := ['\"'] ++ \"not_unclosed\" ++ ['\"']\n"
                'let field := obj.use\n'
            )
            deps = ca.extract_file_deps("lib/entry.disp", src, root, strict=True)
            self.assertEqual(deps, {"lib/real_a.disp", "lib/real_b.disp", "lib/real_c.disp"})

    def test_ml_and_sexp_syntax_headers(self) -> None:
        with tempfile.TemporaryDirectory(prefix="disp-ci-syn-") as td:
            root = Path(td)
            ml_src = (
                '#syntax "ml"\n'
                '-- open "ignored.disp"\n'
                'open "lib/surface.disp"\n'
                'open raw "lib/prelude.disp"\n'
                'let div := a // b\n'
                'open "helper.disp"\n'
            )
            deps_ml = ca.extract_file_deps("test/hosted.cases", ml_src, root, strict=True, is_cases=True)
            self.assertEqual(
                deps_ml,
                {"lib/syntax/ml.disp", "lib/surface.disp", "lib/prelude.disp", "test/fixtures/helper.disp"},
            )

            sexp_src = (
                '#syntax "../../lib/syntax/sexp.disp" ; trailing sexp comment\n'
                '; (use "ignored.disp")\n'
                '(open (use "../../lib/surface.disp"))\n'
                '(use-raw "../../lib/prelude.disp")\n'
            )
            deps_sexp = ca.extract_file_deps("examples/stage2-syntax/math_sexp.disp", sexp_src, root, strict=True)
            self.assertEqual(deps_sexp, {"lib/syntax/sexp.disp", "lib/surface.disp", "lib/prelude.disp"})

    def test_parse_errors_fail_closed(self) -> None:
        with tempfile.TemporaryDirectory(prefix="disp-ci-err-") as td:
            root = Path(td)
            for bad in (
                'let s := "unclosed\n',
                '/* unclosed comment',
                "let c := 'x\n",
                'let x := use 42\n',
                '#syntax "ml"\nlet x = use 42\n',
                '#syntax "sexp"\n(use 42)\n',
                '#syntax "sexp"\n(use-raw foo)\n',
                '#syntax "custom_dialect.disp"\nlet x := 1\n',
                'open use "../../../escape.disp"\n',
            ):
                with self.subTest(bad=bad), self.assertRaises(ca.ParseError):
                    ca.extract_file_deps("lib/bad.disp", bad, root, strict=True)

            # Symlinked parent directory must also be rejected (not only leaf symlinks).
            outside = root / "outside"
            outside.mkdir()
            (outside / "secret.disp").write_text("raw s := t\n")
            repo = root / "repo"
            (repo / "lib").mkdir(parents=True)
            (repo / "lib/linkdir").symlink_to(outside)
            with self.assertRaises(ca.ParseError):
                ca.extract_file_deps("lib/entry.disp", 'open use "linkdir/secret.disp"\n', repo, strict=True)

            # Empty body with custom #syntax (e.g. test/fixtures/syntax_cycle.disp) is valid.
            deps = ca.extract_file_deps("test/fixtures/syntax_cycle.disp", '#syntax "syntax_cycle.disp"\n', root, strict=True)
            self.assertEqual(deps, {"test/fixtures/syntax_cycle.disp"})


class TestRealRepoGraph(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.fwd, cls.rev = ca.build_dependency_graph(ROOT)
        cls.all_suites = set(ca.discover_suites(ROOT))

    def test_compiler_inputs_match_awk_exactly(self) -> None:
        if not shutil.which("awk"):
            self.skipTest("awk not available")
        disp_files = sorted(
            p.relative_to(ROOT).as_posix()
            for base in ("lib", "core", "scripts")
            for p in (ROOT / base).rglob("*.disp")
            if p.is_file() and not p.is_symlink() and "\n" not in str(p)
        )
        proc = subprocess.run(
            ["awk", "-f", "scripts/compiler-inputs.awk", *ca.COMPILER_ROOTS],
            input=("\n".join(disp_files) + "\n").encode("utf-8"),
            cwd=ROOT,
            capture_output=True,
            check=True,
        )
        awk_set = {p for p in proc.stdout.decode("utf-8").split("\0") if p}
        py_set = ca.transitive_closure(self.fwd, list(ca.COMPILER_ROOTS))
        self.assertEqual(py_set, awk_set)

    def test_pr_archetypes(self) -> None:
        g = (self.fwd, self.rev)
        # Docs-only PR (also exercises default graph loading)
        r_docs = ca.analyze_changes(["README.md", "GOALS.md"], event_name="pull_request", repo_root=ROOT)
        self.assertEqual(r_docs["mode"], "none")
        self.assertFalse(r_docs["code"])
        self.assertFalse(r_docs["website"])
        self.assertFalse(r_docs["run_library"])
        self.assertFalse(r_docs["run_tools"])

        # Pure RSI / Python tooling PR
        r_rsi = ca.analyze_changes(["scripts/rsi/hub_sync.py", "scripts/rsi/test_hub_sync.py"],
                                   event_name="pull_request", repo_root=ROOT, graph=g)
        self.assertEqual(r_rsi["mode"], "python_only")
        self.assertFalse(r_rsi["code"])
        self.assertFalse(r_rsi["website"])
        self.assertFalse(r_rsi["run_library"])
        self.assertFalse(r_rsi["run_tools"])

        # Website-only PR
        r_web = ca.analyze_changes(["website/src/routes/+page.svelte"], event_name="pull_request", repo_root=ROOT, graph=g)
        self.assertEqual(r_web["mode"], "none")
        self.assertFalse(r_web["code"])
        self.assertTrue(r_web["website"])
        self.assertFalse(r_web["build_snap"])

        # Targeted wire lib PR (not a compiler input)
        r_wire = ca.analyze_changes(["lib/wire/bit_laws.disp"], event_name="pull_request", repo_root=ROOT, graph=g)
        self.assertEqual(r_wire["mode"], "targeted")
        self.assertTrue(r_wire["code"])
        self.assertFalse(r_wire["boot"])
        self.assertFalse(r_wire["stage0"])
        self.assertTrue(r_wire["website"])
        self.assertTrue(r_wire["build_snap"])
        self.assertTrue(r_wire["run_library"])
        self.assertIn("lib/wire/bit_laws.test.disp", r_wire["library_files"])
        self.assertLess(r_wire["shard_count"], ca.MAX_SHARDS)
        self.assertTrue(set(r_wire["library_files"]).issubset(self.all_suites))
        self.assertEqual(r_wire["tool_suites"], ["proofs"])

        # Targeted GPU PR -> triggers targets + proofs
        r_gpu = ca.analyze_changes(["lib/gpu/surface.disp"], event_name="pull_request", repo_root=ROOT, graph=g)
        self.assertEqual(r_gpu["mode"], "targeted")
        self.assertEqual(r_gpu["tool_suites"], ["proofs", "targets"])
        self.assertTrue(r_gpu["run_library"])
        self.assertLess(r_gpu["shard_count"], ca.MAX_SHARDS)

        # Single .cases PR -> 1 shard, no tools, no website
        r_cases = ca.analyze_changes(["test/algebra.cases"], event_name="pull_request", repo_root=ROOT, graph=g)
        self.assertEqual(r_cases["mode"], "targeted")
        self.assertTrue(r_cases["code"])
        self.assertTrue(r_cases["run_library"])
        self.assertEqual(r_cases["library_files"], ["test/algebra.cases"])
        self.assertEqual(r_cases["shards"], [0])
        self.assertEqual(r_cases["shard_count"], 1)
        self.assertFalse(r_cases["run_tools"])
        self.assertFalse(r_cases["website"])
        self.assertFalse(r_cases["build_snap"])

        # Targeted CLI tool test script -> tools only, no library
        r_cli = ca.analyze_changes(["scripts/test-native-cli.py"], event_name="pull_request", repo_root=ROOT, graph=g)
        self.assertEqual(r_cli["mode"], "targeted")
        self.assertTrue(r_cli["code"])
        self.assertFalse(r_cli["run_library"])
        self.assertTrue(r_cli["run_tools"])
        self.assertEqual(r_cli["tool_suites"], ["command"])
        self.assertFalse(r_cli["website"])

        # Direct example / bench / tactics / boot-tested regressions
        for ex in ("examples/hello.disp", "examples/echo.disp", "lib/theories/tactics.disp"):
            r_ex = ca.analyze_changes([ex], event_name="pull_request", repo_root=ROOT, graph=g)
            self.assertTrue(r_ex["code"], ex)
            self.assertIn("command", r_ex["tool_suites"], ex)
        r_frames = ca.analyze_changes(["bench/proposals/frames.disp"], event_name="pull_request", repo_root=ROOT, graph=g)
        self.assertTrue(r_frames["code"])
        self.assertIn("optimizer", r_frames["tool_suites"])
        r_sha = ca.analyze_changes(["lib/crypto/sha256.test.disp"], event_name="pull_request", repo_root=ROOT, graph=g)
        self.assertTrue(r_sha["boot"])
        r_showcase = ca.analyze_changes(["examples/showcase.disp"], event_name="pull_request", repo_root=ROOT, graph=g)
        self.assertTrue(r_showcase["website"])
        r_clbg = ca.analyze_changes(["bench/clbg/nbody.disp"], event_name="pull_request", repo_root=ROOT, graph=g)
        self.assertTrue(r_clbg["website"])

        # Unknown non-.disp/.md asset under lib/ fails closed to full.
        r_lib_unknown = ca.analyze_changes(["lib/unexpected.txt"], event_name="pull_request", repo_root=ROOT, graph=g)
        self.assertEqual(r_lib_unknown["mode"], "full")

        # Control character in changed path fails closed to full.
        r_nl = ca.analyze_changes(["README.md\ncore/kernel.disp"], event_name="pull_request", repo_root=ROOT, graph=g)
        self.assertEqual(r_nl["mode"], "full")
        self.assertTrue(r_nl["boot"])
        self.assertTrue(r_nl["stage0"])

    def test_driver_literal_paths_trigger_expected_jobs(self) -> None:
        """Drift guard: every literal repo .disp/.cases/.lock.json path in CI drivers & disp-boot triggers its job."""
        g = (self.fwd, self.rev)
        pat = re.compile(r'["\']((?:core|lib|test|examples|bench|scripts)/[A-Za-z0-9_./-]+\.(?:disp|cases|lock\.json))["\']')
        driver_expect = [
            ("boot/disp-boot/src/lib.rs", "boot", None),
            ("scripts/native-check.py", "tool", "command"),
            ("scripts/test-native-cli.py", "tool", "command"),
            ("scripts/test-native-tools.py", "tool", "targets"),
            ("scripts/test-native-targets.py", "tool", "targets"),
            ("scripts/test-gpu-vulkan.py", "tool", "targets"),
            ("scripts/test-native-generation.py", "tool", "optimizer"),
            ("scripts/test-native-optimizer.py", "tool", "optimizer"),
        ]
        # Extra dynamically-formatted paths in disp-boot and test-native-optimizer.
        extra_paths = [
            ("boot/disp-boot/src/lib.rs", "boot", None, "lib/theories/recursor_cases.disp"),
            ("boot/disp-boot/src/lib.rs", "boot", None, "lib/theories/refinement_cases.disp"),
            ("scripts/test-native-optimizer.py", "tool", "optimizer", "bench/proposals/frames.disp"),
        ]
        # `native-check.py` lists `.cases` and core/lib `.test.disp` suites as shard weights / fixtures.
        native_check_suite_only = {
            "core/kernel.test.disp", "core/power_kernels.test.disp",
            "test/algebra.cases", "test/checked.cases", "test/guards.cases",
            "test/hosted.cases", "test/methods.cases", "test/trust.cases",
        }
        for driver, kind, expected_tool in driver_expect:
            txt = (ROOT / driver).read_text(encoding="utf-8")
            hits = sorted({m.group(1) for m in pat.finditer(txt) if (ROOT / m.group(1)).exists()})
            for path in hits:
                if driver == "scripts/native-check.py" and path in native_check_suite_only:
                    continue
                if driver == "boot/disp-boot/src/lib.rs" and path in (
                    "lib/frontend/cli.disp", "lib/flywheel/core_extract.disp",
                    "lib/x86/fo_x86.disp", "lib/x86/elf64.disp",
                ):
                    # Compiler bootstrap inputs (not unit-tested inside `cargo test`), still fail-closed full.
                    r = ca.analyze_changes([path], event_name="pull_request", repo_root=ROOT, graph=g)
                    self.assertEqual(r["mode"], "full", f"{driver} -> {path}")
                    continue
                with self.subTest(driver=driver, path=path):
                    r = ca.analyze_changes([path], event_name="pull_request", repo_root=ROOT, graph=g)
                    self.assertTrue(r["code"], f"{driver} -> {path} skipped code")
                    if kind == "boot":
                        self.assertTrue(r["boot"], f"{driver} -> {path} skipped boot cargo test")
                    else:
                        self.assertTrue(r["run_tools"], f"{driver} -> {path} skipped run_tools")
                        self.assertIn(expected_tool, r["tool_suites"], f"{driver} -> {path} missed {expected_tool}")
        for driver, kind, expected_tool, path in extra_paths:
            with self.subTest(driver=driver, path=path):
                r = ca.analyze_changes([path], event_name="pull_request", repo_root=ROOT, graph=g)
                self.assertTrue(r["code"])
                if kind == "boot":
                    self.assertTrue(r["boot"])
                else:
                    self.assertIn(expected_tool, r["tool_suites"])

    def test_stdlib_key_covers_full_transitive_closure(self) -> None:
        std_deps = ca.transitive_closure(self.fwd, ["lib/std.disp"])
        self.assertIn("lib/traits/foldable.disp", std_deps)
        self.assertIn("lib/typeset.disp", std_deps)
        k1 = ca.compute_stdlib_key(self.fwd, ROOT)
        self.assertRegex(k1, r"^[0-9a-f]{24}$")
        # Copy transitive closure into a temp dir and verify mutating foldable.disp changes stdlib_key.
        with tempfile.TemporaryDirectory(prefix="disp-std-key-") as td:
            tmp = Path(td)
            for rel in std_deps:
                dst = tmp / rel
                dst.parent.mkdir(parents=True, exist_ok=True)
                shutil.copy2(ROOT / rel, dst)
            k_base = ca.compute_stdlib_key(self.fwd, tmp)
            self.assertEqual(k_base, k1)
            (tmp / "lib/traits/foldable.disp").write_text(
                (tmp / "lib/traits/foldable.disp").read_text(encoding="utf-8") + "\n// tweak\n",
                encoding="utf-8",
            )
            k_mut = ca.compute_stdlib_key(self.fwd, tmp)
            self.assertNotEqual(k_mut, k_base)

    def test_fail_closed_global_triggers_and_events(self) -> None:
        g = (self.fwd, self.rev)
        for path in (
            "boot/disp-boot/src/main.rs",
            "core/kernel.disp",
            "lib/frontend/loader.disp",
            "lib/guards.disp",
            "lib/raw_util.disp",
            "scripts/bootstrap.sh",
            "scripts/native-check.py",
            "scripts/compiler-key.sh",
            "scripts/ci_affected.py",
            "scripts/brand_new_unclassified.py",
            ".github/workflows/test.yml",
            "UNEXPECTED_TOPLEVEL.disp",
        ):
            with self.subTest(path=path):
                r = ca.analyze_changes([path], event_name="pull_request", repo_root=ROOT, graph=g)
                self.assertEqual(r["mode"], "full")
                self.assertTrue(r["code"])
                self.assertEqual(r["shard_count"], ca.MAX_SHARDS)
                self.assertEqual(r["tool_suites"], list(ca.ALL_TOOL_SUITES))
                if path.startswith(("boot/", "core/")):
                    self.assertTrue(r["boot"])
                if path.startswith("boot/"):
                    self.assertTrue(r["stage0"])

        for ev in ("push", "workflow_dispatch"):
            with self.subTest(event=ev):
                r = ca.analyze_changes(["README.md"], event_name=ev, repo_root=ROOT)
                self.assertEqual(r["mode"], "full")
                self.assertTrue(r["code"])
                self.assertTrue(r["boot"])
                self.assertTrue(r["website"])
                self.assertTrue(r["build_snap"])
                self.assertEqual(r["shard_count"], ca.MAX_SHARDS)
                self.assertEqual(r["tool_suites"], list(ca.ALL_TOOL_SUITES))


class TestSyntheticRepo(unittest.TestCase):
    def _make_repo(self, base: Path) -> None:
        (base / "lib").mkdir(parents=True)
        (base / "test/fixtures").mkdir(parents=True)
        (base / "lib/a.disp").write_text("raw a := t\n")
        (base / "lib/b.disp").write_text('raw open use raw "a.disp"\nraw b := a\n')
        (base / "lib/c.test.disp").write_text('raw open use raw "b.disp"\ntest b = t\n')
        (base / "lib/d.test.disp").write_text("test t = t\n")
        (base / "test/fixtures/fx.disp").write_text('raw open use raw "../../lib/a.disp"\nraw fx := a\n')
        (base / "test/sample.cases").write_text('/// accept\nopen use raw "fx.disp"\ntest fx = t\n')

    def test_transitive_selection_and_parse_error_fallback(self) -> None:
        with tempfile.TemporaryDirectory(prefix="disp-ci-synth-") as td:
            repo = Path(td)
            self._make_repo(repo)

            r = ca.analyze_changes(["lib/a.disp"], event_name="pull_request", repo_root=repo)
            self.assertEqual(r["mode"], "targeted")
            self.assertEqual(r["library_files"], ["lib/c.test.disp", "test/sample.cases"])
            self.assertNotIn("lib/d.test.disp", r["library_files"])
            self.assertEqual(r["shards"], [0])

            # Deleted test file is omitted cleanly (not passed to disp test).
            (repo / "lib/d.test.disp").unlink()
            r_del_test = ca.analyze_changes(["lib/d.test.disp"], event_name="pull_request", repo_root=repo)
            self.assertEqual(r_del_test["mode"], "targeted")
            self.assertFalse(r_del_test["run_library"])
            self.assertEqual(r_del_test["tool_suites"], ["proofs"])

            # Deleted non-test library module fails closed to full.
            (repo / "lib/a.disp").unlink()
            r_del_mod = ca.analyze_changes(["lib/a.disp"], event_name="pull_request", repo_root=repo)
            self.assertEqual(r_del_mod["mode"], "full")

            # Restore a.disp and inject parse error -> fails closed to full with boot=True.
            (repo / "lib/a.disp").write_text('let broken := "unclosed\n')
            r_bad = ca.analyze_changes(["lib/b.disp"], event_name="pull_request", repo_root=repo)
            self.assertEqual(r_bad["mode"], "full")
            self.assertTrue(r_bad["boot"])
            self.assertIn("parse error", r_bad["reason"])

    def test_git_mv_rename_never_bypasses_ci(self) -> None:
        with tempfile.TemporaryDirectory(prefix="disp-ci-mv-") as td:
            repo = Path(td)
            self._make_repo(repo)
            (repo / "core").mkdir()
            (repo / "research").mkdir()
            (repo / "core/kernel.disp").write_text("raw k := t\n")
            env = {
                **os.environ,
                "GIT_AUTHOR_NAME": "Test", "GIT_AUTHOR_EMAIL": "t@example.com",
                "GIT_COMMITTER_NAME": "Test", "GIT_COMMITTER_EMAIL": "t@example.com",
                "GIT_CONFIG_NOSYSTEM": "1",
            }
            subprocess.run(["git", "init", "-q"], cwd=repo, check=True)
            subprocess.run(["git", "add", "."], cwd=repo, check=True)
            subprocess.run(["git", "commit", "-q", "-m", "init"], cwd=repo, env=env, check=True)
            # Rename core/kernel.disp -> research/kernel.md (would silently bypass without --no-renames!)
            subprocess.run(["git", "mv", "core/kernel.disp", "research/kernel.md"], cwd=repo, check=True)
            subprocess.run(["git", "commit", "-q", "-m", "mv kernel"], cwd=repo, env=env, check=True)

            files = ca._git_diff_files("HEAD~1", "HEAD", repo)
            self.assertIn("core/kernel.disp", files)
            self.assertIn("research/kernel.md", files)
            r_mv = ca.analyze_changes(files, event_name="pull_request", repo_root=repo)
            self.assertEqual(r_mv["mode"], "full")
            self.assertTrue(r_mv["code"])
            self.assertTrue(r_mv["boot"])

            # Verify --null CLI reads git diff -z output identically.
            zfile = repo / "zfiles"
            zfile.write_bytes(b"core/kernel.disp\0research/kernel.md\0")
            gh_out = repo / "gh_out"
            rc = ca.main(["--event", "pull_request", "--repo-root", str(repo), "--null",
                          "--files-file", str(zfile), "--github-output", str(gh_out)])
            self.assertEqual(rc, 0)
            kv = dict(line.split("=", 1) for line in gh_out.read_text().splitlines())
            self.assertEqual(kv["mode"], "full")
            self.assertEqual(kv["boot"], "true")
            self.assertRegex(kv["stdlib_key"], r"^[0-9a-f]{24}$")

            # Verify --null CLI handles non-UTF-8 bytes cleanly (fails closed without UnicodeEncodeError).
            zbad = repo / "zbad"
            zbad.write_bytes(b"unknown\xffpath.txt\0")
            gh_bad = repo / "gh_bad"
            rc_bad = ca.main(["--event", "pull_request", "--repo-root", str(repo), "--null",
                              "--files-file", str(zbad), "--github-output", str(gh_bad)])
            self.assertEqual(rc_bad, 0)
            kv_bad = dict(line.split("=", 1) for line in gh_bad.read_text().splitlines())
            self.assertEqual(kv_bad["mode"], "full")
            self.assertEqual(kv_bad["boot"], "true")
            self.assertEqual(kv_bad["stage0"], "true")

    def test_shard_sizing_and_github_outputs(self) -> None:
        self.assertEqual(ca.compute_shard_count([], full=False), 0)
        self.assertEqual(ca.compute_shard_count(["lib/a.test.disp"], full=False), 1)
        heavy = ["lib/tests/bridge_ua_binnat.test.disp", "lib/search/repr_binnat.test.disp", "lib/tests/cart_s1.test.disp"]
        self.assertEqual(ca.compute_shard_count(heavy, full=False), 3)
        self.assertEqual(ca.compute_shard_count([f"lib/t{i}.test.disp" for i in range(40)], full=True), 14)

        with tempfile.TemporaryDirectory(prefix="disp-ci-out-") as td:
            out = Path(td) / "gh_out"
            res = ca.analyze_changes(["test/algebra.cases"], event_name="pull_request", repo_root=ROOT)
            ca.write_github_outputs(res, out)
            kv = dict(line.split("=", 1) for line in out.read_text().splitlines())
            self.assertEqual(kv["mode"], "targeted")
            self.assertEqual(kv["code"], "true")
            self.assertEqual(kv["run_library"], "true")
            self.assertEqual(kv["run_tools"], "false")
            self.assertEqual(json.loads(kv["shards"]), [0])
            self.assertEqual(json.loads(kv["library_files"]), ["test/algebra.cases"])

    def test_native_check_load_selected_suites(self) -> None:
        with tempfile.TemporaryDirectory(prefix="disp-nc-sel-") as td:
            f = Path(td) / "suites.txt"
            f.write_text("test/algebra.cases\n\ntest/algebra.cases\nGRADUAL.disp\n")
            self.assertEqual(native_check.load_selected_suites(f), ["test/algebra.cases", "GRADUAL.disp"])

            f.write_text("lib/nonexistent.test.disp\n")
            with self.assertRaises(ValueError):
                native_check.load_selected_suites(f)

            f.write_text("\n  \n")
            with self.assertRaises(ValueError):
                native_check.load_selected_suites(f)


class TestCheckGateJq(unittest.TestCase):
    """Test the exact `jq -e` expression extracted from `.github/workflows/test.yml`."""

    @classmethod
    def setUpClass(cls) -> None:
        if not shutil.which("jq"):
            raise unittest.SkipTest("jq not installed")
        workflow = (ROOT / ".github/workflows/test.yml").read_text(encoding="utf-8")
        m = re.search(r"jq -e '\n(.*?)\n\s*' <<<\"\$NEEDS\"", workflow, re.S)
        assert m is not None, "could not extract jq expression from .github/workflows/test.yml"
        cls.jq_expr = m.group(1)

    def _eval_gate(self, payload: dict) -> bool:
        proc = subprocess.run(
            ["jq", "-e", self.jq_expr],
            input=json.dumps(payload),
            text=True,
            capture_output=True,
        )
        return proc.returncode == 0

    def _needs(
        self,
        *,
        changes_res: str = "success",
        code: str = "false",
        run_library: str = "false",
        run_tools: str = "false",
        website: str = "false",
        boot_res: str = "skipped",
        lib_res: str = "skipped",
        tools_res: str = "skipped",
        web_res: str = "skipped",
    ) -> dict:
        return {
            "changes": {
                "result": changes_res,
                "outputs": {
                    "code": code,
                    "run_library": run_library,
                    "run_tools": run_tools,
                    "website": website,
                },
            },
            "native-bootstrap": {"result": boot_res},
            "native-library": {"result": lib_res},
            "native-tools": {"result": tools_res},
            "website": {"result": web_res},
        }

    def test_all_valid_pass_combinations(self) -> None:
        cases = [
            ("docs-only / rsi-only", dict()),
            ("website-only", dict(website="true", web_res="success")),
            ("targeted lib + proofs + web", dict(
                code="true", run_library="true", run_tools="true", website="true",
                boot_res="success", lib_res="success", tools_res="success", web_res="success",
            )),
            ("targeted cases only", dict(
                code="true", run_library="true", boot_res="success", lib_res="success",
            )),
            ("targeted tools only", dict(
                code="true", run_tools="true", boot_res="success", tools_res="success",
            )),
            ("orphan lib (proofs + web, no library)", dict(
                code="true", run_tools="true", website="true",
                boot_res="success", tools_res="success", web_res="success",
            )),
        ]
        for label, kw in cases:
            with self.subTest(label=label):
                self.assertTrue(self._eval_gate(self._needs(**kw)), f"expected PASS for {label}")

    def test_all_failure_and_tamper_combinations(self) -> None:
        cases = [
            ("changes failed", dict(changes_res="failure")),
            ("bootstrap failed", dict(code="true", run_library="true", boot_res="failure")),
            ("library failed", dict(code="true", run_library="true", boot_res="success", lib_res="failure")),
            ("tools failed", dict(code="true", run_tools="true", boot_res="success", tools_res="failure")),
            ("website failed", dict(website="true", web_res="failure")),
            ("library unexpectedly skipped", dict(code="true", run_library="true", boot_res="success", lib_res="skipped")),
            ("tools unexpectedly skipped", dict(code="true", run_tools="true", boot_res="success", tools_res="skipped")),
            ("website unexpectedly skipped", dict(website="true", web_res="skipped")),
            ("bootstrap cancelled", dict(code="true", run_library="true", boot_res="cancelled")),
            ("missing code output", dict(code="")),
            ("inconsistent run_library without code", dict(code="false", run_library="true", lib_res="success")),
            ("inconsistent run_tools without code", dict(code="false", run_tools="true", tools_res="success")),
        ]
        for label, kw in cases:
            with self.subTest(label=label):
                self.assertFalse(self._eval_gate(self._needs(**kw)), f"expected FAIL for {label}")


class TestWebCompilerEnsure(unittest.TestCase):
    def _make_fake_compiler(self, script_path: Path, log_path: Path, dag_bytes: bytes, roots: list[int]) -> None:
        script_path.write_text(
            "#!/usr/bin/env python\n"
            "import sys, pathlib\n"
            f"pathlib.Path({str(log_path)!r}).open('a').write('build\\n')\n"
            "idx = sys.argv.index('--')\n"
            "dag, ids = pathlib.Path(sys.argv[idx+1]), pathlib.Path(sys.argv[idx+2])\n"
            f"dag.write_bytes({dag_bytes!r})\n"
            f"ids.write_text({' '.join(map(str, roots))!r} + '\\n')\n"
        )
        script_path.chmod(0o700)

    def test_ensure_local_remote_corrupt_stale_and_check(self) -> None:
        dag = b"\x00" * 64  # 8 nodes => valid root ids 1..10
        roots = [1, 2, 3, 4, 5, 6, 7, 8, 9]
        valid_img = web_compiler.pack(dag, roots)
        valid_sha = hashlib.sha256(valid_img).hexdigest()

        with tempfile.TemporaryDirectory(prefix="disp-web-ensure-") as td:
            tmp = Path(td)
            seed_dir = tmp / "seed"
            seed_dir.mkdir()
            out = tmp / "kernel.snap"
            log = tmp / "builds.log"
            fake_bin = tmp / "fake-disp"
            self._make_fake_compiler(fake_bin, log, dag, roots)

            # 1. --check fails cleanly when file is missing.
            r_miss = subprocess.run(
                [sys.executable, "-B", "scripts/web-compiler.py", "--check", "--out", str(out)],
                cwd=ROOT, capture_output=True, text=True,
            )
            self.assertNotEqual(r_miss.returncode, 0)

            # 2. --ensure downloads valid verified image from file:// seed URL with 0 builds.
            (seed_dir / "kernel.snap").write_bytes(valid_img)
            (seed_dir / "kernel.snap.sha256").write_text(valid_sha + "\n")
            subprocess.run(
                [sys.executable, "-B", "scripts/web-compiler.py", "--ensure",
                 "--out", str(out), "--seed-url", seed_dir.as_uri(), "--compiler", str(fake_bin)],
                cwd=ROOT, check=True, capture_output=True, text=True,
            )
            self.assertEqual(out.read_bytes(), valid_img)
            self.assertFalse(log.exists())

            # 3. --ensure reuses valid existing local file with 0 downloads and 0 builds.
            (seed_dir / "kernel.snap").unlink()
            subprocess.run(
                [sys.executable, "-B", "scripts/web-compiler.py", "--ensure",
                 "--out", str(out), "--seed-url", seed_dir.as_uri(), "--compiler", str(fake_bin)],
                cwd=ROOT, check=True, capture_output=True, text=True,
            )
            self.assertFalse(log.exists())

            # 4. --ensure rejects corrupt remote SHA-256 and falls back to building locally.
            out.unlink()
            (seed_dir / "kernel.snap").write_bytes(valid_img)
            (seed_dir / "kernel.snap.sha256").write_text("0" * 64 + "\n")
            subprocess.run(
                [sys.executable, "-B", "scripts/web-compiler.py", "--ensure",
                 "--out", str(out), "--seed-url", seed_dir.as_uri(), "--compiler", str(fake_bin)],
                cwd=ROOT, check=True, capture_output=True, text=True,
            )
            self.assertEqual(out.read_bytes(), valid_img)
            self.assertEqual(log.read_text().splitlines(), ["build"])

            # 5. --ensure rejects stale VFS hash even when seed SHA-256 matches, and rebuilds.
            out.unlink()
            line, payload = valid_img.split(b"\n", 1)
            hdr = json.loads(line)
            hdr["vfs"] = "f" * 64
            stale_img = json.dumps(hdr, separators=(",", ":")).encode() + b"\n" + payload
            (seed_dir / "kernel.snap").write_bytes(stale_img)
            (seed_dir / "kernel.snap.sha256").write_text(hashlib.sha256(stale_img).hexdigest() + "\n")
            subprocess.run(
                [sys.executable, "-B", "scripts/web-compiler.py", "--ensure",
                 "--out", str(out), "--seed-url", seed_dir.as_uri(), "--compiler", str(fake_bin)],
                cwd=ROOT, check=True, capture_output=True, text=True,
            )
            self.assertEqual(out.read_bytes(), valid_img)
            self.assertEqual(log.read_text().splitlines(), ["build", "build"])

            # 6. --check --compiler verifies bit-for-bit reproduction.
            subprocess.run(
                [sys.executable, "-B", "scripts/web-compiler.py", "--check",
                 "--out", str(out), "--compiler", str(fake_bin)],
                cwd=ROOT, check=True, capture_output=True, text=True,
            )


def _extract_workflow_run_blocks(workflow_text: str) -> list[tuple[str, str]]:
    """Extract `(step_name, script)` for every multiline `run: |` block in a workflow YAML."""
    lines = workflow_text.splitlines()
    blocks: list[tuple[str, str]] = []
    step_name = ""
    i = 0
    while i < len(lines):
        line = lines[i]
        m_name = re.match(r"^\s*-\s+name:\s*(.+?)\s*$", line)
        if m_name:
            step_name = m_name.group(1)
            i += 1
            continue
        m_run = re.match(r"^(\s*)(?:-\s+)?run:\s*\|\s*$", line)
        if m_run:
            if line.lstrip().startswith("- "):
                step_name = ""
            base_indent = len(m_run.group(1))
            i += 1
            raw_body: list[str] = []
            while i < len(lines):
                nxt = lines[i]
                if not nxt.strip():
                    raw_body.append("")
                    i += 1
                    continue
                cur_indent = len(nxt) - len(nxt.lstrip(" "))
                if cur_indent <= base_indent:
                    break
                raw_body.append(nxt)
                i += 1
            indents = [len(ln) - len(ln.lstrip(" ")) for ln in raw_body if ln.strip()]
            trim = min(indents) if indents else 0
            script = "\n".join(ln[trim:] if ln.strip() else "" for ln in raw_body).rstrip("\n") + "\n"
            blocks.append((step_name, script))
            step_name = ""
            continue
        if re.match(r"^\s*-\s+", line):
            step_name = ""
        i += 1
    return blocks


class TestNightlySeedAudit(unittest.TestCase):
    """Test the exact Stage-0 vs seed-latest manifest audit block from `.github/workflows/nightly.yml`."""

    @classmethod
    def setUpClass(cls) -> None:
        workflow = (ROOT / ".github/workflows/nightly.yml").read_text(encoding="utf-8")
        cls.run_blocks = _extract_workflow_run_blocks(workflow)
        cls.audit_script = next(
            (script for name, script in cls.run_blocks if name == "Verify Stage-0 fixpoint matches rolling seed-latest"),
            "",
        )

    def test_nightly_run_blocks_bash_syntax(self) -> None:
        self.assertGreaterEqual(len(self.run_blocks), 2)
        self.assertTrue(self.audit_script, "missing seed-latest audit block in nightly.yml")
        self.assertIn("disp-native-linux-x86_64.manifest", self.audit_script)
        self.assertNotIn("disp-native-linux-x86_64.sources", self.audit_script)
        self.assertNotIn("disp-native-linux-x86_64.sha256", self.audit_script)
        for name, script in self.run_blocks:
            with self.subTest(step=name):
                proc = subprocess.run(["bash", "-n"], input=script, text=True, capture_output=True)
                self.assertEqual(proc.returncode, 0, f"bash -n failed for {name!r}: {proc.stderr}")

    def test_nightly_manifest_audit_accept_skip_and_reject(self) -> None:
        cur_key = "a" * 64
        other_key = "b" * 64
        gz_sha = "c" * 64
        fake_bin_bytes = b"\x7fELFfake-stage0-fixpoint-binary\n"
        bin_sha = hashlib.sha256(fake_bin_bytes).hexdigest()
        bad_bin_sha = "d" * 64

        state: dict[str, object] = {"status": 200, "body": b"", "redirect": False}

        class Handler(BaseHTTPRequestHandler):
            def log_message(self, format: str, *args: object) -> None:
                return

            def do_GET(self) -> None:
                if self.path == "/disp-native-linux-x86_64.manifest" and state["redirect"]:
                    self.send_response(302)
                    self.send_header("Location", "/cdn/disp-native-linux-x86_64.manifest")
                    self.end_headers()
                    return
                if self.path in ("/disp-native-linux-x86_64.manifest", "/cdn/disp-native-linux-x86_64.manifest"):
                    code = int(state["status"])
                    body = bytes(state["body"])
                    self.send_response(code)
                    self.send_header("Content-Length", str(len(body)))
                    self.end_headers()
                    self.wfile.write(body)
                    return
                self.send_response(404)
                self.end_headers()

        srv = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
        port = srv.server_address[1]
        th = threading.Thread(target=srv.serve_forever, daemon=True)
        th.start()
        try:
            with tempfile.TemporaryDirectory(prefix="disp-nightly-audit-") as td:
                repo = Path(td)
                (repo / "bin").mkdir()
                (repo / "scripts").mkdir()
                (repo / "bin/disp-native").write_bytes(fake_bin_bytes)
                key_sh = repo / "scripts/compiler-key.sh"
                key_sh.write_text(f"#!/usr/bin/env bash\necho '{cur_key}'\n", encoding="utf-8")
                key_sh.chmod(0o755)

                env = {
                    k: v for k, v in os.environ.items()
                    if k.lower() not in ("http_proxy", "https_proxy", "all_proxy")
                }
                env["NO_PROXY"] = "127.0.0.1"
                env["no_proxy"] = "127.0.0.1"
                env["DISP_SEED_URL"] = f"http://127.0.0.1:{port}"
                env.pop("GITHUB_REPOSITORY", None)

                def run_audit(status: int, body: str, *, redirect: bool = False) -> subprocess.CompletedProcess[str]:
                    state["status"] = status
                    state["body"] = body.encode("utf-8")
                    state["redirect"] = redirect
                    return subprocess.run(
                        ["bash", "-s"],
                        input=self.audit_script,
                        cwd=repo,
                        env=env,
                        text=True,
                        capture_output=True,
                    )

                valid_manifest = (
                    f"version=1\n"
                    f"sources={cur_key}\n"
                    f"gz_sha256={gz_sha}\n"
                    f"bin_sha256={bin_sha}\n"
                )

                # 1. Valid matching manifest -> pass.
                r_ok = run_audit(200, valid_manifest)
                self.assertEqual(r_ok.returncode, 0, r_ok.stderr)
                self.assertIn("matches seed-latest bit-for-bit", r_ok.stdout)

                # 2. Valid matching manifest behind 302 redirect (GitHub Releases CDN) -> pass.
                r_redir = run_audit(200, valid_manifest, redirect=True)
                self.assertEqual(r_redir.returncode, 0, r_redir.stderr)
                self.assertIn("matches seed-latest bit-for-bit", r_redir.stdout)

                # 3. Valid manifest with CRLF, no trailing newline, and forward-compatible metadata -> pass.
                crlf_manifest = (
                    f"version=1\r\n"
                    f"sources={cur_key}\r\n"
                    f"gz_sha256={gz_sha}\r\n"
                    f"bin_sha256={bin_sha}\r\n"
                    f"commit=deadbeef"
                )
                r_crlf = run_audit(200, crlf_manifest)
                self.assertEqual(r_crlf.returncode, 0, r_crlf.stderr)
                self.assertIn("matches seed-latest bit-for-bit", r_crlf.stdout)

                # 4. Valid manifest with different compiler key -> clean skip.
                diff_key_manifest = (
                    f"version=1\n"
                    f"sources={other_key}\n"
                    f"gz_sha256={gz_sha}\n"
                    f"bin_sha256={bad_bin_sha}\n"
                )
                r_diff = run_audit(200, diff_key_manifest)
                self.assertEqual(r_diff.returncode, 0, r_diff.stderr)
                self.assertIn("differs from current HEAD", r_diff.stdout)

                # 5. Absent manifest (HTTP 404) -> clean skip.
                r_404 = run_audit(404, "Not Found\n")
                self.assertEqual(r_404.returncode, 0, r_404.stderr)
                self.assertIn("skipping equality check", r_404.stdout)

                # 6. Server error (HTTP 500) -> fail loudly.
                r_500 = run_audit(500, "Internal Server Error\n")
                self.assertNotEqual(r_500.returncode, 0)
                self.assertIn("ERROR:", r_500.stderr)

                # 7. Valid manifest with matching sources but mismatched bin_sha256 -> fail loudly.
                mismatch_manifest = (
                    f"version=1\n"
                    f"sources={cur_key}\n"
                    f"gz_sha256={gz_sha}\n"
                    f"bin_sha256={bad_bin_sha}\n"
                )
                r_div = run_audit(200, mismatch_manifest)
                self.assertNotEqual(r_div.returncode, 0)
                self.assertIn("diverges from rolling seed-latest", r_div.stderr)

                # 8. Malformed manifests -> fail loudly.
                malformed_cases = [
                    ("wrong version", f"version=2\nsources={cur_key}\ngz_sha256={gz_sha}\nbin_sha256={bin_sha}\n"),
                    ("version extra equals", f"version=1=extra\nsources={cur_key}\ngz_sha256={gz_sha}\nbin_sha256={bin_sha}\n"),
                    ("missing version", f"sources={cur_key}\ngz_sha256={gz_sha}\nbin_sha256={bin_sha}\n"),
                    ("missing gz_sha256", f"version=1\nsources={cur_key}\nbin_sha256={bin_sha}\n"),
                    ("missing bin_sha256", f"version=1\nsources={cur_key}\ngz_sha256={gz_sha}\n"),
                    ("short sources", f"version=1\nsources=deadbeef\ngz_sha256={gz_sha}\nbin_sha256={bin_sha}\n"),
                    ("uppercase bin_sha256", f"version=1\nsources={cur_key}\ngz_sha256={gz_sha}\nbin_sha256={bin_sha.upper()}\n"),
                    ("duplicate bin_sha256", valid_manifest + f"bin_sha256={bad_bin_sha}\n"),
                    ("duplicate empty version", f"version=\n" + valid_manifest),
                    ("empty body", ""),
                    ("html page", "<html><body>error</body></html>\n"),
                    ("trailing garbage line", valid_manifest + "not_a_key_value_line\n"),
                ]
                for label, body in malformed_cases:
                    with self.subTest(malformed=label):
                        r_bad = run_audit(200, body)
                        self.assertNotEqual(r_bad.returncode, 0, f"expected failure for {label}: stdout={r_bad.stdout!r}")
                        self.assertIn("ERROR:", r_bad.stderr)
        finally:
            srv.shutdown()
            srv.server_close()


if __name__ == "__main__":
    unittest.main()
