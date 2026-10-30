# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Installed --prune on a native-only (Python-assets-absent) prefix.

Under an admitted controller, select
PruneWithoutPythonAssets.test_prune_fresh_changed and
PruneWithoutPythonAssets.test_prune_failure_atomicity.

The owned installation copy already omits every legacy Python
driver/package/config asset (absent mode, same selector as
tests/e2e/test_native_without_python_assets.py). A fresh Main+Greeting
pair and a changed-greeting recompile go through that copy's native CLI
with ``--prune`` under the caller-bound compiler profile; then ONLY each
produced JAR is copied elsewhere and launched twice with exact bytes,
empty stderr and exit 0. Failed fresh builds leave no jar/partials and
failed rebuilds preserve the prior artifact bytes, which still run.

This is the explicitly WEAKER functional claim: there is NO outer
whole-CLI sandbox wrapper here and no derived no-Python profile, so no
nested-policy interaction exists in this lane by construction (the strong
tests/e2e/test_native_prune_no_python_pipeline.py denial lane stays
unchanged and UNQUALIFIED; per the 2026-10-30 decision, Root 57fcc0aab,
that stronger whole-CLI denial lane is retired as a gate -- historical,
non-gating -- and this weaker lane is retained unchanged). The compiler runs DIRECT through the frozen
``basics._compile`` boundary; ``required_compile_launcher``,
``_deny_witness`` and python-binding denies do not exist in this file.

Per-product JSTG capture receipts are UNAVAILABLE under --prune by
product design: the installed CLI refuses
``--save-main-jstg ... --prune`` with
"--save-main-jstg applies to the automatic entry; refusing with --prune"
(native-hs/native-jar-cli/JarMain.hs). JSTG-byte metadata therefore
cannot be bound in this lane; source bytes, JAR bytes, run IO bytes,
planner binding and timing traversal are the bound evidence instead.
No Goal29 closure.
"""
from __future__ import annotations

import ast
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import subprocess
import sys
import unittest

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, relative: str):
    spec = importlib.util.spec_from_file_location(name, ROOT / relative)
    assert spec and spec.loader
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


assets = _load("prune_without_assets_helper",
               "tests/e2e/test_native_without_python_assets.py")
pipe = _load("prune_without_assets_prune_conventions",
             "tests/e2e/test_native_prune_no_python_pipeline.py")
helpers, demo = pipe.basics, pipe.demo


def _timing_helpers():
    spec = importlib.util.spec_from_file_location(
        "prune_without_assets_timings",
        ROOT / "tests/e2e/test_native_installed_cli_timings.py")
    assert spec and spec.loader
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


MAIN_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "import Greeting (greeting)\n"
    "main :: IO ()\n"
    "main = putStrLn greeting\n"
)
GREETING_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Greeting (greeting) where\n"
    "greeting :: String\n"
    'greeting = "Hello JVM!"\n'
)
CHANGED_GREETING_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Greeting (greeting) where\n"
    "greeting :: String\n"
    'greeting = "Hello Again!"\n'
)
BAD_SRC = "module Main where\nmain = \n"
EXPECTED = b"Hello JVM!\n"
CHANGED_OUT = b"Hello Again!\n"

COMPILE_ARGV_TAIL = ["+RTS", "-M384m", "-RTS", "-O1",
                     "--timings", "--prune", "Main.hs", "-o", "Main.jar"]


def _compile_argv(cli: Path) -> list[str]:
    """The single exact --prune compile argv, direct trusted CLI, unwrapped."""
    return [str(cli), *COMPILE_ARGV_TAIL]


def _admitted(test: unittest.TestCase, tag: str):
    """Admitted-controller setup shared by every heavy leg, in refusal order.

    Lease + installed-CLI + caller-profile gate (loud skip, NOT
    acceptance), native-only fixture record gate (the legacy record is
    REFUSED here: this lane's claim is assets-absent), case log + sealed
    env + installed-java probe via the shared prologue, declared --prune
    planner gate. The java probe is the first child; every refusal above
    precedes it. No sandbox wrapper is introduced at any step.
    """
    if os.environ.get("GHC_JVM_NATIVE_PLAN_LEASED") != "1":
        test.skipTest("NOT ACCEPTANCE: admitted native controller required")
    raw_legacy = os.environ.get(assets.LEGACY_FIXTURE_ENV, "")
    raw_native_only = os.environ.get(assets.NATIVE_ONLY_FIXTURE_ENV, "")
    test.assertFalse(bool(raw_legacy),
                     f"this lane requires the native-only record: refusing legacy {assets.LEGACY_FIXTURE_ENV}")
    test.assertTrue(bool(raw_native_only) and Path(raw_native_only).is_absolute(),
                    f"leased run requires Root-bound {assets.NATIVE_ONLY_FIXTURE_ENV}")
    configured = os.environ.get("GHC_JVM_DEMO_CMD", "")
    test.assertTrue(configured and Path(configured).is_absolute(),
                    "Root must bind the prepared copied native CLI before admission")
    record, cli = Path(raw_native_only), Path(configured)
    snapshot = assets.verify_native_only_fixture(record, cli)
    pro = helpers._prologue(test, f"prune-without-python-assets-{tag}")
    test.assertEqual(pro.cli, cli)
    for key in ("GHC_JVM_HOME", "PYTHONPATH"):
        test.assertNotIn(key, pro.env)
    planner, digest = pipe._require_prune_planner(test, pro.cli, pro.logdir)
    return record, cli, snapshot, pro, planner, digest


def _assert_traversal(test: unittest.TestCase, timings, result, label: str) -> None:
    """Check timing completeness; this does not identify the lowering backend.

    Every emitted row must be complete. A returned phase alone cannot prove
    native lowering or exclude fallback; those claims need separate evidence.
    """
    record = timings._parse_timings(result.stderr)
    test.assertTrue(record["events"], f"{label} compile emitted no timing events")
    test.assertEqual(record["issues"], [],
                     f"{label} compile timing stream is incomplete or malformed")
    test.assertTrue(all(row["completion"] == "COMPLETE" and row["outcome"] == "returned"
                        for row in record["phases"]),
                    f"{label} compile has an incomplete or refused native phase")


def _assert_no_partials(test: unittest.TestCase, work: Path, label: str) -> None:
    partials = sorted(path for path in demo.snapshot_tree(work)
                      if path.endswith(".building") or ".staging-" in path
                      or "scratch" in path.lower())
    test.assertEqual(partials, [],
                     f"{label} left owned partials: {partials!r}")


class PruneWithoutPythonAssets(unittest.TestCase):
    def test_prune_fresh_changed(self) -> None:
        record, cli, snapshot, pro, planner, digest = _admitted(self, "fresh")
        def _recheck_fixture_snapshot() -> None:
            rechecked = assets.verify_native_only_fixture(record, cli)
            self.assertEqual(rechecked, snapshot)
        self.addCleanup(_recheck_fixture_snapshot)
        logdir = pro.logdir
        timings = _timing_helpers()
        work = demo.fresh_work(self, "native-prune-without-assets-")
        main_source = work / "Main.hs"
        greeting_source = work / "Greeting.hs"
        main_source.write_text(MAIN_SRC, encoding="utf-8")
        greeting_source.write_text(GREETING_SRC, encoding="utf-8")
        source_evidence = demo.fresh_work(self, "native-prune-without-assets-inputs-")
        (source_evidence / "Main.hs").write_bytes(MAIN_SRC.encode("utf-8"))
        (source_evidence / "Greeting.hs").write_bytes(GREETING_SRC.encode("utf-8"))
        (source_evidence / "Greeting.changed.hs").write_bytes(CHANGED_GREETING_SRC.encode("utf-8"))
        compile_argv = _compile_argv(pro.cli)
        elsewhere_a = demo.fresh_work(self, "native-prune-without-assets-run-a-")
        elsewhere_b = demo.fresh_work(self, "native-prune-without-assets-run-b-")
        elsewhere_c = demo.fresh_work(self, "native-prune-without-assets-run-c-")
        copied_a, copied_b, copied_c = elsewhere_a / "Main.jar", elsewhere_b / "Main.jar", elsewhere_c / "Main.jar"
        commands = {
            "compile": compile_argv,
            "run_a": [str(pro.java), "-jar", str(copied_a)],
            "run_b": [str(pro.java), "-jar", str(copied_b)],
            "compile_changed": compile_argv,
            "run_changed": [str(pro.java), "-jar", str(copied_c)],
        }
        files = helpers._stable_files(pro)
        files.update({
            "prune_without_python_assets_test": Path(__file__).resolve(),
            "timings_helper": Path(timings.__file__).resolve(strict=True),
            "prepared_fixture": record,
            "original_native_cli": Path(snapshot["original"]) / snapshot["cli_relative"],
            "installed_prune_planner": planner,
            "installed_prune_planner_sha256": planner.parent / pipe.PLANNER_SHA_REL.name,
            "hello_main_source": source_evidence / "Main.hs",
            "hello_greeting_source": source_evidence / "Greeting.hs",
            "changed_greeting_source": source_evidence / "Greeting.changed.hs",
        })
        bindings = helpers._record_inputs(self, logdir, files=files, commands=commands)
        (logdir / "prune-without-assets-scope.json").write_text(json.dumps({
            "scope": "installed --prune on native-only assets-absent copy only",
            "prune_planner_digest": digest,
            "outer_sandbox_wrapper": None,
            "backend_qualification": "NOT ESTABLISHED by timing completeness; native CLI/assets claim only",
            "save_main_jstg": "refused with --prune by product design (JarMain); not bound here",
            "strong_no_python_pipeline": "tests/e2e/test_native_prune_no_python_pipeline.py (not this test; UNQUALIFIED)",
            "asset_only_selection": "tests/e2e/test_native_without_python_assets.py (ordinary lane; not this test)",
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")

        tmp_before, home_before = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
        result = helpers._compile(self, pro, "compile-prune-without-assets",
                                  compile_argv, work)
        demo.retain_build(logdir, "compile-prune", main_source, greeting_source, work / "Main.jar")
        self.assertEqual(result.returncode, 0,
                         f"fresh copied-prefix --prune compile failed: {result.stderr!r}; {logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(), "fresh --prune compile did not create Main.jar")
        _assert_no_partials(self, work, "fresh --prune compile")
        self.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before), [])
        self.assertEqual(demo.snapshot_tree(pro.home) - home_before, set())
        first_bytes = jar.read_bytes()
        _assert_traversal(self, timings, result, "fresh --prune")

        for label, copied, elsewhere in (("run_a", copied_a, elsewhere_a),
                                         ("run_b", copied_b, elsewhere_b)):
            helpers._place_only_jar(self, pro, jar, copied)
            pipe._check_clean_launch(self, pro, logdir, label, copied, elsewhere, EXPECTED)

        greeting_source.write_text(CHANGED_GREETING_SRC, encoding="utf-8")
        changed = helpers._compile(self, pro, "compile-prune-without-assets-changed",
                                   compile_argv, work)
        demo.retain_build(logdir, "compile-prune-changed",
                          main_source, greeting_source, work / "Main.jar")
        self.assertEqual(changed.returncode, 0,
                         f"changed --prune recompile failed: {changed.stderr!r}; {logdir}")
        second_bytes = jar.read_bytes()
        self.assertNotEqual(first_bytes, second_bytes,
                            "changed source re-used the prior compiled JAR")
        _assert_no_partials(self, work, "changed --prune compile")
        _assert_traversal(self, timings, changed, "changed --prune")
        helpers._place_only_jar(self, pro, jar, copied_c)
        pipe._check_clean_launch(self, pro, logdir, "run_changed", copied_c, elsewhere_c, CHANGED_OUT)

        recheck = assets.verify_native_only_fixture(record, cli)
        self.assertEqual(recheck, snapshot)
        helpers._assert_file_bindings(self, bindings)

    def test_prune_failure_atomicity(self) -> None:
        record, cli, snapshot, pro, planner, digest = _admitted(self, "atomicity")
        def _recheck_fixture_snapshot() -> None:
            rechecked = assets.verify_native_only_fixture(record, cli)
            self.assertEqual(rechecked, snapshot)
        self.addCleanup(_recheck_fixture_snapshot)
        logdir = pro.logdir
        compile_argv = _compile_argv(pro.cli)
        bad_work = demo.fresh_work(self, "native-prune-without-assets-bad-")
        (bad_work / "Main.hs").write_text(BAD_SRC, encoding="utf-8")
        bad_commands: dict[str, list[str]] = {
            "compile_bad_fresh": compile_argv,
            "compile_ok": compile_argv,
            "compile_bad_rebuild": compile_argv,
        }
        bad_files = helpers._stable_files(pro)
        bad_files.update({
            "prune_without_python_assets_test": Path(__file__).resolve(),
            "prepared_fixture": record,
            "installed_prune_planner": planner,
            "bad_source": bad_work / "Main.hs",
        })
        bad_bindings = helpers._record_inputs(self, logdir, files=bad_files, commands=bad_commands)
        tmp_before = demo.snapshot_tree(pro.tmp)
        bad_fresh = helpers._compile(self, pro, "compile-bad-fresh-prune",
                                     compile_argv, bad_work)
        demo.retain_build(logdir, "compile-bad-fresh-prune",
                          bad_work / "Main.hs", bad_work / "Main.jar")
        self.assertNotEqual(bad_fresh.returncode, 0, "bad source must fail")
        self.assertFalse((bad_work / "Main.jar").exists(),
                         f"failed fresh --prune build left Main.jar\nlog: {logdir}")
        self.assertFalse((bad_work / "Main.jar.building").exists(),
                         f"failed fresh --prune build left Main.jar.building\nlog: {logdir}")
        leftovers = sorted(p for p in demo.snapshot_tree(bad_work)
                           if p.endswith(".jar") or p.endswith(".building")
                           or ".staging-" in p
                           or "scratch" in p.lower() or p.startswith("tmp"))
        (logdir / "bad-work-listing.txt").write_text(
            "\n".join(sorted(demo.snapshot_tree(bad_work))) + "\n", encoding="utf-8")
        self.assertEqual(leftovers, [],
                         f"failed fresh --prune build left partials: {leftovers}\nlog: {logdir}")
        self.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before), [])

        work = demo.fresh_work(self, "native-prune-without-assets-neg-")
        main_source = work / "Main.hs"
        greeting_source = work / "Greeting.hs"
        main_source.write_text(MAIN_SRC, encoding="utf-8")
        greeting_source.write_text(GREETING_SRC, encoding="utf-8")
        elsewhere = demo.fresh_work(self, "native-prune-without-assets-neg-run-")
        copied = elsewhere / "Main.jar"
        neg_commands: dict[str, list[str]] = {
            "compile_ok": compile_argv,
            "compile_bad_rebuild": compile_argv,
            "run_preserved": [str(pro.java), "-jar", str(copied)],
        }
        neg_files = helpers._stable_files(pro)
        neg_files.update({
            "prune_without_python_assets_test": Path(__file__).resolve(),
            "prepared_fixture": record,
            "installed_prune_planner": planner,
        })
        neg_bindings = helpers._record_inputs(self, logdir, files=neg_files, commands=neg_commands)
        ok = helpers._compile(self, pro, "compile-ok-prune", compile_argv, work)
        demo.retain_build(logdir, "compile-ok-prune",
                          main_source, greeting_source, work / "Main.jar")
        self.assertEqual(ok.returncode, 0, f"compile-ok rc={ok.returncode}\nlog: {logdir}")
        good = (work / "Main.jar").read_bytes()
        helpers._place_only_jar(self, pro, work / "Main.jar", copied)
        main_source.write_text(BAD_SRC, encoding="utf-8")
        bad = helpers._compile(self, pro, "compile-bad-rebuild-prune",
                               compile_argv, work)
        demo.retain_build(logdir, "compile-bad-rebuild-prune",
                          main_source, greeting_source, work / "Main.jar")
        self.assertNotEqual(bad.returncode, 0, "bad source must fail")
        self.assertEqual((work / "Main.jar").read_bytes(), good,
                         "failed --prune rebuild clobbered the previous artifact\n"
                         f"log: {logdir}")
        pipe._check_clean_launch(self, pro, logdir, "run_preserved", copied, elsewhere, EXPECTED)
        helpers._assert_file_bindings(self, bad_bindings)
        helpers._assert_file_bindings(self, neg_bindings)


class PruneWithoutAssetsPureControls(unittest.TestCase):
    def test_direct_script_reports_two_unleased_skips(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory(prefix="prune-without-assets-unleased-") as raw:
            root = Path(raw)
            result = subprocess.run(
                [sys.executable, "-B", str(Path(__file__).resolve()), "-v"],
                cwd=root,
                env={"HOME": str(root), "LC_ALL": "C"},
                capture_output=True, text=True, timeout=30, check=False,
            )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, "")
        self.assertIn("test_prune_fresh_changed", result.stderr)
        self.assertIn("test_prune_failure_atomicity", result.stderr)
        self.assertIn("NOT ACCEPTANCE: admitted native controller required", result.stderr)
        self.assertIn("Ran 2 tests in ", result.stderr)
        self.assertIn("OK (skipped=2)", result.stderr)

    def test_prune_argv_is_exact_and_unwrapped(self) -> None:
        argv = _compile_argv(Path("/owned/copy/bin/jvm-unknown-java25-ghc-native"))
        self.assertEqual(argv, ["/owned/copy/bin/jvm-unknown-java25-ghc-native",
                                "+RTS", "-M384m", "-RTS", "-O1",
                                "--timings", "--prune", "Main.hs", "-o", "Main.jar"])
        self.assertEqual(argv.count("--prune"), 1)
        self.assertNotIn("sandbox-exec", argv[0])
        self.assertFalse(Path(argv[0]).name.startswith("sandbox"))

    def test_source_bytes_match_strong_pipeline(self) -> None:
        self.assertEqual(MAIN_SRC, pipe.MAIN_SRC)
        self.assertEqual(GREETING_SRC, pipe.GREETING_SRC)
        self.assertEqual(CHANGED_GREETING_SRC, pipe.CHANGED_GREETING_SRC)
        self.assertEqual(BAD_SRC, pipe.BAD_SRC)
        self.assertEqual(EXPECTED, pipe.EXPECTED)
        self.assertEqual(CHANGED_OUT, pipe.CHANGED_OUT)
        self.assertEqual(len(EXPECTED), 11)
        self.assertEqual(len(CHANGED_OUT), 13)
        self.assertNotEqual(
            hashlib.sha256(GREETING_SRC.encode("utf-8")).hexdigest(),
            hashlib.sha256(CHANGED_GREETING_SRC.encode("utf-8")).hexdigest())

    def test_planner_record_shape(self) -> None:
        digest = pipe._parse_planner_digest("0" * 64 + "\n")
        self.assertEqual(digest, "0" * 64)
        for bad in ("", "0" * 64, "0" * 63 + "\n", "0" * 65 + "\n",
                    "F" * 64 + "\n", "0" * 63 + "g\n", "0" * 64 + "\n\n"):
            with self.subTest(record=bad):
                with self.assertRaises(ValueError):
                    pipe._parse_planner_digest(bad)
        self.assertEqual(pipe.PLANNER_REL, Path("libexec/ghc-jvm/metadata-planner"))
        self.assertEqual(pipe.PLANNER_SHA_REL,
                         Path("libexec/ghc-jvm/metadata-planner.sha256"))

    def _heavy_sources(self) -> dict[str, str]:
        text = Path(__file__).read_text(encoding="utf-8")
        tree = ast.parse(text)
        heavy = next(node for node in tree.body if isinstance(node, ast.ClassDef)
                     and node.name == "PruneWithoutPythonAssets")
        methods = {node.name: ast.get_source_segment(text, node)
                   for node in heavy.body if isinstance(node, ast.FunctionDef)
                   and node.name.startswith("test_")}
        self.assertEqual(set(methods), {"test_prune_fresh_changed", "test_prune_failure_atomicity"})
        for source in methods.values():
            assert source is not None
        return methods

    def test_heavy_legs_have_no_outer_wrapper(self) -> None:
        for name, source in self._heavy_sources().items():
            for marker in ("_admitted", "helpers._compile", "_place_only_jar",
                           "_check_clean_launch", "_compile_argv"):
                self.assertIn(marker, source, name)
            for banned in ("sandbox-exec", "SANDBOX_EXEC", "_restricted_profile",
                           "_python_bindings", "_deny_witness", "_prune_compile",
                           "required_compile_launcher", "demo.run_child",
                           "basics._compile(", "--save-main-jstg"):
                self.assertNotIn(banned, source, f"{name}: weaker lane must not wrap or deny")

    def test_admission_requires_native_only_record_and_planner(self) -> None:
        text = Path(__file__).read_text(encoding="utf-8")
        tree = ast.parse(text)
        setup = next(node for node in tree.body if isinstance(node, ast.FunctionDef)
                     and node.name == "_admitted")
        source = ast.get_source_segment(text, setup)
        assert source is not None
        for marker in ("GHC_JVM_NATIVE_PLAN_LEASED", "LEGACY_FIXTURE_ENV",
                       "NATIVE_ONLY_FIXTURE_ENV", "verify_native_only_fixture",
                       "_prologue", "_require_prune_planner"):
            self.assertIn(marker, source)

    def test_capture_boundary_is_documented(self) -> None:
        doc = ast.get_docstring(ast.parse(Path(__file__).read_text(encoding="utf-8")))
        assert doc is not None
        self.assertIn("--save-main-jstg", doc)
        self.assertIn("JarMain", doc)
        self.assertIn("UNQUALIFIED", doc)
        self.assertIn("WEAKER", doc)


if __name__ == "__main__":
    unittest.main(defaultTest="PruneWithoutPythonAssets")
