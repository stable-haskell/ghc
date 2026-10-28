# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""GOAL29 fresh-source acceptance over checked-in fixture sources.

Fresh external sources from `fixtures-fresh-hello/` are COPIED to owned
tmp dirs OUTSIDE the checkout and built via the installed
jvm-unknown-java25-ghc driver path (the existing
test_native_installed_cli_basics driver: prologue, frozen compiler
boundary, deny-default jar runs, installed-java record, clean env). No
second pipeline and no new orchestration: this file extends that driver
path only, and fixtures are never compiled in place.

Legs (all real execution under the admitted controller; every execution
leg SKIPS LOUDLY when the admitted-controller env is absent, and a skip
is NOT acceptance):

  00  structure only (runs anywhere): fixture sources present and exact;
      this file uses only the existing driver boundary.
  01  fresh Hello fixture -> installed compile -> ONLY the built program
      copied elsewhere -> two clean-env launches of that same copied
      jar: exact `Hello JVM!\\n` (11 B), empty stderr, rc 0 each, with
      owned-TMPDIR/HOME and copy-dir cleanup asserted per launch.
  02  changed-greeting rebuild: the NEW program is RUN and the changed
      RUN OUTPUT bytes (`Hello Again!\\n`) are asserted.
  03  renamed-helper/NOINLINE-action: staged helper module used through
      a renamed qualifier; exact `Hello Helper!\\n`, empty stderr, rc 0.
  04  program args: staged args fixture run with argv, exact output.
  05  exit code: staged exit fixture runs to rc 3, empty stdout/stderr.
  06  failed fresh build leaves no JAR, no `.building` partial, no
      `*.staging-*` dir, and no owned-TMPDIR scratch.
  07  failed rebuild (missing-import shape) preserves the previous
      successful artifact bytes, and the preserved program still runs.
  08  frontend file/module mismatch (staged SalutationDup.hs declaring
      `module Salutation`, mismatching its filename): loud refusal naming
      the offending stem with the file/module mismatch diagnostic (the GHC
      frontend check fails BEFORE any identity gate), no JAR, no
      `.building` partial, no `*.staging-*` dir, no owned-TMPDIR scratch.
      Driver duplicate-stem refusal is covered at unit level
      (SourceToJarCheck envelope legs).
  09  helper WITH an ordinary unexported main (SalutationWithEntry.hs
      staged as Salutation.hs beside MainWithHelper.hs staged as Main.hs):
      the product ACCEPTS it (an unexported helper main is NOT the
      compiler :Main.main root): exact `Hello Helper!` output, empty
      stderr, rc 0, with bindings.
  10  entry doc without entry (`module Main` with no entry point): loud
      refusal, no JAR, no partials, no owned-TMPDIR scratch.
  11  incomplete module (entry type without its binding): loud refusal,
      no JAR, no partials, no owned-TMPDIR scratch.
  12  missing helper source (importing Main staged alone): loud refusal,
      no JAR, no partials, no owned-TMPDIR scratch.
  13  missing-helper diagnostic evidence: the leg-12 staging shape
      rebuilt with `-o OUT.jar`; the combined compile stdout+stderr
      must LOUDLY name the missing `Salutation` module
      (case-insensitive), not merely exit nonzero. No JAR, no
      partials, no owned-TMPDIR scratch (the test_06 oracle).

Admission (mirrors the `native-*-pipeline-check` guard via the shared
prologue): every execution leg requires `GHC_JVM_NATIVE_PLAN_LEASED=1`
plus the installed native CLI (`GHC_JVM_DEMO_CMD`) and the caller-bound
compiler profile (`GHC_JVM_TEST_COMPILER_PROFILE`); otherwise the leg
SKIPS LOUDLY.

Out of scope (OPEN, Root-qualified): production-Python exclusion beyond
the C70e51 exact-bound control in test_native_no_python_pipeline.py
(referenced here, not duplicated), and metadata pruning / the optional
--prune route.

Status: UNRUN in the authoring shell (owed to the admitted heavy window
owned by Root). The functional milestone (fresh build/install -> exact
Hello JVM! newline) is the stated bar and is NOT declared met here.
"""
from __future__ import annotations

import ast
import importlib.util
import shutil
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIXTURES = Path(__file__).resolve().parent / "fixtures-fresh-hello"

SPEC = importlib.util.spec_from_file_location(
    "native_cli_basics_for_fresh_hello",
    ROOT / "tests/e2e/test_native_installed_cli_basics.py")
assert SPEC is not None and SPEC.loader is not None
basics = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = basics
SPEC.loader.exec_module(basics)
demo = basics.demo

HELLO_OUT = b"Hello JVM!\n"
assert len(HELLO_OUT) == 11
CHANGED_OUT = b"Hello Again!\n"
assert len(CHANGED_OUT) == 13
HELPER_OUT = b"Hello Helper!\n"
assert len(HELPER_OUT) == 14
ARGS_ARGV = ("alpha", "beta")
ARGS_OUT = b"alpha\nbeta\n"
assert len(ARGS_OUT) == 11
EXIT_RC = 3


def _stage(test: unittest.TestCase, work: Path,
           mapping: dict[str, str]) -> Path:
    """Copy fixture sources to an owned work dir OUTSIDE the checkout.

    Fixture files are never compiled in place: the compiler only ever
    sees the staged copies. Returns the work dir for chaining.
    """
    test.assertTrue(FIXTURES.is_dir(), f"fixtures dir missing: {FIXTURES}")
    test.assertFalse(work.is_relative_to(ROOT),
                     f"work dir must be outside the checkout: {work}")
    for src_name, dst_name in mapping.items():
        src = FIXTURES / src_name
        test.assertTrue(src.is_file(), f"fixture missing: {src}")
        test.assertFalse((work / dst_name).exists(),
                         f"stage target already exists: {dst_name}")
        (work / dst_name).parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(src, work / dst_name)
    return work


def _fixture_files(pro: object, *names: str) -> dict[str, Path]:
    """Stable inputs-log files: the shared driver bindings plus this
    acceptance module's own bytes plus the named fixture sources
    (mutable build outputs stay unbound)."""
    files = basics._stable_files(pro)
    files["acceptance"] = Path(__file__)
    for name in names:
        files[f"fixture:{name}"] = FIXTURES / name
    return files


def _assert_exact_runs(test: unittest.TestCase, pro: object,
                       elsewhere: Path, copied: Path, expected: bytes,
                       prefix: str, extra_argv: tuple[str, ...] = ()) -> None:
    """Two launches of the same copied jar: exact stdout, empty stderr,
    rc 0, no owned-TMPDIR/HOME residue, no extracted native assets, and
    the copy-only run directory still holding ONLY the copied jar."""
    argv = [str(pro.java), "-jar", str(copied),
            *(str(part) for part in extra_argv)]
    for seq in (1, 2):
        label = f"{prefix}-{seq}"
        tmp_before = demo.snapshot_tree(pro.tmp)
        home_before = demo.snapshot_tree(pro.home)
        run = basics._run_jar(test, pro, label, argv, elsewhere)
        test.assertEqual(run.returncode, 0,
                         f"{label} rc={run.returncode}\nlog: {pro.logdir}")
        test.assertEqual(run.stdout, expected,
                         f"{label} stdout={run.stdout!r}\nlog: {pro.logdir}")
        test.assertEqual(run.stderr, b"",
                         f"{label} stderr={run.stderr!r}\nlog: {pro.logdir}")
        new_tmp = demo.without_jvm_admin(
            demo.snapshot_tree(pro.tmp) - tmp_before)
        new_home = sorted(demo.snapshot_tree(pro.home) - home_before)
        (pro.logdir / f"{label}.owned-new.txt").write_text(
            f"tmp: {new_tmp}\nhome: {new_home}\n", encoding="utf-8")
        test.assertEqual(new_tmp, [],
                         f"{label} left owned-TMPDIR entries: {new_tmp}\n"
                         f"log: {pro.logdir}")
        test.assertEqual(new_home, [],
                         f"{label} left owned-HOME entries: {new_home}\n"
                         f"log: {pro.logdir}")
        native_assets = sorted(
            p for p in demo.snapshot_tree(pro.tmp)
            if Path(p).name.startswith(demo.NATIVE_DIR_STEM))
        test.assertEqual(native_assets, [],
                         f"{label} left extracted native assets: "
                         f"{native_assets}\nlog: {pro.logdir}")
        test.assertEqual(list(elsewhere.iterdir()), [copied],
                         f"{label} changed the copy-only run directory\n"
                         f"log: {pro.logdir}")


def _assert_loud_refusal(test: unittest.TestCase, pro: object,
                         work: Path, tmp_before: set[str]) -> None:
    """Loud-refusal oracle for failed fresh builds (the test_06 shape):
    nonzero is asserted by the caller; here no OUT, no OUT.building, no
    jar/building/staging/scratch partials in the work dir, and no
    owned-TMPDIR scratch. Failed builds publish nothing."""
    logdir = pro.logdir
    test.assertFalse((work / "OUT.jar").exists(),
                     f"failed build left OUT\nlog: {logdir}")
    test.assertFalse((work / "OUT.jar.building").exists(),
                     f"failed build left OUT.building\nlog: {logdir}")
    leftovers = sorted(p for p in demo.snapshot_tree(work)
                       if p.endswith(".jar") or p.endswith(".building")
                       or ".staging-" in p
                       or "scratch" in p.lower() or p.startswith("tmp"))
    (logdir / "work-listing.txt").write_text(
        "\n".join(sorted(demo.snapshot_tree(work))) + "\n", encoding="utf-8")
    test.assertEqual(leftovers, [],
                     f"failed build left partials: {leftovers}\nlog: {logdir}")
    tmp_new = demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before)
    test.assertEqual(tmp_new, [],
                     f"failed build left owned-TMPDIR scratch: "
                     f"{tmp_new}\nlog: {logdir}")


class FreshHelloFixturesStructure(unittest.TestCase):
    """Pure fixture reads: no lease, no compiler, no java. Runs anywhere."""

    def test_00_fixture_sources_present_and_exact(self) -> None:
        expected = {
            "Hello.hs": 'putStrLn "Hello JVM!"',
            "HelloChanged.hs": 'putStrLn "Hello Again!"',
            "Salutation.hs": "greetAction",
            "MainWithHelper.hs": "import qualified Salutation as Hello",
            "Args.hs": "getArgs",
            "ExitCode.hs": "exitWith (ExitFailure 3)",
            "BadSyntax.hs": "main =",
            "BadImport.hs": "import NoSuchModuleHere",
            "README.md": "fixtures-fresh-hello",
        }
        for name, marker in expected.items():
            with self.subTest(fixture=name):
                text = (FIXTURES / name).read_text(encoding="utf-8")
                self.assertIn(marker, text, f"fixture {name} lost its marker")
        self.assertIn("{-# NOINLINE greetAction #-}",
                      (FIXTURES / "Salutation.hs").read_text(encoding="utf-8"))
        self.assertIn("module Main where",
                      (FIXTURES / "MainWithHelper.hs").read_text(encoding="utf-8"))
        self.assertEqual(len(HELLO_OUT), 11)
        self.assertEqual(len(CHANGED_OUT), 13)
        self.assertEqual(len(HELPER_OUT), 14)
        self.assertEqual(len(ARGS_OUT), 11)

    def test_00_acceptance_file_uses_only_the_existing_driver(self) -> None:
        source = Path(__file__).read_text(encoding="utf-8")
        for token in ("basics._prologue(", "basics._compile(",
                      "basics._run_jar(", "shutil.copy2",
                      "is_relative_to(ROOT)",
                      "test_native_no_python_pipeline",
                      "GHC_JVM_NATIVE_PLAN_LEASED"):
            with self.subTest(token=token):
                self.assertIn(token, source)
        # Discriminating structural guard: forbid the BEHAVIOR (actual
        # process-spawn call/import nodes in this file's own AST), not
        # the token. Substring matching self-matches its own literals;
        # string constants naming these callees are not nodes and pass.
        tree = ast.parse(source)
        direct: list[str] = []
        for node in ast.walk(tree):
            if isinstance(node, ast.Import):
                for alias in node.names:
                    if alias.name == "subprocess" or alias.name.startswith(
                            "subprocess."):
                        direct.append(f"import {alias.name}")
            elif isinstance(node, ast.ImportFrom):
                if (node.module or "") == "subprocess" or (
                        node.module or "").startswith("subprocess."):
                    direct.append(f"from {node.module} import ...")
            elif isinstance(node, ast.Call):
                func = node.func
                parts: list[str] = []
                while isinstance(func, ast.Attribute):
                    parts.append(func.attr)
                    func = func.value
                if isinstance(func, ast.Name):
                    parts.append(func.id)
                    dotted = ".".join(reversed(parts))
                    base = dotted.split(".", 1)[0]
                    if base == "subprocess":
                        direct.append(dotted)
                    elif dotted in ("Popen", "check_output", "check_call"):
                        direct.append(dotted)
                    elif base == "os" and (
                            dotted in ("os.system", "os.popen")
                            or dotted.startswith("os.spawn")):
                        direct.append(dotted)
        self.assertEqual(direct, [],
                         f"direct process-spawn call/import nodes: {direct}")


class FreshHelloMultiEnvelopeFixturesStructure(unittest.TestCase):
    """Pure fixture reads for the multi-envelope seam legs (08-12): no
    lease, no compiler, no java. Runs anywhere."""

    def test_00b_multi_envelope_fixtures_present_and_exact(self) -> None:
        expected = {
            "MainWithDupHelper.hs": "SalutationDup",
            "SalutationDup.hs": "module Salutation",
            "SalutationWithEntry.hs": "greetAction",
            "MainWithoutEntry.hs": "module Main where",
            "MainIncomplete.hs": "main :: IO ()",
        }
        for name, marker in expected.items():
            with self.subTest(fixture=name):
                text = (FIXTURES / name).read_text(encoding="utf-8")
                self.assertIn(marker, text, f"fixture {name} lost its marker")
        # Frontend-mismatch premise: two staged file stems headed with
        # the SAME module identity, where the second stem mismatches its
        # filename, so the GHC frontend file/module check fails BEFORE any
        # identity gate (driver duplicate-stem refusal stays covered at
        # unit level in SourceToJarCheck).
        self.assertIn("module Salutation",
                      (FIXTURES / "Salutation.hs").read_text(encoding="utf-8"))
        self.assertIn("module Salutation",
                      (FIXTURES / "SalutationDup.hs").read_text(encoding="utf-8"))
        self.assertIn("import qualified Salutation as Hello",
                      (FIXTURES / "MainWithDupHelper.hs").read_text(encoding="utf-8"))
        # Valid-helper premise: the helper carries the NOINLINE action
        # plus an ORDINARY unexported main (its export list names only
        # greetAction), which is NOT the compiler :Main.main root, so the
        # product must accept it.
        with_entry = (FIXTURES / "SalutationWithEntry.hs").read_text(encoding="utf-8")
        self.assertIn("{-# NOINLINE greetAction #-}", with_entry)
        self.assertIn("module Salutation (greetAction)", with_entry)
        self.assertIn("\nmain = ", with_entry)
        # Missing-entry premise: a `module Main` with no entry binding.
        without_entry = (FIXTURES / "MainWithoutEntry.hs").read_text(encoding="utf-8")
        self.assertIn("module Main where", without_entry)
        self.assertNotIn("main ::", without_entry)
        self.assertNotIn("main =", without_entry)
        # Incomplete-module premise: the entry type without its binding.
        incomplete = (FIXTURES / "MainIncomplete.hs").read_text(encoding="utf-8")
        self.assertIn("main :: IO ()", incomplete)
        self.assertNotIn("putStrLn", incomplete)
        # Missing-helper premise (existing fixture, read-only): the
        # importing Main names Salutation, which leg 12 stages without.
        self.assertIn("import qualified Salutation as Hello",
                      (FIXTURES / "MainWithHelper.hs").read_text(encoding="utf-8"))


class NativeFreshHelloAcceptance(unittest.TestCase):
    maxDiff = 4096

    def test_hierarchical_local_module(self) -> None:
        """Compile a fresh source tree with an ordinary Foo/Bar.hs module."""
        pro = basics._prologue(self, "fresh-hierarchical")
        logdir = pro.logdir
        work = _stage(self, demo.fresh_work(self, "fresh-hierarchical-"),
                      {"HierarchicalMain.hs": "Main.hs",
                       "HierarchicalBar.hs": "Foo/Bar.hs"})
        elsewhere = demo.fresh_work(self, "fresh-hierarchical-run-")
        copied = elsewhere / "Main.jar"
        commands = {
            "compile": [str(pro.cli), "Main.hs"],
            "run-1": [str(pro.java), "-jar", str(copied)],
            "run-2": [str(pro.java), "-jar", str(copied)],
        }
        bindings = basics._record_inputs(
            self, logdir,
            files=_fixture_files(pro, "HierarchicalMain.hs", "HierarchicalBar.hs"),
            commands=commands)
        cpl = basics._compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        basics._place_only_jar(self, pro, work / "Main.jar", copied)
        _assert_exact_runs(self, pro, elsewhere, copied, b"Hello nested!\n", "run")
        basics._assert_file_bindings(self, bindings)

    def test_01_fresh_hello_fixture_exact(self) -> None:
        """Staged Hello fixture -> installed compile -> ONLY the built
        program copied elsewhere -> two clean-env launches of that same
        copied jar, each exact 11 B stdout, empty stderr, rc 0, clean."""
        pro = basics._prologue(self, "fresh-hello")
        logdir = pro.logdir
        work = _stage(self, demo.fresh_work(self, "fresh-hello-"),
                      {"Hello.hs": "Main.hs"})
        elsewhere = demo.fresh_work(self, "fresh-hello-run-")
        copied = elsewhere / "Main.jar"
        commands = {
            "compile": [str(pro.cli), "Main.hs"],
            "run-1": [str(pro.java), "-jar", str(copied)],
            "run-2": [str(pro.java), "-jar", str(copied)],
        }
        bindings = basics._record_inputs(
            self, logdir, files=_fixture_files(pro, "Hello.hs"),
            commands=commands)
        cpl = basics._compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(), f"Main.jar missing after rc 0\nlog: {logdir}")
        basics._place_only_jar(self, pro, jar, copied)
        _assert_exact_runs(self, pro, elsewhere, copied, HELLO_OUT, "run")
        basics._assert_file_bindings(self, bindings)

    def test_02_changed_greeting_fixture_rerun_output(self) -> None:
        """Changed-greeting rebuild: the NEW program is RUN and its
        changed RUN OUTPUT bytes are asserted (not just artifact bytes)."""
        pro = basics._prologue(self, "fresh-re")
        logdir = pro.logdir
        work = _stage(self, demo.fresh_work(self, "fresh-re-"),
                      {"Hello.hs": "Main.hs"})
        elsewhere1 = demo.fresh_work(self, "fresh-re-run1-")
        elsewhere2 = demo.fresh_work(self, "fresh-re-run2-")
        copied1 = elsewhere1 / "Main.jar"
        copied2 = elsewhere2 / "Main.jar"
        commands = {
            "compile-1": [str(pro.cli), "Main.hs"],
            "run-1": [str(pro.java), "-jar", str(copied1)],
            "compile-2": [str(pro.cli), "Main.hs"],
            "run-2": [str(pro.java), "-jar", str(copied2)],
        }
        bindings = basics._record_inputs(
            self, logdir, files=_fixture_files(pro, "Hello.hs", "HelloChanged.hs"),
            commands=commands)
        c1 = basics._compile(self, pro, "compile-1", commands["compile-1"], work)
        demo.retain_build(logdir, "compile-1", work / "Main.hs", work / "Main.jar")
        self.assertEqual(c1.returncode, 0,
                         f"compile-1 rc={c1.returncode}\nlog: {logdir}")
        jar1 = (work / "Main.jar").read_bytes()
        basics._place_only_jar(self, pro, work / "Main.jar", copied1)
        run1 = basics._run_jar(self, pro, "run-1", commands["run-1"], elsewhere1)
        self.assertEqual((run1.returncode, run1.stdout, run1.stderr),
                         (0, HELLO_OUT, b""), f"run-1\nlog: {logdir}")
        shutil.copy2(FIXTURES / "HelloChanged.hs", work / "Main.hs")
        c2 = basics._compile(self, pro, "compile-2", commands["compile-2"], work)
        demo.retain_build(logdir, "compile-2", work / "Main.hs", work / "Main.jar")
        self.assertEqual(c2.returncode, 0,
                         f"compile-2 rc={c2.returncode}\nlog: {logdir}")
        jar2 = (work / "Main.jar").read_bytes()
        self.assertNotEqual(jar2, jar1, "rebuild did not replace the artifact")
        basics._place_only_jar(self, pro, work / "Main.jar", copied2)
        run2 = basics._run_jar(self, pro, "run-2", commands["run-2"], elsewhere2)
        self.assertEqual((run2.returncode, run2.stdout, run2.stderr),
                         (0, CHANGED_OUT, b""), f"run-2\nlog: {logdir}")
        basics._assert_file_bindings(self, bindings)

    def test_03_renamed_helper_noinline_action(self) -> None:
        """Staged helper module used through a renamed qualifier; the
        executed helper action carries NOINLINE. Exact run output."""
        pro = basics._prologue(self, "fresh-helper")
        logdir = pro.logdir
        work = _stage(self, demo.fresh_work(self, "fresh-helper-"),
                      {"Salutation.hs": "Salutation.hs",
                       "MainWithHelper.hs": "Main.hs"})
        elsewhere = demo.fresh_work(self, "fresh-helper-run-")
        copied = elsewhere / "Main.jar"
        commands = {
            "compile": [str(pro.cli), "Main.hs"],
            "run-1": [str(pro.java), "-jar", str(copied)],
            "run-2": [str(pro.java), "-jar", str(copied)],
        }
        bindings = basics._record_inputs(
            self, logdir,
            files=_fixture_files(pro, "Salutation.hs", "MainWithHelper.hs"),
            commands=commands)
        cpl = basics._compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        basics._place_only_jar(self, pro, work / "Main.jar", copied)
        _assert_exact_runs(self, pro, elsewhere, copied, HELPER_OUT, "run")
        basics._assert_file_bindings(self, bindings)

    def test_04_args_fixture_exact(self) -> None:
        """Staged args fixture run with argv: exact per-arg line output."""
        pro = basics._prologue(self, "fresh-args")
        logdir = pro.logdir
        work = _stage(self, demo.fresh_work(self, "fresh-args-"),
                      {"Args.hs": "Main.hs"})
        elsewhere = demo.fresh_work(self, "fresh-args-run-")
        copied = elsewhere / "Main.jar"
        commands = {
            "compile": [str(pro.cli), "Main.hs"],
            "run-1": [str(pro.java), "-jar", str(copied),
                      *ARGS_ARGV],
            "run-2": [str(pro.java), "-jar", str(copied),
                      *ARGS_ARGV],
        }
        bindings = basics._record_inputs(
            self, logdir, files=_fixture_files(pro, "Args.hs"),
            commands=commands)
        cpl = basics._compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        basics._place_only_jar(self, pro, work / "Main.jar", copied)
        _assert_exact_runs(self, pro, elsewhere, copied, ARGS_OUT, "run",
                           extra_argv=ARGS_ARGV)
        basics._assert_file_bindings(self, bindings)

    def test_05_exit_code_fixture(self) -> None:
        """Staged exit fixture: rc 3 with empty stdout and empty stderr,
        and no owned-TMPDIR/HOME residue after the launch."""
        pro = basics._prologue(self, "fresh-exit")
        logdir = pro.logdir
        work = _stage(self, demo.fresh_work(self, "fresh-exit-"),
                      {"ExitCode.hs": "Main.hs"})
        elsewhere = demo.fresh_work(self, "fresh-exit-run-")
        copied = elsewhere / "Main.jar"
        commands = {
            "compile": [str(pro.cli), "Main.hs"],
            "run": [str(pro.java), "-jar", str(copied)],
        }
        bindings = basics._record_inputs(
            self, logdir, files=_fixture_files(pro, "ExitCode.hs"),
            commands=commands)
        cpl = basics._compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        basics._place_only_jar(self, pro, work / "Main.jar", copied)
        tmp_before = demo.snapshot_tree(pro.tmp)
        home_before = demo.snapshot_tree(pro.home)
        run = basics._run_jar(self, pro, "run", commands["run"], elsewhere)
        self.assertEqual(run.returncode, EXIT_RC,
                         f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, b"",
                         f"run stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"",
                         f"run stderr={run.stderr!r}\nlog: {logdir}")
        new_tmp = demo.without_jvm_admin(
            demo.snapshot_tree(pro.tmp) - tmp_before)
        new_home = sorted(demo.snapshot_tree(pro.home) - home_before)
        self.assertEqual(new_tmp, [],
                         f"run left owned-TMPDIR entries: {new_tmp}\n"
                         f"log: {logdir}")
        self.assertEqual(new_home, [],
                         f"run left owned-HOME entries: {new_home}\n"
                         f"log: {logdir}")
        self.assertEqual(list(elsewhere.iterdir()), [copied],
                         f"run changed the copy-only run directory\n"
                         f"log: {logdir}")
        basics._assert_file_bindings(self, bindings)

    def test_06_failed_fresh_fixture_leaves_no_jar(self) -> None:
        """Failed fresh build (syntax shape, with `-o OUT`) leaves no OUT,
        no OUT.building, no `*.staging-*` dir, no jar/building partials,
        and no owned-TMPDIR scratch."""
        pro = basics._prologue(self, "fresh-part")
        logdir = pro.logdir
        work = _stage(self, demo.fresh_work(self, "fresh-part-"),
                      {"BadSyntax.hs": "Main.hs"})
        commands = {"compile": [str(pro.cli), "-o", "OUT.jar", "Main.hs"]}
        bindings = basics._record_inputs(
            self, logdir, files=_fixture_files(pro, "BadSyntax.hs"),
            commands=commands)
        tmp_before = demo.snapshot_tree(pro.tmp)
        cpl = basics._compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "OUT.jar")
        self.assertNotEqual(cpl.returncode, 0, "bad source must fail")
        self.assertFalse((work / "OUT.jar").exists(),
                         f"failed build left OUT\nlog: {logdir}")
        self.assertFalse((work / "OUT.jar.building").exists(),
                         f"failed build left OUT.building\nlog: {logdir}")
        leftovers = sorted(p for p in demo.snapshot_tree(work)
                           if p.endswith(".jar") or p.endswith(".building")
                           or ".staging-" in p
                           or "scratch" in p.lower() or p.startswith("tmp"))
        (logdir / "work-listing.txt").write_text(
            "\n".join(sorted(demo.snapshot_tree(work))) + "\n", encoding="utf-8")
        self.assertEqual(leftovers, [],
                         f"failed build left partials: {leftovers}\nlog: {logdir}")
        tmp_new = demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before)
        self.assertEqual(tmp_new, [],
                         f"failed build left owned-TMPDIR scratch: "
                         f"{tmp_new}\nlog: {logdir}")
        basics._assert_file_bindings(self, bindings)

    def test_07_failed_rebuild_fixture_preserves_artifact(self) -> None:
        """Failed rebuild (missing-import shape) preserves the previous
        successful artifact bytes, and the preserved program still runs."""
        pro = basics._prologue(self, "fresh-neg")
        logdir = pro.logdir
        work = _stage(self, demo.fresh_work(self, "fresh-neg-"),
                      {"Hello.hs": "Main.hs"})
        elsewhere = demo.fresh_work(self, "fresh-neg-run-")
        copied = elsewhere / "Main.jar"
        commands = {
            "compile-ok": [str(pro.cli), "Main.hs"],
            "compile-bad": [str(pro.cli), "Main.hs"],
            "run-preserved": [str(pro.java), "-jar", str(copied)],
        }
        bindings = basics._record_inputs(
            self, logdir,
            files=_fixture_files(pro, "Hello.hs", "BadImport.hs"),
            commands=commands)
        ok = basics._compile(self, pro, "compile-ok", commands["compile-ok"], work)
        demo.retain_build(logdir, "compile-ok", work / "Main.hs", work / "Main.jar")
        self.assertEqual(ok.returncode, 0,
                         f"compile-ok rc={ok.returncode}\nlog: {logdir}")
        good = (work / "Main.jar").read_bytes()
        basics._place_only_jar(self, pro, work / "Main.jar", copied)
        shutil.copy2(FIXTURES / "BadImport.hs", work / "Main.hs")
        bad = basics._compile(self, pro, "compile-bad", commands["compile-bad"],
                              work)
        demo.retain_build(logdir, "compile-bad", work / "Main.hs",
                          work / "Main.jar")
        self.assertNotEqual(bad.returncode, 0, "bad source must fail")
        self.assertEqual((work / "Main.jar").read_bytes(), good,
                         "failed rebuild clobbered the previous artifact\n"
                         f"log: {logdir}")
        run = basics._run_jar(self, pro, "run-preserved",
                              commands["run-preserved"], elsewhere)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, HELLO_OUT, b""), f"log: {logdir}")
        basics._assert_file_bindings(self, bindings)

    def test_08_frontend_file_module_mismatch_refused(self) -> None:
        """Frontend file/module mismatch: staged SalutationDup.hs declares
        `module Salutation`, mismatching its filename, so the GHC frontend
        file/module check fails BEFORE any identity gate. The refusal
        asserts that mismatch diagnostic discriminatingly (generic nonzero
        is not identity-gate proof): the output names the offending stem
        with the file/module mismatch wording and never the identity-gate
        wording. Driver duplicate-stem refusal is covered at unit level
        (SourceToJarCheck envelope legs: duplicate identities across docs
        refuse)."""
        pro = basics._prologue(self, "fresh-dupe")
        logdir = pro.logdir
        work = _stage(self, demo.fresh_work(self, "fresh-dupe-"),
                      {"MainWithDupHelper.hs": "Main.hs",
                       "Salutation.hs": "Salutation.hs",
                       "SalutationDup.hs": "SalutationDup.hs"})
        commands = {"compile": [str(pro.cli), "-o", "OUT.jar", "Main.hs"]}
        bindings = basics._record_inputs(
            self, logdir,
            files=_fixture_files(pro, "MainWithDupHelper.hs",
                                 "Salutation.hs", "SalutationDup.hs"),
            commands=commands)
        tmp_before = demo.snapshot_tree(pro.tmp)
        cpl = basics._compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "OUT.jar")
        self.assertNotEqual(cpl.returncode, 0,
                            "file/module mismatch must fail")
        diag = ((cpl.stdout or b"") + (cpl.stderr or b"")).decode(
            "utf-8", errors="replace")
        self.assertIn("SalutationDup", diag,
                      "diagnostic must name the offending stem\n"
                      f"log: {logdir}")
        self.assertIn("does not match module name", diag.lower(),
                      "diagnostic must be the frontend file/module check\n"
                      f"log: {logdir}")
        self.assertNotIn("duplicate", diag.lower(),
                         "mismatch must fail at the frontend check, before "
                         f"any identity gate\nlog: {logdir}")
        _assert_loud_refusal(self, pro, work, tmp_before)
        basics._assert_file_bindings(self, bindings)

    def test_09_helper_with_ordinary_main_accepted(self) -> None:
        """Helper WITH an ordinary unexported main (NOT the compiler
        :Main.main root): the product must ACCEPT it. Mirrors the
        renamed-helper leg: exact run output, empty stderr, rc 0."""
        pro = basics._prologue(self, "fresh-entryok")
        logdir = pro.logdir
        work = _stage(self, demo.fresh_work(self, "fresh-entryok-"),
                      {"MainWithHelper.hs": "Main.hs",
                       "SalutationWithEntry.hs": "Salutation.hs"})
        elsewhere = demo.fresh_work(self, "fresh-entryok-run-")
        copied = elsewhere / "Main.jar"
        commands = {
            "compile": [str(pro.cli), "Main.hs"],
            "run-1": [str(pro.java), "-jar", str(copied)],
            "run-2": [str(pro.java), "-jar", str(copied)],
        }
        bindings = basics._record_inputs(
            self, logdir,
            files=_fixture_files(pro, "MainWithHelper.hs",
                                 "SalutationWithEntry.hs"),
            commands=commands)
        cpl = basics._compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        basics._place_only_jar(self, pro, work / "Main.jar", copied)
        _assert_exact_runs(self, pro, elsewhere, copied, HELPER_OUT, "run")
        basics._assert_file_bindings(self, bindings)

    def test_10_entry_doc_without_entry_refused(self) -> None:
        """Entry doc without entry (`module Main` with no entry point):
        loud refusal (missing entry), no publish."""
        pro = basics._prologue(self, "fresh-noentry")
        logdir = pro.logdir
        work = _stage(self, demo.fresh_work(self, "fresh-noentry-"),
                      {"MainWithoutEntry.hs": "Main.hs"})
        commands = {"compile": [str(pro.cli), "-o", "OUT.jar", "Main.hs"]}
        bindings = basics._record_inputs(
            self, logdir, files=_fixture_files(pro, "MainWithoutEntry.hs"),
            commands=commands)
        tmp_before = demo.snapshot_tree(pro.tmp)
        cpl = basics._compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "OUT.jar")
        self.assertNotEqual(cpl.returncode, 0,
                            "entry doc without entry must fail")
        _assert_loud_refusal(self, pro, work, tmp_before)
        basics._assert_file_bindings(self, bindings)

    def test_11_incomplete_module_refused(self) -> None:
        """Incomplete module (entry type without its binding): loud
        refusal, no publish."""
        pro = basics._prologue(self, "fresh-incompl")
        logdir = pro.logdir
        work = _stage(self, demo.fresh_work(self, "fresh-incompl-"),
                      {"MainIncomplete.hs": "Main.hs"})
        commands = {"compile": [str(pro.cli), "-o", "OUT.jar", "Main.hs"]}
        bindings = basics._record_inputs(
            self, logdir, files=_fixture_files(pro, "MainIncomplete.hs"),
            commands=commands)
        tmp_before = demo.snapshot_tree(pro.tmp)
        cpl = basics._compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "OUT.jar")
        self.assertNotEqual(cpl.returncode, 0,
                            "incomplete module must fail")
        _assert_loud_refusal(self, pro, work, tmp_before)
        basics._assert_file_bindings(self, bindings)

    def test_12_missing_helper_source_refused(self) -> None:
        """Missing helper source (importing Main staged alone, no
        Salutation.hs sibling): loud refusal, no publish."""
        pro = basics._prologue(self, "fresh-nohelper")
        logdir = pro.logdir
        work = _stage(self, demo.fresh_work(self, "fresh-nohelper-"),
                      {"MainWithHelper.hs": "Main.hs"})
        commands = {"compile": [str(pro.cli), "-o", "OUT.jar", "Main.hs"]}
        bindings = basics._record_inputs(
            self, logdir, files=_fixture_files(pro, "MainWithHelper.hs"),
            commands=commands)
        tmp_before = demo.snapshot_tree(pro.tmp)
        cpl = basics._compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "OUT.jar")
        self.assertNotEqual(cpl.returncode, 0,
                            "missing helper source must fail")
        _assert_loud_refusal(self, pro, work, tmp_before)
        basics._assert_file_bindings(self, bindings)

    def test_13_missing_helper_diagnostic_names_module(self) -> None:
        """Missing-helper diagnostic evidence: the leg-12 staging
        shape (importing Main staged alone) must LOUDLY name the
        missing `Salutation` module on the combined compile
        stdout+stderr, not merely exit nonzero. Atomicity reuses
        the test_06 loud-refusal oracle."""
        pro = basics._prologue(self, "fresh-nohelper-diag")
        logdir = pro.logdir
        work = _stage(self, demo.fresh_work(self, "fresh-nohelper-diag-"),
                      {"MainWithHelper.hs": "Main.hs"})
        commands = {"compile": [str(pro.cli), "-o", "OUT.jar", "Main.hs"]}
        bindings = basics._record_inputs(
            self, logdir, files=_fixture_files(pro, "MainWithHelper.hs"),
            commands=commands)
        tmp_before = demo.snapshot_tree(pro.tmp)
        cpl = basics._compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "OUT.jar")
        self.assertNotEqual(cpl.returncode, 0,
                            "missing helper source must fail")
        diag = ((cpl.stdout or b"") + (cpl.stderr or b"")).decode(
            "utf-8", errors="replace")
        self.assertTrue(diag.strip(),
                        "refusal must be loud: empty compile output\n"
                        f"log: {logdir}")
        self.assertIn("salutation", diag.lower(),
                      "diagnostic must name the missing helper module\n"
                      f"log: {logdir}")
        _assert_loud_refusal(self, pro, work, tmp_before)
        basics._assert_file_bindings(self, bindings)


if __name__ == "__main__":
    unittest.main()
