# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Actual installed native CLI help, version, and usage refusals.

Maintained selection (actual invocation requires the admitted controller):
  python3 -B -m unittest test_native_installed_cli_options.NativeInstalledCliOptions -v

Every leg invokes the selected installed native executable through the same
caller-bound compiler profile and bounded capture helper as the installed-CLI
compile tests. No source compilation or Java program run is part of these
options legs. Help/version must identify the installed target/profile and Java
25; unsupported and incomplete options must fail before creating artifacts.
"""
from __future__ import annotations

import ast
import importlib.util
import re
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location(
    "helpers_for_native_installed_cli_options",
    ROOT / "tests/e2e/test_native_installed_cli_basics.py")
assert SPEC is not None and SPEC.loader is not None
basics = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = basics
SPEC.loader.exec_module(basics)
common, demo = basics.common, basics.demo

OPTION_TIMEOUT = 60
UNKNOWN_FLAG = "--definitely-unsupported-option"
MISSING_VALUE_ARGS = ("-o",)


def _usage(prog: str) -> bytes:
    return (
        f"usage: {prog} [SRC] [-o OUT] [-O0|-O1|-O2] [-v0] [--home H] [--schema S]"
        " [-dcore-lint] [-dstg-lint] [-dcmm-lint]"
        " [--supervisor SV] [--sha256sum E]"
        " [--timeout S] [--cpu S] [--max-jstg-bytes N] [--prune]"
        " [--native-plan-pair] [--timings] [--save-main-jstg DIR]"
        " [--boot-java-deadline-ms N --boot-java-heap FLAG --boot-java-path PATH]"
        " [--help] [--version]\n"
        "  exactly one source file is required; OUT defaults to\n"
        "  <Base>.jar beside the working directory; home, schema,\n"
        "  supervisor, and sha256sum default to the installed layout\n"
        "  and its tool records (flags override).\n"
        "  Early demo: --prune enables experimental metadata pruning.\n"
        "  --native-plan-pair is an experimental opt-in for two return-only methods; default off, incompatible with --prune.\n"
        "  -v0 suppresses routine progress; diagnostics and explicit --timings remain.\n"
        "  Lint options run pinned GHC checks; Cmm lint checks oracle-native Cmm, not JVM code.\n"
        "  Per-stage diagnostic cap: 1 MiB; --timings writes phase observations to stderr.\n"
        "  --save-main-jstg DIR is default-off diagnostics: DIR must be absolute and\n"
        "  fresh (any preexisting object refuses); DIR/Main.jstg.json carries the\n"
        "  exact validated Main document supplied to emission and DIR/receipt.json\n"
        "  attests assembly only. Absent, behavior and streams are unchanged.\n"
        "  --max-jstg-bytes N bounds fresh JSTG/schema/index reads (default\n"
        "  1048576); qualified boot documents use the fixed 16 MiB owner cap,\n"
        "  independent of this flag (12.4 MB corpus documents need it).\n"
        "  --boot-java-* is default-off and all-or-nothing: with all three flags,\n"
        "  installed boot documents validate through supervised Java before\n"
        "  compilation (CURRENT INTERMEDIATE, UNRUN); absent, the bound native\n"
        "  gate validates them instead (validated or refused, never silent).\n"
        "  (A candidate automatic profile exists UNWIRED in the library and is\n"
        "  NOT active: no constants are claimed as installed-profile facts.)\n"
    ).encode("utf-8")


def _run_option(test: unittest.TestCase, pro, label: str,
                argv: list[str], cwd: Path):
    """Use the established caller-bound native CLI child boundary."""
    return common._run_compiler(test, pro.logdir, label, argv, cwd,
                                OPTION_TIMEOUT, pro.env, pro.profile)


def _record(test: unittest.TestCase, pro, commands: dict[str, list[str]]):
    files = basics._stable_files(pro)
    files.update(pinned_ghc=basics.PINNED_GHC, test=Path(__file__))
    return basics._record_inputs(test, pro.logdir, files=files,
                                 commands=commands)


def _assert_no_artifacts(test: unittest.TestCase, work: Path,
                         tmp: Path, home: Path, before_tmp: set[str],
                         before_home: set[str], logdir: Path) -> None:
    test.assertEqual(sorted(path.name for path in work.iterdir()), [],
                     f"options invocation created work files; log: {logdir}")
    new_tmp = demo.without_jvm_admin(demo.snapshot_tree(tmp) - before_tmp)
    test.assertEqual(new_tmp, [],
                     f"options invocation left TMPDIR entries {new_tmp}; log: {logdir}")
    new_home = sorted(demo.snapshot_tree(home) - before_home)
    test.assertEqual(new_home, [],
                     f"options invocation left HOME entries {new_home}; log: {logdir}")


class NativeInstalledCliOptions(unittest.TestCase):
    maxDiff = 4096

    def _invoke(self, label: str, args: tuple[str, ...], *, help_mode=False):
        pro = basics._prologue(self, f"options-{label}-")
        logdir = pro.logdir
        work = demo.fresh_work(self, f"native-cli-options-{label}-")
        argv = [str(pro.cli), *args]
        commands = {label: argv}
        bindings = _record(self, pro, commands)
        before_tmp = demo.snapshot_tree(pro.tmp)
        before_home = demo.snapshot_tree(pro.home)
        result = _run_option(self, pro, label, argv, work)
        self.assertEqual(result.returncode, 0 if help_mode else 2,
                         f"{label} rc={result.returncode}; log: {logdir}")
        _assert_no_artifacts(self, work, pro.tmp, pro.home, before_tmp,
                             before_home, logdir)
        basics._assert_file_bindings(self, bindings)
        return pro, result

    def test_help_is_installed_cli_usage(self) -> None:
        pro, result = self._invoke("help", ("--help",), help_mode=True)
        self.assertTrue(result.stdout.startswith(b"usage: "),
                        f"help stdout={result.stdout!r}; log: {pro.logdir}")
        self.assertEqual(result.stdout, _usage(pro.cli.name))
        self.assertEqual(result.stderr, b"")

    def test_version_reports_actual_native_target_profile_and_java(self) -> None:
        pro, result = self._invoke("version", ("--version",), help_mode=True)
        self.assertEqual(result.stderr, b"")
        self.assertEqual(result.stdout.count(b"\n"), 1,
                         f"version must be one line: {result.stdout!r}")
        line = result.stdout.decode("utf-8", errors="strict").rstrip("\n")
        self.assertTrue(line.startswith(pro.cli.name + " "), line)
        self.assertRegex(line, r"\b0\.1\.0-prototype\b")
        self.assertRegex(line, r"\(target jvm-unknown-java25, profile: pinned GHC 9\.14 \+ Temurin 25;")
        self.assertIn("driver: native Haskell, Java codegen intermediate)", line)

    def test_unknown_option_refuses_before_writing(self) -> None:
        pro, result = self._invoke("unknown", (UNKNOWN_FLAG,))
        self.assertEqual(result.stdout, b"")
        self.assertEqual(result.stderr,
                         f"unknown or incomplete flag: {UNKNOWN_FLAG}\n".encode()
                         + _usage(pro.cli.name),
            f"unknown-option stderr={result.stderr!r}; log: {pro.logdir}")

    def test_missing_output_value_refuses_before_writing(self) -> None:
        pro, result = self._invoke("missing-output", MISSING_VALUE_ARGS)
        self.assertEqual(result.stdout, b"")
        self.assertEqual(result.stderr,
                         b"missing value for -o\n" + _usage(pro.cli.name),
                        f"missing-value stderr={result.stderr!r}; log: {pro.logdir}")


class InstalledOptionsRouteControls(unittest.TestCase):
    """Pure source controls: no mocked CLI result can stand in for acceptance."""

    def test_all_option_legs_use_the_shared_installed_child_boundary(self) -> None:
        tree = ast.parse(Path(__file__).read_text(encoding="utf-8"))
        calls = [node for node in ast.walk(tree) if isinstance(node, ast.Call)]
        routed = [node for node in calls
                  if isinstance(node.func, ast.Attribute)
                  and node.func.attr == "_run_compiler"]
        self.assertEqual(len(routed), 1)
        source = Path(__file__).read_text(encoding="utf-8")
        run_fn = next(node for node in tree.body
                      if isinstance(node, ast.FunctionDef)
                      and node.name == "_run_option")
        segment = ast.get_source_segment(source, run_fn) or ""
        self.assertIn("common._run_compiler", segment)
        self.assertIn("OPTION_TIMEOUT", segment)
        self.assertIn("pro.profile", segment)
        imports = {alias.name for node in ast.walk(tree)
                   if isinstance(node, ast.Import) for alias in node.names}
        self.assertNotIn("subprocess", imports)

    def test_refusal_selectors_cover_unknown_and_missing_value(self) -> None:
        self.assertTrue(UNKNOWN_FLAG.startswith("--"))
        self.assertEqual(MISSING_VALUE_ARGS, ("-o",))
        self.assertEqual(OPTION_TIMEOUT, 60)


if __name__ == "__main__":
    unittest.main(verbosity=2)
