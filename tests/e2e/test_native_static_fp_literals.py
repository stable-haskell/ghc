# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Installed-native static Float#/Double# literal source-to-JAR checks.

Each leg compiles the original committed boxed-literal source with fresh
native GHC and the normal installed native CLI, then launches only a copied
standalone JAR. The output is checked against the independent exact ``1.5\n``
golden and against fresh native output. Runtime legs require the existing
native-plan lease; no cached program or guessed generated binding is used.
"""
from __future__ import annotations

import importlib.util
import json
import sys
import traceback
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


basics = _load("installed_cli_basics_for_static_fp_literals",
               ROOT / "tests/e2e/test_native_installed_cli_basics.py")
native_tools = _load("native_reference_tools_for_static_fp_literals",
                     ROOT / "tests/e2e/native_reference_tools.py")
common = basics.common
demo = basics.demo
_sha = basics._sha

EXPECTED_STDOUT = b"1.5\n"
CASES = {
    "float": {
        "fixture": ROOT / "native-hs/plan/fixtures/plan-model/static-float/Main.hs",
        "sha256": "a96c45bfb15c5824b07dabca8e6bef051fbab024cf8a7628ec845bcb7de13e4c",
        "literal": b"F# 1.5#",
        "native_label": "Float#",
    },
    "double": {
        "fixture": ROOT / "native-hs/plan/fixtures/plan-model/static-double/Main.hs",
        "sha256": "f76b44d18254b55ef4a4ba0ce2c1990ad3b60e1ff76654a3955e4b1837afd083",
        "literal": b"D# 1.5##",
        "native_label": "Double#",
    },
}
COMPILE_TIMEOUT = common.COMPILE_TIMEOUT


def _validate_source_bytes(test: unittest.TestCase, case: str, source: bytes) -> bytes:
    spec = CASES[case]
    test.assertEqual(_sha(source), spec["sha256"],
                     f"original {spec['native_label']} fixture changed")
    test.assertIn(spec["literal"], source,
                  f"fixture no longer contains its boxed {spec['native_label']} literal")
    return source


def _fixture_source(test: unittest.TestCase, case: str) -> bytes:
    path = CASES[case]["fixture"]
    test.assertTrue(path.is_file(), f"missing original static FP fixture; no substitute: {path}")
    return _validate_source_bytes(test, case, path.read_bytes())


def _run_case(test: unittest.TestCase, case: str) -> None:
    spec = CASES[case]
    fixture = spec["fixture"]
    source = _fixture_source(test, case)
    pro = basics._prologue(test, f"static-fp-{case}")
    log = pro.logdir

    native_work = demo.fresh_work(test, f"static-fp-{case}-native-")
    installed_work = demo.fresh_work(test, f"static-fp-{case}-installed-")
    copy_work = demo.fresh_work(test, f"static-fp-{case}-copy-")
    native_tmp = demo.fresh_work(test, f"static-fp-{case}-native-tmp-")
    native_home = demo.fresh_work(test, f"static-fp-{case}-native-home-")
    native_source = native_work / "Main.hs"
    installed_source = installed_work / "Main.hs"
    native_source.write_bytes(source)
    installed_source.write_bytes(source)
    test.assertEqual(native_source.read_bytes(), installed_source.read_bytes())

    native_bin = native_work / f"static-fp-{case}-native"
    jar = installed_work / f"static-fp-{case}.jar"
    copied = copy_work / jar.name
    native_env = basics._sealed_env(test, native_tmp, native_home)
    native_profile = log / "native-reference-tools.sb"
    native_tools.build_profile(
        pro.profile, native_profile, ghc=basics.PINNED_GHC,
        expected_ghc_sha256=basics.PINNED_GHC_SHA256)

    native_compile_argv = [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS",
                           "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)]
    native_run_argv = [str(native_bin), "+RTS", "-M384m", "-RTS"]
    installed_compile_argv = [str(pro.cli), "+RTS", "-M384m", "-RTS", "-O1",
                              "Main.hs", "-o", str(jar)]
    jar_run_argv = [str(pro.java), "-Xmx1g", "-XX:ActiveProcessorCount=4",
                    "-jar", str(copied)]
    files = basics._stable_files(pro)
    files.update({
        "test": Path(__file__),
        "fixture_source": fixture,
        "native_source": native_source,
        "installed_source": installed_source,
        "native_ghc": basics.PINNED_GHC,
        "native_oracle_helper": Path(common.__file__),
        "installed_cli_basics_helper": Path(basics.__file__),
        "native_reference_tools_helper": Path(native_tools.__file__),
        "native_reference_profile": native_profile,
    })
    commands = {
        "native_compile": native_compile_argv,
        "native_run": native_run_argv,
        "installed_compile": installed_compile_argv,
        "copied_jar_run": jar_run_argv,
    }
    bindings = basics._record_inputs(test, log, files=files, commands=commands)
    test.addCleanup(basics._assert_file_bindings, test, bindings)

    # Run the known supported native oracle route first. If it is unavailable,
    # retain its child records and continue the installed golden check below;
    # the leg will still fail as non-differential qualification.
    native_stdout: bytes | None = None
    native_problem: str | None = None
    native_problem_stage: str | None = None
    native_exception: str | None = None
    try:
        native_compile = common._run_compiler(
            test, log, "native-compile", native_compile_argv, native_work,
            COMPILE_TIMEOUT, native_env, native_profile)
    except Exception as exc:
        native_problem_stage = "native-compile-helper"
        native_problem = f"{type(exc).__name__}: {exc}"
        native_exception = traceback.format_exc()
    else:
        if native_compile.returncode != 0:
            native_problem_stage = "native-compile-result"
            native_problem = f"fresh native GHC compile returned {native_compile.returncode}"
        else:
            try:
                native = common._run_native_oracle(
                    test, log, native_run_argv, native_bin, native_home)
            except Exception as exc:
                native_problem_stage = "native-run-helper"
                native_problem = f"{type(exc).__name__}: {exc}"
                native_exception = traceback.format_exc()
            else:
                native_stdout = native.stdout
                if native.ended is not None:
                    native_problem_stage = "native-run-result"
                    native_problem = f"native GHC oracle ended: {native.ended}"
                elif native.status != 0:
                    native_problem_stage = "native-run-result"
                    native_problem = f"native GHC oracle returned {native.status}"
                elif native.stderr:
                    native_problem_stage = "native-run-result"
                    native_problem = f"native GHC oracle stderr was not empty: {native.stderr!r}"
                elif native_stdout != EXPECTED_STDOUT:
                    native_problem_stage = "native-run-result"
                    native_problem = f"native GHC output differs from independent golden: {native_stdout!r}"
    demo.retain_build(log, "native-compile", native_source, native_bin)

    if native_exception is not None:
        (log / "native-oracle-exception.txt").write_text(
            f"stage={native_problem_stage}\n{native_exception}", encoding="utf-8")

    installed_compile = basics._compile(
        test, pro, "installed-compile", installed_compile_argv, installed_work)
    demo.retain_build(log, "installed-compile", installed_source, jar)
    test.assertEqual(installed_compile.returncode, 0,
                     f"fresh installed static-{case} compile failed; log: {log}")
    test.assertTrue(jar.is_file(), f"fresh installed static-{case} JAR is missing; log: {log}")
    basics._place_only_jar(test, pro, jar, copied)
    jar_sha256 = _sha(jar.read_bytes())

    tmp_before = demo.snapshot_tree(pro.tmp)
    home_before = demo.snapshot_tree(pro.home)
    run = basics._run_jar(test, pro, "copied-jar-run", jar_run_argv, copy_work)
    test.assertEqual(run.returncode, 0, f"copied static-{case} JAR failed; log: {log}")
    test.assertEqual(run.stdout, EXPECTED_STDOUT,
                     f"copied static-{case} JAR differs from independent golden; log: {log}")
    test.assertEqual(run.stderr, b"", f"copied static-{case} JAR stderr: {run.stderr!r}; log: {log}")
    if native_problem is None:
        test.assertEqual(run.stdout, native_stdout,
                         f"copied static-{case} JAR differs from fresh native GHC; log: {log}")
    test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before), [])
    test.assertEqual(demo.snapshot_tree(pro.home) - home_before, set())
    assets = sorted(path for path in demo.snapshot_tree(pro.tmp)
                    if Path(path).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(assets, [], f"copied static-{case} JAR left native assets: {assets}; log: {log}")
    test.assertEqual(list(copy_work.iterdir()), [copied],
                     f"static-{case} copy directory changed during runtime; log: {log}")
    test.assertEqual(_sha(copied.read_bytes()), jar_sha256,
                     f"static-{case} copied JAR changed during runtime; log: {log}")

    (log / "attribution.json").write_text(json.dumps({
        "case": case,
        "fixture_sha256": spec["sha256"],
        "native_ghc_sha256": basics.PINNED_GHC_SHA256,
        "expected_stdout": EXPECTED_STDOUT.decode("ascii"),
        "native_oracle_status": "passed" if native_problem is None else "blocked-or-failed",
        "native_oracle_stage": native_problem_stage,
        "native_oracle_problem": native_problem,
        "native_exception_file": "native-oracle-exception.txt" if native_exception else None,
        "native_stdout_sha256": _sha(native_stdout) if native_stdout is not None else None,
        "installed_jar_sha256": jar_sha256,
        "copied_jar_stdout_sha256": _sha(run.stdout),
        "java_version": "25 from installed jdk-home.txt/release record",
        "runtime_claim": "fresh source, installed native CLI, copied standalone JAR",
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    if native_problem is not None:
        test.fail(f"installed static-{case} golden check passed, but native GHC differential "
                  f"oracle failed at {native_problem_stage}: {native_problem}; log: {log}")


class NativeStaticFpLiteralFixtures(unittest.TestCase):
    """Cheap source and output controls; no compiler or JVM children."""

    def test_original_source_bytes_and_hashes(self) -> None:
        for case in CASES:
            with self.subTest(case=case):
                _fixture_source(self, case)

    def test_mutated_source_binding_is_refused(self) -> None:
        with self.assertRaisesRegex(AssertionError, "original Float# fixture changed"):
            _validate_source_bytes(self, "float", b"module Main where\nmain = print 99\n")
        with self.assertRaisesRegex(AssertionError, "original Double# fixture changed"):
            _validate_source_bytes(self, "double", b"module Main where\nmain = print 99\n")


class NativeStaticFpLiteralAcceptance(unittest.TestCase):
    maxDiff = 4096

    def test_static_float_literal(self) -> None:
        _run_case(self, "float")

    def test_static_double_literal(self) -> None:
        _run_case(self, "double")


if __name__ == "__main__":
    unittest.main()
