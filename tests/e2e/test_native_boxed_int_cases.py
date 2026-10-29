# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh-source native/JVM acceptance for nested boxed-Int case spines.

The fixtures use `-O0` to match the captured GHC 9.14 T7689 source profile.
The constant-output case is a routing control only. The value-sensitive case
prints maxBound on the pinned 64-bit profile; a passing installed-CLI result
would check that the outer extracted Int# word survives the inner case and
reaches the NOINLINE consumer. Neither case claims full T7689 acceptance.
"""
from __future__ import annotations

import importlib.util
import json
import sys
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


basics = _load("installed_cli_basics_for_native_boxed_int_cases",
               ROOT / "tests/e2e/test_native_installed_cli_basics.py")
native_tools = _load("native_reference_tools_for_native_boxed_int_cases",
                     ROOT / "tests/e2e/native_reference_tools.py")
common, demo, _sha = basics.common, basics.demo, basics._sha

# Captured T7689 GHC 9.14 -O0 document; the fixtures below are separate
# bounded sources and do not claim to be that full upstream test.
CAPTURED_T7689_SHAPE_SHA256 = (
    "947936e97c4be60c90c4cde5bd53b2730753ba39052667ddd962e58f3567bf42")

CASES = {
    "constant-output": {
        "fixture": ROOT / "tests/e2e/fixtures/native-boxed-int-cases/constant-output/Main.hs",
        "sha256": "424e27fd2b61ff9752305197250d797ca0f962a73f2a1ec15fc620372e02ae6c",
        "source_markers": (
            b"message = []",
            b"consume :: Int# -> Int# -> IO ()",
            b"consume _ _ = putStrLn message",
            b"I# x -> case (minBound :: Int) of",
            b"I# y -> consume x y",
        ),
        "expected": b"\n",
        "optimization": "-O0",
        "claim": "nested case routing and Int# arguments; no word-value claim",
    },
    "value-sensitive": {
        "fixture": ROOT / "tests/e2e/fixtures/native-boxed-int-cases/value-sensitive/Main.hs",
        "sha256": "2a1b3968e5104e7c7cf32fc1f49a9f778e148937ff40c7ac7a468723e681f5dd",
        "source_markers": (
            b"consume :: Int# -> Int# -> IO ()",
            b"consume x _ = print (I# x)",
            b"I# x -> case (minBound :: Int) of",
            b"I# y -> consume x y",
        ),
        "expected": b"9223372036854775807\n",
        "optimization": "-O0",
        "claim": "saved-W/result and dynamic I# allocation acceptance; qualify only against the exact installed candidate",
    },
}


def _validate_source_bytes(test: unittest.TestCase, case: str, data: bytes) -> bytes:
    spec = CASES[case]
    test.assertEqual(_sha(data), spec["sha256"], f"boxed-Int case source changed: {case}")
    for marker in spec["source_markers"]:
        test.assertIn(marker, data, f"boxed-Int case source lost {marker!r}: {case}")
    test.assertEqual(data.count(b"{-# NOINLINE consume #-}"), 1)
    test.assertIn(b"case (maxBound :: Int) of", data)
    test.assertEqual(data.count(b"case (minBound :: Int) of"), 1)
    test.assertNotIn(b"let ", data, "nested-case source grew a local-let producer dependency")
    return data


def _source(test: unittest.TestCase, case: str) -> bytes:
    path = CASES[case]["fixture"]
    test.assertTrue(path.is_file(), f"missing boxed-Int case source: {path}")
    return _validate_source_bytes(test, case, path.read_bytes())


def _run_case(test: unittest.TestCase, case: str) -> None:
    spec, expected = CASES[case], CASES[case]["expected"]
    fixture, data = spec["fixture"], _source(test, case)
    pro = basics._prologue(test, f"native-boxed-int-case-{case}")
    log = pro.logdir
    native_work = demo.fresh_work(test, f"boxed-int-{case}-native-")
    installed_work = demo.fresh_work(test, f"boxed-int-{case}-installed-")
    copy_work = demo.fresh_work(test, f"boxed-int-{case}-copy-")
    native_tmp = demo.fresh_work(test, f"boxed-int-{case}-native-tmp-")
    native_home = demo.fresh_work(test, f"boxed-int-{case}-native-home-")
    native_source, installed_source = native_work / "Main.hs", installed_work / "Main.hs"
    native_source.write_bytes(data)
    installed_source.write_bytes(data)
    test.assertEqual(native_source.read_bytes(), installed_source.read_bytes())
    native_bin = native_work / f"boxed-int-{case}-native"
    jar = installed_work / f"boxed-int-{case}.jar"
    copied = copy_work / jar.name
    native_env = basics._sealed_env(test, native_tmp, native_home)
    profile = log / "native-reference-tools.sb"
    native_tools.build_profile(pro.profile, profile, ghc=basics.PINNED_GHC,
                               expected_ghc_sha256=basics.PINNED_GHC_SHA256)

    native_compile_argv = [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS",
                           spec["optimization"], "-rtsopts", "Main.hs", "-o", str(native_bin)]
    native_run_argv = [str(native_bin), "+RTS", "-M384m", "-RTS"]
    installed_compile_argv = [str(pro.cli), "+RTS", "-M384m", "-RTS",
                              spec["optimization"], "Main.hs", "-o", str(jar)]
    jar_run_argv = [str(pro.java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)]
    files = basics._stable_files(pro)
    files.update({"test": Path(__file__), "fixture_source": fixture,
                  "native_source": native_source, "installed_source": installed_source,
                  "native_ghc": basics.PINNED_GHC,
                  "native_oracle_helper": Path(common.__file__),
                  "installed_cli_basics_helper": Path(basics.__file__),
                  "native_reference_tools_helper": Path(native_tools.__file__),
                  "native_reference_profile": profile})
    commands = {"native_compile": native_compile_argv, "native_run": native_run_argv,
                "installed_compile": installed_compile_argv, "copied_jar_run": jar_run_argv}
    bindings = basics._record_inputs(test, log, files=files, commands=commands)
    test.addCleanup(basics._assert_file_bindings, test, bindings)

    native_compile = common._run_compiler(test, log, "native-compile", native_compile_argv,
                                          native_work, common.COMPILE_TIMEOUT, native_env, profile)
    test.assertEqual(native_compile.returncode, 0,
                     f"fresh pinned native GHC {spec['optimization']} compile failed; {log}")
    demo.retain_build(log, "native-compile", native_source, native_bin)
    native = common._run_native_oracle(test, log, native_run_argv, native_bin, native_home)
    test.assertIsNone(native.ended, f"fresh native GHC ended: {native.ended}; {log}")
    test.assertEqual(native.status, 0, f"fresh native GHC status {native.status}; {log}")
    test.assertEqual(native.stdout, expected, f"fresh native GHC output differs; {log}")
    test.assertEqual(native.stderr, b"", f"fresh native GHC stderr: {native.stderr!r}; {log}")

    installed = basics._compile(test, pro, "installed-compile", installed_compile_argv, installed_work)
    demo.retain_build(log, "installed-compile", installed_source, jar)
    test.assertEqual(installed.returncode, 0,
                     f"fresh installed native CLI {spec['optimization']} compile failed; {log}")
    test.assertTrue(jar.is_file(), f"fresh installed boxed-Int case JAR missing; {log}")
    basics._place_only_jar(test, pro, jar, copied)
    jar_hash = _sha(jar.read_bytes())
    tmp_before, home_before = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
    run = basics._run_jar(test, pro, "copied-jar-run", jar_run_argv, copy_work)
    test.assertEqual(run.returncode, 0, f"copied boxed-Int case JAR failed; {log}")
    test.assertEqual(run.stdout, expected, f"copied JAR differs from independent raw output; {log}")
    test.assertEqual(run.stderr, b"", f"copied JAR stderr: {run.stderr!r}; {log}")
    test.assertEqual(run.stdout, native.stdout, f"copied JAR differs from fresh native GHC; {log}")
    test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before), [])
    test.assertEqual(demo.snapshot_tree(pro.home) - home_before, set())
    assets = sorted(p for p in demo.snapshot_tree(pro.tmp)
                    if Path(p).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(assets, [], f"copied-JAR run left native assets: {assets}; {log}")
    test.assertEqual(list(copy_work.iterdir()), [copied], f"copy directory changed; {log}")
    test.assertEqual(_sha(copied.read_bytes()), jar_hash, f"copied JAR changed; {log}")
    (log / "attribution.json").write_text(json.dumps({
        "case": case, "fixture_sha256": spec["sha256"],
        "optimization": spec["optimization"],
        "native_ghc_sha256": basics.PINNED_GHC_SHA256,
        "expected_stdout": expected.decode("ascii"),
        "native_stdout_sha256": _sha(native.stdout),
        "installed_jar_sha256": jar_hash,
        "copied_jar_stdout_sha256": _sha(run.stdout),
        "source_claim": spec["claim"],
        "source_shape_reference": "captured T7689 GHC 9.14 -O0 AST",
        "source_shape_reference_sha256": CAPTURED_T7689_SHAPE_SHA256,
        "provenance": "separate fresh fixture source shaped after the captured nested maxBound/minBound prefix; full T7689 is not claimed",
        "runtime_claim": "fresh native GHC differential plus installed native CLI and copied standalone JAR",
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")


class NativeBoxedIntCaseFixtures(unittest.TestCase):
    """Pure fixture, source-shape, and result-golden controls."""

    def test_exact_sources_and_independent_results(self) -> None:
        for case in CASES:
            with self.subTest(case=case):
                _source(self, case)
        self.assertEqual(CASES["constant-output"]["expected"], b"\n")
        max_bound = (1 << 63) - 1
        self.assertEqual(CASES["value-sensitive"]["expected"], f"{max_bound}\n".encode("ascii"))

    def test_changed_source_is_refused(self) -> None:
        for case in CASES:
            with self.subTest(case=case):
                with self.assertRaisesRegex(AssertionError, f"boxed-Int case source changed: {case}"):
                    _validate_source_bytes(self, case, b"module Main where\nmain = pure ()\n")


class NativeBoxedIntCaseAcceptance(unittest.TestCase):
    maxDiff = 4096

    def test_nested_int_constant_output_control(self) -> None:
        _run_case(self, "constant-output")

    def test_nested_int_value_sensitive_result(self) -> None:
        _run_case(self, "value-sensitive")


if __name__ == "__main__":
    unittest.main()
