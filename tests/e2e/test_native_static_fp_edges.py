# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh-source static Float#/Double# IEEE edge payload checks.

The fixture CAFs cover negative zero, the least subnormal, least normal,
and largest finite value at both widths. Each negative-zero CAF is derived
from its raw word through GHC.Float; the other CAFs use exact source literals.
Fresh pinned native GHC and the installed CLI compile committed originals;
raw integer output is checked against independent IEEE goldens and native output. Runtime acceptance
requires the normal native-plan lease. No cached program is used.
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


basics = _load("installed_cli_basics_for_static_fp_edges",
               ROOT / "tests/e2e/test_native_installed_cli_basics.py")
native_tools = _load("native_reference_tools_for_static_fp_edges",
                     ROOT / "tests/e2e/native_reference_tools.py")
common, demo, _sha = basics.common, basics.demo, basics._sha

CASES = {
    "float": {
        "fixture": ROOT / "tests/e2e/fixtures/static-fp-edges/float/Main.hs",
        "sha256": "0deca7cdbe247eaa9fefaa981c2d4ce0c6e99aa2777d3aa25798c9ca9536096c",
        "payload_sources": (b"negativeZero = castWord32ToFloat 0x80000000",
                            b"F# 1.401298464324817e-45#",
                            b"F# 1.1754943508222875e-38#",
                            b"F# 3.4028234663852886e38#"),
        "bits": (0x80000000, 1, 0x00800000, 0x7f7fffff),
        "label": "Float#",
    },
    "double": {
        "fixture": ROOT / "tests/e2e/fixtures/static-fp-edges/double/Main.hs",
        "sha256": "0238d5415376456758244df5eb58fff0fd15910f42cd0e4d1fc05a326e2c3656",
        "payload_sources": (b"negativeZero = castWord64ToDouble 0x8000000000000000",
                            b"D# 4.9406564584124654e-324##",
                            b"D# 2.2250738585072014e-308##",
                            b"D# 1.7976931348623157e308##"),
        "bits": (0x8000000000000000, 1, 0x0010000000000000, 0x7fefffffffffffff),
        "label": "Double#",
    },
}


def _expected(case: str) -> bytes:
    return b"".join(f"{word}\n".encode("ascii") for word in CASES[case]["bits"])


def _validate_source_bytes(test: unittest.TestCase, case: str, data: bytes) -> bytes:
    spec = CASES[case]
    test.assertEqual(_sha(data), spec["sha256"], f"{spec['label']} edge fixture source changed")
    for source in spec["payload_sources"]:
        test.assertIn(source, data, f"fixture lost exact {spec['label']} payload source {source!r}")
    return data


def _source(test: unittest.TestCase, case: str) -> bytes:
    path = CASES[case]["fixture"]
    test.assertTrue(path.is_file(), f"missing original static FP edge fixture: {path}")
    return _validate_source_bytes(test, case, path.read_bytes())


def _run_case(test: unittest.TestCase, case: str) -> None:
    spec, expected = CASES[case], _expected(case)
    fixture, data = spec["fixture"], _source(test, case)
    pro = basics._prologue(test, f"static-fp-edges-{case}")
    log = pro.logdir
    native_work = demo.fresh_work(test, f"static-fp-edges-{case}-native-")
    installed_work = demo.fresh_work(test, f"static-fp-edges-{case}-installed-")
    copy_work = demo.fresh_work(test, f"static-fp-edges-{case}-copy-")
    native_tmp = demo.fresh_work(test, f"static-fp-edges-{case}-native-tmp-")
    native_home = demo.fresh_work(test, f"static-fp-edges-{case}-native-home-")
    native_source, installed_source = native_work / "Main.hs", installed_work / "Main.hs"
    native_source.write_bytes(data)
    installed_source.write_bytes(data)
    test.assertEqual(native_source.read_bytes(), installed_source.read_bytes())
    native_bin = native_work / f"static-fp-edges-{case}-native"
    jar = installed_work / f"static-fp-edges-{case}.jar"
    copied = copy_work / jar.name
    native_env = basics._sealed_env(test, native_tmp, native_home)
    profile = log / "native-reference-tools.sb"
    native_tools.build_profile(pro.profile, profile, ghc=basics.PINNED_GHC,
                               expected_ghc_sha256=basics.PINNED_GHC_SHA256)
    native_compile_argv = [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS",
                           "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)]
    native_run_argv = [str(native_bin), "+RTS", "-M384m", "-RTS"]
    installed_compile_argv = [str(pro.cli), "+RTS", "-M384m", "-RTS", "-O1",
                              "Main.hs", "-o", str(jar)]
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

    native_stdout = None
    native_problem = native_stage = native_exception = None
    try:
        compiled = common._run_compiler(test, log, "native-compile", native_compile_argv,
                                        native_work, common.COMPILE_TIMEOUT, native_env, profile)
    except Exception as exc:
        native_stage, native_problem = "native-compile-helper", f"{type(exc).__name__}: {exc}"
        native_exception = traceback.format_exc()
    else:
        if compiled.returncode != 0:
            native_stage, native_problem = "native-compile-result", \
                f"fresh native GHC compile returned {compiled.returncode}"
        else:
            try:
                native = common._run_native_oracle(test, log, native_run_argv, native_bin, native_home)
            except Exception as exc:
                native_stage, native_problem = "native-run-helper", f"{type(exc).__name__}: {exc}"
                native_exception = traceback.format_exc()
            else:
                native_stdout = native.stdout
                if native.ended is not None:
                    native_stage, native_problem = "native-run-result", f"native GHC ended: {native.ended}"
                elif native.status != 0:
                    native_stage, native_problem = "native-run-result", f"native GHC returned {native.status}"
                elif native.stderr:
                    native_stage, native_problem = "native-run-result", f"native stderr: {native.stderr!r}"
                elif native_stdout != expected:
                    native_stage, native_problem = "native-run-result", \
                        f"native GHC differs from IEEE raw-bit golden: {native_stdout!r}"
    demo.retain_build(log, "native-compile", native_source, native_bin)
    if native_exception is not None:
        (log / "native-oracle-exception.txt").write_text(
            f"stage={native_stage}\n{native_exception}", encoding="utf-8")

    installed = basics._compile(test, pro, "installed-compile", installed_compile_argv, installed_work)
    demo.retain_build(log, "installed-compile", installed_source, jar)
    test.assertEqual(installed.returncode, 0, f"fresh installed static-{case} edge compile failed; {log}")
    test.assertTrue(jar.is_file(), f"fresh installed static-{case} edge JAR missing; {log}")
    basics._place_only_jar(test, pro, jar, copied)
    jar_hash = _sha(jar.read_bytes())
    tmp_before, home_before = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
    run = basics._run_jar(test, pro, "copied-jar-run", jar_run_argv, copy_work)
    test.assertEqual(run.returncode, 0, f"copied static-{case} edge JAR failed; {log}")
    test.assertEqual(run.stdout, expected, f"copied static-{case} edge raw bits differ from IEEE golden; {log}")
    test.assertEqual(run.stderr, b"", f"copied static-{case} edge stderr: {run.stderr!r}")
    if native_problem is None:
        test.assertEqual(run.stdout, native_stdout, f"copied JAR differs from fresh native GHC; {log}")
    test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before), [])
    test.assertEqual(demo.snapshot_tree(pro.home) - home_before, set())
    assets = sorted(p for p in demo.snapshot_tree(pro.tmp) if Path(p).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(assets, [], f"copied JAR left native assets: {assets}; {log}")
    test.assertEqual(list(copy_work.iterdir()), [copied], f"copy directory changed during run; {log}")
    test.assertEqual(_sha(copied.read_bytes()), jar_hash, f"copied JAR changed during run; {log}")
    (log / "attribution.json").write_text(json.dumps({
        "case": case, "fixture_sha256": spec["sha256"],
        "native_ghc_sha256": basics.PINNED_GHC_SHA256,
        "expected_bits": list(spec["bits"]), "expected_stdout": expected.decode("ascii"),
        "native_oracle_status": "passed" if native_problem is None else "blocked-or-failed",
        "native_oracle_stage": native_stage, "native_oracle_problem": native_problem,
        "native_exception_file": "native-oracle-exception.txt" if native_exception else None,
        "native_stdout_sha256": _sha(native_stdout) if native_stdout is not None else None,
        "installed_jar_sha256": jar_hash, "copied_jar_stdout_sha256": _sha(run.stdout),
        "java_version": "25 from installed jdk-home.txt/release record",
        "runtime_claim": "fresh edge source, installed native CLI, copied standalone JAR",
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    if native_problem is not None:
        test.fail(f"installed {case} golden passed, but native differential failed at "
                  f"{native_stage}: {native_problem}; log: {log}")


class NativeStaticFpEdgeFixtures(unittest.TestCase):
    """Pure source and raw-bit golden controls; no compiler or JVM children."""

    def test_original_source_hashes_and_ieee_goldens(self) -> None:
        self.assertEqual(_expected("float"), b"2147483648\n1\n8388608\n2139095039\n")
        self.assertEqual(_expected("double"), b"9223372036854775808\n1\n4503599627370496\n9218868437227405311\n")
        for case in CASES:
            with self.subTest(case=case):
                _source(self, case)

    def test_mutated_source_is_refused(self) -> None:
        for case in CASES:
            with self.subTest(case=case):
                label = CASES[case]["label"]
                with self.assertRaisesRegex(AssertionError, f"{label} edge fixture source changed"):
                    _validate_source_bytes(self, case, b"module Main where\nmain = print 99\n")


class NativeStaticFpEdgeAcceptance(unittest.TestCase):
    maxDiff = 4096

    def test_static_float_edge_payloads(self) -> None:
        _run_case(self, "float")

    def test_static_double_edge_payloads(self) -> None:
        _run_case(self, "double")


if __name__ == "__main__":
    unittest.main()
