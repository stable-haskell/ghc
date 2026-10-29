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

COMBINED_SOURCE_CONTROLS = {
    "float": {
        "fixture": ROOT / "tests/e2e/fixtures/static-fp-edges/float/Main.hs",
        "sha256": "0deca7cdbe247eaa9fefaa981c2d4ce0c6e99aa2777d3aa25798c9ca9536096c",
        "sources": (b"negativeZero = castWord32ToFloat 0x80000000",
                    b"F# 1.401298464324817e-45#", b"F# 1.1754943508222875e-38#",
                    b"F# 3.4028234663852886e38#"),
        "bits": (0x80000000, 1, 0x00800000, 0x7f7fffff),
    },
    "double": {
        "fixture": ROOT / "tests/e2e/fixtures/static-fp-edges/double/Main.hs",
        "sha256": "0238d5415376456758244df5eb58fff0fd15910f42cd0e4d1fc05a326e2c3656",
        "sources": (b"negativeZero = castWord64ToDouble 0x8000000000000000",
                    b"D# 4.9406564584124654e-324##", b"D# 2.2250738585072014e-308##",
                    b"D# 1.7976931348623157e308##"),
        "bits": (0x8000000000000000, 1, 0x0010000000000000,
                 0x7fefffffffffffff),
    },
}

CASES = {
    "float-negative-zero": {
        "fixture": ROOT / "tests/e2e/fixtures/static-fp-edges/float/negative-zero/Main.hs",
        "sha256": "45b3086ee3cf1e13ee0921c171d074ba6bae59feb2d3a6ef40bdb866ab72998c",
        "source": b"edge = castWord32ToFloat 0x80000000",
        "bits": 0x80000000, "label": "Float# negative zero",
    },
    "float-min-subnormal": {
        "fixture": ROOT / "tests/e2e/fixtures/static-fp-edges/float/min-subnormal/Main.hs",
        "sha256": "104056a5a4d18fa2e3704bf481b727bffd267f7fa5fa36b2abc2adddf5d4d11c",
        "source": b"edge = F# 1.401298464324817e-45#",
        "bits": 1, "label": "Float# minimum subnormal",
    },
    "float-min-normal": {
        "fixture": ROOT / "tests/e2e/fixtures/static-fp-edges/float/min-normal/Main.hs",
        "sha256": "5d4314199bfa5b26ee081054aa60dcd4ba2105c9dad9d8d5a2de5780a89caa0d",
        "source": b"edge = F# 1.1754943508222875e-38#",
        "bits": 0x00800000, "label": "Float# minimum normal",
    },
    "float-max-finite": {
        "fixture": ROOT / "tests/e2e/fixtures/static-fp-edges/float/max-finite/Main.hs",
        "sha256": "6114bd6afcb19806dd86f5e1b066906b6b57c10b83eb6c433ad80150be7b700c",
        "source": b"edge = F# 3.4028234663852886e38#",
        "bits": 0x7f7fffff, "label": "Float# maximum finite",
    },
    "double-negative-zero": {
        "fixture": ROOT / "tests/e2e/fixtures/static-fp-edges/double/negative-zero/Main.hs",
        "sha256": "423838f0cc6bd8417a8f9cec19ccb2a042b753f9c2526ec7501697c29c095f9e",
        "source": b"edge = castWord64ToDouble 0x8000000000000000",
        "bits": 0x8000000000000000, "label": "Double# negative zero",
    },
    "double-min-subnormal": {
        "fixture": ROOT / "tests/e2e/fixtures/static-fp-edges/double/min-subnormal/Main.hs",
        "sha256": "8cb818c1bd39b2dc6ed4cbcfb1bc24b4928e28c5d02d589600927bbb3af5f984",
        "source": b"edge = D# 4.9406564584124654e-324##",
        "bits": 1, "label": "Double# minimum subnormal",
    },
    "double-min-normal": {
        "fixture": ROOT / "tests/e2e/fixtures/static-fp-edges/double/min-normal/Main.hs",
        "sha256": "596e111da6144cd34aaac6aa57e59b4d21ddfb0ec4a13392559994a2c93519db",
        "source": b"edge = D# 2.2250738585072014e-308##",
        "bits": 0x0010000000000000, "label": "Double# minimum normal",
    },
    "double-max-finite": {
        "fixture": ROOT / "tests/e2e/fixtures/static-fp-edges/double/max-finite/Main.hs",
        "sha256": "914c3b69b15eca68d695dddb568fc0e834a91a35a8b18bde2a2f943f7dbd5444",
        "source": b"edge = D# 1.7976931348623157e308##",
        "bits": 0x7fefffffffffffff, "label": "Double# maximum finite",
    },
}



def _expected(case: str) -> bytes:
    return f"{CASES[case]['bits']}\n".encode("ascii")


def _validate_source_bytes(test: unittest.TestCase, case: str, data: bytes) -> bytes:
    spec = CASES[case]
    test.assertEqual(_sha(data), spec["sha256"], f"{spec['label']} edge fixture source changed")
    test.assertIn(spec["source"], data,
                  f"fixture lost exact {spec['label']} payload source {spec['source']!r}")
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
        "expected_bits": [spec["bits"]], "expected_stdout": expected.decode("ascii"),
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

    def test_split_source_hashes_and_ieee_goldens(self) -> None:
        goldens = {
            "float-negative-zero": b"2147483648\n",
            "float-min-subnormal": b"1\n",
            "float-min-normal": b"8388608\n",
            "float-max-finite": b"2139095039\n",
            "double-negative-zero": b"9223372036854775808\n",
            "double-min-subnormal": b"1\n",
            "double-min-normal": b"4503599627370496\n",
            "double-max-finite": b"9218868437227405311\n",
        }
        for case in CASES:
            with self.subTest(case=case):
                _source(self, case)
                self.assertEqual(_expected(case), goldens[case])
        self.assertEqual(tuple(int(line) for line in b"2147483648\n1\n8388608\n2139095039\n".splitlines()),
                         COMBINED_SOURCE_CONTROLS["float"]["bits"])
        self.assertEqual(tuple(int(line) for line in b"9223372036854775808\n1\n4503599627370496\n9218868437227405311\n".splitlines()),
                         COMBINED_SOURCE_CONTROLS["double"]["bits"])
        for width, spec in COMBINED_SOURCE_CONTROLS.items():
            data = spec["fixture"].read_bytes()
            self.assertEqual(_sha(data), spec["sha256"], f"combined {width} source changed")
            for source in spec["sources"]:
                self.assertIn(source, data)
        original_failed = ROOT / "tests/e2e/fixtures/static-fp-edges/original-failed/float/Main.hs"
        self.assertEqual(_sha(original_failed.read_bytes()),
                         "e574a418cab0a99ca55f9bdbd41d2fb8395c1a5f5251d17b3a0c3023e06b5025")
        self.assertIn(b"negativeZero = F# (-0.0#)", original_failed.read_bytes())

    def test_mutated_source_is_refused(self) -> None:
        for case in CASES:
            with self.subTest(case=case):
                label = CASES[case]["label"]
                with self.assertRaisesRegex(AssertionError, f"{label} edge fixture source changed"):
                    _validate_source_bytes(self, case, b"module Main where\nmain = print 99\n")


class NativeStaticFpEdgeAcceptance(unittest.TestCase):
    maxDiff = 4096

    def test_static_float_negative_zero_payload(self) -> None:
        _run_case(self, "float-negative-zero")

    def test_static_float_min_subnormal_payload(self) -> None:
        _run_case(self, "float-min-subnormal")

    def test_static_float_min_normal_payload(self) -> None:
        _run_case(self, "float-min-normal")

    def test_static_float_max_finite_payload(self) -> None:
        _run_case(self, "float-max-finite")

    def test_static_double_negative_zero_payload(self) -> None:
        _run_case(self, "double-negative-zero")

    def test_static_double_min_subnormal_payload(self) -> None:
        _run_case(self, "double-min-subnormal")

    def test_static_double_min_normal_payload(self) -> None:
        _run_case(self, "double-min-normal")

    def test_static_double_max_finite_payload(self) -> None:
        _run_case(self, "double-max-finite")


if __name__ == "__main__":
    unittest.main()
