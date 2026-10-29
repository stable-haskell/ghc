# SPDX-License-Identifier: Apache-2.0
"""Focused native-GHC toolchain smoke (not JVM or compiler qualification).

Run under the ordinary admitted controller with the caller-bound profile:

    GHC_JVM_TEST_COMPILER_PROFILE=/absolute/profile.sb \
      python3 -B -m unittest tests.e2e.test_native_reference_pipeline.NativeReferencePipeline.test_local_module_link_and_otool

The acceptance leg uses the pinned native GHC, a fresh two-module source
outside the checkout, its normal compile/link path, the pinned cctools
`otool` invocation and canonical target, then the resulting native program.
It reuses the maintained sandbox and process supervision helpers. It does not
run the installed JVM compiler and does not establish a broader compatibility
claim.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIXTURE_DIR = ROOT / "tests/e2e/fixtures/native-reference-smoke"
FIXTURES = {
    "Main.hs": "f61fb9d337581aea9aa85018eb9a50b3c4b47660a554669f79b913b0cfeccf23",
    "LocalValue.hs": "d1877b6bb85e94d93a187792d85cf4b19884337072a5586dd086326ee338b326",
}
EXPECTED_STDOUT = b"native-reference-ok:42\n"
COMPILE_TIMEOUT = 300


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


basics = _load("installed_cli_basics_for_native_reference", ROOT / "tests/e2e/test_native_installed_cli_basics.py")
native_tools = _load("native_reference_tools_for_smoke", ROOT / "tests/e2e/native_reference_tools.py")
common = basics.common
demo = basics.demo


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _validate_fixture(test: unittest.TestCase, name: str, data: bytes) -> bytes:
    test.assertIn(name, FIXTURES, f"unexpected native smoke fixture: {name}")
    test.assertEqual(_sha(data), FIXTURES[name], f"native reference fixture changed: {name}")
    if name == "Main.hs":
        test.assertIn(b"import LocalValue (answer)", data)
        test.assertIn(b'putStrLn ("native-reference-ok:" ++ show answer)', data)
    else:
        test.assertIn(b"module LocalValue (answer) where", data)
        test.assertIn(b"answer = 42", data)
    return data


def _fixture(test: unittest.TestCase, name: str) -> bytes:
    path = FIXTURE_DIR / name
    test.assertTrue(path.is_file(), f"native reference source fixture is missing: {path}")
    return _validate_fixture(test, name, path.read_bytes())


def _otool_binding():
    matches = [row for row in native_tools.TOOL_BINDINGS
               if row[0] == "otool" and row[1] != row[2]]
    if len(matches) != 1:
        raise AssertionError("expected exactly one recorded otool multicall alias")
    return matches[0]


def _run_smoke(test: unittest.TestCase) -> None:
    log = demo.case_log(test)
    profile = common._compiler_profile(test)
    test.assertTrue(common.PINNED_GHC.is_file(),
                    f"pinned native GHC is absent: {common.PINNED_GHC}")
    test.assertEqual(_sha(common.PINNED_GHC.read_bytes()), common.PINNED_GHC_SHA256,
                     "pinned native GHC binary changed")

    main_bytes = _fixture(test, "Main.hs")
    local_bytes = _fixture(test, "LocalValue.hs")
    work = demo.fresh_work(test, "native-reference-smoke-")
    tmp = demo.fresh_work(test, "native-reference-smoke-tmp-")
    home = demo.fresh_work(test, "native-reference-smoke-home-")
    env = basics._sealed_env(test, tmp, home)
    main_source = work / "Main.hs"
    local_source = work / "LocalValue.hs"
    main_source.write_bytes(main_bytes)
    local_source.write_bytes(local_bytes)
    test.assertEqual(_sha(main_source.read_bytes()), FIXTURES["Main.hs"])
    test.assertEqual(_sha(local_source.read_bytes()), FIXTURES["LocalValue.hs"])

    native_bin = work / "native-reference-smoke"
    native_profile = log / "native-reference-tools.sb"
    native_tools.build_profile(
        profile, native_profile, ghc=common.PINNED_GHC,
        expected_ghc_sha256=common.PINNED_GHC_SHA256)
    otool_name, otool_invocation, otool_canonical, otool_sha256 = _otool_binding()
    test.assertEqual(Path(otool_invocation).resolve(strict=True),
                     Path(otool_canonical).resolve(strict=True))

    compile_argv = [str(common.PINNED_GHC), "+RTS", "-M384m", "-RTS",
                    "-O1", "-rtsopts", "-i.", "Main.hs", "-o", str(native_bin)]
    inspect_argv = [otool_invocation, "-L", str(native_bin)]
    run_argv = [str(native_bin), "+RTS", "-M384m", "-RTS"]
    files = {
        "test": Path(__file__),
        "native_reference_helper": Path(native_tools.__file__),
        "installed_cli_helper": Path(basics.__file__),
        "native_oracle_helper": Path(common.__file__),
        "caller_profile": profile,
        "derived_native_profile": native_profile,
        "main_fixture": FIXTURE_DIR / "Main.hs",
        "local_module_fixture": FIXTURE_DIR / "LocalValue.hs",
        "native_main_source": main_source,
        "native_local_module_source": local_source,
        "native_ghc": common.PINNED_GHC,
        "otool_invocation": Path(otool_invocation),
        "otool_canonical_target": Path(otool_canonical),
    }
    commands = {"native_compile_and_link": compile_argv,
                "otool_inspect": inspect_argv,
                "native_run": run_argv}
    input_bindings = basics._record_inputs(test, log, files=files, commands=commands)
    test.addCleanup(basics._assert_file_bindings, test, input_bindings)

    compile_result = common._run_compiler(
        test, log, "native-reference-compile", compile_argv, work,
        COMPILE_TIMEOUT, env, native_profile)
    test.assertEqual(compile_result.returncode, 0,
                     f"pinned native GHC compile/link failed; see {log}")
    test.assertTrue(native_bin.is_file() and os.access(native_bin, os.X_OK),
                    f"native GHC did not produce an executable: {native_bin}")

    inspect_result = common._run_compiler(
        test, log, "native-reference-otool", inspect_argv, work,
        COMPILE_TIMEOUT, env, native_profile)
    test.assertEqual(inspect_result.returncode, 0,
                     f"pinned otool invocation failed; see {log}")
    test.assertEqual(inspect_result.stderr, b"",
                     f"otool wrote unexpected stderr: {inspect_result.stderr!r}")
    test.assertIn(str(native_bin).encode(), inspect_result.stdout,
                  "otool output did not describe the linked native executable")

    native = common._run_native_oracle(test, log, run_argv, native_bin, home)
    test.assertIsNone(native.ended, f"native reference run ended abnormally: {native.ended}")
    test.assertEqual(native.status, 0, f"native reference program failed; see {log}")
    test.assertEqual(native.stdout, EXPECTED_STDOUT)
    test.assertEqual(native.stderr, b"")
    (log / "native-reference-result.json").write_text(json.dumps({
        "native_ghc_sha256": common.PINNED_GHC_SHA256,
        "main_fixture_sha256": FIXTURES["Main.hs"],
        "local_module_fixture_sha256": FIXTURES["LocalValue.hs"],
        "expected_stdout": EXPECTED_STDOUT.decode("ascii"),
        "native_stdout_sha256": _sha(native.stdout),
        "native_status": native.status,
        "native_stderr_sha256": _sha(native.stderr),
        "otool_invocation": otool_invocation,
        "otool_canonical_target": otool_canonical,
        "otool_sha256": otool_sha256,
        "otool_stdout_sha256": _sha(inspect_result.stdout),
        "claim": "native-GHC compile/link, otool inspection and exact native run only",
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")


class NativeReferenceFixtures(unittest.TestCase):
    def test_committed_local_module_sources_and_golden_are_pinned(self) -> None:
        main = _fixture(self, "Main.hs")
        local = _fixture(self, "LocalValue.hs")
        self.assertIn(b"import LocalValue (answer)", main)
        self.assertIn(b"answer = 42", local)
        self.assertEqual(EXPECTED_STDOUT, b"native-reference-ok:42\n")

    def test_fixture_byte_mutants_are_refused(self) -> None:
        for name in FIXTURES:
            with self.subTest(name=name):
                with self.assertRaisesRegex(AssertionError, "fixture changed"):
                    _validate_fixture(self, name, b"module Main where\nmain = pure ()\n")


class NativeReferencePipeline(unittest.TestCase):
    def test_local_module_link_and_otool(self) -> None:
        _run_smoke(self)


if __name__ == "__main__":
    unittest.main()
