# SPDX-License-Identifier: Apache-2.0
"""Schema probes for reg_suite runner wiring (no JVM/heavy execution).

Pins: ``native_access`` accepts exactly true|false (absent denies);
heavy java legs skip without ``--permit-heavy``; the grant flag
reaches JVM argv only on requesting legs.
"""
import copy
import json
import tempfile
import unittest
from pathlib import Path
from unittest import mock

from tests.primops import reg_suite
from tests.primops.reg_suite import ManifestError, Runner, load_case


def _case(**leg_extra: object) -> dict:
    leg: dict = {"name": "probe", "kind": "java",
                 "class": "ghcjvm.rts.NativeMathCheck", "args": []}
    leg.update(leg_extra)
    return {"schema_version": 1, "id": "probe-case", "families": ["nativemath"],
            "title": "probe", "status": "wired-unproven",
            "evidence": "probe", "modules": ["rts", "rts-test"], "legs": [leg]}


def _load(case: dict) -> dict:
    with tempfile.TemporaryDirectory() as td:
        path = Path(td) / "probe-case.json"
        path.write_text(json.dumps(case), encoding="utf-8")
        return load_case(path)


class NativeAccessSchemaTests(unittest.TestCase):
    def test_absent_denies(self) -> None:
        self.assertNotIn("native_access", _load(_case())["legs"][0])

    def test_exact_booleans_accepted(self) -> None:
        for value in (True, False):
            with self.subTest(value=value):
                leg = _load(_case(native_access=value))["legs"][0]
                self.assertIs(leg["native_access"], value)

    def test_string_false_rejected(self) -> None:
        with self.assertRaises(ManifestError):
            _load(_case(native_access="false"))

    def test_string_true_rejected(self) -> None:
        with self.assertRaises(ManifestError):
            _load(_case(native_access="true"))

    def test_numbers_and_null_rejected(self) -> None:
        for value in (0, 1, None):
            with self.subTest(value=value):
                with self.assertRaises(ManifestError):
                    _load(_case(native_access=value))

    def test_grant_reaches_argv_only_when_true(self) -> None:
        seen: list = []

        def fake_launch(argv: list, **kwargs: object) -> object:
            seen.append(argv)
            record = mock.Mock()
            record.stdout, record.stderr = b"", b""
            record.ended, record.status = None, 0
            return record

        with tempfile.TemporaryDirectory() as td:
            runner = Runner(Path(td), permit_heavy=True, sandbox=False)
            with mock.patch.object(runner.sandbox, "launch", fake_launch):
                runner.run_java([], "Cls", [], [], 512, 60, 60, native_access=True)
                runner.run_java([], "Cls", [], [], 512, 60, 60, native_access=False)
                runner.run_java([], "Cls", [], [], 512, 60, 60)
        self.assertIn("--enable-native-access=ALL-UNNAMED", seen[0])
        self.assertNotIn("--enable-native-access=ALL-UNNAMED", seen[1])
        self.assertNotIn("--enable-native-access=ALL-UNNAMED", seen[2])

    def test_heavy_java_skips_without_permit(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            outroot = Path(td)
            runner = Runner(outroot, permit_heavy=False, sandbox=False)
            casedir = outroot / "probe-case"
            casedir.mkdir()
            leg = {"name": "diff-O0", "kind": "java",
                   "class": "ghcjvm.rts.NativeMathHaskellCheck",
                   "args": ["--haskell", "a", "b"], "heavy": True}
            rec = runner.leg_java({"id": "probe-case", "modules": []}, leg,
                                  casedir, {})
            self.assertEqual(rec["status"], "skip")


if __name__ == "__main__":
    unittest.main()
