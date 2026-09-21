#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Unit tests for scripts/conformance_mutation_check.py (CM-1..CM-4)."""
from __future__ import annotations

import importlib.util
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]


def _load():
    path = ROOT / "scripts" / "conformance_mutation_check.py"
    spec = importlib.util.spec_from_file_location("conformance_mutation_check", path)
    assert spec and spec.loader
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class RedOkTests(unittest.TestCase):
    """CM-2: P1–P4 false-kills must not pass; well-formed DIFFERENT+rc1 must."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.mod = _load()

    def test_p1_same_preview_containing_different_not_red(self) -> None:
        # Preview text embeds the word DIFFERENT but row status is same.
        out = "CaseA -O0: same (DIFFERENT)\n"
        self.assertFalse(self.mod.red_ok(out, "", 0))
        self.assertFalse(self.mod.red_ok(out, "", 1))

    def test_p2_traceback_quoting_different_not_red(self) -> None:
        err = "Traceback (most recent call last):\n  File \"run_conformance.py\", line 537, in cmd_check_jvm\n    print(f\"{case.case_id} {level}: {'same' if ok else 'DIFFERENT'} ({preview})\")\n"
        self.assertFalse(self.mod.red_ok("", err, 1))

    def test_p3_crash_stderr_different_not_red(self) -> None:
        out = "CaseA: java.lang.Error: saw DIFFERENT in stderr\n"
        err = "DIFFERENT in jvm log\n"
        self.assertFalse(self.mod.red_ok(out, err, 1))

    def test_p4_different_with_exit_0_not_red(self) -> None:
        out = "CaseA -O0: DIFFERENT (0)\n"
        self.assertFalse(self.mod.red_ok(out, "", 0))
        self.assertEqual(self.mod.red_status(out, "", 0), "ERROR")

    def test_well_formed_different_rc1_is_red(self) -> None:
        out = "numeric/WordQuotRem -O0: DIFFERENT (q)\nnumeric/WordQuotRem -O1: same (x)\n"
        self.assertTrue(self.mod.red_ok(out, "", 1))
        self.assertEqual(self.mod.red_status(out, "", 1), "RED-ok")

    def test_all_same_rc0_not_red(self) -> None:
        out = "CaseA -O0: same (1)\nCaseA -O1: same (1)\n"
        self.assertFalse(self.mod.red_ok(out, "", 0))


class Cm1FilterTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.mod = _load()

    def test_feature_typo_fails(self) -> None:
        with mock.patch.object(self.mod, "discover_mutants", return_value=[]):
            with self.assertRaises(SystemExit) as ctx:
                self.mod.main(["--feature", "nosuch"])
            self.assertIn("no mutants matched", str(ctx.exception))

    def test_only_typo_fails(self) -> None:
        with mock.patch.object(self.mod, "discover_mutants", return_value=[]):
            with self.assertRaises(SystemExit) as ctx:
                self.mod.main(["--only", "typo"])
            self.assertIn("no mutants matched", str(ctx.exception))

    def test_zero_mutants_without_allow_empty_fails(self) -> None:
        with mock.patch.object(self.mod, "discover_mutants", return_value=[]):
            with self.assertRaises(SystemExit) as ctx:
                self.mod.main([])
            self.assertIn("0 mutants", str(ctx.exception))

    def test_allow_empty_ok(self) -> None:
        with mock.patch.object(self.mod, "discover_mutants", return_value=[]):
            self.assertEqual(self.mod.main(["--allow-empty"]), 0)


class Cm4AllowlistTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.mod = _load()

    def test_refuse_corpus_path(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "bad.patch"
            p.write_text(
                "--- a/conformance/numeric/WordQuotRem/expected/WordQuotRem-O0.out\n"
                "+++ b/conformance/numeric/WordQuotRem/expected/WordQuotRem-O0.out\n"
                "@@ -1 +1 @@\n-old\n+new\n"
            )
            with self.assertRaises(SystemExit) as ctx:
                self.mod.validate_patch(p)
            self.assertIn("allowlist", str(ctx.exception))

    def test_refuse_rts_test_path(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "bad.patch"
            p.write_text(
                "--- a/jvm/rts/test/ghcjvm/rts/MemCheck.java\n"
                "+++ b/jvm/rts/test/ghcjvm/rts/MemCheck.java\n"
                "@@ -1 +1 @@\n-old\n+new\n"
            )
            with self.assertRaises(SystemExit) as ctx:
                self.mod.validate_patch(p)
            self.assertIn("allowlist", str(ctx.exception))

    def test_refuse_empty_patch(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "empty.patch"
            p.write_text("\n")
            with self.assertRaises(SystemExit) as ctx:
                self.mod.validate_patch(p)
            self.assertIn("empty", str(ctx.exception).lower())

    def test_accept_compiler_src(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "ok.patch"
            p.write_text(
                "--- a/jvm/compiler/src/ghcjvm/compiler/Primops.java\n"
                "+++ b/jvm/compiler/src/ghcjvm/compiler/Primops.java\n"
                "@@ -1 +1 @@\n-old\n+new\n"
            )
            self.mod.validate_patch(p)  # no raise


class RunOneStillRecordsExit(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.mod = _load()

    def test_all_same_raises_and_records_exit(self) -> None:
        mod = self.mod
        with tempfile.TemporaryDirectory() as td:
            host = Path(td) / "host-build"
            host.mkdir()
            evidence = Path(td) / "ev"
            patch = Path(td) / "m.patch"
            patch.write_text(
                "--- a/jvm/compiler/src/ghcjvm/compiler/Primops.java\n"
                "+++ b/jvm/compiler/src/ghcjvm/compiler/Primops.java\n"
                "@@ -1 +1 @@\n-old\n+new\n"
            )

            def fake_check(feature: str, mut_build: Path):
                return SimpleNamespace(
                    returncode=0,
                    stdout="CaseA -O0: same (1)\nCaseA -O1: same (1)\n",
                    stderr="",
                )

            with mock.patch.object(mod, "_copy_jvm", lambda d: d.mkdir(parents=True)), mock.patch.object(
                mod, "_apply_patch", lambda *a, **k: None
            ), mock.patch.object(
                mod, "_build_mutated_jars", lambda e, b: b.mkdir(parents=True)
            ), mock.patch.object(mod, "_link_frontend", lambda *a, **k: None):
                with self.assertRaises(SystemExit):
                    mod.run_one(
                        "numeric",
                        "vacuous",
                        patch,
                        evidence=evidence,
                        host_build=host,
                        check_jvm_fn=fake_check,
                    )
            log = (evidence / "numeric__vacuous.log").read_text()
            self.assertIn("exit=0", log)


if __name__ == "__main__":
    unittest.main()
