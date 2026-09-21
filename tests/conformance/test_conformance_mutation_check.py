#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Unit tests for scripts/conformance_mutation_check.py (no JDK / check-jvm)."""
from __future__ import annotations

import importlib.util
import sys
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
    @classmethod
    def setUpClass(cls) -> None:
        cls.mod = _load()

    def test_different_is_red_ok(self) -> None:
        out = "ArrayRW -O0: DIFFERENT (0)\nArrayRW -O1: same (7123)\n"
        self.assertTrue(self.mod.red_ok(out, "", 1))

    def test_all_same_is_not_red(self) -> None:
        out = "ArrayRW -O0: same (7123)\nArrayCasIdentity -O0: same (1009)\n"
        self.assertFalse(self.mod.red_ok(out, "", 0))

    def test_empty_is_not_red(self) -> None:
        self.assertFalse(self.mod.red_ok("", "", 1))

    def test_refused_without_different_is_not_red(self) -> None:
        out = "REFUSED: AddrPlusEq: TEST.toml lacks jvm_entry\n"
        self.assertFalse(self.mod.red_ok(out, "", 1))


class DiscoverTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.mod = _load()

    def test_discover_empty_tree(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            (root / "conformance" / "mutants").mkdir(parents=True)
            with mock.patch.object(self.mod, "MUTANTS_ROOT", root / "conformance" / "mutants"):
                self.assertEqual(self.mod.discover_mutants(), [])

    def test_discover_sorted(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            base = root / "conformance" / "mutants"
            (base / "array").mkdir(parents=True)
            (base / "addr").mkdir(parents=True)
            (base / "array" / "z-last.patch").write_text("x\n")
            (base / "array" / "a-first.patch").write_text("x\n")
            (base / "addr" / "one.patch").write_text("x\n")
            with mock.patch.object(self.mod, "MUTANTS_ROOT", base):
                names = [(f, n) for f, n, _ in self.mod.discover_mutants()]
            self.assertEqual(names, [("addr", "one"), ("array", "a-first"), ("array", "z-last")])


class RunOneTests(unittest.TestCase):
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
                "--- a/jvm/rts/src/ghcjvm/rts/Addr.java\n"
                "+++ b/jvm/rts/src/ghcjvm/rts/Addr.java\n"
                "@@ -1,1 +1,1 @@\n"
                "-old\n"
                "+new\n"
            )
            # Minimal jvm tree so copy succeeds; patch will fail — stub copy+patch+build.
            fake_jvm = Path(td) / "fake-jvm"
            fake_jvm.mkdir()
            (fake_jvm / "marker").write_text("ok\n")

            def fake_copy(dst: Path) -> None:
                dst.mkdir(parents=True)
                (dst / "marker").write_text("ok\n")

            def fake_apply(export_root: Path, p: Path) -> None:
                return None

            def fake_build(export_root: Path, mut_build: Path) -> None:
                mut_build.mkdir(parents=True)
                (mut_build / "jvm").mkdir()

            def fake_fe(mut_build: Path, host_build: Path) -> None:
                return None

            def fake_check(feature: str, mut_build: Path):
                return SimpleNamespace(
                    returncode=0,
                    stdout="CaseA -O0: same (1)\nCaseA -O1: same (1)\n",
                    stderr="",
                )

            with mock.patch.object(mod, "_copy_jvm", fake_copy), mock.patch.object(
                mod, "_apply_patch", fake_apply
            ), mock.patch.object(mod, "_build_mutated_jars", fake_build), mock.patch.object(
                mod, "_link_frontend", fake_fe
            ):
                with self.assertRaises(SystemExit) as ctx:
                    mod.run_one(
                        "array",
                        "vacuous",
                        patch,
                        evidence=evidence,
                        host_build=host,
                        check_jvm_fn=fake_check,
                    )
            self.assertIn("DIFFERENT", str(ctx.exception))
            log = (evidence / "array__vacuous.log").read_text()
            self.assertIn("exit=0", log)
            self.assertIn("same", log)

    def test_different_passes_and_records_exit(self) -> None:
        mod = self.mod
        with tempfile.TemporaryDirectory() as td:
            host = Path(td) / "host-build"
            host.mkdir()
            evidence = Path(td) / "ev"
            patch = Path(td) / "m.patch"
            patch.write_text("dummy\n")

            def fake_check(feature: str, mut_build: Path):
                return SimpleNamespace(
                    returncode=1,
                    stdout="CaseA -O0: DIFFERENT (0)\nCaseA -O1: same (1)\n",
                    stderr="",
                )

            with mock.patch.object(mod, "_copy_jvm", lambda d: d.mkdir(parents=True)), mock.patch.object(
                mod, "_apply_patch", lambda *a, **k: None
            ), mock.patch.object(
                mod, "_build_mutated_jars", lambda e, b: b.mkdir(parents=True)
            ), mock.patch.object(mod, "_link_frontend", lambda *a, **k: None):
                mod.run_one(
                    "array",
                    "real",
                    patch,
                    evidence=evidence,
                    host_build=host,
                    check_jvm_fn=fake_check,
                )
            log = (evidence / "array__real.log").read_text()
            self.assertIn("exit=1", log)
            self.assertIn("DIFFERENT", log)


if __name__ == "__main__":
    unittest.main()
