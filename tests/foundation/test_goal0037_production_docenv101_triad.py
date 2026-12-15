#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 docenv101: explicit GHC_JVM_BOOT_DOCS_DIR triad.

Regression: with an explicit production boot capture, the closure
builder still indexed stale legacy boot docs/indexes under the build
dir, so ensure unlinked modules the capture never shipped and
agreement compared against stale legacy hashes.
Positive (+): explicit-only exclusion/agreement; empty env keeps the
legacy build-dir docs/index behaviour exactly.
Negative (-): explicit missing/empty dirs refuse on both seams --
ValueError from ensure, one explicit mismatch from agreement --
never borrowing another tree. Isolated fake dirs only; the patched
spec set is fully boot-excluded so ensure returns before any compiler.
Public seams only: ensure_testsuite_closure / check_closure_agrees.
"""
from __future__ import annotations

import json
import os
import shlex
import sys
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as btc  # noqa: E402

ENV = "GHC_JVM_BOOT_DOCS_DIR"


def write_doc(path: Path, module: str, digest: str = "hash-1",
              imports=()) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps({
        "module": {"name": module, "unit": "u1"},
        "interface": {"hash": digest, "imports": list(imports)},
    }), encoding="utf-8")


class DocEnv101TriadTests(unittest.TestCase):
    def setUp(self) -> None:
        tmp = tempfile.TemporaryDirectory(prefix="docenv101-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.build = self.dir / "build"
        self.closure = self.build / "testsuite-closure"
        # Fake producer: answer the --numeric-version probe explicitly
        # (9.14 oracle profile) before delegating to the ambient exe
        # this fixture would otherwise have resolved, so an ambient
        # 9.14.1 stage1 cannot pair with the 9.14.0 oracle libdir.
        # These tests are boot-excluded no-ops, so generation is
        # never reached through the delegation.
        ambient = btc.resolve_exe_ghc()
        fallthrough = (f"exec {shlex.quote(str(ambient))} \"$@\""
                       if ambient is not None else "exit 1")
        self.exe = self.dir / "fake-ghc"
        self.exe.write_text(
            "#!/bin/sh\n"
            "if [ \"${1:-}\" = \"--numeric-version\" ]; then "
            "printf '%s\\n' '9.14'; exit 0; fi\n"
            f"{fallthrough}\n", encoding="utf-8")
        self.exe.chmod(0o755)

    def _ensure(self, modules) -> Path:
        rows = [(m + ".jstg.json", "ghc-internal", "", m) for m in modules]
        with patch.object(btc, "CLOSURE_SPECS", rows), \
                patch.object(btc, "OOT_REQUIRED_CONTENT", {}):
            return btc.ensure_testsuite_closure(
                self.build, backend_driver="exe-ghc", exe_ghc=self.exe)

    def _agree_setup(self, boot_dir: Path, boot_hash: str) -> None:
        write_doc(boot_dir / "ModA.jstg.json", "ModA", boot_hash)
        write_doc(self.closure / "ModB.jstg.json", "ModB", "hash-b",
                  [{"module": "ModA", "hash": "good"}])

    def test_regression_jar_uses_capture_over_stale_install(self):
        import build_testsuite_closure_jar as jar
        from contextlib import redirect_stderr
        from io import StringIO
        index = self.dir / "share/ghc-jvm/bootlib.index.json"
        index.parent.mkdir(parents=True)
        index.write_text("not a current index")
        capture = self.dir / "capture"
        write_doc(capture / "Boot.jstg.json", "Boot")
        write_doc(self.closure / "Extra.jstg.json", "Extra")
        with patch.dict(os.environ, {ENV: str(capture)}), \
                patch.object(sys, "argv", ["closure", "--prefix", str(self.dir)]), \
                patch.object(jar, "ensure_testsuite_closure", return_value=self.closure), \
                patch.object(jar, "_resolve_java", side_effect=StopIteration), \
                redirect_stderr(StringIO()) as err:
            with self.assertRaises(StopIteration):
                jar.main()
            (capture / "Boot.jstg.json").unlink()
            self.assertEqual(jar.main(), 1)
            self.assertIn("holds no *.jstg.json", err.getvalue())

    def test_regression_explicit_ensure_ignores_legacy_docs_and_index(self):
        explicit = self.dir / "capture" / "docs"
        write_doc(explicit / "RealBoot.jstg.json", "RealBoot")
        write_doc(self.build / "boot-archive" / "docs" / "LegacyDocs.jstg.json",
                  "LegacyDocs")
        index = self.build / "boot-archive" / "bootlib.index.json"
        index.parent.mkdir(parents=True, exist_ok=True)
        index.write_text(json.dumps({"docs": [
            {"path": "docs/LegacyIndex.jstg.json"},
            {"path": "docs/LegacyDocs.jstg.json"}]}), encoding="utf-8")
        for name in ("RealBoot", "LegacyDocs", "LegacyIndex", "KeepMe"):
            write_doc(self.closure / f"{name}.jstg.json", name)
        with patch.dict(os.environ, {ENV: str(explicit)}):
            self._ensure(["RealBoot"])
        self.assertFalse((self.closure / "RealBoot.jstg.json").exists())
        self.assertTrue((self.closure / "LegacyDocs.jstg.json").exists())
        self.assertTrue((self.closure / "LegacyIndex.jstg.json").exists())
        self.assertTrue((self.closure / "KeepMe.jstg.json").exists())

    def test_regression_explicit_agreement_uses_only_explicit_hash(self):
        explicit = self.dir / "capture" / "docs"
        self._agree_setup(explicit, "good")
        write_doc(self.build / "demo-bootlib" / "docs" / "ModA.jstg.json",
                  "ModA", "stale")
        with patch.dict(os.environ, {ENV: str(explicit)}):
            self.assertEqual(btc.check_closure_agrees(self.build), [])

    def test_positive_no_env_keeps_legacy_ensure_and_agreement(self):
        index = self.build / "boot-archive" / "bootlib.index.json"
        index.parent.mkdir(parents=True, exist_ok=True)
        index.write_text(json.dumps({"docs": [
            {"path": "docs/LegacyBoot.jstg.json"}]}), encoding="utf-8")
        write_doc(self.closure / "LegacyBoot.jstg.json", "LegacyBoot")
        write_doc(self.closure / "KeepMe.jstg.json", "KeepMe")
        self._agree_setup(self.build / "boot-archive" / "docs", "good")
        with patch.dict(os.environ, {ENV: ""}):
            self._ensure(["LegacyBoot"])
            self.assertEqual(btc.check_closure_agrees(self.build), [])
        self.assertFalse((self.closure / "LegacyBoot.jstg.json").exists())
        self.assertTrue((self.closure / "KeepMe.jstg.json").exists())

    def test_negative_missing_or_empty_explicit_refused_both_seams(self):
        empty = self.dir / "empty-docs"
        empty.mkdir(parents=True)
        (empty / "README.txt").write_text("no documents", encoding="utf-8")
        # A borrowing-prone legacy tree that would pass if consulted.
        self._agree_setup(self.build / "boot-archive" / "docs", "good")
        for bad in (self.dir / "absent-docs", empty):
            with self.subTest(bad=bad), \
                    patch.dict(os.environ, {ENV: str(bad)}):
                mismatches = btc.check_closure_agrees(self.build)
                self.assertEqual(len(mismatches), 1)
                self.assertIn(f"{ENV}={bad}", mismatches[0])
                self.assertIn("holds no *.jstg.json documents", mismatches[0])
                self.assertIn("refusing to borrow", mismatches[0])
                with self.assertRaises(ValueError) as ctx:
                    self._ensure(["ModA"])
                self.assertIn(f"{ENV}={bad}", str(ctx.exception))
                self.assertIn("holds no *.jstg.json documents",
                              str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
