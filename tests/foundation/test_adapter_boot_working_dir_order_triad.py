#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Adapter triad: .hs-boot gate uses the FINAL -working-dir.

Regression: a .hs-boot positional appearing before -working-dir was
checked inline against the invocation directory, although the pinned
frontend offsets every relative input by the final working directory
(``setWorkingDirectory`` overwrites; ``augmentByWorkingDirectory``
joins the offset exactly once).  Legality and bytes must therefore
come from the final effective directory, whatever the token order.

Positive (+): source-before-flag rides when the file is valid UTF-8
only under the final directory; last -working-dir wins; absolute
boot paths are checked as-is under augment semantics.
Negative (-): no invocation-directory fallback (only-cwd or
cwd-valid/sub-bad bytes refuse), escaping -working-dir values after
the source refuse, and boot without -c still refuses.
"""
from __future__ import annotations

import os
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402

GOOD = "module Only where\ndata T\n"
BAD = b"\xff\xfe module Only"


class BootWorkingDirOrderTriad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="bootarg57-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.sub = self.dir / "sub"
        self.sub.mkdir()
        self.old_cwd = Path.cwd()
        self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)

    # Regression: source precedes -working-dir; file only under sub.
    def test_regression_source_before_working_dir_uses_final_dir(self):
        (self.sub / "Only.hs-boot").write_text(GOOD)
        for args in (["-c", "Only.hs-boot", "-working-dir", "sub"],
                     ["Only.hs-boot", "-c", "-working-dir=sub"],
                     ["-c", "Only.hs-boot", "-working-dir=sub"]):
            with self.subTest(args=args):
                self.assertIn("Only.hs-boot",
                              adapter.compile_arguments(list(args)))

    # Regression: bytes come from the final dir, not the cwd copy.
    def test_regression_bytes_from_final_dir_when_source_first(self):
        (self.dir / "Only.hs-boot").write_bytes(BAD)
        (self.sub / "Only.hs-boot").write_text(GOOD)
        got = adapter.compile_arguments(
            ["-c", "Only.hs-boot", "-working-dir", "sub"])
        self.assertIn("Only.hs-boot", got)

    def test_positive_final_dir_exactly_once_and_last_wins(self):
        (self.sub / "Only.hs-boot").write_text(GOOD)
        (self.sub / "Other.hs-boot").write_text(GOOD)
        calls = []
        orig = adapter._boot_source_ok

        def counting(path, working_dir=None):
            calls.append((path, working_dir))
            return orig(path, working_dir)

        adapter._boot_source_ok = counting
        try:
            got = adapter.compile_arguments(
                ["-c", "Only.hs-boot", "Other.hs-boot",
                 "-working-dir", "wrong", "-working-dir", "sub"])
        finally:
            adapter._boot_source_ok = orig
        self.assertIn("Other.hs-boot", got)
        self.assertEqual(calls, [("Only.hs-boot", "sub"),
                                 ("Other.hs-boot", "sub")])

    def test_positive_absolute_boot_path_checked_as_is(self):
        outside = self.dir / "elsewhere"
        outside.mkdir()
        target = outside / "Abs.hs-boot"
        target.write_text(GOOD)
        got = adapter.compile_arguments(
            ["-c", str(target), "-working-dir", "sub"])
        self.assertIn(str(target), got)

    def test_positive_pinned_frontend_offset_semantics_static(self):
        session = (adapter.PINNED_SOURCE
                   / "compiler/GHC/Driver/Session.hs")
        if not session.is_file():
            self.skipTest("pinned source not present")
        text = session.read_text(encoding="utf-8")
        self.assertIn("setWorkingDirectory p d = d { workingDirectory =  Just p }",
                      text)
        self.assertIn("isRelative fp, Just offset <- workingDirectory dflags "
                      "= offset </> fp", text)

    def test_negative_no_invocation_dir_fallback(self):
        (self.dir / "Only.hs-boot").write_text(GOOD)
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(
                ["-c", "Only.hs-boot", "-working-dir", "sub"])

    def test_negative_bad_bytes_under_final_dir_refuse(self):
        (self.dir / "Only.hs-boot").write_text(GOOD)
        (self.sub / "Only.hs-boot").write_bytes(BAD)
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(
                ["-c", "Only.hs-boot", "-working-dir", "sub"])

    def test_negative_last_working_dir_wins_refuses(self):
        (self.sub / "Only.hs-boot").write_text(GOOD)
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(
                ["-c", "Only.hs-boot", "-working-dir", "sub",
                 "-working-dir", "wrong"])

    def test_negative_escaping_working_dir_after_source_refuses(self):
        (self.dir / "Only.hs-boot").write_text(GOOD)
        for args in (["-c", "Only.hs-boot", "-working-dir", "../outside"],
                     ["-c", "Only.hs-boot", "-working-dir", ".."],
                     ["-c", "Only.hs-boot", "-working-dir=/abs"],
                     ["-c", "Only.hs-boot", "-working-dir="]):
            with self.subTest(args=args):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(args))

    def test_negative_boot_without_compile_only_still_refuses(self):
        (self.sub / "Only.hs-boot").write_text(GOOD)
        with self.assertRaises(adapter.AdapterError) as ctx:
            adapter.compile_arguments(
                ["Only.hs-boot", "-working-dir", "sub"])
        self.assertIn("compile-only", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
