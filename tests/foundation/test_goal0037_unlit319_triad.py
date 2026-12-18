#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 unlit319 triad: bare ``-c`` single ``.lhs`` stays one-shot.

Regression: a bare ``-c BadLit.lhs`` whose literate preprocessor
fails must print the pinned one-shot diagnostic bare (the unlit
line, then the phase failure, no location).  Stock ``ghc -c``
without ``--make`` is OneShot, so the phase ``ProgramError``
reaches the driver bare; the capture's downsweep would envelop
it at synthetic ``file:1:1`` (the stock ``--make`` form).

Fix: ``production_argv`` omits the synthesized ``--make`` for
the narrow bare ``-c`` single-``. lhs`` shape (same exclusions
as the boot-sibling lane), and the capture's existing phase
hook transports a ``T_Unlit`` ``ProgramError`` from that sole
source, via a scoped internal exception, to the existing
``onLoadFailure`` handler -- before any envelope exists.

Positive (+): a valid literate file still compiles bare ``-c``.
Negative (-): explicit ``--make -c`` keeps the enveloped
``file:1:1`` form; multi-root, custom-output, ``-fno-code`` and
single-``.hs`` shapes keep the synthesized ``--make``; malformed
flags still refuse.  All installed runs go through
``production_argv`` translated in the land directory.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

BAD_LIT = (
    "This should not compile:\n"
    "\n"
    "\\end{code}\n"
    "\n"
    "> module BadLit where\n"
    "> main = putStr \"a\"\n")

GOOD_LIT = (
    "> module GoodLit where\n"
    "> x :: Int\n"
    "> x = 1\n")

BAD_LIT_STDERR = (
    "BadLit.lhs line 3: unlit: spurious \\end{code}\n\n"
    "`unlit' failed in phase `Literate pre-processor'."
    " (Exit code: 1)\n")


class Unlit319ProductionArgv(unittest.TestCase):
    """Pure translator shapes for the bare single-.lhs lane."""

    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="unlit319-argv-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"
        self.boot.write_bytes(b"jar")
        self.old = Path.cwd()
        self.addCleanup(os.chdir, self.old)
        os.chdir(self.dir)
        (self.dir / "BadLit.lhs").write_text(BAD_LIT)
        (self.dir / "GoodLit.lhs").write_text(GOOD_LIT)
        (self.dir / "Lonely.hs").write_text("module Lonely where\n")
        (self.dir / "dir.lhs").mkdir()

    def tail(self, args):
        got = argv_mod.production_argv(list(args), self.boot)
        self.assertEqual(got[:4], ["--target=jvm", "--rts-abi=production",
                                   "--boot-jar", str(self.boot)])
        return got[4:]

    def test_regression_bare_c_single_lhs_omits_make(self):
        self.assertEqual(self.tail(["-c", "Lonely.hs"]),
                         ["-c", "Lonely.hs"])
        self.assertEqual(self.tail(["-c", "BadLit.lhs"]),
                         ["-c", "BadLit.lhs"])
        self.assertEqual(self.tail(["-c", "GoodLit.lhs"]),
                         ["-c", "GoodLit.lhs"])

    def test_positive_i_operand_and_keep_hi_shapes(self):
        # An -i operand ending in .lhs is an import path, never a
        # second root; keep-hi retention already omits --make.
        self.assertEqual(self.tail(["-c", "-i", "dir.lhs", "BadLit.lhs"]),
                         ["-c", "-i", "dir.lhs", "BadLit.lhs"])
        self.assertEqual(self.tail(["-c", "BadLit.lhs", "-keep-hi-files"]),
                         ["-c", "BadLit.lhs", "-keep-hi-files"])

    def test_negative_other_shapes_keep_make(self):
        kept = [
            ["--make", "-c", "BadLit.lhs"],
            ["-c", "BadLit.lhs", "GoodLit.lhs"],
            ["-c", "BadLit.lhs", "-hidir", "hi"],
            ["-c", "BadLit.lhs", "-odir", "obj"],
            ["-c", "BadLit.lhs", "-fno-code"],
        ]
        for args in kept:
            with self.subTest(args=args):
                got = argv_mod.production_argv(list(args), self.boot)
                self.assertEqual(got[0], "--make")

    def test_negative_malformed_flags_refuse(self):
        bad = [
            ["-c"],
            ["-c", "BadLit.lhs", "-odir"],
            ["-c", "BadLit.lhs", "--make", "--make"],
            ["-c", "BadLit.lhs", "-frobnicate"],
        ]
        for args in bad:
            with self.subTest(args=args):
                with self.assertRaises(ValueError):
                    argv_mod.production_argv(list(args), self.boot)


class Unlit319Installed(InstalledCompilerFixture):
    """Installed lane via production_argv: bare -c prints as stock."""

    def _translate(self, land, args):
        old = Path.cwd()
        try:
            os.chdir(land)
            return argv_mod.production_argv(
                list(args), self.libexec / "boot.jar")
        finally:
            os.chdir(old)

    def _run(self, land, args):
        if self.hits.exists():
            self.hits.unlink()
        translated = self._translate(land, args)
        res = subprocess.run([str(self.ghc), *translated], cwd=land,
                             env=self.child, timeout=900,
                             capture_output=True)
        self.assertFalse(self.hits.exists())
        return translated, res

    def _land(self, name, filename, body):
        land = self.workdir(name)
        (land / filename).write_text(body)
        return land

    def test_regression_installed_bare_c_failed_unlit_is_bare(self):
        land = self._land("unlit319bad", "BadLit.lhs", BAD_LIT)
        translated, res = self._run(land, ["-c", "BadLit.lhs"])
        self.assertNotIn("--make", translated)
        self.assertNotEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(res.stdout, b"")
        self.assertEqual(res.stderr.decode("utf-8", "replace"),
                         BAD_LIT_STDERR)
        self.assertEqual(list(land.rglob("*.jar")), [])

    def test_positive_installed_bare_c_valid_literate_compiles(self):
        land = self._land("unlit319good", "GoodLit.lhs", GOOD_LIT)
        translated, res = self._run(land, ["-c", "GoodLit.lhs"])
        self.assertNotIn("--make", translated)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertTrue(list(land.rglob("*.jar")), res.stderr[-1000:])

    def test_negative_installed_explicit_make_keeps_envelope(self):
        land = self._land("unlit319make", "BadLit.lhs", BAD_LIT)
        translated, res = self._run(land, ["--make", "-c", "BadLit.lhs"])
        self.assertIn("--make", translated)
        self.assertNotEqual(res.returncode, 0, res.stderr[-2000:])
        err = (res.stderr + res.stdout).decode("utf-8", "replace")
        self.assertIn("unlit: spurious", err)
        self.assertIn("BadLit.lhs:1:1:", err)
        self.assertEqual(list(land.rglob("*.jar")), [])


if __name__ == "__main__":
    unittest.main()
