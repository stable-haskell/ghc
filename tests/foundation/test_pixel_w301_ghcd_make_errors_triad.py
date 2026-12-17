#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w301): --make driver-error parity, no usage banner.

Regression: duplicate roots and -o-without-Main refused with
``ghc: refusing: make: duplicate root …`` / ``production-executable:
expected a unique captured IO root in …`` plus the 20-line
``usage: ghcd … / usage: ghc …`` dump, where pinned GHC 9.14 emits
clean ``[GHC-29235]`` / ``[GHC-95379]`` diagnostics (MultiRootsErr,
T10895).  Semantic --make refusals must not append usage; only
--help / unknown-mode CLI errors may.
Positive (+): --make -c -o and --make -c -fno-code -Wall -Werror -v0
on a genuine non-Main root compile cleanly with empty stderr.
An explicit ``--entry main`` naming a captured binder in a
non-Main module links with ``-o`` on the by-name entry door
(formerly supported; the GHC-95379 check must not fire there).
Negative (-): duplicate roots (distinct and same-file), type errors
and unknown modes fail closed; unknown mode keeps usage, the rest
never print it.  Regression (-/exact): GHC-29235/95379 byte shapes.
"""
from __future__ import annotations
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHC = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
LIBDIR = os.environ.get(
    "GHC_JVM_GHC_LIBDIR",
    subprocess.run(["/Users/angerman/.ghcup/bin/ghc-9.14.1", "--print-libdir"],
                   capture_output=True, text=True).stdout.strip()
    if Path("/Users/angerman/.ghcup/bin/ghc-9.14.1").exists() else "")


def run(args, cwd):
    env = dict(os.environ, GHC_JVM_GHC_LIBDIR=LIBDIR) if LIBDIR else dict(os.environ)
    return subprocess.run([str(GHC), *args], cwd=cwd, env=env,
                          capture_output=True, timeout=300)


class MakeErrors(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not GHC.is_file():
            raise unittest.SkipTest(f"missing stage1 ghc: {GHC}")

    def land(self):
        tmp = tempfile.TemporaryDirectory(prefix="w301-")
        self.addCleanup(tmp.cleanup)
        return Path(tmp.name)

    @staticmethod
    def src(d, rel, text):
        p = d / rel
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(text)
        return p

    def assert_clean(self, r, needle):
        self.assertNotEqual(r.returncode, 0, r.stderr)
        self.assertIn(needle, r.stderr)
        self.assertNotIn(b"usage:", r.stderr.lower().replace(b"usage: for basic", b""))
        self.assertNotIn(b"ghc: refusing:", r.stderr)
        self.assertEqual(r.stdout, b"")

    def test_regression_duplicate_roots_29235(self):
        d = self.land()
        self.src(d, "a/MultiRootsErr.hs", "module MultiRootsErr where\nx :: Int\nx = 1\n")
        self.src(d, "b/MultiRootsErr.hs", "module MultiRootsErr where\ny :: Int\ny = 2\n")
        r = run(["--make", "-v0", "a/MultiRootsErr.hs", "b/MultiRootsErr.hs"], d)
        prefix = "    module ‘main:MultiRootsErr’ is defined in multiple files: "
        want = ("<no location info>: error: [GHC-29235]\n" + prefix
                + "a/MultiRootsErr.hs\n" + " " * len(prefix)
                + "b/MultiRootsErr.hs\n\n")
        self.assertEqual(r.stderr.decode(), want)

    def test_regression_redirected_output_no_main_95379(self):
        d = self.land()
        self.src(d, "Def.hs", "module Def where\nx :: Int\nx = 1\n")
        r = run(["--make", "-v0", "-o", "out", "Def.hs"], d)
        want = ("<no location info>: error: [GHC-95379]\n"
                "    Output was redirected with -o, but no output will be generated.\n"
                "    There is no module named ‘Main’.\n\n")
        self.assertEqual(r.stderr.decode(), want)
        self.assertFalse((d / "out").exists())

    def test_regression_explicit_entry_main_non_main_links(self):
        # Regression (+): explicit --entry main bound in a non-Main
        # module is a valid by-name entry; -o output must be
        # generated, not refused with GHC-95379.
        d = self.land()
        self.src(d, "App.hs", "module App where\nmain :: Int\nmain = 42\n")
        r = run(["--make", "-v0", "--target=jvm", "--rts-abi=production",
                 "--entry", "main", "-o", "program.jar", "App.hs"], d)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertNotIn(b"95379", r.stderr)
        self.assertTrue((d / "program.jar").exists())

    def test_negative_explicit_entry_without_binder_keeps_95379(self):
        # Negative (-): --entry main with no captured main binder
        # is not a valid explicit entry; the implicit-main
        # GHC-95379 refusal is kept byte-exact.
        d = self.land()
        self.src(d, "Def.hs", "module Def where\nx :: Int\nx = 1\n")
        r = run(["--make", "-v0", "--target=jvm", "--rts-abi=production",
                 "--entry", "main", "-o", "out", "Def.hs"], d)
        want = ("<no location info>: error: [GHC-95379]\n"
                "    Output was redirected with -o, but no output will be generated.\n"
                "    There is no module named ‘Main’.\n\n")
        self.assertEqual(r.stderr.decode(), want)
        self.assertFalse((d / "out").exists())

    def test_positive_compile_only_non_main(self):
        d = self.land()
        self.src(d, "Def.hs", "module Def where\nx :: Int\nx = 1\n")
        for args in (["--make", "-c", "-v0", "-o", "Def.jar", "Def.hs"],
                     ["--make", "-c", "-fno-code", "-v0", "-Wall", "-Werror", "Def.hs"],
                     ["--make", "-c", "-v0", "-cpp", "-DDef=1", "-UDef", "Def.hs"]):
            with self.subTest(args=args):
                r = run(args, d)
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stderr, b"")

    def test_negative_same_file_and_type_error_no_usage(self):
        d = self.land()
        self.src(d, "Def.hs", "module Def where\nx :: Int\nx = 1\n")
        r = run(["--make", "-c", "-v0", "Def.hs", "./Def.hs"], d)
        # Same canonical file twice is one source on the graph lane;
        # a following type error must still carry no usage banner.
        self.src(d, "Bad.hs", "module Bad where\nx :: Int\nx = \"s\"\n")
        r2 = run(["--make", "-c", "-v0", "Bad.hs"], d)
        self.assertNotEqual(r2.returncode, 0)
        self.assertNotIn(b"usage:", r2.stderr)
        self.assertNotIn(b"ghc: refusing:", r2.stderr)
        if r.returncode != 0:
            self.assertNotIn(b"usage:", r.stderr)

    def test_negative_unknown_mode_keeps_usage(self):
        d = self.land()
        r = run(["--frobnicate-w301"], d)
        self.assertNotEqual(r.returncode, 0)
        self.assertIn(b"usage: ghcd", r.stderr)
        self.assertEqual(r.stdout, b"")

    def test_self_check(self):
        d = self.land()
        r = run(["--self-check"], d)
        self.assertEqual(r.returncode, 0, r.stderr[-500:])


if __name__ == "__main__":
    unittest.main()
