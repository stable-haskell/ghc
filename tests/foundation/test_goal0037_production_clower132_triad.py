#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 clower132 triad: checked C only via an explicit .c file.

The production --make boot-jar door never reads an ambient
GHC_JVM_CHECKED_C_BINDING. Its sole checked-C authority is one
explicit bare plain .c positional beside its .hs root, validated at
the door when present.

Regression: a pinned-style probe compiled through the real door with
only the ambient binding set (no .c anywhere) -- that leak is fixed.
Positive (+): the real pinned T23034 sources compile to a non-empty
jar with the explicit T23034_c.c counterpart and no ambient binding.
Negative (-): env-only, changed .c source, changed header, foreign
signature mismatch (each even with a correct ambient binding present),
multiple/non-bare .c tokens, and a missing --entry all refuse
fail-closed and write no jar. Behavioural: drives the real installed
compiler on staged temp sources; skipped (not passed) when the
installed assets or pinned T23034 sources are absent.
"""
from __future__ import annotations
import json, os, shutil, subprocess, tempfile, unittest
from pathlib import Path

def _env(*names):
    for n in names:
        v = os.environ.get(n)
        if v:
            return v
    return None

GHC = _env("G37_INSTALLED_GHC", "GHC_JVM_EXE_GHC")
BOOT = _env("G37_BOOT_JAR", "GHC_JVM_PRODUCTION_BOOT_JAR")
INDEX = _env("G37_TEST_C_INDEX", "GHC_JVM_TEST_C_INDEX")
PINNED = Path(os.environ.get(
    "G37_T23034_DIR",
    "/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src"
    "/testsuite/tests/codeGen/should_run"))
AMBIENT = "GHC_JVM_CHECKED_C_BINDING"

class CheckedCTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        needed = [PINNED / n for n in
                  ("T23034.hs", "T23034.h", "T23034_c.c")]
        if not (GHC and BOOT and INDEX) or not all(p.is_file() for p in needed):
            raise unittest.SkipTest(
                "need installed ghc, boot jar, GHC_JVM_TEST_C_INDEX "
                "manifest and pinned T23034 sources")
        lib = json.loads(Path(INDEX).read_text())["libraries"]
        lib = next(row for row in lib if "T23034_c.c" in row["sources"])
        symbol, sig = next(iter(lib["symbols"].items()))
        cls.binding = f"{lib['sha256']}:{symbol}:{sig}"
        cls.pristine = {p.name: p.read_text() for p in needed}
        cls.tmp = Path(tempfile.mkdtemp(prefix="clower132-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)

    def _stage(self, name, hs=None, c=None, h=None):
        d = self.tmp / name
        d.mkdir()
        (d / "T23034.hs").write_text(
            self.pristine["T23034.hs"] if hs is None else hs)
        (d / "T23034.h").write_text(
            self.pristine["T23034.h"] if h is None else h)
        (d / "T23034_c.c").write_text(
            self.pristine["T23034_c.c"] if c is None else c)
        return d

    def _compile(self, d, tokens, ambient=None, entry=True):
        out = d / "out.jar"
        env = {k: v for k, v in os.environ.items() if k != AMBIENT}
        env["GHC_JVM_TEST_C_INDEX"] = INDEX
        if ambient is not None:
            env[AMBIENT] = ambient
        args = [GHC, "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", BOOT]
        if entry:
            args += ["--entry", "main"]
        args += ["-o", str(out)] + tokens
        res = subprocess.run(args, cwd=str(d), env=env,
                             capture_output=True, text=True, timeout=600)
        return res, out

    def _refused(self, res, out):
        self.assertNotEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertFalse(out.exists())

    def test_positive_explicit_c_no_ambient_compiles(self):
        d = self._stage("ok")
        res, out = self._compile(d, ["T23034.hs", "T23034_c.c"])
        self.assertEqual(res.returncode, 0, res.stderr[-3000:])
        self.assertTrue(out.is_file() and out.stat().st_size > 0)

    def test_regression_env_only_no_c_refused(self):
        d = self._stage("envonly")
        res, out = self._compile(d, ["T23034.hs"], ambient=self.binding)
        self._refused(res, out)

    def test_negative_no_ambient_no_c_refused(self):
        d = self._stage("plain")
        res, out = self._compile(d, ["T23034.hs"])
        self._refused(res, out)

    def test_negative_changed_c_source_refused_even_with_ambient(self):
        bad = self.pristine["T23034_c.c"].replace("0L + b", "0L + b + 1")
        d = self._stage("badc", c=bad)
        res, out = self._compile(d, ["T23034.hs", "T23034_c.c"],
                                 ambient=self.binding)
        self._refused(res, out)

    def test_negative_changed_header_refused_even_with_ambient(self):
        bad = self.pristine["T23034.h"].replace("signed char", "signed int")
        d = self._stage("badh", h=bad)
        res, out = self._compile(d, ["T23034.hs", "T23034_c.c"],
                                 ambient=self.binding)
        self._refused(res, out)

    def test_negative_signature_mismatch_refused_even_with_ambient(self):
        hs = self.pristine["T23034.hs"].replace("CLong", "CInt")
        d = self._stage("badsig", hs=hs)
        res, out = self._compile(d, ["T23034.hs", "T23034_c.c"],
                                 ambient=self.binding)
        self._refused(res, out)

    def test_ordinary_haskell_needs_no_companion(self):
        pure = "module Main where\nmain = print (42 :: Int)\n"
        d = self._stage("unused", hs=pure)
        res, out = self._compile(d, ["T23034.hs", "T23034_c.c"], self.binding)
        self._refused(res, out)
        self.assertIn("not used by any lowered foreign call", res.stderr)
        res, out = self._compile(d, ["T23034.hs"], self.binding)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertTrue(out.is_file())

    def test_negative_shape_refusals_even_with_ambient(self):
        cases = {
            "twoc": (["T23034.hs", "T23034_c.c", "T23034_c.c"], True),
            "nonbare": (["T23034.hs", "./T23034_c.c"], True),
            "noentry": (["T23034.hs", "T23034_c.c"], False),
        }
        for name, (tokens, entry) in cases.items():
            with self.subTest(name=name):
                d = self._stage(name)
                res, out = self._compile(d, tokens, ambient=self.binding,
                                         entry=entry)
                self._refused(res, out)

if __name__ == "__main__":
    unittest.main()
