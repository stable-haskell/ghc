#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 tail226 triad: linked patError sibling shadows absent-LF row.

Regression: unmolested T9783 MSTG text (patError absent/other/lifted,
no linked bind) resumes through --from-mstg --to-target=jvm and runs
42/44. Positive: three-arm variant runs 46/42 over the same branch.
Negative: forge a same-run top bind with the exact wired patError
identity and canonical arity/reps (passes the archive-signature
sibling check) but a returning body -- var of its Addr# formal, no
dead_end proof. Linked-definition precedence forbids inheriting
bottom status from the absent-LF archive row, so the Int# worker's
tail call refuses with "result shape mismatch in tail call" and no
jar bytes are emitted. Removing the notLinked guard makes the
forged input compile, so this test catches that removal.
Fixture inherited from installedcold78.
"""
import subprocess
import unittest

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

REGRESSION_SOURCE = """{-# LANGUAGE PatternSynonyms, MagicHash #-}
module Main where

import GHC.Base

pattern P1 <- 0
pattern P2 <- 1

f :: Int -> Int#
f P1 = 42#
f P2 = 44#

main = do
    print $ I# (f 0)
    print $ I# (f 1)
"""

POSITIVE_SOURCE = """{-# LANGUAGE PatternSynonyms, MagicHash #-}
module Main where

import GHC.Base

pattern P1 <- 0
pattern P2 <- 1
pattern P3 <- 2

f :: Int -> Int#
f P1 = 42#
f P2 = 44#
f P3 = 46#

main = do
    print $ I# (f 2)
    print $ I# (f 0)
"""

FORGED_BIND = b"""    (bind-group
      patError
      (binds
        (bind
          (binder
            (ident "ghc-internal" "GHC.Internal.Control.Exception.Base" "v" "patError" - -)
            (reps "lifted")
            t)
          (closure
            "reentrant"
            "dont-care"
            (free)
            (args
              (binder
                (ident - - "v" "pe_arg" - 0)
                (reps "addr")
                -))
            (var
              (ident - - "v" "pe_arg" - 0))
            (reps "lifted")
            -))))
"""


class Tail226(InstalledCompilerFixture):
    def flags(self):
        return ["--rts-abi=production", f"--boot-jar={self.libexec / 'boot.jar'}",
                "--entry", "main"]

    def pipe(self, args, data, land):
        if self.hits.exists():
            self.hits.unlink()
        result = subprocess.run([str(self.ghc), *args], input=data, cwd=land,
                                env=self.child, capture_output=True, timeout=900)
        self.assertFalse(self.hits.exists(), "poisoned tool invoked")
        return result

    def emit(self, name, source):
        land = self.cwd / name
        land.mkdir(parents=True, exist_ok=True)
        (land / "Main.hs").write_text(source, encoding="utf-8")
        result = self.pipe(["--dump-mstg", "-", *self.flags(), "Main.hs"], b"", land)
        self.assertEqual(result.returncode, 0, result.stderr[-2000:])
        self.assertIn(b'"patError"', result.stdout)
        return land, result.stdout

    def resume(self, land, text, ok=True):
        result = self.pipe(["--from-mstg", "-", *self.flags(), "--to-target=jvm"],
                           text, land)
        self.assertEqual(result.returncode == 0, ok, result.stderr[-2000:])
        if not ok:
            self.assertEqual(result.stdout, b"")
            return result
        self.assertTrue(result.stdout.startswith(b"PK\x03\x04"), result.stdout[:16])
        jar = land / "Resumed.jar"
        jar.write_bytes(result.stdout)
        return self.run_jar(jar)

    def test_regression_unlinked_wired_row_resumes(self):
        land, text = self.emit("regression", REGRESSION_SOURCE)
        result = self.resume(land, text)
        self.assertEqual((result.returncode, result.stderr), (0, b""), result.stderr)
        self.assertEqual(result.stdout, b"42\n44\n")

    def test_positive_three_arm_resumes(self):
        land, text = self.emit("three-arm", POSITIVE_SOURCE)
        result = self.resume(land, text)
        self.assertEqual((result.returncode, result.stderr), (0, b""), result.stderr)
        self.assertEqual(result.stdout, b"46\n42\n")

    def test_negative_linked_sibling_shadows_absent_row(self):
        land, text = self.emit("linked-sibling", REGRESSION_SOURCE)
        self.assertEqual(text.count(b"(items\n"), 1)
        forged = text.replace(b"(items\n", b"(items\n" + FORGED_BIND, 1)
        result = self.resume(land, forged, ok=False)
        self.assertIn(b"result shape mismatch in tail call", result.stderr)
        self.assertNotIn(b"conflicts with precompiled archive", result.stderr)


if __name__ == "__main__":
    unittest.main()
