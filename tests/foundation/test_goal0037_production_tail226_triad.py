#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 tail226 triad: linked patError sibling shadows absent-LF row.

Regression: unmolested T9783 MSTG text (patError absent/other/lifted,
no linked bind) resumes through the supported production pipe
(--from-mstg --dump-bmstg, then --from-bmstg --to-target=jvm, the
pipeboot87 route) and runs 42/44. Positive: three-arm variant runs
46/42 over the same branch. Negative: the real multi-module fixture
in JvmProductionBootplan34Check (host ghc, -i codegen/mstg/driver/
jstg) links an int-returning caller carrying the singleton absent
external to a same-run sibling binding the exact wired patError
identity (archive signature agreed, returning lifted constructor
body, no dead-end proof, sibling module class disjoint from the
archive class). Linked-definition precedence forbids inheriting
bottom status from the absent-LF archive row, so the tail call
refuses with "result shape mismatch in tail call" and neither an
archive-conflict nor a class-overlap diagnostic fires. Removing
the notLinked guard makes that fixture compile, so the built
Check (caller-alone and sibling-alone pass) catches its removal.
Fixture inherited from installedcold78.
"""
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
HS = ROOT / "native-hs"
HOST_GHC = os.environ.get("GHC_JVM_HOST_GHC") or shutil.which("ghc")
CHECK = HS / "mstg" / "JvmProductionBootplan34Check.hs"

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

    def resume(self, land, text):
        binary = self.pipe(["--from-mstg", "-", "--dump-bmstg", "-", *self.flags()],
                           text, land)
        self.assertEqual(binary.returncode, 0, binary.stderr[-2000:])
        self.assertTrue(binary.stdout.startswith(b"BMSTG\x03"), binary.stdout[:8])
        result = self.pipe(["--from-bmstg", "-", *self.flags(), "--to-target=jvm"],
                           binary.stdout, land)
        self.assertEqual(result.returncode, 0, result.stderr[-2000:])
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

    @unittest.skipUnless(HOST_GHC, "requires host GHC")
    def test_negative_linked_sibling_shadows_absent_row(self):
        source = CHECK.read_text(encoding="utf-8")
        for needle in ('"GHC.Internal.Control.Exception.Base" "v" "patError"',
                       'MstgExternal patErrId 1 "absent" "other" (Just [MstgRep "lifted"]) Nothing',
                       'lowerProductionArchiveWith [patErrManifest, cafManifest] [patCaller, patSibling]',
                       '"result shape mismatch in tail call"',
                       'mkModX "tu" "GHC.Internal.Control.Exception.Base"'):
            self.assertIn(needle, source)
        with tempfile.TemporaryDirectory(prefix="tail226-", dir=self.cwd) as td:
            binary = Path(td) / "check"
            includes = [f"-i{HS / part}" for part in ("codegen", "mstg", "driver", "jstg")]
            build = subprocess.run(
                [HOST_GHC, "--make", "-O0", "-outputdir", td, "-o", str(binary),
                 *includes, str(CHECK)],
                cwd=ROOT, capture_output=True, text=True, timeout=900)
            self.assertEqual(build.returncode, 0, build.stderr[-4000:])
            run = subprocess.run([str(binary)], cwd=td, capture_output=True,
                                 text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
            self.assertEqual(run.stdout, "JvmProductionBootplan34Check ok=17\n")


if __name__ == "__main__":
    unittest.main()
