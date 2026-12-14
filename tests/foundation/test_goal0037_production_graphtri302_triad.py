#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""One pinned production --make -c graph for every root.

Regression: upstream driver/T20030/test6 (four UOL roots, -v1) is one
upsweep. Its unmodified golden is the compiler stdout and the error
channel stays empty. Positive (+): two disjoint roots share one
dependency under explicit -v0; each root JAR is a real class archive
of that root plus the shared module and not the other root. Negative
(-): one module name from two paths refuses and leaves no artifacts.
"""
from __future__ import annotations

import os
import subprocess
import unittest
import zipfile
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

UPSTREAM = Path(os.environ.get(
    "GHC_JVM_GHC_SRC",
    "/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src",
)) / "testsuite/tests/driver/T20030/test6"
ROOTS = ("UOL1_1.hs", "UOL1_2.hs", "UOL1.hs", "UOL2.hs")
FILES = (
    "L1.hs", "L1.hs-boot", "L1_1.hs", "L1_2.hs",
    "L2.hs", "L2.hs-boot", "L2_1.hs", "L2_2.hs", *ROOTS,
)
SHARED = b"module Shared where\nshared :: Int\nshared = 1\n"
LEFT = b"module Left where\nimport Shared\nleft :: Int\nleft = shared\n"
RIGHT = b"module Right where\nimport Shared\nright :: Int\nright = shared\n"
DOOR = ("--make", "--target=jvm", "--rts-abi=production", "--boot-jar")


class ProductionGraphTri302(InstalledCompilerFixture):
    def compile_roots(self, land, verb, roots):
        if self.hits.exists():
            self.hits.unlink()
        argv = [*DOOR, str(self.libexec / "boot.jar"), "-c", verb, *roots]
        proc = subprocess.run(
            [str(self.ghc), *argv], cwd=land, env=self.child,
            timeout=900, capture_output=True)
        self.assertFalse(self.hits.exists(), "poisoned tool invoked")
        return proc

    def copy_test6(self, land):
        for name in (*FILES, "T20030_test6.stderr"):
            src = UPSTREAM / name
            self.assertTrue(src.is_file(), src)
            if name.endswith(".stderr"):
                continue
            (land / name).write_bytes(src.read_bytes())

    def classes(self, jar):
        self.assertEqual(jar.read_bytes()[:4], b"PK\x03\x04", jar.name)
        found = set()
        with zipfile.ZipFile(jar) as zf:
            for name in zf.namelist():
                if not name.endswith(".class"):
                    continue
                body = zf.read(name)
                self.assertTrue(body.startswith(b"\xca\xfe\xba\xbe"), name)
                found.add(Path(name).name[:-len(".class")].split("$", 1)[0])
        return found

    def test_regression_t20030_test6_one_graph(self):
        land = self.cwd / "t20030"
        land.mkdir()
        self.copy_test6(land)
        expected = (UPSTREAM / "T20030_test6.stderr").read_bytes()
        self.assertTrue(expected.startswith(b"[ 1 of 12] Compiling L1[boot]"))
        self.assertIn(b"[12 of 12] Compiling UOL2", expected)
        proc = self.compile_roots(land, "-v1", ROOTS)
        self.assertEqual(proc.returncode, 0, proc.stderr[-1500:])
        self.assertEqual(proc.stdout, expected)
        self.assertEqual(proc.stderr, b"")
        for stem in ("UOL1_1", "UOL1_2", "UOL1", "UOL2"):
            self.classes(land / f"{stem}.jar")

    def test_positive_disjoint_roots_share_dependency_quiet(self):
        land = self.cwd / "pair"
        land.mkdir()
        (land / "Shared.hs").write_bytes(SHARED)
        (land / "Left.hs").write_bytes(LEFT)
        (land / "Right.hs").write_bytes(RIGHT)
        proc = self.compile_roots(land, "-v0", ["Left.hs", "Right.hs"])
        self.assertEqual(proc.returncode, 0, proc.stderr[-1500:])
        self.assertEqual(proc.stdout, b"")
        self.assertEqual(proc.stderr, b"")
        left, right = self.classes(land / "Left.jar"), self.classes(land / "Right.jar")
        self.assertTrue({"Left", "Shared"} <= left, sorted(left))
        self.assertNotIn("Right", left)
        self.assertTrue({"Right", "Shared"} <= right, sorted(right))
        self.assertNotIn("Left", right)
        self.assertFalse((land / "Shared.jar").exists())

    def test_negative_duplicate_module_different_paths(self):
        land = self.cwd / "dup"
        (land / "a").mkdir(parents=True)
        (land / "b").mkdir()
        (land / "a" / "Dup.hs").write_bytes(b"module Dup where\nx :: Int\nx = 1\n")
        (land / "b" / "Dup.hs").write_bytes(b"module Dup where\nx :: Int\nx = 2\n")
        proc = self.compile_roots(land, "-v1", ["a/Dup.hs", "b/Dup.hs"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn(b"GHC-29235", proc.stderr)
        self.assertIn(b"Dup", proc.stderr)
        self.assertIn(b"is defined in multiple files: a/Dup.hs b/Dup.hs", proc.stderr)
        self.assertEqual(proc.stdout, b"")
        self.assertEqual(list(land.rglob("*.jar")), [])
        self.assertEqual(list(land.rglob("*.o")), [])
        self.assertEqual(list(land.rglob("*.o-boot")), [])
        self.assertEqual(list(land.rglob("*.hi")), [])


if __name__ == "__main__":
    unittest.main()
