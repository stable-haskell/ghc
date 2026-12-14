#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 capture303: one no-link load and real -odir progress.

Regression: ``--make -c -v1 -odir`` used to print scratch
``ghc-capture-*/obj`` paths (module objects, because the session
object directory is set). The batch messager must show that user
directory once, including ``.o-boot``, with no Linking line and no
physical object file.
Positive: the same graph with no ``-odir`` prints source-basename
objects (``B.hs`` -> ``B.o``, not ``Widget.o``) from one load.
Negative: two files claiming one module, with ``-odir``, refuse and
leave that directory empty.
"""
from __future__ import annotations
import subprocess, zipfile
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

BOOT = "module A(T) where\ndata T\n"
A_HS = "module A(T) where\nimport Widget (token)\ndata T = T\nkeep :: T\nkeep = token\n"
B_HS = "module Widget(token) where\nimport {-# SOURCE #-} A(T)\ntoken :: T\ntoken = undefined\n"


class Capture303Triad(InstalledCompilerFixture):
    def cycle(self, tag):
        work = self.cwd / tag
        work.mkdir()
        (work / "A.hs-boot").write_text(BOOT, encoding="utf-8")
        (work / "A.hs").write_text(A_HS, encoding="utf-8")
        (work / "B.hs").write_text(B_HS, encoding="utf-8")
        return work

    def compile_roots(self, work, extra):
        if self.hits.exists():
            self.hits.unlink()
        argv = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "-c", "-v1", *extra]
        proc = subprocess.run([str(self.ghc), *argv], cwd=work, env=self.child,
                              timeout=900, capture_output=True)
        self.assertFalse(self.hits.exists(), "poisoned tool ran")
        return proc

    def assert_progress(self, proc, total, needles):
        progress, diagnostics = proc.stdout, proc.stderr
        self.assertEqual(proc.returncode, 0, diagnostics[-1600:])
        self.assertNotIn(b"Compiling", diagnostics)
        self.assertNotIn(b"Linking", diagnostics + progress)
        self.assertNotIn(b"ghc-capture", diagnostics + progress)
        self.assertEqual(progress.count(b"[1 of "), 1, progress)
        self.assertIn(f"[{total} of {total}]".encode(), progress)
        self.assertNotIn(f"[{total + 1} of".encode(), progress)
        self.assertIn(b"A[boot]", progress)
        for needle in needles:
            self.assertEqual(progress.count(needle), 1, progress)

    def assert_no_objects(self, work):
        found = list(work.rglob("*.o")) + list(work.rglob("*.o-boot"))
        self.assertEqual(found, [])

    def test_regression_odir_objects_one_load(self):
        work = self.cycle("odir")
        proc = self.compile_roots(work, ["-odir", "objs", "B.hs"])
        self.assert_progress(proc, 3, [b"objs/A.o-boot )", b"objs/A.o )", b"objs/Widget.o )"])
        self.assertNotIn(b"objs/B.o", proc.stdout)
        self.assert_no_objects(work)
        jar = work / "objs" / "B.jar"
        self.assertTrue(jar.is_file())
        with zipfile.ZipFile(jar) as zf:
            self.assertTrue(any(n.endswith("Widget.class") for n in zf.namelist()), zf.namelist()[:8])

    def test_positive_source_basename_without_odir(self):
        work = self.cycle("beside")
        proc = self.compile_roots(work, ["B.hs"])
        self.assert_progress(proc, 3, [b"A.o-boot )", b"A.o )", b"B.o )"])
        self.assertNotIn(b"Widget.o", proc.stdout)
        self.assertNotIn(b"objs/", proc.stdout)
        self.assert_no_objects(work)
        self.assertTrue((work / "B.jar").is_file())
        self.assertFalse((work / "Widget.jar").exists())

    def test_regression_boot_input_and_hardlink_are_protected(self):
        for alias in ("direct", "hardlink"):
            with self.subTest(alias=alias):
                work = self.cycle(alias)
                boot = work / "A.hs-boot"
                out = boot
                if alias == "hardlink":
                    out = work / "alias.jar"
                    out.hardlink_to(boot)
                before = {p: p.read_bytes() for p in work.iterdir()}
                proc = self.compile_roots(work, ["-o", out.name, "-hidir", "hi", "B.hs"])
                self.assertNotEqual(proc.returncode, 0, proc.stderr[-1500:])
                self.assertIn(b"output collision", proc.stderr)
                self.assertIn(b"A.hs-boot", proc.stderr)
                self.assertEqual({p: p.read_bytes() for p in work.iterdir()}, before)
                self.assert_no_objects(work)

    def test_negative_duplicate_file_odir_refuses(self):
        work = self.cwd / "dup"
        (work / "a").mkdir(parents=True)
        (work / "b").mkdir()
        body = "module Dup where\nx = True\n"
        (work / "a" / "Dup.hs").write_text(body, encoding="utf-8")
        (work / "b" / "Dup.hs").write_text(body, encoding="utf-8")
        proc = self.compile_roots(work, ["-odir", "objs", "a/Dup.hs", "b/Dup.hs"])
        self.assertNotEqual(proc.returncode, 0)
        err = proc.stderr + proc.stdout
        self.assertIn(b"Dup", err)
        self.assertTrue(b"duplicate module" in err or b"multiple files" in err, err[-800:])
        self.assertNotIn(b"Linking", err)
        self.assertNotIn(b"ghc-capture", err)
        self.assertEqual(list(work.rglob("*.jar")), [])
        self.assert_no_objects(work)
        objs = work / "objs"
        self.assertEqual(list(objs.rglob("*")) if objs.exists() else [], [])


if __name__ == "__main__":
    import unittest
    unittest.main()
