#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Supported bare ``-c`` BMSTG cache triad (T22728b/Check03).

Regression: the preliminary bare ``-c`` steps of multi-step
testsuite shapes (``-c T22728b_B.hs -v0``; ``-c Check03_A.hs
-fpackage-trust``, ``-c Check03_B.hs -trust base
-fpackage-trust``) earned no private BMSTG cache env while the
final ``--make`` auto-link step did.  Bare one-shot steps publish
no cwd ``.hi``, so the cached final step recompiled the
preliminary modules: T22728b printed an extra ``[1 of 2]
Compiling T22728b_B`` line (stderr mismatch) and Check03
recompiled ``Check03_B`` without ``-trust base`` (GHC-75165,
exit non-0).  Fix: ``bmstg_cache_env`` admits every supported
bare ``-c`` single-root shape (the boot-sibling lane included),
sharing one compiler-epoch namespace across all steps of a
test; the capture already writes the interface to the summary
location under the private namespace (MstgCapture Note
[Checked BMSTG cache beside the real .hi]) and excludes trust
toggles from the namespace, so no capture change is needed.
Every independent negative (custom output dirs, multi-root,
``-fno-code``, ``--entry``, ``-unit``, dangling/operand-only
``-i``, ``.hs-boot`` roots, incomplete RTS) keeps refusing.
"""
from __future__ import annotations

import hashlib
import os
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402

BOOT = ["--target=jvm", "--rts-abi=production", "--boot-jar", "boot.jar"]
ENABLE = "GHCJVM_TESTSUITE_BMSTG_ENABLE"
EPOCH = "GHCJVM_TESTSUITE_BMSTG_EPOCH"


class BareCCacheEnv(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="barec-cache-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.classes = self.dir / "rts-classes"
        (self.classes / "ghcjvm/rts").mkdir(parents=True)
        (self.classes / "ghcjvm/rts/JarMain.class").write_bytes(b"launcher")
        self.root = self.dir / "cache-root"
        self.old = Path.cwd()
        self.addCleanup(os.chdir, self.old)
        os.chdir(self.dir)

    def env(self, argv, classes=None, root=None):
        return adapter.bmstg_cache_env(
            "a" * 64, "b" * 64, classes or self.classes, argv,
            root=root or self.root)

    # Regression: the exact translated preliminary steps of
    # T22728b and Check03 earn the cache env and share the final
    # step's epoch, so the final step reuses their verified .hi
    # instead of recompiling them.
    def test_regression_t22728b_and_check03_preliminary_steps(self):
        cases = [
            [*BOOT, "-c", "T22728b_B.hs", "-v0"],
            [*BOOT, "-c", "Check03_A.hs", "-v0", "-fpackage-trust"],
            [*BOOT, "-c", "Check03_B.hs", "-v0", "-trust", "base",
             "-fpackage-trust"],
        ]
        finals = [
            [*BOOT, "--make", "--entry", "main", "T22728b.hs", "-v2",
             "--testsuite-auto-link"],
            [*BOOT, "--make", "--entry", "main", "Check03.hs", "-v2",
             "-fpackage-trust", "--testsuite-auto-link"],
        ]
        epochs = {self.env(argv).get(EPOCH) for argv in cases + finals}
        for argv in cases:
            with self.subTest(argv=argv):
                self.assertEqual(self.env(argv).get(ENABLE), "1")
        self.assertEqual(len(epochs), 1, epochs)
        self.assertEqual(len(next(iter(epochs))), 64)

    # Positive: generic names, subdir and .lhs roots, -i operands
    # (bare, glued, =) and the boot-sibling shape stay admitted;
    # the epoch is deterministic and binds the RTS bytes.
    def test_positive_generic_shapes_and_epoch_binding(self):
        (self.dir / "sub").mkdir()
        (self.dir / "sub/Zed.hs").write_text("module Zed where\n")
        (self.dir / "dir.hs").mkdir()
        admitted = [
            ["-c", "sub/Zed.hs"],
            ["-c", "Lit.lhs"],
            ["-c", "-i", "dir.hs", "Plain.hs"],
            ["-c", "-idir.hs", "Plain.hs"],
            ["-c", "-i=dir.hs", "Plain.hs"],
        ]
        for argv in admitted:
            with self.subTest(argv=argv):
                self.assertEqual(self.env([*BOOT, *argv]).get(ENABLE), "1")
        (self.dir / "Sib.hi-boot").write_bytes(b"boot")
        self.assertEqual(self.env([*BOOT, "-c", "Sib.hs"]).get(ENABLE), "1")
        first = self.env([*BOOT, "-c", "Plain.hs"])[EPOCH]
        self.assertEqual(first, self.env([*BOOT, "-c", "Other.hs"])[EPOCH])
        (self.classes / "ghcjvm/rts/JarMain.class").write_bytes(b"changed!")
        self.assertNotEqual(
            first, self.env([*BOOT, "-c", "Plain.hs"])[EPOCH])
        expect = hashlib.sha256(
            f"{'a' * 64}\n{'b' * 64}\n"
            f"{hashlib.sha256(b'ghcjvm/rts/JarMain.class\x00'
                              + hashlib.sha256(b'changed!').digest()).hexdigest()}\n".encode()
        ).hexdigest()
        self.assertEqual(self.env([*BOOT, "-c", "Plain.hs"])[EPOCH], expect)

    # Negative: every protected shape still earns no env --
    # custom output dirs in every spelling, multi-root, -fno-code,
    # --entry, -unit, no -c, dangling or operand-only -i, and a
    # .hs-boot root (the boot lane keeps its own capture path).
    def test_negative_protected_shapes_refuse(self):
        refused = [
            ["-c", "Plain.hs", "-odir", "out"],
            ["-c", "Plain.hs", "-hidir=out"],
            ["-c", "Plain.hs", "-outputdir", "out"],
            ["-c", "Plain.hs", "--out-dir=out"],
            ["-c", "Plain.hs", "--hidir", "out"],
            ["-c", "Plain.hs", "-o", "Plain.o"],
            ["-c", "Plain.hs", "-oPlain.o"],
            ["-c", "Plain.hs", "Other.hs"],
            ["-c", "Plain.hs", "-fno-code"],
            ["-c", "Plain.hs", "--entry", "main"],
            ["-c", "Plain.hs", "-unit", "main"],
            ["-c", "Plain.hs", "-working-dir", "sub"],
            ["-c", "Plain.hs", "-this-unit-id=other"],
            ["-c", "Plain.hs", "-main-is", "Plain"],
            ["-c", "Plain.hs", "Boot.hs-boot"],
            ["-c", "-c", "Plain.hs"],
            ["Plain.hs"],
            ["-c", "-i", "dir.hs"],
            ["-c", "Plain.hs", "-i"],
            ["-c", "Mod.hs-boot"],
            ["--make", "Plain.hs"],
        ]
        for argv in refused:
            with self.subTest(argv=argv):
                self.assertEqual(self.env([*BOOT, *argv]), {})
        for prefix in ([], BOOT[:1], BOOT[:2], BOOT[:3],
                       [*BOOT[:3], ""], [*BOOT[:3], "-c"]):
            with self.subTest(prefix=prefix):
                self.assertEqual(self.env([*prefix, "-c", "Plain.hs"]), {})
        # Incomplete RTS yields no env even on a supported shape:
        # never a forged epoch.
        empty = self.dir / "empty-rts"
        (empty / "ghcjvm/rts").mkdir(parents=True)
        self.assertEqual(
            self.env([*BOOT, "-c", "Plain.hs"], classes=empty), {})


if __name__ == "__main__":
    unittest.main()
