#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Bare ``-c`` boot-sibling one-shot triad (Roles12/T9204 shape).

Regression: plain ``-c Roles12a.hs`` (step 2) and ``-c Roles12.hs``
(step 3) had synthesized ``--make`` restored by ``production_argv``,
so GhcdMain set ``ccExplicitMake`` and the capture downsweep followed
dependency *sources*: step 2 chased ``Roles12.hs`` instead of reading
the published ``Roles12.hi-boot``, and step 1/3 reported the boot
role conflict against the wrong file.  Stock bare ``-c`` is OneShot:
it reads verified private ``.hi`` (BMSTG cache lane) and the published
``.hi-boot`` beside the source, and reports real GHC-15843 at step 3.

Fix: a bare ``-c`` single ``.hs`` root with a ``.hi-boot`` sibling
beside the source (no custom output, no ``-fno-code``, no explicit
``--make``) omits the synthesized ``--make`` exactly like the keep-hi
and ``.hs-boot`` single-shot lanes; ``bmstg_cache_env`` admits that
same bare shape so the private verified cache lane stays eligible;
the capture then one-shot compiles the single ``HsSrcFile`` only
after every private ``.hi`` it may read verifies via
``loadBmstgCache``.  Explicit ``--make``, ``-fno-code``, custom-output,
multi-root, no-cache and no-sibling shapes keep the old graph lane.
The no-sibling plain shape later joined the same one-shot lane
(T14887/T19361/T19627 diagnostic printing; see the a70 plain-roots
triad), still with no cache env unless a sibling is present.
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
import unified_testsuite_argv as argv_mod  # noqa: E402

CAPTURE = ROOT / "native-hs/mstg/GHC/Driver/MstgCapture.hs"
GHCD = ROOT / "native-hs/ghcd/GhcdMain.hs"
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]


class BareCBootSibling(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="barec-boot-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"
        self.boot.write_bytes(b"jar")
        self.old = Path.cwd()
        self.addCleanup(os.chdir, self.old)
        os.chdir(self.dir)
        (self.dir / "Roles12.hi-boot").write_bytes(b"published-boot-iface")
        (self.dir / "Roles12.hs").write_text(
            "module Roles12 where\nimport Roles12a\ndata T a\n")
        (self.dir / "Roles12a.hs").write_text(
            "module Roles12a where\nimport {-# SOURCE #-} Roles12\n")

    def tail(self, args):
        got = argv_mod.production_argv(list(args), self.boot)
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        return got[5:]

    def single_shot_tail(self, args):
        got = argv_mod.production_argv(list(args), self.boot)
        self.assertEqual(got[:4], PREFIX[1:] + [str(self.boot)])
        self.assertNotIn("--make", got)
        return got[4:]

    # Regression: step 2 / step 3 shapes drop synthesized --make.
    def test_regression_bare_c_with_boot_sibling_is_one_shot(self):
        self.assertEqual(self.single_shot_tail(["-c", "Roles12a.hs"]),
                         ["-c", "Roles12a.hs"])
        self.assertEqual(self.single_shot_tail(["-c", "Roles12.hs"]),
                         ["-c", "Roles12.hs"])

    # Positive: generic module names (never special-cased), and the
    # private cache env admits the bare shape with a sibling present.
    def test_positive_generic_name_and_cache_env(self):
        (self.dir / "Other.hi-boot").write_bytes(b"published-boot-iface")
        (self.dir / "Other.hs").write_text("module Other where\n")
        self.assertEqual(self.single_shot_tail(["-c", "Other.hs"]),
                         ["-c", "Other.hs"])
        classes = self.dir / "rts-classes"
        (classes / "ghcjvm/rts").mkdir(parents=True)
        (classes / "ghcjvm/rts/JarMain.class").write_bytes(b"launcher")
        got = adapter.bmstg_cache_env(
            "a" * 64, "b" * 64, classes,
            ["--target=jvm", "-c", "Roles12a.hs"],
            root=self.dir / "cache-root")
        self.assertEqual(got.get("GHCJVM_TESTSUITE_BMSTG_ENABLE"), "1")

    def _classes(self):
        classes = self.dir / "rts-classes"
        (classes / "ghcjvm/rts").mkdir(parents=True, exist_ok=True)
        (classes / "ghcjvm/rts/JarMain.class").write_bytes(b"launcher")
        return classes

    def _cache_env(self, args):
        return adapter.bmstg_cache_env(
            "a" * 64, "b" * 64, self._classes(), ["--target=jvm", *args],
            root=self.dir / "cache-root-i")

    # Regression: a ``-i`` operand ending in .hs is an import path,
    # never a second root.  production_argv claims the paired value
    # (and glued/= spellings) and goes OneShot; the adapter gate
    # counted the operand as a source, denied the cache env, and
    # the capture fell back to source-chasing depanal.
    def test_regression_bare_i_operand_hs_is_not_a_root(self):
        (self.dir / "dir.hs").mkdir()
        for args in (["-c", "-i", "dir.hs", "Roles12a.hs"],
                     ["-c", "Roles12a.hs", "-i", "dir.hs"],
                     ["-c", "-idir.hs", "Roles12a.hs"],
                     ["-c", "-i=dir.hs", "Roles12a.hs"]):
            with self.subTest(args=args):
                self.assertEqual(self.single_shot_tail(args), args)
                self.assertEqual(
                    self._cache_env(args).get(
                        "GHCJVM_TESTSUITE_BMSTG_ENABLE"), "1")

    # Positive: repeated -i pairs and a generic root name stay on
    # the bare lane; the sibling rule is unchanged (any published
    # .hi-boot beside the root, never a root-specific name).
    def test_positive_repeated_i_operands_generic_root(self):
        (self.dir / "a.hs").mkdir()
        (self.dir / "b.hs").mkdir()
        (self.dir / "Other.hi-boot").write_bytes(b"published-boot-iface")
        (self.dir / "Other.hs").write_text("module Other where\n")
        args = ["-c", "-i", "a.hs", "-i", "b.hs", "Other.hs"]
        self.assertEqual(self.single_shot_tail(args), args)
        self.assertEqual(self._cache_env(args).get(
            "GHCJVM_TESTSUITE_BMSTG_ENABLE"), "1")

    # Negative: the -i operand alone is no root, a dangling -i
    # claims nothing, and a real second root beside -i operands
    # keeps the graph lane with no cache env.
    def test_negative_i_operand_alone_dangling_and_multi_root(self):
        (self.dir / "dir.hs").mkdir()
        self.assertFalse(adapter._bare_c_boot_sibling_lane(
            ["-c", "-i", "dir.hs"]))
        self.assertFalse(adapter._bare_c_boot_sibling_lane(
            ["-c", "-idir.hs"]))
        self.assertFalse(adapter._bare_c_boot_sibling_lane(
            ["-c", "Roles12a.hs", "-i"]))
        self.assertEqual(self._cache_env(["-c", "-i", "dir.hs"]), {})
        multi = ["-c", "-i", "dir.hs", "Roles12a.hs", "Roles12.hs"]
        self.assertEqual(self.tail(multi), multi)
        self.assertEqual(self._cache_env(multi), {})

    # Negative: every protected shape keeps synthesized --make / no cache.
    def test_negative_protected_shapes_keep_make(self):
        (self.dir / "sub").mkdir(exist_ok=True)
        kept = [
            ["--make", "-c", "Roles12a.hs"],
            ["-c", "Roles12a.hs", "-fno-code"],
            ["-c", "Roles12a.hs", "-hidir", "hi"],
            ["-c", "Roles12a.hs", "-o", "Roles12a.o"],
            ["-c", "Roles12a.hs", "Roles12.hs"],
            ["-c", "Roles12a.hs", "-working-dir", "sub"],
        ]
        for args in kept:
            with self.subTest(args=args):
                want = [a for a in args if a != "--make"]
                self.assertEqual(self.tail(args), want)
        (self.dir / "clean").mkdir(exist_ok=True)
        (self.dir / "clean/Lonely.hs").write_text("module Lonely where\n")
        # Plain bare -c (no sibling) is one-shot too since the
        # T14887/T19361/T19627 fix (see the a70 plain-roots triad);
        # it still earns no private cache env on this lane.
        self.assertEqual(self.single_shot_tail(["-c", "clean/Lonely.hs"]),
                         ["-c", "clean/Lonely.hs"])
        classes = self.dir / "rts-classes"
        (classes / "ghcjvm/rts").mkdir(parents=True, exist_ok=True)
        (classes / "ghcjvm/rts/JarMain.class").write_bytes(b"launcher")
        self.assertEqual(adapter.bmstg_cache_env(
            "a" * 64, "b" * 64, classes,
            ["--target=jvm", "-c", "clean/Lonely.hs"],
            root=self.dir / "cache-root2"), {})


class BareCBootSiblingSourcePin(unittest.TestCase):
    def setUp(self):
        self.cap = CAPTURE.read_text()
        self.ghcd = GHCD.read_text()

    def hs_lane(self):
        helper = self.cap[self.cap.index("compileBootOnlyRoots ::"):]
        helper = helper[:helper.index("readBootInterface ::")]
        start = helper.index("summariseOneHs env src")
        return helper[start:helper.index("summariseOneHs env src = do")]

    def verify_section(self):
        sec = self.cap[self.cap.index("verifyPrivateHiDeps ::"):]
        return sec[:sec.index("readBootInterface ::")]

    # Regression (shot90): summariseFile plants the root in the session
    # finder cache at bcHiDir/<Mod>.hi; the self-boot lookup
    # (tcHiBootIface, IsBoot) then resolves to bcHiDir/<Mod>.hi-boot,
    # which does not exist when step 1 ran uncached (its adapter lane
    # admits no BMSTG env, so .hi-boot is published in cwd only) --
    # GHC-15843 is lost.  The one-shot compile must run with a fresh
    # finder cache over a scratch-only finder tree (below).
    def test_regression_hs_lane_compiles_with_fresh_finder_cache(self):
        lane = self.hs_lane()
        self.assertIn("initFinderCache", lane)
        self.assertIn("hsc_FC", lane)

    # Regression (fc94): the compile previously searched bcHiDir then
    # the ambient import paths (cwd), so a missing private .hi fell
    # back to an unverified cwd .hi.  The lane must now point the
    # pinned finder solely at a scratch tree of verified snapshots.
    def test_regression_hs_lane_searches_only_scratch_finder_tree(self):
        lane = self.hs_lane()
        helper = self.cap[self.cap.index("compileBootOnlyRoots ::"):]
        helper = helper[:helper.index("readBootInterface ::")]
        self.assertIn("mkdtemp", helper)
        self.assertIn("finderDir", lane)
        self.assertIn("hiDir = Just finderDir", lane)
        self.assertIn("importPaths = [finderDir]", lane)
        self.assertNotIn("bcHiDir cfg : importPaths", lane)
        self.assertNotIn("hiDir = userHiDir", lane)

    # Positive: verification stages verified .hi bytes (SHA-bound to
    # the seal) plus published .hi-boot files (SOURCE + self-boot),
    # transitively through verified dependency summaries.
    def test_positive_verify_stages_snapshots_and_boot_files(self):
        sec = self.verify_section()
        self.assertIn("bsHiSha", sec)
        self.assertIn("ms_srcimps", sec)
        self.assertIn("published .hi-boot", sec)
        self.assertIn("rest ++", sec)

    # Negative: a home dependency with no verified private .hi (even
    # when an unverified cwd .hi is present) refuses fail-closed
    # instead of being skipped for the finder to fall back to.
    def test_negative_verify_refuses_missing_private_hi(self):
        sec = self.verify_section()
        self.assertIn("no verified private .hi", sec)
        self.assertIn("refusing unverified .hi reuse", sec)

    # Positive: verification still runs before the compile, and the
    # root module itself is seeded as seen so a cyclic SOURCE import
    # back to the root is never verified as a private-.hi dependency.
    def test_positive_verify_seeds_root_and_precedes_compile(self):
        lane = self.hs_lane()
        self.assertLess(lane.index("verifyPrivateHiDeps cfg"),
                        lane.index("compileOneShotRoot hsEnv ms idx"))
        helper = self.cap.split("compileOneShotRoot env ms idx = do", 1)[1]
        helper = helper.split("compileBootOnlyRoots ::", 1)[0]
        self.assertIn("compileOne' Nothing localEnv ms idx", helper)
        self.assertIn("ms_mod_name rootMs", self.cap)

    def test_regression_capture_one_shot_gate_and_verification(self):
        helper = self.cap[self.cap.index("compileBootOnlyRoots ::"):]
        helper = helper[:helper.index("readBootInterface ::")]
        self.assertIn("HsSrcFile", helper)
        self.assertIn("verifyPrivateHiDeps", helper)
        self.assertIn("loadBmstgCache", helper)
        self.assertIn("currentBmstgSeal", helper)
        self.assertIn(".hi-boot", helper)
        # Boot lane unchanged (boot68 pins): quiet hook, user hiDir.
        self.assertIn("stgToCmmHook = Nothing", helper)
        self.assertIn("hiDir = userHiDir", helper)

    def test_positive_ghcd_passes_bare_hs_root(self):
        self.assertIn("isHsInput p", self.ghcd)
        self.assertIn("ccExplicitMake", self.ghcd)

    def test_negative_explicit_make_passes_no_bare_root(self):
        self.assertIn("not (ccExplicitMake cfg)", self.ghcd)


if __name__ == "__main__":
    unittest.main()
