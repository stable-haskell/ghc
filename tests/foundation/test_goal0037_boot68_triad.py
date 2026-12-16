#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 boot68 triad: stock one-shot for bare ``-c X.hs-boot``.

Regression: for a bare boot-only ``-c X.hs-boot`` the capture ran the
``--make`` machinery (``depanalE`` + ``Make.load'``).  The pinned
downsweep (``loopSummaries``) chases a boot summary to its real
implementation ``X.hs``, so the sibling was typechecked at step 1:
a valid sibling then failed ``exactRootClosures`` at publication
(tc266/T2412/Tc267 Makefile step 1) and an invalid sibling failed
step 1 with the step-3 error (Roles12/T9204).  Stock ``ghc -c
X.hs-boot`` is one-shot and never touches the sibling.

Fix (``MstgCapture.compileBootOnlyRoots``): only when every root is
an explicit bare ``-c`` boot root, summarise each boot file with the
pinned ``summariseFile`` (no downsweep, no sibling chase) and
``compileOne'`` it in the private scratch session with the STG
capture hook cleared, exactly like the missing-root one-shot.
Mixed roots and the explicit ``--make`` lane keep the guarded
``depanalE``/``load'`` path unchanged.

Positive (+): a valid boot file publishes genuine ``.hi-boot``
bytes with a valid or an invalid sibling present, no ``.o``/``.o-boot``
and no JAR.  Negative (-): an unknown import in the boot file fails
closed (real errors are never dropped) and publishes nothing.
"""
from __future__ import annotations

import subprocess
import unittest
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
CAPTURE = ROOT / "native-hs/mstg/GHC/Driver/MstgCapture.hs"

BOOT = "module Boot68 where\ndata T68\nf68 :: T68\n"

# Upstream Tc267 oracle (typecheck/should_compile/Makefile lines 55-61),
# boot files verbatim.  Step 2 imports Tc267a via {-# SOURCE #-}, so it
# needs step 1's published Tc267a.hi-boot, exactly where stock one-shot
# lookup searches: the user's -hidir, else the import paths.
TC267A_BOOT = "module Tc267a where\ndata T\ndata S\ninstance Show T\n"
TC267B_BOOT = "module Tc267b where\nimport {-# SOURCE #-} Tc267a\ny :: S\n"
# Invalid sibling that step 1/step 2 must never typecheck: its
# distinctive payload must never appear in a step diagnostic.
TC267A_INVALID_SIBLING = (
    'module Tc267a where\ndata T\ndata S\n'
    'x267a :: Int\nx267a = "boom267a"\n')


class Boot68SourcePin(unittest.TestCase):
    """Source pins for the boot-only one-shot lane (no compiler)."""

    def setUp(self):
        self.cap = CAPTURE.read_text()

    def test_regression_boot_only_lane_precedes_depanal(self):
        # The one-shot decision happens before depanalE: the
        # downsweep sibling chase must never run for boot-only roots.
        self.assertIn("compileBootOnlyRoots :: CaptureMode", self.cap)
        self.assertIn("compileBootOnlyRoots mode (hiDir df1) sources",
                      self.cap)
        self.assertLess(
            self.cap.index("compileBootOnlyRoots mode (hiDir df1) sources"),
                        self.cap.index("G.depanalE"))
        self.assertIn("summariseFile", self.cap)
        self.assertIn("hsc_home_unit", self.cap)
        self.assertIn("ms_hsc_src ms == HsBootFile", self.cap)

    def test_positive_boot_only_one_shot_in_scratch(self):
        helper = self.cap[self.cap.index("compileBootOnlyRoots ::"):]
        helper = helper[:helper.index("readBootInterface ::")]
        self.assertIn("NoLinkWithGraph _ bareBootRoots _", helper)
        self.assertIn("canonicalizePath", helper)
        self.assertIn("compileOne'", helper)
        self.assertIn("stgToCmmHook = Nothing", helper)
        self.assertIn("emptyHomeModInfoLinkable", helper)
        self.assertIn("throwErrors (GhcDriverMessage <$> errs)", helper)

    def test_negative_lane_stays_boot_only_and_make_free(self):
        # The helper itself must not fall back to the --make
        # machinery, and boot-only means every source is an
        # explicit bare boot root (mixed roots keep the old path).
        helper = self.cap[self.cap.index("compileBootOnlyRoots ::"):]
        helper = helper[:helper.index("readBootInterface ::")]
        self.assertNotIn("depanalE", helper)
        self.assertNotIn("Make.load'", helper)
        self.assertIn("all (`elem` rootIds) srcIds", helper)
        # The depanal/load sites are guarded by the same decision.
        self.assertIn("case bootOnlySummaries of", self.cap)
        self.assertIn("Just _ -> pure (emptyMessages, bootOnlyGraph)",
                      self.cap)
        self.assertIn("Just _ -> pure G.Succeeded", self.cap)
        # Explicit --make passes no bare boot roots, so the lane is
        # unreachable there (empty root list short-circuits).
        self.assertIn("null bareBootRoots", helper)

    def test_regression_one_shot_lookup_for_source_import(self):
        # F1 (wave70 review): stock bare -c is OneShot, so the finder
        # resolves a {-# SOURCE #-} import to a published .hi-boot in
        # the user's -hidir (else the import paths), never to sibling
        # sources.  The capture session stays CompManager, so the lane
        # must patch each summary's opts to the pinned one-shot lookup
        # (ghcMode = OneShot, hiDir = the user's) while the summary
        # location -- the write path bootInterfaceRows reads -- stays
        # in scratch.  Summarising keeps the scratch env; only the
        # compile opts change.
        helper = self.cap[self.cap.index("compileBootOnlyRoots ::"):]
        helper = helper[:helper.index("readBootInterface ::")]
        self.assertIn(
            "compileBootOnlyRoots :: CaptureMode -> Maybe FilePath",
            helper)
        self.assertIn("compileBootOnlyRoots mode (hiDir df1) sources",
                      self.cap)
        self.assertIn("ghcMode = OneShot", helper)
        self.assertIn("hiDir = userHiDir", helper)
        self.assertIn("ms_hspp_opts = oneShotDflags (ms_hspp_opts ms)",
                      helper)
        self.assertIn("summariseOneBoot env", helper)
        self.assertNotIn("depanalE", helper)
        self.assertNotIn("Make.load'", helper)


class Boot68Installed(InstalledCompilerFixture):
    """Installed lane: bare -c X.hs-boot never typechecks X.hs."""

    def _run(self, land, args):
        if self.hits.exists():
            self.hits.unlink()
        res = subprocess.run([str(self.ghc), *args], cwd=land,
                             env=self.child, timeout=900,
                             capture_output=True)
        self.assertFalse(self.hits.exists())
        return res

    def _ghcd_argv(self, tail):
        return ["--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar")] + list(tail)

    def _land(self, name, sibling):
        land = self.workdir(name)
        (land / "Boot68.hs-boot").write_text(BOOT)
        (land / "Boot68.hs").write_text(sibling)
        return land

    def test_regression_installed_bare_boot_with_valid_sibling(self):
        # tc266 step 1: sibling is valid, yet the old --make load
        # captured it and publication failed exactRootClosures.
        land = self._land("boot68valid", "module Boot68 where\nx68 = 1\n")
        src = land / "Boot68.hs-boot"
        res = self._run(land, self._ghcd_argv(
            ["-c", "Boot68.hs-boot", "-hidir", "hi-out",
             "-odir", "obj-out"]))
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        dest = land / "hi-out/Boot68.hi-boot"
        self.assertTrue(dest.is_file(), res.stderr[-1000:])
        body = dest.read_bytes()
        self.assertTrue(body)
        self.assertNotEqual(body, src.read_bytes())
        self.assertIn(b"Boot68", body)
        self.assertEqual(list(land.rglob("*.o")), [])
        self.assertEqual(list(land.rglob("*.o-boot")), [])
        self.assertEqual(list(land.rglob("*.jar")), [])

    def test_regression_installed_bare_boot_ignores_invalid_sibling(self):
        # Roles12/T9204 step 1: the sibling carries the step-3
        # error; stock one-shot bare -c on the boot file succeeds.
        land = self._land(
            "boot68invalid",
            'module Boot68 where\nx68 :: Int\nx68 = "not an int"\n')
        sibling_before = (land / "Boot68.hs").read_bytes()
        res = self._run(land, self._ghcd_argv(
            ["-c", "Boot68.hs-boot", "-hidir", "hi-out",
             "-odir", "obj-out"]))
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        dest = land / "hi-out/Boot68.hi-boot"
        self.assertTrue(dest.is_file(), res.stderr[-1000:])
        self.assertTrue(dest.read_bytes())
        self.assertEqual((land / "Boot68.hs").read_bytes(), sibling_before)
        self.assertEqual(list(land.rglob("*.o")), [])
        self.assertEqual(list(land.rglob("*.jar")), [])

    def test_negative_installed_boot_unknown_import_fails_closed(self):
        # Real errors are never dropped: an unknown import in the
        # boot file itself refuses, publishing no interface.
        land = self.workdir("boot68unknown")
        (land / "Boot68.hs-boot").write_text(
            "module Boot68 where\nimport NoSuchModule68\ndata T68\n")
        res = self._run(land, self._ghcd_argv(
            ["-c", "Boot68.hs-boot", "-hidir", "hi-out",
             "-odir", "obj-out"]))
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        err = res.stderr.decode("utf-8", "replace")
        self.assertIn("NoSuchModule68", err + res.stdout.decode(
            "utf-8", "replace"))
        self.assertFalse((land / "hi-out/Boot68.hi-boot").exists())
        self.assertEqual(list(land.rglob("*.jar")), [])

    def test_positive_installed_explicit_make_isolated_boot_unchanged(self):
        # --make semantics preserved: an isolated explicit --make
        # boot root still publishes nothing and exits 0 (stock).
        land = self.workdir("boot68make")
        (land / "Boot68.hs-boot").write_text(BOOT)
        res = self._run(land, self._ghcd_argv(
            ["--make", "-c", "Boot68.hs-boot", "-hidir", "hi-out",
             "-odir", "obj-out"]))
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(list(land.rglob("*.hi-boot")), [])
        self.assertEqual(list(land.rglob("*.jar")), [])

    def test_negative_explicit_make_checks_existing_implementation(self):
        # Pinned --make processes the sibling, unlike bare -c. This
        # implementation exports neither of the promised declarations.
        land = self._land("boot68pair", "module Boot68 where\nx68 = 1\n")
        res = self._run(land, self._ghcd_argv(
            ["--make", "-c", "Boot68.hs-boot", "-hidir", "hi-out",
             "-odir", "obj-out"]))
        self.assertNotEqual(res.returncode, 0)
        self.assertIn(b"GHC-91999", res.stderr)
        self.assertIn(b"Boot68.T68", res.stderr)
        self.assertEqual(list(land.rglob("*.jar")), [])

    def _land_tc267(self, name):
        land = self.workdir(name)
        (land / "Tc267a.hs-boot").write_text(TC267A_BOOT)
        (land / "Tc267b.hs-boot").write_text(TC267B_BOOT)
        (land / "Tc267a.hs").write_text(TC267A_INVALID_SIBLING)
        return land

    def test_regression_installed_tc267_step2_finds_step1_hi_boot(self):
        # Tc267 Makefile steps 1-2 with a user -hidir: step 2's
        # {-# SOURCE #-} Tc267a resolves to step 1's published
        # Tc267a.hi-boot under -hidir (stock one-shot lookup), never
        # to the invalid sibling Tc267a.hs beside the sources.
        land = self._land_tc267("tc267step2hidir")
        dirs = ["-hidir", "hi-out", "-odir", "obj-out"]
        res1 = self._run(land, self._ghcd_argv(
            ["-c", "Tc267a.hs-boot", *dirs]))
        self.assertEqual(res1.returncode, 0, res1.stderr[-2000:])
        first = land / "hi-out/Tc267a.hi-boot"
        self.assertTrue(first.is_file(), res1.stderr[-1000:])
        self.assertTrue(first.read_bytes())
        self.assertNotEqual(first.read_bytes(),
                            (land / "Tc267a.hs-boot").read_bytes())
        self.assertIn(b"Tc267a", first.read_bytes())
        res2 = self._run(land, self._ghcd_argv(
            ["-c", "Tc267b.hs-boot", *dirs]))
        self.assertEqual(res2.returncode, 0, res2.stderr[-2000:])
        self.assertNotIn(b"boom267a", res2.stderr + res2.stdout)
        second = land / "hi-out/Tc267b.hi-boot"
        self.assertTrue(second.is_file(), res2.stderr[-1000:])
        self.assertTrue(second.read_bytes())
        self.assertIn(b"Tc267b", second.read_bytes())
        self.assertEqual(list(land.rglob("*.o")), [])
        self.assertEqual(list(land.rglob("*.o-boot")), [])
        self.assertEqual(list(land.rglob("*.jar")), [])

    def test_positive_installed_tc267_beside_source_without_hidir(self):
        # Tc267 Makefile steps 1-2 as written (no -hidir): step 1
        # publishes beside the boot source and stock one-shot lookup
        # (import paths when no -hidir) finds it there at step 2.
        land = self._land_tc267("tc267sourcestep2")
        res1 = self._run(land, self._ghcd_argv(
            ["-c", "Tc267a.hs-boot", "-odir", "obj-out"]))
        self.assertEqual(res1.returncode, 0, res1.stderr[-2000:])
        self.assertTrue((land / "Tc267a.hi-boot").is_file())
        res2 = self._run(land, self._ghcd_argv(
            ["-c", "Tc267b.hs-boot", "-odir", "obj-out"]))
        self.assertEqual(res2.returncode, 0, res2.stderr[-2000:])
        self.assertNotIn(b"boom267a", res2.stderr + res2.stdout)
        second = land / "Tc267b.hi-boot"
        self.assertTrue(second.is_file(), res2.stderr[-1000:])
        self.assertTrue(second.read_bytes())
        self.assertEqual(list(land.rglob("*.jar")), [])

    def test_negative_installed_tc267_step2_missing_hi_boot(self):
        # No step 1: Tc267a.hi-boot does not exist anywhere stock
        # lookups search, so step 2 fails closed naming Tc267a and
        # publishes nothing.  The invalid sibling is never
        # typechecked as a substitute (no boom267a diagnostic).
        land = self._land_tc267("tc267missing")
        res = self._run(land, self._ghcd_argv(
            ["-c", "Tc267b.hs-boot", "-hidir", "hi-out",
             "-odir", "obj-out"]))
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        err = res.stderr + res.stdout
        self.assertIn(b"Tc267a", err)
        self.assertNotIn(b"boom267a", err)
        self.assertFalse((land / "hi-out/Tc267b.hi-boot").exists())
        self.assertFalse((land / "Tc267b.hi-boot").exists())
        self.assertEqual(list(land.rglob("*.jar")), [])
