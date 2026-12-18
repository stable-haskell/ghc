#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 time45: time-1.15 Clock.POSIX full unit closure.

Regression: ``System.Directory.OsPath`` referenced
``Data.Time.Clock.POSIX.utcTimeToPOSIXSeconds`` (missing45 row) but no
spec emitted that module, because the POSIX chain was excluded for
pulling ``HsTimeConfig.h``/``CTimespec.hsc``.
Positive (+): POSIX/System/SystemTime/CTimespec/CTimeval specs exist
once, resolve to pinned tarball sources (``.hsc`` for CTimespec), the
unit rides the HSC recipe and its generated includes carry the real
configure-generated ``HsTimeConfig.h``.
Negative (-): excluded umbrellas/TAI stay specless, unknown modules
resolve to ``None``, non-HSC units get no generated includes.
Public builder APIs only; no builds are run by this test.
"""
from __future__ import annotations
import sys, tarfile, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as closure  # noqa: E402
UNIT = "time-1.15"
CHAIN = ["Data.Time.Clock.POSIX", "Data.Time.Clock.System",
         "Data.Time.Clock.Internal.SystemTime",
         "Data.Time.Clock.Internal.CTimespec",
         "Data.Time.Clock.Internal.CTimeval"]
# ZonedTime left the excluded set -- it defines the orphan
# `$fShowUTCTime` ThreadDelay001 needs (see
# test_closure_zoned_time_triad.py); its Foreign/
# LocalTime/CalendarDiffTime chain rides the same batch. The
# umbrella/TAI modules below stay specless.
EXCLUDED = ["Data.Time.Clock.TAI", "Data.Time", "Data.Time.Clock",
            "Data.Time.Format"]
def time_specs():
    return [s for s in closure.CLOSURE_SPECS if s[1] == UNIT]
def tarball_path():
    if UNIT not in closure.OOT_TARBALLS:
        return None
    hits = sorted(Path("/nix/store").glob(
        "*-ghc-hackage-offline-tarballs/" + closure.OOT_TARBALLS[UNIT]))
    return hits[0] if hits else None
def source_root():
    extracted = (ROOT / ".build/testsuite-closure-sources"
                 / UNIT / UNIT)
    if (extracted / "lib/Data/Time/Clock/POSIX.hs").is_file():
        return extracted
    return None
class PosixRecipeTest(unittest.TestCase):
    def test_positive_chain_specced_once(self):
        specs = time_specs()
        mods = [s[3] for s in specs]
        for mod in CHAIN:
            self.assertEqual(mods.count(mod), 1, mod)
        for out_name, _unit, _rel, mod in specs:
            self.assertEqual(out_name, f"{UNIT}_{mod}.jstg.json")
    def test_regression_missing45_reference_now_specced(self):
        row = ("time-1.15_Data.Time.Clock.POSIX.jstg.json", UNIT,
               "libraries/time", "Data.Time.Clock.POSIX")
        self.assertIn(row, closure.CLOSURE_SPECS)
    def test_positive_batch_and_hsc_recipe(self):
        self.assertIn(UNIT, closure.OOT_TARBALLS)
        self.assertTrue(closure._is_batch_unit(UNIT))
        self.assertIn(UNIT, closure.OOT_HSC_UNITS)
    def test_positive_generated_includes_carry_hs_time_config(self):
        incs = closure._oot_generated_includes(UNIT)
        if not incs:
            self.skipTest("pinned oracle generated includes absent")
        self.assertTrue(any((Path(i) / "HsTimeConfig.h").is_file()
                            for i in incs), incs)
    def test_positive_sources_resolve_in_pinned_tarball(self):
        root = source_root()
        if root is not None:
            for mod in CHAIN:
                src = closure._oot_module_source(root, UNIT, mod)
                self.assertIsNotNone(src, mod)
            cts = closure._oot_module_source(
                root, UNIT, "Data.Time.Clock.Internal.CTimespec")
            self.assertEqual(cts.suffix, ".hsc")
            return
        tarball = tarball_path()
        if tarball is None:
            self.skipTest("pinned time tarball absent")
        with tarfile.open(tarball) as tf:
            names = set(tf.getnames())
        for mod in CHAIN:
            stem = f"{UNIT}/lib/" + mod.replace(".", "/")
            self.assertTrue(stem + ".hs" in names or stem + ".hsc" in names, mod)
class RefusalTest(unittest.TestCase):
    def test_negative_excluded_modules_stay_specless(self):
        mods = {s[3] for s in time_specs()}
        for mod in EXCLUDED:
            self.assertNotIn(mod, mods)
    def test_negative_no_duplicate_time_specs(self):
        specs = time_specs()
        self.assertEqual(len(specs), len({s[0] for s in specs}))
        self.assertEqual(len(specs), len({s[3] for s in specs}))
    def test_negative_unknown_module_resolves_none(self):
        root = source_root()
        if root is None:
            tmp = tempfile.TemporaryDirectory(prefix="pinned-time-")
            self.addCleanup(tmp.cleanup)
            root = closure._oot_tarball_root(UNIT, Path(tmp.name))
            if root is None:
                self.skipTest("pinned time sources absent")
            self.assertIsNotNone(closure._oot_module_source(root, UNIT, CHAIN[0]))
        self.assertIsNone(closure._oot_module_source(
            root, UNIT, "Data.Time.Clock.Bogus"))
        self.assertIsNone(closure._oot_module_source(
            root, UNIT, "Data.Time.Clock.POSIX.Bogus"))
    def test_negative_non_hsc_unit_has_no_generated_includes(self):
        self.assertEqual(closure._oot_generated_includes(UNIT + "-bogus"), [])
        self.assertNotIn(UNIT + "-bogus", closure.OOT_HSC_UNITS)
if __name__ == "__main__":
    unittest.main()
