#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Require the pinned time sources that supply Show UTCTime and its dependencies."""

import re
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as closure  # noqa: E402

TIME_UNIT = "time-1.15"
ZONED_SPEC = ("time-1.15_Data.Time.LocalTime.Internal.ZonedTime.jstg.json",
              TIME_UNIT, "libraries/time",
              "Data.Time.LocalTime.Internal.ZonedTime")
LOCALTIME_SPEC = (
    "time-1.15_Data.Time.LocalTime.Internal.LocalTime.jstg.json",
    TIME_UNIT, "libraries/time", "Data.Time.LocalTime.Internal.LocalTime")
FOREIGN_SPEC = ("time-1.15_Data.Time.LocalTime.Internal.Foreign.jstg.json",
                TIME_UNIT, "libraries/time",
                "Data.Time.LocalTime.Internal.Foreign")
CALDIFF_SPEC = (
    "time-1.15_Data.Time.LocalTime.Internal.CalendarDiffTime.jstg.json",
    TIME_UNIT, "libraries/time",
    "Data.Time.LocalTime.Internal.CalendarDiffTime")
TIME_CHAIN = (ZONED_SPEC, LOCALTIME_SPEC, FOREIGN_SPEC, CALDIFF_SPEC)
TIME_MARKERS = [
    ("time-1.15_Data.Time.LocalTime.Internal.ZonedTime.jstg.json",
     '"name":"$fShowUTCTime"'),
    ("time-1.15_Data.Time.LocalTime.Internal.CalendarDiffTime.jstg.json",
     '"name":"$fEqCalendarDiffTime"'),
    ("time-1.15_Data.Time.LocalTime.Internal.LocalTime.jstg.json",
     '"name":"utcToLocalTime"'),
    ("time-1.15_Data.Time.LocalTime.Internal.Foreign.jstg.json",
     '"name":"getTimeZone"'),
]


def defines_top_level(source: Path, binder: str) -> bool:
    text = source.read_text(encoding="utf-8")
    return re.search(rf"^{re.escape(binder)}(?![A-Za-z0-9_'])",
                     text, re.M) is not None


def fresh_unit_dir(root: Path, unit: str) -> Path:
    by_file: dict[str, list[str]] = {}
    for filename, substring in closure.OOT_REQUIRED_CONTENT[unit]:
        by_file.setdefault(filename, []).append(substring)
    for filename, substrings in by_file.items():
        (root / filename).write_text(
            " ".join(substrings) + "\n", encoding="utf-8")
    return root


class ZonedTimeClosureTriad(unittest.TestCase):
    def source_cache(self, parent=None):
        cache = tempfile.TemporaryDirectory(prefix="closure-time-src-", dir=parent)
        self.addCleanup(cache.cleanup)
        return Path(cache.name)

    def test_source_cache_cleanup_preserves_siblings(self):
        with tempfile.TemporaryDirectory() as directory:
            parent = Path(directory)
            sentinel = parent / "sibling"
            sentinel.write_bytes(b"unchanged")
            worker = type(self)("test_regression_refused_binders_have_defining_specs")
            cache = worker.source_cache(parent)
            (cache / "time").mkdir()
            (cache / "time" / "owned").touch()
            self.assertTrue(worker.doCleanups())
            self.assertFalse(cache.exists())
            self.assertEqual(sentinel.read_bytes(), b"unchanged")

    def test_regression_refused_binders_have_defining_specs(self):
        self.assertEqual(closure.CLOSURE_SPECS.count(ZONED_SPEC), 1)
        # The UTCTime type module carries no Show instance (it
        # derives Eq/Ord/Typeable/Data/Generic/TH.Lift only); the
        # orphan instance lives in ZonedTime, which is why the
        # UTCTime spec alone could never satisfy ThreadDelay001.
        if not (closure.HACKAGE_TARBALL_DIR / "time-1.15.tar.gz").is_file():
            self.skipTest("pinned time tarball absent on this host")
        utc_src = self.source_cache()
        root = closure._oot_tarball_root(TIME_UNIT, utc_src)
        self.assertIsNotNone(root)
        utc = closure._oot_module_source(
            root, TIME_UNIT, "Data.Time.Clock.Internal.UTCTime")
        self.assertIsNotNone(utc)
        self.assertNotIn("instance Show UTCTime",
                         utc.read_text(encoding="utf-8"))

    def test_positive_time_chain_sources_define_refused_binder(self):
        archive = closure.HACKAGE_TARBALL_DIR / "time-1.15.tar.gz"
        if not archive.is_file():
            self.skipTest("pinned time tarball absent on this host")
        with tempfile.TemporaryDirectory(prefix="closure-time-") as td:
            root = closure._oot_tarball_root(TIME_UNIT, Path(td))
            self.assertIsNotNone(root)
            for spec in TIME_CHAIN:
                self.assertEqual(closure.CLOSURE_SPECS.count(spec), 1,
                                 spec)
            zoned = closure._oot_module_source(root, TIME_UNIT, ZONED_SPEC[3])
            self.assertIsNotNone(zoned)
            ztext = zoned.read_text(encoding="utf-8")
            self.assertIn("instance Show UTCTime", ztext)
            self.assertIn("instance Show ZonedTime", ztext)
            self.assertTrue(defines_top_level(zoned, "getZonedTime"))
            local = closure._oot_module_source(root, TIME_UNIT,
                                               LOCALTIME_SPEC[3])
            self.assertIsNotNone(local)
            self.assertTrue(defines_top_level(local, "utcToLocalTime"))
            foreign = closure._oot_module_source(root, TIME_UNIT,
                                                 FOREIGN_SPEC[3])
            self.assertIsNotNone(foreign)
            self.assertTrue(defines_top_level(foreign, "getTimeZone"))
            caldiff = closure._oot_module_source(root, TIME_UNIT,
                                                 CALDIFF_SPEC[3])
            self.assertIsNotNone(caldiff)
            self.assertIn("CalendarDiffTime", caldiff.read_text(
                encoding="utf-8"))

    def test_positive_canaries_exact_binders(self):
        for marker in TIME_MARKERS:
            self.assertIn(marker,
                          closure.OOT_REQUIRED_CONTENT[TIME_UNIT])

    def test_negative_stale_time_trips_time_rebuild(self):
        with tempfile.TemporaryDirectory(prefix="closure-time-") as td:
            fresh_unit_dir(Path(td), TIME_UNIT)
            self.assertNotIn(TIME_UNIT,
                             closure._stale_batch_units(Path(td)))
            (Path(td) / ZONED_SPEC[0]).write_text(
                '{"name":"$wshowUTCTime"}\n', encoding="utf-8")
            self.assertIn(TIME_UNIT,
                          closure._stale_batch_units(Path(td)))

    def test_negative_missing_time_doc_trips_time_rebuild(self):
        with tempfile.TemporaryDirectory(prefix="closure-time-") as td:
            fresh_unit_dir(Path(td), TIME_UNIT)
            (Path(td) / ZONED_SPEC[0]).unlink()
            self.assertIn(TIME_UNIT,
                          closure._stale_batch_units(Path(td)))

    def test_negative_no_duplicate_filenames_or_identities(self):
        files = [s[0] for s in closure.CLOSURE_SPECS]
        pairs = [(s[1], s[3]) for s in closure.CLOSURE_SPECS]
        self.assertEqual(len(files), len(set(files)))
        self.assertEqual(len(pairs), len(set(pairs)))


if __name__ == "__main__":
    unittest.main()
