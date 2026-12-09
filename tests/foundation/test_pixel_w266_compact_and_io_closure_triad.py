#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w266-08: ghc-compact + pure IO closure gaps.

Live darwin-5 shard 3/3 (16400df9c): ``T17044`` + ``compact_share``
refused ``GHC.Compact.compactAdd``/``compactSize`` "not in the program"
despite a ``GHC.Compact`` spec existing. Measured with the pinned
frontend: a fresh ``-O1`` document defines both binders, so the fleet
doc was stale (built by an older recipe/producer) and invisible --
``ghc-compact`` was a non-batch plain unit with no content canary, so
presence alone suppressed rebuild forever (the pretty ``$fShowDoc`` /
array ``$tcUArray`` pattern). ``GHC.Compact.Serialized`` (the second
exposed module) had no spec at all. Fix: ghc-compact joins the in-tree
batch units, both exposed modules are specced, and exact binder
canaries (``"name":"compactAdd"`` etc., which primop ``compactAdd#``
refs cannot satisfy) force a whole-unit rebuild of any stale doc.

IO packages (filepath/time/directory/unix/process): only modules that
emit cleanly through the pinned frontend as one tarball batch are
registered -- pure ``.hs`` modules with no package-C foreign stubs, no
generated-config includes and no ``.hsc`` sources. ``System.FilePath``
legacy trio and the pure ``time`` core (Calendar/Clock-Internal/
Format-Class/LocalTime-Internal) close their importers; FFI/config/
``.hsc`` modules (``System.Posix.Time``, ``System.Process``,
``Data.Time.Clock.System``, ``System.Directory.Internal``) stay
explicitly absent instead of breaking the whole closure build.
Pinned boot versions govern unit ids: process is ``1.6.29.0`` in the
9.14.1 oracle/tarballs (not 1.6.26.1).
"""
from __future__ import annotations
import sys, tempfile, unittest
from collections import Counter
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts")); sys.path.insert(0, str(ROOT / "tests" / "foundation"))
import build_testsuite_closure as btc  # noqa: E402
from _jvm_test_cache import find_banned_git_log_s  # noqa: E402
CU, COMPACT = "ghc-compact-0.1.0.0", "GHC.Compact.jstg.json"
FP = {"System.FilePath", "System.FilePath.Posix", "System.FilePath.Windows"}
TIME = {"Data.Format", "Data.Time.Calendar.Days", "Data.Time.Calendar.Gregorian",
        "Data.Time.Calendar.MonthDay", "Data.Time.Calendar.Types",
        "Data.Time.Clock.Internal.UTCTime", "Data.Time.Clock.Internal.DiffTime",
        "Data.Time.Format.Format.Class", "Data.Time.Format.Locale",
        "Data.Time.LocalTime.Internal.TimeOfDay", "Data.Time.LocalTime.Internal.TimeZone"}
IO_UNITS = {"filepath-1.5.4.0": FP, "time-1.15": TIME,
            "directory-1.3.10.0": {"System.Directory.Internal.Common", "System.Directory.Internal.Prelude"},
            "unix-2.8.8.0": {"System.Posix.Error"},
            "process-1.6.29.0": {"System.Process.Common", "System.Process.Environment.OsString"}}
EXCLUDED = {"System.Posix.Time", "System.Process", "System.Process.Internals",
            "Data.Time.Clock.System", "Data.Time.LocalTime.Internal.Foreign",
            "System.Directory.Internal", "System.Directory"}


def _mods(unit): return {s[3] for s in btc.CLOSURE_SPECS if s[1] == unit}


class RegressionTests(unittest.TestCase):
    def test_compact_canaries_and_serialized_spec(self) -> None:
        marks = btc.OOT_REQUIRED_CONTENT.get(CU, [])
        self.assertIn((COMPACT, '"name":"compactAdd"'), marks)
        self.assertIn((COMPACT, '"name":"compactSize"'), marks)
        self.assertIn(("GHC.Compact.Serialized.jstg.json", CU,
                       "libraries/ghc-compact", "GHC.Compact.Serialized"), btc.CLOSURE_SPECS)
        self.assertTrue(btc._is_batch_unit(CU))

    def test_stale_compact_doc_flags_rebuild(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            p = Path(td)
            (p / COMPACT).write_text('compactAdd# compactSize# "name":"getCompact"', encoding="utf-8")
            (p / "GHC.Compact.Serialized.jstg.json").write_text('"name":"importCompact"', encoding="utf-8")
            self.assertIn(CU, btc._stale_batch_units(p))  # primop refs != binders
            (p / COMPACT).write_text('"name":"compactAdd" "name":"compactSize"', encoding="utf-8")
            self.assertNotIn(CU, btc._stale_batch_units(p))

    def test_io_specs_present(self) -> None:
        for unit, mods in IO_UNITS.items():
            self.assertTrue(mods <= _mods(unit), f"{unit}: {mods - _mods(unit)}")
            self.assertTrue(btc._is_batch_unit(unit), unit)
            self.assertIn(unit + ".tar.gz", btc.OOT_TARBALLS.get(unit, ""))


class PositiveTests(unittest.TestCase):
    def test_sources_resolve(self) -> None:
        if not btc.PINNED_SOURCE.is_dir():
            self.skipTest("pinned GHC source tree absent here")
        for m in ("GHC.Compact", "GHC.Compact.Serialized"):
            src = btc.PINNED_SOURCE / "libraries/ghc-compact" / (m.replace(".", "/") + ".hs")
            self.assertTrue(src.is_file(), str(src))
        text = (btc.PINNED_SOURCE / "libraries/ghc-compact/GHC/Compact.hs").read_text(encoding="utf-8")
        self.assertIn("compactAdd ::", text); self.assertIn("compactSize ::", text)
        if not btc.HACKAGE_TARBALL_DIR.is_dir():
            self.skipTest("pinned hackage tarballs unavailable")
        with tempfile.TemporaryDirectory() as td:
            for unit in IO_UNITS:
                root = btc._oot_tarball_root(unit, Path(td))
                self.assertIsNotNone(root, unit)
                for s in btc.CLOSURE_SPECS:
                    if s[1] == unit:
                        self.assertIsNotNone(btc._oot_src_root(s[1], s[2], s[3], {unit: root}), str(s))

    def test_flags_and_clean_boundaries(self) -> None:
        self.assertEqual(btc.OOT_SRC_SUBDIR.get("time-1.15"), "lib")
        self.assertEqual(btc.OOT_EXTRA_FLAGS.get("filepath-1.5.4.0"), ["-cpp"])
        self.assertIn("-XGHC2021", btc.OOT_EXTRA_FLAGS.get("time-1.15", []))
        all_mods = {s[3] for s in btc.CLOSURE_SPECS}
        self.assertFalse(EXCLUDED & all_mods, EXCLUDED & all_mods)
        new_mods = set().union(*IO_UNITS.values()) | _mods(CU)
        self.assertFalse(new_mods & btc.DRIVER_VENDORED_CLOSURE_MODULES)


class NegativeTests(unittest.TestCase):
    def test_no_duplicate_specs(self) -> None:
        for key in (lambda s: s[0], lambda s: (s[1], s[3])):
            dups = [k for k, c in Counter(key(s) for s in btc.CLOSURE_SPECS).items() if c > 1]
            self.assertEqual(dups, [])

    def test_bogus_unit_refused(self) -> None:
        self.assertFalse(btc._is_batch_unit("bogus-9.9.9.9"))
        self.assertIsNone(btc._oot_src_root("bogus-9.9.9.9", "libraries/nope", "Nope", {}))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
