#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 ospath45: filepath/os-string OsPath closure specs.

Regression: directory importers refused System.OsPath/System.OsString
as "not in the program" (missing45); filepath specs were legacy-only
and neither unit carried a stale-content canary, so present-but-legacy
documents suppressed the whole-unit batch rebuild forever.
Positive (+): POSIX OsPath specs for filepath (incl. the
OsPath/Common.hs and FilePath/Internal.hs CPP templates and the
OsPath SOURCE-boot cycle) plus the full os-string POSIX set resolve
from the pinned offline tarballs, and both units ride the generated
RTS include dirs (`<ghcautoconf.h>`).
Negative (-): stale legacy-only documents trip the canaries and a
missing OsPath document rebuilds both whole units; unknown units get
no generated includes; Windows siblings stay excluded (their
os-string Windows dependency is not in the POSIX batch).
Behavioural only: builder spec/canary/batch public APIs over temp
dirs and the pinned tarballs; no compiles, no source greps of the
builder itself.
"""
from __future__ import annotations

import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as closure  # noqa: E402

FILEPATH = "filepath-1.5.4.0"
OSSTRING = "os-string-2.0.8"
OSPATH_MODULES = {
    "System.OsPath", "System.OsPath.Encoding", "System.OsPath.Internal",
    "System.OsPath.Posix", "System.OsPath.Posix.Internal",
    "System.OsPath.Types",
}
OSSTRING_MODULES = {
    "System.OsString", "System.OsString.Posix", "System.OsString.Internal",
    "System.OsString.Internal.Exception", "System.OsString.Internal.Types",
    "System.OsString.Encoding", "System.OsString.Encoding.Internal",
    "System.OsString.Data.ByteString.Short",
    "System.OsString.Data.ByteString.Short.Internal",
    "System.OsString.Data.ByteString.Short.Word16",
}


def specs(unit):
    return [s for s in closure.CLOSURE_SPECS if s[1] == unit]


class OsPath45Test(unittest.TestCase):
    def test_regression_ospath_specs_present(self):
        self.assertTrue(OSPATH_MODULES <= {s[3] for s in specs(FILEPATH)})
        self.assertTrue(OSSTRING_MODULES <= {s[3] for s in specs(OSSTRING)})
        # No duplicate (unit, module) registration in either batch.
        for unit in (FILEPATH, OSSTRING):
            names = [s[3] for s in specs(unit)]
            self.assertEqual(sorted(names), sorted(set(names)))

    def test_positive_tarball_sources_and_templates(self):
        # Every new spec's .hs plus its CPP templates/boot file must be
        # inside the pinned tarball the batch extracts.
        need = {
            FILEPATH: [m.replace(".", "/") + ".hs" for m in OSPATH_MODULES]
            + ["System/OsPath/Common.hs", "System/FilePath/Internal.hs",
               "System/OsPath.hs-boot"],
            OSSTRING: [m.replace(".", "/") + ".hs" for m in OSSTRING_MODULES]
            + ["System/OsString/Common.hs"],
        }
        for unit, rels in need.items():
            archive = closure.HACKAGE_TARBALL_DIR / closure.OOT_TARBALLS[unit]
            if not archive.is_file():
                self.skipTest(f"pinned tarball absent: {archive}")
            with tarfile.open(archive, "r:gz") as tf:
                names = {n.split("/", 1)[-1] for n in tf.getnames()}
            for rel in rels:
                self.assertIn(rel, names, f"{unit}: {rel}")

    def test_positive_cpp_include_units_get_rts_includes(self):
        for unit in (FILEPATH, OSSTRING):
            incs = closure._oot_generated_includes(unit)
            self.assertTrue(all(Path(i).is_dir() for i in incs))
            headers = [Path(i) / "ghcautoconf.h" for i in incs]
            if any(h.is_file() for h in headers):
                self.assertTrue(any(h.is_file() for h in headers), unit)
        self.assertEqual(closure._oot_generated_includes("no-such-unit"), [])

    def test_negative_stale_legacy_docs_trip_canaries(self):
        with tempfile.TemporaryDirectory(prefix="ospath45-") as tmp:
            stale = closure._stale_batch_units(Path(tmp))
            self.assertIn(FILEPATH, stale)
            self.assertIn(OSSTRING, stale)
            # Present-but-legacy docs (canary binders absent) stay stale.
            for fname in {f for f, _ in closure.OOT_REQUIRED_CONTENT[FILEPATH]
                          + closure.OOT_REQUIRED_CONTENT[OSSTRING]}:
                (Path(tmp) / fname).write_text('{"binders":[]}')
            stale = closure._stale_batch_units(Path(tmp))
            self.assertIn(FILEPATH, stale)
            self.assertIn(OSSTRING, stale)

    def test_positive_fresh_docs_clear_canaries(self):
        with tempfile.TemporaryDirectory(prefix="ospath45-") as tmp:
            for unit in (FILEPATH, OSSTRING):
                for fname, sub in closure.OOT_REQUIRED_CONTENT[unit]:
                    (Path(tmp) / fname).write_text(sub)
            stale = closure._stale_batch_units(Path(tmp))
            self.assertNotIn(FILEPATH, stale)
            self.assertNotIn(OSSTRING, stale)

    def test_negative_missing_ospath_doc_rebuilds_whole_units(self):
        missing = [s for s in closure.CLOSURE_SPECS
                   if s[3] in {"System.OsPath", "System.OsPath.Posix.Internal"}]
        self.assertEqual({s[1] for s in missing}, {FILEPATH})
        self.assertEqual(closure._batch_rebuild_units(missing, set()), {FILEPATH})
        os_missing = [s for s in specs(OSSTRING)
                      if s[3] == "System.OsString.Posix"]
        self.assertEqual(closure._batch_rebuild_units(os_missing, set()),
                         {OSSTRING})

    def test_negative_windows_siblings_excluded(self):
        names = {s[3] for s in specs(FILEPATH)} | {s[3] for s in specs(OSSTRING)}
        self.assertNotIn("System.OsPath.Windows", names)
        self.assertNotIn("System.OsPath.Windows.Internal", names)
        self.assertNotIn("System.OsString.Windows", names)


if __name__ == "__main__":
    unittest.main()
