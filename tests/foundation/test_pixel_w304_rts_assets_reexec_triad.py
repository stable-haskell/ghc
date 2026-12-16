#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (W304 slot 09): RTS assets/reexec/manifest/CAS edges.

Regression: double release of an owned native-assets dir succeeded
(OWNED never forgotten); a NUL-bearing program arg rode execArgv toward
execv where C truncates it silently; freeze() aliased its >16-entry
input map; empty module names built trailing-slash prefixes.
Positive (+): verbatim argv forwarding (incl. +RTS args), valid unit
module prefixes, wide/empty manifest freeze, CAS happy lookup.
Negative (-): empty/segment-less modules, null share/freeze inputs,
null-valued manifest entries stay present, negative/null CasClassData
slots, null CasClassData lookup, empty sandbox paths, negative alloc
limits, NUL/null argv, double release, empty native index, zip-slip
asset paths, and empty wired images all fail closed with diagnostics.
Run after: make rts-build-fast
"""
from __future__ import annotations

import subprocess
import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build/jvm/rts"
SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/AssetsReexecW304Check.java"
OUT = None


def run_check():
    global OUT
    if OUT is None:
        javac = resolve_javac()
        compiled = cached_javac([CHECK], classpath=[RTS], javac_bin=javac)
        java = str(Path(javac).parent / "java")
        proc = subprocess.run(
            [java, "-cp", f"{compiled}:{RTS}", "ghcjvm.rts.AssetsReexecW304Check"],
            capture_output=True, text=True, timeout=300)
        OUT = (proc.returncode, proc.stdout + proc.stderr)
    return OUT


class W304Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS / "ghcjvm/rts/NativeAssets.class").is_file():
            raise unittest.SkipTest("RTS classes missing; run make rts-build-fast first")
        cls.rc, cls.text = run_check()

    def test_regression_check_green(self):
        self.assertEqual(self.rc, 0, self.text[-3000:])
        self.assertNotIn("FAIL ", self.text)

    def test_positive_rows(self):
        for row in ("ok unit.identity", "ok module.prefix", "ok manifest.wide-copy",
                    "ok manifest.empty", "ok cas.positive", "ok reexec.verbatim-args",
                    "ok assets.release-deletes", "ok loader.empty-dag"):
            self.assertIn(row, self.text)

    def test_negative_rows_refused(self):
        for row in ("ok module.null", "ok module.doubledot", "ok module.slash",
                    "ok manifest.freeze-null", "ok manifest.share-null",
                    "ok manifest.nullval-contains", "ok cas.negative-slot",
                    "ok cas.null-value", "ok caslink.null-data", "ok caslink.bad-type",
                    "ok loader.candidate-null", "ok loader.empty-sandbox",
                    "ok loader.negative-alloc", "ok loader.null-classdata",
                    "ok reexec.nul-arg", "ok reexec.null-arg", "ok reexec.nul-trace",
                    "ok assets.double-release", "ok assets.empty-index-jar",
                    "ok assets.zip-slip", "ok wired.empty", "ok wired.null"):
            self.assertIn(row, self.text)

    def test_source_pins(self):
        pins = {
            "NativeAssets.java": ("forgetOwned", "index is empty (0 bytes)"),
            "Reexec.java": ("NUL", "must not be null"),
            "ManifestStorage.java": ("containsKey", "new LinkedHashMap"),
            "UnitPaths.java": ("invalid module",),
            "CasClassData.java": ("negative depSlot", "null value"),
            "CasLinkBootstrap.java": ("null CasClassData",),
            "CasHiddenLoader.java": ("allocLimitBytes", "classDataFor returned null"),
            "WiredImage.java": ("empty image (0 bytes)",),
        }
        for name, needles in pins.items():
            body = (SRC / name).read_text(encoding="utf-8")
            for needle in needles:
                self.assertIn(needle, body, f"{name}:{needle}")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
