#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w306 slot-05 RTS compact-region accounting/ownership.

Regression: CompactOwned.freshBoxFor minted a plain Con.W1, parking the
owner edge in Con's weak side table, so a shared-box copy member did not
strongly retain its region (W12 strong-owner rule) and its edge died with
the region. Fix (CompactOwned.java): mint CompactOwned.W1 with the strong
volatile owner field and refuse a null source box. The committed
CompactRegionW306Check fails pre-fix at "reg fresh is CompactOwned.W1".
Positive (+): fresh-box payload/info/pristine source, the megablock
auto-append table (253->508/504, 509->764/756), T18757 two-megablock
allocator totals (504 blocks, 2064384 bytes, autosize pinned), unsigned
wrap/clamp at the Ops surface, and a real resumable copy session.
Negative (-): null box/session, negative/zero/overflow block counts,
unaligned autosize, zero-block new/resize (region unchanged), null
carrier, and non-positive resume steps all refuse closed.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "CompactRegionW306Check.java"
OWNED_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "CompactOwned.java"


def _run(test: unittest.TestCase) -> str:
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "CompactRegionOps.class").is_file():
        test.skipTest("built RTS classes unavailable; run make rts-build-fast first")
    classes = cached_javac([CHECK_SRC], classpath=[RTS_CLASSES])
    env = {k: v for k, v in os.environ.items() if k != "GHCRTS" and not k.startswith("GHC_JVM_")}
    env.pop("JAVA_TOOL_OPTIONS", None)
    proc = subprocess.run(
        [shutil.which("java") or "java", "--enable-native-access=ALL-UNNAMED",
         "-Xmx512m", "-cp", f"{classes}{os.pathsep}{RTS_CLASSES}",
         "ghcjvm.rts.CompactRegionW306Check"],
        capture_output=True, text=True, timeout=300, cwd=str(ROOT), env=env)
    test.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
    return proc.stdout


class TriadTests(unittest.TestCase):
    def test_regression_strong_owner(self) -> None:
        find_banned_git_log_s(__file__)
        out = _run(self)
        for leg in ("reg fresh is CompactOwned.W1", "reg region retained by member",
                    "reg owner edge survives GC"):
            self.assertIn("ok " + leg, out)
        src = OWNED_SRC.read_text(encoding="utf-8")
        self.assertIn("new CompactOwned.W1(box.info, box.w0, owner)", src)

    def test_positive_accounting_growth(self) -> None:
        out = _run(self)
        for leg in ("pos fresh distinct", "pos mblocks 253", "pos group 253",
                    "pos inventory 509", "pos t18757 allocator bytes",
                    "pos t18757 autosize unchanged", "pos big group",
                    "pos new wrap -1", "pos new clamp MIN",
                    "pos session result owned",
                    "CompactRegionW306Check: 43 checks passed"):
            self.assertIn(leg, out)

    def test_negative_refusals_and_hygiene(self) -> None:
        out = _run(self)
        for leg in ("neg freshBoxFor null", "neg resume null session",
                    "neg accounting negative", "neg mblocks zero",
                    "neg heap overflow blocks", "neg autosize unaligned",
                    "neg new zero-block", "neg resize zero-block",
                    "neg failed resize unchanged", "neg size null carrier",
                    "neg resume zero steps"):
            self.assertIn("ok " + leg, out)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)


if __name__ == "__main__":
    unittest.main()
