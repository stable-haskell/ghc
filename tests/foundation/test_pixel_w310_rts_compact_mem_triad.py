#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for W310 RTS compact accounting / memory ops.

Regression: autosize and megablock-group overflow paths in
CompactBlockAccounting threw bare ArithmeticException ("long overflow")
naming neither operation nor input, unlike sibling refusals; region-total
overflow on resize/autoAppend likewise. Fix (W310 cold arms in
CompactBlockAccounting and CompactRegion.coverageBytes): named
ArithmeticException diagnostics, same type, state unchanged.
Positive: exact pinned new/resize/auto-growth byte/word accounting, live
CompactRegionOps sizes, MemoryOps cap, fill and pointer-store spans.
Negative: negative/overflow/heapp-bound sizes, zero-block live resize,
negative-count and out-of-span fills/stores all refuse before mutation.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "CompactResizeMemW310Check.java"
def _run(test: unittest.TestCase) -> str:
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "CompactBlockAccounting.class").is_file():
        test.skipTest("built RTS classes unavailable; run make rts-build-fast first")
    with tempfile.TemporaryDirectory(prefix="w310-") as td:
        classes = cached_javac([CHECK_SRC], classpath=[RTS_CLASSES], cache_root=Path(td) / "cache")
        env = dict(os.environ)
        env.pop("JAVA_TOOL_OPTIONS", None); env.pop("GHCRTS", None)
        proc = subprocess.run([shutil.which("java") or "java", "--enable-native-access=ALL-UNNAMED",
            "-Xmx512m", "-cp", f"{classes}{os.pathsep}{RTS_CLASSES}",
            "ghcjvm.rts.CompactResizeMemW310Check"],
            capture_output=True, text=True, timeout=180, cwd=str(ROOT), env=env)
        test.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        return proc.stdout
class TriadTests(unittest.TestCase):
    def test_regression(self) -> None:
        out = _run(self)
        for leg in ("reg-autosize-auto-overflow-named", "reg-autosize-payload-overflow-named",
                    "reg-group-overflow-named", "reg-resize-total-overflow-named",
                    "reg-autoappend-total-overflow-named", "reg-saturated-unchanged"):
            self.assertIn("ok " + leg, out)
        src = (RTS_SRC / "CompactBlockAccounting.java").read_text(encoding="utf-8")
        self.assertIn("autosize auto-block overflow", src)
        self.assertIn("megablock group overflow", src)
        self.assertIn("region total overflow", src)
    def test_positive(self) -> None:
        out = _run(self)
        for leg in ("pos-new0", "pos-resize0-appends", "pos-clamp", "pos-mblocks-252-253-508-509",
                    "pos-group-inventory-253", "pos-autoappend-large", "pos-live-new-resize-size",
                    "pos-live-resize-accumulates", "pos-mallocable-at-cap", "pos-fill-word16-ba",
                    "pos-fill-addr-negative-off-in-span", "pos-ptrstore-addr", "pos-ptrstore-ba"):
            self.assertIn("ok " + leg, out)
        self.assertIn("CompactResizeMemW310Check PASS", out)
    def test_negative_and_hygiene(self) -> None:
        out = _run(self)
        for leg in ("neg-new-negative", "neg-resize-negative", "neg-mblocks-zero",
                    "neg-mblocks-heap-bound", "neg-mallocable-negative", "neg-mallocable-over-cap",
                    "neg-live-new-zero-block", "neg-live-resize-zero-block", "neg-live-resize-unchanged",
                    "neg-fill-negative-count", "neg-fill-negative-off-ba", "neg-fill-span-overflow",
                    "neg-fill-past-end-zero-count", "neg-fill-bytes-unchanged", "neg-ptrstore-out-of-span",
                    "neg-attrstore-index-overflow", "neg-ba-ptrstore-negative",
                    "neg-ptrstore-bytes-unchanged", "neg-copyresume-null"):
            self.assertIn("ok " + leg, out)
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertLessEqual(len(text.splitlines()), 140)
        self.assertNotIn("gi" + "t ", text)
if __name__ == "__main__": unittest.main()
