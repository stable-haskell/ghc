#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w312 RTS SIMD/vector + memory audit.

Defect: the allowUserFfi raw-word lane of ByteArrayPointerOps.readAddrArray
consulted the F-A2 pointer-cell table by exact key only, so a registered
cell partially overlapping the aligned load word (cell at byte 4 vs word
at 0) was missed and raw bits were minted as a pure token. Fix: delegate
to the refusing F-A2 load whenever firstOverlappingOffset finds any
overlapping cell (see Note in SimdVecOpsMemW312Check). Regression leg
fails pre-fix (admitted). (+): raw exact-cell/unregistered loads, pure
unaligned disjoint inert load, -0.0/sNaN min-max, W64-unsigned and
I8 MIN/-1 division, in-span negative-off Addr fill, SIMD oracle.
(-): overflow/partial spans refuse before mutation on fills, vector
transfers, pointer stores, SIMD ranges, and the malloc cap guard.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

from tests.foundation._jvm_test_cache import cached_javac

ROOT = Path(__file__).resolve().parents[2]
CHECK_SRC = (
    ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "SimdVecOpsMemW312Check.java"
)
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "ByteArrayPointerOps.java"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"

POS_LEGS = (
    "pos-raw-exact-cell-returns-target",
    "pos-raw-unregistered-pure-bits",
    "pos-pure-unaligned-disjoint-inert",
    "pos-minmax-negzero-and-snan",
    "pos-integral-w64-unsigned",
    "pos-integral-i8-min-neg1-wrap",
    "pos-fill-neg-off-addr-in-span",
    "pos-simd-sum-index-oracle",
)
NEG_LEGS = (
    "neg-pure-unaligned-overlap-refuses",
    "neg-fill-overflow-count-refuses-nomutate",
    "neg-fill-neg-off-bytearray-refuses",
    "neg-vecba-overflow-index-refuses",
    "neg-vecoff-partial-write-refuses-nomutate",
    "neg-nps-partial-cell-refuses",
    "neg-memory-cap-and-negative-refuse",
    "neg-simd-zero-len-past-end-refuses",
)


def _run(test: unittest.TestCase) -> str:
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "ByteArrayPointerOps.class").is_file():
        test.skipTest("built RTS classes unavailable; run make rts-build-fast first")
    with tempfile.TemporaryDirectory(prefix="w312-") as td:
        classes = cached_javac(
            [CHECK_SRC], classpath=[RTS_CLASSES], cache_root=Path(td) / "cache"
        )
        env = dict(os.environ)
        env.pop("JAVA_TOOL_OPTIONS", None)
        env.pop("GHCRTS", None)
        proc = subprocess.run(
            [
                shutil.which("java") or "java",
                "--enable-native-access=ALL-UNNAMED",
                "-Xmx512m",
                "-cp",
                f"{classes}{os.pathsep}{RTS_CLASSES}",
                "ghcjvm.rts.SimdVecOpsMemW312Check",
            ],
            capture_output=True,
            text=True,
            timeout=180,
            cwd=str(ROOT),
            env=env,
        )
        test.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        return proc.stdout


class TriadTests(unittest.TestCase):
    def test_regression(self) -> None:
        out = _run(self)
        self.assertIn("ok reg-raw-partial-overlap-refuses", out)
        src = RTS_SRC.read_text(encoding="utf-8")
        self.assertIn("table.firstOverlappingOffset(at) != null", src)

    def test_positive(self) -> None:
        out = _run(self)
        for leg in POS_LEGS:
            self.assertIn("ok " + leg, out)
        self.assertIn("SimdVecOpsMemW312Check PASS", out)

    def test_negative_and_hygiene(self) -> None:
        out = _run(self)
        for leg in NEG_LEGS:
            self.assertIn("ok " + leg, out)
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertLessEqual(len(text.splitlines()), 140)


if __name__ == "__main__":
    unittest.main()
