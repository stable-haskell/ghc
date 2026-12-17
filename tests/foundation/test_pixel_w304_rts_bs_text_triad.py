#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w304-10): ByteString/Text/MD5 primitive edges.

Regression: SWAR subtract-mask false positives counted a diff-0x01 byte
after an equal prefix as equal (skipWhitespace/leadingEq/leadingAny/
scanShortBytes); TextPrimitives accepted stray continuations, overlong
forms, surrogates and >U+10FFFF; zero-length reads from exact nullAddr#
refused in ByteStringPrimitives/FingerprintMd5; pack masked out-of-range
Word8# box contents instead of declining.
Positive: scalar boundaries U+0080..U+10FFFF measure/reverse, unsigned
0xFF scans, MD5 splits vs the JDK oracle, valid 0xFF pack.
Negative: out-of-span/negative MemchrIntrinsic windows and nonzero or
shifted nullAddr# uses refuse; source pins keep the exact mask and the
range/lead guards. Run ``make rts-build-fast`` first.

Standalone fpsCountAddr SWAR triad (own 20/20 tally, existing 48/48
preserved): regression ``[0x41, 0x40 x7]`` counting ``0x41`` gave 8,
exact 1 (subtract-mask borrow propagation); positive multichunk/
unaligned/all-256-needles differential vs the scalar oracle plus
end-to-end ``ByteStringOps.tryCountByte``; negative needle/span/length/
carrier refusals stay -1.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))

from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402

RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
BC_JAR = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "ByteStringTextW304Check.java"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"

_OUT: dict[str, str] = {}
_OUT_COUNT: dict[str, str] = {}


def _java() -> str:
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin", "java").is_file():
        return str(Path(home, "bin", "java"))
    found = shutil.which("java")
    if found:
        return found
    raise unittest.SkipTest("no java runtime available")


def _run_check() -> str:
    if "out" in _OUT:
        return _OUT["out"]
    if not RTS_JAR.is_file() or not BC_JAR.is_file():
        raise unittest.SkipTest("run make rts-build-fast first")
    classes = cached_javac([CHECK], classpath=[RTS_JAR, BC_JAR])
    env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
    cp = os.pathsep.join([str(classes), str(RTS_JAR), str(BC_JAR)])
    proc = subprocess.run(
        [_java(), "-cp", cp, "ghcjvm.rts.ByteStringTextW304Check"],
        capture_output=True, text=True, timeout=120, env=env, cwd=str(ROOT))
    _OUT["out"] = proc.stdout + proc.stderr
    _OUT["rc"] = str(proc.returncode)
    return _OUT["out"]


def _run_count_check() -> str:
    if "out" in _OUT_COUNT:
        return _OUT_COUNT["out"]
    if not RTS_JAR.is_file() or not BC_JAR.is_file():
        raise unittest.SkipTest("run make rts-build-fast first")
    classes = cached_javac([CHECK], classpath=[RTS_JAR, BC_JAR])
    env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
    cp = os.pathsep.join([str(classes), str(RTS_JAR), str(BC_JAR)])
    proc = subprocess.run(
        [_java(), "-cp", cp, "ghcjvm.rts.ByteStringTextW304Check$FpsCountW304Check"],
        capture_output=True, text=True, timeout=120, env=env, cwd=str(ROOT))
    _OUT_COUNT["out"] = proc.stdout + proc.stderr
    _OUT_COUNT["rc"] = str(proc.returncode)
    return _OUT_COUNT["out"]


class W304RegressionTest(unittest.TestCase):
    def test_check_passes(self):
        out = _run_check()
        self.assertEqual("0", _OUT.get("rc"), out[-2000:])
        self.assertIn("ByteStringTextW304Check: 48/48", out)

    def test_swar_diff01_regressions(self):
        out = _run_check()
        for name in ("swar-skipws-diff01", "swar-leadingEq-diff01",
                     "swar-leadingAny-diff01", "text-reverse-surrogate",
                     "prim-count-nulladdr0", "md5-nulladdr0-digest",
                     "pack-badword-256"):
            self.assertIn("ok " + name, out)

    def test_fpscount_check_passes(self):
        out = _run_count_check()
        self.assertEqual("0", _OUT_COUNT.get("rc"), out[-2000:])
        self.assertIn("FpsCountW304Check: 20/20", out)

    def test_fpscount_diff01_regression(self):
        out = _run_count_check()
        for name in ("fpscount-regression-diff01",
                     "fpscount-regression-diff01-needle40",
                     "fpscount-trycountbyte-diff01"):
            self.assertIn("ok " + name, out)


class W304PositiveTest(unittest.TestCase):
    def test_boundaries_and_unsigned(self):
        out = _run_check()
        for name in ("text-boundary-0", "text-boundary-7", "text-reverse-boundaries",
                     "swar-indexOf-ff", "swar-compare-ff", "pack-ff-done"):
            self.assertIn("ok " + name, out)

    def test_fpscount_boundaries_and_differential(self):
        out = _run_count_check()
        for name in ("fpscount-all-equal", "fpscount-absent",
                     "fpscount-multichunk-diff01", "fpscount-unaligned-prefix3",
                     "fpscount-differential-all256", "fpscount-differential-lengths",
                     "fpscount-tail-terminator-needle", "fpscount-tail-terminator-zero",
                     "fpscount-empty", "fpscount-boundary-ff",
                     "fpscount-trycountbyte-done"):
            self.assertIn("ok " + name, out)

    def test_no_fail_lines(self):
        self.assertNotIn("FAIL ", _run_check())
        self.assertNotIn("FAIL ", _run_count_check())


class W304NegativeTest(unittest.TestCase):
    def test_refusals_in_check(self):
        out = _run_check()
        for name in ("swar-negative-len", "swar-off-past-end-len0",
                     "text-badseq-4", "text-badseq-9", "prim-reverse-to-nulladdr0",
                     "md5-nulladdr1", "md5-pure1-len0"):
            self.assertIn("ok " + name, out)

    def test_fpscount_refusals_in_check(self):
        out = _run_count_check()
        for name in ("fpscount-negative-needle256", "fpscount-negative-needle-neg",
                     "fpscount-negative-len-overrun", "fpscount-negative-len-negative",
                     "fpscount-negative-pure", "fpscount-negative-null"):
            self.assertIn("ok " + name, out)

    def test_source_pins(self):
        mem = (SRC / "MemchrIntrinsic.java").read_text()
        ops = (SRC / "ByteStringOps.java").read_text()
        text = (SRC / "TextPrimitives.java").read_text()
        pack = (SRC / "ByteStringPackOps.java").read_text()
        self.assertIn("0x7F7F7F7F7F7F7F7F", mem)
        self.assertIn("0x7F7F7F7F7F7F7F7F", ops)
        self.assertNotIn("(x - ONES) & ~x & HIGHS", mem)
        self.assertNotIn("(x - SWAR_ONES) & ~x & SWAR_HIGHS", ops)
        self.assertIn("badSecond", text)
        self.assertIn("lead >= 0xC2", text)
        self.assertIn("& ~0xFFL", pack)
        addr_ops = (SRC / "AddrCopyOps.java").read_text()
        self.assertIn("0x7F7F7F7F7F7F7F7FL", addr_ops)
        self.assertNotIn("(hit - 0x0101010101010101L) & ~hit & 0x8080808080808080L",
                         addr_ops)

    def test_hygiene(self):
        self.assertEqual([], find_banned_git_log_s([Path(__file__)]))


if __name__ == "__main__":
    unittest.main()
