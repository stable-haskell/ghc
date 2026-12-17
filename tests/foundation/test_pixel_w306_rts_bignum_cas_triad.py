#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W306 RTS BigNat/float-classify/CAS triad (INV-QUAL-007).

Regression: BigNatOps.bigNatLog2 answered -1 (for [0]) / 63 (for [5,0]) on
non-canonical zero-top-limb carriers instead of falling back untouched,
unlike bigNatCtz. Positive: canonical log2/shift/divmod/powMod values,
float classify (-0.0/subnormal/NaN payload), encode (-0.0 underflow,
INT64_MIN), decode round-trip, and CAS/NAND old-witness semantics
(sign-extended Int8/Int16 ByteArray witnesses, zero-extended Word8/32
Addr witnesses, NAND old + win-only store). Negative: zero divisor /
zero modulus, null Addr, odd-token Word16, unaligned Word32, and
out-of-span lanes all refuse fail-closed.
"""
from __future__ import annotations

import os
import subprocess
import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac

ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/BignumCasFloatW306Check.java"
JAR = ROOT / ".build/jvm/ghc-jvm-rts.jar"


def _env() -> dict[str, str]:
    env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
    env.setdefault("JAVA_HOME", "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")
    return env


class W306Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.env = _env()
        cls.javac = resolve_javac(str(Path(cls.env["JAVA_HOME"]) / "bin" / "javac"))
        cls.java = str(Path(cls.javac).parent / "java")
        if not JAR.is_file():
            raise unittest.SkipTest("RTS jar missing: run `make rts-build-fast` first")
        cls.classes = cached_javac([CHECK], classpath=[JAR], javac_bin=cls.javac)

    def run_check(self) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [self.java, "-cp", f"{self.classes}:{JAR}", "ghcjvm.rts.BignumCasFloatW306Check"],
            capture_output=True, text=True, timeout=120, env=self.env, check=False)

    def test_positive_and_regression(self) -> None:
        proc = self.run_check()
        self.assertEqual(proc.returncode, 0, proc.stderr or proc.stdout)
        self.assertIn("bignum-cas-float-w306-checks", proc.stdout)

    def test_negative_refusals_inside_check(self) -> None:
        src = CHECK.read_text(encoding="utf-8")
        for name in ("log2-noncanonical-refuses", "quotword-zero-refuses",
                     "powmod-zero-mod-refuses", "casWord16-odd", "cas-null",
                     "casInt8-oob", "nand-null", "nand-array-oob"):
            self.assertIn(name, src)
        proc = self.run_check()
        self.assertEqual(proc.returncode, 0, proc.stderr or proc.stdout)

    def test_hygiene(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
