#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Production lifted-exit triad (-O1): the real canonical tail-sum
benchmark carries BOTH projected guard instances in one method
before its guarded backedge.

Regression: unlike the synthetic settled-loop source, the
canonical ``benchmarks/suite/tier1/tail-sum/Main.hs`` (with the
shared ``BenchmarkHarness``) is lambda-lifted by production, so
the Int64 loop exit becomes a separate top-level sibling (the
``$j``/``$wgo`` shape in the captured MSTG). Before sibling
exits were admitted, eligibility refused that sibling call and
the hot method kept only the raw-slot guard. Now the same
method (``b13$direct`` in the captured javap) must contain both
settled projections -- the lifted exit guard and the body guard
-- before one ``tryEnterBoundedTail`` guarded backward ``goto``.
The check is relative only: no fixed block or address numbers,
just both valid windows (reused settled-loop validator) ordered
before the bounded-tail entry and its backward transfer to at
or before the first window's gate head, within a single method.

Positive (+): other seed/bound canaries and the ``integer-tail``
variant print independently computed exact harness output
(``seed result`` + ``checksum``) through the installed
sandboxed ``run_jar`` path.

Negative (-): a descending strict loop keeps exact fallback
output but emits no both-guards-before-backedge method
(transactional decline), and the canonical jar refuses
``--iterations 0`` with no stdout.
"""
import os
import re
import subprocess
import unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)
from tests.foundation import test_goal0037_production_settled_loop_triad as settled

ROOT = Path(__file__).resolve().parents[2]
CANONICAL_MAIN = ROOT / "benchmarks/suite/tier1/tail-sum/Main.hs"
CANONICAL_HARNESS = ROOT / "benchmarks/harness/BenchmarkHarness.hs"

DECLINED = """module Main where
{-# NOINLINE guarded70 #-}
guarded70 :: Int -> Int -> Int
guarded70 !acc !i
  | i <= 0 = acc
  | otherwise = guarded70 (acc + i) (i - 1)
main :: IO ()
main = print (guarded70 0 3)
"""


def expected_output(n, seed_base):
    # Independent canary: harness seedFor(base, 0) with warmup 0,
    # one iteration; tailSum64/integerTail both sum (i xor seed)
    # for i=1..n (small positives, no Int64 wrap), masked, then
    # harness mix(0, result) masked to 31 bits.
    seed = 1 + seed_base % 2147483646
    result = sum(i ^ seed for i in range(1, n + 1)) & 0x7FFFFFFF
    checksum = (result + 1013904223) & 0x7FFFFFFF
    return f"{seed} {result}\nchecksum {checksum}\n".encode()


class ProductionLiftedExitTriadTest(InstalledCompilerFixture):
    _canonical = None  # (jar, land, javap_lines), built once per class

    def _boot_jar(self):
        for var in ("GHC_JVM_TESTSUITE_BOOT_JAR",
                    "GHC_JVM_PRODUCTION_BOOT_JAR"):
            cand = Path(os.environ.get(var, ""))
            if cand.is_file():
                return cand
        cand = ROOT / ".build/boot-archive/boot-archive.jar"
        if cand.is_file():
            return cand
        self.skipTest("set GHC_JVM_TESTSUITE_BOOT_JAR to the combined "
                      "production archive")

    def _compile_main(self, name, staged):
        land = self.workdir(name)
        for fname, data in staged:
            (land / fname).write_bytes(data)
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self._boot_jar()), "--entry", "main",
                "-o", "app.jar", f"-i{land}", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        return land / "app.jar", land

    def canonical(self):
        if type(self)._canonical is None:
            jar, land = self._compile_main(
                "lifted-exit-canonical",
                [("Main.hs", CANONICAL_MAIN.read_bytes()),
                 ("BenchmarkHarness.hs", CANONICAL_HARNESS.read_bytes())])
            type(self)._canonical = (jar, land, self._javap_lines(jar, land))
        return type(self)._canonical

    _javap_lines = settled.SettledLoopTriadTest.javap_lines

    @staticmethod
    def both_before_backedge(lines):
        # One method segment holding >=2 valid projected windows
        # strictly before its tryEnterBoundedTail, with a later
        # backward goto to at/before the first window's gate head.
        for seg in settled.SettledLoopTriadTest._segments(lines):
            valid = [i for i, ln in enumerate(seg)
                     if "unwrapIfCon" in ln and "invokestatic" in ln
                     and settled.SettledLoopTriadTest._window(seg, i)[0]]
            if len(valid) < 2:
                continue
            try_idx = next((k for k, ln in enumerate(seg)
                            if "tryEnterBoundedTail" in ln), None)
            if try_idx is None or sum(1 for i in valid if i < try_idx) < 2:
                continue
            if valid[0] < 14:
                continue
            head = settled.SettledLoopTriadTest._addr(seg[valid[0] - 14])
            if head is None:
                continue
            for ln in seg[try_idx:]:
                m = re.match(r"(\d+):\s+goto\s+(\d+)\b", ln)
                if (m and int(m.group(2)) < int(m.group(1))
                        and int(m.group(2)) <= head):
                    return True
        return False

    def run_canonical(self, n, seed_base, extra=()):
        jar, _, _ = self.canonical()
        r = self.run_jar(jar, "--n", str(n), "--seed", str(seed_base),
                         "--iterations", "1", "--warmup", "0", *extra)
        self.assertEqual((r.returncode, r.stdout, r.stderr),
                         (0, expected_output(n, seed_base), b""))
        return r

    def test_regression_canonical_both_guards_before_backedge(self):
        _, land, lines = self.canonical()
        # Staged sources are byte-identical to the canonical repo
        # sources (real production input, not a synthetic copy).
        self.assertEqual((land / "Main.hs").read_bytes(),
                         CANONICAL_MAIN.read_bytes())
        self.assertEqual((land / "BenchmarkHarness.hs").read_bytes(),
                         CANONICAL_HARNESS.read_bytes())
        self.run_canonical(12, 42)
        self.assertTrue(self.both_before_backedge(lines))

    def test_positive_other_seed_bound_and_integer_tail_exact(self):
        self.run_canonical(20, 7)
        self.run_canonical(12, 42, ("--variant", "integer-tail"))
        _, _, lines = self.canonical()
        self.assertTrue(self.both_before_backedge(lines))

    def test_negative_descending_declines_and_bad_iterations_refused(self):
        jar, land = self._compile_main(
            "lifted-exit-negative", [("Main.hs", DECLINED.encode())])
        r = self.run_jar(jar)
        self.assertEqual((r.returncode, r.stdout, r.stderr), (0, b"6\n", b""))
        self.assertFalse(self.both_before_backedge(self._javap_lines(jar, land)))
        cjar, _, _ = self.canonical()
        bad = self.run_jar(cjar, "--n", "12", "--seed", "42",
                           "--iterations", "0", "--warmup", "0")
        self.assertNotEqual(bad.returncode, 0)
        self.assertEqual(bad.stdout, b"")
        self.assertIn(b"--iterations must be > 0",
                      bad.stdout + bad.stderr)


if __name__ == "__main__":
    unittest.main()
