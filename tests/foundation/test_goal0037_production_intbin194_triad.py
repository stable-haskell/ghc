#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Installed Integer binary-call triad (-O1): the compiler-emitted
``IntegerFastOps.evalBinaryOrNull`` site over real ``.hs`` sources.

Check that a decline branches around the fuel debit. Earlier trial
code charged the fast path even when the ordinary guest call had to
run. Exercise signed division at both machine bounds, including the
wide result of dividing -(2^63) by -1.

Positive (+): all four sign combinations of quot/rem/div/mod,
``2^63``-crossing quot/rem/div/mod, big multiply (both signs), big
``xor``/``and``/``or`` on negative/wide operands, and add/sub across
``-(2^63)``/``2^63`` boundaries -- exact on both pinned JVMs and the
native oracle.

Negative (-): a zero divisor for quot/rem/div/mod declines to the
imported call and throws (caught, exact markers); an ignored
argument is neither forced nor duplicated (``keepFirst 42 (error)``
prints 42); a forced bottom operand on either side of a binary op
throws and is caught exactly.  Every emitted binary site must keep
its ``astore`` + ``ifnull`` decline-to-fallback (a null answer is
never fabricated into a value).

Each source is compiled by the installed unified ghc, run under
-Xverify:all on both pinned JVMs, compared byte-exactly with the
pinned native oracle, and the actual ``evalBinaryOrNull`` calls are
measured in the jar bytecode with javap.
"""
import os
import unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)
from tests.foundation import test_goal0037_production_settled_loop_triad as settled

ROOT = Path(__file__).resolve().parents[2]

OPS = """{-# NOINLINE q194 #-}
q194 :: Integer -> Integer -> Integer
q194 a b = quot a b
{-# NOINLINE r194 #-}
r194 :: Integer -> Integer -> Integer
r194 a b = rem a b
{-# NOINLINE d194 #-}
d194 :: Integer -> Integer -> Integer
d194 a b = div a b
{-# NOINLINE m194 #-}
m194 :: Integer -> Integer -> Integer
m194 a b = mod a b
{-# NOINLINE add194 #-}
add194 :: Integer -> Integer -> Integer
add194 a b = a + b
{-# NOINLINE sub194 #-}
sub194 :: Integer -> Integer -> Integer
sub194 a b = a - b
{-# NOINLINE mul194 #-}
mul194 :: Integer -> Integer -> Integer
mul194 a b = a * b
"""

REGRESSION = "module Main where\n" + OPS + """main :: IO ()
main = do
  print (q194 (-7) 2)
  print (r194 (-7) 2)
  print (d194 (-7) 2)
  print (m194 (-7) 2)
  print (q194 7 (-2))
  print (r194 7 (-2))
  print (d194 7 (-2))
  print (m194 7 (-2))
  print (q194 (-9223372036854775808) (-1))
  print (r194 (-9223372036854775808) (-1))
  print (d194 (-9223372036854775808) (-1))
  print (m194 (-9223372036854775808) (-1))
  print (q194 10 9223372036854775808)
  print (r194 10 9223372036854775808)
  print (q194 (-9223372036854775808) 2)
  print (r194 (-9223372036854775808) 2)
"""

POSITIVE = """module Main where
import Data.Bits ((.&.), (.|.), xor)
{-# NOINLINE xor194 #-}
xor194 :: Integer -> Integer -> Integer
xor194 a b = xor a b
{-# NOINLINE and194 #-}
and194 :: Integer -> Integer -> Integer
and194 a b = a .&. b
{-# NOINLINE or194 #-}
or194 :: Integer -> Integer -> Integer
or194 a b = a .|. b
""" + OPS + """main :: IO ()
main = do
  print (q194 (-7) (-2))
  print (r194 (-7) (-2))
  print (d194 (-7) (-2))
  print (m194 (-7) (-2))
  print (q194 7 2)
  print (r194 7 2)
  print (d194 7 2)
  print (m194 7 2)
  print (q194 9223372036854775808 7)
  print (r194 9223372036854775808 7)
  print (q194 (-9223372036854775808) 7)
  print (r194 (-9223372036854775808) 7)
  print (d194 (-9223372036854775808) 7)
  print (m194 (-9223372036854775808) 7)
  print (q194 18446744073709551615 97)
  print (r194 18446744073709551615 97)
  print (mul194 100000000000000000039 100000000000000000007)
  print (mul194 (-100000000000000000039) 12345)
  print (xor194 (-1) 9223372036854775808)
  print (xor194 9223372036854775808 9223372036854775807)
  print (and194 (-8) (2^70 + 13))
  print (or194 (-(2^65)) 5)
  print (sub194 (-9223372036854775808) 1)
  print (add194 9223372036854775808 1)
"""

NEGATIVE = """module Main where
import Control.Exception (SomeException, evaluate, try)
{-# NOINLINE keepFirst194 #-}
keepFirst194 :: Integer -> Integer -> Integer
keepFirst194 a _ = a
""" + OPS + """main :: IO ()
main = do
  z1 <- try (evaluate (q194 10 0)) :: IO (Either SomeException Integer)
  case z1 of
    Left _ -> putStrLn "caught194-quot-zero"
    Right v -> print v
  z2 <- try (evaluate (r194 10 0)) :: IO (Either SomeException Integer)
  case z2 of
    Left _ -> putStrLn "caught194-rem-zero"
    Right v -> print v
  z3 <- try (evaluate (d194 10 0)) :: IO (Either SomeException Integer)
  case z3 of
    Left _ -> putStrLn "caught194-div-zero"
    Right v -> print v
  z4 <- try (evaluate (m194 10 0)) :: IO (Either SomeException Integer)
  case z4 of
    Left _ -> putStrLn "caught194-mod-zero"
    Right v -> print v
  print (keepFirst194 42 (error "int194-must-not-force"))
  b1 <- try (evaluate (add194 1 (error "int194-need-right"))) :: IO (Either SomeException Integer)
  case b1 of
    Left _ -> putStrLn "caught194-add-bottom-r"
    Right v -> print v
  b2 <- try (evaluate (add194 (error "int194-need-left") 1)) :: IO (Either SomeException Integer)
  case b2 of
    Left _ -> putStrLn "caught194-add-bottom-l"
    Right v -> print v
  print (add194 40 2)
"""

REGRESSION_EXPECTED = (
    b"-3\n-1\n-4\n1\n-3\n1\n-4\n-1\n"
    b"9223372036854775808\n0\n9223372036854775808\n0\n"
    b"0\n10\n-4611686018427387904\n0\n"
)
POSITIVE_EXPECTED = (
    b"3\n-1\n3\n-1\n3\n1\n3\n1\n"
    b"1317624576693539401\n1\n"
    b"-1317624576693539401\n-1\n-1317624576693539402\n6\n"
    b"190172619316593315\n60\n"
    b"10000000000000000004600000000000000000273\n"
    b"-1234500000000000000481455\n"
    b"-9223372036854775809\n18446744073709551615\n"
    b"1180591620717411303432\n-36893488147419103227\n"
    b"-9223372036854775809\n9223372036854775809\n"
)
NEGATIVE_EXPECTED = (
    b"caught194-quot-zero\ncaught194-rem-zero\n"
    b"caught194-div-zero\ncaught194-mod-zero\n"
    b"42\ncaught194-add-bottom-r\ncaught194-add-bottom-l\n42\n"
)


class ProductionIntBin194TriadTest(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal)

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

    def build(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src, encoding="utf-8")
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self._boot_jar()), "--entry", "main",
                "-o", "app.jar", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        return land / "app.jar", land

    def run_vm(self, java, jar):
        cmd = [str(java), "-Xverify:all", "-Xmx256m",
               "--enable-native-access=ALL-UNNAMED",
               f"-Djava.io.tmpdir={self.cwd}",
               "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
               "-jar", str(jar)]
        return self.run_program(cmd)

    def check(self, name, src, expected):
        jar, land = self.build(name, src)
        for java in self.vms:
            r = self.run_vm(java, jar)
            self.assertEqual((r.returncode, r.stdout, r.stderr),
                             (0, expected, b""), f"{java}: {r.stderr[-1000:]!r}")
        native = land / "native_app"
        res = self._run_native(land, native)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual((res.stdout, res.stderr), (expected, b""))
        return jar, land

    def _run_native(self, land, native):
        import subprocess
        comp = subprocess.run(
            [str(self.native_ghc), "-O1", "-o", str(native), "Main.hs"],
            cwd=land, timeout=300, capture_output=True,
            env=dict(os.environ))
        self.assertEqual(comp.returncode, 0, comp.stderr[-2000:])
        self.assertTrue(native.is_file())
        return self.run_program([str(native)])

    def assert_binary_calls(self, jar, land):
        # Measure the actual call: every evalBinaryOrNull site in the
        # jar must store its answer then branch on null to the
        # decline fallback within the next few instructions.
        lines = settled.SettledLoopTriadTest.javap_lines(self, jar, land)
        calls = bad = 0
        for seg in settled.SettledLoopTriadTest._segments(lines):
            for i, ln in enumerate(seg):
                if "IntegerFastOps.evalBinaryOrNull" not in ln:
                    continue
                if "invokestatic" not in ln:
                    continue
                calls += 1
                window = seg[i + 1:i + 6]
                stored = any("astore" in w for w in window)
                declined = any("ifnull" in w for w in window)
                if not (stored and declined):
                    bad += 1
                    continue
                # A null result must branch around the debit. The fallback
                # charges its own call, so a debit on a miss spends fuel twice.
                polls = [j for j in range(i) if "pureRecMustBail" in seg[j]]
                self.assertTrue(polls)
                j = next(j for j in range(i + 1, i + 6) if "ifnull" in seg[j])
                def debit(line):
                    return "putfield" in line and "Fiber.fuel:J" in line
                self.assertFalse(any(map(debit, seg[polls[-1]:j])))
                self.assertTrue(any(map(debit, seg[j + 1:j + 9])))
        self.assertGreaterEqual(calls, 1)
        self.assertEqual(bad, 0)
        return lines

    def test_regression_min_and_signs(self):
        jar, land = self.check("regression-intbin194", REGRESSION,
                               REGRESSION_EXPECTED)
        self.assert_binary_calls(jar, land)

    def test_positive_wide_and_bitwise(self):
        jar, land = self.check("positive-intbin194", POSITIVE,
                               POSITIVE_EXPECTED)
        self.assert_binary_calls(jar, land)

    def test_negative_zero_lazy_and_bottom(self):
        jar, land = self.check("negative-intbin194", NEGATIVE,
                               NEGATIVE_EXPECTED)
        self.assert_binary_calls(jar, land)


if __name__ == "__main__":
    unittest.main()
