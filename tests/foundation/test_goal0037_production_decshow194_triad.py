#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Production pinned-decimal trial triad (installed, -O1): the exact
``ghc-internal:GHC.Internal.Show`` worker ``$w$cshowsPrec2`` carries
the ``BigNatOps.cshowsPrec2(Fiber,J,Object,Object,Info,Info,Info,Info,Info)Z``
trial (gate poll, one evaluated-snapshot peek, exact guest body on
any decline) in the boot ``GHC.Internal.Show`` class.

Regression: a wide negative at prec 7 renders parenthesised behind
the trial, and the boot class segment for the worker must contain a
real ``invokestatic`` to ``BigNatOps.cshowsPrec2`` with the exact
descriptor after the ``pureRecMustBail`` poll.  The worker method
name alone contains ``cshowsPrec2`` as a substring.
Check the call site and the placement of the fuel debit on success.

Positive (+): ``showsPrec`` boundaries (prec -1/0/6 stay bare, 7 and
``maxBound`` parenthesise negatives only), zero/small/Int64-edge
signs, wide multi-limb values under the 2048-byte backing cap
(runtime-computed, no large literals), explicit suffixes, and lazy
prefixes that never force a bottom suffix or bottom tail.

Negative (-): values beyond the 2048-byte cap (``10^6000``) refuse
the fast trial and keep the exact slow guest rendering (lengths,
sign, prefix); a bottom suffix demanded in full and a bottom
integer are caught, and ordinary rendering is exact afterwards --
a refusal never touches registers, charges, or later output.

Each source is compiled by the installed unified ghc as a
production-ABI jar, run with ``-Xverify:all`` on both pinned
JVM 25s, and byte-compared with the pinned native oracle plus
expectations computed independently here in Python.
"""
import os
import re
import json
import subprocess
import unittest
import zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
SHOW_CLASS = "hs/ghc-internal/GHC/Internal/Show.class"
CALL_RE = re.compile(
    r"invokestatic\s+\S+\s+// Method ghcjvm/rts/BigNatOps\.cshowsPrec2:"
    r"\(Lghcjvm/rts/Fiber;JLjava/lang/Object;Ljava/lang/Object;"
    r"(?:Lghcjvm/rts/Info;){5}\)Z")

REGRESSION = """module Main where
main :: IO ()
main = do
  putStrLn (showsPrec 7 (-42 :: Integer) "")
  putStrLn (showsPrec 6 (-42 :: Integer) "")
  putStrLn (show (negate ((2 :: Integer) ^ (200 :: Int))))
  putStrLn (show ((10 :: Integer) ^ (300 :: Int)))
"""

POSITIVE = """module Main where
main :: IO ()
main = do
  putStrLn (showsPrec (-1) (-42 :: Integer) "")
  putStrLn (showsPrec 0 (-42 :: Integer) "")
  putStrLn (showsPrec 6 (-42 :: Integer) "")
  putStrLn (showsPrec 7 (-42 :: Integer) "")
  putStrLn (showsPrec 100 (-42 :: Integer) "")
  putStrLn (showsPrec (maxBound :: Int) (-42 :: Integer) "")
  putStrLn (showsPrec 7 (42 :: Integer) "")
  putStrLn (showsPrec 7 (0 :: Integer) "")
  putStrLn (showsPrec 7 (-42 :: Integer) "XYZ")
  putStrLn (showsPrec 0 (123 :: Integer) "abc")
  putStrLn (show (0 :: Integer))
  putStrLn (show (-1 :: Integer))
  putStrLn (show (negate (9223372036854775807 :: Integer)))
  putStrLn (show (negate ((2 :: Integer) ^ (700 :: Int))))
  putStrLn (showsPrec 7 (negate ((2 :: Integer) ^ (700 :: Int))) "")
  putStrLn (take 3 (showsPrec 7 (-42 :: Integer) (error "suffix-bottom")))
  putStrLn (take 4 (showsPrec 0 ((10 :: Integer) ^ (50 :: Int)) (error "suffix-bottom")))
  putStrLn (take 2 (showsPrec 6 (-12345 :: Integer) (error "suffix-bottom")))
  let x = ((10 :: Integer) ^ (19 :: Int)) * ((10 :: Integer) ^ (19 :: Int)) - 1
  putStrLn (show x)
"""

NEGATIVE = """module Main where
import Control.Exception (SomeException, evaluate, try)
main :: IO ()
main = do
  let big = (10 :: Integer) ^ (6000 :: Int)
  print (length (show big))
  print (length (showsPrec 7 (negate big) ""))
  putStrLn (take 3 (show big))
  putStrLn (take 3 (showsPrec 7 (-42 :: Integer) (error "suffix-bottom")))
  r1 <- try (evaluate (length (showsPrec 7 (-42 :: Integer) (error "suffix-bottom")))) :: IO (Either SomeException Int)
  case r1 of
    Left _ -> putStrLn "caught-suffix"
    Right v -> print v
  r2 <- try (evaluate (length (show (error "int-bottom" :: Integer)))) :: IO (Either SomeException Int)
  case r2 of
    Left _ -> putStrLn "caught-int"
    Right v -> print v
  putStrLn (show (-42 :: Integer))
  print (length (show (negate big)))
"""


class ProductionDecShow194TriadTest(InstalledCompilerFixture):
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
        comp = subprocess.run(
            [str(self.native_ghc), "-O1", "-o", str(native), "Main.hs"],
            cwd=land, timeout=300, capture_output=True, env=dict(os.environ))
        self.assertEqual(comp.returncode, 0, comp.stderr[-2000:])
        self.assertTrue(native.is_file())
        res = self.run_program([str(native)])
        self.assertEqual((res.returncode, res.stdout, res.stderr),
                         (0, expected, b""))
        return jar, land

    def assert_show_binding(self, land):
        # Extract the boot Show class exactly as shipped and require
        # the trial call site inside the worker's own method segment,
        # after the pureRecMustBail gate poll.  A constant-pool/name
        # substring (the worker name contains "cshowsPrec2") fails.
        boot = self._boot_jar()
        clsdir = land / "bootcls"
        target = clsdir / SHOW_CLASS
        target.parent.mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(boot) as z:
            self.assertIn(SHOW_CLASS, z.namelist())
            target.write_bytes(z.read(SHOW_CLASS))
            module = json.loads(z.read(SHOW_CLASS.removesuffix(".class") + ".link.json"))
            labels = [r["label"] for r in module["bindings"]
                      if r["id"]["name"] == "$w$cshowsPrec2"]
            self.assertEqual(len(labels), 1)
            direct = f" b{labels[0]}$direct("
        javap = self.jdk / "javap"
        res = subprocess.run(
            [str(javap), "-c", "-p", "-cp", str(clsdir),
             "hs.ghc-internal.GHC.Internal.Show"],
            capture_output=True, text=True, timeout=120, env=self.child)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        lines = [ln.strip() for ln in res.stdout.splitlines()]
        segments, cur = [], []
        for ln in lines:
            if re.match(r"(public|private|protected)\b.*\(.*\);\s*$", ln):
                if cur:
                    segments.append(cur)
                cur = [ln]
            elif cur:
                cur.append(ln)
        if cur:
            segments.append(cur)
        worker = [s for s in segments if direct in s[0]]
        self.assertTrue(worker, "no $w$cshowsPrec2 worker segment in boot Show")
        for seg in worker:
            calls = [i for i, ln in enumerate(seg) if CALL_RE.search(ln)]
            polls = [i for i, ln in enumerate(seg) if "pureRecMustBail" in ln]
            if calls and polls and polls[0] < calls[0]:
                i = calls[0]
                self.assertIn("ifeq", seg[i + 1])
                self.assertTrue(any("putfield" in w and "Fiber.fuel:J" in w
                                    for w in seg[i + 2:i + 10]))
                return lines
        self.fail("boot Show worker segment binds no gated "
                  f"BigNatOps.cshowsPrec2 call: {[s[0] for s in worker]}")

    def test_regression_prec7_wide_and_boot_binding(self):
        expected = "".join([
            "(-42)\n", "-42\n", f"{-(2 ** 200)}\n", "1" + "0" * 300 + "\n",
        ]).encode()
        _jar, land = self.check("regression-decshow194", REGRESSION, expected)
        self.assert_show_binding(land)

    def test_positive_prec_boundaries_sign_suffix_laziness(self):
        wide = str(2 ** 700)
        expected = "".join([
            "-42\n", "-42\n", "-42\n", "(-42)\n", "(-42)\n", "(-42)\n",
            "42\n", "0\n", "(-42)XYZ\n", "123abc\n", "0\n", "-1\n",
            "-9223372036854775807\n", f"-{wide}\n", f"(-{wide})\n",
            "(-4\n", "1000\n", "-1\n", "9" * 38 + "\n",
        ]).encode()
        self.check("positive-decshow194", POSITIVE, expected)

    def test_negative_oversized_and_bottom_refusals_keep_guest(self):
        expected = (b"6001\n6004\n100\n(-4\ncaught-suffix\ncaught-int\n"
                    b"-42\n6002\n")
        self.check("negative-decshow194", NEGATIVE, expected)


if __name__ == "__main__":
    unittest.main()
