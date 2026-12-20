#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Trusted ConN lane adoption triad (lowerConValue general arm).

Regression: a ``Shape.N`` constructor (nine lazy fields) built its
fresh ``long[]``/``Object[]`` lanes in generated code and handed
them to ``Con.make``, which dispatched to ``ConN`` and cloned both
arrays again (production profile ab284: ``Object.clone`` at
``Con$ConN.<init>:2782`` from generated ``Con.make`` callers on
Temurin and Graal). Post-fix the worker class calls
``Con.ofTrustedArrays`` and no ``Con.make``; the fresh arrays are
adopted because their only escape is that call.

Positive (+): the Wide program prints the exact independent
oracle on native, Temurin and Graal (under ``-Xverify:all``).

Negative (-): a flat three-field constructor keeps the ``Con.make``
call, emits no ``ofTrustedArrays``, and still prints the exact
oracle on all three runtimes.
"""
import os
import subprocess
import unittest
import zipfile

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

MAKE = ("ghcjvm/rts/Con.make:"
        "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)Lghcjvm/rts/Con;")
TRUSTED = ("ghcjvm/rts/Con.ofTrustedArrays:"
           "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)"
           "Lghcjvm/rts/Con$ConN;")

WIDE = """module Wide (wideOuter, Wide(..)) where
data Wide = Wide Int Int Int Int String String String String String
{-# NOINLINE wideOuter #-}
wideOuter :: Int -> String -> Wide
wideOuter n s = Wide n (n + 1) (n + 2) (n + 3) s s s s s
"""

POSITIVE = """module Main where
import Wide (wideOuter, Wide(..))
import System.Environment (getArgs)
numArg :: String -> Int
numArg = foldl (\\acc ch -> acc * 10 + (fromEnum ch - 48)) 0
main :: IO ()
main = do
  args <- getArgs
  case args of
    [a, b] -> do
      let n = numArg a
          s = replicate (numArg b) 'x'
          Wide w1 w2 w3 w4 s1 s2 s3 s4 s5 = wideOuter n s
      print (w1 + w2 + w3 + w4 + length s1 + length s2 + length s3
             + length s4 + length s5)
      print (sum (map fromEnum s1) + sum (map fromEnum s2)
             + sum (map fromEnum s3) + sum (map fromEnum s4)
             + sum (map fromEnum s5))
    _ -> putStrLn "usage-wide"
"""

SMALL = """module Small (smallOuter, Small(..)) where
data Small = Small Int String String
{-# NOINLINE smallOuter #-}
smallOuter :: Int -> String -> Small
smallOuter n s = Small n s s
"""

NEGATIVE = """module Main where
import Small (smallOuter, Small(..))
import System.Environment (getArgs)
numArg :: String -> Int
numArg = foldl (\\acc ch -> acc * 10 + (fromEnum ch - 48)) 0
main :: IO ()
main = do
  args <- getArgs
  case args of
    [a, b] -> do
      let n = numArg a
          s = replicate (numArg b) 'y'
          Small w s1 s2 = smallOuter n s
      print (w + length s1 + length s2)
      print (sum (map fromEnum s1) + sum (map fromEnum s2))
    _ -> putStrLn "usage-small"
"""

POSITIVE_CASES = [(0, 0), (1, 0), (0, 3), (5, 7), (40, 17)]
NEGATIVE_CASES = [(0, 0), (3, 2), (40, 17)]


def _positive_expected(a, b):
    return f"{4 * a + 6 + 5 * b}\n{600 * b}\n".encode()


def _negative_expected(a, b):
    return f"{a + 2 * b}\n{242 * b}\n".encode()


class ConTrustedTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal)

    def _build(self, name, src, worker, worker_mod):
        land = self.workdir(name)
        (land / f"{worker_mod}.hs").write_text(worker, encoding="utf-8")
        (land / "Main.hs").write_text(src, encoding="utf-8")
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"), "--entry", "main",
                "-o", "app.jar", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        return land / "app.jar", land

    def _worker_lines(self, jar, land, worker_mod):
        clsdir = land / "cls"
        (clsdir / "hs" / "main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs" / "main" / f"{worker_mod}.class").write_bytes(
                z.read(f"hs/main/{worker_mod}.class"))
        res = self.run_program([
            str(self.jdk / "javap"), "-J-Xmx192m",
            "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
            "-c", "-p", "-s", "-cp", str(clsdir), f"hs.main.{worker_mod}"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        return res.stdout.decode()

    def _run_vm(self, java, jar, *args):
        cmd = [str(java), "-Xverify:all", "-Xmx256m",
               "--enable-native-access=ALL-UNNAMED",
               f"-Djava.io.tmpdir={self.cwd}",
               "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
               "-jar", str(jar), *args]
        return self.run_program(cmd)

    def _run_native(self, land, *args):
        native = land / "native_app"
        if not native.is_file():
            comp = subprocess.run(
                [str(self.native_ghc), "-O1", "-o", str(native), "Main.hs"],
                cwd=land, timeout=300, capture_output=True, env=dict(os.environ))
            self.assertEqual(comp.returncode, 0, comp.stderr[-2000:])
            self.assertTrue(native.is_file())
        return self.run_program([str(native), *args])

    def _check(self, name, src, worker, mod, cases, expected):
        jar, land = self._build(name, src, worker, mod)
        for case in cases:
            argv = [str(v) for v in case]
            want = expected(*case)
            for java in self.vms:
                r = self._run_vm(java, jar, *argv)
                self.assertEqual((r.returncode, r.stdout, r.stderr),
                                 (0, want, b""), f"{java}: {r.stderr[-1000:]!r}")
            r = self._run_native(land, *argv)
            self.assertEqual((r.returncode, r.stdout, r.stderr), (0, want, b""))
        return jar, land

    def test_regression_wide_shape_n_adopts_fresh_lanes(self):
        jar, land = self._check("regression-contrusted", POSITIVE, WIDE, "Wide",
                                POSITIVE_CASES[:3], _positive_expected)
        dis = self._worker_lines(jar, land, "Wide")
        self.assertIn(TRUSTED, dis)
        self.assertNotIn(MAKE, dis)

    def test_positive_varied_lengths_exact_oracle(self):
        jar, land = self._check("positive-contrusted", POSITIVE, WIDE, "Wide",
                                POSITIVE_CASES, _positive_expected)
        dis = self._worker_lines(jar, land, "Wide")
        self.assertIn(TRUSTED, dis)
        self.assertNotIn(MAKE, dis)

    def test_negative_flat_shape_keeps_make(self):
        jar, land = self._check("negative-contrusted", NEGATIVE, SMALL, "Small",
                                NEGATIVE_CASES, _negative_expected)
        dis = self._worker_lines(jar, land, "Small")
        self.assertIn(MAKE, dis)
        self.assertNotIn("ghcjvm/rts/Con.ofTrustedArrays:", dis)


if __name__ == "__main__":
    unittest.main()
