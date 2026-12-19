#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Array-free direct Thunk.ofRef2 triad (lowerThunk (0,2) arm).

Regression: a non-recursive local thunk capturing two references
and no words (the append worker's ``c : go cs zs`` sat thunk,
captures ``cs``/``zs``) emitted a fresh zero ``long[]`` plus a
fresh ``Object[2]`` and handed them to ``Thunk.of``, which
dispatched straight to ``new R2`` -- two dead allocations per
cell (profiled: 11.5 MB ``Object[2]`` + 8.4 MB zero ``long[]``
per run, Temurin and Graal, in bignum-arith-show append).
Pre-fix the emitted class contains the array-form
``Thunk.of:(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)...`` call and
no ``ofRef2``.

Positive (+): the profile-shaped append program prints the exact
independent length/checksum oracle on native, Temurin and Graal
(under ``-Xverify:all``), and ``hs.main.Append`` contains the
direct ``ghcjvm/rts/Thunk.ofRef2:(Lghcjvm/rts/Info;Ljava/lang/
Object;Ljava/lang/Object;)Lghcjvm/rts/Thunk;`` call.

Negative (-): the same worker additionally capturing a third
reference (``ws``, observable in the base case) keeps the
array-form ``Thunk.of`` call, emits no ``ofRef2``, and still
prints the exact oracle on all three runtimes -- the lane-array
fallback is preserved for shapes outside (0,1)/(0,2).
"""
import os
import subprocess
import unittest
import zipfile

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ARRAY_OF = ("ghcjvm/rts/Thunk.of:"
            "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)Lghcjvm/rts/Thunk;")
OF_REF2 = ("ghcjvm/rts/Thunk.ofRef2:"
           "(Lghcjvm/rts/Info;Ljava/lang/Object;Ljava/lang/Object;)"
           "Lghcjvm/rts/Thunk;")

# Keep the worker in its own class. The argument parser in Main
# builds unrelated single-word thunks that must use the array factory.
APPEND = """module Append (appOuter) where
{-# NOINLINE appOuter #-}
appOuter :: String -> String -> String
appOuter xs ys = go xs ys
  where
    {-# NOINLINE go #-}
    go :: String -> String -> String
    go [] zs = zs
    go (c : cs) zs = c : go cs zs
"""

POSITIVE = """module Main where
import Append (appOuter)
import System.Environment (getArgs)
numArg :: String -> Int
numArg = foldl (\\acc ch -> acc * 10 + (fromEnum ch - 48)) 0
main :: IO ()
main = do
  args <- getArgs
  case args of
    [a, b] -> do
      let xs = replicate (numArg a) 'x'
          ys = replicate (numArg b) 'y'
          zs = appOuter xs ys
      print (length zs)
      print (sum (map fromEnum zs))
    _ -> putStrLn "usage-app"
"""

# Same worker with a third captured reference lane: ws is read in
# the base case (its head, if any, prefixes the result), so the
# recursive sat thunk captures (cs, zs, ws) -- a (0,3) shape that
# must keep the lane-array Thunk.of arm.
APPEND3 = """module Append (appOuter3) where
{-# NOINLINE appOuter3 #-}
appOuter3 :: String -> String -> String -> String
appOuter3 xs ys ws = go xs ys ws
  where
    {-# NOINLINE go #-}
    go :: String -> String -> String -> String
    go [] zs ws = case ws of
      [] -> zs
      (d : _) -> d : zs
    go (c : cs) zs ws = c : go cs zs ws
"""

NEGATIVE = """module Main where
import Append (appOuter3)
import System.Environment (getArgs)
numArg :: String -> Int
numArg = foldl (\\acc ch -> acc * 10 + (fromEnum ch - 48)) 0
main :: IO ()
main = do
  args <- getArgs
  case args of
    [a, b, c] -> do
      let xs = replicate (numArg a) 'x'
          ys = replicate (numArg b) 'y'
          ws = replicate (numArg c) 'z'
          zs = appOuter3 xs ys ws
      print (length zs)
      print (sum (map fromEnum zs))
    _ -> putStrLn "usage-app3"
"""

POSITIVE_CASES = [(0, 0), (1, 0), (0, 3), (5, 7), (40, 17), (17, 40),
                  (100, 1)]
NEGATIVE_CASES = [(0, 0, 0), (3, 2, 0), (3, 2, 5), (40, 17, 1), (0, 4, 9)]


def _positive_expected(a, b):
    return f"{a + b}\n{120 * a + 121 * b}\n".encode()


def _negative_expected(a, b, c):
    extra_len = 1 if c > 0 else 0
    extra_sum = 122 if c > 0 else 0
    return f"{a + b + extra_len}\n{120 * a + 121 * b + extra_sum}\n".encode()


class ThunkRefTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal)

    def _build(self, name, src, worker):
        land = self.workdir(name)
        (land / "Append.hs").write_text(worker, encoding="utf-8")
        (land / "Main.hs").write_text(src, encoding="utf-8")
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"), "--entry", "main",
                "-o", "app.jar", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        return land / "app.jar", land

    def _worker_lines(self, jar, land):
        clsdir = land / "cls"
        (clsdir / "hs" / "main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs" / "main" / "Append.class").write_bytes(
                z.read("hs/main/Append.class"))
        res = self.run_program([
            str(self.jdk / "javap"), "-J-Xmx192m",
            "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
            "-c", "-p", "-s", "-cp", str(clsdir), "hs.main.Append"])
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

    def _check(self, name, src, worker, cases, expected):
        jar, land = self._build(name, src, worker)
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

    def test_regression_append_sat_direct_ofref2(self):
        jar, land = self._check("regression-thunkref2", POSITIVE, APPEND,
                                POSITIVE_CASES[:3], _positive_expected)
        dis = self._worker_lines(jar, land)
        self.assertIn(OF_REF2, dis)

    def test_positive_varied_lengths_exact_oracle(self):
        jar, land = self._check("positive-thunkref2", POSITIVE, APPEND,
                                POSITIVE_CASES, _positive_expected)
        dis = self._worker_lines(jar, land)
        self.assertIn(OF_REF2, dis)
        self.assertNotIn(ARRAY_OF, dis)

    def test_negative_three_ref_capture_keeps_array_of(self):
        jar, land = self._check("negative-thunkref3", NEGATIVE, APPEND3,
                                NEGATIVE_CASES, _negative_expected)
        dis = self._worker_lines(jar, land)
        self.assertIn(ARRAY_OF, dis)
        self.assertNotIn("ghcjvm/rts/Thunk.ofRef2:", dis)


if __name__ == "__main__":
    unittest.main()
