#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Counted iterate/drop/take fusion: live triad.

Word-bitops ``-O1`` shape: ``take n (drop 1 (iterate f seed))`` lowers
as ``case iterate f seed -> case $wunsafeDrop 1 -> $wunsafeTake n``,
paying cons+thunk per element twice. ``fuseCountedIterate`` (before
lambda lift) rewrites only that chain into one lazy counted chain:
head ``f seed`` bound once as a shared thunk, ``n==1`` singleton,
else recurse ``n-1`` (replicating ``$wunsafeTake``), heads never
forced by skip/spine demand.
Regression: pre-fix the fused binding's link refs name ``iterate``
and ``$wunsafeTake``; post-fix they must not (by binding name from
``Main.link.json`` refs, never numeric labels). Positive (+): strict
seeded sums (count 1, wrap seeds, larger counts) vs Python oracle and
native GHC, Temurin+GraalVM 25 ``-Xverify:all``. Negative (-):
spine-only ``length`` over bottom step/seed returns the count while
demanding the head sum catches; shared ``let xs = iterate ...`` used
twice and an impostor drop worker (``fakeDrop _ xs = xs``) keep exact
unfused semantics and link ``iterate``; ``iterate'`` unfused; literal
``take 0``/``drop 0`` keep public semantics. One compile, all legs.
"""
import json, os, subprocess, unittest, zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Control.Exception (SomeException, evaluate, try)
import Data.List (foldl', iterate')
import System.Environment (getArgs)
lcg :: Int -> Int
lcg x = x * 1103515245 + 12345
{-# NOINLINE bottomStep #-}
bottomStep :: Int -> Int
bottomStep _ = error "bottom-f"
{-# NOINLINE fakeDrop #-}
fakeDrop :: Int -> [Int] -> [Int]
fakeDrop _ xs = xs
{-# NOINLINE counted #-}
counted :: Int -> Int -> [Int]
counted n seed = take n (drop 1 (iterate lcg seed))
{-# NOINLINE fusedSum #-}
fusedSum :: Int -> Int -> IO Int
fusedSum n seed = pure $! foldl' (+) 0 (counted n seed)
{-# NOINLINE spineLen #-}
spineLen :: Int -> Int
spineLen n = length (take n (drop 1 (iterate bottomStep 0)))
{-# NOINLINE seedSpineLen #-}
seedSpineLen :: Int -> Int
seedSpineLen n = length (take n (drop 1 (iterate lcg (error "bottom-seed"))))
{-# NOINLINE headSum #-}
headSum :: Int
headSum = foldl' (+) 0 (take 3 (drop 1 (iterate bottomStep 0)))
{-# NOINLINE sharedSum #-}
sharedSum :: Int -> Int -> IO Int
sharedSum n seed =
  let xs = iterate lcg seed
  in pure $! (foldl' (+) 0 (take n (drop 1 xs)) + foldl' (+) 0 (take n xs))
{-# NOINLINE impostorSum #-}
impostorSum :: Int -> Int -> IO Int
impostorSum n seed = pure $! foldl' (+) 0 (take n (fakeDrop 1 (iterate lcg seed)))
{-# NOINLINE strictSum #-}
strictSum :: Int -> Int -> IO Int
strictSum n seed = pure $! foldl' (+) 0 (take n (drop 1 (iterate' lcg seed)))
{-# NOINLINE publicSum #-}
publicSum :: Int -> Int -> IO Int
publicSum n seed = pure $! foldl' (+) 0 (take n (drop 0 (iterate lcg seed)))
main :: IO ()
main = do
  args <- getArgs
  case args of
    ("sum" : ns : ss : _) -> fusedSum (read ns) (read ss) >>= print
    ("spine" : ns : _) -> print (spineLen (read ns))
    ("seedspine" : ns : _) -> print (seedSpineLen (read ns))
    ("head" : _) -> do
      r <- (try (evaluate headSum) :: IO (Either SomeException Int))
      case r of { Left _ -> putStrLn "caught"; Right v -> print v }
    ("shared" : ns : ss : _) -> sharedSum (read ns) (read ss) >>= print
    ("impostor" : ns : ss : _) -> impostorSum (read ns) (read ss) >>= print
    ("strict" : ns : ss : _) -> strictSum (read ns) (read ss) >>= print
    ("drop0" : ns : ss : _) -> publicSum (read ns) (read ss) >>= print
    ("take0" : ss : _) -> print (length (take 0 (drop 1 (iterate lcg (read ss :: Int)))))
    _ -> putStrLn "usage"
"""

def wrap(n): return ((n + 2**63) % 2**64) - 2**63
def stream(seed, k):
    # iterate lcg seed, first k elements (seed itself first)
    xs, x = [], wrap(seed)
    for _ in range(k):
        xs.append(x); x = wrap(x * 1103515245 + 12345)
    return xs
def ssum(xs): return str(wrap(sum(xs))) + "\n"

class CountedIterateLiveTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal)
        cls._built = None

    def _built_fixture(self):
        if self._built is None:
            land = self.workdir("counted")
            (land / "Main.hs").write_text(SRC)
            args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                    "--boot-jar", str(self.libexec / "boot.jar"),
                    "--entry", "main", "-o", "app.jar", "Main.hs"]
            self.compile(self.ghc, args, "app.jar", land)
            native = land / "native_app"
            c = subprocess.run([str(self.native_ghc), "-O1", "-o", str(native), "Main.hs"],
                               cwd=land, timeout=300, capture_output=True, env=dict(os.environ))
            self.assertEqual(c.returncode, 0, c.stderr[-2000:])
            self._built = (land / "app.jar", native)
        return self._built

    def _run_vm(self, java, jar, *a):
        return self.run_program([str(java), "-Xverify:all", "-Xmx256m",
                                 "--enable-native-access=ALL-UNNAMED",
                                 f"-Djava.io.tmpdir={self.cwd}",
                                 "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
                                 "-jar", str(jar), *a])

    def _check(self, rows):
        jar, native = self._built_fixture()
        for argv, wantb in rows:
            want = (0, wantb.encode() if isinstance(wantb, str) else wantb, b"")
            for java in self.vms:
                r = self._run_vm(java, jar, *argv)
                self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: {java}")
            r = self.run_program([str(native), *argv])
            self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: native")

    def _refs(self, stem):
        jar, _ = self._built_fixture()
        with zipfile.ZipFile(jar) as z:
            rows = json.loads(z.read("hs/main/Main.link.json"))["bindings"]
        local = {b["id"]["name"]: b["refs"] for b in rows}
        self.assertIn(stem, local)
        pending, seen, names = [stem], set(), set()
        while pending:
            name = pending.pop()
            if name in seen:
                continue
            seen.add(name)
            for ref in local[name]:
                if (ref["unit"], ref["module"]) == ("main", "Main"):
                    if ref["name"] in local:
                        pending.append(ref["name"])
                elif (ref["unit"], ref["module"]) == ("ghc-internal", "GHC.Internal.List"):
                    names.add(ref["name"])
        return names

    def test_regression_fused_binding_links_no_iterate_or_unsafe_take(self):
        refs = self._refs("counted")
        self.assertNotIn("iterate", refs)
        self.assertNotIn("$wunsafeTake", refs)

    def test_positive_strict_seeded_sums(self):
        rows = []
        for n, seed in [(1, 0), (1, 7), (5, 0), (4, -3), (9, 12345), (64, 2**62), (257, -2**63)]:
            rows.append((("sum", str(n), str(seed)), ssum(stream(seed, n + 1)[1:])))
        self._check(rows)

    def test_negative_spine_only_never_forces_bottom_f_or_seed(self):
        rows = [(("spine", str(n)), f"{n}\n") for n in (1, 2, 4, 17)]
        rows += [(("seedspine", str(n)), f"{n}\n") for n in (1, 3, 8)]
        rows.append((("head",), "caught\n"))
        self._check(rows)

    def test_negative_shared_source_retained_and_still_links_iterate(self):
        self.assertIn("iterate", self._refs("sharedSum"))
        rows = []
        for n, seed in [(1, 5), (6, 0), (20, -99)]:
            xs = stream(seed, n + 1)
            rows.append((("shared", str(n), str(seed)), ssum([wrap(sum(xs[1:])) + wrap(sum(xs[:n]))])))
        self._check(rows)

    def test_negative_impostor_drop_worker_not_fused(self):
        self.assertIn("iterate", self._refs("impostorSum"))
        rows = [(("impostor", str(n), str(seed)), ssum(stream(seed, n)))
                for n, seed in [(1, 3), (5, 0), (33, 777)]]
        self._check(rows)

    def test_negative_iterate_prime_and_public_zero_counts(self):
        self.assertIn("iterate'", self._refs("strictSum"))
        rows = [(("strict", str(n), str(seed)), ssum(stream(seed, n + 1)[1:]))
                for n, seed in [(1, 0), (6, 42)]]
        rows += [(("drop0", str(n), str(seed)), ssum(stream(seed, n)))
                 for n, seed in [(1, 9), (7, -5)]]
        rows.append((("take0", "123"), "0\n"))
        self._check(rows)

if __name__ == "__main__":
    unittest.main()
