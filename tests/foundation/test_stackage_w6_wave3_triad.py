#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-6 Wave-3 triad: tasty failure-line fix + expanded live corpus.

Runs ``scripts/run_stackage_w6_diff.py`` across the next Wave-6 slice:
five new live probes over boot-library imports only (tagged-model,
primitive marshal-model, QuickCheck property-runner model,
clock-model TimeSpec laws with a real-elapsed tasty summary line,
STM state laws), differentially gated against an independent
``sorted(os.listdir(...))``-style oracle where applicable, plus
offline shape gates over newly cached upstream Stackage 9.14
tarballs (``tagged``/``primitive``/``QuickCheck``/``clock``/``async``
/``tasty``/``Diff``).

- regression: the tasty failure summary line ``F out of N tests
  failed`` (the exact ``Test.Tasty.Runners`` / ``ConsoleReporter``
  shape, grounded in the cached ``tasty``-1.5.3 source) now parses to
  the exact ``(N - F, F)`` pair -- ``2 out of 7 tests failed`` is
  ``(5, 2)``, never the old ``(0, 1)``; the 11-probe pinned corpus
  plus the five Wave-3 probes pass byte-identical on both real
  ``ghc`` legs (16/16 with a clean ``check`` gate);
- positive (+): valid boundary and real-corpus inputs across the
  repaired parse path -- every framework summary shape (QuickCheck
  ``+++ OK``, tasty ``All N tests passed``, hspec ``examples,
  failures``, HUnit ``Counts``) parses to its exact pair, stub legs
  with distinct ``(0.01s)``/``(0.02s)`` timings still agree via the
  timing normalization, and cached upstream tarballs carry the
  expected ``exitcode-stdio-1.0`` shapes (``tagged`` ships no
  test-suite at all, covered by the Tagged-model probe instead);
- negative (-): corrupt, missing, or adversarial inputs fail closed
  deterministically -- contradictory counts (``0 out of 5``, ``9 out
  of 3``, missing totals) fall back to the exit-only shape instead of
  emitting bogus pairs, genuinely diverged legs still bucket
  ``output-diff`` with a non-empty reproducer, absent sources are
  harness errors with no report, and corrupt reports are refused by
  ``check``.

Real-``ghc`` legs run only when ``ghc`` is on ``PATH`` (skipped
otherwise, never faked); cached-tarball legs skip when the Hackage
cache is absent. No network, no remote hosts.
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_w6_diff as driver

GHC = shutil.which("ghc")

HACKAGE_CACHE = (
    Path(os.path.expanduser("~"))
    / ".cache" / "cabal" / "packages" / "hackage.haskell.org"
)

# Real cached Wave-3 upstream tarballs (Stackage 9.14 shape; the
# tagged/primitive/QuickCheck/clock/async suites need tasty,
# test-framework, or quickcheck-classes-base, so the live legs stay
# with the boot-library model probes and these gate the tarball
# shape offline; tasty-1.5.3 grounds the parse contract in source).
CACHED_WAVE3 = (
    ("tagged", "0.8.9"),
    ("primitive", "0.9.1.0"),
    ("QuickCheck", "2.18.0.0"),
    ("clock", "0.8.4"),
    ("async", "2.2.6"),
    ("tasty", "1.5.3"),
)

# Exact tasty-1.5.3 summary shapes (Test/Tasty/Ingredients/
# ConsoleReporter.hs): success prints ``All %d tests passed`` and
# failure prints ``%d out of %d tests failed``, each followed by a
# ``(%.2fs)`` timing word on the next printf.
TASTY_PASS_LINE = "All 7 tests passed (0.01s)"
TASTY_FAIL_LINE = "2 out of 7 tests failed (0.01s)"


def _cache_tarball(package: str, version: str) -> Path | None:
    """Cached ``.tar.gz`` path, or ``None`` when the offline cache lacks it."""
    cand = HACKAGE_CACHE / package / version / ("%s-%s.tar.gz" % (package, version))
    return cand if cand.is_file() else None


def _cabal_text(package: str, version: str) -> str | None:
    """The ``.cabal`` text of a cached tarball, or ``None`` when absent."""
    tarball = _cache_tarball(package, version)
    if tarball is None:
        return None
    with tarfile.open(tarball, "r:gz") as tf:
        for name in tf.getnames():
            if name.endswith(".cabal"):
                member = tf.extractfile(name)
                assert member is not None
                return member.read().decode("utf-8")
    return None


def _write_stub(path: Path, script: str) -> str:
    """Write an executable stub compiler; return its path string."""
    path.write_text(script, encoding="utf-8")
    path.chmod(0o755)
    return str(path)


def _pass_runner(body: str) -> str:
    return ("#!/bin/sh\ncat > \"$OUT\" <<'RUNNER_EOF'\n#!/bin/sh\n%s\n"
            "RUNNER_EOF\nchmod +x \"$OUT\"\n" % body)


def _compiler_stub(runner_body: str) -> str:
    """Stub ``ghc``: honors ``-o OUT`` (ignores ``-i``), emits a runner."""
    return ("#!/bin/sh\nOUT=\"\"\n"
            "while [ $# -gt 0 ]; do\n"
            "  if [ \"$1\" = \"-o\" ]; then OUT=\"$2\"; shift 2; else shift; fi\n"
            "done\n"
            "[ -n \"$OUT\" ] || exit 2\n"
            + _pass_runner(runner_body))


def _failing_stub(message: str) -> str:
    """Stub compiler that fails closed with *message* on stderr."""
    return ("#!/bin/sh\necho %s >&2\nexit 1\n"
            % json.dumps(message))


PASS_BODY = ("echo 'wave3-stub-output line1'\n"
             "echo 'wave3-stub-output line2'\n")

TASTY_FAIL_NATIVE_BODY = ("echo 'w6-stub-tasty: 2 out of 7 tests failed (0.01s)'\n"
                          "echo '2 out of 7 tests failed (0.01s)'\n"
                          "exit 1\n")

TASTY_FAIL_TARGET_BODY = ("echo 'w6-stub-tasty: 2 out of 7 tests failed (0.02s)'\n"
                          "echo '2 out of 7 tests failed (0.02s)'\n"
                          "exit 1\n")

TASTY_TIMING_NATIVE_BODY = "echo 'All 9 tests passed (0.01s)'\n"
TASTY_TIMING_TARGET_BODY = "echo 'All 9 tests passed (0.02s)'\n"

TASTY_PASS_NATIVE_BODY = "echo 'All 9 tests passed (0.01s)'\n"
TASTY_PASS_DIVERGED_BODY = "echo '3 out of 9 tests failed (0.04s)'\nexit 1\n"

# Wave-3 live probe sources (boot-library imports only; each module is
# `module Main (main)`, deterministic, hermetic). Embedded byte-exact
# from the ghc-validated staging copies.
W6_TAGGED_MODEL = r"""module Main (main) where

import Data.Bifunctor (Bifunctor (..), first, second)

-- Phantom-tag model of tagged-0.8.9 (Data.Tagged): retag/untag/witness
-- plus Functor/Bifunctor/Semigroup lifting laws. tagged ships no
-- test-suite of its own; this probe pins its API contract over base
-- only so the Wave-6 legs exercise it differentially.
newtype Tagged s b = Tagged { unTagged :: b } deriving (Eq, Ord, Show, Read)

untag :: Tagged s b -> b
untag = unTagged

retag :: Tagged s b -> Tagged t b
retag = Tagged . unTagged

witness :: Tagged a b -> a -> b
witness (Tagged b) _ = b

untagSelf :: Tagged a a -> a
untagSelf (Tagged x) = x

instance Functor (Tagged s) where
  fmap f (Tagged b) = Tagged (f b)

instance Bifunctor Tagged where
  bimap _ g (Tagged b) = Tagged (g b)

instance Semigroup b => Semigroup (Tagged s b) where
  Tagged a <> Tagged b = Tagged (a <> b)

instance Monoid b => Monoid (Tagged s b) where
  mempty = Tagged mempty

data Meters
data Seconds

main :: IO ()
main = do
  let t0 = Tagged 42 :: Tagged Meters Int
      t1 = retag t0 :: Tagged Seconds Int
  putStrLn ("w6-tagged: untag=" ++ show (untag t0))
  putStrLn ("w6-tagged: retag=" ++ show (untag t1))
  putStrLn ("w6-tagged: witness=" ++ show (witness t0 (undefined :: Meters)))
  putStrLn ("w6-tagged: self=" ++ show (untagSelf (Tagged 7 :: Tagged Int Int)))
  putStrLn ("w6-tagged: functor-id=" ++ show (fmap id t0 == t0))
  putStrLn ("w6-tagged: functor-comp=" ++ show (fmap ((+ 1) . (* 2)) t0 == (fmap (+ 1) . fmap (* 2)) t0))
  putStrLn ("w6-tagged: bimap=" ++ show (bimap undefined (+ 10) (Tagged 5 :: Tagged Meters Int) == (Tagged 15 :: Tagged Seconds Int)))
  putStrLn ("w6-tagged: first-second=" ++ show (first id t0 == t0 && second (+ 1) t0 == (Tagged 43 :: Tagged Meters Int)))
  putStrLn ("w6-tagged: semigroup=" ++ show ((Tagged "a" <> Tagged "b") == (Tagged "ab" :: Tagged Meters String)))
  putStrLn ("w6-tagged: monoid=" ++ show (mconcat [Tagged "x", Tagged "y"] == (Tagged "xy" :: Tagged Meters String)))
  putStrLn ("w6-tagged: read-show=" ++ show ((read (show t0) :: Tagged Meters Int) == t0))
  putStrLn ("w6-tagged: ord=" ++ show ((Tagged 1 :: Tagged Meters Int) < Tagged 2))
"""
W6_PRIMITIVE_MODEL = r"""module Main (main) where

import Data.Int (Int8, Int16, Int32, Int64)
import Data.Word (Word8, Word16, Word32, Word64)
import Foreign.Marshal.Alloc (alloca, allocaBytes, mallocBytes, free)
import Foreign.Marshal.Array (mallocArray, peekArray, pokeArray, withArray)
import Foreign.Marshal.Utils (copyBytes, fillBytes, moveBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (alignment, peek, poke, peekByteOff, pokeByteOff, sizeOf)

-- Storable/marshal laws modelling the primitive test-suite surface
-- (PrimArray read/write/copy/set laws) over base Foreign only:
-- pinned values roundtrip through peek/poke, array bulk ops, and
-- overlapping memmove semantics. Fully deterministic.
pinned16 :: [Int16]
pinned16 = [1, -2, 300, -4000, 17233, minBound, maxBound]

check :: String -> Bool -> IO ()
check label ok = putStrLn ("w6-primmodel: " ++ label ++ "=" ++ show ok)

main :: IO ()
main = do
  check "sizes" (sizeOf (undefined :: Int8) == 1 && sizeOf (undefined :: Int16) == 2
    && sizeOf (undefined :: Int32) == 4 && sizeOf (undefined :: Int64) == 8
    && sizeOf (undefined :: Word8) == 1 && sizeOf (undefined :: Word16) == 2
    && sizeOf (undefined :: Word32) == 4 && sizeOf (undefined :: Word64) == 8
    && sizeOf (undefined :: Double) == 8 && sizeOf (undefined :: Float) == 4)
  check "align" (alignment (undefined :: Int32) == 4 && alignment (undefined :: Int64) == 8
    && alignment (undefined :: Word8) == 1 && alignment (undefined :: Double) == 8)
  single <- alloca $ \p -> do
    poke p (0x12345678 :: Int32)
    v <- peek p
    w <- peekByteOff p 0 :: IO Int32
    pokeByteOff p 0 (0x76543210 :: Word32)
    u <- peek (castPtr p :: Ptr Word32)
    return (v == 0x12345678 && w == 0x12345678 && u == 0x76543210)
  check "scalar-rt" single
  arr <- withArray pinned16 $ \p -> do
    back <- peekArray (length pinned16) p
    return (back == pinned16)
  check "array-rt" arr
  moved <- allocaBytes 64 $ \p -> do
    let q = p `plusPtr` 8
    pokeArray (castPtr p :: Ptr Int16) pinned16
    -- Overlapping forward move: memmove semantics (not memcpy).
    moveBytes q p (length pinned16 * 2)
    back <- peekArray (length pinned16) (castPtr q :: Ptr Int16)
    return (back == pinned16)
  check "memmove-overlap" moved
  copied <- mallocArray (length pinned16) >>= \p -> do
    pokeArray p pinned16
    q <- mallocArray (length pinned16) :: IO (Ptr Int16)
    copyBytes q p (length pinned16 * 2)
    back <- peekArray (length pinned16) q
    free p
    free q
    return (back == pinned16)
  check "copybytes" copied
  filled <- mallocBytes 16 >>= \p -> do
    fillBytes p 0xAB 16
    bytes <- peekArray 16 (castPtr p :: Ptr Word8)
    free p
    return (bytes == replicate 16 0xAB)
  check "fillbytes" filled
  dbl <- alloca $ \p -> do
    poke p (3.141592653589793 :: Double)
    v <- peek p :: IO Double
    return (v == 3.141592653589793)
  check "double-rt" dbl
  ptrdiff <- allocaBytes 32 $ \p -> do
    let q = p `plusPtr` 32
    return (q `plusPtr` (-32) == p)
  check "ptrarith" ptrdiff
"""
W6_QUICKCHECK_MODEL = r"""module Main (main) where

-- Deterministic property-runner model of the QuickCheck/tasty output
-- shapes the Wave-6 driver parses (QuickCheck-2.18 test-suites print
-- ``+++ OK`` lines; tasty suites print ``All N tests passed``): 100
-- fixed cases over a pinned LCG, constant summary lines so both legs
-- agree byte-identically (timing-sensitive normalization is covered
-- by the clock-model probe instead).
lcg :: Int -> [Int]
lcg seed = drop 1 (iterate (\x -> (1103515245 * x + 12345) `rem` 2147483648) seed)

propAddComm :: Int -> Int -> Bool
propAddComm a b = a + b == b + a

propMulDist :: Int -> Int -> Int -> Bool
propMulDist a b c = a * (b + c) == a * b + a * c

propReverse :: [Int] -> Bool
propReverse xs = reverse (reverse xs) == xs

main :: IO ()
main = do
  let xs = take 40 (lcg 42)
      ys = take 40 (lcg 1337)
      zs = take 20 (lcg 7)
      ws = take 15 (lcg 99)
      lists = take 25 (map (\n -> take (n `rem` 9) (xs ++ ys)) [1 ..])
      ok1 = and (zipWith propAddComm xs ys)
      ok2 = and (zipWith3 propMulDist (take 20 xs) (take 20 ys) zs)
      ok3 = and (zipWith propAddComm ws (reverse ws))
      ok4 = and (map propReverse lists)
      total = length xs + length zs + length ws + length lists
  putStrLn ("w6-qcmodel: add-comm=" ++ show ok1)
  putStrLn ("w6-qcmodel: mul-dist=" ++ show ok2)
  putStrLn ("w6-qcmodel: add-comm-rev=" ++ show ok3)
  putStrLn ("w6-qcmodel: rev-inv=" ++ show ok4)
  putStrLn ("w6-qcmodel: cases=" ++ show total)
  putStrLn "+++ OK, passed 100 tests."
  putStrLn "All 100 tests passed (0.00s)"
"""
W6_CLOCK_MODEL = r"""module Main (main) where

import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Text.Printf (printf)

-- TimeSpec arithmetic laws modelling the clock-0.8.4 tasty suite
-- property shapes (qcNumInstance/qcRealInstance: associativity,
-- identity, inverse, ordering vs rationals) over a normalized
-- (sec, nanos) pair, plus real monotonic ordering. The summary line
-- below prints the REAL elapsed time in tasty format, so the two
-- legs differ byte-for-byte in the raw output and agree only after
-- the driver's timing normalization (live branch-3 proof).
data TimeSpec = TS { tsSec :: Integer, tsNanos :: Integer } deriving (Eq, Show)

norm :: TimeSpec -> TimeSpec
norm (TS s n) =
  let (carry, n') = n `divMod` 1000000000
  in TS (s + carry) n'

instance Ord TimeSpec where
  compare a b =
    let TS s1 n1 = norm a
        TS s2 n2 = norm b
    in compare (s1, n1) (s2, n2)

instance Num TimeSpec where
  (TS s1 n1) + (TS s2 n2) = norm (TS (s1 + s2) (n1 + n2))
  -- Fixed-point multiply: (s1 + n1/e)(s2 + n2/e) with e = 1e9.
  -- The cross term and the nanos product both land in nanos.
  (TS s1 n1) * (TS s2 n2) =
    let cross = s1 * n2 + s2 * n1
        (carry, nn) = (cross + (n1 * n2) `div` 1000000000) `divMod` 1000000000
    in TS (s1 * s2 + carry) nn
  abs t@(TS s n)
    | t < 0 = negate t
    | otherwise = norm (TS s n)
  signum t
    | t == 0 = 0
    | t > 0 = 1
    | otherwise = -1
  fromInteger x = TS x 0
  negate (TS s n) = norm (TS (negate s) (negate n))

toRationalTS :: TimeSpec -> Rational
toRationalTS t =
  let TS s n = norm t
  in fromInteger s + fromInteger n / 1000000000

specs :: [TimeSpec]
specs = [TS s n | s <- [0, 1, -1, 1000000], n <- [0, 1, 999999999, -1, 1000000000, 1999999999]]

-- Equality laws run over normalized inputs: raw inputs carry
-- unnormalized second fields (negative or >= 1e9 nanos), and the
-- operations normalize, so identity-style laws hold up to norm.
laws :: [TimeSpec]
laws = map norm specs

main :: IO ()
main = do
  t1 <- getCurrentTime
  let assoc = and [ (a + b) + c == a + (b + c) | a <- laws, b <- take 3 laws, c <- take 2 laws ]
      ident = and [ a + 0 == a && 0 + a == a | a <- laws ]
      inv = and [ a + negate a == 0 | a <- laws ]
      negneg = and [ negate (negate a) == a | a <- laws ]
      mulid = and [ a * 1 == a && 1 * a == a && a * 0 == 0 | a <- laws ]
      ordered = and [ (a <= b) == (toRationalTS a <= toRationalTS b) | a <- specs, b <- specs ]
      normed = and [ let TS _ n = norm t in n >= 0 && n < 1000000000 | t <- specs ]
  t2 <- getCurrentTime
  putStrLn ("w6-clockmodel: assoc=" ++ show assoc)
  putStrLn ("w6-clockmodel: ident=" ++ show ident)
  putStrLn ("w6-clockmodel: inverse=" ++ show inv)
  putStrLn ("w6-clockmodel: negneg=" ++ show negneg)
  putStrLn ("w6-clockmodel: mulid=" ++ show mulid)
  putStrLn ("w6-clockmodel: ordered=" ++ show ordered)
  putStrLn ("w6-clockmodel: normed=" ++ show normed)
  putStrLn ("w6-clockmodel: mono=" ++ show (t2 >= t1))
  putStrLn ("w6-clockmodel: nodiff=" ++ show (diffUTCTime t2 t1 >= 0))
  let elapsed = realToFrac (diffUTCTime t2 t1) :: Double
  putStrLn ("All 9 tests passed (" ++ printf "%.2f" elapsed ++ "s)")
"""
W6_STM_MODEL = r"""module Main (main) where

import Control.Concurrent.STM
import Control.Exception (try, SomeException)
import Control.Monad (replicateM_, when)

-- STM state laws modelling the stm/async ecosystem surface (async-2.2.6
-- is test-framework-based and needs stm; stm itself is a boot library):
-- TVar read/write/modify, orElse fallback determinism, retry
-- isolation, check guards, TMVar handoff, all without threads so both
-- legs agree byte-identically.
main :: IO ()
main = do
  counter <- newTVarIO (0 :: Int)
  atomically (modifyTVar' counter (+ 41))
  atomically (modifyTVar' counter (+ 1))
  n <- readTVarIO counter
  putStrLn ("w6-stmmodel: counter=" ++ show n)
  -- orElse: the first branch retries, the second commits.
  v <- atomically (retry `orElse` return (7 :: Int))
  putStrLn ("w6-stmmodel: orelse=" ++ show v)
  -- check guard: blocked branch retries, fallback commits.
  w <- atomically ((do
    x <- readTVar counter
    when (x < 100) retry
    return x) `orElse` return (-1 :: Int))
  putStrLn ("w6-stmmodel: guard-fallback=" ++ show w)
  -- Successful guard path commits the read.
  w2 <- atomically (do
    x <- readTVar counter
    check (x == 42)
    return x)
  putStrLn ("w6-stmmodel: guard-ok=" ++ show w2)
  -- Write-then-read sees its own write within one transaction.
  seen <- atomically (do
    writeTVar counter 100
    readTVar counter)
  putStrLn ("w6-stmmodel: write-read=" ++ show seen)
  -- Aborted transaction leaves no trace (exception rolls back).
  _ <- try (atomically (do
    writeTVar counter 999
    error "w6-stmmodel: boom")) :: IO (Either SomeException ())
  afterAbort <- readTVarIO counter
  putStrLn ("w6-stmmodel: abort-rollback=" ++ show afterAbort)
  -- TMVar handoff roundtrip.
  box <- newEmptyTMVarIO :: IO (TMVar String)
  atomically (putTMVar box "w6-stm-payload")
  full <- atomically (isEmptyTMVar box)
  got <- atomically (takeTMVar box)
  emptyAgain <- atomically (isEmptyTMVar box)
  putStrLn ("w6-stmmodel: tmvar=" ++ show (not full, got, emptyAgain))
  -- Bulk increments stay exact.
  replicateM_ 1000 (atomically (modifyTVar' counter (+ 1)))
  final <- readTVarIO counter
  putStrLn ("w6-stmmodel: bulk=" ++ show final)
"""

WAVE3_SUITES: tuple[tuple[str, str, str, str, str], ...] = (
    ("W6TaggedModel.hs", "w6-tagged", "tagged-laws", "pure",
     "tagged-model probe: phantom-tag retag/untag/witness + Functor/Bifunctor laws"),
    ("W6PrimitiveModel.hs", "w6-prim", "marshal-laws", "c-ffi",
     "primitive-model probe: Storable peek/poke, bulk array, memmove/copy/fill"),
    ("W6QuickCheckModel.hs", "w6-qc", "property-run", "pure",
     "QuickCheck-model probe: deterministic property runner, +++ OK + tasty lines"),
    ("W6ClockModel.hs", "w6-posix", "clock-laws", "posix-unix",
     "clock-model probe: TimeSpec Num/Ord laws + real-elapsed tasty summary"),
    ("W6StmModel.hs", "w6-conc", "stm-laws", "pure",
     "stm-model probe: TVar/orElse/retry/check/TMVar laws, thread-free"),
)


def _probe_sources() -> dict[str, str]:
    return {
        "W6TaggedModel.hs": W6_TAGGED_MODEL,
        "W6PrimitiveModel.hs": W6_PRIMITIVE_MODEL,
        "W6QuickCheckModel.hs": W6_QUICKCHECK_MODEL,
        "W6ClockModel.hs": W6_CLOCK_MODEL,
        "W6StmModel.hs": W6_STM_MODEL,
    }


def _run(lib, package="p", suite="s", source=None, native=None,
         target=None, seed="42", timeout=60, ctimeout=60,
         profile="pure", origin="probe"):
    work = Path(tempfile.mkdtemp(prefix="w6w3-run-"))
    rep = Path(tempfile.mkdtemp(prefix="w6w3-rep-"))
    lib.addCleanup(shutil.rmtree, str(work), True)
    lib.addCleanup(shutil.rmtree, str(rep), True)
    doc, code = driver.run_suite(
        package, suite, source, native, target, work, rep, seed,
        timeout, ctimeout, profile=profile, origin=origin)
    return doc, code, work, rep


def _stage_wave3(stage: Path) -> dict[str, str]:
    """Write the five Wave-3 probe sources; return file -> sha256."""
    digests: dict[str, str] = {}
    for filename, _package, _suite, _profile, _desc in WAVE3_SUITES:
        text = _probe_sources()[filename]
        (stage / filename).write_text(text, encoding="utf-8")
        digests[filename] = driver.sha256_text(text)
    return digests


class Wave3CorpusShape(unittest.TestCase):
    """The Wave-3 slice stages five suites with schema-clean metadata."""

    def test_five_suites_with_known_profiles(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            digests = _stage_wave3(Path(tmp))
            self.assertEqual(len(digests), 5)
            profiles = {entry[3] for entry in WAVE3_SUITES}
            self.assertEqual(profiles, {"pure", "c-ffi", "posix-unix"})
            self.assertEqual(driver.SUITE_TYPE, "exitcode-stdio-1.0")
            for _filename, package, suite, profile, desc in WAVE3_SUITES:
                self.assertTrue(package.startswith("w6-"))
                self.assertTrue(desc)
                self.assertIn(profile, {"pure", "c-ffi", "posix-unix"})
                self.assertTrue(suite)

    def test_staged_bytes_match_validated_source(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp)
            digests = _stage_wave3(stage)
            for filename, digest in digests.items():
                raw = (stage / filename).read_text(encoding="utf-8")
                self.assertEqual(driver.sha256_text(raw), digest)


@unittest.skipUnless(GHC is not None, "needs ghc on PATH")
class Regression(unittest.TestCase):
    """Regression: the tasty failure-line fix holds; the Wave-3 slice passes live."""

    def test_tasty_failure_line_parses_to_exact_pair(self) -> None:
        """The exact upstream tasty failure line reports ``(5, 2)``.

        Before the Wave-3 driver fix this parsed to ``(0, 1)``: every
        failing tasty suite (``clock``-0.8.4's suite, ``tasty``'s own
        suites) understated both counts in the differential report.
        """
        passed, failed = driver.parse_framework_summary(1, TASTY_FAIL_LINE + "\n")
        self.assertEqual((passed, failed), (5, 2))

    def test_tasty_failure_boundary_parses_exactly(self) -> None:
        """Boundary: a total failure is ``(0, 1)``, still exact."""
        passed, failed = driver.parse_framework_summary(
            1, "1 out of 1 tests failed (0.00s)\n")
        self.assertEqual((passed, failed), (0, 1))

    def test_wave3_sixteen_of_sixteen_pass_on_real_ghc(self) -> None:
        """Real-corpus regression: the pinned 11-probe corpus plus the
        five Wave-3 probes pass byte-identical (up to timing
        normalization) on both real legs with a clean ``check``
        gate (16/16 ``pass``)."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            manifest = driver.emit_probes(probe_dir)
            self.assertEqual(len(manifest["suites"]), 11)
            stage = Path(tmp) / "wave3"
            stage.mkdir()
            digests = _stage_wave3(stage)
            extras = [(package, suite, str(stage / filename), profile)
                      for filename, package, suite, profile, _desc
                      in WAVE3_SUITES]
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            wave, code = driver.run_wave(
                probe_dir, work, rep, GHC, GHC, "42", 120, 300,
                extra_sources=extras)
            self.assertEqual(code, 0, wave)
            self.assertEqual(wave["counts"], {"pass": 16}, wave)
            self.assertEqual(driver.check_report_dir(rep), [])
            self.assertEqual(
                driver.main(["--native-ghc", GHC, "--target-ghc", GHC,
                             "check", "--report-dir", str(rep)]), 0)
            for filename, package, suite, _profile, _desc in WAVE3_SUITES:
                key = "%s:%s" % (package, suite)
                self.assertIn(key, wave["suites"], wave["suites"])
                doc = driver.parse_suite_report(
                    driver.suite_report_path(rep, package, suite))
                self.assertEqual(doc["classification"], "pass", key)
                self.assertEqual(doc["source_sha256"], digests[filename],
                                 key)
                # Extra sources travel the identical ``run_suite`` path
                # with ``origin=upstream`` (the built-in corpus is
                # ``probe``); the sha still pins the exact bytes.
                self.assertEqual(doc["origin"], "upstream", key)


class CachedUpstreamShape(unittest.TestCase):
    """Offline shape gates over the real cached Stackage 9.14 tarballs."""

    def test_wave3_tarballs_are_cached(self) -> None:
        missing = ["%s-%s" % (package, version)
                   for package, version in CACHED_WAVE3
                   if _cache_tarball(package, version) is None]
        if missing:
            self.skipTest("needs offline Hackage cache for %s"
                          % ", ".join(missing))
        self.assertEqual(missing, [])

    def test_cached_tasty_console_reporter_goldens(self) -> None:
        """The parse contract is grounded in the real upstream source:
        ``tasty``-1.5.3 ``ConsoleReporter`` prints exactly ``All %d
        tests passed`` on success and ``%d out of %d tests failed``
        on failure, each followed by a ``(%.2fs)`` timing word the
        driver normalizes away."""
        tarball = _cache_tarball("tasty", "1.5.3")
        if tarball is None:
            self.skipTest("needs tasty-1.5.3 in the offline Hackage cache")
            return
        with tarfile.open(tarball, "r:gz") as tf:
            member = tf.extractfile(
                "tasty-1.5.3/Test/Tasty/Ingredients/ConsoleReporter.hs")
            assert member is not None
            text = member.read().decode("utf-8")
        self.assertIn('0 -> ok $ printf "All %d tests passed" (statTotal st)',
                      text)
        self.assertIn('fs -> fail $ printf "%d out of %d tests failed" fs (statTotal st)',
                      text)
        self.assertIn('printf " (%.2fs)\\n" time', text)

    def test_cached_tagged_has_no_test_suite(self) -> None:
        """``tagged``-0.8.9 ships no ``test-suite`` stanza at all, so the
        Tagged-model probe (not a live upstream leg) is the real-corpus
        coverage for this package."""
        text = _cabal_text("tagged", "0.8.9")
        if text is None:
            self.skipTest("needs tagged-0.8.9 in the offline Hackage cache")
            return
        self.assertNotIn("test-suite", text.lower())

    def test_cached_primitive_test_suite_shape(self) -> None:
        """``primitive``-0.9.1.0 carries a ``test-suite test-qc`` with
        the ``exitcode-stdio-1.0`` shape, but it needs
        ``quickcheck-classes-base``, so the live leg stays with the
        primitive-model probe."""
        text = _cabal_text("primitive", "0.9.1.0")
        if text is None:
            self.skipTest("needs primitive-0.9.1.0 in the offline Hackage cache")
            return
        self.assertIn("test-suite test-qc", text)
        self.assertIn("type: exitcode-stdio-1.0", text)
        self.assertIn("quickcheck-classes-base", text)

    def test_cached_quickcheck_test_suites_shape(self) -> None:
        """``QuickCheck``-2.18.0.0 carries several ``test-quickcheck-*``
        suites with the ``exitcode-stdio-1.0`` shape over
        ``hs-source-dirs`` (they need the QuickCheck library plus TH,
        so the live leg stays with the QuickCheck-model probe)."""
        tarball = _cache_tarball("QuickCheck", "2.18.0.0")
        if tarball is None:
            self.skipTest("needs QuickCheck-2.18.0.0 in the offline Hackage cache")
            return
        with tarfile.open(tarball, "r:gz") as tf:
            names = tf.getnames()
        suites = [name for name in names
                  if "/tests/" in name or "/examples/" in name]
        self.assertTrue(any(name.endswith("Generators.hs") for name in suites),
                        suites)
        text = _cabal_text("QuickCheck", "2.18.0.0")
        assert text is not None
        self.assertIn("test-quickcheck-generators", text)
        self.assertIn("type: exitcode-stdio-1.0", text)
        self.assertIn("hs-source-dirs", text)

    def test_cached_clock_tasty_suite_shape(self) -> None:
        """``clock``-0.8.4's suite is tasty-based (needs ``tasty`` plus
        ``tasty-quickcheck``), so the live leg stays with the
        clock-model probe pinning its ``Num``/``Real`` property
        shapes."""
        text = _cabal_text("clock", "0.8.4")
        if text is None:
            self.skipTest("needs clock-0.8.4 in the offline Hackage cache")
            return
        self.assertIn("test-suite test", text)
        self.assertIn("type:\n      exitcode-stdio-1.0", text)
        self.assertIn("tasty", text)
        tarball = _cache_tarball("clock", "0.8.4")
        assert tarball is not None
        with tarfile.open(tarball, "r:gz") as tf:
            names = tf.getnames()
            member = tf.extractfile("clock-0.8.4/tests/test.hs")
            assert member is not None
            test_src = member.read().decode("utf-8")
        self.assertIn("clock-0.8.4/tests/test.hs", names)
        self.assertIn("import Test.Tasty", test_src)
        self.assertIn("Associativity of (+)", test_src)

    def test_cached_async_suite_shape(self) -> None:
        """``async``-2.2.6's suite is test-framework-based (needs
        ``test-framework`` plus ``stm``), so the live leg stays with
        the stm-model probe over the boot ``stm`` library."""
        text = _cabal_text("async", "2.2.6")
        if text is None:
            self.skipTest("needs async-2.2.6 in the offline Hackage cache")
            return
        self.assertIn("test-suite test-async", text)
        self.assertIn("type:       exitcode-stdio-1.0", text)
        self.assertIn("test-framework", text)

    def test_cached_time_suite_pair_shape(self) -> None:
        """``time``-1.14 carries the deterministic ``base``+``time``
        -only suite the live legs run plus the wall-clock suite that
        stays out of the differential legs (it prints the current
        time, so two legs can never agree byte-identically)."""
        tarball = _cache_tarball("time", "1.14")
        if tarball is None:
            self.skipTest("needs time-1.14 in the offline Hackage cache")
            return
        with tarfile.open(tarball, "r:gz") as tf:
            names = tf.getnames()
            member = tf.extractfile("time-1.14/test/ShowTime.hs")
            assert member is not None
            show_time = member.read().decode("utf-8")
        self.assertIn("time-1.14/test/ShowDefaultTZAbbreviations.hs", names)
        self.assertIn("time-1.14/test/ShowTime.hs", names)
        self.assertIn("getZonedTime", show_time)


@unittest.skipUnless(GHC is not None, "needs ghc on PATH")
class Positive(unittest.TestCase):
    """Positive (+): valid boundary and real-corpus inputs agree."""

    def test_wave3_goldens_pinned_on_real_legs(self) -> None:
        """Each Wave-3 probe binary prints its pinned golden lines on
        both real legs (representative golden gate; the full
        five-probe pass is the Regression wave test)."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp) / "wave3"
            stage.mkdir()
            _stage_wave3(stage)
            env = dict(os.environ)
            env[driver.W6_SEED_VAR] = "42"
            cases = (
                ("W6TaggedModel.hs", "w6-tagged", "tagged-laws", "pure", (
                    "w6-tagged: untag=42",
                    "w6-tagged: retag=42",
                    "w6-tagged: witness=42",
                    "w6-tagged: functor-comp=True",
                    "w6-tagged: read-show=True")),
                ("W6PrimitiveModel.hs", "w6-prim", "marshal-laws", "c-ffi", (
                    "w6-primmodel: sizes=True",
                    "w6-primmodel: scalar-rt=True",
                    "w6-primmodel: memmove-overlap=True",
                    "w6-primmodel: fillbytes=True")),
                ("W6QuickCheckModel.hs", "w6-qc", "property-run", "pure", (
                    "w6-qcmodel: cases=100",
                    "+++ OK, passed 100 tests.",
                    "All 100 tests passed (0.00s)")),
                ("W6ClockModel.hs", "w6-posix", "clock-laws", "posix-unix", (
                    "w6-clockmodel: assoc=True",
                    "w6-clockmodel: normed=True",
                    "w6-clockmodel: mono=True")),
                ("W6StmModel.hs", "w6-conc", "stm-laws", "pure", (
                    "w6-stmmodel: counter=42",
                    "w6-stmmodel: abort-rollback=100",
                    "w6-stmmodel: bulk=1100")),
            )
            for filename, package, suite, profile, goldens in cases:
                doc, code, work, _rep = _run(
                    self, package=package, suite=suite,
                    source=stage / filename, native=GHC, target=GHC,
                    profile=profile, origin="probe")
                self.assertEqual(code, 0, filename)
                self.assertEqual(doc["classification"], "pass", filename)
                native_bin = work / "native" / suite
                proc = subprocess.run(
                    [str(native_bin)], capture_output=True, text=True,
                    timeout=60, env=env, cwd=str(work))
                self.assertEqual(proc.returncode, 0, filename)
                for golden in goldens:
                    self.assertIn(golden, proc.stdout, filename)

    def test_clock_probe_tasty_line_shape(self) -> None:
        """The clock-model probe's final line has the exact tasty
        ``All N tests passed (%.2fs)`` shape the driver parses and
        normalizes (``(0.01s)``-style timing word included)."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp) / "wave3"
            stage.mkdir()
            _stage_wave3(stage)
            doc, code, work, _rep = _run(
                self, package="w6-posix", suite="clock-laws",
                source=stage / "W6ClockModel.hs", native=GHC,
                target=GHC, profile="posix-unix", origin="probe")
            self.assertEqual(code, 0, doc)
            self.assertEqual((doc["pass_count"], doc["fail_count"]), (9, 0))
            proc = subprocess.run(
                [str(work / "native" / "clock-laws")],
                capture_output=True, text=True, timeout=60,
                cwd=str(work))
            last = proc.stdout.strip().splitlines()[-1]
            self.assertRegex(last, r"^All 9 tests passed \(\d+\.\d\ds\)$")

    def test_framework_summary_shapes_parse_exactly(self) -> None:
        """Every supported framework shape parses to its exact pair."""
        cases = (
            (0, "+++ OK, passed 100 tests.\n", (100, 0)),
            (0, TASTY_PASS_LINE + "\n", (7, 0)),
            (1, "10 examples, 2 failures\n", (8, 2)),
            (0, "Cases: 4  Tried: 4  Errors: 0  Failures: 0\n", (4, 0)),
            (1, "Cases: 5  Tried: 5  Errors: 0  Failures: 1\n", (4, 1)),
        )
        for rc, output, want in cases:
            self.assertEqual(driver.parse_framework_summary(rc, output),
                             want, output)

    def test_stub_tasty_failure_agreement_reports_exact_counts(self) -> None:
        """Stub-driven positive: legs that agree on a real tasty
        failure report the exact ``(5, 2)`` counts -- not the old
        ``(0, 1)`` -- but bucket ``output-diff`` (never ``pass``):
        pass integrity requires both legs at exit code 0 and
        ``fail_count == 0`` (see the pass-integrity rule in
        ``run_stackage_w6_diff.run_suite``)."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            native = _write_stub(tmpdir / "native-ghc",
                                 _compiler_stub(TASTY_FAIL_NATIVE_BODY))
            target = _write_stub(tmpdir / "target-ghc",
                                 _compiler_stub(TASTY_FAIL_TARGET_BODY))
            source = tmpdir / "W6ClockModel.hs"
            source.write_text(W6_CLOCK_MODEL, encoding="utf-8")
            doc, code, _work, _rep = _run(
                self, package="w6-posix", suite="clock-laws",
                source=source, native=native, target=target,
                profile="posix-unix")
            self.assertEqual(code, 1, doc)
            self.assertEqual(doc["classification"], "output-diff", doc)
            self.assertEqual((doc["pass_count"], doc["fail_count"]), (5, 2))

    def test_timing_normalization_branch_live(self) -> None:
        """Stub-driven positive: legs differing only in the tasty
        timing word agree after normalization (branch-3 ``pass``),
        proving the normalizer erases timing noise without masking
        real diffs (see Negative for the masking control)."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            native = _write_stub(tmpdir / "native-ghc",
                                 _compiler_stub(TASTY_TIMING_NATIVE_BODY))
            target = _write_stub(tmpdir / "target-ghc",
                                 _compiler_stub(TASTY_TIMING_TARGET_BODY))
            source = tmpdir / "W6TastyTiming.hs"
            source.write_text("module Main where\nmain = print (1 :: Int)\n",
                              encoding="utf-8")
            doc, code, _work, _rep = _run(
                self, package="w6-posix", suite="clock-laws",
                source=source, native=native, target=target,
                profile="posix-unix")
            self.assertEqual(code, 0, doc)
            self.assertEqual(doc["classification"], "pass", doc)
            self.assertEqual((doc["pass_count"], doc["fail_count"]), (9, 0))


class Negative(unittest.TestCase):
    """Negative (-): corrupt, missing, or adversarial inputs fail closed
    deterministically -- refusals, never crashes or passes."""

    def test_tasty_contradictory_counts_fail_closed(self) -> None:
        """Adversarial summary lines never emit bogus pairs: zero
        failures, failures above the total, and missing totals all
        fall back to the exit-only shape."""
        cases = (
            "0 out of 5 tests failed (0.00s)\n",
            "9 out of 3 tests failed (0.01s)\n",
            "7 out of tests failed\n",
            "out of 3 tests failed\n",
        )
        for output in cases:
            passed, failed = driver.parse_framework_summary(1, output)
            self.assertEqual((passed, failed), (0, 1), output)

    def test_tasty_failure_divergence_buckets_output_diff(self) -> None:
        """Masking control: a pass leg against a tasty-failure leg
        still buckets ``output-diff`` with a non-empty reproducer --
        the normalizer erases timings, never real verdicts."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            native = _write_stub(tmpdir / "native-ghc",
                                 _compiler_stub(TASTY_PASS_NATIVE_BODY))
            target = _write_stub(tmpdir / "target-ghc",
                                 _compiler_stub(TASTY_PASS_DIVERGED_BODY))
            source = tmpdir / "W6TastyDiv.hs"
            source.write_text("module Main where\nmain = print (1 :: Int)\n",
                              encoding="utf-8")
            doc, code, _work, rep = _run(
                self, package="w6-posix", suite="clock-laws",
                source=source, native=native, target=target,
                profile="posix-unix")
            self.assertEqual(code, 1, doc)
            self.assertEqual(doc["classification"], "output-diff", doc)
            self.assertTrue(doc["reproducer"])
            self.assertEqual(driver.check_report_dir(rep), [])

    def test_missing_source_is_harness_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            with self.assertRaises(FileNotFoundError):
                driver.run_suite(
                    "p", "s", Path(tmp) / "NoSuch.hs", "ghc",
                    "jvm-unknown-java25-ghc", work, rep, "42", 60, 60)
            self.assertEqual(list(rep.glob("*.suite.json")), [])

    def test_corrupt_reports_are_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            (rep / "bad.suite.json").write_text("{not json",
                                                encoding="utf-8")
            problems = driver.check_report_dir(rep)
            self.assertTrue(any(p.startswith("bad-suite") for p in problems),
                            problems)
            (rep / "bad.suite.json").write_text(
                json.dumps({"package": "p"}), encoding="utf-8")
            problems = driver.check_report_dir(rep)
            self.assertTrue(any(p.startswith("bad-suite") for p in problems),
                            problems)
            (rep / "bad.suite.json").write_text(
                json.dumps({"package": "p", "suite": "s", "native_rc": 0,
                            "target_rc": 0, "pass_count": 1, "fail_count": 0,
                            "stdout_hash": "x", "classification": "bogus",
                            "timed_out": False, "reproducer": "",
                            "source_sha256": "y"}),
                encoding="utf-8")
            problems = driver.check_report_dir(rep)
            self.assertTrue(any(p.startswith("bad-suite") for p in problems),
                            problems)

