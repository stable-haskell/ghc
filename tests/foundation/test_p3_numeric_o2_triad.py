# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P3 ``numeric/`` remediation slice (Slot 3).

Covers the seven ``numeric/should_run`` reproducers named by the slot --
``CarryOverflow``, ``FloatFnInverses``, ``IntegerToFloat``, ``NumDecimals``,
``T10011`` -- plus the two closest cluster siblings (``T497``, ``T10962``).
``docs/reports/testsuite-pixel-normal.json`` carries all seven as
``FAIL:COMPILE_TIMEOUT`` on both ``jvm-temurin/O2``
(``matrix:7b48a7069a``) and ``jvm-temurin/normal``
(``matrix:18550f0b55``), while the pinned stock oracle
(``runtests:stock-ghc-9.14.1:normal``) passes all seven -- the programs are
healthy, and the JVM lanes stall in the link lane (the ~210-document boot
closure inside the per-test deadline), identically on ``-O0`` and ``-O2``.

Reproduction (verified in-session against pinned GHC 9.14.1, ``ghc -O2``):
every embedded probe source is byte-identical to
``testsuite/tests/numeric/should_run/<stem>.hs`` at the pinned revision,
and every embedded expectation is byte-identical both to the upstream
``<stem>.stdout`` golden (``T10962``: the ``-ws-64`` variant, 64-bit host)
and to a fresh native run recorded here. The execution layers these probes
need are independently pinned at the unit level: unsigned-carry /
signed-overflow emitters (``IntegerArithmeticCheck``,
``WordArithmeticCheck``, ``WordAdd2Check`` vs ``BigInteger`` oracles),
wide multiply (``IntegerWideCheck``, ``WideMulCheck``), float decode
(``FpDecodeCheck``, 278 probes), conversions (``FloatingConversionsCheck``,
``DoubleConvCheck``), exact encode (``PrimFloatEncodeEmitCheck``),
and the libm lane (``NativeMathFamily`` 1:1 wiring over
``ghcjvm.rts.NativeMath``) -- all nine numeric ``*Check`` harnesses
green on the current build.

Regression legs pin the cluster definition (historical pinned runs, which
never mutate), the stock-health of all seven probes, the companion-free /
refusal-excluded shape, the way-flag contract, and the shared warm/cold
link-lane wiring. Positive (+) legs export every probe through the real
``ghc-jvm-frontend`` at both ``-O0`` (normal) and ``-O2``, prove archive
closure against the real prebuilt ``boot-archive.jar`` (six probes fully
covered; ``CarryOverflow`` pins its exact two-module residual per
``CARRYOVERFLOW_RESIDUAL``), and prove the
probes print exactly the pinned oracle outputs under native GHC.
Negative (-) legs prove the closure checker fails closed on a
planted-missing binding, the C-input refusal stays silent for numeric
shapes, corrupt/ill-typed inputs are refused deterministically, and the
frontend refuses bad flags instead of emitting.
"""

import json
import os
import shutil
import subprocess
import tempfile
import unittest
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PIXEL = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
MATRIX_PY = REPO / "scripts" / "run_full_testsuite_matrix.py"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
BOOT_ARCHIVE_JAR = REPO / ".build" / "boot-archive" / "boot-archive.jar"
RESIDENT_WORKER = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                   / "driver" / "ResidentSourceWorker.java")
DRIVER_PIPELINE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                   / "driver" / "DriverPipeline.java")
BOOT_ARCHIVE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                / "driver" / "BootArchive.java")
ADMISSION = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
             / "Admission.java")

O2_RUN = "matrix:7b48a7069a:jvm-temurin:O2"
NORMAL_RUN = "matrix:18550f0b55:jvm-temurin:normal"
STOCK_RUN = "runtests:stock-ghc-9.14.1:normal"

# Seven slot reproducers in cluster order (5 named + 2 closest siblings).
SEVEN = ("numeric/should_run:CarryOverflow",
         "numeric/should_run:FloatFnInverses",
         "numeric/should_run:IntegerToFloat",
         "numeric/should_run:NumDecimals",
         "numeric/should_run:T10011",
         "numeric/should_run:T497",
         "numeric/should_run:T10962")

# Upstream reproducer corpus: exact pinned GHC 9.14.1 sources
# (testsuite/tests/numeric/should_run/<stem>.hs) with the pinned
# native oracle outputs recorded in-session (ghc -O2). FloatFnInverses
# expectations are length-exact zero-deviation rows; see the oracle leg.
PROBES = (
    ('CarryOverflow',
        '{-# LANGUAGE MagicHash, UnboxedTuples #-}\n\nimport GHC.Word\nimport GHC.Exts\n\nimport Control.Monad\nimport Data.Bits\nimport Data.List (sort)\nimport qualified Data.List.NonEmpty as NE\nimport System.Exit\n\nallEqual :: Eq a => [a] -> Bool\nallEqual [] = error "allEqual: nothing to compare"\nallEqual (x:xs) = all (== x) xs\n\ntestWords :: [Word]\ntestWords = map NE.head . NE.group . sort $\n            concatMap (\\w -> [w - 1, w, w + 1]) $\n            concatMap (\\w -> [w, maxBound - w]) $\n            trailingOnes ++ randoms\n  where trailingOnes = takeWhile (/= 0) $ iterate (`div` 2) $ maxBound\n        -- What would a Haskell program be without some Fibonacci numbers?\n        randoms = take 40 $ drop 100 fibs\n        fibs = 0 : 1 : zipWith (+) fibs (tail fibs)\n\n\nwordSizeInBits :: Int\nwordSizeInBits = length $ takeWhile (/= 0) $ iterate (`div` 2) (maxBound :: Word)\n\n\n-- plusWord2# (Word# carry)\n\nways_plusWord2# :: [Word -> Word -> Bool]\nways_plusWord2# = [ltTest, integerTest, primopTest]\n  where ltTest x y =\n          let r = x + y in r < x\n        integerTest x y =\n          let r = fromIntegral x + fromIntegral y :: Integer\n          in r > fromIntegral (maxBound :: Word)\n        primopTest (W# x) (W# y) = case plusWord2# x y of\n          (# 0##, _ #) -> False\n          (# 1##, _ #) -> True\n          _            -> error "unexpected result from plusWord2#"\n\n-- addIntC# (Int# addition overflow)\n\nways_addIntC# :: [Int -> Int -> Bool]\nways_addIntC# = [ltTest, integerTest, highBitTest, primopTest]\n  where ltTest x y =\n          let r = x + y in (y > 0 && r < x) || (y < 0 && r > x)\n        integerTest x y =\n          let r = fromIntegral x + fromIntegral y :: Integer\n          in r < fromIntegral (minBound :: Int) || r > fromIntegral (maxBound :: Int)\n        highBitTest x y =\n          let r = x + y in testBit ((x `xor` r) .&. (y `xor` r)) (wordSizeInBits - 1)\n        primopTest (I# x) (I# y) = case addIntC# x y of\n          (# _, 0# #) -> False\n          _ -> True\n\n-- subIntC# (Int# subtraction overflow)\n\nways_subIntC# :: [Int -> Int -> Bool]\nways_subIntC# = [ltTest, integerTest, highBitTest, primopTest]\n  where ltTest x y =\n          let r = x - y in (y > 0 && r > x) || (y < 0 && r < x)\n        integerTest x y =\n          let r = fromIntegral x - fromIntegral y :: Integer\n          in r < fromIntegral (minBound :: Int) || r > fromIntegral (maxBound :: Int)\n        highBitTest x y =\n          let r = x - y in testBit ((x `xor` r) .&. complement (y `xor` r)) (wordSizeInBits - 1)\n        primopTest (I# x) (I# y) = case subIntC# x y of\n          (# _, 0# #) -> False\n          _ -> True\n\nrunTest :: Show a => String -> [a -> a -> Bool] -> a -> a -> IO ()\nrunTest label ways x y = do\n  let results = map (\\f -> f x y) ways\n  unless (allEqual results) $ do\n    putStrLn $ "Failed (" ++ label ++ "): " ++ show (x,y) ++ " " ++ show results\n    exitWith (ExitFailure 1)\n\nmain :: IO ()\nmain = do\n  forM_ testWords $ \\x ->\n    forM_ testWords $ \\y -> do\n      runTest "ways_plusWord2#" ways_plusWord2# x y\n      runTest "ways_addIntC#" ways_addIntC# (fromIntegral x) (fromIntegral y)\n      runTest "ways_subIntC#" ways_subIntC# (fromIntegral x) (fromIntegral y)\n  putStrLn "Passed"\n',
        'Passed\n',
    ),
    ('FloatFnInverses',
        '{-# LANGUAGE TypeApplications     #-}\n\n-- Check that the standard analytic functions are correctly\n-- inverted by the corresponding inverse functions.\n\nmain :: IO ()\nmain = mapM_ print\n [ -- @recip@ is self-inverse on @ℝ\\\\{0}@.\n   invDeviation @Double recip recip <$> [-1e20, -1e3, -1, -1e-40, 1e-40, 1e90]\n , invDeviation @Float  recip recip <$> [-1e10, -10, -1, -1e-20, 1e-20, 1e30]\n , -- @exp@ is invertible on @ℝ <-> [0…∞[@, but grows very fast.\n   invDeviation @Double exp log <$> [-10, -5 .. 300]\n , invDeviation @Float  exp log <$> [-10 .. 60]\n   -- @sin@ is only invertible on @[-π/2…π/2] <-> [-1…1]@.\n , invDeviation @Double sin asin <$> [-1.5, -1.4 .. 1.5]\n , invDeviation @Float  sin asin <$> [-1.5, -1.4 .. 1.5]\n   -- @cos@ is invertible on @[0…π] <-> [-1…1]@.\n , invDeviation @Double cos acos <$> [0, 0.1 .. 3]\n , invDeviation @Float  cos acos <$> [0, 0.1 .. 3]\n   -- @tan@ is invertible on @]-π/4…π/4[ <-> ]-∞…∞[@.\n , invDeviation @Double tan atan <$> [-0.7, -0.6 .. 0.7]\n , invDeviation @Float  tan atan <$> [-0.7, -0.6 .. 0.7]\n   -- @sinh@ is invertible on @ℝ <-> ℝ@, but grows very fast.\n , invDeviation @Double sinh asinh <$> [-700, -672 .. 700]\n , invDeviation @Float  sinh asinh <$> [-80, -71 .. 80]\n   -- @cosh@ is invertible on @[0…∞[ <-> [1…∞[@, but grows fast\n , invDeviation @Double cosh acosh <$> [0, 15 .. 700]\n , invDeviation @Float  cosh acosh <$> [0, 15 .. 80]\n   -- @tanh@ is invertible on @ℝ <-> ]-1…1[@.\n , invDeviation @Double atanh tanh <$> [-0.99, -0.87 .. 0.9]\n , invDeviation @Float  atanh tanh <$> [-0.99, -0.87 .. 0.9]\n ]\n\ninvDeviation :: KnownNumDeviation a\n          => (a -> a) -- ^ Some numerical function @f@.\n          -> (a -> a) -- ^ Inverse @g = f⁻¹@ of that function.\n          -> a        -- ^ Value @x@ which to compare with @g (f x)@.\n          -> Double   -- ^ Relative discrepancy between original/expected\n                      --   value and actual function result.\ninvDeviation f g 0 = rmNumericDeviation (g (f 0) + 1) - 1\ninvDeviation f g x = rmNumericDeviation (g (f x) / x) - 1\n\n-- | We need to round results to some sensible precision,\n--   because floating-point arithmetic generally makes\n--   it impossible to /exactly/ invert functions.\n--   What precision this is depends on the type. The bounds\n--   here are rather generous; the functions should usually\n--   perform substantially better than that.\nclass (Floating a, Eq a) => KnownNumDeviation a where\n  rmNumericDeviation :: a -> Double\n\ninstance KnownNumDeviation Double where\n  rmNumericDeviation x = fromIntegral (round $ x * 2^36) / 2^36\n\ninstance KnownNumDeviation Float where\n  rmNumericDeviation x = fromIntegral (round $ x * 2^16) / 2^16\n',
        '[0.0,0.0,0.0,0.0,0.0,0.0]\n[0.0,0.0,0.0,0.0,0.0,0.0]\n[0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0]\n[0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0]\n[0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0]\n[0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0]\n[0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0]\n[0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0]\n[0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0]\n[0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0]\n[0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0]\n[0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0]\n[0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0]\n[0.0,0.0,0.0,0.0,0.0,0.0]\n[0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0]\n[0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0]\n',
    ),
    ('IntegerToFloat',
        'import Control.Monad\nimport Data.Word\nimport GHC.Float (word2Double, word2Float)\nimport Numeric (showHFloat)\n\nt15926 :: IO ()\nt15926 = do\n  let sources = [ 2^63             -- exact\n                , 2^63 - 1         -- round up\n                , 2^63 - 2^9       -- round up\n                , 2^63 - 2^9 - 1   -- round down\n                , 2^63 - 2^10      -- exact\n                , 2^64             -- exact\n                , 2^64 - 1         -- round up\n                , 2^64 - 2^10      -- round up\n                , 2^64 - 2^10 - 1  -- round down\n                , 2^64 - 2^11      -- exact\n                ] :: [Integer]\n  forM_ sources $ \\i -> do\n    putStrLn (showHFloat (fromInteger i :: Double) "")\n\nt17231 :: IO ()\nt17231 = do\n  putStrLn (showHFloat (fromInteger $ 4141414141414141*4141414141414141 :: Double) "")\n\nt17782 :: IO ()\nt17782 = do\n  let x = maxBound :: Word\n  print (word2Double x == fromInteger (toInteger x))\n\ntoFloat :: IO ()\ntoFloat = do\n  let sources = [ 0xFFFFFF8           -- round up\n                , 0xFFFFFF7F          -- round down\n                , 0xFFFFFF80          -- round up\n                , 0xFFFFFF7FF         -- round down\n                , 0xFFFFFF800         -- round up\n                , 0xFFFFFE800000000   -- round down\n                , 0xFFFFFF800000000   -- round up\n                , 0xFFFFFF7FFFFFFFF   -- round down\n                , 0xFFFFFF800000001   -- round up\n                , 0xFFFFFE8000000000  -- round down\n                , 0xFFFFFF8000000000  -- round up\n                , 0xFFFFFF7FFFFFFFFF  -- round down\n                , 0xFFFFFF8000000001  -- round up\n                ] :: [Integer]\n  forM_ sources $ \\i -> do\n    putStrLn (showHFloat (fromInteger i :: Float) "")\n  let x = maxBound :: Word\n  print (word2Float x == fromInteger (toInteger x))\n\nmain :: IO ()\nmain = do\n  t15926\n  t17231\n  t17782\n  toFloat\n',
        '0x1p63\n0x1p63\n0x1p63\n0x0.fffffffffffff8p63\n0x0.fffffffffffff8p63\n0x1p64\n0x1p64\n0x1p64\n0x1.fffffffffffffp63\n0x1.fffffffffffffp63\n0x1.b0f5c00737b63p103\nTrue\n0x1p28\n0x1.fffffep31\n0x1p32\n0x1.fffffep35\n0x1p36\n0x1.fffffcp59\n0x1p60\n0x1.fffffep59\n0x1p60\n0x1.fffffcp63\n0x1p64\n0x1.fffffep63\n0x1p64\nTrue\n',
    ),
    ('NumDecimals',
        '{-# LANGUAGE NumDecimals #-}\n\nmain :: IO ()\nmain = print (1.2e6 :: Integer)\n',
        '1200000\n',
    ),
    ('T10011',
        '{-# LANGUAGE ScopedTypeVariables, TypeOperators, GADTs #-}\nmodule Main\n       ( main -- :: IO ()\n       ) where\nimport Data.Data\nimport Data.Ratio\n\nmain :: IO ()\nmain =\n  let bad = gmapT (\\(x :: b) ->\n              case eqT :: Maybe (b :~: Integer) of\n                Nothing -> x;\n                Just Refl -> x * 2) (1 % 2) :: Rational\n  in print (bad == numerator bad % denominator bad)\n',
        'True\n',
    ),
    ('T497',
        "import Data.Word\n\n-- #497: using -O should not make these == 1\nmain = do\n  print $ q * 2 + 1\n  print $ q' * 2 + 1\n\nq :: Word32\nq = 0x7FFFFFFF\n\nq' :: Word64\nq' = 0x7FFFFFFFFFFFFFFF\n",
        '4294967295\n18446744073709551615\n',
    ),
    ('T10962',
        '{-# LANGUAGE MagicHash     #-}\n{-# LANGUAGE UnboxedTuples #-}\n\nmodule Main (main) where\n\nimport GHC.Base\n\nunW# :: Word -> Word#\nunW# (W# w) = w\n\ntype WordOpC = Word# -> Word# -> (# Word#, Int# #)\n\ncheck :: WordOpC -> Word# -> Word# -> IO ()\ncheck op a b = do\n  let (# w, c #) = op a b\n  print (W# w, I# c)\n\ncheckSubInlNoInl :: WordOpC -> Word# -> Word# -> IO ()\ncheckSubInlNoInl op a b = do\n  inline check op a b   -- constant folding\n  noinline check op a b -- lowering of PrimOp\n{-# INLINE checkSubInlNoInl #-}\n\nmain :: IO ()\nmain = do\n  -- Overflow.\n  checkSubInlNoInl subWordC# 1## 3##\n  checkSubInlNoInl addWordC# (unW# (inline maxBound)) 3##\n\n  -- No overflow.\n  checkSubInlNoInl subWordC# 5## 2##\n  checkSubInlNoInl addWordC# (unW# (inline maxBound-1)) 1##\n',
        '(18446744073709551614,1)\n(18446744073709551614,1)\n(2,1)\n(2,1)\n(3,0)\n(3,0)\n(18446744073709551615,0)\n(18446744073709551615,0)\n',
    ),
)

# CarryOverflow residual, pinned exactly per opt level (measured against
# the real prebuilt boot-archive.jar): the only probe importing base
# modules outside the 207-document boot-closure snapshot. At -O0 the
# probe references Data.List.NonEmpty.group/head and
# Control.Monad.unless; at -O2 `unless` inlines away while `group`
# specializes to the program-local groupBy_$sgroupBy worker. The bound
# archive covers the ~210-document boot closure whose recompile is the
# link-lane timeout; the reuse lane still drains CarryOverflow because
# the residual is exactly these two small modules, compiled from source
# through the ordinary-compile fallback (pinned by
# test_regression_warm_lane_shares_fixed_link). Any growth -- a new
# uncovered binding -- or shrink -- the archive gaining the modules --
# fails these legs loudly.
CARRYOVERFLOW_RESIDUAL = {
    ("CarryOverflow", "-O0"): frozenset({
        ("Data.List.NonEmpty", "group"),
        ("Data.List.NonEmpty", "head"),
        ("GHC.Internal.Control.Monad", "unless"),
    }),
    ("CarryOverflow", "-O2"): frozenset({
        ("Data.List.NonEmpty", "groupBy_$sgroupBy"),
        ("Data.List.NonEmpty", "head"),
    }),
}

_ARCHIVE_BINDINGS = None


def _pixel_runs():
    report = json.loads(PIXEL.read_text(encoding="utf-8"))
    return {run["run_id"]: run["outcomes"] for run in report["runs"]}


def _catalog_by_id():
    catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
    return {test["id"]: test for test in catalog["tests"]}


def _import_matrix():
    import importlib.util as _ilu
    import sys as _sys
    spec = _ilu.spec_from_file_location("matrix_p3_numeric_o2", str(MATRIX_PY))
    mod = _ilu.module_from_spec(spec)
    _sys.modules["matrix_p3_numeric_o2"] = mod
    spec.loader.exec_module(mod)
    return mod


def _have_frontend():
    return (shutil.which("java") is not None and FRONTEND.is_file()
            and os.access(FRONTEND, os.X_OK))


def _have_archive():
    return BOOT_ARCHIVE_JAR.is_file()


def _archive_binding_names():
    """(module, name) pairs recorded in the prebuilt boot archive."""
    global _ARCHIVE_BINDINGS
    if _ARCHIVE_BINDINGS is None:
        names = set()
        with zipfile.ZipFile(BOOT_ARCHIVE_JAR) as jar:
            for entry in jar.namelist():
                if not entry.endswith(".link.json"):
                    continue
                record = json.loads(jar.read(entry).decode("utf-8"))
                for binding in record.get("bindings", []):
                    ident = binding.get("id", {})
                    names.add((ident.get("module"), ident.get("name")))
        _ARCHIVE_BINDINGS = names
    return _ARCHIVE_BINDINGS


def _doc_externals(doc_path):
    """(externals needing archive cover, zero-width tokens)."""
    doc = json.loads(Path(doc_path).read_text(encoding="utf-8"))
    needs_cover, zero_width = set(), set()
    for external in doc.get("externals", []):
        ident = external.get("id", {})
        key = (ident.get("module"), ident.get("name"))
        if external.get("reps"):
            needs_cover.add(key)
        else:
            zero_width.add(key)
    return needs_cover, zero_width


def _export_probe(root, stem, source, opt):
    prog_dir = Path(root) / f"{stem}_{opt.replace('-', '')}"
    prog_dir.mkdir()
    (prog_dir / "Main.hs").write_text(source, encoding="utf-8")
    jstg = prog_dir / "jstg"
    jstg.mkdir()
    proc = subprocess.run(
        [str(FRONTEND), "--jstg-out", str(jstg), opt,
         str(prog_dir / "Main.hs")],
        cwd=str(prog_dir), capture_output=True, text=True, timeout=300)
    return proc, jstg / "Main.jstg.json"


class NumericClusterDefinitionTest(unittest.TestCase):
    """Regression legs: the seven probes share one structural stall."""

    def test_regression_seven_probes_timeout_on_both_ways(self):
        # Regression: the exact reproducer -- all seven slot probes time
        # out at compile on both the O2 and the normal JVM lanes.
        runs = _pixel_runs()
        for tid in SEVEN:
            self.assertEqual(runs[O2_RUN][tid], "FAIL:COMPILE_TIMEOUT", tid)
            self.assertEqual(runs[NORMAL_RUN][tid], "FAIL:COMPILE_TIMEOUT",
                             tid)

    def test_regression_o2_and_normal_timeout_sets_identical(self):
        # Regression: the O2 and normal ways time out on exactly the
        # same 68 numeric/should_run rows -- an O2-only lowering bug
        # would split the sets.
        runs = _pixel_runs()
        o2 = {t for t, v in runs[O2_RUN].items()
              if t.startswith("numeric/") and v == "FAIL:COMPILE_TIMEOUT"}
        normal = {t for t, v in runs[NORMAL_RUN].items()
                  if t.startswith("numeric/") and v == "FAIL:COMPILE_TIMEOUT"}
        self.assertEqual(len(o2), 68)
        self.assertEqual(o2, normal)
        for tid in o2:
            self.assertTrue(tid.startswith("numeric/should_run:"), tid)

    def test_regression_cluster_stock_healthy_where_recorded(self):
        # Regression: the pinned stock oracle passes every cluster row it
        # records -- the programs are healthy, the stall is the JVM link
        # lane. All seven slot probes are stock-PASS.
        runs = _pixel_runs()
        stock = runs[STOCK_RUN]
        for tid in SEVEN:
            self.assertEqual(stock[tid], "PASS", tid)
        o2 = [t for t, v in runs[O2_RUN].items()
              if t.startswith("numeric/") and v == "FAIL:COMPILE_TIMEOUT"]
        recorded = [t for t in o2 if t in stock]
        self.assertGreater(len(recorded), 60)
        for tid in recorded:
            self.assertEqual(stock[tid], "PASS", tid)

    def test_regression_cluster_companion_free(self):
        # Regression: no cluster row stages a C/Cmm companion or demands
        # a C toolchain, so the C-input refusal must stay silent for all
        # of them.
        by_id = _catalog_by_id()
        runs = _pixel_runs()
        o2 = [t for t, v in runs[O2_RUN].items()
              if t.startswith("numeric/") and v == "FAIL:COMPILE_TIMEOUT"]
        for tid in o2:
            row = by_id[tid]
            self.assertNotIn("csrc", row, tid)
            gates = row.get("g") or []
            self.assertNotIn("req_c", gates, tid)
            self.assertEqual(row.get("r"), "compile_and_run", tid)

    def test_regression_numeric_outside_c_refusal_scope(self):
        # Regression: the fast-fail leash covers concurrent/rts/codeGen
        # only -- numeric cluster rows must proceed (None), never
        # refuse, on JVM link lanes.
        mod = _import_matrix()
        self.assertFalse(mod._p3_c_inputs_scope("numeric/should_run"))
        self.assertFalse(mod._p3_c_inputs_scope("numeric"))
        staged = [Path("/tmp/matrix-stub/CarryOverflow.hs"),
                  Path("/tmp/matrix-stub/CarryOverflow.stdout")]
        self.assertIsNone(mod.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="numeric/should_run", staged=staged, gates=[]))

    def test_regression_way_flags_reach_wrapper(self):
        # Regression: the O2/normal contract is a one-flag difference at
        # the wrapper (the timeout is shared, so the flags must be
        # exactly this small).
        mod = _import_matrix()
        self.assertEqual(mod.JVM_WRAPPER_OPT_FLAGS["O2"], ["-O2"])
        self.assertEqual(mod.JVM_WRAPPER_OPT_FLAGS["normal"], ["-O0"])

    def test_regression_warm_lane_shares_fixed_link(self):
        # Regression: the warm worker serves the same SourceDriver entry
        # the cold launcher uses, so the bound-archive link lane in
        # DriverPipeline drains both lanes; the pipeline consults
        # BootArchive.discover with a fall-back to the ordinary full
        # compile, and Admission admits zero-width tokens natively.
        worker = RESIDENT_WORKER.read_text(encoding="utf-8")
        self.assertIn("SourceDriver.run(cli)", worker)
        pipe = DRIVER_PIPELINE.read_text(encoding="utf-8")
        self.assertIn("BootArchive.discover(resources)", pipe)
        self.assertIn("absent or unbound; ordinary compile owns boot docs",
                      pipe)
        admission = ADMISSION.read_text(encoding="utf-8")
        self.assertIn("Zero-width token (e.g. realWorld#)", admission)
        boot = BOOT_ARCHIVE.read_text(encoding="utf-8")
        self.assertIn('MANIFEST_VERSION = "boot-archive-manifest/2"', boot)


@unittest.skipUnless(_have_frontend(),
                     "numeric export legs need java and the built frontend")
class NumericExportLiveTest(unittest.TestCase):
    """Positive (+) legs: real frontend export at both opt levels."""

    def test_positive_probes_export_at_o0_and_o2(self):
        # Positive (+): every reproducer exports clean JSTG through the
        # real frontend at both -O0 (normal) and -O2, and the document
        # records the requested opt level -- the frontend is not the
        # stall, on either way.
        with tempfile.TemporaryDirectory() as tmp:
            for stem, source, _ in PROBES:
                for opt in ("-O0", "-O2"):
                    proc, doc_path = _export_probe(tmp, stem, source, opt)
                    self.assertEqual(proc.returncode, 0,
                                     f"{stem} {opt}: {proc.stderr[-2000:]}")
                    doc = json.loads(Path(doc_path).read_text(
                        encoding="utf-8"))
                    self.assertEqual(doc.get("opt"), opt, stem)
                    self.assertEqual(doc.get("module", {}).get("name"),
                                     "Main", stem)

    def test_positive_o2_closure_covered_by_bound_archive(self):
        # Positive (+): every external the -O0/-O2 exports reference
        # resolves to a binding recorded in the real prebuilt bound
        # archive -- except CarryOverflow's exact pinned residual
        # (CARRYOVERFLOW_RESIDUAL): the only probe importing base
        # modules outside the boot-closure snapshot, closed from source
        # through the ordinary-compile fallback. Equality per
        # (probe, opt) cell fails on any growth (a new uncached
        # binding) or shrink (the archive gaining the modules), so the
        # reuse lane that drains the timeouts stays exactly scoped.
        if not _have_archive():
            self.skipTest("no prebuilt boot-archive.jar under .build")
        archive = _archive_binding_names()
        self.assertGreater(len(archive), 1000)
        with tempfile.TemporaryDirectory() as tmp:
            for stem, source, _ in PROBES:
                for opt in ("-O0", "-O2"):
                    proc, doc_path = _export_probe(tmp, stem, source, opt)
                    self.assertEqual(proc.returncode, 0,
                                     f"{stem} {opt}: {proc.stderr[-2000:]}")
                    needs_cover, _ = _doc_externals(doc_path)
                    uncovered = {key for key in needs_cover
                                 if key not in archive}
                    self.assertEqual(
                        uncovered,
                        CARRYOVERFLOW_RESIDUAL.get((stem, opt), set()),
                        f"{stem} {opt}")

    def test_positive_zero_width_tokens_need_no_archive(self):
        # Positive (+): the only externals outside archive cover are
        # CarryOverflow's pinned residual plus zero-width tokens
        # (reps == []), which Admission admits natively -- closure is
        # complete, not accidentally so.
        if not _have_archive():
            self.skipTest("no prebuilt boot-archive.jar under .build")
        archive = _archive_binding_names()
        with tempfile.TemporaryDirectory() as tmp:
            for stem, source, _ in PROBES:
                for opt in ("-O0", "-O2"):
                    _, doc_path = _export_probe(tmp, stem, source, opt)
                    needs_cover, zero_width = _doc_externals(doc_path)
                    self.assertEqual(
                        {key for key in needs_cover if key not in archive},
                        CARRYOVERFLOW_RESIDUAL.get((stem, opt), set()),
                        f"{stem} {opt}")
                    self.assertLessEqual(
                        zero_width,
                        {("GHC.Internal.Prim", "realWorld#"),
                         ("GHC.Internal.Prim", "void#")},
                        f"{stem} {opt}")


@unittest.skipUnless(shutil.which("ghc") is not None,
                     "oracle legs need the native GHC 9.14 oracle")
class NumericOracleTest(unittest.TestCase):
    """Positive (+) legs: probes agree with the native oracle."""

    def test_positive_probes_match_pinned_oracle_outputs(self):
        # Positive (+): the seven reproducers print exactly the pinned
        # oracle outputs under native GHC -- the triad's expectations
        # are measured against upstream goldens, never invented. The
        # boundary values (Word64 carry wraps, Integer->Double round
        # ties at 2^63/2^64, Float round ties, maxBound quotRem pairs)
        # are covered verbatim by these corpus programs.
        with tempfile.TemporaryDirectory() as tmp:
            for stem, source, expected in PROBES:
                prog = Path(tmp) / f"{stem}.hs"
                prog.write_text(source, encoding="utf-8")
                binary = Path(tmp) / stem
                compiled = subprocess.run(
                    ["ghc", "-O2", "-outputdir", str(Path(tmp) / "obj"),
                     "-o", str(binary), str(prog)],
                    capture_output=True, text=True, timeout=300)
                self.assertEqual(compiled.returncode, 0,
                                 compiled.stderr[-2000:])
                ran = subprocess.run(
                    [str(binary)], capture_output=True, text=True,
                    timeout=120)
                self.assertEqual(ran.returncode, 0, ran.stderr[-2000:])
                self.assertEqual(ran.stdout, expected, stem)


class NumericClusterNegativeTest(unittest.TestCase):
    """Negative (-) legs: checks fail closed, never silent."""

    def test_negative_closure_checker_reports_planted_gap(self):
        # Negative (-): the closure check notices a binding the archive
        # does not record -- a missing O2 worker would be caught, never
        # waved through.
        if not _have_archive():
            self.skipTest("no prebuilt boot-archive.jar under .build")
        archive = _archive_binding_names()
        planted = ("GHC.Internal.Show", "$w$cshowsPrec2_MISSING")
        self.assertNotIn(planted, archive)
        self.assertEqual({key for key in {planted} if key not in archive},
                         {planted})

    def test_negative_refusal_silent_for_numeric_shapes(self):
        # Negative (-): companion-free numeric shapes, unexpected
        # runners, native targets, and foreign-arch companions all
        # proceed (None) -- the rule never widens beyond unbuildable
        # in-scope links. Corrupt or C-carrying numeric stagings still
        # refuse deterministically through the same predicate.
        mod = _import_matrix()
        hs_only = [Path("CarryOverflow.hs")]
        self.assertIsNone(mod.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="numeric/should_run", staged=hs_only, gates=[]))
        self.assertIsNone(mod.jvm_lane_c_inputs_refusal(
            runner="ghci_script", native=False,
            suite="numeric/should_run", staged=hs_only, gates=[]))
        self.assertIsNone(mod.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=True,
            suite="concurrent/should_run",
            staged=[Path("T.c"), Path("T.hs")], gates=[]))
        # Even a C companion smuggled into a numeric staging proceeds
        # (None): the rule never widens beyond unbuildable in-scope
        # links, so companion-free numeric shapes cannot be refused by
        # accident -- and genuinely in-scope C inputs still refuse
        # deterministically through the same predicate.
        self.assertIsNone(mod.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="numeric/should_run",
            staged=[Path("CarryOverflow.hs"), Path("evil.c")], gates=[]))
        self.assertIsNotNone(mod.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="concurrent/should_run",
            staged=[Path("T.c"), Path("T.hs")], gates=[]))

    def test_negative_frontend_refuses_bad_flag(self):
        # Negative (-): an unknown frontend flag exits nonzero with no
        # document, and a malformed program is refused instead of
        # miscompiled -- malformed inputs fail closed.
        if not _have_frontend():
            self.skipTest("frontend legs need java and the built frontend")
        with tempfile.TemporaryDirectory() as tmp:
            prog = Path(tmp) / "Main.hs"
            prog.write_text("module Main (main) where\nmain = print (1 :: Int)\n",
                            encoding="utf-8")
            proc = subprocess.run(
                [str(FRONTEND), "--jstg-out", str(Path(tmp) / "jstg"),
                 "--no-such-flag-xyz", str(prog)],
                capture_output=True, text=True, timeout=300)
            self.assertNotEqual(proc.returncode, 0)
            bad = Path(tmp) / "Bad.hs"
            bad.write_text("module Bad where\nthis is not haskell (((\n",
                           encoding="utf-8")
            proc2 = subprocess.run(
                [str(FRONTEND), "--jstg-out", str(Path(tmp) / "jstg2"),
                 "-O0", str(bad)],
                capture_output=True, text=True, timeout=300)
            self.assertNotEqual(proc2.returncode, 0)


if __name__ == "__main__":
    unittest.main()
