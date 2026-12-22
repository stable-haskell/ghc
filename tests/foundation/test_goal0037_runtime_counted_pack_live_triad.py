#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Exercise the installed compiler's state-threaded byte producer lowering.

Keep the consumer behind a function boundary so the simplifier leaves
the length/pack pair intact. The transition is a primitive expression
inside the lazy tail, as in the codec corpus. Check both a strict count
parameter and a count projected from a boxed Int, and isolate refusals
in separate programs so that an unrelated direct write cannot hide one.
"""
import unittest

import tests.foundation.test_goal0037_counted_pack_live_triad as _base

LINK = _base.LINK
MAX_INT = _base.MAX_INT
payload_bytes = _base.payload_bytes
MASK64 = (1 << 64) - 1


def next_rnd(s):
    return (6364136223846793005 * s + 1442695040888963407) & MASK64


def gen_bytes(n, s):
    out = []
    for _ in range(n):
        out.append(s % 251)
        s = next_rnd(s)
    return out


def signed_bytes(n, s):
    out = []
    for _ in range(n):
        out.append(s % 251)
        signed = _base.wrap64(s)
        rest = abs(signed) % 7
        s = (s ^ (-rest if signed < 0 else rest)) & MASK64
    return out


def step_state(n, s):
    for _ in range(n):
        s = next_rnd(s)
    return s


def _bytes(bs):
    return "[" + ",".join(str(b) for b in bs) + "]"


def _rt_src(body, producer):
    # Use separate programs for each literal bound and the variable bound.
    return """{-# LANGUAGE BangPatterns #-}
module Main where
import qualified Data.ByteString as BS
import Data.List (foldl')
import Data.Word (Word8, Word64)
import System.Environment (getArgs)

go :: Int -> Word64 -> [Word8]
go 0 _ = []
go k s1 = fromIntegral (s1 `mod` 251) : go (k - 1) (6364136223846793005 * s1 + 1442695040888963407)

""" + producer + """
sumBytes :: BS.ByteString -> Int
sumBytes = foldl' (\\acc w -> acc + fromIntegral w) 0 . BS.unpack

main :: IO ()
main = do
  args <- getArgs
  case args of
    (mode : seeds : rest) -> do
      let s0 = read seeds :: Word64
      case mode of
""" + body + """        _ -> putStrLn "usage"
    _ -> putStrLn "usage"
"""


_DYNAMIC = """{-# NOINLINE payload #-}
payload :: Int -> Word64 -> BS.ByteString
payload n s = BS.pack (go n s)
"""


def _fixed(n):
    return """{-# NOINLINE fixed #-}
fixed :: Word64 -> BS.ByteString
fixed s = BS.pack (go %d s)
""" % n


GEN_SRC = _rt_src("""        "hash32" -> do
          let p = fixed s0
          putStrLn ("hash32 len=" ++ show (BS.length p)
                    ++ " sum=" ++ show (sumBytes p)
                    ++ " bytes=" ++ show (BS.unpack p))
        "framelens" -> do
          let n = case rest of
                    (ns : _) -> read ns :: Int
                    [] -> 0
              p = payload n s0
          putStrLn ("framelens n=" ++ show n ++ " len=" ++ show (BS.length p)
                    ++ " sum=" ++ show (sumBytes p)
                    ++ " bytes=" ++ show (BS.unpack p))
        "lazyseed" -> do
          let p = BS.pack (go 32 (error "seedboom"))
          putStrLn ("discarded len0=" ++ show (BS.length (BS.pack [])))
""", _DYNAMIC + _fixed(32))
RT_OVER_SRC = _rt_src("""        "over513" -> do
          let p = fixed s0
          putStrLn ("over513 len=" ++ show (BS.length p)
                    ++ " sum=" ++ show (sumBytes p))
""", _fixed(513))
RTONLY_SRC = _rt_src("""        "framelens" -> do
          let n = case rest of
                    (ns : _) -> read ns :: Int
                    [] -> 0
              p = payload n s0
          putStrLn ("framelens n=" ++ show n ++ " len=" ++ show (BS.length p)
                    ++ " sum=" ++ show (sumBytes p)
                    ++ " bytes=" ++ show (BS.unpack p))
""", _DYNAMIC)


def _prim_src(op, divisor):
    # The zero divisor is safe at count one because the tail is lazy.
    # The dynamic numerator prevents constant folding out of the thunk.
    return """{-# LANGUAGE BangPatterns, MagicHash #-}
module Main where
import qualified Data.ByteString as BS
import Data.List (foldl')
import Data.Word (Word8)
import GHC.Word (Word64 (W64#))
import System.Environment (getArgs)
import GHC.Exts

go :: Int -> Word64 -> [Word8]
go 0 _ = []
go k s1 = fromIntegral (s1 `mod` 251) : go (k - 1)
  (case s1 of
     W64# w -> W64# (xor64# w (wordToWord64# (int2Word#
       (""" + op + """ (word2Int# (word64ToWord# w)) """ + divisor + """)))))
""" + _DYNAMIC + """
sumBytes :: BS.ByteString -> Int
sumBytes = foldl' (\\acc w -> acc + fromIntegral w) 0 . BS.unpack

main :: IO ()
main = do
  args <- getArgs
  case args of
    (_mode : seeds : rest) -> do
      let s0 = read seeds :: Word64
          n = case rest of
                (ns : _) -> read ns :: Int
                [] -> 0
          p = payload n s0
      putStrLn ("signed n=" ++ show n ++ " len=" ++ show (BS.length p)
                ++ " sum=" ++ show (sumBytes p)
                ++ " bytes=" ++ show (BS.unpack p))
    _ -> putStrLn "usage"
"""


QUOT0_SRC = _prim_src("quotInt#", "0#")
REM0_SRC = _prim_src("remInt#", "0#")
REMOK_SRC = _prim_src("remInt#", "7#")


def _field_src(producer):
    return """{-# LANGUAGE BangPatterns, MagicHash #-}
module Main where
import qualified Data.ByteString as BS
import Data.List (foldl')
import Data.Word (Word8, Word64)
import GHC.Word (Word64 (W64#))
import GHC.Exts
import System.Environment (getArgs)

nextRnd :: Word64 -> Word64
nextRnd s = 6364136223846793005 * s + 1442695040888963407


genBytes :: Int -> Word64 -> (BS.ByteString, Word64)
genBytes n s = (BS.pack (go n s), step n s)
  where
""" + producer + """    step 0 s1 = s1
    step k s1 = step (k - 1) (nextRnd s1)

sumBytes :: BS.ByteString -> Int
sumBytes = foldl' (\\acc w -> acc + fromIntegral w) 0 . BS.unpack

main :: IO ()
main = do
  args <- getArgs
  case args of
    (_mode : seeds : rest) -> do
      let s0 = read seeds :: Word64
          n = case rest of
                (ns : _) -> read ns :: Int
                [] -> 0
          (p, st) = genBytes n s0
      putStrLn ("field n=" ++ show n ++ " len=" ++ show (BS.length p)
                ++ " st=" ++ show st
                ++ " sum=" ++ show (sumBytes p)
                ++ " bytes=" ++ show (BS.unpack p))
    _ -> putStrLn "usage"
"""


FIELD_SRC = _field_src(
    """    go 0 _ = []
    go k s1 = fromIntegral (s1 `mod` 251) : go (k - 1) (6364136223846793005 * s1 + 1442695040888963407)
""")
FIELD_QUOT0_SRC = _field_src(
    """    go 0 _ = []
    go k s1 = fromIntegral (s1 `mod` 251) : go (k - 1)
      (case s1 of
         W64# w -> W64# (xor64# w (wordToWord64# (int2Word#
           (quotInt# (word2Int# (word64ToWord# w)) 0#)))))
""")


def _field_want(n, seed, bs=None):
    if bs is None:
        bs = gen_bytes(n, seed)
    return (f"field n={n} len={n} st={step_state(n, seed)} "
            f"sum={sum(bs)} bytes={_bytes(bs)}\n").encode()


def _lit_src(body, last=None):
    producer = "" if last is None else """{-# NOINLINE payload #-}
payload :: Int -> Int -> BS.ByteString
payload seed i = BS.pack [payloadByte seed i j | j <- [0 .. %d]]
""" % last
    return """{-# LANGUAGE BangPatterns #-}
module Main where
import qualified Data.ByteString as BS
import Data.List (foldl', reverse)
import Data.Word (Word8)
import System.Environment (getArgs)

payloadByte :: Int -> Int -> Int -> Word8
payloadByte seed i j = fromIntegral ((seed + i * 37 + j * 101) `mod` 251)

""" + producer + """
sumBytes :: BS.ByteString -> Int
sumBytes = foldl' (\\acc w -> acc + fromIntegral w) 0 . BS.unpack

main :: IO ()
main = do
  args <- getArgs
  case args of
    (mode : seeds : _) -> do
      let seed = read seeds :: Int
      case mode of
""" + body + """        _ -> putStrLn "usage"
    _ -> putStrLn "usage"
"""


CAP512_SRC = _lit_src("""        "at512" -> do
          let p = payload seed 0
          putStrLn ("at512 len=" ++ show (BS.length p)
                    ++ " sum=" ++ show (sumBytes p))
""", 511)
LIT_OVER_SRC = _lit_src("""        "over513" -> do
          let p = payload seed 0
          putStrLn ("over513 len=" ++ show (BS.length p)
                    ++ " sum=" ++ show (sumBytes p))
""", 512)
ORDER_SRC = _lit_src("""        "revorder" -> do
          let p = BS.pack (reverse [payloadByte seed 0 j | j <- [0 .. 31]])
          putStrLn ("revorder len=" ++ show (BS.length p)
                    ++ " sum=" ++ show (sumBytes p)
                    ++ " bytes=" ++ show (BS.unpack p))
""")
DIVZERO_SRC = _lit_src("""        "divzero" -> do
          putStrLn "start"
          let p = BS.pack [fromIntegral ((seed + j * 101) `mod` 0) | j <- [0 .. 31]]
          print (sumBytes p)
        "lazyseed" -> do
          let p = BS.pack [payloadByte (error "seedboom") 0 j | j <- [0 .. 31]]
          putStrLn ("discarded len0=" ++ show (BS.length (BS.pack [])))
""")


class RuntimeCountedPackTriad(_base.CountedPackFixture):
    def _assert_linkage(self, jar, land, tag):
        lines = self._main_lines(jar, land, tag=tag)
        self.assertTrue(any(LINK in ln for ln in lines),
                        f"missing counted-pack linkage {LINK!r} in Main")

    def _assert_no_linkage(self, jar, land, tag):
        lines = self._main_lines(jar, land, tag=tag)
        self.assertFalse(any(LINK in ln for ln in lines),
                         f"unexpected counted-pack linkage {LINK!r} "
                         "in Main; flip with the extension that fires")

    # ---- runtime-count top-level producer ----

    def test_regression_runtime_count_shape_fires_exact(self):
        jar, land = self._jar("gen", GEN_SRC)
        self._assert_linkage(jar, land, "clsgen")
        for seed in (42, 0, MASK64, 6364136223846793005):
            bs = gen_bytes(32, seed)
            want = (f"hash32 len=32 sum={sum(bs)} "
                    f"bytes={_bytes(bs)}\n").encode()
            self._check_exact(land, jar, ("hash32", str(seed)), want)

    def test_positive_frame_length_boundaries(self):
        jar, land = self._jar("gen", GEN_SRC)
        for seed in (42, MASK64):
            for n in (0, 1, 16, 32):
                bs = gen_bytes(n, seed)
                want = (f"framelens n={n} len={n} sum={sum(bs)} "
                        f"bytes={_bytes(bs)}\n").encode()
                self._check_exact(
                    land, jar, ("framelens", str(seed), str(n)), want)

    def test_negative_runtime_over_cap_declines_exact(self):
        jar, land = self._jar("gen", GEN_SRC)
        for seed in (42, MASK64):
            bs = gen_bytes(513, seed)
            want = (f"framelens n=513 len=513 sum={sum(bs)} "
                    f"bytes={_bytes(bs)}\n").encode()
            self._check_exact(land, jar, ("framelens", str(seed), "513"), want)

    def test_positive_at_cap_runtime_count_exact(self):
        jar, land = self._jar("gen", GEN_SRC)
        bs = gen_bytes(512, 42)
        want = (f"framelens n=512 len=512 sum={sum(bs)} "
                f"bytes={_bytes(bs)}\n").encode()
        self._check_exact(land, jar, ("framelens", "42", "512"), want)

    def test_negative_literal_over_cap_go_declines(self):
        jar, land = self._jar("over", RT_OVER_SRC)
        self._assert_no_linkage(jar, land, "clsover")
        for seed in (42, MASK64):
            want = (f"over513 len=513 "
                    f"sum={sum(gen_bytes(513, seed))}\n").encode()
            self._check_exact(land, jar, ("over513", str(seed)), want)

    def test_negative_lazy_seed_never_forced_go(self):
        jar, land = self._jar("gen", GEN_SRC)
        self._check_exact(land, jar, ("lazyseed", "42"),
                          b"discarded len0=0\n")

    def test_positive_runtime_only_param_site_fires(self):
        jar, land = self._jar("rtonly", RTONLY_SRC)
        self._assert_linkage(jar, land, "clsrtonly")
        for seed in (42, MASK64):
            for n in (1, 32):
                bs = gen_bytes(n, seed)
                want = (f"framelens n={n} len={n} sum={sum(bs)} "
                        f"bytes={_bytes(bs)}\n").encode()
                self._check_exact(
                    land, jar, ("framelens", str(seed), str(n)), want)

    def _check_signed_count1(self, name, src, tag):
        jar, land = self._jar(name, src)
        self._assert_no_linkage(jar, land, tag)
        for seed in (42, MASK64):
            bs = gen_bytes(1, seed)
            want = (f"signed n=1 len=1 sum={sum(bs)} "
                    f"bytes={_bytes(bs)}\n").encode()
            self._check_exact(land, jar, ("signed", str(seed), "1"), want)

    def test_regression_quotint_zero_divisor_count1(self):
        self._check_signed_count1("quot0", QUOT0_SRC, "clsquot0")

    def test_negative_remint_zero_divisor_count1(self):
        self._check_signed_count1("rem0", REM0_SRC, "clsrem0")

    def test_positive_remint_nonzero_literal_divisor(self):
        jar, land = self._jar("remok", REMOK_SRC)
        self._assert_linkage(jar, land, "clsremok")
        for seed in (42, 31, MASK64, 1 << 63):
            for n in (1, 3, 32):
                bs = signed_bytes(n, seed)
                want = (f"signed n={n} len={n} sum={sum(bs)} "
                        f"bytes={_bytes(bs)}\n").encode()
                self._check_exact(
                    land, jar, ("signed", str(seed), str(n)), want)

    def test_positive_evaluated_seed_signed_transition(self):
        # The direct writer only accepts a seed already in WHNF. Keep
        # the lazy fixture above as a separate fallback comparison.
        strict = REMOK_SRC.replace("let s0 = read", "let !s0 = read")
        self.assertNotEqual(strict, REMOK_SRC)
        jar, land = self._jar("remstrict", strict)
        self._assert_linkage(jar, land, "clsremstrict")
        for seed in (42, 31, MASK64, 1 << 63):
            for n in (1, 3, 32):
                bs = signed_bytes(n, seed)
                want = (f"signed n={n} len={n} sum={sum(bs)} "
                        f"bytes={_bytes(bs)}\n").encode()
                self._check_exact(
                    land, jar, ("signed", str(seed), str(n)), want)

    # ---- LWField codec wrapper ----

    def test_regression_field_count_shape_fires_exact(self):
        jar, land = self._jar("field", FIELD_SRC)
        self._assert_linkage(jar, land, "clsfield")
        for seed in (42, 0, MASK64):
            for n in (1, 32):
                self._check_exact(land, jar, ("field", str(seed), str(n)),
                                  _field_want(n, seed))

    def test_positive_field_count_boundaries_and_cap(self):
        jar, land = self._jar("field", FIELD_SRC)
        for seed in (42, MASK64):
            for n in (0, 16, 512):
                self._check_exact(land, jar, ("field", str(seed), str(n)),
                                  _field_want(n, seed))

    def test_negative_field_count_over_cap_fallback_exact(self):
        jar, land = self._jar("field", FIELD_SRC)
        for seed in (42, MASK64):
            self._check_exact(land, jar, ("field", str(seed), "513"),
                              _field_want(513, seed))

    def test_negative_field_signed_zero_divisor_declines(self):
        jar, land = self._jar("fieldquot0", FIELD_QUOT0_SRC)
        self._assert_no_linkage(jar, land, "clsfieldquot0")
        for seed in (42, MASK64):
            self._check_exact(land, jar, ("field", str(seed), "1"),
                              _field_want(1, seed, gen_bytes(1, seed)))

    # ---- literal-count refusals ----

    def test_regression_at_cap_linkage_and_oracle(self):
        jar, land = self._jar("cap", CAP512_SRC)
        self._assert_linkage(jar, land, "clscap")
        for seed in (3, MAX_INT, -5287):
            want = (f"at512 len=512 "
                    f"sum={sum(payload_bytes(seed, 0, 512))}\n").encode()
            self._check_exact(land, jar, ("at512", str(seed)), want)

    def test_negative_literal_over_cap_comp_declines(self):
        jar, land = self._jar("overlit", LIT_OVER_SRC)
        self._assert_no_linkage(jar, land, "clsoverlit")
        for seed in (3, MAX_INT):
            want = (f"over513 len=513 "
                    f"sum={sum(payload_bytes(seed, 0, 513))}\n").encode()
            self._check_exact(land, jar, ("over513", str(seed)), want)

    def test_negative_non_counted_order_declines(self):
        jar, land = self._jar("order", ORDER_SRC)
        self._assert_no_linkage(jar, land, "clsorder")
        for seed in (81, -1):
            bs = list(reversed(payload_bytes(seed, 0)))
            want = (f"revorder len=32 sum={sum(bs)} "
                    f"bytes={_bytes(bs)}\n").encode()
            self._check_exact(land, jar, ("revorder", str(seed)), want)

    def test_negative_zero_divisor_fails_identically(self):
        jar, land = self._jar("neg", DIVZERO_SRC)
        self._assert_no_linkage(jar, land, "clsneg")
        native = self._run_native(land, "divzero", "81")
        self.assertNotEqual(native.returncode, 0,
                            f"native divzero ran: {native.stdout!r}")
        self.assertEqual(native.stdout, b"start\n")
        for java in self.vms:
            r = self._run_vm(java, jar, "divzero", "81")
            self.assertNotEqual(r.returncode, 0,
                                f"{java}: divzero ran: {r.stdout!r}")
            self.assertEqual(r.stdout, native.stdout,
                             f"divzero stdout vs native: {java}")

    def test_negative_lazy_seed_never_forced_comp(self):
        jar, land = self._jar("neg", DIVZERO_SRC)
        self._check_exact(land, jar, ("lazyseed", "81"),
                          b"discarded len0=0\n")


if __name__ == "__main__":
    unittest.main()
