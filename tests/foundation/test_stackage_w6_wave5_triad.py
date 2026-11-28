#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-6 Wave-5 triad: CBOR float bridge + expanded live corpus.

Runs ``scripts/run_stackage_w6_diff.py`` across the next Wave-6 slice:
six new live probes over boot-library imports only (CBOR
half/single/double canonical-width laws with RFC 8949 Appendix A and
``cborg`` reference vectors, async MVar/STM/forkIO ordering laws,
pure option-parser combinator laws, hermetic temporary-file
lifecycle laws, gzip RFC 1952 framing laws over a pinned C-gzip
stream, POSIX fd/pipe/signal-set laws), plus the real upstream
``unix``-2.8.6.0 ``FdReadBuf001`` and ``Signals002``
``exitcode-stdio-1.0`` suites (fd pipe roundtrip, block/raise/pending
signal handling; boot ``base`` + ``unix`` only) run live on both real
``ghc`` legs (compiled ``-threaded``: ``FdReadBuf001`` forks around
blocking fd I/O), all differentially gated, plus offline shape gates over
newly cached upstream Stackage 9.14 tarballs (``async``-2.2.5,
``optparse-applicative``-0.18.1.0/0.19.0.0, ``temporary``-1.3,
``zlib``-0.7.1.1 gzip fixtures, ``cborg``-0.2.10.0 float vectors,
``unix``-2.8.6.0 fd/signal suites).

- regression: the exact float refusal (``--cbor-decode-hex f93e00``
  was ``REFUSED cbor: unsupported simple value 0xf9`` before the
  binary-float bridge) now decodes to ``float(1.5)``; the pinned
  11-probe corpus plus the six Wave-5 probes plus the two real
  ``unix`` suites pass byte-identical on both real ``ghc`` legs
  (19/19 ``pass`` with a clean ``check`` gate); the canonical float
  goldens match this file's independent ``struct`` oracle
  byte-for-byte;
- positive (+): valid boundary and real-corpus inputs across the
  repaired path -- every half/single/double width edge encodes
  (``--cbor-encode-double``) and decodes (``--cbor-decode-hex``)
  byte-identically against the independent oracle, the exhaustive
  65536-pattern half roundtrip holds in the Java self-check, the
  pinned RFC/cborg vectors print on both real legs, the gzip framing
  facts match the independent Python ``zlib`` oracle, and cached
  upstream tarballs carry the expected ``exitcode-stdio-1.0`` shapes
  (tasty/QuickCheck/C-FFI suites stay offline behind their shape
  gates);
- negative (-): corrupt, missing, or adversarial inputs fail closed
  deterministically -- truncated half/single/double payloads and
  still-unsupported simple values (``f800``, ``f7``, ``ff``) are
  refused fail-closed (nonzero exit, one ``REFUSED`` line, zero
  crashes/hangs), absent sources are harness errors with no report, a
  malformed ``--extra-source`` spec is refused, timeouts bucket
  ``async-rts`` with ``timed_out``, genuine divergences still bucket
  ``output-diff`` with a non-empty reproducer, and corrupt reports are
  refused by ``check``.

Real-``ghc`` legs run only when ``ghc`` is on ``PATH`` (skipped
otherwise, never faked); cached-tarball legs skip when the Hackage
cache is absent; JVM legs skip when ``javac``/``java`` are absent. No
network, no remote hosts.
"""

from __future__ import annotations

import json
import math
import os
import shutil
import struct
import subprocess
import sys
import tarfile
import tempfile
import unittest
import zlib
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_w6_diff as driver

SRC = ROOT / "jvm/rts/src/ghcjvm/rts/StackageFfiShims.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StackageFfiShimsCheck.java"

GHC = shutil.which("ghc")
JAVAC = shutil.which("javac")
JAVA = shutil.which("java")

NEEDS_GHC = unittest.skipUnless(GHC is not None, "needs ghc on PATH")
NEEDS_JAVA = unittest.skipUnless(
    JAVAC is not None and JAVA is not None, "needs javac/java on PATH")

HACKAGE_CACHE = (
    Path(os.path.expanduser("~"))
    / ".cache" / "cabal" / "packages" / "hackage.haskell.org"
)

# Newly cached Wave-5 upstream tarballs (Stackage 9.14 shape). The
# unix fd/signal suites below also run live (boot base+unix only);
# every tasty/QuickCheck/test-framework/C-FFI suite stays offline
# behind its shape gate.
CACHED_WAVE5 = (
    ("async", "2.2.5"),
    ("optparse-applicative", "0.18.1.0"),
    ("optparse-applicative", "0.19.0.0"),
    ("temporary", "1.3"),
    ("zlib", "0.7.1.1"),
    ("cborg", "0.2.10.0"),
    ("unix", "2.8.6.0"),
)

# Real upstream suites that run live on both real legs (boot-library
# imports only, deterministic byte-identical output).
LIVE_UPSTREAM_WAVE5 = (
    ("unix", "2.8.6.0", "FdReadBuf001",
     "tests/FdReadBuf001.hs", "posix-unix"),
    ("unix", "2.8.6.0", "Signals002",
     "tests/Signals002.hs", "posix-unix"),
)


# -- independent CBOR float oracle (RFC 8949 section 5.4) --------------------

def _f64bits(v: float) -> int:
    """Bit pattern of a double (sign-distinct: -0.0 != 0.0)."""
    return struct.unpack(">Q", struct.pack(">d", v))[0]


def _canonical_float_bytes(v: float) -> bytes:
    """Independent canonical shortest-width float encoder (test oracle).

    Mirrors the documented bridge contract: NaN maps to ``f97e00``,
    then half when the half roundtrip is bit-identical, single when
    the float roundtrip is bit-identical, else double.
    """
    if math.isnan(v):
        return bytes.fromhex("f97e00")
    try:
        half = struct.pack(">e", v)
    except (OverflowError, struct.error):
        half = None
    if half is not None and _f64bits(struct.unpack(">e", half)[0]) == _f64bits(v):
        return b"\xf9" + half
    try:
        single = struct.pack(">f", v)
    except (OverflowError, struct.error):
        single = None
    if single is not None and _f64bits(
            struct.unpack(">f", single)[0]) == _f64bits(v):
        return b"\xfa" + single
    return b"\xfb" + struct.pack(">d", v)


def _decode_float_oracle(doc: bytes) -> float:
    """Independent all-widths float decoder (test oracle)."""
    if doc[:1] == b"\xf9" and len(doc) == 3:
        return struct.unpack(">e", doc[1:])[0]
    if doc[:1] == b"\xfa" and len(doc) == 5:
        return struct.unpack(">f", doc[1:])[0]
    if doc[:1] == b"\xfb" and len(doc) == 9:
        return struct.unpack(">d", doc[1:])[0]
    raise ValueError("not a definite-length float document: %r" % (doc,))


# (Python decimal spelling, canonical hex, Java ``describe()`` line,
# ``--cbor-encode-double`` CLI spelling): RFC 8949 Appendix A plus the
# cborg Tests.Reference.TestVectors float pins, with the describe
# strings observed from the built bridge. The Java self-check pins the
# same vectors; this table is the independent agreement leg.
FLOAT_BOUNDARIES = (
    ("0.0", "f90000", "float(0.0)", "0.0"),
    ("-0.0", "f98000", "float(-0.0)", "-0.0"),
    ("1.0", "f93c00", "float(1.0)", "1.0"),
    ("1.5", "f93e00", "float(1.5)", "1.5"),
    ("65504.0", "f97bff", "float(65504.0)", "65504.0"),
    ("100000.0", "fa47c35000", "float(100000.0)", "100000.0"),
    ("3.4028234663852886e38", "fa7f7fffff",
     "float(3.4028234663852886E38)", "3.4028234663852886e38"),
    ("1e300", "fb7e37e43c8800759c", "float(1.0E300)", "1e300"),
    ("5.960464477539063e-8", "f90001",
     "float(5.960464477539063E-8)", "5.960464477539063e-8"),
    ("6.103515625e-5", "f90400", "float(6.103515625E-5)",
     "6.103515625e-5"),
    ("-4.0", "f9c400", "float(-4.0)", "-4.0"),
    ("-4.1", "fbc010666666666666", "float(-4.1)", "-4.1"),
    ("1.1", "fb3ff199999999999a", "float(1.1)", "1.1"),
    ("inf", "f97c00", "float(Infinity)", "Infinity"),
    ("-inf", "f9fc00", "float(-Infinity)", "-Infinity"),
    ("nan", "f97e00", "float(NaN)", "NaN"),
)

# Exact regression reproducer from the diagnosed mismatch: before the
# binary-float bridge this decoded to REFUSED.
REPRODUCER_FLOAT_HEX = "f93e00"


# -- independent gzip oracle (RFC 1952 framing over C zlib) -------------------

# Pinned C zlib level-6 output: member 1 carries payload1 (86 bytes),
# member 2 carries payload2 (24 bytes); the split sits at byte 106.
GZIP_STREAM_HEX = (
    "1f8b08000000000000132b37d34dafca2cd0cdcd4f49cdd12d48acccc94f4c"
    "b13230343236313533b7b0b4b2b6b1b5b37770747276717573f7f0f4f2f6f1"
    "f5f30f080c0a0e090d0b8f888c8a8e898d8b4f484c4a4e494d4bcfc8cccace"
    "c9cdcb0700489c8cdb560000001f8b08000000000000132b4e4dcecf4bd1cd"
    "4dcd4d4a2dd23530343236313533b7b004008925b5ac18000000"
)
GZIP_MEMBER_SPLIT = 106
GZIP_PAYLOAD2 = b"second-member-0123456789"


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


def _tarball_member(package: str, version: str, suffix: str) -> bytes | None:
    """Raw bytes of the first tarball member ending with ``suffix``."""
    tarball = _cache_tarball(package, version)
    if tarball is None:
        return None
    with tarfile.open(tarball, "r:gz") as tf:
        for name in tf.getnames():
            if name.endswith(suffix):
                member = tf.extractfile(name)
                assert member is not None
                return member.read()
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
    """Stub ``ghc``: honors ``-o OUT`` (ignores ``-i``/``-X``), emits a runner."""
    return ("#!/bin/sh\nOUT=\"\"\n"
            "while [ $# -gt 0 ]; do\n"
            "  if [ \"$1\" = \"-o\" ]; then OUT=\"$2\"; shift 2; else shift; fi\n"
            "done\n"
            "[ -n \"$OUT\" ] || exit 2\n"
            + _pass_runner(runner_body))


def _failing_stub(message: str) -> str:
    """Stub compiler that fails closed with *message* on stderr."""
    return ("#!/bin/sh\necho %s >&2\nexit 1\n"
            % __import__("json").dumps(message))


PASS_BODY = ("echo 'wave5-stub-output line1'\n"
             "echo 'wave5-stub-output line2'\n")

DIVERGED_NATIVE_BODY = "echo 'expected-bytes'\n"
DIVERGED_TARGET_BODY = "echo 'other-bytes'\n"

SLEEP_BODY = "exec sleep 30\n"

WAVE5_SUITES: tuple[tuple[str, str, str, str, str], ...] = (
    ("W5CborFloat.hs", "w6-shim", "float", "c-ffi",
     "CBOR float model: canonical half/single/double widths, RFC goldens"),
    ("W5AsyncModel.hs", "w6-async", "model", "pure",
     "async model: MVar/STM/forkIO ordering over boot base+stm"),
    ("W5OptparseModel.hs", "w6-optparse", "model", "pure",
     "optparse model: long/short/flag/separator laws over base"),
    ("W5TemporaryModel.hs", "w6-temporary", "model", "posix-unix",
     "temporary model: hermetic temp-file lifecycle over base+directory"),
    ("W5GzipModel.hs", "w6-shim", "gzip", "c-ffi",
     "gzip model: RFC 1952 framing over a pinned C-gzip stream"),
    ("W5PosixFdSignal.hs", "w6-posix", "fdsignal", "posix-unix",
     "POSIX fd/signal model: open/read/write/close, pipe, signal sets"),
)

W5CBORFLOAT = r"""module Main (main) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Word (Word8, Word16, Word32, Word64)
import GHC.Float (castDoubleToWord64, castWord64ToDouble, castFloatToWord32,
  castWord32ToFloat, double2Float, float2Double)
import Numeric (showHex)

-- Canonical shortest-width CBOR float encoder over base only,
-- mirroring StackageFfiShims.encodeDouble: NaN as f97e00, then half
-- when the half roundtrip is bit-identical, single when the float
-- roundtrip is bit-identical, else double.

doubleToHalf :: Double -> Word16
doubleToHalf v =
  let bits = castDoubleToWord64 v
      sign = fromIntegral ((bits `shiftR` 63) `shiftL` 15) :: Word16
      e = fromIntegral ((bits `shiftR` 52) .&. 0x7FF) :: Int
      mant = bits .&. 0xFFFFFFFFFFFFF
      un = e - 1023
  in if e == 0x7FF
     then sign .|. 0x7C00 .|. (if mant == 0 then 0 else 0x0200)
     else if un > 15 then sign .|. 0x7C00
     else if un >= -14
     then let hexp = un + 15
              shifted = mant `shiftR` 42
              rest = mant .&. 0x3FFFFFFFFFF
              halfw = 1 `shiftL` 41 :: Word64
              (s2, h2) = if rest > halfw || (rest == halfw && shifted .&. 1 == 1)
                         then (shifted + 1, hexp) else (shifted, hexp)
          in if s2 == 0x400
             then if h2 + 1 == 31 then sign .|. 0x7C00
                  else sign .|. (fromIntegral (h2 + 1) `shiftL` 10)
             else sign .|. (fromIntegral h2 `shiftL` 10) .|. fromIntegral s2
     else if un < -24 then sign
     else let sig = mant .|. (1 `shiftL` 52)
              sh = 28 - un
              kept = sig `shiftR` sh
              rest = sig .&. ((1 `shiftL` sh) - 1)
              halfw = 1 `shiftL` (sh - 1) :: Word64
              k2 = if rest > halfw || (rest == halfw && kept .&. 1 == 1)
                   then kept + 1 else kept
          in if k2 == 0x400 then sign .|. 0x0400
             else sign .|. fromIntegral k2

halfToDouble :: Word16 -> Double
halfToDouble h =
  let s = fromIntegral ((h `shiftR` 15) .&. 1) :: Word64
      e = fromIntegral ((h `shiftR` 10) .&. 0x1F) :: Int
      m = fromIntegral (h .&. 0x3FF) :: Word64
  in castWord64ToDouble $ case e of
       0 | m == 0 -> s `shiftL` 63
       0 -> let (e', m') = norm (-14) m
            in (s `shiftL` 63) .|. (fromIntegral (e' + 1023) `shiftL` 52)
               .|. (m' `shiftL` 42)
       31 -> (s `shiftL` 63) .|. (0x7FF `shiftL` 52) .|. (m `shiftL` 42)
       _ -> (s `shiftL` 63) .|. (fromIntegral (e - 15 + 1023) `shiftL` 52)
              .|. (m `shiftL` 42)
  where
    norm e2 mm | mm .&. 0x400 /= 0 = (e2, mm .&. 0x3FF)
               | otherwise = norm (e2 - 1) ((mm `shiftL` 1) .&. 0x7FF)

beBytes :: Word64 -> Int -> [Word8]
beBytes w n = [fromIntegral ((w `shiftR` (8 * (n - 1 - i))) .&. 0xFF)
              | i <- [0 .. n - 1]]

encDouble :: Double -> [Word8]
encDouble v
  | isNaN v = [0xF9, 0x7E, 0x00]
  | castDoubleToWord64 (halfToDouble (doubleToHalf v))
      == castDoubleToWord64 v =
      let h = doubleToHalf v
      in [0xF9, fromIntegral (h `shiftR` 8), fromIntegral (h .&. 0xFF)]
  | castDoubleToWord64 (float2Double (double2Float v))
      == castDoubleToWord64 v =
      0xFA : beBytes (fromIntegral (castFloatToWord32 (double2Float v))) 4
  | otherwise = 0xFB : beBytes (castDoubleToWord64 v) 8

hexByte :: Word8 -> String
hexByte b = replicate (2 - length h) '0' ++ h
  where h = showHex b ""

hex :: [Word8] -> String
hex = concatMap hexByte

-- Minimal all-widths decoder (definite lengths only), mirroring
-- StackageFfiShims.CborValue for the float cases.
decDouble :: [Word8] -> Double
decDouble (0xF9 : hi : lo : []) =
  halfToDouble (fromIntegral hi `shiftL` 8 .|. fromIntegral lo)
decDouble (0xFA : b3 : b2 : b1 : b0 : []) =
  float2Double (castWord32ToFloat w)
  where w = fromIntegral b3 `shiftL` 24 .|. fromIntegral b2 `shiftL` 16
          .|. fromIntegral b1 `shiftL` 8 .|. fromIntegral b0 :: Word32
decDouble (0xFB : bs) | length bs == 8 =
  castWord64ToDouble (foldl (\a b -> a `shiftL` 8 .|. fromIntegral b) 0 bs)
decDouble _ = error "w6-float5: bad float document"

nan :: Double
nan = 0 / 0

pinf :: Double
pinf = 1 / 0

vectors :: [(String, Double, String)]
vectors =
  [ ("zero", 0.0, "f90000")
  , ("nzero", -0.0, "f98000")
  , ("one", 1.0, "f93c00")
  , ("onept5", 1.5, "f93e00")
  , ("maxhalf", 65504.0, "f97bff")
  , ("hundredk", 100000.0, "fa47c35000")
  , ("fltmax", 3.4028234663852886e38, "fa7f7fffff")
  , ("big", 1.0e300, "fb7e37e43c8800759c")
  , ("minsub", 5.960464477539063e-8, "f90001")
  , ("tiny", 0.00006103515625, "f90400")
  , ("nm4", -4.0, "f9c400")
  , ("nm4p1", -4.1, "fbc010666666666666")
  , ("onepone", 1.1, "fb3ff199999999999a")
  , ("pinf", pinf, "f97c00")
  , ("ninf", -pinf, "f9fc00")
  ]

main :: IO ()
main = do
  mapM_ (\(name, v, want) ->
    putStrLn ("w6-float5: " ++ name ++ "=" ++ hex (encDouble v)
              ++ " want=" ++ want)) vectors
  putStrLn ("w6-float5: tagged=" ++ hex (0xC1 : encDouble 1363896240.5)
            ++ " want=c1fb41d452d9ec200000")
  putStrLn ("w6-float5: nan=" ++ hex (encDouble nan) ++ " want=f97e00")
  let pinned = all (\(_, v, want) -> hex (encDouble v) == want) vectors
        && hex (0xC1 : encDouble 1363896240.5) == "c1fb41d452d9ec200000"
        && hex (encDouble nan) == "f97e00"
  putStrLn ("w6-float5: pinned=" ++ show pinned)
  putStrLn ("w6-float5: decode-1.5="
            ++ show (halfToDouble 0x3E00 == 1.5))
  putStrLn ("w6-float5: decode-n0="
            ++ show (castDoubleToWord64 (halfToDouble 0x8000)
                     == 0x8000000000000000))
  putStrLn ("w6-float5: decode-nan=" ++ show (isNaN (halfToDouble 0x7E00)))
  putStrLn ("w6-float5: wide-single-1.5="
            ++ show (decDouble [0xFA, 0x3F, 0xC0, 0x00, 0x00] == 1.5))
  putStrLn ("w6-float5: roundtrip-all="
            ++ show (all (\(_, v, _) ->
                isNaN v ||
                castDoubleToWord64 (decDouble (encDouble v))
                  == castDoubleToWord64 v)
              vectors))
"""


W5ASYNCMODEL = r"""module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO,
  readTVar, readTVarIO, writeTVar)
import Control.Monad (replicateM)
import Data.List (sort)

-- async-2.2.6 surface model (Control.Concurrent.Async: withAsync,
-- concurrently, race) over boot base+stm only. Every line is a fixed
-- expectation or an ordering/count fact -- no timings, no thread ids --
-- so both legs agree byte-identically.

workers :: Int
workers = 8

main :: IO ()
main = do
  -- concurrently-model: N workers bump one TVar; main joins all acks.
  tv <- newTVarIO (0 :: Int)
  done <- newEmptyMVar
  mapM_ (\i -> forkIO (do
    atomically (modifyTVar' tv (+ 1))
    putMVar done i)) [1 .. workers]
  acks <- replicateM workers (takeMVar done)
  total <- readTVarIO tv
  putStrLn ("w6-async5: total=" ++ show total)
  putStrLn ("w6-async5: acks-sorted=" ++ show (sort acks == [1 .. workers]))
  -- withAsync-model: fork two, wait for both, combine results.
  r1 <- newEmptyMVar
  r2 <- newEmptyMVar
  _ <- forkIO (putMVar r1 (sum [1 .. 100 :: Int]))
  _ <- forkIO (putMVar r2 (product [1 .. 10 :: Int]))
  a <- takeMVar r1
  b <- takeMVar r2
  putStrLn ("w6-async5: combined=" ++ show (a, b))
  -- race-model: both sides always complete; the winner is whichever
  -- MVar the main thread takes first, so only completion is pinned.
  w1 <- newEmptyMVar
  w2 <- newEmptyMVar
  _ <- forkIO (putMVar w1 "left")
  _ <- forkIO (putMVar w2 "right")
  first <- takeMVar w1
  second <- takeMVar w2
  putStrLn ("w6-async5: race-done="
            ++ show (sort [first, second] == ["left", "right"]))
  -- STM retry-model: a counter drained by two consumers sums exactly.
  chan <- newTVarIO ([1 .. 20] :: [Int])
  acc <- newTVarIO (0 :: Int)
  gate <- newEmptyMVar
  _ <- forkIO (drain chan acc >> putMVar gate ())
  _ <- forkIO (drain chan acc >> putMVar gate ())
  takeMVar gate
  takeMVar gate
  drained <- readTVarIO acc
  putStrLn ("w6-async5: drained=" ++ show drained)
  putStrLn "w6-async5: ok=True"

drain :: TVar [Int] -> TVar Int -> IO ()
drain chan acc = do
  mx <- atomically (do
    xs <- readTVar chan
    case xs of
      [] -> return Nothing
      (y : ys) -> do
        writeTVar chan ys
        modifyTVar' acc (+ y)
        return (Just y))
  case mx of
    Nothing -> return ()
    Just _ -> drain chan acc
"""


W5OPTPARSEMODEL = r"""module Main (main) where

import Data.Char (isDigit)
import Data.List (isPrefixOf)

-- optparse-applicative-0.19.0.0 surface model (long/short/flag,
-- --count INT, --output FILE, `--` separator, one required COMMAND
-- positional) over base only. Every line is a fixed expectation, so
-- both legs agree byte-identically.

data Opt = Opt
  { optVerbose :: Bool
  , optCount :: Int
  , optOut :: Maybe String
  , optCmd :: String
  , optArgs :: [String]
  } deriving (Eq, Show)

dflt :: Opt
dflt = Opt False 1 Nothing "" []

parseArgs :: [String] -> Either String Opt
parseArgs = go dflt False
  where
    go o _ [] =
      if null (optCmd o) then Left "missing COMMAND" else Right o
    go o True (a : rest)
      | null (optCmd o) = go (o { optCmd = a }) True rest
      | otherwise = go (o { optArgs = optArgs o ++ [a] }) True rest
    go o False ("--" : rest) = go o True rest
    go o False (a : rest)
      | a == "--verbose" || a == "-v" = go (o { optVerbose = True }) False rest
      | "--count=" `isPrefixOf` a =
          case readsInt (drop 8 a) of
            Just n -> go (o { optCount = n }) False rest
            Nothing -> Left ("bad --count: " ++ a)
      | a == "--count" || a == "-n" = case rest of
          (n : rest2) -> case readsInt n of
            Just k -> go (o { optCount = k }) False rest2
            Nothing -> Left ("bad --count: " ++ n)
          [] -> Left "missing --count value"
      | "--output=" `isPrefixOf` a =
          go (o { optOut = Just (drop 9 a) }) False rest
      | a == "--output" || a == "-o" = case rest of
          (f : rest2) -> go (o { optOut = Just f }) False rest2
          [] -> Left "missing --output value"
      | "--" `isPrefixOf` a = Left ("unknown option: " ++ a)
      | "-" `isPrefixOf` a && length a > 1 && a /= "-" =
          Left ("unknown option: " ++ a)
      | null (optCmd o) = go (o { optCmd = a }) False rest
      | otherwise = go (o { optArgs = optArgs o ++ [a] }) False rest

readsInt :: String -> Maybe Int
readsInt s = case reads s of
  [(n, "")] -> Just n
  _ -> Nothing

helpText :: String
helpText = unlines
  [ "w6-optparse5-demo COMMAND [--verbose] [--count N] [--output FILE]"
  , "  COMMAND        required positional"
  , "  --verbose, -v  enable verbose output"
  , "  --count N      repeat count (default 1)"
  ]

expect :: (Eq a, Show a) => String -> a -> a -> Bool
expect _ got want = got == want

main :: IO ()
main = do
  let ok1 = parseArgs ["build", "-v", "-n", "3"]
            == Right (Opt True 3 Nothing "build" [])
      ok2 = parseArgs ["--verbose", "--count=2", "run", "x", "y"]
            == Right (Opt True 2 Nothing "run" ["x", "y"])
      ok3 = parseArgs ["--", "--verbose"]
            == Right (Opt False 1 Nothing "--verbose" [])
      ok4 = parseArgs ["-o", "out.txt", "cmd"]
            == Right (Opt False 1 (Just "out.txt") "cmd" [])
      bad1 = parseArgs [] == Left "missing COMMAND"
      bad2 = parseArgs ["build", "--bogus"] == Left "unknown option: --bogus"
      bad3 = parseArgs ["build", "-n", "abc"] == Left "bad --count: abc"
      bad4 = parseArgs ["build", "-n"] == Left "missing --count value"
      bad5 = parseArgs ["-z"] == Left "unknown option: -z"
  putStrLn ("w6-optparse5: flags=" ++ show ok1)
  putStrLn ("w6-optparse5: equals-sign=" ++ show ok2)
  putStrLn ("w6-optparse5: separator=" ++ show ok3)
  putStrLn ("w6-optparse5: output-opt=" ++ show ok4)
  putStrLn ("w6-optparse5: missing-cmd=" ++ show bad1)
  putStrLn ("w6-optparse5: unknown-long=" ++ show bad2)
  putStrLn ("w6-optparse5: bad-int=" ++ show bad3)
  putStrLn ("w6-optparse5: missing-val=" ++ show bad4)
  putStrLn ("w6-optparse5: unknown-short=" ++ show bad5)
  putStrLn ("w6-optparse5: help=" ++ show (lines helpText
            == ["w6-optparse5-demo COMMAND [--verbose] [--count N] [--output FILE]"
               , "  COMMAND        required positional"
               , "  --verbose, -v  enable verbose output"
               , "  --count N      repeat count (default 1)"]))
  putStrLn ("w6-optparse5: model-ok="
            ++ show (and [ok1, ok2, ok3, ok4, bad1, bad2, bad3, bad4, bad5]
                   && all isDigit "0123456789"
                   && expect "x" (1 :: Int) 1))
"""


W5TEMPORARYMODEL = r"""module Main (main) where

import Control.Exception (IOException, try)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist,
  doesFileExist, listDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import System.IO (hClose, hPutStr, openTempFile)

-- temporary-1.3 surface model (openTempFile / withTempDirectory
-- lifecycle) over boot base+directory+filepath only, hermetic under a
-- relative fixture. Only booleans, sizes, and sorted names are
-- printed -- never absolute paths -- so both legs agree
-- byte-identically.

base :: FilePath
base = "w6temp5-fixture"

payload :: String
payload = "w6-temporary-model-0123456789"

main :: IO ()
main = do
  createDirectoryIfMissing True base
  (path, h) <- openTempFile base "w6temp5.txt"
  hPutStr h payload
  hClose h
  let name = reverse (takeWhile (/= '/') (reverse path))
  back <- readFile path
  putStrLn ("w6-temp5: roundtrip=" ++ show (back == payload))
  putStrLn ("w6-temp5: size=" ++ show (length back))
  names <- listDirectory base
  putStrLn ("w6-temp5: listed=" ++ show (name `elem` names))
  missing <- try (readFile (base </> "w6-no-such-file-xyz"))
    :: IO (Either IOException String)
  case missing of
    Left _ -> putStrLn "w6-temp5: missing=True"
    Right _ -> putStrLn "w6-temp5: missing=False"
  writeFile (base </> "second.txt") "second"
  names2 <- listDirectory base
  putStrLn ("w6-temp5: count=" ++ show (length names2))
  removeDirectoryRecursive base
  gone <- doesDirectoryExist base
  putStrLn ("w6-temp5: cleanup=" ++ show (not gone))
  goneFile <- doesFileExist path
  putStrLn ("w6-temp5: file-gone=" ++ show (not goneFile))
"""


W5GZIPMODEL = r"""module Main (main) where

import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (ord)
import Data.List (foldl')
import Data.Word (Word8, Word32)
import Numeric (showHex)

-- zlib-0.7.1.1 GZip surface model (RFC 1952 framing: magic/CM/FLG/
-- MTIME/XFL/OS header echo, CRC-32 + ISIZE trailers, concatenated
-- multi-member streams) over base only. The pinned 150-byte stream is
-- the exact C zlib level-6 output for the two payloads below (see the
-- Wave-5 triad Python oracle); every line is a fixed framing fact, so
-- both legs agree byte-identically.

crcStep :: Word32 -> Word32 -> Word32
crcStep crc byte = foldl' bit (crc `xor` byte) [1 .. 8 :: Int]
  where
    bit c _ = if c .&. 1 == 1 then (c `shiftR` 1) `xor` 0xEDB88320
              else c `shiftR` 1

crc32 :: [Word8] -> Word32
crc32 = complement . foldl' crcStep 0xFFFFFFFF . map fromIntegral
  where complement w = w `xor` 0xFFFFFFFF

hex8 :: Word32 -> String
hex8 w = replicate (8 - length h) '0' ++ h
  where h = showHex w ""

be8 :: [Word8] -> Word32
be8 [b3, b2, b1, b0] =
  fromIntegral b3 `shiftL` 24 .|. fromIntegral b2 `shiftL` 16
  .|. fromIntegral b1 `shiftL` 8 .|. fromIntegral b0
be8 _ = error "w6-gzip5: bad trailer"

le32 :: [Word8] -> Word32
le32 [b0, b1, b2, b3] = be8 [b3, b2, b1, b0]
le32 _ = error "w6-gzip5: bad trailer"

payload1 :: [Word8]
payload1 = map (fromIntegral . ord) "w6-gzip-model-payload:"
  ++ [fromIntegral n | n <- [48 .. 111]]

payload2 :: [Word8]
payload2 = map (fromIntegral . ord) "second-member-0123456789"

stream :: [Word8]
stream =
  [ 0x1f, 0x8b, 0x08, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x13
  , 0x2b, 0x37, 0xd3, 0x4d, 0xaf, 0xca, 0x2c, 0xd0, 0xcd, 0xcd
  , 0x4f, 0x49, 0xcd, 0xd1, 0x2d, 0x48, 0xac, 0xcc, 0xc9, 0x4f
  , 0x4c, 0xb1, 0x32, 0x30, 0x34, 0x32, 0x36, 0x31, 0x35, 0x33
  , 0xb7, 0xb0, 0xb4, 0xb2, 0xb6, 0xb1, 0xb5, 0xb3, 0x77, 0x70
  , 0x74, 0x72, 0x76, 0x71, 0x75, 0x73, 0xf7, 0xf0, 0xf4, 0xf2
  , 0xf6, 0xf1, 0xf5, 0xf3, 0x0f, 0x08, 0x0c, 0x0a, 0x0e, 0x09
  , 0x0d, 0x0b, 0x8f, 0x88, 0x8c, 0x8a, 0x8e, 0x89, 0x8d, 0x8b
  , 0x4f, 0x48, 0x4c, 0x4a, 0x4e, 0x49, 0x4d, 0x4b, 0xcf, 0xc8
  , 0xcc, 0xca, 0xce, 0xc9, 0xcd, 0xcb, 0x07, 0x00, 0x48, 0x9c
  , 0x8c, 0xdb, 0x56, 0x00, 0x00, 0x00, 0x1f, 0x8b, 0x08, 0x00
  , 0x00, 0x00, 0x00, 0x00, 0x00, 0x13, 0x2b, 0x4e, 0x4d, 0xce
  , 0xcf, 0x4b, 0xd1, 0xcd, 0x4d, 0xcd, 0x4d, 0x4a, 0x2d, 0xd2
  , 0x35, 0x30, 0x34, 0x32, 0x36, 0x31, 0x35, 0x33, 0xb7, 0xb0
  , 0x04, 0x00, 0x89, 0x25, 0xb5, 0xac, 0x18, 0x00, 0x00, 0x00
  ]

splitAt106 :: ([Word8], [Word8])
splitAt106 = splitAt 106 stream

memberFacts :: String -> [Word8] -> [Word8] -> Bool
memberFacts _ member payload =
  take 2 member == [0x1f, 0x8b]
  && member !! 2 == 0x08
  && member !! 3 == 0x00
  && drop 4 (take 8 member) == [0x00, 0x00, 0x00, 0x00]
  && le32 (take 4 (drop (length member - 8) member)) == crc32 payload
  && le32 (drop (length member - 4) member)
       == fromIntegral (length payload)

main :: IO ()
main = do
  let (m1, m2) = splitAt106
  putStrLn ("w6-gzip5: stream-len=" ++ show (length stream))
  putStrLn ("w6-gzip5: member1=" ++ show (memberFacts "m1" m1 payload1))
  putStrLn ("w6-gzip5: member2=" ++ show (memberFacts "m2" m2 payload2))
  putStrLn ("w6-gzip5: multimember=" ++ show (take 2 m2 == [0x1f, 0x8b]))
  putStrLn ("w6-gzip5: crc1=" ++ hex8 (crc32 payload1))
  putStrLn ("w6-gzip5: crc2=" ++ hex8 (crc32 payload2))
  putStrLn ("w6-gzip5: crc-check=" ++ show (crc32 (map (fromIntegral . ord)
    "123456789") == 0xCBF43926))
  putStrLn ("w6-gzip5: isize1=" ++ show (length payload1))
  putStrLn ("w6-gzip5: pinned=" ++ show
    (length stream == 150 && length m1 == 106 && length m2 == 44
     && memberFacts "m1" m1 payload1 && memberFacts "m2" m2 payload2
     && crc32 payload1 == 0xDB8C9C48 && length payload1 == 86))
"""


W5POSIXFDSIGNAL = r"""module Main (main) where

import Control.Exception (IOException, try)
import qualified Data.ByteString.Char8 as BSC
import System.Posix.IO (closeFd, createPipe, defaultFileFlags, openFd,
  OpenMode(..))
import System.Posix.IO.ByteString (fdRead, fdWrite)
import System.Posix.Signals (addSignal, emptySignalSet, inSignalSet,
  sigKILL, sigTERM, sigUSR1)
import System.Posix.Types (Fd)

-- unix-2.8.6.0 fd/signal surface model (System.Posix.IO open/close +
-- createPipe, System.Posix.IO.ByteString read/write,
-- System.Posix.Signals set algebra) over boot base+unix+bytestring
-- only. Only booleans, sizes, and orderings are printed -- never fds,
-- pids, or paths -- so both legs agree byte-identically.

payload :: BSC.ByteString
payload = BSC.pack "w6-fdsignal-payload-0123456789"

main :: IO ()
main = do
  -- open/write/close then open/read/close roundtrip.
  writeFile "w6fd5-fixture.txt" ""
  fdw <- openFd "w6fd5-fixture.txt" WriteOnly defaultFileFlags
  nw <- fdWrite fdw payload
  closeFd fdw
  fdr <- openFd "w6fd5-fixture.txt" ReadOnly defaultFileFlags
  back <- fdRead fdr 1024
  closeFd fdr
  putStrLn ("w6-fd5: written=" ++ show nw)
  putStrLn ("w6-fd5: roundtrip=" ++ show (back == payload))
  -- closed-fd reads fail closed with an IOException.
  closed <- try (fdRead fdr 8) :: IO (Either IOException BSC.ByteString)
  case closed of
    Left _ -> putStrLn "w6-fd5: closed-read=True"
    Right _ -> putStrLn "w6-fd5: closed-read=False"
  -- missing-file open fails closed with an IOException.
  missing <- try (openFd "w6fd5-no-such-file-xyz" ReadOnly defaultFileFlags)
    :: IO (Either IOException Fd)
  case missing of
    Left _ -> putStrLn "w6-fd5: missing=True"
    Right _ -> putStrLn "w6-fd5: missing=False"
  -- pipe roundtrip: write end closed before the read end drains.
  (rd, wr) <- createPipe
  _ <- fdWrite wr payload
  closeFd wr
  piped <- fdRead rd 1024
  closeFd rd
  putStrLn ("w6-fd5: pipe=" ++ show (piped == payload))
  -- signal-set algebra over known signals (no delivery attempted).
  let set = sigTERM `addSignal` emptySignalSet
  putStrLn ("w6-fd5: sigmember=" ++ show (sigTERM `inSignalSet` set))
  putStrLn ("w6-fd5: signotmember=" ++ show (not (sigKILL `inSignalSet` set)))
  putStrLn ("w6-fd5: sigdistinct=" ++ show (sigTERM /= sigKILL))
  putStrLn ("w6-fd5: sigusr=" ++ show (sigUSR1 `inSignalSet`
    (sigUSR1 `addSignal` set)))
  putStrLn ("w6-fd5: writelen=" ++ show
    (nw == fromIntegral (BSC.length payload)))
  putStrLn "w6-fd5: ok=True"
"""


def _probe_sources() -> dict[str, str]:
    """Map probe file name to its pinned ``.hs`` bytes."""
    return {
        "W5CborFloat.hs": W5CBORFLOAT,
        "W5AsyncModel.hs": W5ASYNCMODEL,
        "W5OptparseModel.hs": W5OPTPARSEMODEL,
        "W5TemporaryModel.hs": W5TEMPORARYMODEL,
        "W5GzipModel.hs": W5GZIPMODEL,
        "W5PosixFdSignal.hs": W5POSIXFDSIGNAL,
    }



def _stage_wave5(stage: Path) -> dict[str, str]:
    """Write the six Wave-5 probes; return filename -> sha256 digests."""
    stage.mkdir(parents=True, exist_ok=True)
    sources = _probe_sources()
    digests: dict[str, str] = {}
    for filename, package, suite, profile, _desc in WAVE5_SUITES:
        text = sources[filename]
        (stage / filename).write_text(text, encoding="utf-8")
        digests[filename] = driver.sha256_text(text)
    return digests


def _run_suite(package: str, suite: str, source: Path, native: str,
               target: str, work: Path, rep: Path,
               profile: str = "pure", origin: str = "probe",
               seed: str = "42", timeout: int = 120,
               compile_timeout: int = 300) -> tuple[dict, int]:
    """Run one suite through the driver; return its report and exit code."""
    return driver.run_suite(
        package, suite, source, native, target, work, rep, seed,
        timeout, compile_timeout, profile=profile, origin=origin)


class Wave5CorpusShape(unittest.TestCase):
    """The Wave-5 slice stages six suites with schema-clean metadata."""

    def test_six_suites_with_known_profiles(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            digests = _stage_wave5(Path(tmp))
            self.assertEqual(len(digests), 6)
            profiles = {entry[3] for entry in WAVE5_SUITES}
            self.assertEqual(profiles, {"pure", "c-ffi", "posix-unix"})
            self.assertEqual(driver.SUITE_TYPE, "exitcode-stdio-1.0")
            for _filename, package, suite, profile, desc in WAVE5_SUITES:
                self.assertTrue(package.startswith("w6-"))
                self.assertTrue(suite)
                self.assertTrue(desc)
                self.assertIn(profile, {"pure", "c-ffi", "posix-unix"})

    def test_staged_bytes_match_requested_source(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp)
            digests = _stage_wave5(stage)
            for filename, digest in digests.items():
                raw = (stage / filename).read_text(encoding="utf-8")
                self.assertEqual(driver.sha256_text(raw), digest)


@NEEDS_JAVA
class Regression(unittest.TestCase):
    """Regression: the exact float refusal now decodes; 19/19 pass live."""

    @classmethod
    def setUpClass(cls) -> None:
        assert JAVAC is not None and JAVA is not None
        cls._tmp = tempfile.TemporaryDirectory(prefix="w6-wave5-")
        cls.workdir = Path(cls._tmp.name)
        cls.classes = cls.workdir / "classes"
        cls.classes.mkdir()
        build = subprocess.run(
            [JAVAC, "--release", "25", "-Xlint:all", "-Werror",
             "-d", str(cls.classes), str(SRC), str(CHECK)],
            capture_output=True, text=True, timeout=300)
        assert build.returncode == 0, build.stderr
        run = subprocess.run(
            [JAVA, "--enable-native-access=ALL-UNNAMED",
             "-cp", str(cls.classes),
             "ghcjvm.rts.StackageFfiShimsCheck"],
            capture_output=True, text=True, timeout=300)
        cls.selfcheck = run
        cls.goldens: dict[str, str] = {}
        for line in run.stdout.splitlines():
            if line.startswith("CBOR_GOLDEN") and "=" in line:
                key, _, value = line.partition("=")
                cls.goldens[key.strip()] = value.strip()

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _java(self, *args: str) -> subprocess.CompletedProcess[str]:
        assert JAVA is not None
        return subprocess.run(
            [JAVA, "--enable-native-access=ALL-UNNAMED",
             "-cp", str(self.classes),
             "ghcjvm.rts.StackageFfiShimsCheck", *args],
            capture_output=True, text=True, timeout=120)

    def test_regression_selfcheck_passes(self) -> None:
        self.assertEqual(self.selfcheck.returncode, 0,
                         self.selfcheck.stderr[-2000:])
        self.assertIn("SHIMSCHECK PASS", self.selfcheck.stdout)

    def test_regression_exact_float_refusal_now_decodes(self) -> None:
        """The exact failing-first reproducer: ``f93e00`` was REFUSED."""
        probe = self._java("--cbor-decode-hex", REPRODUCER_FLOAT_HEX)
        self.assertEqual(probe.returncode, 0, probe.stdout)
        self.assertEqual(probe.stdout.strip(), "float(1.5)")

    def test_regression_canonical_goldens_match_oracle(self) -> None:
        """Every emitted float golden matches the independent oracle.

        The self-check emits the ``float(...)`` describe spelling as
        the golden key, so the lookup uses the observed ``describe``
        text rather than the Python decimal spelling.
        """
        rows = {decimal: (want_hex, describe)
                for decimal, want_hex, describe, _cli in FLOAT_BOUNDARIES}
        for decimal in ("0.0", "1.5", "100000.0", "1.1", "inf", "-inf",
                        "nan"):
            want_hex, describe = rows[decimal]
            key = "CBOR_GOLDEN " + describe
            self.assertIn(key, self.goldens, key)
            self.assertEqual(bytes.fromhex(self.goldens[key]),
                             bytes.fromhex(want_hex), key)
            value = float(decimal)
            self.assertEqual(bytes.fromhex(self.goldens[key]),
                             _canonical_float_bytes(value), key)

    @NEEDS_GHC
    def test_regression_nineteen_of_nineteen_pass_on_real_ghc(self) -> None:
        """Real-corpus regression: the pinned 11-probe corpus plus the
        six Wave-5 probes plus the two real ``unix`` suites pass
        byte-identical on both real legs with a clean ``check`` gate
        (19/19 ``pass``)."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            manifest = driver.emit_probes(probe_dir)
            self.assertEqual(len(manifest["suites"]), 11)
            stage = Path(tmp) / "wave5"
            digests = _stage_wave5(stage)
            extras = [(package, suite, str(stage / filename), profile)
                      for filename, package, suite, profile, _desc
                      in WAVE5_SUITES]
            for package, version, suite, rel, profile in LIVE_UPSTREAM_WAVE5:
                tarball = _cache_tarball(package, version)
                self.assertIsNotNone(tarball, package)
                assert tarball is not None
                with tarfile.open(tarball, "r:gz") as tf:
                    tf.extractall(Path(tmp) / "src")
                src = (Path(tmp) / "src" / ("%s-%s" % (
                    package, version)) / rel)
                self.assertTrue(src.is_file(), str(src))
                staged = stage / ("%s-%s.hs" % (package, suite))
                staged.write_bytes(src.read_bytes())
                digests[staged.name] = driver.sha256_file(staged)
                extras.append((package, suite, str(staged), profile))
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            # FdReadBuf001 forks a writer thread around blocking fd
            # I/O, which deadlocks the single-threaded RTS; upstream
            # builds its tests threaded, so the whole wave compiles
            # with -threaded on both legs (probes are unaffected).
            wave, code = driver.run_wave(
                probe_dir, work, rep, GHC, GHC, "42", 120, 300,
                extra_sources=extras, ghc_opts=("-threaded",))
            self.assertEqual(code, 0, wave)
            self.assertEqual(wave["counts"], {"pass": 19}, wave)
            self.assertEqual(driver.check_report_dir(rep), [])
            self.assertEqual(
                driver.main(["--native-ghc", GHC, "--target-ghc", GHC,
                             "check", "--report-dir", str(rep)]), 0)
            for filename, package, suite, _profile, _desc in WAVE5_SUITES:
                key = "%s:%s" % (package, suite)
                self.assertIn(key, wave["suites"], wave["suites"])
                doc = driver.parse_suite_report(
                    driver.suite_report_path(rep, package, suite))
                self.assertEqual(doc["classification"], "pass", key)
                self.assertEqual(doc["source_sha256"], digests[filename],
                                 key)


@NEEDS_JAVA
class PositiveJvm(unittest.TestCase):
    """Positive (+): float widths agree with the independent oracle."""

    @classmethod
    def setUpClass(cls) -> None:
        assert JAVAC is not None and JAVA is not None
        cls._tmp = tempfile.TemporaryDirectory(prefix="w6-wave5-pos-")
        cls.classes = Path(cls._tmp.name) / "classes"
        cls.classes.mkdir()
        build = subprocess.run(
            [JAVAC, "--release", "25", "-Xlint:all", "-Werror",
             "-d", str(cls.classes), str(SRC), str(CHECK)],
            capture_output=True, text=True, timeout=300)
        assert build.returncode == 0, build.stderr

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _java(self, *args: str) -> subprocess.CompletedProcess[str]:
        assert JAVA is not None
        return subprocess.run(
            [JAVA, "--enable-native-access=ALL-UNNAMED",
             "-cp", str(self.classes),
             "ghcjvm.rts.StackageFfiShimsCheck", *args],
            capture_output=True, text=True, timeout=120)

    def test_positive_float_widths_encode_against_oracle(self) -> None:
        """Every boundary float encodes to the oracle bytes via the CLI."""
        for decimal, _want_hex, _describe, cli in FLOAT_BOUNDARIES:
            probe = self._java("--cbor-encode-double", cli)
            self.assertEqual(probe.returncode, 0, decimal)
            value = float(decimal)
            self.assertEqual(bytes.fromhex(probe.stdout.strip()),
                             _canonical_float_bytes(value), decimal)

    def test_positive_float_widths_decode_in_oracle(self) -> None:
        """Every canonical golden decodes to its value in the oracle."""
        for decimal, want_hex, describe, _cli in FLOAT_BOUNDARIES:
            probe = self._java("--cbor-decode-hex", want_hex)
            self.assertEqual(probe.returncode, 0, want_hex)
            value = float(decimal)
            if math.isnan(value):
                self.assertEqual(probe.stdout.strip(), describe, want_hex)
                continue
            self.assertEqual(
                _f64bits(_decode_float_oracle(bytes.fromhex(want_hex))),
                _f64bits(value), want_hex)
            self.assertEqual(probe.stdout.strip(), describe, want_hex)


@NEEDS_GHC
class PositiveLive(unittest.TestCase):
    """Positive (+): live legs print the pinned float/gzip/fd facts."""

    def _compile_run(self, filename: str) -> str:
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp) / "stage"
            digests = _stage_wave5(stage)
            self.assertIn(filename, digests)
            out = Path(tmp) / "probe"
            cc = driver.compile_leg(
                GHC, stage / filename, out, 300)
            self.assertTrue(cc["ok"], cc["stderr"])
            leg = driver.run_leg(out, "42", Path(tmp) / "run", 120)
            self.assertEqual(leg["rc"], 0, leg["stderr"])
            return leg["stdout"]

    def test_positive_live_float_probe_pins_goldens(self) -> None:
        """The float model prints the RFC/cborg goldens on a real leg."""
        stdout = self._compile_run("W5CborFloat.hs")
        self.assertIn("w6-float5: pinned=True", stdout)
        self.assertIn("w6-float5: roundtrip-all=True", stdout)
        self.assertIn("w6-float5: onept5=f93e00 want=f93e00", stdout)
        self.assertIn("w6-float5: nan=f97e00 want=f97e00", stdout)
        self.assertIn("w6-float5: wide-single-1.5=True", stdout)

    def test_positive_live_gzip_probe_matches_zlib_oracle(self) -> None:
        """The gzip model agrees with the independent C-zlib oracle."""
        stdout = self._compile_run("W5GzipModel.hs")
        self.assertIn("w6-gzip5: pinned=True", stdout)
        stream = bytes.fromhex(GZIP_STREAM_HEX)
        self.assertEqual(len(stream), 150)
        member1, member2 = (stream[:GZIP_MEMBER_SPLIT],
                            stream[GZIP_MEMBER_SPLIT:])
        self.assertEqual(member1[:2], b"\x1f\x8b")
        self.assertEqual(member2[:2], b"\x1f\x8b")
        dec = zlib.decompressobj(31)
        out1 = dec.decompress(stream)
        out2 = zlib.decompress(dec.unused_data, wbits=31)
        self.assertEqual(len(out1), 86)
        self.assertEqual(out2, GZIP_PAYLOAD2)
        self.assertEqual(zlib.crc32(out1) & 0xFFFFFFFF, 0xDB8C9C48)
        self.assertIn("w6-gzip5: crc1=db8c9c48", stdout)

    def test_positive_live_fd_probe_pins_posix_facts(self) -> None:
        """The fd/signal model prints its POSIX facts on a real leg."""
        stdout = self._compile_run("W5PosixFdSignal.hs")
        for line in ("w6-fd5: roundtrip=True", "w6-fd5: closed-read=True",
                     "w6-fd5: missing=True", "w6-fd5: pipe=True",
                     "w6-fd5: sigmember=True", "w6-fd5: ok=True"):
            self.assertIn(line, stdout)


class CachedUpstreamShape(unittest.TestCase):
    """Offline shape gates over the real cached Stackage 9.14 tarballs."""

    def test_wave5_tarballs_are_cached(self) -> None:
        missing = ["%s-%s" % (package, version)
                   for package, version in CACHED_WAVE5
                   if _cache_tarball(package, version) is None]
        if missing:
            self.skipTest("needs offline Hackage cache: %s"
                          % ", ".join(missing))

    def test_cached_async_suite_shape(self) -> None:
        """``async``-2.2.5 ships the threaded ``exitcode-stdio-1.0`` suite."""
        text = _cabal_text("async", "2.2.5")
        if text is None:
            self.skipTest("needs async-2.2.5 in the offline Hackage cache")
            return
        self.assertIn("test-suite test-async", text)
        self.assertIn("type:       exitcode-stdio-1.0", text)
        self.assertIn("-threaded", text)
        self.assertIn("Control.Concurrent.Async", text)

    def test_cached_optparse_suites_shape(self) -> None:
        """``optparse-applicative`` suites are ``exitcode-stdio-1.0``."""
        for version in ("0.18.1.0", "0.19.0.0"):
            text = _cabal_text("optparse-applicative", version)
            if text is None:
                self.skipTest("needs optparse-applicative-%s in the cache"
                              % version)
                return
            self.assertIn("test-suite tests", text)
            self.assertIn("type:                exitcode-stdio-1.0", text)

    def test_cached_temporary_suite_shape(self) -> None:
        """``temporary``-1.3 ships the ``exitcode-stdio-1.0`` test suite."""
        text = _cabal_text("temporary", "1.3")
        if text is None:
            self.skipTest("needs temporary-1.3 in the offline Hackage cache")
            return
        self.assertIn("test-suite test", text)
        self.assertIn("type:", text)
        self.assertIn("exitcode-stdio-1.0", text)

    def test_cached_zlib_suite_and_gzip_fixtures(self) -> None:
        """``zlib``-0.7.1.1 links libz and ships gzip roundtrip fixtures."""
        text = _cabal_text("zlib", "0.7.1.1")
        if text is None:
            self.skipTest("needs zlib-0.7.1.1 in the offline Hackage cache")
            return
        self.assertIn("test-suite tests", text)
        self.assertIn("type: exitcode-stdio-1.0", text)
        self.assertIn("extra-libraries", text)
        tarball = _cache_tarball("zlib", "0.7.1.1")
        assert tarball is not None
        with tarfile.open(tarball, "r:gz") as tf:
            names = tf.getnames()
        for fixture in ("test/data/hello.gz", "test/data/bad-crc.gz",
                        "test/data/two-files.gz",
                        "test/data/custom-dict.zlib"):
            self.assertIn("zlib-0.7.1.1/%s" % fixture, names, fixture)

    def test_cached_cborg_float_vectors_present(self) -> None:
        """``cborg`` reference vectors pin the half/single/double floats."""
        vectors = _tarball_member(
            "cborg", "0.2.10.0",
            "tests/Tests/Reference/TestVectors.hs")
        if vectors is None:
            self.skipTest("needs cborg-0.2.10.0 in the offline Hackage cache")
            return
        text = vectors.decode("utf-8")
        for pin in ("0xf9, 0x00, 0x00", "0xf9, 0x3e, 0x00",
                    "0xfa, 0x47, 0xc3, 0x50, 0x00",
                    "0xfb, 0x3f, 0xf1, 0x99, 0x99, 0x99, 0x99, 0x99, 0x9a",
                    "0xf9, 0x7e, 0x00"):
            self.assertIn(pin, text, pin)

    def test_cached_unix_fd_signal_suites_shape(self) -> None:
        """``unix``-2.8.6.0 ships live-capable fd/signal suites."""
        text = _cabal_text("unix", "2.8.6.0")
        if text is None:
            self.skipTest("needs unix-2.8.6.0 in the offline Hackage cache")
            return
        self.assertIn("FdReadBuf001.hs", text)
        self.assertIn("Signals002.hs", text)
        self.assertIn("type: exitcode-stdio-1.0", text)


class Negative(unittest.TestCase):
    """Negative (-): corrupt, missing, or adversarial inputs fail closed."""

    @NEEDS_JAVA
    def test_negative_truncated_floats_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "classes"
            out.mkdir()
            build = subprocess.run(
                [JAVAC, "--release", "25", "-Xlint:all", "-Werror",
                 "-d", str(out), str(SRC), str(CHECK)],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(build.returncode, 0, build.stderr[-2000:])
            for label, payload in (("half", "f93e"), ("single", "fa47c350"),
                                   ("double", "fb3ff19999999999")):
                probe = subprocess.run(
                    [JAVA, "--enable-native-access=ALL-UNNAMED",
                     "-cp", str(out),
                     "ghcjvm.rts.StackageFfiShimsCheck",
                     "--cbor-decode-hex", payload],
                    capture_output=True, text=True, timeout=120)
                self.assertNotEqual(probe.returncode, 0, label)
                self.assertIn("REFUSED", probe.stdout, label)

    @NEEDS_JAVA
    def test_negative_unsupported_simples_still_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "classes"
            out.mkdir()
            build = subprocess.run(
                [JAVAC, "--release", "25", "-Xlint:all", "-Werror",
                 "-d", str(out), str(SRC), str(CHECK)],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(build.returncode, 0, build.stderr[-2000:])
            for label, payload in (("simple0", "f800"),
                                   ("undefined", "f7"), ("break", "ff")):
                probe = subprocess.run(
                    [JAVA, "--enable-native-access=ALL-UNNAMED",
                     "-cp", str(out),
                     "ghcjvm.rts.StackageFfiShimsCheck",
                     "--cbor-decode-hex", payload],
                    capture_output=True, text=True, timeout=120)
                self.assertNotEqual(probe.returncode, 0, label)
                self.assertIn("REFUSED", probe.stdout, label)

    def test_missing_source_is_harness_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(FileNotFoundError):
                driver.run_suite(
                    "w6-shim", "float", Path(tmp) / "NoSuch.hs",
                    "ghc", "ghc", Path(tmp) / "work",
                    Path(tmp) / "rep", "42", 60, 60)

    def test_malformed_extra_source_refused(self) -> None:
        with self.assertRaises(ValueError):
            driver.parse_extra_source("no-colons-here")

    def test_timeout_buckets_async_rts(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(PASS_BODY))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(SLEEP_BODY))
            doc, code = _run_suite(
                "p", "s", src, native, target,
                Path(tmp) / "work", Path(tmp) / "rep", timeout=5)
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "async-rts")
            self.assertTrue(doc["timed_out"])
            self.assertTrue(doc["reproducer"])

    def test_stdout_divergence_buckets_output_diff(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(DIVERGED_NATIVE_BODY))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(DIVERGED_TARGET_BODY))
            rep = Path(tmp) / "rep"
            doc, code = _run_suite(
                "p", "s", src, native, target,
                Path(tmp) / "work", rep)
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "output-diff")
            self.assertTrue(doc["reproducer"])
            path = next(rep.glob("*.suite.json"))
            saved = json.loads(path.read_text(encoding="utf-8"))
            saved["reproducer"] = ""
            path.write_text(json.dumps(saved), encoding="utf-8")
            problems = driver.check_report_dir(rep)
            self.assertTrue(any(p.startswith("missing:reproducer:")
                                for p in problems))

    def test_corrupt_reports_are_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp) / "rep"
            rep.mkdir()
            (rep / "w6-shim-float.suite.json").write_text(
                '{"package": "w6-shim"}', encoding="utf-8")
            problems = driver.check_report_dir(rep)
            self.assertTrue(problems)


if __name__ == "__main__":
    unittest.main()
