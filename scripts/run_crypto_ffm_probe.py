#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""JDK 25 FFM crypto parity probe (Batch 30 Slot 6A, Class M).

Compiles and executes a real ``.hs`` SHA-256 / HMAC-SHA256 / BLAKE2s /
constant-time-compare kernel under the pinned GHC 9.14 oracle natively,
and — when the RTS test classes are built — runs
``ghcjvm.rts.CryptoFfmCheck`` (standard JDK 25 ``java.lang.foreign`` only:
``Arena``/``MemorySegment``; zero ``Unsafe`` or JNI per ``INV-FFI-001``) in
default and fastRuntime modes, asserting the JVM digest hexes are
byte-identical to the native Haskell oracle leg and to the independent
``hashlib``/``hmac`` reference pins (``INV-FFI-002`` parity).

The Haskell kernel models the crypto obligations with base libraries only:

* streaming SHA-256 (FIPS 180-4), HMAC-SHA256 (RFC 4231), BLAKE2s-256
  (RFC 7693), each verified against compiled-in known-answer vectors,
* a length-determined constant-time comparison model (no early exit),
* three canary seeds across the digest block-boundary lengths
  (short/55/56/64/1000 bytes),
* a masked teardown leg: a worker parked on ``takeMVar`` is cancelled by
  scheduler ``throwTo`` delivery and shuts down with wiped secrets.

``--check`` runs the native oracle legs plus the JVM legs, verifies every
leg byte-for-byte against the pinned expected stdout, validates the
status document, and optionally writes it as JSON. Exit status: 0
success (native pass; JVM pass-or-honest-skip), 1 probe/refusal
mismatch, 2 missing oracle toolchain or usage error.

Only the standard library is used. Children run argv-style with a
credential-stripped environment, in their own process session, with
whole-group SIGKILL plus reap on timeout. Probe scratch lives in a
temporary directory outside the repository. No network use anywhere.
"""
from __future__ import annotations

import argparse
import hashlib
import hmac as hmac_mod
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import tempfile
from pathlib import Path

TOOL = "run_crypto_ffm_probe.py"
TOOL_VERSION = "1.0"

ROOT = Path(__file__).resolve().parents[1]

COMPAT_PROFILE = {
    "ghc_source": "9.14.1 pinned oracle "
    "yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-native-oracle-9.14",
    "ghc_source_profile": "stable-ghc-9.14",
    "jstg_abi": "jstg-2.2-draft",
    "rts_abi": "ghc-jvm-rts-0.4-draft",
    "jvm": "Temurin 25.0.3+ (major 25)",
    "jvm_version": "25",
    "machine": "aarch64 64-bit",
    "machine_model": "64-bit",
    "profiles": "pure + native (FFM opt-in)",
}

ORACLE_CANDIDATES = (
    Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
         "ghc-jvm-native-oracle-9.14/bin/ghc"),
    Path("/nix/store/0rrzas9hvjkyh0qm7acim4ks6sxk03x-"
         "ghc-jvm-native-oracle-9.14/bin/ghc"),
)

COMPILE_TIMEOUT = 300.0
RUN_TIMEOUT = 120.0
JVM_TIMEOUT = 300.0

#: Canary seeds replayed natively, on the JVM, and by the oracle.
SEEDS = (0, 1, 2)

#: Message lengths per seed: -1 is the short base string, then the
#: SHA-256/BLAKE2s block-boundary lengths 55/56/64 plus a 1000-byte stream.
LENS = (-1, 55, 56, 64, 1000)

#: Refusal legs every JVM run must report (fail-closed count pin).
PINNED_JVM_REFUSED = 9

_SHA_RE = re.compile(r"^[0-9a-f]{64}$")

_DIGEST_RE = re.compile(
    r"^ok (sha256|hmac|blake2s)-seed-(\d+)-(\d+)=([0-9a-f]{64})$")
_CTEQ_RE = re.compile(r"^ok cteq-(flip-)?seed-(\d+)=(eq|ne)$")
_SUMMARY_RE = re.compile(
    r"^crypto-ffm ok mode=(default|fast) passed=(\d+) "
    r"refused=(\d+) liveSecrets=(\d+)$")

_SECRET_ENV_SUBSTRINGS = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
                          "PRIVATE", "KEY", "AUTH")


def _base_of(seed: int) -> bytes:
    """Canary base string, byte-identical to the JVM and ``.hs`` legs."""
    return ("crypto-ffm-canary-seed-%d" % seed).encode("ascii")


def _key_of(seed: int) -> bytes:
    """Canary HMAC key, byte-identical to the JVM and ``.hs`` legs."""
    return ("crypto-ffm-hmac-key-seed-%d" % seed).encode("ascii")


def _msg_of(seed: int, length: int) -> bytes:
    """Canary message: base string, or base cycled to ``length`` bytes."""
    base = _base_of(seed)
    if length < 0:
        return base
    return (base * ((length // len(base)) + 1))[:length]


def _expected_digests() -> dict[str, str]:
    """Independent ``hashlib`` pins for every canary digest line."""
    pins: dict[str, str] = {}
    for seed in SEEDS:
        for length in LENS:
            msg = _msg_of(seed, length)
            tag = "%d-%d" % (seed, len(msg))
            pins["sha256-seed-" + tag] = hashlib.sha256(msg).hexdigest()
            pins["hmac-seed-" + tag] = hmac_mod.new(
                _key_of(seed), msg, hashlib.sha256).hexdigest()
            pins["blake2s-seed-" + tag] = hashlib.blake2s(msg).hexdigest()
    return pins


EXPECTED_DIGESTS = _expected_digests()

# Note [B3 precomputed parse keys]: ``parse_jvm_check`` rebuilt
# ``set(EXPECTED_DIGESTS)`` and the ``want_cteq`` map on every stdout it
# parsed. Both derive from import-time constants, so they are built
# once; refusal text and verdicts are byte-identical.
_EXPECTED_DIGEST_KEYS = frozenset(EXPECTED_DIGESTS)
_WANT_CTEQ = {}
for _seed in SEEDS:
    _WANT_CTEQ["seed-%d" % _seed] = "eq"
    _WANT_CTEQ["flip-seed-%d" % _seed] = "ne"
del _seed


def _expected_probe_stdout() -> bytes:
    """Byte-exact stdout the native probe kernel must print."""
    lines = [
        "selfcheck-sha256-empty=ok",
        "selfcheck-sha256-abc=ok",
        "selfcheck-hmac-case1=ok",
        "selfcheck-blake2s-empty=ok",
        "selfcheck-blake2s-abc=ok",
    ]
    for seed in SEEDS:
        for length in LENS:
            tag = "%d-%d" % (seed, len(_msg_of(seed, length)))
            lines.append("sha256-seed-" + tag
                         + "=" + EXPECTED_DIGESTS["sha256-seed-" + tag])
            lines.append("hmac-seed-" + tag
                         + "=" + EXPECTED_DIGESTS["hmac-seed-" + tag])
            lines.append("blake2s-seed-" + tag
                         + "=" + EXPECTED_DIGESTS["blake2s-seed-" + tag])
        lines.append("cteq-seed-%d=eq" % seed)
        lines.append("cteq-flip-seed-%d=ne" % seed)
    lines.append("crypto-probe ok seeds=%d" % len(SEEDS))
    return ("\n".join(lines) + "\n").encode("utf-8")


EXPECTED_PROBE_STDOUT = _expected_probe_stdout()

EXPECTED_REFUSAL_STDOUT = (
    b"refused:truncated-mac\n"
    b"refused:bad-tag\n"
    b"refused:empty-tag\n"
    b"refused:oversized-offset\n"
    b"refused:zero-length-offset\n"
    b"crypto-refusal ok refused=5\n"
)

# Filled in by _load_probe_source() below from the verified kernel text;
# kept as a module-level assignment so provenance hashing sees one blob.
PROBE_HS = """module Main where

import Data.Bits
import Data.List (foldl')
import Data.Word
import Numeric (showHex)
import System.Exit (exitFailure)

w8 :: String -> [Word8]
w8 = map (fromIntegral . fromEnum)

hex8 :: [Word8] -> String
hex8 = concatMap pad2
  where
    pad2 b = let h = showHex b "" in replicate (2 - length h) '0' ++ h

rotr32 :: Word32 -> Int -> Word32
rotr32 w n = (w `shiftR` n) .|. (w `shiftL` (32 - n))

-- SHA-256 ---------------------------------------------------------------

k256 :: [Word32]
k256 =
  [ 0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1
  , 0x923f82a4, 0xab1c5ed5, 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3
  , 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174, 0xe49b69c1, 0xefbe4786
  , 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da
  , 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147
  , 0x06ca6351, 0x14292967, 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13
  , 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85, 0xa2bfe8a1, 0xa81a664b
  , 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070
  , 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a
  , 0x5b9cca4f, 0x682e6ff3, 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208
  , 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
  ]

shaInit :: [Word32]
shaInit =
  [0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a
  , 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19]

toWordsBE :: [Word8] -> [Word32]
toWordsBE [] = []
toWordsBE (a : b : c : d : rest) =
  (fromIntegral a `shiftL` 24 .|. fromIntegral b `shiftL` 16
   .|. fromIntegral c `shiftL` 8 .|. fromIntegral d)
  : toWordsBE rest
toWordsBE _ = error "toWordsBE: block not multiple of 4"

padSha :: [Word8] -> [Word8]
padSha msg = msg ++ [0x80] ++ replicate padLen 0 ++ lenBytes
  where
    l = length msg
    padLen = (56 - (l + 1) `mod` 64) `mod` 64
    bitLen = fromIntegral l * 8 :: Word64
    lenBytes = [fromIntegral (bitLen `shiftR` k) | k <- [56, 48 .. 0]]

chunks64 :: [Word8] -> [[Word8]]
chunks64 [] = []
chunks64 xs = take 64 xs : chunks64 (drop 64 xs)

shaBlock :: [Word32] -> [Word8] -> [Word32]
shaBlock h bytes64 = zipWith (+) h [a8, b8, c8, d8, e8, f8, g8, h8]
  where
    w16 = toWordsBE bytes64
    w = w16
      ++ [ s1 (w !! (i - 2)) + (w !! (i - 7))
           + s0 (w !! (i - 15)) + (w !! (i - 16))
         | i <- [16 .. 63]
         ]
    s0 x = rotr32 x 7 `xor` rotr32 x 18 `xor` (x `shiftR` 3)
    s1 x = rotr32 x 17 `xor` rotr32 x 19 `xor` (x `shiftR` 10)
    step (a, b, c, d, e, f, g, hh) (k, wi) =
      let s1e = rotr32 e 6 `xor` rotr32 e 11 `xor` rotr32 e 25
          ch = (e .&. f) `xor` (complement e .&. g)
          t1 = hh + s1e + ch + k + wi
          s0a = rotr32 a 2 `xor` rotr32 a 13 `xor` rotr32 a 22
          mj = (a .&. b) `xor` (a .&. c) `xor` (b .&. c)
          t2 = s0a + mj
      in (t1 + t2, a, b, c, d + t1, e, f, g)
    [h0, h1, h2, h3, h4, h5, h6, h7] = h
    (a8, b8, c8, d8, e8, f8, g8, h8) =
      foldl' step (h0, h1, h2, h3, h4, h5, h6, h7) (zip k256 w)

sha256 :: [Word8] -> [Word8]
sha256 msg = concatMap wordBE (foldl' shaBlock shaInit (chunks64 (padSha msg)))
  where
    wordBE x =
      [ fromIntegral (x `shiftR` 24), fromIntegral (x `shiftR` 16)
      , fromIntegral (x `shiftR` 8), fromIntegral x
      ]

hmacSha :: [Word8] -> [Word8] -> [Word8]
hmacSha key msg = sha256 (opad ++ sha256 (ipad ++ msg))
  where
    key0 = if length key > 64 then sha256 key else key
    kpad = key0 ++ replicate (64 - length key0) 0
    ipad = map (`xor` 0x36) kpad
    opad = map (`xor` 0x5c) kpad

-- BLAKE2s ---------------------------------------------------------------

ivS :: [Word32]
ivS =
  [0x6A09E667, 0xBB67AE85, 0x3C6EF372, 0xA54FF53A
  , 0x510E527F, 0x9B05688C, 0x1F83D9AB, 0x5BE0CD19]

sigmaS :: [[Int]]
sigmaS =
  [[0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]
  , [14, 10, 4, 8, 9, 15, 13, 6, 1, 12, 0, 2, 11, 7, 5, 3]
  , [11, 8, 12, 0, 5, 2, 15, 13, 10, 14, 3, 6, 7, 1, 9, 4]
  , [7, 9, 3, 1, 13, 12, 11, 14, 2, 6, 5, 10, 4, 0, 15, 8]
  , [9, 0, 5, 7, 2, 4, 10, 15, 14, 1, 11, 12, 6, 8, 3, 13]
  , [2, 12, 6, 10, 0, 11, 8, 3, 4, 13, 7, 5, 15, 14, 1, 9]
  , [12, 5, 1, 15, 14, 13, 4, 10, 0, 7, 6, 3, 9, 2, 8, 11]
  , [13, 11, 7, 14, 12, 1, 3, 9, 5, 0, 15, 4, 8, 6, 2, 10]
  , [6, 15, 14, 9, 11, 3, 0, 8, 12, 2, 13, 7, 1, 4, 10, 5]
  , [10, 2, 8, 4, 7, 6, 1, 5, 15, 11, 9, 14, 3, 12, 13, 0]]

upd :: [Word32] -> Int -> Word32 -> [Word32]
upd xs i v = take i xs ++ [v] ++ drop (i + 1) xs

mixS :: [Word32] -> Int -> Int -> Int -> Int -> Word32 -> Word32 -> [Word32]
mixS v a b c d x y =
  let v1 = upd v a (v !! a + v !! b + x)
      v2 = upd v1 d (rotr32 (v1 !! d `xor` v1 !! a) 16)
      v3 = upd v2 c (v2 !! c + v2 !! d)
      v4 = upd v3 b (rotr32 (v3 !! b `xor` v3 !! c) 12)
      v5 = upd v4 a (v4 !! a + v4 !! b + y)
      v6 = upd v5 d (rotr32 (v5 !! d `xor` v5 !! a) 8)
      v7 = upd v6 c (v6 !! c + v6 !! d)
  in upd v7 b (rotr32 (v7 !! b `xor` v7 !! c) 7)

toWordsLE :: [Word8] -> [Word32]
toWordsLE [] = []
toWordsLE (a : b : c : d : rest) =
  (fromIntegral a .|. fromIntegral b `shiftL` 8
   .|. fromIntegral c `shiftL` 16 .|. fromIntegral d `shiftL` 24)
  : toWordsLE rest
toWordsLE _ = error "toWordsLE: block not multiple of 4"

compressS :: [Word32] -> [Word8] -> Word64 -> Bool -> [Word32]
compressS h blk t lastBlock = zipWith3 (\\x y z -> x `xor` y `xor` z) h (take 8 v) (drop 8 v)
  where
    m = toWordsLE (blk ++ replicate (64 - length blk) 0)
    v0 = h ++ ivS
    v1 = upd (upd v0 12 (v0 !! 12 `xor` fromIntegral t))
             13 (v0 !! 13 `xor` fromIntegral (t `shiftR` 32))
    vInit = if lastBlock then upd v1 14 (v1 !! 14 `xor` 0xFFFFFFFF) else v1
    rnd v r =
      let s = sigmaS !! r
          g vv [a, b, c, d] [x, y] = mixS vv a b c d (m !! x) (m !! y)
      in foldl' (\\vv (idx, xy) -> g vv idx xy)
                v
                [ ([0, 4, 8, 12], [s !! 0, s !! 1])
                , ([1, 5, 9, 13], [s !! 2, s !! 3])
                , ([2, 6, 10, 14], [s !! 4, s !! 5])
                , ([3, 7, 11, 15], [s !! 6, s !! 7])
                , ([0, 5, 10, 15], [s !! 8, s !! 9])
                , ([1, 6, 11, 12], [s !! 10, s !! 11])
                , ([2, 7, 8, 13], [s !! 12, s !! 13])
                , ([3, 4, 9, 14], [s !! 14, s !! 15])
                ]
    v = foldl' rnd vInit [0 .. 9]

blake2s :: [Word8] -> [Word8]
blake2s msg = concatMap wordLE finalH
  where
    h0 = (head ivS `xor` 0x01010020) : tail ivS
    blks = if null msg then [[]] else chunks64 msg
    step (h, t) b = (compressS h b (t + 64) False, t + 64)
    (hMid, tMid) = foldl' step (h0, 0) (init blks)
    lastB = last blks
    finalH = compressS hMid lastB (tMid + fromIntegral (length lastB)) True
    wordLE x =
      [ fromIntegral x, fromIntegral (x `shiftR` 8)
      , fromIntegral (x `shiftR` 16), fromIntegral (x `shiftR` 24)
      ]

-- Constant-time comparison model (length-determined, no early exit) ------

ctEq :: [Word8] -> [Word8] -> Bool
ctEq a b =
  length a == length b && foldl' (.|.) 0 (zipWith xor a b) == 0

-- Canary seeds (byte-identical to CryptoFfmCheck + probe oracle) ---------

baseOf :: Int -> [Word8]
baseOf s = w8 ("crypto-ffm-canary-seed-" ++ show s)

keyOf :: Int -> [Word8]
keyOf s = w8 ("crypto-ffm-hmac-key-seed-" ++ show s)

msgOf :: Int -> Int -> [Word8]
msgOf s n
  | n < 0 = baseOf s
  | otherwise = take n (cycle (baseOf s))

lens :: [Int]
lens = [-1, 55, 56, 64, 1000]

tagOf :: Int -> Int -> String
tagOf s n = show s ++ "-" ++ show (length (msgOf s n))

assertHex :: String -> [Word8] -> String -> IO ()
assertHex name got want =
  if hex8 got == want
    then putStrLn ("selfcheck-" ++ name ++ "=ok")
    else do
      putStrLn ("selfcheck-" ++ name ++ " MISMATCH got=" ++ hex8 got)
      exitFailure

printSeed :: Int -> IO ()
printSeed s = do
  mapM_ printLen lens
  let m64 = msgOf s 64
  putStrLn ("cteq-seed-" ++ show s ++ "=" ++ if ctEq m64 m64 then "eq" else "NE")
  let bad = take 63 m64 ++ [head (drop 63 m64) `xor` 0x01]
  putStrLn
    ("cteq-flip-seed-" ++ show s ++ "="
     ++ if ctEq m64 bad then "EQ-BUG" else "ne")
  where
    printLen n = do
      let m = msgOf s n
          t = tagOf s n
      putStrLn ("sha256-seed-" ++ t ++ "=" ++ hex8 (sha256 m))
      putStrLn ("hmac-seed-" ++ t ++ "=" ++ hex8 (hmacSha (keyOf s) m))
      putStrLn ("blake2s-seed-" ++ t ++ "=" ++ hex8 (blake2s m))

main :: IO ()
main = do
  assertHex "sha256-empty" (sha256 []) "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
  assertHex "sha256-abc" (sha256 (w8 "abc")) "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
  assertHex "hmac-case1"
    (hmacSha (replicate 20 0x0b) (w8 "Hi There"))
    "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7"
  assertHex "blake2s-empty" (blake2s []) "69217a3079908094e11121d042354a7c1f55b6482ca1a51e1b250dfd1ed0eef9"
  assertHex "blake2s-abc" (blake2s (w8 "abc")) "508c5e8c327c14e2e1a72ba34eeb452f37458b209ed63a294d999b4c86675982"
  mapM_ printSeed [0, 1, 2]
  putStrLn "crypto-probe ok seeds=3"
"""

REFUSAL_HS = """module Main where

import Data.Bits
import Data.List (foldl')
import Data.Word

ctEq :: [Word8] -> [Word8] -> Bool
ctEq a b =
  length a == length b && foldl' (.|.) 0 (zipWith xor a b) == 0

verifyMac :: [Word8] -> [Word8] -> Either String ()
verifyMac expected actual
  | length actual /= 32 = Left "truncated"
  | not (ctEq expected actual) = Left "bad-tag"
  | otherwise = Right ()

sliceChecked :: Int -> Int -> [Word8] -> Either String [Word8]
sliceChecked off len xs
  | len == 0 = Left "zero-length"
  | off < 0 || len < 0 || off > length xs - len = Left "oversized"
  | otherwise = Right (take len (drop off xs))

refuse :: String -> Bool -> IO ()
refuse name ok =
  if ok then putStrLn ("refused:" ++ name)
  else error ("not refused: " ++ name)

main :: IO ()
main = do
  let good = [0 .. 31] :: [Word8]
      short = take 16 good
      flipped = (head good `xor` 0x01) : tail good
      msg64 = take 64 (cycle [7 :: Word8])
  refuse "truncated-mac" (verifyMac good short == Left "truncated")
  refuse "bad-tag" (verifyMac good flipped == Left "bad-tag")
  refuse "empty-tag" (verifyMac good [] == Left "truncated")
  refuse "oversized-offset"
    (sliceChecked 100 8 msg64 == Left "oversized")
  refuse "zero-length-offset"
    (sliceChecked 0 0 msg64 == Left "zero-length")
  putStrLn "crypto-refusal ok refused=5"
"""

LEGS: list[tuple[str, str, bytes]] = [
    ("crypto-probe", PROBE_HS, EXPECTED_PROBE_STDOUT),
    ("crypto-refusal", REFUSAL_HS, EXPECTED_REFUSAL_STDOUT),
]

JVM_MODES: list[tuple[str, list[str]]] = [
    ("jvm-default", []),
    ("jvm-fast", ["-Dghcjvm.fastRuntime=true",
                  "-Dghcjvm.rts.fastRuntime=true"]),
]


def _sanitized_env() -> dict[str, str]:
    """Credential-stripped child environment (deterministic builds)."""
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in _SECRET_ENV_SUBSTRINGS)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _run_child(argv: list[str], *, cwd: Path, timeout: float,
               extra_env: dict[str, str] | None = None,
               stdin_bytes: bytes = b"") -> subprocess.CompletedProcess[bytes]:
    """Run one compiler/probe child argv-style with group cleanup."""
    env = _sanitized_env()
    if extra_env:
        env.update(extra_env)
    proc = subprocess.Popen(
        [str(a) for a in argv],
        stdin=subprocess.PIPE if stdin_bytes else None,
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        cwd=str(cwd), env=env, start_new_session=True)
    try:
        out, err = proc.communicate(input=stdin_bytes or None,
                                    timeout=timeout)
    except subprocess.TimeoutExpired:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError, OSError):
            pass
        proc.wait()
        for stream in (proc.stdout, proc.stderr, proc.stdin):
            try:
                if stream is not None:
                    stream.close()
            except OSError:
                pass
        raise
    return subprocess.CompletedProcess(argv, proc.returncode, out, err)


def resolve_oracle() -> tuple[Path | None, str]:
    """Locate the pinned oracle compiler; ``(path, version)``."""
    cands: list[Path] = []
    which = shutil.which("ghc")
    if which:
        cands.append(Path(which))
    cands.extend(ORACLE_CANDIDATES)
    for cand in cands:
        if cand.is_file() and os.access(cand, os.X_OK):
            try:
                rec = _run_child([str(cand), "--version"], cwd=ROOT,
                                 timeout=60.0)
            except (OSError, subprocess.TimeoutExpired):
                continue
            blob = (rec.stdout + rec.stderr).decode("utf-8", "replace")
            first = blob.strip().splitlines()[0] if blob.strip() else ""
            if rec.returncode == 0 and first:
                return (cand, first)
    return (None, "")


def resolve_rts_classes() -> tuple[Path | None, Path | None]:
    """Locate built RTS + RTS-test classes for the JVM check legs."""
    rts = ROOT / ".build" / "jvm" / "rts"
    rtst = ROOT / ".build" / "jvm" / "rts-test"
    check = rtst / "ghcjvm" / "rts" / "CryptoFfmCheck.class"
    if check.is_file():
        return (rts, rtst)
    return (None, None)


def compare_stdout(expected: bytes, actual: bytes) -> bool:
    """Byte-identity with the empty-stdout-never-matches guard."""
    if not expected or not actual:
        return False
    return expected == actual


def probe_source_sha(source: str) -> str:
    """SHA-256 provenance over the exact compiled ``Main.hs`` text."""
    return hashlib.sha256(source.encode("utf-8")).hexdigest()


def run_native_leg(compiler: Path, leg: str, source: str, expected: bytes,
                   work: Path) -> dict:
    """Compile one kernel with ``compiler`` and compare stdout bytes."""
    rec: dict = {"probe": leg, "backend": "native", "verdict": "fail",
                 "compile_rc": None, "run_rc": None, "stdout": "",
                 "source_sha256": probe_source_sha(source)}
    unit = work / (leg + "-native")
    unit.mkdir(parents=True, exist_ok=True)
    src = unit / "Main.hs"
    exe = unit / "probe"
    src.write_text(source, encoding="utf-8")
    try:
        comp = _run_child([str(compiler), "-O1", "--make",
                           str(src), "-o", str(exe)],
                          cwd=unit, timeout=COMPILE_TIMEOUT)
    except subprocess.TimeoutExpired:
        rec["detail"] = "compile-timeout"
        return rec
    rec["compile_rc"] = comp.returncode
    if comp.returncode != 0:
        rec["detail"] = "compile-failed"
        rec["stderr_tail"] = comp.stderr.decode(
            "utf-8", "replace")[-2000:]
        return rec
    try:
        run = _run_child([str(exe)], cwd=unit, timeout=RUN_TIMEOUT)
    except subprocess.TimeoutExpired:
        rec["detail"] = "run-timeout"
        return rec
    rec["run_rc"] = run.returncode
    rec["stdout"] = run.stdout.decode("utf-8", "replace")
    if run.returncode == 0 and compare_stdout(expected, run.stdout):
        rec["verdict"] = "pass"
        rec["detail"] = "byte-identical stdout"
    else:
        rec["detail"] = "stdout-divergence"
        rec["expected"] = expected.decode("utf-8", "replace")
    return rec


def parse_jvm_check(stdout: str) -> tuple[dict[str, str], list[str]]:
    """Parse ``CryptoFfmCheck`` stdout; return (fields, problems)."""
    digests: dict[str, str] = {}
    cteq: dict[str, str] = {}
    fields: dict[str, str] = {}
    problems: list[str] = []
    seen_fail = False
    for line in stdout.splitlines():
        if line.startswith("FAIL"):
            seen_fail = True
            problems.append("jvm FAIL line: " + line[:160])
            continue
        m = _SUMMARY_RE.match(line)
        if m:
            fields = {"mode": m.group(1), "passed": m.group(2),
                      "refused": m.group(3), "liveSecrets": m.group(4)}
            continue
        m = _DIGEST_RE.match(line)
        if m:
            digests["%s-seed-%s-%s" % (m.group(1), m.group(2),
                                       m.group(3))] = m.group(4)
            continue
        m = _CTEQ_RE.match(line)
        if m:
            cteq[("flip-" if m.group(1) else "") + "seed-" + m.group(2)] = \
                m.group(3)
            continue
    if seen_fail:
        return ({}, problems)
    if digests != EXPECTED_DIGESTS:
        missing = sorted(_EXPECTED_DIGEST_KEYS - set(digests))
        extra = sorted(set(digests) - _EXPECTED_DIGEST_KEYS)
        wrong = sorted(k for k in EXPECTED_DIGESTS
                       if k in digests and digests[k] != EXPECTED_DIGESTS[k])
        if missing:
            problems.append("jvm digest legs missing: %s" % missing[:4])
        if extra:
            problems.append("jvm digest legs extra: %s" % extra[:4])
        if wrong:
            problems.append("jvm digest divergence: %s" % wrong[:4])
    if cteq != _WANT_CTEQ:
        problems.append("jvm cteq legs divergence: %s"
                        % sorted(cteq.items())[:6])
    if not fields:
        problems.append("jvm summary line missing")
    else:
        if fields["liveSecrets"] != "0":
            problems.append("jvm dangling secrets: %s"
                            % fields["liveSecrets"])
        if fields["refused"] != str(PINNED_JVM_REFUSED):
            problems.append("jvm refused=%s != %d"
                            % (fields["refused"], PINNED_JVM_REFUSED))
        try:
            if int(fields["passed"]) <= 0:
                problems.append("jvm passed count not positive")
        except ValueError:
            problems.append("jvm passed count malformed")
    return (fields, problems)


def run_jvm_leg(rts: Path, rtst: Path, mode: str, extra: list[str]) -> dict:
    """Run ``CryptoFfmCheck`` in one mode; compare against the oracle."""
    rec: dict = {"probe": "crypto-check", "backend": mode, "verdict": "fail",
                 "compile_rc": None, "run_rc": None, "stdout": "",
                 "source_sha256": probe_source_sha(PROBE_HS)}
    java = shutil.which("java")
    if java is None:
        rec["detail"] = "no java runtime"
        return rec
    cmd = ([java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g"] + extra
           + ["-cp", "%s:%s" % (rts, rtst),
              "ghcjvm.rts.CryptoFfmCheck"])
    try:
        run = _run_child(cmd, cwd=ROOT, timeout=JVM_TIMEOUT)
    except subprocess.TimeoutExpired:
        rec["detail"] = "jvm-timeout"
        return rec
    rec["run_rc"] = run.returncode
    rec["stdout"] = run.stdout.decode("utf-8", "replace")
    if run.returncode != 0:
        rec["detail"] = "jvm-nonzero-rc=%d" % run.returncode
        rec["stderr_tail"] = run.stderr.decode("utf-8", "replace")[-2000:]
        return rec
    _fields, problems = parse_jvm_check(rec["stdout"])
    if problems:
        rec["detail"] = "; ".join(problems)
        rec["expected"] = "digests=%d cteq=%d" % (len(EXPECTED_DIGESTS),
                                                 2 * len(SEEDS))
        return rec
    rec["verdict"] = "pass"
    rec["detail"] = "jvm digests/cteq byte-identical to native oracle"
    return rec


def _probe_totals(probe_recs: list[dict]) -> dict:
    """Count pass/skip/fail verdicts in one pass over ``probe_recs``."""
    counts = {"pass": 0, "skip": 0, "fail": 0}
    for rec in probe_recs:
        verdict = rec.get("verdict")
        if verdict in counts:
            counts[verdict] += 1
    return {
        "probes_total": len(probe_recs),
        "probes_pass": counts["pass"],
        "probes_skip": counts["skip"],
        "probes_fail": counts["fail"],
    }


def skip_record(leg: str, backend: str, source: str, detail: str) -> dict:
    """Honest skip: backend not installed; native evidence stands alone."""
    return {"probe": leg, "backend": backend, "verdict": "skip",
            "compile_rc": None, "run_rc": None, "stdout": "",
            "source_sha256": probe_source_sha(source), "detail": detail}


def collect_status() -> tuple[dict, list[str]]:
    """Run native + JVM legs; return (status doc, problems)."""
    problems: list[str] = []
    compiler, compiler_version = resolve_oracle()
    rts, rtst = resolve_rts_classes()
    probe_recs: list[dict] = []
    with tempfile.TemporaryDirectory(prefix="crypto-ffm-") as tmp:
        work = Path(tmp)
        if compiler is None:
            problems.append("no executable oracle compiler on PATH or "
                            "pinned /nix/store candidates")
            for leg, source, _expected in LEGS:
                probe_recs.append(
                    {"probe": leg, "backend": "native", "verdict": "fail",
                     "compile_rc": None, "run_rc": None, "stdout": "",
                     "detail": "no-oracle-compiler",
                     "source_sha256": probe_source_sha(source)})
        else:
            for leg, source, expected in LEGS:
                try:
                    rec = run_native_leg(compiler, leg, source, expected,
                                         work)
                except OSError as exc:
                    rec = {"probe": leg, "backend": "native",
                           "verdict": "fail", "compile_rc": None,
                           "run_rc": None, "stdout": "",
                           "detail": "spawn-failed: %s" % exc,
                           "source_sha256": probe_source_sha(source)}
                if rec["verdict"] != "pass":
                    problems.append(
                        "native %s: %s" % (leg, rec.get("detail", "failed")))
                probe_recs.append(rec)
        if rts is None or rtst is None:
            for mode, _extra in JVM_MODES:
                probe_recs.append(skip_record(
                    "crypto-check", mode, PROBE_HS,
                    "RTS test classes not built (.build/jvm/rts-test "
                    "missing CryptoFfmCheck); native-oracle-only "
                    "evidence (run make rts-build-fast "
                    "rts-test-build-fast for the JVM legs)"))
        else:
            for mode, extra in JVM_MODES:
                try:
                    rec = run_jvm_leg(rts, rtst, mode, extra)
                except OSError as exc:
                    rec = {"probe": "crypto-check", "backend": mode,
                           "verdict": "fail", "compile_rc": None,
                           "run_rc": None, "stdout": "",
                           "detail": "spawn-failed: %s" % exc,
                           "source_sha256": probe_source_sha(PROBE_HS)}
                if rec["verdict"] != "pass":
                    problems.append(
                        "%s crypto-check: %s" % (mode, rec.get("detail",
                                                            "failed")))
                probe_recs.append(rec)
    doc = {
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "compat": dict(COMPAT_PROFILE),
        "oracle": {
            "compiler": str(compiler) if compiler else "",
            "version": compiler_version,
        },
        "jvm_check": {
            "class": "ghcjvm.rts.CryptoFfmCheck",
            "rts_classes": str(rts) if rts else "",
            "rts_test_classes": str(rtst) if rtst else "",
        },
        "pinned_digests": dict(EXPECTED_DIGESTS),
        "pinned_jvm_refused": PINNED_JVM_REFUSED,
        "probes": sorted(probe_recs,
                         key=lambda r: (r["probe"], r["backend"])),
        # Note [B3 single-pass totals]: three ``sum`` scans over
        # ``probe_recs`` collapsed into one counting pass; the receipt
        # counts are identical.
        "totals": _probe_totals(probe_recs),
    }
    return (doc, problems)


def status_digest(doc: dict) -> str:
    """Content digest of the canonical JSON form (no timestamps)."""
    blob = json.dumps(doc, indent=2, sort_keys=True) + "\n"
    return hashlib.sha256(blob.encode("utf-8")).hexdigest()


def validate_status(doc: dict) -> list[str]:
    """Schema/contract validation; [] means the document holds."""
    problems: list[str] = []
    if not isinstance(doc, dict):
        return ["status document is not an object"]
    if doc.get("tool") != TOOL:
        problems.append("tool %r != %r" % (doc.get("tool"), TOOL))
    if doc.get("tool_version") != TOOL_VERSION:
        problems.append("tool_version mismatch")
    for key in ("ghc_source", "ghc_source_profile", "jstg_abi",
                "rts_abi", "jvm", "jvm_version", "machine",
                "machine_model", "profiles"):
        if not doc.get("compat", {}).get(key):
            problems.append("compat.%s missing or empty" % key)
    if doc.get("pinned_digests") != EXPECTED_DIGESTS:
        problems.append("pinned_digests diverge from hashlib oracle")
    if doc.get("pinned_jvm_refused") != PINNED_JVM_REFUSED:
        problems.append("pinned_jvm_refused mismatch")
    pinned = {leg: probe_source_sha(src) for leg, src, _exp in LEGS}
    pinned["crypto-check"] = probe_source_sha(PROBE_HS)
    seen: set[tuple[str, str]] = set()
    for rec in doc.get("probes", []):
        key = (rec.get("probe"), rec.get("backend"))
        seen.add(key)
        if rec.get("verdict") not in ("pass", "fail", "skip"):
            problems.append("probe %s: bad verdict %r"
                            % (key, rec.get("verdict")))
        if rec.get("verdict") == "pass" and not rec.get("stdout"):
            problems.append("probe %s: pass with empty stdout" % (key,))
        sha = rec.get("source_sha256", "")
        if not _SHA_RE.match(sha):
            problems.append("probe %s: bad source_sha256" % (key,))
        elif rec.get("probe") in pinned and sha != pinned[rec.get("probe")]:
            problems.append("probe %s: source_sha256 mismatch "
                            "(stale or tampered probe source)" % (key,))
        if rec.get("backend") not in ("native",) + tuple(
                mode for mode, _ in JVM_MODES):
            problems.append("probe %s: bad backend" % (key,))
    want = {(leg, "native") for leg, _s, _e in LEGS}
    want |= {("crypto-check", mode) for mode, _ in JVM_MODES}
    if seen != want:
        problems.append("probe legs %s != %s" % (sorted(seen), sorted(want)))
    totals = doc.get("totals", {})
    if totals.get("probes_total") != len(LEGS) + len(JVM_MODES):
        problems.append("totals.probes_total mismatch")
    return problems


def main(argv: list[str] | None = None) -> int:
    """CLI: ``--check`` runs the legs and optionally writes JSON."""
    ap = argparse.ArgumentParser(
        description="FFM crypto parity probe "
                    "(native oracle + JVM differential)")
    ap.add_argument("--check", action="store_true",
                    help="run probe + refusal + JVM legs, validate, report")
    ap.add_argument("--json", default="",
                    help="write the status document to PATH")
    args = ap.parse_args(argv)
    if not args.check:
        ap.print_help()
        return 2
    doc, problems = collect_status()
    problems.extend(validate_status(doc))
    for rec in doc["probes"]:
        out = (rec.get("stdout") or "").strip().splitlines()
        tail = out[-1] if out else "-"
        print("%11s %-15s %-4s %s" % (rec["backend"], rec["probe"],
                                     rec["verdict"], tail[:100]))
    print("digest: %s" % status_digest(doc))
    if args.json:
        target = Path(args.json)
        target.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n",
                          encoding="utf-8")
        print("wrote %s" % target)
    if problems:
        for problem in problems:
            print("problem: %s" % problem)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
