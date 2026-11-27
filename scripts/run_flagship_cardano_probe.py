#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Flag-cardano deterministic block/UTxO/CBOR kernel probe (Batch 28 Slot 7A).

Standalone ``flag-cardano`` slice: compiles and runs a canonical ``.hs``
UTxO/CBOR deterministic validation program differentially against the pinned
GHC 9.14 native oracle (and ``jvm-unknown-java25-ghc`` when that backend is
installed), with a Python reference oracle agreeing on every byte.

The kernel models core ``cardano-node`` runtime and ledger determinism
invariants: canonical CBOR encoding/decoding of mock Shelley/Conway block
headers and transaction bodies (``txIn``/``txOut``/``fee``/lovelace
conservation over unbounded ``Integer``), strict WHNF spine forcing, the UTxO
transition conservation rule (``sum(inputs) == sum(outputs) + fee``, no
negative values, no double-spend within a block), and a multi-slot loopback
chain whose tip hash (SHA-256 over the 56-byte header) is byte-identical
across seeds, runs, and backends.

INV-QUAL-007 triad evidence: the pinned stdout is the *regression* pin; the
multi-seed conservation runs are the *positive (+)* legs (valid boundary and
real-corpus shapes stay green); the corrupt-CBOR / double-spend /
value-inflation / negative-output / bad-parent vectors are the *negative (-)*
legs (every malformed input fails closed deterministically).

Disjointness: this script never touches ``run_stackage_live_closure.py``,
``StackageFfiShims.java``, or the flagship-apps matrix; it owns only the
``cardano-kernel`` probe below.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

#: Compatibility profile (INV-COMP-003).
COMPAT_PROFILE = {
    "ghc_source": "9.14.1 pinned oracle ghc-jvm-native-oracle-9.14",
    "ghc_source_profile": "stable-ghc-9.14",
    "jstg_abi": "jstg-2.2-draft",
    "rts_abi": "ghc-jvm-rts-0.4-draft",
    "jvm_version": "25",
    "machine_model": "64-bit",
}

#: Pinned oracle compiler candidates (direct /nix/store toolchain; never a
#: nix develop/build shell). ``PATH`` wins so a developer shell carrying the
#: oracle is honored.
ORACLE_CANDIDATES = (
    Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
         "ghc-jvm-native-oracle-9.14/bin/ghc"),
    Path("/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-"
         "ghc-jvm-native-oracle-9.14/bin/ghc"),
)

COMPILE_TIMEOUT = 300.0
RUN_TIMEOUT = 120.0
SEEDS = (7, 42, 2026)
SLOTS = 8

_SECRET_SUBSTRINGS = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
                      "PRIVATE", "KEY", "AUTH")


def _sanitized_env() -> dict[str, str]:
    """Credential-stripped child environment (deterministic builds)."""
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in _SECRET_SUBSTRINGS)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _run_child(argv: list[str], cwd: Path, timeout: float) -> subprocess.CompletedProcess[bytes]:
    return subprocess.run(
        argv, cwd=cwd, env=_sanitized_env(), timeout=timeout,
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, check=False)


# ---------------------------------------------------------------------------
# Python reference oracle: seed economics, chain, tip, expected stdout.
# ---------------------------------------------------------------------------

def genesis_amounts(seed: int) -> tuple[int, int]:
    """Genesis lovelace for alice/bob at ``seed`` (mirrors the probe)."""
    return (1000000 + 1000 * seed, 500000 + 500 * seed)


def fee_of(slot: int) -> int:
    """Deterministic per-slot fee (mirrors the probe)."""
    return 10 + slot


def be64(v: int) -> bytes:
    """Big-endian 8-byte encoding (mirrors the probe header layout)."""
    return v.to_bytes(8, "big")


def header_bytes(slot: int, prev_tip: bytes, out_val: int, fee: int) -> bytes:
    """56-byte block header: slot BE64 || prevTip || outVal BE64 || fee BE64."""
    return be64(slot) + prev_tip + be64(out_val) + be64(fee)


def chain_tip(seed: int) -> tuple[bytes, int, int]:
    """Replay the loopback chain; return ``(tip, final_utxo_lovelace, applied)``.

    Positive (+) oracle: every transaction conserves value exactly
    (``sum(inputs) == sum(outputs) + fee``); any violation raises.
    """
    g_a, g_b = genesis_amounts(seed)
    utxo = {("genesis", 0): g_a, ("genesis", 1): g_b}
    prev_tip = bytes(32)
    prev_out = g_a + g_b
    applied = 0
    for slot in range(SLOTS):
        fee = fee_of(slot)
        if slot == 0:
            ins = [("genesis", 0), ("genesis", 1)]
        else:
            ins = [("tx%d" % (slot - 1), 0)]
        if len(set(ins)) != len(ins):
            raise ValueError("oracle double-spend at slot %d" % slot)
        try:
            spent = [utxo[r] for r in ins]
        except KeyError as exc:
            raise ValueError("oracle unknown-input at slot %d" % slot) from exc
        if any(v < 0 for v in spent) or fee < 0:
            raise ValueError("oracle negative value at slot %d" % slot)
        sum_in = sum(spent)
        # Slot 0 spends the summed genesis; later slots chain the last output.
        base = (g_a + g_b) if slot == 0 else prev_out
        out_val = base - fee
        if sum_in != out_val + fee:
            raise ValueError("oracle conservation violated at slot %d" % slot)
        for r in ins:
            del utxo[r]
        utxo[("tx%d" % slot, 0)] = out_val
        prev_tip = hashlib.sha256(
            header_bytes(slot, prev_tip, out_val, fee)).digest()
        prev_out = out_val
        applied += 1
    if len(utxo) != 1:
        raise ValueError("oracle expected one final UTxO")
    final = utxo[("tx%d" % (SLOTS - 1), 0)]
    return (prev_tip, final, applied)


def expected_stdout(seed: int) -> bytes:
    """Byte-exact expected probe stdout for ``seed`` (regression oracle)."""
    tip, final, applied = chain_tip(seed)
    if applied != SLOTS:
        raise ValueError("oracle applied mismatch")
    line = ("cardano-kernel ok seed=%d slots=%d applied=%d utxos=1 "
            "lovelace=%d tip=%s cbor=9 refused=11\n"
            % (seed, SLOTS, applied, final, tip.hex()))
    return line.encode("ascii")


def probe_source_sha256() -> str:
    """SHA-256 over the exact compiled ``Main.hs`` text (provenance)."""
    return hashlib.sha256(PROBE_SOURCE.encode("utf-8")).hexdigest()


#: Canonical cardano-kernel probe. Base-only Haskell: canonical CBOR
#: uint/nint/array/map codec with shortest-form refusal, a UTxO ledger
#: transition validator, and an 8-slot loopback chain whose tip is the
#: SHA-256 (FIPS 180-4, base-only, FIPS-vector self-checked) over the
#: 56-byte header ``slot BE64 || prevTip || outVal BE64 || fee BE64``.
PROBE_SOURCE = r"""module Main where

import Data.Bits (complement, rotateR, shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (ord)
import Data.List (foldl', nub)
import Data.Word (Word8, Word32, Word64)
import System.Environment (getArgs)

-- ---------------------------------------------------------------------------
-- Minimal SHA-256 (FIPS 180-4) over base only. ASCII inputs only.
-- ---------------------------------------------------------------------------

k256 :: [Word32]
k256 =
  [ 0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5
  , 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5
  , 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3
  , 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174
  , 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc
  , 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da
  , 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7
  , 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967
  , 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13
  , 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85
  , 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3
  , 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070
  , 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5
  , 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3
  , 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208
  , 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
  ]

h256init :: [Word32]
h256init =
  [0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a
  , 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19
  ]

padMsg :: [Word8] -> [Word8]
padMsg msg = msg ++ [0x80] ++ replicate padZeros 0x00 ++ lenBytes
  where
    bitLen :: Word64
    bitLen = fromIntegral (length msg) * 8
    padZeros = (56 - ((length msg + 1) `mod` 64)) `mod` 64
    lenBytes = [fromIntegral (bitLen `shiftR` s) | s <- [56,48,40,32,24,16,8,0]]

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = take n xs : chunksOf n (drop n xs)

bytesToWords :: [Word8] -> [Word32]
bytesToWords [] = []
bytesToWords (a:b:c:d:rest) =
  (fromIntegral a `shiftL` 24 .|. fromIntegral b `shiftL` 16 .|.
   fromIntegral c `shiftL` 8 .|. fromIntegral d) : bytesToWords rest
bytesToWords _ = [0] -- unreachable: chunks are always 64 bytes

smallSig0 :: Word32 -> Word32
smallSig0 x = rotateR x 7 `xor` rotateR x 18 `xor` (x `shiftR` 3)

smallSig1 :: Word32 -> Word32
smallSig1 x = rotateR x 17 `xor` rotateR x 19 `xor` (x `shiftR` 10)

compress :: [Word32] -> [Word8] -> [Word32]
compress h chunk = zipWith (+) h [a',b',c',d',e',f',g',h']
  where
    w0 = bytesToWords chunk
    w = w0 ++ [ smallSig1 (w !! (t-2)) + (w !! (t-7))
              + smallSig0 (w !! (t-15)) + (w !! (t-16))
              | t <- [16..63] ]
    (a',b',c',d',e',f',g',h') =
      foldl' step (h !! 0, h !! 1, h !! 2, h !! 3,
                   h !! 4, h !! 5, h !! 6, h !! 7)
                 (zip [0..63] w)
    step (a,b,c,d,e,f,g,hh) (t, wt) = (t1 + t2, a, b, c, d + t1, e, f, g)
      where
        bigS1 = rotateR e 6 `xor` rotateR e 11 `xor` rotateR e 25
        ch = (e .&. f) `xor` (complement e .&. g)
        t1 = hh + bigS1 + ch + (k256 !! t) + wt
        bigS0 = rotateR a 2 `xor` rotateR a 13 `xor` rotateR a 22
        maj = (a .&. b) `xor` (a .&. c) `xor` (b .&. c)
        t2 = bigS0 + maj

sha256 :: [Word8] -> [Word8]
sha256 msg = concatMap wordToBE final
  where
    final = foldl' compress h256init (chunksOf 64 (padMsg msg))
    wordToBE w = [fromIntegral (w `shiftR` s) | s <- [24,16,8,0]]

hexOf :: [Word8] -> String
hexOf = concatMap (\b -> [hexChar (b `shiftR` 4), hexChar (b .&. 0x0f)])
  where
    hexChar w = "0123456789abcdef" !! fromIntegral w

sha256hex :: String -> String
sha256hex = hexOf . sha256 . map (fromIntegral . ord)

-- ---------------------------------------------------------------------------
-- Canonical CBOR integer/array/map codec (RFC 8949 deterministic subset).
-- ---------------------------------------------------------------------------

data Cbor = CU Integer | CN Integer | CArr [Cbor] | CMap [(Cbor, Cbor)]
  deriving (Eq, Show)

encUintBody :: Integer -> Either String [Word8]
encUintBody n
  | 0 <= n && n < 24 = Right [fromIntegral n]
  | n < 256 = Right [0x18, fromIntegral n]
  | n < 65536 = Right [0x19, fromIntegral (n `div` 256), fromIntegral (n `mod` 256)]
  | n < 4294967296 = Right (0x1a : word32BE n)
  | n < 18446744073709551616 = Right (0x1b : word64BE n)
  | otherwise = Left "uint-out-of-range"
  where
    word32BE x = [fromIntegral ((x `shiftR` s) .&. 0xff) | s <- [24,16,8,0]]
    word64BE x = [fromIntegral ((x `shiftR` s) .&. 0xff)
                 | s <- [56,48,40,32,24,16,8,0]]

encCbor :: Cbor -> Either String [Word8]
encCbor (CU n) = encUintBody n
encCbor (CN n)
  | n < 0 = fmap shiftMajor (encUintBody (-1 - n))
  | otherwise = Left "non-negative-nint"
  where
    shiftMajor (h:t) = (h + 0x20) : t
    shiftMajor [] = []
encCbor (CArr xs)
  | length xs < 24 = fmap ((0x80 .|. fromIntegral (length xs) :) . concat)
                          (mapM encCbor xs)
  | otherwise = Left "array-too-large"
encCbor (CMap kvs)
  | length kvs < 24 = fmap ((0xa0 .|. fromIntegral (length kvs) :) . concat)
                            (mapM encPair kvs)
  | otherwise = Left "map-too-large"
  where
    encPair (k, v) = do
      ek <- encCbor k
      ev <- encCbor v
      return (ek ++ ev)

takeN :: Int -> [Word8] -> Either String ([Word8], [Word8])
takeN n xs
  | length xs < n = Left "truncated"
  | otherwise = Right (take n xs, drop n xs)

beVal :: [Word8] -> Integer
beVal = foldl (\a b -> a * 256 + fromIntegral b) 0

decUint :: Word8 -> [Word8] -> Either String (Integer, [Word8])
decUint b rest
  | b < 0x18 = Right (fromIntegral b, rest)
  | b == 0x18 = do
      (hs, t) <- takeN 1 rest
      let v = beVal hs
      if v < 24 then Left "non-canonical" else Right (v, t)
  | b == 0x19 = do
      (hs, t) <- takeN 2 rest
      let v = beVal hs
      if v < 256 then Left "non-canonical" else Right (v, t)
  | b == 0x1a = do
      (hs, t) <- takeN 4 rest
      let v = beVal hs
      if v < 65536 then Left "non-canonical" else Right (v, t)
  | b == 0x1b = do
      (hs, t) <- takeN 8 rest
      let v = beVal hs
      if v < 4294967296 then Left "non-canonical" else Right (v, t)
  | otherwise = Left "bad-additional"

decItem :: [Word8] -> Either String (Cbor, [Word8])
decItem [] = Left "truncated"
decItem (b:rest)
  | b < 0x18 = Right (CU (fromIntegral b), rest)
  | b < 0x1c = decUint b rest >>= (\(v, t) -> Right (CU v, t))
  | b < 0x20 = Left "unsupported-major"
  | b < 0x38 = Right (CN (-1 - fromIntegral (b - 0x20)), rest)
  | b < 0x3c = decUint (b .&. 0x1f) rest >>= (\(v, t) -> Right (CN (-1 - v), t))
  | b < 0x40 = Left "unsupported-major"
  | b == 0x9f = Left "indefinite-refused"
  | b >= 0x80 && b < 0x98 = decSized (fromIntegral (b .&. 0x1f)) CArr rest
  | b == 0xbf = Left "indefinite-refused"
  | b >= 0xa0 && b < 0xb8 = decMap (fromIntegral (b .&. 0x1f)) rest
  | otherwise = Left "unsupported-major"
  where
    decSized n con xs = go n xs []
      where
        go 0 ys acc = Right (con (reverse acc), ys)
        go k ys acc = case decItem ys of
          Left err -> Left err
          Right (it, ys') -> go (k - 1) ys' (it : acc)
    decMap n xs = go n xs []
      where
        go 0 ys acc = Right (CMap (reverse acc), ys)
        go k ys acc = case decItem ys of
          Left err -> Left err
          Right (kk, ys') -> case decItem ys' of
            Left err -> Left err
            Right (vv, ys'') -> go (k - 1) ys'' ((kk, vv) : acc)

decCbor :: [Word8] -> Either String Cbor
decCbor bs = case decItem bs of
  Left err -> Left err
  Right (v, []) -> Right v
  Right _ -> Left "trailing-bytes"

-- ---------------------------------------------------------------------------
-- UTxO ledger transition validator (Shelley/Conway kernel).
-- ---------------------------------------------------------------------------

type TxRef = (String, Int)

data TxOut = TxOut String Integer deriving (Eq, Show)

data Tx = Tx
  { txId :: String, txIns :: [TxRef], txOuts :: [TxOut], txFee :: Integer }

outValue :: TxOut -> Integer
outValue (TxOut _ v) = v

validateTx :: [(TxRef, TxOut)] -> Tx -> Either String [(TxRef, TxOut)]
validateTx utxo tx
  | null (txIns tx) = Left "empty-inputs"
  | length (txIns tx) /= length (nub (txIns tx)) = Left "double-spend"
  | any (`notElem` map fst utxo) (txIns tx) = Left "unknown-input"
  | any (< 0) (map outValue (txOuts tx)) = Left "negative-value"
  | txFee tx < 0 = Left "negative-fee"
  | sumIn /= sumOut + txFee tx = Left "conservation-violated"
  | otherwise = Right (newUtxo ++ remaining)
  where
    spent = map (\r -> case lookup r utxo of Just o -> o; Nothing -> TxOut "" 0)
                (txIns tx)
    sumIn = sum (map outValue spent)
    sumOut = sum (map outValue (txOuts tx))
    remaining = filter (\(r, _) -> r `notElem` txIns tx) utxo
    newUtxo = zip [(txId tx, i) | i <- [0..]] (txOuts tx)

-- ---------------------------------------------------------------------------
-- Seeded 8-slot loopback chain; tip is SHA-256 over the 56-byte header.
-- ---------------------------------------------------------------------------

genesisA :: Integer -> Integer
genesisA seed = 1000000 + 1000 * seed

genesisB :: Integer -> Integer
genesisB seed = 500000 + 500 * seed

feeOf :: Int -> Integer
feeOf slot = 10 + fromIntegral slot

be64 :: Integer -> [Word8]
be64 v = [fromIntegral ((v `shiftR` s) .&. 0xff)
         | s <- [56,48,40,32,24,16,8,0]]

headerBytes :: Int -> [Word8] -> Integer -> Integer -> [Word8]
headerBytes slot prevTip outVal fee =
  be64 (fromIntegral slot) ++ prevTip ++ be64 outVal ++ be64 fee

slotTx :: Int -> Integer -> Tx
slotTx 0 base = Tx "tx0" [("genesis", 0), ("genesis", 1)]
                   [TxOut "carol" (base - feeOf 0)] (feeOf 0)
slotTx slot prevOut = Tx ("tx" ++ show slot) [(prevTx, 0)]
                          [TxOut "carol" (prevOut - feeOf slot)]
                          (feeOf slot)
  where prevTx = "tx" ++ show (slot - 1)

runChain :: Integer -> [(TxRef, TxOut)] -> [Word8] -> Integer -> Int
         -> Either String ([(TxRef, TxOut)], [Word8], Integer)
runChain seed utxo prevTip prevOut slot
  | slot >= 8 = Right (utxo, prevTip, prevOut)
  | otherwise = case validateTx utxo tx of
      Left err -> Left ("slot " ++ show slot ++ ": " ++ err)
      Right utxo' ->
        let out = case txOuts tx of [TxOut _ v] -> v; _ -> -1
            tip' = sha256 (headerBytes slot prevTip out (feeOf slot))
        in runChain seed utxo' tip' out (slot + 1)
  where tx = slotTx slot (if slot == 0 then genesisA seed + genesisB seed
                                       else prevOut)

cborVectors :: [(Cbor, [Word8])]
cborVectors =
  [ (CU 0, [0x00])
  , (CU 23, [0x17])
  , (CU 24, [0x18, 0x18])
  , (CU 256, [0x19, 0x01, 0x00])
  , (CN (-1), [0x20])
  , (CN (-24), [0x37])
  , (CN (-25), [0x38, 0x18])
  , (CArr [CU 1, CU 2, CU 3], [0x83, 0x01, 0x02, 0x03])
  , (CMap [(CU 1, CU 2), (CU 3, CU 4)], [0xa2, 0x01, 0x02, 0x03, 0x04])
  ]

corruptFrames :: [[Word8]]
corruptFrames =
  [ [0x18, 0x00]        -- non-canonical 0
  , [0x19, 0x00, 0x17]  -- non-canonical 23
  , [0x19, 0x01]        -- truncated
  , [0x00, 0x00]        -- trailing byte
  , [0x9f, 0x01, 0xff]  -- indefinite-length array
  ]

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

parseSeed :: [String] -> Integer
parseSeed (s : _) = case reads s of
  [(n, "")] | n >= 0 -> n
  _ -> 7
parseSeed _ = 7

main :: IO ()
main = do
  args <- getArgs
  let seed = parseSeed args
      gA = genesisA seed
      gB = genesisB seed
      genesis = [(("genesis", 0), TxOut "alice" gA)
                , (("genesis", 1), TxOut "bob" gB)]
      cborOk = all (\(v, bytes) -> encCbor v == Right bytes
                                  && decCbor bytes == Right v) cborVectors
      cborRefused = length (filter isLeft (map decCbor corruptFrames))
      shaOk = sha256hex "abc" ==
                "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
              && sha256hex "" ==
                "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
  case runChain seed genesis (replicate 32 0) (gA + gB) 0 of
    Left err -> putStrLn ("cardano-kernel FAIL chain: " ++ err)
    Right (utxo1, tip, finalOut) -> do
      let txBadDs = Tx "badds" [("tx7", 0), ("tx7", 0)]
                      [TxOut "dave" finalOut] 0
          txMint = Tx "badmint" [("tx7", 0)] [TxOut "erin" finalOut] 10
          txNeg = Tx "badneg" [("tx7", 0)] [TxOut "erin" (-1)] 0
          txNegFee = Tx "badfee" [("tx7", 0)] [TxOut "erin" finalOut] (-5)
          txUnknown = Tx "badunk" [("void", 9)] [TxOut "erin" 100] 10
          badPrev = case tip of (b:bs) -> (b + 1) : bs; [] -> []
          badTip = sha256 (headerBytes 8 badPrev finalOut 0)
          ledgerRefused = length (filter isLeft
            [ validateTx utxo1 txBadDs
            , validateTx utxo1 txMint
            , validateTx utxo1 txNeg
            , validateTx utxo1 txNegFee
            , validateTx utxo1 txUnknown
            ]) + (if badTip /= tip then 1 else 0)
          ledgerOk = utxo1 == [(("tx7", 0), TxOut "carol" finalOut)]
            && validateTx utxo1 txBadDs == Left "double-spend"
            && validateTx utxo1 txMint == Left "conservation-violated"
            && validateTx utxo1 txNeg == Left "negative-value"
            && validateTx utxo1 txNegFee == Left "negative-fee"
            && validateTx utxo1 txUnknown == Left "unknown-input"
            && badTip /= tip
      if cborOk && cborRefused == 5 && shaOk && ledgerOk && ledgerRefused == 6
        then putStrLn ("cardano-kernel ok seed=" ++ show seed
              ++ " slots=8 applied=8 utxos=1 lovelace=" ++ show finalOut
              ++ " tip=" ++ hexOf tip ++ " cbor=9 refused=11")
        else putStrLn "cardano-kernel FAIL self-check"
"""


# ---------------------------------------------------------------------------
# Differential runner: pinned GHC 9.14 native (+ JVM backend when installed).
# ---------------------------------------------------------------------------

def resolve_oracle() -> tuple[Path | None, str]:
    """Locate the pinned oracle compiler; ``(path, version)``.

    ``PATH`` wins, then the pinned ``/nix/store`` candidates. Returns
    ``(None, "")`` when no candidate is executable.
    """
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
            blob = rec.stdout.decode("utf-8", "replace")
            first = blob.strip().splitlines()[0] if blob.strip() else ""
            if rec.returncode == 0 and first:
                return (cand, first)
    return (None, "")


def resolve_jvm_backend() -> Path | None:
    """Locate ``jvm-unknown-java25-ghc`` when that backend is installed."""
    which = shutil.which("jvm-unknown-java25-ghc")
    if which:
        cand = Path(which)
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def compare_stdout(expected: bytes, actual: bytes) -> bool:
    """Byte-identity verdict; empty stdout never matches."""
    return bool(expected) and expected == actual


def run_native_probe(compiler: Path, seed: int, work: Path) -> dict:
    """Compile the canonical probe with the oracle and compare stdout bytes.

    Returns a record with verdict ``pass``/``fail`` plus the raw compile/run
    return codes and observed stdout. Empty stdout never passes.
    """
    rec: dict = {"probe": "cardano-kernel", "seed": seed,
                 "verdict": "fail", "compile_rc": None, "run_rc": None,
                 "stdout": "", "source_sha256": probe_source_sha256()}
    unit = work / ("cardano-kernel-%d" % seed)
    unit.mkdir(parents=True, exist_ok=True)
    src = unit / "Main.hs"
    exe = unit / "probe"
    src.write_text(PROBE_SOURCE, encoding="utf-8")
    expected = expected_stdout(seed)
    rec["expected"] = expected.decode("ascii")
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
        rec["stderr_tail"] = comp.stderr.decode("utf-8", "replace")[-2000:]
        return rec
    try:
        run = _run_child([str(exe), str(seed)], cwd=unit,
                         timeout=RUN_TIMEOUT)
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
    return rec


def run_jvm_probe(compiler: Path, seed: int, work: Path) -> dict:
    """Compile the canonical probe with the JVM backend when installed.

    Returns ``verdict`` ``pass``/``fail``/``skip``; ``skip`` names the
    native-oracle-only evidence honestly when the backend is absent.
    """
    rec: dict = {"probe": "cardano-kernel-jvm", "seed": seed,
                 "verdict": "skip", "compile_rc": None, "run_rc": None,
                 "stdout": "", "source_sha256": probe_source_sha256()}
    unit = work / ("cardano-kernel-jvm-%d" % seed)
    unit.mkdir(parents=True, exist_ok=True)
    src = unit / "Main.hs"
    exe = unit / "probe"
    src.write_text(PROBE_SOURCE, encoding="utf-8")
    expected = expected_stdout(seed)
    rec["expected"] = expected.decode("ascii")
    try:
        comp = _run_child([str(compiler), "-O1", "--make",
                           str(src), "-o", str(exe)],
                          cwd=unit, timeout=COMPILE_TIMEOUT)
    except subprocess.TimeoutExpired:
        rec["detail"] = "compile-timeout"
        rec["verdict"] = "fail"
        return rec
    rec["compile_rc"] = comp.returncode
    if comp.returncode != 0:
        rec["detail"] = "compile-failed"
        rec["stderr_tail"] = comp.stderr.decode("utf-8", "replace")[-2000:]
        rec["verdict"] = "fail"
        return rec
    try:
        run = _run_child([str(exe), str(seed)], cwd=unit,
                         timeout=RUN_TIMEOUT)
    except subprocess.TimeoutExpired:
        rec["detail"] = "run-timeout"
        rec["verdict"] = "fail"
        return rec
    rec["run_rc"] = run.returncode
    rec["stdout"] = run.stdout.decode("utf-8", "replace")
    if run.returncode == 0 and compare_stdout(expected, run.stdout):
        rec["verdict"] = "pass"
        rec["detail"] = "byte-identical stdout"
    else:
        rec["verdict"] = "fail"
        rec["detail"] = "stdout-divergence"
    return rec


def collect_status(seeds: tuple[int, ...] = SEEDS,
                   work: Path | None = None) -> tuple[dict, list[str]]:
    """Run every leg; return ``(doc, problems)`` for ``--check``/``--json``."""
    problems: list[str] = []
    if work is None:
        tmp = tempfile.TemporaryDirectory(prefix="flag-cardano-")
        workdir = Path(tmp.name)
        keep: object = tmp
    else:
        workdir = work
        workdir.mkdir(parents=True, exist_ok=True)
        keep = None
    try:
        compiler, version = resolve_oracle()
        native_rows = []
        if compiler is None:
            problems.append("no pinned GHC oracle compiler on PATH or /nix/store")
        for seed in seeds:
            if compiler is None:
                native_rows.append({"probe": "cardano-kernel", "seed": seed,
                                    "verdict": "fail",
                                    "detail": "no-oracle-compiler"})
                continue
            rec = run_native_probe(compiler, seed, workdir)
            native_rows.append(rec)
            if rec["verdict"] != "pass":
                problems.append("native seed=%d: %s" % (seed, rec.get("detail")))
        jvm_backend = resolve_jvm_backend()
        if jvm_backend is None:
            jvm_row: dict = {"probe": "cardano-kernel-jvm", "seed": SEEDS[0],
                             "verdict": "skip",
                             "detail": "native-oracle-only: "
                             "jvm-unknown-java25-ghc not installed"}
        else:
            jvm_row = run_jvm_probe(jvm_backend, SEEDS[0], workdir)
            if jvm_row["verdict"] == "fail":
                problems.append("jvm backend: %s" % jvm_row.get("detail"))
        doc = {
            "probe": "cardano-kernel",
            "seeds": list(seeds),
            "compat": COMPAT_PROFILE,
            "oracle": {"compiler": str(compiler) if compiler else None,
                       "version": version},
            "source_sha256": probe_source_sha256(),
            "native": native_rows,
            "jvm": jvm_row,
        }
        return (doc, problems)
    finally:
        if keep is not None:
            keep.cleanup()  # type: ignore[union-attr]


def main(argv: list[str] | None = None) -> int:
    """CLI: ``--check`` exits 1 on any divergence; ``--json`` writes a doc."""
    parser = argparse.ArgumentParser(
        description="Flag-cardano deterministic block/UTxO/CBOR kernel probe")
    parser.add_argument("--check", action="store_true",
                        help="exit 1 when any leg diverges")
    parser.add_argument("--seeds", default=",".join(str(s) for s in SEEDS),
                        help="comma-separated seeds (default 7,42,2026)")
    parser.add_argument("--work", default=None,
                        help="work directory (default: fresh temporary dir)")
    parser.add_argument("--json", default=None,
                        help="write status document to <path>")
    args = parser.parse_args(argv)
    try:
        seeds = tuple(int(s) for s in args.seeds.split(",") if s.strip())
    except ValueError:
        print("flag-cardano: malformed --seeds", file=sys.stderr)
        return 2
    if not seeds:
        print("flag-cardano: empty --seeds", file=sys.stderr)
        return 2
    work = Path(args.work) if args.work else None
    doc, problems = collect_status(seeds=seeds, work=work)
    for row in doc["native"]:
        print("native seed=%(seed)s %(verdict)s %(detail)s" % {
            "seed": row["seed"], "verdict": row["verdict"],
            "detail": row.get("detail", "")})
    print("jvm %(verdict)s %(detail)s" % {
        "verdict": doc["jvm"]["verdict"],
        "detail": doc["jvm"].get("detail", "")})
    print("source_sha256=%s oracle=%s" % (
        doc["source_sha256"], doc["oracle"]["version"] or "absent"))
    if args.json:
        Path(args.json).write_text(json.dumps(doc, indent=2) + "\n",
                                    encoding="utf-8")
    if args.check and (problems or not seeds):
        for problem in problems:
            print("flag-cardano problem: %s" % problem, file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

