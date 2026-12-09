#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: WasmGC Tier-3 tail/WASI canonical LEB128 parity (w256-17).

Defect (owned files ``native-hs/wasmgc/WasmGcLeb128.hs``,
``native-hs/wasmgc/WasmGcVerifier.hs``,
``native-hs/wasmgc/WasmGcTailAndWasiAst.hs``): the byte verifier
accepted non-minimal (overlong) LEB128 immediates everywhere --
section lengths, vector counts, function/type/field indices,
``i32.const``/``i64.const`` payloads, and linear-memory limits --
because every parse site used the width-tolerant historic decoders.
The Wasm binary format requires minimal-width LEB128 (the spec
``binary-leb128`` suite rejects overlong immediates with ``integer
representation too long``, enforced by ``wasmtime compile``), so
bytes that verified clean here were rejected by every real engine:
a Tier-3 canonical-parity hole around ``return_call`` /
``return_call_ref`` / ``struct.get`` immediates and the WASI
linear-memory section.

Fix (See Note [Canonical LEB128 in the WasmGC verifier] in
``WasmGcLeb128``): five ``decode*Canonical`` entry points run the
matching historic decoder (identical truncation and overflow
diagnostics), then demand byte identity between the consumed input
and the minimal-width re-encoding, refusing anything else as
``leb128: non-canonical <codec>``. ``WasmGcVerifier`` parses every
byte-level immediate through the canonical decoders, and the
phase-2 section splicer (``WasmGcTailAndWasiAst``) frames section
lengths canonically too. Canonical emissions are byte-identical:
the writer already emits minimal widths, so all five emitters agree
exactly as before.

Triad (INV-QUAL-007):

* regression: the exact newly-rejected shapes (overlong section
  length, overlong ``return_call`` target / ``return_call_ref``
  type / ``struct.get`` field / ``i32.const`` immediates, overlong
  memory limits and memory section length) fail closed after the
  fix; the historic decoder is pinned accepting the overlong form
  to document the pre-fix acceptance;
* positive (+): the canonical Tier-3 tail module (direct
  ``return_call`` plus ``return_call_ref`` through ``ref.func``,
  ``struct.get`` over a boxed field) verifies at AST and byte
  level, the tail census reads ``(1, 1)``, canonical boundary
  values round-trip through every codec, all emitters stay
  byte-identical, and both phase-2 emissions (memory-only and the
  WASI ``fd_write`` bridge) verify;
* negative (-): every non-canonical width per codec, plus the
  pre-existing truncation/overflow framings, fail closed with the
  documented prefixes.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

# Pinned GHC (Makefile ``PINNED_GHC ?= ...``); ``$PINNED_GHC`` and
# ``PATH`` win when present.
PINNED_GHC_DEFAULT = (
    "/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

# Second compiler for the dual-GHC cleanliness leg: the pinned 9.14
# oracle when it is materialized, else the leg skips.
GHC914_DEFAULT = PINNED_GHC_DEFAULT

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w256-17 probe: WasmGC Tier-3 tail/WASI canonical LEB128 triad.
--
-- Exercises the canonical-LEB128 enforcement (See Note [Canonical
-- LEB128 in the WasmGC verifier] in 'WasmGcLeb128'): the Tier-3
-- tail module below (direct @return_call@, @return_call_ref@
-- through @ref.func@, @struct.get@ over a boxed field) verifies at
-- AST and byte level with census @(1, 1)@, while every overlong
-- encoding of a section length, count, index, const immediate, or
-- memory limit fails closed as @non-canonical@.
module Main (main) where

import Data.Bits ((.|.))
import Data.Int (Int32, Int64)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Word (Word8, Word32, Word64)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import WasmGcAst
import WasmGcBinaryWriter
  ( writeWasm
  , writeWasmBuilderB3
  , writeWasmCompact
  , writeWasmCompactB9
  , writeWasmEither
  )
import qualified WasmGcLeb128 as L
import WasmGcTailAndWasiAst
  ( Phase2Module (..)
  , addWasiBridge
  , countTailCalls
  , emitPhase2Bytes
  , onePageMemory
  , spliceMemorySection
  , wasiPhase2Config
  )
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)

-- ---------------------------------------------------------------------------
-- Canonical Tier-3 tail module
-- ---------------------------------------------------------------------------

-- | @0@: box struct with one immutable @i32@ field.
boxSub :: SubType
boxSub = SubType True [] (CT_Struct [FieldType False (ST_Val VT_I32)])

-- | @1@: void function type @[] -> []@.
voidSub :: SubType
voidSub = SubType True [] (CT_Func (FuncType [] []))

-- | @2@: getter type @[] -> [i32]@.
getISub :: SubType
getISub = SubType True [] (CT_Func (FuncType [] [VT_I32]))

-- | Flat indices: @0@ box struct, @1@ void, @2@ getter.
tailTypes :: [RecGroup]
tailTypes = [RecGroup [boxSub], RecGroup [voidSub], RecGroup [getISub]]

-- | Canonical Tier-3 tail module: a direct @return_call@, an
-- indirect @return_call_ref@ through @ref.func@ (covered by the
-- element segment), and a @struct.get@ over a boxed field.
tailMod :: WasmModule
tailMod =
  WasmModule
    { wmTypes = tailTypes
    , wmImports = []
    , wmFuncs =
        [ WasmFunc 1 [] [I_ReturnCall 1] "tail_direct"
        , WasmFunc 1 [] [I_RefFunc 0, I_ReturnCallRef 1] "tail_indirect"
        , WasmFunc 2 [] [I_I32Const 7, I_StructNew 0, I_StructGet 0 0] "box_get"
        ]
    , wmGlobals = []
    , wmExports = [ExpFunc "main" 0]
    , wmStart = Just 0
    , wmElems = [WasmElem [0]]
    , wmMems = []
    }

-- ---------------------------------------------------------------------------
-- Small helpers
-- ---------------------------------------------------------------------------

-- | True when the outcome is a refusal mentioning the fragment.
refusesWith :: Either String a -> String -> Bool
refusesWith (Left err) frag = frag `isInfixOf` err
refusesWith (Right _) _ = False

-- | Print one leg result.
check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

-- | Overlong two-byte form of a small (< 0x80) LEB128 value: decodes
-- to the same value through the historic decoders but is refused by
-- the canonical decoders.
widenU8 :: Word8 -> [Word8]
widenU8 v = [v .|. 0x80, 0x00]

-- | Replace the byte at the given offset with the given bytes.
spliceAt :: Int -> [Word8] -> ByteString -> ByteString
spliceAt off repl bs =
  BS.take off bs <> BS.pack repl <> BS.drop (off + 1) bs

-- | Reframe a body list as a code payload (canonical count and
-- entry sizes).
reassemble :: [ByteString] -> ByteString
reassemble bs =
  BS.pack (L.encodeU32 (fromIntegral (length bs)))
    <> BS.pack (concatMap (\b -> L.encodeU32 (fromIntegral (BS.length b)) ++ BS.unpack b) bs)

-- | Rebuild full bytes from section payloads, framing every section
-- length canonically and preserving order.
reframeSecs :: [(Word8, ByteString)] -> ByteString
reframeSecs secs =
  BS.take 8 goodBytes
    <> mconcat [BS.pack [sid] <> BS.pack (L.encodeU32 (fromIntegral (BS.length pay))) <> pay | (sid, pay) <- secs]
  where
    goodBytes = writeWasm tailMod

-- | Swap one section payload, keeping every other section identical.
withPayload :: Word8 -> ByteString -> [(Word8, ByteString)] -> [(Word8, ByteString)]
withPayload sid pay = map (\(s, p) -> if s == sid then (s, pay) else (s, p))

-- | Function bodies of the code section payload, in order.
codeBodies :: ByteString -> Either String [ByteString]
codeBodies pay = do
  (n, o1) <- L.decodeU32Canonical pay 0
  go o1 (fromIntegral n)
  where
    go :: Int -> Int -> Either String [ByteString]
    go _ 0 = Right []
    go off k = do
      (sz, o2) <- L.decodeU32Canonical pay off
      let body = BS.take (fromIntegral sz) (BS.drop o2 pay)
      rest <- go (o2 + fromIntegral sz) (k - 1)
      Right (body : rest)

-- | The code payload of canonical bytes, failing the leg otherwise.
getCodePay :: Either String ByteString
getCodePay = case splitSecs (writeWasm tailMod) of
  Left err -> Left err
  Right secs -> case lookup (10 :: Word8) secs of
    Nothing -> Left "no code section"
    Just pay -> Right pay

-- | Probe-local section splitter over canonical bytes: magic and
-- version, then @(section id, payload)@ pairs with each declared
-- length consumed exactly. Malformed input fails closed with a
-- @split:@ prefix. (Splits canonical emissions only; doctored
-- overlong framings go straight to 'verifyWasmGcBytes'.)
splitSecs :: ByteString -> Either String [(Word8, ByteString)]
splitSecs bs
  | BS.length bs < 8 = Left "split: input shorter than header"
  | BS.unpack (BS.take 4 bs) /= wasmMagic = Left "split: bad magic"
  | BS.unpack (BS.take 4 (BS.drop 4 bs)) /= wasmVersion = Left "split: bad version"
  | otherwise = go 8
  where
    go :: Int -> Either String [(Word8, ByteString)]
    go off
      | off == BS.length bs = Right []
      | off > BS.length bs = Left "split: section offset past end"
      | otherwise = do
          let sid = BS.index bs off
          (len, afterLen) <- L.decodeU32Canonical bs (off + 1)
          let end = afterLen + fromIntegral len
          if end > BS.length bs
            then Left "split: section payload overrun"
            else do
              rest <- go end
              Right ((sid, BS.take (fromIntegral len) (BS.drop afterLen bs)) : rest)

-- ---------------------------------------------------------------------------
-- AST and decoder legs
-- ---------------------------------------------------------------------------

-- | AST legs: canonical module shape, decoder round-trips, and the
-- pinned pre-fix acceptance of the historic decoder.
astLegs :: IO [Bool]
astLegs =
  sequence
    [ check "positive/canonical-tail-module-verifies"
        (case verifyWasmModule tailMod of
          Right _ -> True
          Left _ -> False),
      check "positive/tail-census-one-direct-one-ref"
        (countTailCalls tailMod == (1, 1)),
      check "positive/canonical-decodes-roundtrip"
        (and
          [ L.decodeU32Canonical (BS.pack (L.encodeU32 v)) 0 == Right (v, length (L.encodeU32 v))
          | v <- [0, 1, 127, 128, 300, 16383, 16384, 2097151, 2097152, 268435455, 268435456, maxBound :: Word32]
          ]
          && and
            [ L.decodeS32Canonical (BS.pack (L.encodeS32 v)) 0 == Right (v, length (L.encodeS32 v))
            | v <- [0, 1, -1, 63, 64, -64, -65, 127, 128, -129, minBound, maxBound :: Int32]
            ]
          && and
            [ L.decodeS64Canonical (BS.pack (L.encodeS64 v)) 0 == Right (v, length (L.encodeS64 v))
            | v <- [0, 1, -1, 63, -64, 4611686018427387904, -4611686018427387904, minBound, maxBound :: Int64]
            ]
          && and
            [ L.decodeS33Canonical (BS.pack (L.encodeS33 v)) 0 == Right (v, length (L.encodeS33 v))
            | v <- [0, -1, -2, -100, 5, 2147483647, -4294967296 :: Integer]
            ]
          && and
            [ L.decodeU64Canonical (BS.pack (L.encodeU64 v)) 0 == Right (v, length (L.encodeU64 v))
            | v <- [0, 1, 127, 128, maxBound :: Word64]
            ]),
      check "regression/old-decoder-accepted-overlong"
        (L.decodeU32 (BS.pack [0x80, 0x00]) 0 == Right (0 :: Word32, 2)),
      check "negative/non-canonical-u32-refused"
        (all
          (\bs -> refusesWith (L.decodeU32Canonical bs 0) "non-canonical u32")
          [ BS.pack [0x80, 0x00]
          , BS.pack [0x81, 0x00]
          , BS.pack [0x80, 0x80, 0x00]
          , BS.pack [0xFF, 0xFF, 0xFF, 0xFF, 0x00]
          ]),
      check "negative/non-canonical-u64-refused"
        (refusesWith (L.decodeU64Canonical (BS.pack [0x80, 0x00]) 0) "non-canonical u64"),
      check "negative/non-canonical-s32-refused"
        (all
          (\bs -> refusesWith (L.decodeS32Canonical bs 0) "non-canonical s32")
          [BS.pack [0xFF, 0x7F], BS.pack [0x80, 0x00]]),
      check "negative/non-canonical-s64-refused"
        (refusesWith
          (L.decodeS64Canonical (BS.pack (replicate 9 0x80 ++ [0x00])) 0)
          "non-canonical s64"),
      check "negative/non-canonical-s33-refused"
        (refusesWith (L.decodeS33Canonical (BS.pack [0x80, 0x00]) 0) "non-canonical s33"),
      check "negative/truncated-decode-still-truncated"
        (refusesWith (L.decodeU32Canonical BS.empty 0) "truncated"
          && refusesWith (L.decodeU32Canonical (BS.pack [0x80]) 0) "truncated"),
      check "negative/overlong-width-still-overlong"
        (refusesWith (L.decodeU32Canonical (BS.pack (replicate 5 0x80 ++ [0x00])) 0) "overlong u32"),
      check "negative/u32-overflow-still-overflow"
        (refusesWith
          (L.decodeU32Canonical (BS.pack [0xFF, 0xFF, 0xFF, 0xFF, 0x1F]) 0)
          "u32 overflow")
    ]

-- ---------------------------------------------------------------------------
-- Byte-level legs
-- ---------------------------------------------------------------------------

-- | Byte legs over the canonical emission: emitter agreement plus
-- one overlong-immediate surgery per Tier-3 shape.
byteLegs :: ByteString -> IO [Bool]
byteLegs goodBytes =
  sequence
    [ check "positive/emitted-bytes-verify"
        (case verifyWasmGcBytes goodBytes of
          Right _ -> True
          Left _ -> False),
      check "positive/emitters-agree-byte-identical"
        (case (writeWasmEither tailMod, writeWasmCompact tailMod, writeWasmCompactB9 tailMod, writeWasmBuilderB3 tailMod) of
          (Right a, Right b, Right c, Right d) -> a == goodBytes && b == goodBytes && c == goodBytes && d == goodBytes
          _ -> False),
      check "regression/overlong-section-length-refused"
        (refusesWith
          (verifyWasmGcBytes (spliceAt 9 (widenU8 (BS.index goodBytes 9)) goodBytes))
          "non-canonical"),
      check "regression/overlong-return_call-target-refused"
        (case getCodePay of
          Left _ -> False
          Right pay -> case codeBodies pay of
            Left _ -> False
            Right [b0, x1, x2]
              | b0 == BS.pack [0x00, 0x12, 0x01, 0x0B] ->
                  case splitSecs goodBytes of
                    Left _ -> False
                    Right secs ->
                      let newPay = reassemble [spliceAt 2 (widenU8 0x01) b0, x1, x2]
                      in refusesWith (verifyWasmGcBytes (reframeSecs (withPayload 10 newPay secs))) "non-canonical"
            Right _ -> False),
      check "regression/overlong-return_call_ref-type-refused"
        (case getCodePay of
          Left _ -> False
          Right pay -> case codeBodies pay of
            Left _ -> False
            Right [x0, b1, x2]
              | b1 == BS.pack [0x00, 0xD2, 0x00, 0x15, 0x01, 0x0B] ->
                  case splitSecs goodBytes of
                    Left _ -> False
                    Right secs ->
                      let newPay = reassemble [x0, spliceAt 4 (widenU8 0x01) b1, x2]
                      in refusesWith (verifyWasmGcBytes (reframeSecs (withPayload 10 newPay secs))) "non-canonical"
            Right _ -> False),
      check "regression/overlong-struct_get-field-refused"
        (case getCodePay of
          Left _ -> False
          Right pay -> case codeBodies pay of
            Left _ -> False
            Right [x0, x1, b2]
              | b2 == BS.pack [0x00, 0x41, 0x07, 0xFB, 0x00, 0x00, 0xFB, 0x02, 0x00, 0x00, 0x0B] ->
                  case splitSecs goodBytes of
                    Left _ -> False
                    Right secs ->
                      let newPay = reassemble [x0, x1, spliceAt 9 (widenU8 0x00) b2]
                      in refusesWith (verifyWasmGcBytes (reframeSecs (withPayload 10 newPay secs))) "non-canonical"
            Right _ -> False),
      check "regression/overlong-i32const-refused"
        (case getCodePay of
          Left _ -> False
          Right pay -> case codeBodies pay of
            Left _ -> False
            Right [x0, x1, b2]
              | BS.take 3 b2 == BS.pack [0x00, 0x41, 0x07] ->
                  case splitSecs goodBytes of
                    Left _ -> False
                    Right secs ->
                      let newPay = reassemble [x0, x1, spliceAt 2 (widenU8 0x07) b2]
                      in refusesWith (verifyWasmGcBytes (reframeSecs (withPayload 10 newPay secs))) "non-canonical"
            Right _ -> False),
      check "negative/empty-input-refused"
        (refusesWith (verifyWasmGcBytes BS.empty) "input shorter than header"),
      check "negative/bad-magic-refused"
        (refusesWith (verifyWasmGcBytes (BS.cons 0x01 (BS.drop 1 goodBytes))) "bad magic"),
      check "negative/truncated-section-length-refused"
        (refusesWith (verifyWasmGcBytes (BS.take 9 goodBytes)) "truncated u32")
    ]

-- ---------------------------------------------------------------------------
-- Phase-2 (WASI/memory) legs
-- ---------------------------------------------------------------------------

-- | Phase-2 legs: canonical memory and WASI-bridge emissions verify,
-- while overlong memory framings fail closed.
phase2Legs :: ByteString -> IO [Bool]
phase2Legs goodBytes = do
  let memOnly = emitPhase2Bytes (Phase2Module tailMod [onePageMemory])
      wasiBytes = do
        bridged <- addWasiBridge wasiPhase2Config tailMod
        emitPhase2Bytes (Phase2Module bridged [onePageMemory])
  sequence
    [ check "positive/memory-only-phase2-verifies"
        (case memOnly of
          Right bs -> case verifyWasmGcBytes bs of
            Right _ -> True
            Left _ -> False
          Left _ -> False),
      check "positive/wasi-phase2-emission-verifies"
        (case wasiBytes of
          Right bs -> case verifyWasmGcBytes bs of
            Right _ -> True
            Left _ -> False
          Left _ -> False),
      check "regression/overlong-memory-limits-refused"
        (case memOnly of
          Left _ -> False
          Right bs -> case splitSecs bs of
            Left _ -> False
            Right secs -> case lookup (5 :: Word8) secs of
              Just pay
                | pay == BS.pack [0x01, 0x01, 0x01, 0x01] ->
                    refusesWith
                      (verifyWasmGcBytes
                        (BS.take 8 bs
                          <> mconcat
                            [ BS.pack [sid]
                                <> BS.pack (L.encodeU32 (fromIntegral (BS.length p)))
                                <> p
                            | (sid, p) <- withPayload 5 (spliceAt 2 (widenU8 0x01) pay) secs
                            ]))
                      "non-canonical"
              _ -> False),
      check "regression/overlong-memory-section-length-refused"
        (case memOnly of
          Left _ -> False
          Right bs -> case splitSecs bs of
            Left _ -> False
            Right secs -> case lookup (5 :: Word8) secs of
              Just pay ->
                refusesWith
                  (verifyWasmGcBytes
                    (BS.take 8 bs
                      <> mconcat
                        [ if sid == 5
                            then BS.pack [sid] <> BS.pack (widenU8 (fromIntegral (BS.length pay))) <> p
                            else BS.pack [sid] <> BS.pack (L.encodeU32 (fromIntegral (BS.length p))) <> p
                        | (sid, p) <- secs
                        ]))
                  "non-canonical"
              _ -> False),
      check "negative/splice-truncated-input-fails-closed"
        (refusesWith (spliceMemorySection [onePageMemory] (BS.take 7 goodBytes)) "shorter than header")
    ]

-- ---------------------------------------------------------------------------
-- Entry points
-- ---------------------------------------------------------------------------

-- | Full suite: AST legs, byte legs, phase-2 legs, then write the
-- good emission for the file-level matrix.
suite :: IO ()
suite = do
  a <- astLegs
  let goodBytes = writeWasm tailMod
  b <- byteLegs goodBytes
  c <- phase2Legs goodBytes
  mOut <- lookupEnv "W256_WASM_OUT"
  let outPath = case mOut of
        Just p -> p
        Nothing -> "/tmp/w256-good.wasm"
  BS.writeFile outPath goodBytes
  putStrLn ("bytes " ++ outPath ++ " " ++ show (BS.length goodBytes))
  if and (a ++ b ++ c)
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w256 canonical LEB128"
      exitFailure

-- | Verify one file's bytes.
doVerify :: FilePath -> IO ()
doVerify path = do
  bs <- BS.readFile path
  case verifyWasmGcBytes bs of
    Right s ->
      putStrLn ("VERIFY-OK types=" ++ show (sumTypeCount s) ++ " funcs=" ++ show (sumFuncCount s))
    Left err -> putStrLn ("VERIFY-FAIL " ++ err)

-- | Dispatch.
main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> suite
    ["--verify", path] -> doVerify path
    _ -> do
      hPutStrLn stderr "usage: probe [--verify FILE]"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/old-decoder-accepted-overlong",
    "PASS regression/overlong-section-length-refused",
    "PASS regression/overlong-return_call-target-refused",
    "PASS regression/overlong-return_call_ref-type-refused",
    "PASS regression/overlong-struct_get-field-refused",
    "PASS regression/overlong-i32const-refused",
    "PASS regression/overlong-memory-limits-refused",
    "PASS regression/overlong-memory-section-length-refused",
)

POSITIVE_LINES = (
    "PASS positive/canonical-tail-module-verifies",
    "PASS positive/tail-census-one-direct-one-ref",
    "PASS positive/canonical-decodes-roundtrip",
    "PASS positive/emitted-bytes-verify",
    "PASS positive/emitters-agree-byte-identical",
    "PASS positive/memory-only-phase2-verifies",
    "PASS positive/wasi-phase2-emission-verifies",
)

NEGATIVE_LINES = (
    "PASS negative/non-canonical-u32-refused",
    "PASS negative/non-canonical-u64-refused",
    "PASS negative/non-canonical-s32-refused",
    "PASS negative/non-canonical-s64-refused",
    "PASS negative/non-canonical-s33-refused",
    "PASS negative/truncated-decode-still-truncated",
    "PASS negative/overlong-width-still-overlong",
    "PASS negative/u32-overflow-still-overflow",
    "PASS negative/empty-input-refused",
    "PASS negative/bad-magic-refused",
    "PASS negative/truncated-section-length-refused",
    "PASS negative/splice-truncated-input-fails-closed",
)

# Strict per-module GHC flags: the probe and every owned module it
# pulls in must compile clean.
GHC_FLAGS = (
    "--make", "-j4", "-O0", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
    "-Wmissing-export-lists",
    "-hide-all-packages",
    "-package", "base", "-package", "bytestring",
    "-package", "containers",
    "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg",
)


def _ghc() -> str | None:
    """Resolve the primary GHC, or None (real legs skip)."""
    candidates = [os.environ.get("PINNED_GHC"), shutil.which("ghc"),
                  PINNED_GHC_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _ghc914() -> str | None:
    """Resolve the pinned 9.14 oracle GHC, or None (leg skips)."""
    cand = os.environ.get("PINNED_GHC_914", GHC914_DEFAULT)
    if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
        # The primary GHC already covers 9.14 when it *is* 9.14; the
        # second build is only interesting for a different compiler.
        primary = _ghc()
        if primary and Path(primary).resolve() == Path(cand).resolve():
            return None
        return cand
    return None


def _build_probe(ghc: str, tmp: Path, tag: str) -> tuple[Path, subprocess.CompletedProcess[str]]:
    """Write the probe and build it ``-Wall -Werror`` clean."""
    src = tmp / f"MbW256Tier3Probe{tag}.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / f"obj{tag}"
    objdir.mkdir()
    binary = tmp / f"probe{tag}"
    build = subprocess.run(
        [ghc, *GHC_FLAGS, str(src), "-outputdir", str(objdir),
         "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    return binary, build


def _run_probe(binary: Path, tmp: Path, tag: str) -> tuple[subprocess.CompletedProcess[str], Path]:
    env = dict(os.environ)
    wasm_out = tmp / f"w256-good{tag}.wasm"
    env["W256_WASM_OUT"] = str(wasm_out)
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
        env=env,
    )
    return run, wasm_out


def _probe_file(binary: Path, mode: str, path: Path) -> str:
    run = subprocess.run(
        [str(binary), mode, str(path)], capture_output=True, text=True,
        timeout=120,
    )
    assert run.returncode == 0, f"probe {mode} crashed on {path.name}"
    return (run.stdout + run.stderr).strip()


class MbW256WasmGcTier3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        cls.ghc = ghc
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.probe, cls.probe_build = _build_probe(ghc, tmp, "")
        cls.probe914_build = None
        if cls.probe_build.returncode != 0:
            cls.probe_run = cls.probe_build
            cls.probe_out = (cls.probe_build.stdout
                             + cls.probe_build.stderr)
            cls.wasm_path = tmp / "w256-good-missing.wasm"
            return
        cls.probe_run, cls.wasm_path = _run_probe(cls.probe, tmp, "")
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr
        ghc914 = _ghc914()
        if ghc914 is None:
            return
        _probe914, cls.probe914_build = _build_probe(ghc914, tmp, "-914")

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- regression: the exact newly-rejected shapes -------------------

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed (hardened modules not -Wall -Werror "
            f"clean):\n{self.probe_build.stderr[-4000:]}")

    def test_probe_builds_914_clean(self) -> None:
        if self.probe914_build is None:
            self.skipTest("no second GHC 9.14 oracle available")
        assert self.probe914_build is not None
        self.assertEqual(
            self.probe914_build.returncode, 0,
            msg="probe build failed with GHC 9.14 "
            f"(foldl' import form?):\n{self.probe914_build.stderr[-4000:]}")

    def test_probe_runs_green(self) -> None:
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg=f"probe failed:\n{self.probe_out[-4000:]}")

    def test_regression_legs(self) -> None:
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- positive (+) --------------------------------------------------

    def test_positive_legs(self) -> None:
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- negative (-) --------------------------------------------------

    def test_negative_legs(self) -> None:
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- emitted bytes validate through the file path ------------------

    def test_bytes_emitted(self) -> None:
        self.assertTrue(
            self.wasm_path.is_file(), msg="probe did not emit good bytes")
        self.assertGreater(self.wasm_path.stat().st_size, 8)
        self.assertTrue(
            any(line.startswith("bytes ") for line in
                self.probe_out.splitlines()),
            msg="probe did not report its emission")

    def test_file_matrix_good(self) -> None:
        out = _probe_file(self.probe, "--verify", self.wasm_path)
        self.assertIn("VERIFY-OK types=3 funcs=3", out)

    def test_file_matrix_truncated(self) -> None:
        good = self.wasm_path.read_bytes()
        tmp = self.wasm_path.parent
        cases = {
            "empty": (b"", "VERIFY-FAIL"),
            "trunc7": (good[:7], "VERIFY-FAIL"),
            "sidonly": (good[:9], "VERIFY-FAIL truncated"),
            "fullminus1": (good[:-1], "VERIFY-FAIL"),
            "badmagic": (b"\x01" + good[1:], "VERIFY-FAIL bad magic"),
        }
        for name, (blob, verify_frag) in cases.items():
            with self.subTest(case=name):
                path = tmp / f"w256-{name}.wasm"
                path.write_bytes(blob)
                verify_out = _probe_file(self.probe, "--verify", path)
                self.assertIn("VERIFY-FAIL", verify_out)
                for frag in verify_frag.split()[1:]:
                    self.assertIn(frag, verify_out)


if __name__ == "__main__":
    unittest.main()


