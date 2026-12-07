#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: WasmGC JSFFI callback-table capacity bounds (w184).

Defects (owned files ``native-hs/wasmgc/WasmGcCallbackTable.hs`` and
``native-hs/wasmgc/WasmGcJsFfiLower.hs``): two fail-open capacity
dimensions around the sealed ``funcref`` callback table.

* ``checkCallbackTable`` bounded the budget, the committed size and
  the entry vector, but not the signature vector: a table with 2000
  signatures, zero entries and budget 16 was admitted as ``Right ()``,
  yet every signature materializes verbatim in the module type
  section.  Fixed by refusing a signature vector longer than
  ``maxCallbackBudget`` (See Note [Signature vector capacity bound]).
* ``lowerModuleWith`` emitted an unbounded ``ref.func`` element
  segment (the sealed table contents) with raw ``fromIntegral``
  index conversions: a job whose body mentioned 1500 ``ref.func``
  targets lowered to a module no admissible table could ever hold.
  Fixed by refusing an element segment past ``maxCallbackBudget``
  and guarding total function indices on ``Integer`` against
  32-bit wraparound (See Note [Lowering capacity bounds]).

Type-signature mismatch refusal (body against declaration,
re-export against import, ``call_indirect`` site against function,
unknown type indices) and total ``-Wall -Werror`` handling were
audited and hold; the triad pins them alongside the fixes.

Triad (INV-QUAL-007), self-contained Haskell probe over the pure
slice (no benchmark emitters, INV-TEST-004 scope discipline):

* regression: byte-pinned callback-table/entry/signature goldens
  plus the pinned lowering shape (export index 11, 11 imports, one
  element entry, 11-group layout, job signature at index 10);
* positive (+): table round-trips, in-budget grows, matching
  ``call_indirect`` dispatches, valid re-entry, B3-twin agreement,
  valid lowering under both async modes, at-budget boundaries;
* negative (-): over-budget signature vectors and element segments,
  over-budget grows, raw token leaks, type-index and declaration
  signature mismatches, uninterruptible re-entry, null-trap bypass,
  truncated/malformed bytes -- every leg fail-closed with its
  slice prefix.

Failing-first evidence: against the pre-fix sources the new
``negative/sig-vector-above-budget`` and
``negative/elem-segment-above-budget`` legs report ``FAIL``
(over-budget shapes admitted as ``Right``); after the fix all legs
pass.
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
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

# Mandated make binary (realized store path); ``PATH`` make is the
# fallback.
MANDATED_MAKES = (
    "/nix/store/306s97mvw5slpgg7hnb26xy37d4hy0k0-gnumake-4.4.1/bin/make",
    "/nix/store/531m4zdqgpmnqnfqi19y3lj4kh98yy0-gnumake-4.4.1/bin/make",
)

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w184 probe: WasmGC JSFFI callback-table capacity bounds and
-- type-signature mismatch refusal triad.
module Main (main) where

import Data.List (isPrefixOf, nub)
import Data.Word (Word8, Word32)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcAst
import WasmGcCallbackTable
import WasmGcJsFfiAst
import WasmGcJsFfiLower

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | The canonical signatures: @[i32] -> [i32]@ plus
-- @[funcref] -> [externref]@.
fixtureSig0 :: CbSig
fixtureSig0 = CbSig [CbI32] [CbI32]

-- | The second canonical signature: the trampoline entry shape.
fixtureSig1 :: CbSig
fixtureSig1 = CbSig [CbFuncref] [CbExternref]

-- | Both canonical signatures in canonical order.
fixtureSigs :: [CbSig]
fixtureSigs = [fixtureSig0, fixtureSig1]

-- | The canonical sealed entries: dense indices 0-1 with sealed
-- tokens 7 and 9.
fixtureEntry0 :: CallbackEntry
fixtureEntry0 = CallbackEntry 0 0 (TokSealed 7)

-- | The second canonical entry: the trampoline target.
fixtureEntry1 :: CallbackEntry
fixtureEntry1 = CallbackEntry 1 1 (TokSealed 9)

-- | The canonical callback table: two signatures, two sealed
-- entries, committed size 2, capability budget 16.
fixtureTable :: CallbackTable
fixtureTable = CallbackTable fixtureSigs [fixtureEntry0, fixtureEntry1] 2 16

-- | Byte-pinned golden table bytes for 'fixtureTable'.
goldenTableHex :: String
goldenTableHex = "4342543102017f017f0170016f0200000007010100090210"

-- | Byte-pinned golden entry bytes for the fixture sealed entry.
goldenEntryHex :: String
goldenEntryHex = "00000007"

-- | Byte-pinned golden signature bytes for @[i32] -> [i32]@.
goldenSigHex :: String
goldenSigHex = "017f017f"

-- | Decode a hex string to bytes.  A dangling nibble maps to zero so
-- the function stays total (goldens are even-length valid hex).
fromHex :: String -> [Word8]
fromHex [] = []
fromHex (hi : lo : rest) = (hexVal hi * 16 + hexVal lo) : fromHex rest
fromHex [_] = [0]

-- | Decode one hex digit; anything outside @[0-9a-fA-F]@ maps to
-- zero so the function stays total.
hexVal :: Char -> Word8
hexVal ch
  | ch >= '0' && ch <= '9' = fromIntegral (fromEnum ch - fromEnum '0')
  | ch >= 'a' && ch <= 'f' = fromIntegral (10 + fromEnum ch - fromEnum 'a')
  | ch >= 'A' && ch <= 'F' = fromIntegral (10 + fromEnum ch - fromEnum 'A')
  | otherwise = 0

-- | The tiny valid JSFFI job: one unsafe import plus one defined
-- export whose body references its own function index.
jsImport :: JsImportDecl
jsImport = JsImportDecl "getVal" "f($1)" JsUnsafe [JT_Int] (JT_IO JT_Int)

-- | The job signature: @[i32] -> [i32]@.
jsSig :: FuncType
jsSig = FuncType [VT_I32] [VT_I32]

-- | The defined export declaration: JS-visible @myCb@.
jsExport :: JsExportDecl
jsExport = JsExportDecl "myCb" "myCb" [JT_Int] (JT_IO JT_Int)

-- | Export function index under 'lowerConfig': 1 import + 10
-- @wasm:js-string@ builtins, so the defined function lands at 11.
jsFuncIdx :: Word32
jsFuncIdx = 11

-- | The export body: a nested 'ref.func' plus a drop and the
-- identity return.
jsBody :: [Instr]
jsBody = [I_RefFunc jsFuncIdx, I_Drop, I_LocalGet 0]

-- | The backing defined function for 'jsExport'.
jsFunc :: HsFunc
jsFunc = HsFunc "myCb" jsSig jsBody

-- | The tiny valid lowering job.
validJob :: Either String LowerResult
validJob = lowerModule lowerConfig [jsImport] [(jsExport, jsFunc)] []

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- | True when the refusal carries the wanted slice prefix.
isRefusal :: String -> Either String a -> Bool
isRefusal prefix (Left err) = prefix `isPrefixOf` err
isRefusal _ (Right _) = False

-- | Forget a successful value; keeps heterogeneous refusal batches at
-- a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

-- | Record one named result; failures print to stdout and fail the run.
check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

-- ---------------------------------------------------------------------------
-- Main triad
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  let goldenTable = BS.pack (fromHex goldenTableHex)
      goldenEntry = BS.pack (fromHex goldenEntryHex)
      goldenSig = BS.pack (fromHex goldenSigHex)
  results <-
    sequence
      [ check "regression/callback-table-bytes"
          (BS.pack (encodeCallbackTable fixtureTable) == goldenTable)
      , check "regression/entry-bytes"
          (BS.pack (encodeEntry fixtureEntry0) == goldenEntry)
      , check "regression/sig-bytes"
          (BS.pack (encodeSig fixtureSig0) == goldenSig)
      , check "regression/jsffi-lowering-shape" loweringShapeOk
      , check "positive/table-roundtrip" tableRoundtripOk
      , check "positive/valid-grow-within-budget" validGrowOk
      , check "positive/valid-call-indirect-dispatch" validDispatchOk
      , check "positive/valid-reentry-trampoline" validReentryOk
      , check "positive/b3-twins-agree" b3AgreeOk
      , check "positive/jsffi-lowering-admits" loweringAdmitsOk
      , check "positive/boundary-at-budget" boundaryOk
      , check "negative/sig-vector-above-budget" sigVectorBoundOk
      , check "negative/elem-segment-above-budget" elemBoundOk
      , check "negative/grow-above-budget" growBoundOk
      , check "negative/raw-token-leak" tokenLeakOk
      , check "negative/mismatched-type-index" typeMismatchOk
      , check "negative/jsffi-sig-mismatch" jsffiMismatchOk
      , check "negative/uninterruptible-reentry" uninterruptibleOk
      , check "negative/null-trap-bypass" nullBypassOk
      , check "negative/truncated-table-bytes"
          (all (isRefusal "callback-table:")
            (truncRefusals goldenTable goldenEntry goldenSig))
      ]
  if and results
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w184 wasmgc jsffi triad"
      exitFailure

-- | The valid job lowers to one import binding, one export at index
-- 11 (1 import + 10 builtins), one function, one element entry for
-- the nested 'ref.func', and an 11-group deterministic layout whose
-- job signature sits at flattened index 10 (u16 array + 9 unique
-- builtin signatures first).
loweringShapeOk :: Bool
loweringShapeOk = case validJob of
  Left _ -> False
  Right lr ->
    map jibHsName (lrImports lr) == ["getVal"]
      && map jebFuncIdx (lrExports lr) == [jsFuncIdx]
      && length (wmImports (lrModule lr)) == 11
      && length (wmFuncs (lrModule lr)) == 1
      && wmElems (lrModule lr) == [WasmElem [jsFuncIdx]]
      && length (flattenTypes (tlGroups (lrLayout lr))) == 11
      && tlSigIdxOf (lrLayout lr) jsSig == Just 10
      && tlSigIdxOfB3 (lrLayout lr) jsSig == Just 10

-- | The golden table decodes back and re-encodes byte-identically.
tableRoundtripOk :: Bool
tableRoundtripOk =
  decodeCallbackTable (BS.pack (encodeCallbackTable fixtureTable))
    == Right fixtureTable

-- | Grows within budget admit (including growing exactly to the
-- budget and the empty grow); the canonical table descriptor checks
-- clean.
validGrowOk :: Bool
validGrowOk =
  growCallbackTable fixtureTable 4 == Right 6
    && growCallbackTable fixtureTable 0 == Right 2
    && growCallbackTable fixtureTable 14 == Right 16
    && checkCallbackTable fixtureTable == Right ()
    && checkCallbackTable (CallbackTable [] [] 0 0) == Right ()

-- | Matching type indices, canonical lookups, and guarded null
-- targets admit.
validDispatchOk :: Bool
validDispatchOk =
  checkCallIndirect fixtureSigs 0 0 == Right ()
    && checkCallIndirect fixtureSigs 1 1 == Right ()
    && checkDispatchNull (Just 0) False == Right ()
    && checkDispatchNull Nothing True == Right ()

-- | Sealed tokens admit re-entry into unmasked or interruptible
-- frames and report the verified token id.
validReentryOk :: Bool
validReentryOk =
  checkReentry CbUnmasked (TokSealed 7) == Right 7
    && checkReentry CbMaskedInterruptible (TokSealed 9) == Right 9
    && checkTokenSealed (TokSealed 9) == Right 9
    && tokenId (TokSealed 7) == 7

-- | The valid job admits under both async modes, nested 'ref.func'
-- bodies surface in the element segment, and layout lookups hit.
loweringAdmitsOk :: Bool
loweringAdmitsOk =
  case validJob of
    Left _ -> False
    Right _ -> True
      && case lowerModule lowerConfig { lcAsync = AsyncContStack }
                [jsImport] [(jsExport, jsFunc)] [] of
        Left _ -> False
        Right lr -> stepPresent lr
      && fmap (`tlSigIdxOfB3` jsSig) (fmap lrLayout validJob)
          == fmap (`tlSigIdxOf` jsSig) (fmap lrLayout validJob)
  where
    stepPresent :: LowerResult -> Bool
    stepPresent lr = case tlStepIdx (lrLayout lr) of
      Just _ -> True
      Nothing -> False

-- | Boundary shapes admit: exactly 'maxCallbackBudget' signatures
-- with an empty table, and exactly 'maxCallbackBudget' element
-- entries in a lowered job.
boundaryOk :: Bool
boundaryOk =
  checkCallbackTable (CallbackTable sigs1024 [] 0 1024) == Right ()
    && case lowerModule lowerConfig [jsImport]
              [(jsExport, HsFunc "myCb" jsSig body1024)] [] of
        Left _ -> False
        Right lr -> wmElems (lrModule lr) == [WasmElem [0 .. 1023]]
  where
    sigs1024 :: [CbSig]
    sigs1024 = [CbSig (replicate k CbI32) [CbI32] | k <- [0 .. 1023]]
    body1024 :: [Instr]
    body1024 = [I_RefFunc (fromIntegral i) | i <- [0 .. 1023 :: Int]]

-- | Signature vectors past the maximum table bound are refused,
-- directly and through decode-then-check framing.
sigVectorBoundOk :: Bool
sigVectorBoundOk =
  all (isRefusal "callback-table:")
    [ asUnit (checkCallbackTable (CallbackTable sigs1025 [] 0 1025))
    , asUnit (checkCallbackTable (CallbackTable sigs2000 [] 0 16))
    , asUnit (checkCallbackTable (CallbackTable sigs1025 [] 0 16))
    , asUnit decoded2000Checked
    ]
  where
    sigs1025 :: [CbSig]
    sigs1025 = [CbSig (replicate k CbI32) [CbI32] | k <- [0 .. 1024]]
    sigs2000 :: [CbSig]
    sigs2000 = [CbSig (replicate k CbI32) [CbI32] | k <- [0 .. 1999]]
    decoded2000Checked :: Either String ()
    decoded2000Checked = case decodeCallbackTable
        (BS.pack (encodeCallbackTable (CallbackTable sigs2000 [] 0 16))) of
      Left err -> Left err
      Right table -> checkCallbackTable table

-- | Element segments past the callback capability budget are refused
-- at lowering time, at the budget+1 boundary and far above it.
elemBoundOk :: Bool
elemBoundOk =
  all (isRefusal "jsffi:")
    [ asUnit (lowerModule lowerConfig [jsImport]
        [(jsExport, HsFunc "myCb" jsSig body1025)] [])
    , asUnit (lowerModule lowerConfig [jsImport]
        [(jsExport, HsFunc "myCb" jsSig body1500)] [])
    ]
  where
    body1025 :: [Instr]
    body1025 = [I_RefFunc (fromIntegral i) | i <- [0 .. 1024 :: Int]]
    body1500 :: [Instr]
    body1500 = [I_RefFunc (fromIntegral i) | i <- [0 .. 1499 :: Int]]

-- | Grows past the budget, commits past the budget, budgets past the
-- maximum bound, and entries past the committed size are refused.
growBoundOk :: Bool
growBoundOk =
  all (isRefusal "callback-table:")
    [ asUnit (growCallbackTable fixtureTable 15)
    , asUnit (growCallbackTable fixtureTable (maxBound - 1))
    , asUnit (checkCallbackTable
        (CallbackTable fixtureSigs [fixtureEntry0, fixtureEntry1] 2 2048))
    , asUnit (checkCallbackTable
        (CallbackTable fixtureSigs [fixtureEntry0, fixtureEntry1] 17 16))
    , asUnit (checkCallbackTable
        (CallbackTable fixtureSigs [fixtureEntry0, fixtureEntry1] 1 16))
    , asUnit (checkCallbackTable
        (CallbackTable fixtureSigs [fixtureEntry1] 2 16))
    , asUnit (checkCallbackTable
        (CallbackTable fixtureSigs [fixtureEntry0, fixtureEntry0] 2 16))
    ]

-- | Raw @ClosureHdr@ and raw payload tokens are refused at the seal
-- check, at the re-entry gate, and inside table validation.
tokenLeakOk :: Bool
tokenLeakOk =
  all (isRefusal "callback-table:")
    [ asUnit (checkTokenSealed (TokRawClosure 3))
    , asUnit (checkTokenSealed (TokRawI31 5))
    , asUnit (checkReentry CbUnmasked (TokRawClosure 3))
    , asUnit (checkReentry CbMaskedInterruptible (TokRawI31 5))
    , asUnit (checkReentry CbMaskedUninterruptible (TokRawClosure 3))
    , asUnit (checkCallbackTable
        (CallbackTable fixtureSigs [CallbackEntry 0 0 (TokRawClosure 3)] 1 16))
    , asUnit (checkCallbackTable
        (CallbackTable fixtureSigs [CallbackEntry 0 0 (TokRawI31 5)] 1 16))
    ]

-- | Mismatched, out-of-range, and unknown type indices are refused.
typeMismatchOk :: Bool
typeMismatchOk =
  all (isRefusal "callback-table:")
    [ asUnit (checkCallIndirect fixtureSigs 0 1)
    , asUnit (checkCallIndirect fixtureSigs 1 0)
    , asUnit (checkCallIndirect fixtureSigs 0 9)
    , asUnit (checkCallIndirect fixtureSigs 9 0)
    , asUnit (checkCallIndirect [] 0 0)
    , asUnit (sigIndexOf fixtureSigs (CbSig [CbI64] [CbI64]))
    , asUnit (sigIndexOfB3 fixtureSigs (CbSig [CbI64] [CbI64]))
    ]

-- | Lowering refuses every declaration/ex-body signature mismatch:
-- body against declaration, re-export against import, re-export of
-- an unknown import, duplicate declaration names, and unit
-- arguments with no runtime representation.  A valid re-export of
-- an import admits at the import function index.
jsffiMismatchOk :: Bool
jsffiMismatchOk =
  all (isRefusal "jsffi:")
    [ asUnit (lowerModule lowerConfig [jsImport]
        [(jsExport, HsFunc "myCb" (FuncType [VT_I64] [VT_I64]) jsBody)] [])
    , asUnit (lowerModule lowerConfig [jsImport] []
        [(JsExportDecl "reVal" "getVal" [JT_Int64] (JT_IO JT_Int), "getVal")])
    , asUnit (lowerModule lowerConfig [jsImport] []
        [(JsExportDecl "reVal" "nope" [JT_Int] (JT_IO JT_Int), "nope")])
    , asUnit (lowerModule lowerConfig [jsImport, jsImport] [] [])
    , asUnit (lowerModule lowerConfig [] [(jsExport, jsFunc), (jsExport, jsFunc)] [])
    , asUnit (signatureOf [JT_Unit] JT_Unit)
    ]
    && case lowerModule lowerConfig [jsImport] []
            [(jsExport, "getVal")] of
      Left _ -> False
      Right lr -> map jebFuncIdx (lrExports lr) == [0]

-- | Re-entry into @maskAsync@ uninterruptible frames is refused for
-- sealed and raw tokens alike.
uninterruptibleOk :: Bool
uninterruptibleOk =
  all (isRefusal "callback-table:")
    [ asUnit (checkReentry CbMaskedUninterruptible (TokSealed 7))
    , asUnit (checkReentry CbMaskedUninterruptible (TokSealed 9))
    , asUnit (checkReentry CbMaskedUninterruptible (TokRawI31 5))
    ]

-- | A null target without the @br_on_non_null@ guard bypasses the
-- trap and is refused.
nullBypassOk :: Bool
nullBypassOk = isRefusal "callback-table:" (asUnit (checkDispatchNull Nothing False))

-- | Cut points for the truncation probe: empty, 1-byte, mid-header,
-- mid-body, and all-but-last inputs.
truncCuts :: ByteString -> [Int]
truncCuts golden =
  [0, 1, 2, 3, BS.length golden `div` 2, BS.length golden - 1]

-- | Every truncation cut of the golden table, entry, and signature
-- bytes, plus empty inputs, wrong magic, bad value/token/mask
-- bytes, and one trailing garbage byte, is refused.
truncRefusals :: ByteString -> ByteString -> ByteString -> [Either String ()]
truncRefusals goldenTable goldenEntry goldenSig =
  [asUnit (decodeCallbackTable (BS.take cut goldenTable)) | cut <- truncCuts goldenTable]
    ++ [asUnit (decodeEntryAt (BS.take cut goldenEntry) 0) | cut <- truncCuts goldenEntry]
    ++ [asUnit (decodeSigAt (BS.take cut goldenSig) 0) | cut <- truncCuts goldenSig]
    ++ [ asUnit (decodeCallbackTable BS.empty)
       , asUnit (decodeCallbackTable (BS.pack [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]))
       , asUnit (decodeCallbackTable (goldenTable `BS.append` BS.pack [0x00]))
       , asUnit (decodeSigAt (BS.pack [0x01, 0x00]) 0)
       , asUnit (decodeEntryAt (BS.pack [0x00, 0x00, 0x09, 0x07]) 0)
       , asUnit (decodeEntryAt (BS.pack [0x00]) 0)
       , asUnit (maskOfByte 0x03)
       , asUnit (maskOfByte 0xFF)
       , asUnit (sigValOfByte 0x00)
       ]

-- | Every B3 twin agrees with its reference: order, encoding and
-- refusals byte-identical, including on nested block/loop/if
-- 'ref.func' bodies and on unknown-signature refusals.
b3AgreeOk :: Bool
b3AgreeOk =
  internSigsB3 [jsSig, otherSig, jsSig]
    == nub [jsSig, otherSig, jsSig]
    && canonSigsB3 [fixtureSig0, fixtureSig1, fixtureSig0]
      == canonSigs [fixtureSig0, fixtureSig1, fixtureSig0]
    && sigIndexOfB3 fixtureSigs fixtureSig1 == sigIndexOf fixtureSigs fixtureSig1
    && isRefusal "callback-table:"
        (sigIndexOfB3 fixtureSigs (CbSig [CbI64] [CbI64]))
    && fmap (`tlSigIdxOfB3` fixtureSigless) layoutM
      == fmap (`tlSigIdxOf` fixtureSigless) layoutM
    && fmap (`tlSigIdxOf` fixtureSigless) layoutM == Right Nothing
    && collectRefFuncsB3 nestedBody == collectRefFuncs nestedBody
    && collectRefFuncsB3 nestedBody == [3, 5]
    && checkDupesB3 "import" ["a", "b"] == Right ()
    && isRefusal "jsffi:" (checkDupesB3 "import" ["a", "a"])
  where
    -- A signature the valid job never declares: both lookups miss.
    fixtureSigless :: FuncType
    fixtureSigless = FuncType [VT_I64] [VT_I64]
    otherSig :: FuncType
    otherSig = FuncType [VT_I64] [VT_I64]
    layoutM :: Either String TypeLayout
    layoutM = fmap lrLayout validJob
    nestedBody :: [Instr]
    nestedBody =
      [ I_Block (BT_Type 0) [I_RefFunc 3]
      , I_Loop (BT_Type 0) [I_If (BT_Type 0) [I_RefFunc 5] [I_Nop, I_RefFunc 3]]
      ]
"""


REGRESSION_LINES = (
    "PASS regression/callback-table-bytes",
    "PASS regression/entry-bytes",
    "PASS regression/sig-bytes",
    "PASS regression/jsffi-lowering-shape",
)

POSITIVE_LINES = (
    "PASS positive/table-roundtrip",
    "PASS positive/valid-grow-within-budget",
    "PASS positive/valid-call-indirect-dispatch",
    "PASS positive/valid-reentry-trampoline",
    "PASS positive/b3-twins-agree",
    "PASS positive/jsffi-lowering-admits",
    "PASS positive/boundary-at-budget",
)

NEGATIVE_LINES = (
    "PASS negative/sig-vector-above-budget",
    "PASS negative/elem-segment-above-budget",
    "PASS negative/grow-above-budget",
    "PASS negative/raw-token-leak",
    "PASS negative/mismatched-type-index",
    "PASS negative/jsffi-sig-mismatch",
    "PASS negative/uninterruptible-reentry",
    "PASS negative/null-trap-bypass",
    "PASS negative/truncated-table-bytes",
)

MAKE_TARGETS = (
    "check-wasmgc-callback-table",
    "check-wasmgc-jsffi-abi",
)


def _ghc() -> str | None:
    """Resolve the real pinned GHC, or None (real legs skip)."""
    candidates = [os.environ.get("PINNED_GHC"), shutil.which("ghc"),
                  PINNED_GHC_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _make() -> str:
    for cand in MANDATED_MAKES:
        if Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    found = shutil.which("make")
    return found if found else "make"


def _run_probe(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    """Build the jsffi triad probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW184Probe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "probe"
    build = subprocess.run(
        [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-Wmissing-export-lists",
         "-hide-all-packages",
         "-package", "base", "-package", "bytestring",
         "-package", "containers",
         "-inative-hs/wasmgc",
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    if build.returncode != 0:
        return build, build
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
    )
    return build, run


def _run_make(target: str, timeout: int) -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    env["PINNED_GHC"] = _ghc() or env.get("PINNED_GHC", PINNED_GHC_DEFAULT)
    return subprocess.run(
        [_make(), "--no-print-directory", target],
        capture_output=True, text=True, timeout=timeout, cwd=str(ROOT),
        env=env,
    )


class MbW184Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        cls.ghc = ghc
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.probe_build, cls.probe_run = _run_probe(ghc, tmp)
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr
        cls.make_runs = {t: _run_make(t, 900) for t in MAKE_TARGETS}

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- regression: byte-pinned goldens ------------------------------

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed (edited lowering not -Wall -Werror "
            f"clean):\n{self.probe_build.stderr[-4000:]}")

    def test_probe_runs_green(self) -> None:
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg=f"probe failed:\n{self.probe_out[-4000:]}")

    def test_regression_legs(self) -> None:
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- positive (+) ------------------------------------------------

    def test_positive_legs(self) -> None:
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- negative (-) ------------------------------------------------

    def test_negative_legs(self) -> None:
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- multibackend coherence guards --------------------------------

    def test_wasmgc_make_targets(self) -> None:
        for target in MAKE_TARGETS:
            with self.subTest(target=target):
                run = self.make_runs[target]
                self.assertEqual(
                    run.returncode, 0,
                    msg=f"make {target} failed:\n"
                    f"{(run.stdout + run.stderr)[-4000:]}")


if __name__ == "__main__":
    unittest.main(verbosity=2)

