#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch w200 Slot 04 (Class M): WasmGC ABI/layout/dispatch triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad over the four owned
WasmGC ABI/layout/dispatch modules
(``native-hs/wasmgc/WasmGcAbiImport.hs``,
``native-hs/wasmgc/WasmGcClosureLayout.hs``,
``native-hs/wasmgc/WasmGcExnDispatch.hs``,
``native-hs/wasmgc/WasmGcCallbackTable.hs``):

* regression: exact golden boundary behaviors that failed (or silently
  wrapped) before this slice -- ``tableSlotOk`` exact-bound refusal,
  ``boxI31``/``unboxI31`` 31-bit edge round-trip, total ``lookupSig``
  (no partial ``(!!)``), ``decodeAbiKind`` refusal, and the exact
  ``encodeAbiExport``/``encodeTagSection`` golden bytes.
* positive (+): valid boundary and agreement inputs across the repaired
  paths -- in-budget ``table.grow``, sealed re-entry, mask-gated
  delivery, ``canonSigs``/``coalesceCatches``/``canonCastArms`` B11/B3
  agreement with the reference passes, ``layoutCensusB3`` agreement
  with the reference census pair, tag/throw/``try_table``/``br_on_cast``
  round-trips, the WASI envelope admission (reference == B11), and
  deterministic section ordering.
* negative (-): corrupt, out-of-range, sparse, unsealed, and
  unbalanced inputs fail closed deterministically -- raw closure/i31
  callback tokens, over-budget ``table.grow``, wrong magic, truncated
  and trailing-byte sections, bad catch kinds, empty ``try_table`` /
  empty cast dispatch, sparse or FUN-less closure layouts, unpinned
  ``externref`` escape, bad mask bytes, out-of-order sections, trap
  bypass, uninterruptible re-entry, bad fd/exit codes, non-WASI
  imports, and out-of-range tag/type/label indices.

Every refusal carries its module prefix (``abi-import:``,
``exn-dispatch:``, ``callback-table:``, ``refuse-wasmgc:``); nothing
crashes or silently miscompiles.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
WASMGCDIR = ROOT / "native-hs" / "wasmgc"

OWNED = (
    WASMGCDIR / "WasmGcAbiImport.hs",
    WASMGCDIR / "WasmGcClosureLayout.hs",
    WASMGCDIR / "WasmGcExnDispatch.hs",
    WASMGCDIR / "WasmGcCallbackTable.hs",
)

# Pinned GHC default (Makefile ``PINNED_GHC ?= ...``); ``$PINNED_GHC``
# and ``PATH`` win when present.
PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

# Mandated make binary; ``PATH`` make is the fallback.
MANDATED_MAKE = (
    "/nix/store/531m4zdgqpmqnfqi19y3lj4rnkr98yy0-gnumake-4.4.1/bin/make"
)

# The probe links only base/bytestring/containers (plus standard
# tooling libs); it never links CAS-guarded artifacts.
_PROBE_LINKS_CAS = False

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

PROBE = """-- SPDX-License-Identifier: Apache-2.0
-- | w200 probe: WasmGC ABI/layout/dispatch boundary audit.
module Main (main) where

import Data.Either (isLeft)
import Data.Word (Word8)

import qualified Data.ByteString as BS
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import WasmGcAbiImport
  ( AbiDesc (..)
  , AbiExport (..)
  , AbiExternKind (..)
  , AbiImport (..)
  , ExternCounts (..)
  , WasiProfile (..)
  , boxI31
  , checkExitCode
  , checkFdArg
  , checkWasiEnvelope
  , checkWasiEnvelopeB11
  , decodeAbiKind
  , decodeImportSection
  , deserializeSections
  , emptyPinTable
  , encodeAbiExport
  , encodeExportSection
  , decodeExportSection
  , encodeImportSection
  , escapeExternRef
  , lookupSig
  , lookupSigB11
  , mkTableDesc
  , pinHandle
  , serializeSections
  , tableBound
  , tableSlotOk
  , unboxI31
  , unpinHandle
  , validateExports
  , validateExportsB11
  , wasiP1Module
  )
import WasmGcAst (FuncType (..), HeapType (..), RefType (..), ValType (..))
import WasmGcCallbackTable
  ( CallbackEntry (..)
  , CallbackTable (..)
  , CbMask (..)
  , CbSig (..)
  , CbVal (..)
  , TokenRef (..)
  , canonCallbackTable
  , canonCallbackTableB11
  , canonSigs
  , canonSigsB11
  , checkCallIndirect
  , checkCallbackTable
  , checkDispatchNull
  , checkReentry
  , checkTokenSealed
  , decodeCallbackTable
  , growCallbackTable
  , maxCallbackBudget
  , sigIndexOf
  , sigIndexOfB3
  , tablePacking
  )
import WasmGcClosureLayout
  ( ClosureDesc (..)
  , ClosureKind (..)
  , ClosureLayout (..)
  , checkClosureFieldCounts
  , closureKindCounts
  , fieldHistogram
  , layoutCensusB3
  , maxClosureFields
  )
import WasmGcExnDispatch
  ( CastArm (..)
  , CastDispatch (..)
  , CatchClause (..)
  , Delivery (..)
  , ExnClass (..)
  , ExnHeap (..)
  , ExnRef (..)
  , ExnTag (..)
  , MaskState (..)
  , TryResult (..)
  , TryTable (..)
  , assembleExnProbe
  , canonCastArms
  , canonCastArmsB11
  , canonCastArmsB3
  , canonTryTable
  , canonTryTableB11
  , canonTryTableB3
  , checkCastDispatch
  , checkTryTable
  , coalesceCatches
  , coalesceCatchesB11
  , coalesceCatchesB3
  , decodeBrOnCastAt
  , decodeCastArmAt
  , decodeCatchClauseAt
  , decodeMaskStateAt
  , decodeRefCastAt
  , decodeRefTestAt
  , decodeTagSection
  , decodeThrowAt
  , decodeThrowRefAt
  , decodeTryTableAt
  , deliveryDecision
  , encodeBrOnCast
  , encodeBrOnCastFail
  , encodeCastArm
  , encodeMaskState
  , encodeRefCast
  , encodeRefTest
  , encodeTagSection
  , encodeThrow
  , encodeTryTable
  )

fdSig :: FuncType
fdSig = FuncType [VT_I32, VT_I32, VT_I32, VT_I32] [VT_I32]

sA :: CbSig
sA = CbSig [CbI32] [CbI32]

sB :: CbSig
sB = CbSig [] [CbI64]

goodCounts :: ExternCounts
goodCounts = ExternCounts 2 1 0 1

goodExports :: [AbiExport]
goodExports =
  [ AbiExport "a" EkFunc 0
  , AbiExport "b" EkTable 0
  , AbiExport "c" EkGlobal 0
  ]

lay0 :: ClosureLayout
lay0 =
  ClosureLayout 1 3
    [ ClosureDesc 0 CK_Fun 2 []
    , ClosureDesc 1 CK_Thunk 1 []
    , ClosureDesc 2 CK_Con 3 [0]
    ]
    0 0 0 []

tbl0 :: CallbackTable
tbl0 = CallbackTable [sA] [CallbackEntry 0 0 (TokSealed 3)] 1 4

results :: [(String, Bool)]
results =
  [ -- regression: exact golden boundary behaviors ------------------
    ( "regression/table-slot-bound-exact"
    , case mkTableDesc (RefType True HT_Func) 0 (Just 8) of
        Left _ -> False
        Right td ->
          tableBound td == 8
            && tableSlotOk td 7 == Right ()
            && tableSlotOk td 8
              == Left "abi-import: table index out of declared bounds"
    )
  , ( "regression/table-min-max-refused"
    , mkTableDesc (RefType True HT_Func) 9 (Just 8)
        == Left "abi-import: table min exceeds max"
    )
  , ( "regression/table-non-funcref-refused"
    , isLeft (mkTableDesc (RefType True HT_I31) 0 (Just 8))
    )
  , ( "regression/i31-edge-roundtrip"
    , boxI31 1073741823 == Right 1073741823
        && boxI31 1073741824
          == Left "abi-import: i31 value out of range"
        && boxI31 (-1073741824) == Right 0x40000000
        && unboxI31 0x40000000 == Right (-1073741824)
    )
  , ( "regression/lookupSig-total"
    , lookupSig [fdSig] 0 == Right fdSig
        && lookupSig [fdSig] 5
          == Left "abi-import: wasi type index out of range"
        && lookupSig [fdSig] 5 == lookupSigB11 [fdSig] 5
    )
  , ( "regression/abi-kind-refused"
    , decodeAbiKind 0x04 == Left "abi-import: unknown extern kind 4"
    )
  , ( "regression/export-golden-bytes"
    , encodeAbiExport (AbiExport "f" EkFunc 3) == [0x01, 0x66, 0x00, 0x03]
    )
  , ( "regression/tag-section-golden-bytes"
    , BS.unpack (encodeTagSection [ExnTag 0]) == [13, 3, 1, 0, 0]
    )
  , ( "regression/throw-golden-bytes"
    , encodeThrow 2 == [0x08, 0x02]
    )
  , ( "regression/mask-golden-byte"
    , encodeMaskState MaskedInterruptible == [0x01]
    )
  , -- positive: valid boundary and agreement inputs ------------------
    ( "positive/table-grow-within-budget"
    , growCallbackTable (CallbackTable [] [] 4 8) 4 == Right 8
    )
  , ( "positive/sealed-reentry"
    , checkReentry CbUnmasked (TokSealed 7) == Right 7
        && checkReentry CbMaskedInterruptible (TokSealed 7) == Right 7
    )
  , ( "positive/sync-delivers-while-masked"
    , deliveryDecision MaskedUninterruptible ExnSync == DeliverNow
        && deliveryDecision Unmasked ExnAsync == DeliverNow
        && deliveryDecision MaskedInterruptible ExnAsync == DeferUntilUnmask
    )
  , ( "positive/sig-canon-agrees"
    , canonSigs [sA, sB, sA] == [sA, sB]
        && canonSigsB11 [sA, sB, sA] == canonSigs [sA, sB, sA]
        && sigIndexOf [sA, sB] sB == Right 1
        && sigIndexOf [sA, sB] sB == sigIndexOfB3 [sA, sB] sB
    )
  , ( "positive/table-canon-agrees"
    , let tbl =
            CallbackTable [sA, sB, sA]
              [ CallbackEntry 0 2 (TokSealed 1)
              , CallbackEntry 1 0 (TokSealed 2)
              ]
              2 4
      in canonCallbackTable tbl == canonCallbackTableB11 tbl
        && tablePacking tbl == (3, 2, 2)
    )
  , ( "positive/tag-roundtrip"
    , decodeTagSection 1 (encodeTagSection [ExnTag 0]) == Right [ExnTag 0]
    )
  , ( "positive/throw-roundtrip"
    , decodeThrowAt 4 (BS.pack [0x08, 0x02]) 0 == Right (2, 2)
        && decodeThrowRefAt (BS.pack [0x0A]) 0 == Right 1
    )
  , ( "positive/mask-roundtrip"
    , decodeMaskStateAt (BS.pack [0x01]) 0 == Right (MaskedInterruptible, 1)
    )
  , ( "positive/trytable-roundtrip"
    , decodeTryTableAt 4 2 8
        (BS.pack (encodeTryTable (TryTable TryNoResult [CatchAll 0]))) 0
        == Right (TryTable TryNoResult [CatchAll 0], 5)
    )
  , ( "positive/catches-coalesce-agrees"
    , let arms = [CatchTag 0 1, CatchTag 0 1, CatchAll 2, CatchTag 1 3]
      in coalesceCatches arms == [CatchTag 0 1, CatchAll 2]
        && coalesceCatchesB11 arms == coalesceCatches arms
        && coalesceCatchesB3 arms == coalesceCatches arms
        && canonTryTable (TryTable TryNoResult arms)
          == canonTryTableB11 (TryTable TryNoResult arms)
        && canonTryTableB3 (TryTable TryNoResult arms)
          == canonTryTable (TryTable TryNoResult arms)
    )
  , ( "positive/cast-arms-canon-agrees"
    , canonCastArms [CastArm 1 2, CastArm 1 2, CastArm 3 9] 9 == [CastArm 1 2]
        && canonCastArmsB11 [CastArm 1 2, CastArm 1 2, CastArm 3 9] 9
          == canonCastArms [CastArm 1 2, CastArm 1 2, CastArm 3 9] 9
        && canonCastArmsB3 [CastArm 1 2, CastArm 1 2, CastArm 3 9] 9
          == canonCastArms [CastArm 1 2, CastArm 1 2, CastArm 3 9] 9
    )
  , ( "positive/censusB3-agrees"
    , layoutCensusB3 lay0 == (closureKindCounts lay0, fieldHistogram lay0)
        && closureKindCounts lay0 == (1, 1, 1)
        && fieldHistogram lay0 == [(1, 1), (2, 1), (3, 1)]
        && maxClosureFields == 256
    )
  , ( "positive/field-counts-admit"
    , checkClosureFieldCounts lay0 == Right [2, 1, 3]
    )
  , ( "positive/wasi-envelope-admits"
    , let imp = AbiImport wasiP1Module "fd_write" (DescFunc 0)
      in checkWasiEnvelope [fdSig] imp == Right WasiP1
        && checkWasiEnvelopeB11 [fdSig] imp == checkWasiEnvelope [fdSig] imp
    )
  , ( "positive/sections-ordered"
    , let frags = [(7 :: Word8, [1 :: Word8]), (2, [0])]
          bytes = serializeSections frags
      in deserializeSections bytes == Right [(2, [0]), (7, [1])]
    )
  , ( "positive/import-export-roundtrip"
    , let imps = [AbiImport "m" "f" (DescFunc 1)]
          exps = [AbiExport "g" EkFunc 0]
      in decodeImportSection (encodeImportSection imps) == Right imps
        && decodeExportSection (encodeExportSection exps) == Right exps
        && validateExports goodCounts goodExports == Right ()
        && validateExportsB11 goodCounts goodExports
          == validateExports goodCounts goodExports
    )
  , ( "positive/br-on-cast-roundtrip"
    , let from = ExnRef True (EH_Var 0)
          to = ExnRef False (EH_Var 1)
          bs = BS.pack (encodeBrOnCast 3 from to)
      in decodeBrOnCastAt 4 8 bs 0 == Right (3, from, to, False, 6)
        && decodeCastArmAt 4 8
            (BS.pack (encodeCastArm 0 (CastArm 1 2))) 0
          == Right (0, CastArm 1 2, 6)
    )
  , ( "positive/ref-test-cast-roundtrip"
    , let ref = ExnRef True (EH_Abs HT_Func)
      in decodeRefTestAt 4 (BS.pack (encodeRefTest ref)) 0 == Right (ref, 3)
        && decodeRefCastAt 4 (BS.pack (encodeRefCast ref)) 0
          == Right (ref, 3)
    )
  , ( "positive/exn-probe-magic"
    , case assembleExnProbe [fdSig] [ExnTag 0] of
        Left _ -> False
        Right bytes -> BS.take 4 bytes == BS.pack [0x00, 0x61, 0x73, 0x6D]
    )
  , ( "positive/pinned-escape-admits"
    , let (t1, h0) = pinHandle emptyPinTable
          (t2, h1) = pinHandle t1
      in escapeExternRef t2 h0 == Right ()
        && escapeExternRef t2 h1 == Right ()
    )
  , ( "positive/callback-table-admits"
    , checkCallbackTable tbl0 == Right ()
        && checkCallIndirect [sA, sB] 0 0 == Right ()
        && checkDispatchNull (Just 3) False == Right ()
        && checkDispatchNull Nothing True == Right ()
        && checkTryTable 4 2 8 (TryTable TryNoResult [CatchTag 1 7])
          == Right ()
        && checkCastDispatch 4 8 (CastDispatch 0 [CastArm 1 2] 3)
          == Right ()
    )
  , -- negative: malformed inputs fail closed -------------------------
    ( "negative/raw-closure-token-refused"
    , checkTokenSealed (TokRawClosure 5)
        == Left "callback-table: raw ClosureHdr leaks as externref callback token: 5"
        && isLeft (checkTokenSealed (TokRawI31 9))
        && isLeft (checkReentry CbUnmasked (TokRawClosure 5))
    )
  , ( "negative/over-budget-grow-refused"
    , isLeft (growCallbackTable (CallbackTable [] [] 8 8) 1)
        && isLeft (checkCallbackTable (tbl0 { ctBudget = maxCallbackBudget + 1 }))
    )
  , ( "negative/wrong-magic-refused"
    , decodeCallbackTable (BS.pack [0x58, 0x58, 0x58, 0x58])
        == Left "callback-table: wrong callback table magic (want CBT1)"
    )
  , ( "negative/truncated-import-section-refused"
    , isLeft (decodeImportSection (BS.pack [2, 5, 1]))
    )
  , ( "negative/trailing-tag-bytes-refused"
    , isLeft
        (decodeTagSection 1
          (BS.append (encodeTagSection [ExnTag 0]) (BS.singleton 0x00)))
    )
  , ( "negative/bad-catch-kind-refused"
    , decodeCatchClauseAt 2 8 (BS.pack [0x07]) 0
        == Left "exn-dispatch: bad catch kind byte 7"
    )
  , ( "negative/empty-trytable-refused"
    , checkTryTable 4 2 8 (TryTable TryNoResult [])
        == Left "exn-dispatch: unbalanced try_table: no catch clauses"
    )
  , ( "negative/empty-dispatch-refused"
    , checkCastDispatch 4 8 (CastDispatch 0 [] 0)
        == Left "exn-dispatch: unbalanced cast dispatch: no arms"
    )
  , ( "negative/sparse-layout-refused"
    , checkClosureFieldCounts
        (lay0 { clDescs = [ClosureDesc 0 CK_Fun 1 [], ClosureDesc 2 CK_Con 1 []] })
        == Left "refuse-wasmgc: sparse closure descriptor indices"
        && checkClosureFieldCounts (lay0 { clDescs = [] })
          == Left "refuse-wasmgc: empty closure descriptor group"
    )
  , ( "negative/funless-layout-refused"
    , checkClosureFieldCounts
        (lay0 { clDescs = [ClosureDesc 0 CK_Con 1 [], ClosureDesc 1 CK_Con 2 [0]] })
        == Left "refuse-wasmgc: closure layout names no FUN descriptor"
    )
  , ( "negative/unpinned-escape-refused"
    , let (t1, h0) = pinHandle emptyPinTable
          (t2, _) = pinHandle t1
      in case unpinHandle t2 h0 of
        Left _ -> False
        Right t3 ->
          escapeExternRef t3 h0
            == Left "abi-import: unpinned externref escape"
            && isLeft (unpinHandle t3 h0)
            && isLeft (escapeExternRef emptyPinTable h0)
    )
  , ( "negative/bad-mask-byte-refused"
    , decodeMaskStateAt (BS.pack [0x05]) 0
        == Left "exn-dispatch: bad mask state byte 5"
    )
  , ( "negative/out-of-order-sections-refused"
    , deserializeSections (BS.pack [7, 1, 9, 2, 1, 8])
        == Left "abi-import: sections out of order"
    )
  , ( "negative/null-funcref-trap-bypass-refused"
    , checkDispatchNull Nothing False
        == Left "callback-table: null funcref trap bypass (missing br_on_non_null guard)"
    )
  , ( "negative/uninterruptible-reentry-refused"
    , isLeft (checkReentry CbMaskedUninterruptible (TokSealed 1))
    )
  , ( "negative/bad-fd-and-exit-refused"
    , checkFdArg 2 == Right ()
        && checkFdArg 3 == Left "abi-import: fd out of stdio range"
        && checkExitCode 255 == Right ()
        && checkExitCode 256 == Left "abi-import: exit code out of range"
    )
  , ( "negative/non-wasi-import-refused"
    , let evil = AbiImport "evil" "hack" (DescFunc 0)
          mem = AbiImport wasiP1Module "fd_write" (DescMem 1 Nothing)
      in isLeft (checkWasiEnvelope [fdSig] evil)
        && checkWasiEnvelope [fdSig] evil == checkWasiEnvelopeB11 [fdSig] evil
        && checkWasiEnvelope [fdSig] mem
          == Left "abi-import: wasi envelope requires a func import"
    )
  , ( "negative/duplicate-export-refused"
    , let dup = goodExports ++ [AbiExport "a" EkFunc 1]
          oor = [AbiExport "x" EkFunc 2]
      in isLeft (validateExports goodCounts dup)
        && validateExports goodCounts dup == validateExportsB11 goodCounts dup
        && isLeft (validateExports goodCounts oor)
    )
  , ( "negative/br-on-cast-flags-refused"
    , decodeBrOnCastAt 4 8 (BS.pack [0xFB, 0x18, 0x07, 0x00, 0x70, 0x70]) 0
        == Left "exn-dispatch: invalid br_on_cast flags"
        && isLeft
          (decodeCastArmAt 4 8
            (BS.pack
              (encodeBrOnCastFail 2
                (ExnRef False (EH_Var 0)) (ExnRef False (EH_Var 1)))) 0)
    )
  , ( "negative/catch-range-refused"
    , isLeft (checkTryTable 4 2 8 (TryTable (TrySig 9) [CatchAll 0]))
        && isLeft (checkTryTable 4 2 8 (TryTable TryNoResult [CatchTag 5 0]))
        && isLeft (checkTryTable 4 2 8 (TryTable TryNoResult [CatchAll 8]))
    )
  , ( "negative/dispatch-range-refused"
    , isLeft (checkCastDispatch 4 8 (CastDispatch 9 [CastArm 0 0] 0))
        && isLeft (checkCastDispatch 4 8 (CastDispatch 0 [CastArm 9 0] 0))
        && isLeft (checkCastDispatch 4 8 (CastDispatch 0 [CastArm 0 9] 0))
        && isLeft (checkCastDispatch 4 8 (CastDispatch 0 [CastArm 0 0] 9))
    )
  , ( "negative/exn-probe-tag-range-refused"
    , assembleExnProbe [fdSig] [ExnTag 5]
        == Left "exn-dispatch: probe tag type index out of range"
        && isLeft (decodeThrowAt 2 (BS.pack [0x08, 0x09]) 0)
        && isLeft (decodeRefTestAt 4 (BS.pack [0xFA, 0x15, 0x70]) 0)
    )
  ]

main :: IO ()
main = do
  mapM_ report results
  if all snd results
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w200 abi/layout/dispatch"
      exitFailure

report :: (String, Bool) -> IO ()
report (label, ok) =
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
"""


REGRESSION_LINES = (
    "PASS regression/table-slot-bound-exact",
    "PASS regression/table-min-max-refused",
    "PASS regression/table-non-funcref-refused",
    "PASS regression/i31-edge-roundtrip",
    "PASS regression/lookupSig-total",
    "PASS regression/abi-kind-refused",
    "PASS regression/export-golden-bytes",
    "PASS regression/tag-section-golden-bytes",
    "PASS regression/throw-golden-bytes",
    "PASS regression/mask-golden-byte",
)

POSITIVE_LINES = (
    "PASS positive/table-grow-within-budget",
    "PASS positive/sealed-reentry",
    "PASS positive/sync-delivers-while-masked",
    "PASS positive/sig-canon-agrees",
    "PASS positive/table-canon-agrees",
    "PASS positive/tag-roundtrip",
    "PASS positive/throw-roundtrip",
    "PASS positive/mask-roundtrip",
    "PASS positive/trytable-roundtrip",
    "PASS positive/catches-coalesce-agrees",
    "PASS positive/cast-arms-canon-agrees",
    "PASS positive/censusB3-agrees",
    "PASS positive/field-counts-admit",
    "PASS positive/wasi-envelope-admits",
    "PASS positive/sections-ordered",
    "PASS positive/import-export-roundtrip",
    "PASS positive/br-on-cast-roundtrip",
    "PASS positive/ref-test-cast-roundtrip",
    "PASS positive/exn-probe-magic",
    "PASS positive/pinned-escape-admits",
    "PASS positive/callback-table-admits",
)

NEGATIVE_LINES = (
    "PASS negative/raw-closure-token-refused",
    "PASS negative/over-budget-grow-refused",
    "PASS negative/wrong-magic-refused",
    "PASS negative/truncated-import-section-refused",
    "PASS negative/trailing-tag-bytes-refused",
    "PASS negative/bad-catch-kind-refused",
    "PASS negative/empty-trytable-refused",
    "PASS negative/empty-dispatch-refused",
    "PASS negative/sparse-layout-refused",
    "PASS negative/funless-layout-refused",
    "PASS negative/unpinned-escape-refused",
    "PASS negative/bad-mask-byte-refused",
    "PASS negative/out-of-order-sections-refused",
    "PASS negative/null-funcref-trap-bypass-refused",
    "PASS negative/uninterruptible-reentry-refused",
    "PASS negative/bad-fd-and-exit-refused",
    "PASS negative/non-wasi-import-refused",
    "PASS negative/duplicate-export-refused",
    "PASS negative/br-on-cast-flags-refused",
    "PASS negative/catch-range-refused",
    "PASS negative/dispatch-range-refused",
    "PASS negative/exn-probe-tag-range-refused",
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
    mandated = Path(MANDATED_MAKE)
    if mandated.is_file() and os.access(mandated, os.X_OK):
        return str(mandated)
    found = shutil.which("make")
    return found if found else "make"


def _optl_flags() -> list[str]:
    # The ABI probe links only base/bytestring/containers plus the
    # standard tooling libs; it never links CAS-guarded artifacts, so
    # no extra linker flag is needed.  If a future probe links CAS on
    # Linux, append ``-optl-lcrypto`` here.
    if sys.platform.startswith("linux") and _PROBE_LINKS_CAS:
        return ["-optl-lcrypto"]
    return []


def _run_probe(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    """Build the ABI probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW200AbiProbe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "probe"
    build = subprocess.run(
        [ghc, "--make", *STRICT_FLAGS,
         "-threaded", "-rtsopts",
         "-hide-all-packages",
         "-package", "base", "-package", "bytestring",
         "-package", "containers", "-package", "directory",
         "-package", "filepath", "-package", "process",
         "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg",
         *_optl_flags(),
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    if build.returncode != 0:
        return build, build
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=120,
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


def _native_hs_artifacts() -> set[str]:
    found: set[str] = set()
    for suffix in (".hi", ".o"):
        for path in (ROOT / "native-hs").rglob(f"*{suffix}"):
            found.add(str(path.relative_to(ROOT)))
    return found


def _code_part(path: Path) -> str:
    """Owned Haskell source with full-line and trailing comments cut."""
    kept: list[str] = []
    for line in path.read_text(encoding="utf-8").splitlines():
        stripped = line.strip()
        if stripped.startswith("--"):
            continue
        kept.append(line.split("--")[0])
    return "\n".join(kept)


class MbW200AbiTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        cls.ghc = ghc
        cls.before_artifacts = _native_hs_artifacts()
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.probe_build, cls.probe_run = _run_probe(ghc, tmp)
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr
        cls.probe_tmp = tmp
        version = subprocess.run(
            [ghc, "--numeric-version"], capture_output=True, text=True,
            timeout=60,
        )
        cls.ghc_version = version.stdout.strip()
        cls.jsffi_abi = _run_make("check-wasmgc-jsffi-abi", 900)
        cls.callback_table = _run_make("check-wasmgc-callback-table", 900)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- strict build gate ------------------------------------------------

    def test_probe_builds_strict_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="strict -Wall -Werror probe build failed:\n"
            + (self.probe_build.stdout + self.probe_build.stderr)[-6000:],
        )
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg="ABI probe failed:\n" + self.probe_out[-6000:],
        )
        self.assertNotIn("FAIL ", self.probe_run.stdout)

    def test_ghc_version_supported(self) -> None:
        match = re.fullmatch(r"9\.(\d+).*", self.ghc_version)
        self.assertIsNotNone(match, msg=f"unexpected GHC: {self.ghc_version}")
        assert match is not None
        self.assertEqual(int(match.group(1)) % 2, 0)

    # -- regression: exact golden boundary behaviors ----------------------

    def test_regression_goldens(self) -> None:
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- positive: valid boundary and agreement inputs ---------------------

    def test_positive_boundaries_and_agreement(self) -> None:
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- negative: malformed inputs fail closed ----------------------------

    def test_negative_refusals(self) -> None:
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- static audit: totality, compat, bounds ----------------------------

    def test_strict_foldl_idiom(self) -> None:
        for name in ("WasmGcClosureLayout.hs", "WasmGcCallbackTable.hs"):
            with self.subTest(module=name):
                text = (WASMGCDIR / name).read_text(encoding="utf-8")
                self.assertIn("import qualified Data.List (foldl')", text)
        for path in OWNED:
            with self.subTest(module=path.name):
                code = _code_part(path)
                self.assertIsNone(
                    re.search(r"(?<![\w'])foldl(?![\w'])", code),
                    msg=f"lazy foldl in {path.name}",
                )

    def test_no_partial_prelude(self) -> None:
        for path in OWNED:
            with self.subTest(module=path.name):
                code = _code_part(path)
                for ident in ("head", "tail", "init", "last", "fromJust",
                              "read", "!!"):
                    with self.subTest(ident=ident):
                        self.assertIsNone(
                            re.search(r"(?<![\w'])"
                                      + re.escape(ident) + r"(?![\w'])", code),
                            msg=f"partial {ident} in {path.name}",
                        )

    def test_bounded_checks_present(self) -> None:
        abi = (WASMGCDIR / "WasmGcAbiImport.hs").read_text(encoding="utf-8")
        for ident in ("tableSlotOk", "tableBound", "checkFdArg",
                      "checkExitCode", "decodeAbiKind", "lookupSig",
                      "checkWasiEnvelope", "escapeExternRef"):
            with self.subTest(ident=ident):
                self.assertIn(ident, abi)
        layout = (WASMGCDIR / "WasmGcClosureLayout.hs").read_text(
            encoding="utf-8")
        for ident in ("maxClosureFields", "checkClosureFieldCounts",
                      "closureKindCounts"):
            with self.subTest(ident=ident):
                self.assertIn(ident, layout)
        exn = (WASMGCDIR / "WasmGcExnDispatch.hs").read_text(encoding="utf-8")
        for ident in ("checkTryTable", "checkCastDispatch",
                      "decodeBrOnCastAt", "decodeCatchClauseAt"):
            with self.subTest(ident=ident):
                self.assertIn(ident, exn)
        cb = (WASMGCDIR / "WasmGcCallbackTable.hs").read_text(
            encoding="utf-8")
        for ident in ("maxCallbackBudget", "checkCallbackTable",
                      "growCallbackTable", "checkCallIndirect",
                      "checkDispatchNull", "checkTokenSealed",
                      "checkReentry", "tablePacking"):
            with self.subTest(ident=ident):
                self.assertIn(ident, cb)

    def test_fail_closed_prefixes(self) -> None:
        abi = (WASMGCDIR / "WasmGcAbiImport.hs").read_text(encoding="utf-8")
        self.assertIn('"abi-import: "', abi)
        layout = (WASMGCDIR / "WasmGcClosureLayout.hs").read_text(
            encoding="utf-8")
        self.assertIn('"refuse-wasmgc: ', layout)
        exn = (WASMGCDIR / "WasmGcExnDispatch.hs").read_text(encoding="utf-8")
        self.assertIn('"exn-dispatch: "', exn)
        cb = (WASMGCDIR / "WasmGcCallbackTable.hs").read_text(encoding="utf-8")
        self.assertIn('"callback-table: "', cb)

    def test_no_build_artifacts_in_native_hs(self) -> None:
        after = _native_hs_artifacts()
        self.assertEqual(
            after - self.before_artifacts, set(),
            msg="probe/make builds leaked .hi/.o into native-hs/",
        )
        self.assertTrue((self.probe_tmp / "obj").is_dir())

    # -- repo oracles for the touched slices -------------------------------

    def test_jsffi_abi_slice(self) -> None:
        proc = self.jsffi_abi
        self.assertEqual(
            proc.returncode, 0,
            msg="check-wasmgc-jsffi-abi failed:\n"
            + (proc.stdout + proc.stderr)[-4000:],
        )

    def test_callback_table_slice(self) -> None:
        proc = self.callback_table
        self.assertEqual(
            proc.returncode, 0,
            msg="check-wasmgc-callback-table failed:\n"
            + (proc.stdout + proc.stderr)[-4000:],
        )


if __name__ == "__main__":
    unittest.main()

