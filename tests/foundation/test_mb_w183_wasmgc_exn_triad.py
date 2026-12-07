#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: WasmGC exception-tag table + unwinding (w183).

Defect (owned files ``native-hs/wasmgc/WasmGcExnDispatch.hs`` and
``native-hs/wasmgc/WasmGcExnTable.hs``): the handler-shape auditing
admitted two fail-open shapes and disagreed with itself on a third.

* Unbalanced catches: ``checkTryTable`` admitted a ``try_table``
  header with zero catch clauses and ``checkExnTable`` admitted a
  table with zero frames (both ``Right ()``).  Installing zero
  handlers for ``catch#``/``maskAsyncExceptions#`` leaves unwinding
  with no live arm to fire and no mask depth to restore.
* Decode/check mismatch on bare clauses: ``decodeExnFrameAt``
  accepted a nonzero tag payload on ``CK_CatchAll``/
  ``CK_CatchAllRef`` frames while ``checkExnTable`` (``checkBare``)
  refuses them, so decode and check disagreed on the same bytes.

Fix: ``checkTryTable``/``checkExnTable`` refuse empty catch/frame
vectors fail-closed (See Note [Unbalanced catch tables] in each
module), and ``decodeExnFrameAt`` refuses a nonzero tag on bare
clauses with the same ``catch_all carries tag payload`` refusal the
checker emits.  All refusals keep their ``exn-dispatch:``/
``exn-table:`` prefixes; no encoder byte changes, so existing goldens
still hold.

Triad (INV-QUAL-007), self-contained Haskell probe over the pure
slice (no benchmark emitters, INV-TEST-004 scope discipline):

* regression: the canonical three-frame table (``catch#``,
  ``maskAsyncExceptions#``, ``uninterruptibleMask#``), its lowered
  ``try_table`` header, and the probe custom section encode to
  byte-pinned goldens; any encoder drift fails the run;
* positive (+): table/try round-trips, mask-restore depths,
  delivery table, tag/throw codecs, deterministic
  ``canon``/``coalesce``/B3 agreement + idempotence, probe assembly;
* negative (-): out-of-range tag indices, unbalanced (empty) catch
  vectors, bare-clause tag payloads, missing mask-restore clauses,
  unspilled frames, unregistered payload handles, arity mismatches,
  dangling/duplicate arity entries, truncated vectors, bad clause
  opcodes -- every leg fail-closed with the slice prefix.

Failing-first evidence: against the pre-fix sources the new
``negative/unbalanced-*`` legs report ``FAIL`` (empty shapes admitted
as ``Right ()``) and ``negative/bare-tag-payload`` reports ``FAIL``
(decode admitted tag 5 on ``catch_all``); after the fix all legs pass.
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
    "/nix/store/306s97mvw5slpgg7hnb26xy37dhy4xk0-gnumake-4.4.1/bin/make",
    "/nix/store/531m4zdgqpmnqnfqi19y3lj4kh98yy0-gnumake-4.4.1/bin/make",
)

# wasmtime 47 on this host; ``$WASMTIME`` and ``PATH`` win when
# present (mirrors the PINNED_GHC convention above).
WASMTIME_DEFAULT = (
    "/nix/store/95mmkpjf1qzscqlvf47jhq97sb43jhl8-wasmtime-47.0.3"
    "/bin/wasmtime"
)

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w183 probe: WasmGC exception-tag table and unwinding-table triad.
module Main (main) where

import Data.List (isInfixOf)
import Data.Word (Word8, Word32)
import System.Environment (lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcAst (FuncType (..), ValType (..))
import WasmGcExnDispatch
import WasmGcExnTable

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | Ambient signatures: 0 @[] -> []@ (thrower), 1 @[i32] -> []@
-- (payload carrier), plus spare shapes so tag type indices land in
-- bounds (type count 8).
fixtureSigs :: [FuncType]
fixtureSigs =
  [ FuncType [] []
  , FuncType [VT_I32] []
  , FuncType [] []
  , FuncType [] []
  , FuncType [] []
  , FuncType [] []
  , FuncType [] []
  , FuncType [] []
  ]

-- | Ambient bounds: 2 tags, 3 catch label depths.
fixtureTagCount :: Word32
fixtureTagCount = 2

fixtureLabelBound :: Word32
fixtureLabelBound = 3

-- | The canonical tags: 0 wraps synchronous Haskell exceptions, 1
-- wraps asynchronous ones.
fixtureTags :: [ExnTag]
fixtureTags = [ExnTag 0, ExnTag 1]

-- | The canonical unwinding table: a plain @catch#@ frame on tag 0,
-- a @maskAsyncExceptions#@ @catch_ref@ frame on tag 1 restoring mask
-- depth 1, and an @uninterruptibleMask#@ @catch_all_ref@ frame
-- restoring mask depth 2.  Every frame is spilled and registered.
fixtureTable :: ExnTable
fixtureTable = ExnTable
  [(0, 0), (1, 1)]
  [ ExnFrame CK_Catch HopCatch 0 0 0 True True True 0
  , ExnFrame CK_CatchRef HopMasked 1 1 1 True True True 1
  , ExnFrame CK_CatchAllRef HopUninterruptible 0 2 2 True True True 0
  ]

-- | The Slice 16 lowering of 'fixtureTable'.
fixtureTry :: TryTable
fixtureTry = TryTable TryNoResult
  [CatchTag 0 0, CatchRef 1 1, CatchAllRef 2]

-- | A duplicated-shape table: the arity vector is unsorted and one
-- frame repeats, so canonicalization has work to do.
dupTable :: ExnTable
dupTable = ExnTable
  [(1, 1), (0, 0)]
  [ ExnFrame CK_Catch HopCatch 0 0 0 True True True 0
  , ExnFrame CK_Catch HopCatch 0 0 0 True True True 0
  ]

-- | The canonical packing of 'dupTable'.
canonDup :: ExnTable
canonDup = ExnTable
  [(0, 0), (1, 1)]
  [ExnFrame CK_Catch HopCatch 0 0 0 True True True 0]

-- | An empty (unbalanced) table: no frames to pop, no mask depth to
-- restore (See Note [Unbalanced catch tables] in 'WasmGcExnTable').
emptyTable :: ExnTable
emptyTable = ExnTable [(0, 0)] []

-- | Byte-pinned golden table bytes for 'fixtureTable'.
goldenTableHex :: String
goldenTableHex =
  "45585431020000010103000000000001010100010101010101010101030200020201010100"

-- | Byte-pinned golden @try_table@ header for 'fixtureTry'.
goldenTryHex :: String
goldenTryHex = "1f40030000000101010302"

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

-- | True when the refusal carries the wanted slice prefix.
isRefusal :: String -> Either String a -> Bool
isRefusal prefix (Left err) = prefix `isInfixOf` err
isRefusal _ (Right _) = False

-- | Forget a successful value; keeps heterogeneous refusal batches at
-- a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

-- | True when the tag section id (13) appears past the header.
hasTagSection :: ByteString -> Bool
hasTagSection bytes = tagSectionId `BS.elem` BS.drop 8 bytes

-- | True when the @exn-table@ section name appears past the header.
hasCustomSection :: ByteString -> Bool
hasCustomSection bytes =
  BS.isInfixOf sectionName (BS.drop 8 bytes)
  where
    sectionName = BS.pack [0x65, 0x78, 0x6E, 0x2D, 0x74, 0x61, 0x62, 0x6C, 0x65]

-- ---------------------------------------------------------------------------
-- Main triad
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  let goldenTable = BS.pack (fromHex goldenTableHex)
      goldenTry = BS.pack (fromHex goldenTryHex)
  results <-
    sequence
      [ check "regression/golden-table-bytes"
          (BS.pack (encodeExnTable fixtureTable) == goldenTable)
      , check "regression/golden-try-bytes"
          ( BS.pack (tableTryBytes fixtureTable) == goldenTry
              && BS.pack (tableTryBytes fixtureTable)
                == BS.pack (encodeTryTable fixtureTry)
          )
      , check "regression/probe-custom-section" probeCustomOk
      , check "positive/table-roundtrip" tableRoundtripOk
      , check "positive/try-valid" tryValidOk
      , check "positive/mask-restore" maskRestoreOk
      , check "positive/canon-deterministic" canonDeterministicOk
      , check "positive/delivery-table" deliveryTableOk
      , check "positive/tag-codec" tagCodecOk
      , check "positive/probe-assembles" probeAssemblesOk
      , check "negative/out-of-range-tag"
          (all (isRefusal "exn-dispatch:") dispatchTagRefusals
            && all (isRefusal "exn-table:") tableTagRefusals)
      , check "negative/unbalanced-catch" unbalancedRefusals
      , check "negative/bare-tag-payload" bareTagRefusals
      , check "negative/missing-mask-restore" missingRestoreRefusals
      , check "negative/unspilled-frame" unspilledRefusals
      , check "negative/exnref-leak" exnrefLeakRefusals
      , check "negative/arity-mismatch" arityMismatchRefusals
      , check "negative/arity-table-bounds" arityBoundRefusals
      , check "negative/truncated-vector"
          (all (isRefusal "exn-table:") tableTruncRefusals
            && all (isRefusal "exn-dispatch:") dispatchTruncRefusals)
      , check "negative/bad-clause-opcode" badOpcodeRefusals
      ]
  bytesOk <- emitProbeBytes
  bytesCheck <- check "bytes/emit-ok" bytesOk
  if and results && bytesCheck
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w183 wasmgc exn table triad"
      exitFailure

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

-- | The probe module carries the tag section and the @exn-table@
-- custom section.
probeCustomOk :: Bool
probeCustomOk =
  case assembleExnTableProbe fixtureSigs fixtureTags fixtureTable of
    Right bytes -> hasTagSection bytes && hasCustomSection bytes
    Left _ -> False

-- | The table re-encodes byte-exactly and decodes back; each frame
-- lowers to its Slice 16 catch clause.
tableRoundtripOk :: Bool
tableRoundtripOk =
  decodeExnTable fixtureTagCount fixtureLabelBound
    (BS.pack (encodeExnTable fixtureTable))
      == Right fixtureTable
    && map frameToCatchClause (etFrames fixtureTable)
      == [CatchTag 0 0, CatchRef 1 1, CatchAllRef 2]
    && tableToTryTable fixtureTable == fixtureTry
    && checkExnTable fixtureTagCount fixtureLabelBound fixtureTable == Right ()
    && decodeExnFrameAt fixtureTagCount fixtureLabelBound
        (BS.pack (encodeExnFrame frame0)) 0
        == Right (frame0, 9)
  where
    frame0 :: ExnFrame
    frame0 = case etFrames fixtureTable of
      (frame : _) -> frame
      [] -> ExnFrame CK_Catch HopCatch 0 0 0 True True True 0

-- | The lowered header re-checks under Slice 16 bounds and decodes
-- back to the fixture clauses.
tryValidOk :: Bool
tryValidOk =
  checkTryTable 8 fixtureTagCount fixtureLabelBound fixtureTry == Right ()
    && decodeTryTableAt 8 fixtureTagCount fixtureLabelBound
        (BS.pack (tableTryBytes fixtureTable)) 0
        == Right (fixtureTry, 11)

-- | Protected frames restore the mask depth in nesting order; plain
-- @catch#@ needs no restore clause.
maskRestoreOk :: Bool
maskRestoreOk =
  map efSavedDepth (etFrames fixtureTable) == [0, 1, 2]
    && all efRestoresMask (etFrames fixtureTable)
    && checkExnTable fixtureTagCount fixtureLabelBound
        (ExnTable [(0, 0)] [ExnFrame CK_Catch HopCatch 0 0 0 False True True 0])
          == Right ()

-- | Canonicalization is deterministic: reference and B3 passes agree,
-- packing is idempotent, and the duplicate check agrees with the
-- table verdict.
canonDeterministicOk :: Bool
canonDeterministicOk =
  canonExnTable dupTable == canonDup
    && canonExnTableB3 dupTable == canonDup
    && canonExnTable canonDup == canonDup
    && canonExnTableB3 canonDup == canonDup
    && coalesceExnFrames (etFrames dupTable)
        == coalesceExnFramesB3 (etFrames dupTable)
    && checkDistinctB3 [0, 1] == Right ()

-- | The six mask/class delivery decisions plus the mask codec
-- round-trip.
deliveryTableOk :: Bool
deliveryTableOk =
  deliveryDecision Unmasked ExnSync == DeliverNow
    && deliveryDecision MaskedInterruptible ExnSync == DeliverNow
    && deliveryDecision MaskedUninterruptible ExnSync == DeliverNow
    && deliveryDecision Unmasked ExnAsync == DeliverNow
    && deliveryDecision MaskedInterruptible ExnAsync == DeferUntilUnmask
    && deliveryDecision MaskedUninterruptible ExnAsync == DeferUntilUnmask
    && encodeMaskState Unmasked == [0x00]
    && encodeMaskState MaskedInterruptible == [0x01]
    && encodeMaskState MaskedUninterruptible == [0x02]
    && decodeMaskStateAt (BS.pack [0x00]) 0 == Right (Unmasked, 1)
    && decodeMaskStateAt (BS.pack [0x01]) 0 == Right (MaskedInterruptible, 1)
    && decodeMaskStateAt (BS.pack [0x02]) 0 == Right (MaskedUninterruptible, 1)

-- | Tag section and throw immediates round-trip; out-of-range tag
-- indices are constructed in the negative legs, not here.
tagCodecOk :: Bool
tagCodecOk =
  decodeTagSection 8 (encodeTagSection fixtureTags) == Right fixtureTags
    && BS.pack (encodeThrow 0) == BS.pack [0x08, 0x00]
    && BS.pack (encodeThrow 1) == BS.pack [0x08, 0x01]
    && decodeThrowAt fixtureTagCount (BS.pack [0x08, 0x01]) 0 == Right (1, 2)
    && decodeCatchClauseAt fixtureTagCount fixtureLabelBound
        (BS.pack [0x00, 0x00, 0x00]) 0
        == Right (CatchTag 0 0, 3)

-- | The probe module assembles: magic, version, a type section, the
-- tag section, and the @exn-table@ custom section.
probeAssemblesOk :: Bool
probeAssemblesOk =
  case assembleExnTableProbe fixtureSigs fixtureTags fixtureTable of
    Right bytes ->
      BS.take 8 bytes == BS.pack [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]
        && BS.index bytes 8 == 0x01
        && hasTagSection bytes
        && hasCustomSection bytes
    Left _ -> False

-- | Slice 16 tag-index refusals: throw, catch-clause decode, and
-- header check past the 2-tag table.
dispatchTagRefusals :: [Either String ()]
dispatchTagRefusals =
  [ asUnit (decodeThrowAt fixtureTagCount (BS.pack [0x08, 0x02]) 0)
  , asUnit
      (decodeCatchClauseAt fixtureTagCount fixtureLabelBound (BS.pack [0x00, 0x02, 0x00]) 0)
  , asUnit
      (checkTryTable 8 fixtureTagCount fixtureLabelBound
        (TryTable TryNoResult [CatchTag 7 0]))
  ]

-- | Table tag-index refusals: frame decode and table check past the
-- 2-tag table, plus dangling and duplicate arity entries
-- (See Note [Arity table bounds] in 'WasmGcExnTable').
tableTagRefusals :: [Either String ()]
tableTagRefusals =
  [ asUnit
      (decodeExnFrameAt fixtureTagCount fixtureLabelBound
        (BS.pack (encodeExnFrame (ExnFrame CK_Catch HopCatch 2 0 0 True True True 0))) 0)
  , asUnit
      (checkExnTable fixtureTagCount fixtureLabelBound
        (ExnTable [(0, 0)] [ExnFrame CK_Catch HopCatch 9 0 0 True True True 0]))
  ]

-- | Empty catch/frame vectors are unbalanced
-- (See Note [Unbalanced catch tables] in each slice): header check,
-- table check, decode-then-check, and probe assembly all refuse.
unbalancedRefusals :: Bool
unbalancedRefusals =
  isRefusal "exn-dispatch:"
    (asUnit (checkTryTable 8 fixtureTagCount fixtureLabelBound
      (TryTable TryNoResult [])))
    && isRefusal "exn-table:"
      (asUnit (checkExnTable fixtureTagCount fixtureLabelBound emptyTable))
    && isRefusal "exn-table:" decodedEmptyChecked
    && isRefusal "exn-table:"
      (asUnit (assembleExnTableProbe fixtureSigs fixtureTags emptyTable))
  where
    decodedEmptyChecked :: Either String ()
    decodedEmptyChecked =
      case decodeExnTable fixtureTagCount fixtureLabelBound
             (BS.pack (encodeExnTable emptyTable)) of
        Left err -> Left err
        Right tab -> checkExnTable fixtureTagCount fixtureLabelBound tab

-- | Bare clauses carry no tag: nonzero payloads are refused at decode
-- and at check alike.
bareTagRefusals :: Bool
bareTagRefusals =
  all (isRefusal "exn-table:")
    [ asUnit
        (decodeExnFrameAt 8 8
          (BS.pack (encodeExnFrame (ExnFrame CK_CatchAll HopCatch 5 0 0 True True True 0))) 0)
    , asUnit
        (decodeExnFrameAt 8 8
          (BS.pack (encodeExnFrame (ExnFrame CK_CatchAllRef HopCatch 1 0 0 True True True 0))) 0)
    , asUnit
        (checkExnTable 8 8
          (ExnTable [(0, 0)] [ExnFrame CK_CatchAll HopCatch 5 0 0 True True True 0]))
    ]

-- | Protected frames without a mask-restore clause are refused;
-- unprotected @catch#@ frames stay valid without one.
missingRestoreRefusals :: Bool
missingRestoreRefusals =
  all (isRefusal "exn-table:")
    [ asUnit
        (checkExnTable fixtureTagCount fixtureLabelBound
          (ExnTable [(1, 1)] [ExnFrame CK_CatchRef HopMasked 1 1 1 False True True 1]))
    , asUnit
        (checkExnTable fixtureTagCount fixtureLabelBound
          (ExnTable [(0, 0)] [ExnFrame CK_CatchAllRef HopUninterruptible 0 2 2 False True True 0]))
    ]

-- | Unspilled explicit frames are refused: unique live Haskell state
-- must already sit on the unwinding stack across the unwind.
unspilledRefusals :: Bool
unspilledRefusals =
  all (isRefusal "exn-table:")
    [ asUnit
        (checkExnTable fixtureTagCount fixtureLabelBound
          (ExnTable [(0, 0)] [ExnFrame CK_Catch HopCatch 0 0 0 True False True 0]))
    , asUnit
        (checkExnTable fixtureTagCount fixtureLabelBound
          (ExnTable [(1, 1)] [ExnFrame CK_CatchRef HopMasked 1 1 1 True False True 1]))
    ]

-- | Unregistered payload handles leak raw closures and are refused.
exnrefLeakRefusals :: Bool
exnrefLeakRefusals =
  all (isRefusal "exn-table:")
    [ asUnit
        (checkExnTable fixtureTagCount fixtureLabelBound
          (ExnTable [(0, 0)] [ExnFrame CK_Catch HopCatch 0 0 0 True True False 0]))
    , asUnit
        (checkExnTable fixtureTagCount fixtureLabelBound
          (ExnTable [(1, 1)] [ExnFrame CK_CatchRef HopMasked 1 1 1 True True False 1]))
    ]

-- | Tag arities must match: a tag-1 frame declaring arity 0, a tag-0
-- frame declaring arity 1, a tag without an arity entry, and a
-- @catch_all@ with non-empty arity are all refused.
arityMismatchRefusals :: Bool
arityMismatchRefusals =
  all (isRefusal "exn-table:")
    [ asUnit
        (checkExnTable fixtureTagCount fixtureLabelBound
          (ExnTable [(0, 0), (1, 1)] [ExnFrame CK_CatchRef HopMasked 1 1 1 True True True 0]))
    , asUnit
        (checkExnTable fixtureTagCount fixtureLabelBound
          (ExnTable [(0, 0), (1, 1)] [ExnFrame CK_Catch HopCatch 0 0 0 True True True 1]))
    , asUnit
        (checkExnTable fixtureTagCount fixtureLabelBound
          (ExnTable [(0, 0)] [ExnFrame CK_CatchRef HopMasked 1 1 1 True True True 1]))
    , asUnit
        (checkExnTable fixtureTagCount fixtureLabelBound
          (ExnTable [(0, 0)] [ExnFrame CK_CatchAll HopCatch 0 0 0 True True True 1]))
    ]

-- | Arity tables naming a tag past the tag table, or naming the same
-- tag twice, are refused before any frame is admitted
-- (See Note [Arity table bounds] in 'WasmGcExnTable').
arityBoundRefusals :: Bool
arityBoundRefusals =
  all (isRefusal "exn-table:")
    [ asUnit
        (checkExnTable fixtureTagCount fixtureLabelBound
          (ExnTable [(9, 0)] [ExnFrame CK_Catch HopCatch 0 0 0 True True True 0]))
    , asUnit
        (checkExnTable fixtureTagCount fixtureLabelBound
          (ExnTable [(0, 0), (0, 1)] [ExnFrame CK_Catch HopCatch 0 0 0 True True True 0]))
    , asUnit (checkDistinctB3 [1, 1])
    ]

-- | Cut points for the truncation probe: empty, 1-byte, mid-header,
-- mid-body, and all-but-last inputs.
truncCuts :: ByteString -> [Int]
truncCuts golden =
  [0, 1, 2, 3, 5, BS.length golden `div` 2, BS.length golden - 1]

-- | Every truncation cut of the golden table bytes, plus empty
-- inputs, the wrong magic, and one trailing garbage byte, is
-- refused.
tableTruncRefusals :: [Either String ()]
tableTruncRefusals =
  [ asUnit (decodeExnTable fixtureTagCount fixtureLabelBound (BS.take cut goldenTable))
  | cut <- truncCuts goldenTable
  ]
    ++ [ asUnit (decodeExnTable fixtureTagCount fixtureLabelBound BS.empty)
       , asUnit (decodeExnTable fixtureTagCount fixtureLabelBound
           (BS.pack [0x00, 0x61, 0x73, 0x6D]))
       , asUnit (decodeExnTable fixtureTagCount fixtureLabelBound
           (goldenTable `BS.append` BS.pack [0x00]))
       ]
  where
    goldenTable :: ByteString
    goldenTable = BS.pack (fromHex goldenTableHex)

-- | Every truncation cut of the golden @try_table@ header, plus
-- empty and truncated throw/catch inputs, is refused.
dispatchTruncRefusals :: [Either String ()]
dispatchTruncRefusals =
  [ asUnit (decodeTryTableAt 8 fixtureTagCount fixtureLabelBound (BS.take cut goldenTry) 0)
  | cut <- truncCuts goldenTry
  ]
    ++ [ asUnit (decodeTryTableAt 8 fixtureTagCount fixtureLabelBound BS.empty 0)
       , asUnit (decodeThrowAt fixtureTagCount (BS.pack [0x08]) 0)
       , asUnit (decodeCatchClauseAt fixtureTagCount fixtureLabelBound (BS.pack [0x00, 0x00]) 0)
       ]
  where
    goldenTry :: ByteString
    goldenTry = BS.pack (fromHex goldenTryHex)

-- | Clause bytes past @0x03@ and handler bytes past @0x02@ are
-- refused at decode time.
badOpcodeRefusals :: Bool
badOpcodeRefusals =
  all (isRefusal "exn-table:")
    [ asUnit (clauseOfByte 0x04)
    , asUnit (handlerOfByte 0x09)
    , asUnit
        (decodeExnFrameAt fixtureTagCount fixtureLabelBound
          (BS.pack [0x04, 0x00, 0x00, 0x00, 0x00, 0x01, 0x01, 0x01, 0x00]) 0)
    , asUnit
        (decodeExnFrameAt fixtureTagCount fixtureLabelBound
          (BS.pack [0x00, 0x03, 0x00, 0x00, 0x00, 0x01, 0x01, 0x01, 0x00]) 0)
    ]

-- | Emit the probe module for the external wasmtime leg when
-- W183_WASM_OUT names a path; True when unset.
emitProbeBytes :: IO Bool
emitProbeBytes = do
  mOut <- lookupEnv "W183_WASM_OUT"
  case mOut of
    Nothing -> return True
    Just path ->
      case assembleExnTableProbe fixtureSigs fixtureTags fixtureTable of
        Left err -> do
          hPutStrLn stderr ("bytes emit failed: " ++ err)
          return False
        Right bytes -> do
          BS.writeFile path bytes
          return True
"""


REGRESSION_LINES = (
    "PASS regression/golden-table-bytes",
    "PASS regression/golden-try-bytes",
    "PASS regression/probe-custom-section",
)

POSITIVE_LINES = (
    "PASS positive/table-roundtrip",
    "PASS positive/try-valid",
    "PASS positive/mask-restore",
    "PASS positive/canon-deterministic",
    "PASS positive/delivery-table",
    "PASS positive/tag-codec",
    "PASS positive/probe-assembles",
)

NEGATIVE_LINES = (
    "PASS negative/out-of-range-tag",
    "PASS negative/unbalanced-catch",
    "PASS negative/bare-tag-payload",
    "PASS negative/missing-mask-restore",
    "PASS negative/unspilled-frame",
    "PASS negative/exnref-leak",
    "PASS negative/arity-mismatch",
    "PASS negative/arity-table-bounds",
    "PASS negative/truncated-vector",
    "PASS negative/bad-clause-opcode",
)

BYTES_LINES = ("PASS bytes/emit-ok",)

MAKE_TARGETS = (
    "check-wasmgc-exn-table",
    "check-wasmgc-exn-dispatch",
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


def _wasmtime() -> str | None:
    """Resolve wasmtime 47, or None (the wasmtime leg skips)."""
    candidates = [os.environ.get("WASMTIME"), shutil.which("wasmtime"),
                  WASMTIME_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _run_probe(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    """Build the exn-table probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW183Probe.hs"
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
    env = dict(os.environ)
    env["W183_WASM_OUT"] = str(tmp / "w183-exn-probe.wasm")
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
        env=env,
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


class MbW183Triad(unittest.TestCase):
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
        cls.wasm_path = tmp / "w183-exn-probe.wasm"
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

    # -- emitted bytes validate under the real engine -----------------

    def test_bytes_emitted(self) -> None:
        for line in BYTES_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w183-exn-probe.wasm")

    def test_wasmtime_compiles_probe_bytes(self) -> None:
        wasmtime = _wasmtime()
        if wasmtime is None:
            self.skipTest("no wasmtime available (WASMTIME/PATH)")
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w183-exn-probe.wasm")
        out = self.wasm_path.with_suffix(".cwasm")
        run = subprocess.run(
            [wasmtime, "compile", str(self.wasm_path), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(
            run.returncode, 0,
            msg="wasmtime compile rejected the exn-table probe module:\n"
            f"{(run.stdout + run.stderr)[-4000:]}")

    def test_wasmtime_rejects_truncated_bytes(self) -> None:
        wasmtime = _wasmtime()
        if wasmtime is None:
            self.skipTest("no wasmtime available (WASMTIME/PATH)")
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w183-exn-probe.wasm")
        trunc = self.wasm_path.with_name("w183-exn-probe-trunc.wasm")
        trunc.write_bytes(self.wasm_path.read_bytes()[:20])
        out = trunc.with_suffix(".cwasm")
        run = subprocess.run(
            [wasmtime, "compile", str(trunc), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertNotEqual(
            run.returncode, 0,
            msg="wasmtime compile accepted truncated exn-table bytes")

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

