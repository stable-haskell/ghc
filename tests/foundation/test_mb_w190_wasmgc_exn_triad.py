#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: WasmGC exception-table lowering, catch-tag
dispatch bounds, and safepoint frame spilling (w190).

Defects (owned files ``native-hs/wasmgc/WasmGcExnDispatch.hs``,
``native-hs/wasmgc/WasmGcExnTable.hs``,
``native-hs/wasmgc/WasmGcRtsSafepoint.hs``):

* Unbalanced dispatch: ``checkCastDispatch`` admitted a
  ``CastDispatch`` with zero arms (``Right ()``).  An arm-less
  dispatch tests nothing, so the lowering that emitted it installed
  no live arm to fire -- the same unbalanced shape ``checkTryTable``
  and ``checkExnTable`` already refuse (See Note [Unbalanced catch
  tables]).  The decoder already refused it (empty dispatch decode),
  so check disagreed with decode on the same shape.
* Ambiguous spill identity: ``checkSafepointLiveness`` admitted two
  frames sharing one ``sfId``, and ``checkLoopPolls`` admitted two
  polls sharing one ``ppLoopId`` -- while ``canonSafepointTable``
  refuses both shapes.  Two frames claiming one explicit-stack slot
  leave spill-slot ownership ambiguous at the yield boundary, so the
  collector cannot determine the live set for that frame; two polls
  naming one loop leave the counter bound ambiguous.  Check and canon
  disagreed on the same tables.
* Anonymous flag refusal: ``readFlagAt`` ignored its name argument,
  so corrupt mask-restore/spill/registered bytes all reported the
  same ``bad flag byte`` refusal, hiding which discipline broke.

Fix: ``checkCastDispatch`` refuses arm-less dispatches;
``checkSafepointLiveness``/``checkLoopPolls`` (plus the ``B11`` twin)
refuse duplicate frame/poll ids with the exact ``canonSafepointTable``
messages; ``readFlagAt`` names the violated flag.  No encoder byte
changes, so every golden holds.

Triad (INV-QUAL-007), self-contained Haskell probe over the pure
slices (no benchmark emitters, INV-TEST-004 scope discipline):

* regression: byte-pinned goldens (tag section, try header, cast
  dispatch, exn table, safepoint table, frame, poll) plus exact
  refusal-message pins for the three fixes; any drift fails first;
* positive (+): codec round-trips, delivery tables, dispatch decode,
  canon/B3/B11 agreement + idempotence, liveness admission, probe
  assembly;
* negative (-): unbalanced empties, tag/label/type bound violations,
  mask/flag/attribute violations, missing mask-restore, unspilled
  frames, unregistered payloads, arity mismatches, duplicate
  frame/poll ids, truncation -- every leg fail-closed with the slice
  prefix.

Failing-first evidence: against the pre-fix sources the new
``regression/unbalanced-dispatch-message``,
``regression/dup-frame-id-message``,
``regression/dup-poll-id-message`` and
``regression/flag-name-messages`` legs report ``FAIL`` (empty shapes
admitted as ``Right ()``, flags misnamed), and the
``negative/unbalanced-empty`` / ``negative/safepoint-bounds`` batches
report ``FAIL``; after the fix all legs pass.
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
    "/nix/store/306s97mvw5slpg6h7nb26xy37dhy4xk0-gnumake-4.4.1/bin/make",
    "/nix/store/531m4zdgqpmnqfni19y3lj4kh98yy0-gnumake-4.4.1/bin/make",
)

# wasmtime 47 on this host; ``$WASMTIME`` and ``PATH`` win when
# present (mirrors the PINNED_GHC convention above).
WASMTIME_DEFAULT = (
    "/nix/store/95mmkpjf1qzscqlvf47jhq97sb43jhl8-wasmtime-47.0.3"
    "/bin/wasmtime"
)

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w190 probe: WasmGC exception-table lowering, catch-tag dispatch
-- bounds, and safepoint frame-spill triad.
module Main (main) where

import Data.List (isInfixOf)
import Data.Word (Word8, Word32)
import System.Environment (lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.Set as Set

import WasmGcAst (FuncType (..), HeapType (..), ValType (..))
import WasmGcExnDispatch
import WasmGcExnTable
import WasmGcRtsSafepoint
import qualified WasmGcLeb128 as L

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

-- | Ambient bounds: 8 types, 2 tags, 3 catch label depths.
fixtureTypeCount :: Word32
fixtureTypeCount = 8

fixtureTagCount :: Word32
fixtureTagCount = 2

fixtureLabelBound :: Word32
fixtureLabelBound = 3

-- | The canonical tags: 0 wraps synchronous Haskell exceptions, 1
-- wraps asynchronous ones.
fixtureTags :: [ExnTag]
fixtureTags = [ExnTag 0, ExnTag 1]

-- | The canonical @try_table@ header: empty result, @catch 0 -> 0@
-- plus @catch_all 1@.
fixtureTry :: TryTable
fixtureTry = TryTable TryNoResult [CatchTag 0 0, CatchAll 1]

-- | The canonical closure dispatch: scrutinee type 3, arms to types
-- 5 (label 0) and 7 (label 1), fallthrough label 2.
fixtureDispatch :: CastDispatch
fixtureDispatch = CastDispatch 3 [CastArm 5 0, CastArm 7 1] 2

-- | A duplicated-shape dispatch: one arm repeats and one arm
-- branches to the fallthrough, so canonicalization has work to do.
dupDisp :: CastDispatch
dupDisp = CastDispatch 3 [CastArm 5 0, CastArm 5 0, CastArm 7 2] 2

-- | The canonical packing of 'dupDisp'.
canonDupDisp :: CastDispatch
canonDupDisp = CastDispatch 3 [CastArm 5 0] 2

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
fixtureTry3 :: TryTable
fixtureTry3 = TryTable TryNoResult
  [CatchTag 0 0, CatchRef 1 1, CatchAllRef 2]

-- | An empty (unbalanced) table: no frames to pop, no mask depth to
-- restore (See Note [Unbalanced catch tables] in 'WasmGcExnTable').
emptyTable :: ExnTable
emptyTable = ExnTable [(0, 0)] []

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

-- | The canonical poll checkpoints: loop 0 bounded at 1024, loop 1
-- bounded at 2048.
fixturePolls :: [PollPoint]
fixturePolls = [PollPoint 0 1024, PollPoint 1 2048]

-- | The canonical explicit frames: a spilled update frame holding
-- slots 1-2 unmasked, and a spilled catch frame holding slot 3
-- masked-interruptible.
fixtureFrames :: [StackFrame]
fixtureFrames =
  [ StackFrame 0 FrUpdate [1, 2] 0x00 True
  , StackFrame 1 FrCatch [3] 0x01 True
  ]

-- | The canonical safepoint table over the fixture polls and frames.
fixtureSptTable :: SafepointTable
fixtureSptTable = SafepointTable fixturePolls fixtureFrames

-- | Frames whose live slots resolve to registered roots: slot 7 is a
-- registered weak handle, slot 9 a registered stable handle.
liveFrames :: [StackFrame]
liveFrames =
  [ StackFrame 0 FrUpdate [7] 0x00 True
  , StackFrame 1 FrCatch [9] 0x01 True
  ]

-- | Two frames claiming one explicit-stack identity: the ambiguous
-- spill-ownership shape the liveness gate must refuse.
dupIdFrames :: [StackFrame]
dupIdFrames =
  [ StackFrame 0 FrUpdate [7] 0x00 True
  , StackFrame 0 FrCatch [9] 0x01 True
  ]

-- | The canonical semantic roots: registered weak handle 7 and
-- registered stable handle 9.
fixtureRoots :: [RootDesc]
fixtureRoots =
  [ RootDesc 7 RootWeak True
  , RootDesc 9 RootStable True
  ]

-- ---------------------------------------------------------------------------
-- Goldens and helpers
-- ---------------------------------------------------------------------------

-- | Byte-pinned golden tag section for 'fixtureTags'.
goldenTagHex :: String
goldenTagHex = "0d050200000001"

-- | Byte-pinned golden @try_table@ header for 'fixtureTry'.
goldenTryHex :: String
goldenTryHex = "1f40020000000201"

-- | Byte-pinned golden dispatch bytes for 'fixtureDispatch'.
goldenDispatchHex :: String
goldenDispatchHex = "fb1800000305fb18000103070c02"

-- | Byte-pinned golden table bytes for 'fixtureTable'.
goldenTableHex :: String
goldenTableHex =
  "45585431020000010103000000000001010100010101010101010101030200020201010100"

-- | Byte-pinned golden @try_table@ header for 'fixtureTry3'.
goldenTry3Hex :: String
goldenTry3Hex = "1f40030000000101010302"

-- | Byte-pinned golden safepoint table bytes for 'fixtureSptTable'.
goldenSptHex :: String
goldenSptHex = "53505431020080080180100200000001020102010101010103"

-- | Byte-pinned golden frame bytes for the fixture update frame.
goldenFrameHex :: String
goldenFrameHex = "00000001020102"

-- | Byte-pinned golden poll bytes for @PollPoint 0 1024@.
goldenPollHex :: String
goldenPollHex = "008008"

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

-- | Golden bytes as strict bytestrings.
goldenTagBs :: ByteString
goldenTagBs = BS.pack (fromHex goldenTagHex)

goldenTryBs :: ByteString
goldenTryBs = BS.pack (fromHex goldenTryHex)

goldenDispatchBs :: ByteString
goldenDispatchBs = BS.pack (fromHex goldenDispatchHex)

goldenTableBs :: ByteString
goldenTableBs = BS.pack (fromHex goldenTableHex)

goldenTry3Bs :: ByteString
goldenTry3Bs = BS.pack (fromHex goldenTry3Hex)

goldenSptBs :: ByteString
goldenSptBs = BS.pack (fromHex goldenSptHex)

goldenFrameBs :: ByteString
goldenFrameBs = BS.pack (fromHex goldenFrameHex)

goldenPollBs :: ByteString
goldenPollBs = BS.pack (fromHex goldenPollHex)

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

-- | Decode @n@ dispatch arms plus the trailing @br fallthrough@.
-- The fallthrough index decodes through the shared 'WasmGcLeb128'
-- unsigned codec; any truncation or overlong form fails closed.
decodeDispatch
  :: Word32 -> Word32 -> ByteString -> Int -> Int
  -> Either String (CastDispatch, Int)
decodeDispatch typeCount labelBound bs off n = do
  (scruts, arms, afterArms) <- decodeArms off n
  if afterArms >= BS.length bs
    then Left "exn-dispatch: truncated dispatch fallthrough"
    else if BS.index bs afterArms /= 0x0C
      then Left "exn-dispatch: want br fallthrough opcode 0x0C"
      else case L.decodeU32 bs (afterArms + 1) of
        Left _ -> Left "exn-dispatch: bad dispatch fallthrough"
        Right (fall, next) -> case scruts of
          [] -> Left "exn-dispatch: empty dispatch decode"
          scrut : rest
            | all (== scrut) rest && fall < labelBound ->
                Right (CastDispatch scrut arms fall, next)
            | otherwise -> Left "exn-dispatch: dispatch bounds mismatch"
  where
    decodeArms pos 0 = Right ([], [], pos)
    decodeArms pos k = do
      (scrut, arm, mid) <- decodeCastArmAt typeCount labelBound bs pos
      (scruts, arms, final) <- decodeArms mid (k - 1)
      Right (scrut : scruts, arm : arms, final)

-- ---------------------------------------------------------------------------
-- Main triad
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  results <-
    sequence
      [ check "regression/golden-tag-section"
          (encodeTagSection fixtureTags == goldenTagBs)
      , check "regression/golden-try-bytes"
          (BS.pack (encodeTryTable fixtureTry) == goldenTryBs)
      , check "regression/golden-cast-dispatch"
          (BS.pack (encodeCastDispatch fixtureDispatch) == goldenDispatchBs)
      , check "regression/golden-exn-table"
          (BS.pack (encodeExnTable fixtureTable) == goldenTableBs)
      , check "regression/golden-safepoint-table"
          (BS.pack (encodeSafepointTable fixtureSptTable) == goldenSptBs)
      , check "regression/golden-frame-poll-bytes"
          ( BS.pack (encodeFrame (StackFrame 0 FrUpdate [1, 2] 0x00 True))
              == goldenFrameBs
              && BS.pack (encodePoll (PollPoint 0 1024)) == goldenPollBs
          )
      , check "regression/unbalanced-dispatch-message"
          (checkCastDispatch fixtureTypeCount fixtureLabelBound (CastDispatch 3 [] 2)
            == Left "exn-dispatch: unbalanced cast dispatch: no arms")
      , check "regression/dup-frame-id-message"
          (checkSafepointLiveness dupIdFrames fixtureRoots
            == Left "rts-safepoint: duplicate frame id: 0")
      , check "regression/dup-poll-id-message"
          (checkLoopPolls [PollPoint 0 1, PollPoint 0 2] [LoopEdge 0 True]
            == Left "rts-safepoint: duplicate poll loop id: 0")
      , check "regression/flag-name-messages" flagNamesOk
      , check "positive/exn-roundtrips" exnRoundtripsOk
      , check "positive/dispatch-decodes" dispatchDecodesOk
      , check "positive/table-roundtrip" tableRoundtripOk
      , check "positive/canon-deterministic" canonDeterministicOk
      , check "positive/delivery-tables" deliveryTablesOk
      , check "positive/safepoint-roundtrip" safepointRoundtripOk
      , check "positive/liveness-admits" livenessAdmitsOk
      , check "positive/probes-assemble" probesAssembleOk
      , check "negative/unbalanced-empty" unbalancedEmptyOk
      , check "negative/dispatch-bounds"
          (all (isRefusal "exn-dispatch:") dispatchBoundRefusals)
      , check "negative/table-bounds"
          (all (isRefusal "exn-table:") tableBoundRefusals)
      , check "negative/safepoint-bounds"
          (all (isRefusal "rts-safepoint:") safepointBoundRefusals)
      ]
  bytesOk <- emitProbeBytes
  bytesCheck <- check "bytes/emit-ok" bytesOk
  if and results && bytesCheck
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w190 wasmgc exn/safepoint triad"
      exitFailure

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

-- | The three exact flag-name pins: corrupt mask-restore, spill, and
-- registered bytes each name the violated discipline.
flagNamesOk :: Bool
flagNamesOk =
  decodeExnFrameAt fixtureTagCount fixtureLabelBound spillBad 0
    == Left "exn-table: bad spill flag byte 9"
    && decodeExnFrameAt fixtureTagCount fixtureLabelBound restoreBad 0
      == Left "exn-table: bad mask-restore flag byte 9"
    && decodeExnFrameAt fixtureTagCount fixtureLabelBound regBad 0
      == Left "exn-table: bad registered flag byte 9"
  where
    spillBad = BS.pack [0x00, 0x00, 0x00, 0x00, 0x00, 0x01, 0x09, 0x01, 0x00]
    restoreBad = BS.pack [0x00, 0x00, 0x00, 0x00, 0x00, 0x09, 0x01, 0x01, 0x00]
    regBad = BS.pack [0x00, 0x00, 0x00, 0x00, 0x00, 0x01, 0x01, 0x09, 0x00]

-- | Tag sections, throw immediates, @exnref@/heap codecs, the mask
-- codec, and the value immediates round-trip exactly.
exnRoundtripsOk :: Bool
exnRoundtripsOk =
  decodeTagSection fixtureTypeCount goldenTagBs == Right fixtureTags
    && BS.pack (encodeThrow 0) == BS.pack [0x08, 0x00]
    && BS.pack (encodeThrow 1) == BS.pack [0x08, 0x01]
    && decodeThrowAt fixtureTagCount (BS.pack [0x08, 0x01]) 0 == Right (1, 2)
    && decodeThrowRefAt (BS.pack [0x0A]) 0 == Right 1
    && encodeExnRef (ExnRef True EH_Exn) == [0x69]
    && encodeExnRef (ExnRef False EH_Exn) == [0x64, 0x69]
    && encodeExnRef (ExnRef True (EH_Var 3)) == [0x63, 0x03]
    && decodeExnRefAt fixtureTypeCount (BS.pack [0x63, 0x03]) 0
      == Right (ExnRef True (EH_Var 3), 2)
    && decodeExnRefAt fixtureTypeCount (BS.pack [0x64, 0x69]) 0
      == Right (ExnRef False EH_Exn, 2)
    && heapToExn (HT_Var 4) == EH_Var 4
    && heapToExn HT_Struct == EH_Abs HT_Struct
    && encodeExnVal EV_I32 == [0x7F]
    && encodeExnVal (EV_Ref (ExnRef True EH_Exn)) == [0x69]
    && decodeExnValAt fixtureTypeCount (BS.pack [0x7F]) 0 == Right (EV_I32, 1)
    && encodeMaskState Unmasked == [0x00]
    && encodeMaskState MaskedInterruptible == [0x01]
    && encodeMaskState MaskedUninterruptible == [0x02]
    && decodeMaskStateAt (BS.pack [0x02]) 0 == Right (MaskedUninterruptible, 1)

-- | The canonical dispatch validates and decodes arm by arm back to
-- the fixture; @ref.test@/@ref.cast@ codecs and the fail-variant
-- encoder shape hold.
dispatchDecodesOk :: Bool
dispatchDecodesOk =
  decodeDispatch fixtureTypeCount fixtureLabelBound goldenDispatchBs 0 2
    == Right (fixtureDispatch, BS.length goldenDispatchBs)
    && checkCastDispatch fixtureTypeCount fixtureLabelBound fixtureDispatch == Right ()
    && encodeRefTest (ExnRef True EH_Exn) == [0xFB, 0x15, 0x69]
    && encodeRefTest (ExnRef False (EH_Var 3)) == [0xFB, 0x14, 0x03]
    && decodeRefTestAt fixtureTypeCount (BS.pack [0xFB, 0x15, 0x69]) 0
      == Right (ExnRef True EH_Exn, 3)
    && encodeRefCast (ExnRef True (EH_Abs HT_Struct)) == [0xFB, 0x17, 0x6B]
    && decodeRefCastAt fixtureTypeCount (BS.pack [0xFB, 0x17, 0x6B]) 0
      == Right (ExnRef True (EH_Abs HT_Struct), 3)
    && encodeBrOnCast 0 (ExnRef False (EH_Var 3)) (ExnRef False (EH_Var 5))
      == [0xFB, 0x18, 0x00, 0x00, 0x03, 0x05]
    && encodeBrOnCastFail 2 (ExnRef True EH_Exn) (ExnRef False (EH_Var 4))
      == [0xFB, 0x19, 0x01, 0x02, 0x69, 0x04]

-- | The table re-encodes byte-exactly and decodes back; each frame
-- lowers to its Slice 16 catch clause; protected frames restore the
-- mask depth in nesting order.
tableRoundtripOk :: Bool
tableRoundtripOk =
  decodeExnTable fixtureTagCount fixtureLabelBound goldenTableBs == Right fixtureTable
    && map frameToCatchClause (etFrames fixtureTable)
      == [CatchTag 0 0, CatchRef 1 1, CatchAllRef 2]
    && tableToTryTable fixtureTable == fixtureTry3
    && BS.pack (tableTryBytes fixtureTable) == goldenTry3Bs
    && BS.pack (tableTryBytes fixtureTable) == BS.pack (encodeTryTable fixtureTry3)
    && checkExnTable fixtureTagCount fixtureLabelBound fixtureTable == Right ()
    && decodeTryTableAt fixtureTypeCount fixtureTagCount fixtureLabelBound
        (BS.pack (tableTryBytes fixtureTable)) 0
        == Right (fixtureTry3, 11)
    && checkTryTable fixtureTypeCount fixtureTagCount fixtureLabelBound fixtureTry3 == Right ()
    && map efSavedDepth (etFrames fixtureTable) == [0, 1, 2]
    && all efRestoresMask (etFrames fixtureTable)
    && checkExnTable fixtureTagCount fixtureLabelBound
        (ExnTable [(0, 0)] [ExnFrame CK_Catch HopCatch 0 0 0 False True True 0])
          == Right ()

-- | Canonicalization is deterministic: reference and B3/B11 passes
-- agree, packing is idempotent, and the duplicate/tail shapes pack
-- to their canonical forms.
canonDeterministicOk :: Bool
canonDeterministicOk =
  canonExnTable dupTable == canonDup
    && canonExnTableB3 dupTable == canonDup
    && canonExnTable canonDup == canonDup
    && coalesceExnFrames (etFrames dupTable)
      == coalesceExnFramesB3 (etFrames dupTable)
    && checkDistinctB3 [0, 1] == Right ()
    && canonCastDispatch dupDisp == canonDupDisp
    && canonCastDispatchB11 dupDisp == canonDupDisp
    && canonCastArmsB3 (cdArms dupDisp) (cdFallthrough dupDisp) == cdArms canonDupDisp
    && canonCastDispatch canonDupDisp == canonDupDisp
    && checkCastDispatch fixtureTypeCount fixtureLabelBound (canonCastDispatch fixtureDispatch)
      == Right ()
    && canonTryTable
        (TryTable TryNoResult [CatchTag 0 0, CatchTag 0 0, CatchAll 1, CatchTag 1 2])
      == TryTable TryNoResult [CatchTag 0 0, CatchAll 1]
    && canonTryTableB11 fixtureTry == fixtureTry

-- | The six mask/class delivery decisions from each slice contract:
-- sync always delivers; async (@throwTo@) delivers only when
-- unmasked.
deliveryTablesOk :: Bool
deliveryTablesOk =
  deliveryDecision Unmasked ExnSync == DeliverNow
    && deliveryDecision MaskedInterruptible ExnSync == DeliverNow
    && deliveryDecision MaskedUninterruptible ExnSync == DeliverNow
    && deliveryDecision Unmasked ExnAsync == DeliverNow
    && deliveryDecision MaskedInterruptible ExnAsync == DeferUntilUnmask
    && deliveryDecision MaskedUninterruptible ExnAsync == DeferUntilUnmask
    && spiDelivery SpiUnmasked True == SpiDeliverNow
    && spiDelivery SpiMaskedInterruptible True == SpiDeliverNow
    && spiDelivery SpiMaskedUninterruptible True == SpiDeliverNow
    && spiDelivery SpiUnmasked False == SpiDeliverNow
    && spiDelivery SpiMaskedInterruptible False == SpiDeferUntilUnmask
    && spiDelivery SpiMaskedUninterruptible False == SpiDeferUntilUnmask

-- | The safepoint table decodes back and re-encodes byte-identically;
-- sorts, live-slot canon, bitmap packing, and the reference/B11/B3
-- canonicalizers agree.
safepointRoundtripOk :: Bool
safepointRoundtripOk =
  decodeSafepointTable goldenSptBs == Right fixtureSptTable
    && BS.pack (encodeSafepointTable fixtureSptTable) == goldenSptBs
    && roundTrips (StackFrame 0 FrUpdate [1, 2] 0x00 True)
    && roundTrips (StackFrame 1 FrCatch [3] 0x01 True)
    && sortSlots [2, 1] == sortSlotsB11 [2, 1]
    && sortPolls [PollPoint 1 7, PollPoint 0 5]
      == sortPollsB11 [PollPoint 1 7, PollPoint 0 5]
    && sortFrames [StackFrame 1 FrCatch [3] 1 True, StackFrame 0 FrUpdate [1, 2] 0 True]
      == sortFramesB11 [StackFrame 1 FrCatch [3] 1 True, StackFrame 0 FrUpdate [1, 2] 0 True]
    && canonLiveSlots [2, 1] == canonLiveSlotsB11 [2, 1]
    && canonSafepointTable shuffled == canonSafepointTableB11 shuffled
    && canonSafepointTable shuffled == canonSafepointTableB3 shuffled
    && encodeLiveBitmap [1, 2] == Right [0x06]
    && encodeLiveBitmap [] == Right []
    && decodeLiveBitmap [0x06] == Right [1, 2]
    && decodeLiveBitmap [0x06, 0x21] == Right [1, 2, 8, 13]
    && (decodeLiveBitmap [0x06, 0x21] >>= encodeLiveBitmap) == Right [0x06, 0x21]
  where
    shuffled :: SafepointTable
    shuffled = SafepointTable
      [PollPoint 1 2048, PollPoint 0 1024]
      [StackFrame 1 FrCatch [3] 0x01 True, StackFrame 0 FrUpdate [2, 1] 0x00 True]
    roundTrips :: StackFrame -> Bool
    roundTrips frame = case decodeFrameAt (BS.pack (encodeFrame frame)) 0 of
      Right (back, next) ->
        back == frame && next == length (encodeFrame frame)
      Left _ -> False

-- | Aligned live slots admit at the yield boundary: spilled frames,
-- registered weak/stable roots, valid polls, live-key steps, and an
-- acyclic finalizer graph (reference, B11, and B3 agree).
livenessAdmitsOk :: Bool
livenessAdmitsOk =
  checkSafepointLiveness liveFrames fixtureRoots == Right ()
    && checkLoopPolls fixturePolls [LoopEdge 0 True, LoopEdge 1 True] == Right ()
    && checkLoopPollsB11 fixturePolls [LoopEdge 0 True, LoopEdge 1 True] == Right ()
    && checkLoopPolls fixturePolls [LoopEdge 0 True]
      == checkLoopPollsB11 fixturePolls [LoopEdge 0 True]
    && checkYieldSpill liveFrames 2 == Right ()
    && checkYieldSpill [] 0 == Right ()
    && checkWeakRef fixtureRoots 7 == Right ()
    && checkWeakRef fixtureRoots 9 == Right ()
    && checkStackFrame (StackFrame 2 FrUnderflow [] 0x02 True) == Right ()
    && checkEphemeronStep [4] (EphemeronStep 4 True True) == Right ()
    && checkEphemeronStep [4] (EphemeronStep 5 False False) == Right ()
    && checkEphemeronStepB11 (Set.fromList [4]) (EphemeronStep 4 True True) == Right ()
    && checkFinalizerGraph [FinalizerEdge 7 8, FinalizerEdge 8 9] == Right ()
    && checkFinalizerGraphB11 [FinalizerEdge 7 8, FinalizerEdge 8 9] == Right ()
    && checkFinalizerGraphB3 [FinalizerEdge 7 8, FinalizerEdge 8 9] == Right ()
    && checkFinalizerGraph [] == Right ()

-- | Both probe modules assemble with the right magic, version, and
-- section framing; out-of-range tags are refused before any byte is
-- emitted; the 70-tag probe (two-byte section length) round-trips.
probesAssembleOk :: Bool
probesAssembleOk =
  case assembleExnProbe fixtureSigs fixtureTags of
    Right bytes ->
      BS.take 8 bytes == BS.pack [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]
        && BS.index bytes 8 == 0x01
        && hasTagSection bytes
        && probe70RoundtripOk
        && case assembleExnTableProbe fixtureSigs fixtureTags fixtureTable of
          Right tab ->
            BS.take 8 tab == BS.pack [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]
              && hasTagSection tab
              && hasCustomSection tab
              && case assembleExnTableProbe fixtureSigs [ExnTag 40] fixtureTable of
                Left err -> "exn-table:" `isInfixOf` err
                Right _ -> False
          Left _ -> False
    Left _ -> False

-- | Seventy tags push the tag payload to @1 + 70 * 2 = 141@ bytes,
-- so the section length takes its two-byte LEB form: the probe
-- module must still assemble and its tag section must decode back to
-- the full tag list.
probe70RoundtripOk :: Bool
probe70RoundtripOk = case assembleExnProbe manySigs manyTags of
  Left _ -> False
  Right bytes -> case splitSections bytes of
    Nothing -> False
    Just tagSec -> decodeTagSection 70 tagSec == Right manyTags
  where
    manyTags = [ExnTag (fromIntegral i) | i <- [0 .. 69 :: Int]]
    manySigs = replicate 70 (FuncType [] [])
    -- Split @magic ++ type section ++ tag section@ off an assembled
    -- probe; 'Nothing' on any framing surprise.  Total: every byte
    -- read is guarded by an explicit length check first.
    splitSections :: ByteString -> Maybe ByteString
    splitSections bytes
      | BS.length bytes < 10 = Nothing
      | BS.take 8 bytes
          /= BS.pack [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00] =
          Nothing
      | BS.index bytes 8 /= 0x01 = Nothing
      | otherwise = case L.decodeU32 bytes 9 of
          Left _ -> Nothing
          Right (len, next) ->
            let tagSec = BS.drop (next + fromIntegral len) bytes
             in case BS.uncons tagSec of
                  Just (sid, _) | sid == tagSectionId -> Just tagSec
                  _ -> Nothing

-- ---------------------------------------------------------------------------
-- Negative legs
-- ---------------------------------------------------------------------------

-- | Empty catch/dispatch/frame vectors are unbalanced (See Note
-- [Unbalanced catch tables] in each slice): header check, table
-- check, dispatch check, decode-then-check, and probe assembly all
-- refuse.
unbalancedEmptyOk :: Bool
unbalancedEmptyOk =
  all (isRefusal "exn-dispatch:")
    [ asUnit (checkTryTable fixtureTypeCount fixtureTagCount fixtureLabelBound
        (TryTable TryNoResult []))
    , asUnit (checkCastDispatch fixtureTypeCount fixtureLabelBound (CastDispatch 3 [] 2))
    ]
    && all (isRefusal "exn-table:")
      [ asUnit (checkExnTable fixtureTagCount fixtureLabelBound emptyTable)
      , decodedEmptyChecked
      , asUnit (assembleExnTableProbe fixtureSigs fixtureTags emptyTable)
      ]
  where
    decodedEmptyChecked :: Either String ()
    decodedEmptyChecked =
      case decodeExnTable fixtureTagCount fixtureLabelBound
             (BS.pack (encodeExnTable emptyTable)) of
        Left err -> Left err
        Right tab -> checkExnTable fixtureTagCount fixtureLabelBound tab

-- | Out-of-range tag/label/type indices, bad mask bytes, bad tag
-- attributes, bad cast flags and arm shapes all fail closed.
dispatchBoundRefusals :: [Either String ()]
dispatchBoundRefusals =
  [ asUnit (decodeThrowAt fixtureTagCount (BS.pack [0x08, 0x02]) 0)
  , asUnit (decodeCatchClauseAt fixtureTagCount fixtureLabelBound (BS.pack [0x00, 0x02, 0x00]) 0)
  , asUnit (decodeCatchClauseAt fixtureTagCount fixtureLabelBound (BS.pack [0x01, 0x09, 0x00]) 0)
  , asUnit (decodeCatchClauseAt fixtureTagCount fixtureLabelBound (BS.pack [0x00, 0x00, 0x09]) 0)
  , asUnit (decodeCatchClauseAt fixtureTagCount fixtureLabelBound (BS.pack [0x04, 0x00]) 0)
  , asUnit (decodeBrOnCastAt fixtureTypeCount fixtureLabelBound (BS.pack [0xFB, 0x18, 0x04, 0x00, 0x03, 0x05]) 0)
  , asUnit (decodeBrOnCastAt fixtureTypeCount fixtureLabelBound (BS.pack [0xFB, 0x18, 0x00, 0x09, 0x03, 0x05]) 0)
  , asUnit (decodeBrOnCastAt fixtureTypeCount fixtureLabelBound (BS.pack [0xFB, 0x18, 0x00, 0x00, 0x03, 0x2A]) 0)
  , asUnit (decodeBrOnCastAt fixtureTypeCount fixtureLabelBound (BS.pack [0xFC, 0x18, 0x00, 0x00, 0x03, 0x05]) 0)
  , asUnit (decodeBrOnCastAt fixtureTypeCount fixtureLabelBound (BS.pack [0xFB]) 0)
  , asUnit (decodeRefTestAt fixtureTypeCount (BS.pack [0xFB, 0x10, 0x69]) 0)
  , asUnit (decodeRefCastAt fixtureTypeCount (BS.pack [0xFB, 0x17, 0x2A]) 0)
  , asUnit (decodeTryResultAt fixtureTypeCount (BS.pack [0x2A]) 0)
  , asUnit (decodeTagSection fixtureTypeCount (BS.pack [0x0D, 0x03, 0x01, 0x00, 0x2A]))
  , asUnit (decodeTagSection fixtureTypeCount (BS.pack [0x0D, 0x02, 0x01, 0x01, 0x00]))
  , asUnit (decodeTagSection fixtureTypeCount (BS.pack [0x02, 0x05, 0x02, 0x00, 0x00, 0x00, 0x01]))
  , asUnit (decodeMaskStateAt (BS.pack [0x03]) 0)
  , asUnit (decodeMaskStateAt (BS.pack [0xFF]) 0)
  , asUnit (decodeMaskStateAt BS.empty 0)
  , asUnit (decodeCastArmAt fixtureTypeCount fixtureLabelBound (BS.pack [0xFB, 0x19, 0x00, 0x00, 0x03, 0x05]) 0)
  , asUnit (decodeCastArmAt fixtureTypeCount fixtureLabelBound
      (BS.pack (encodeBrOnCast 0 (ExnRef True EH_Exn) (ExnRef False (EH_Var 5)))) 0)
  , asUnit (decodeCastArmAt fixtureTypeCount fixtureLabelBound
      (BS.pack (encodeBrOnCast 0 (ExnRef False (EH_Abs HT_Struct)) (ExnRef False (EH_Var 5)))) 0)
  , asUnit (checkTryTable fixtureTypeCount fixtureTagCount fixtureLabelBound
      (TryTable TryNoResult [CatchTag 7 0]))
  , asUnit (checkTryTable fixtureTypeCount fixtureTagCount fixtureLabelBound
      (TryTable (TrySig 40) []))
  , asUnit (checkCastDispatch fixtureTypeCount fixtureLabelBound (CastDispatch 40 [CastArm 5 0] 2))
  , asUnit (checkCastDispatch fixtureTypeCount fixtureLabelBound (CastDispatch 3 [CastArm 40 0] 2))
  , asUnit (checkCastDispatch fixtureTypeCount fixtureLabelBound (CastDispatch 3 [CastArm 5 9] 2))
  , asUnit (checkCastDispatch fixtureTypeCount fixtureLabelBound (CastDispatch 3 [CastArm 5 0] 7))
  ]
  ++ [ asUnit (decodeTryTableAt fixtureTypeCount fixtureTagCount fixtureLabelBound
        (BS.take cut goldenTryBs) 0)
     | cut <- truncCuts goldenTryBs
     ]
  ++ [ asUnit (decodeThrowAt fixtureTagCount (BS.pack [0x08]) 0)
     , asUnit (decodeCatchClauseAt fixtureTagCount fixtureLabelBound (BS.pack [0x00, 0x00]) 0)
     ]

-- | Out-of-range label depths, missing mask-restore clauses,
-- unregistered payload handles, arity mismatches, dangling or
-- duplicate arity entries, invalid clause opcodes, unspilled frames,
-- bare-clause tag payloads, and truncated vectors all fail closed.
tableBoundRefusals :: [Either String ()]
tableBoundRefusals =
  [ asUnit (decodeExnFrameAt fixtureTagCount fixtureLabelBound
      (BS.pack [0x00, 0x00, 0x00, 0x09, 0x00, 0x01, 0x01, 0x01, 0x00]) 0)
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0)] [ExnFrame CK_Catch HopCatch 0 7 0 True True True 0]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(1, 1)] [ExnFrame CK_CatchRef HopMasked 1 1 1 False True True 1]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0)] [ExnFrame CK_CatchAllRef HopUninterruptible 0 2 2 False True True 0]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0)] [ExnFrame CK_Catch HopCatch 0 0 0 True True False 0]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(1, 1)] [ExnFrame CK_CatchRef HopMasked 1 1 1 True False True 1]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0), (1, 1)] [ExnFrame CK_CatchRef HopMasked 1 1 1 True True True 0]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0), (1, 1)] [ExnFrame CK_Catch HopCatch 0 0 0 True True True 1]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0)] [ExnFrame CK_CatchRef HopMasked 1 1 1 True True True 1]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0)] [ExnFrame CK_CatchAll HopCatch 0 0 0 True True True 1]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(9, 0)] [ExnFrame CK_Catch HopCatch 0 0 0 True True True 0]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0), (0, 1)] [ExnFrame CK_Catch HopCatch 0 0 0 True True True 0]))
  , asUnit (clauseOfByte 0x04)
  , asUnit (handlerOfByte 0x09)
  , asUnit (decodeExnFrameAt fixtureTagCount fixtureLabelBound
      (BS.pack [0x04, 0x00, 0x00, 0x00, 0x00, 0x01, 0x01, 0x01, 0x00]) 0)
  , asUnit (decodeExnFrameAt fixtureTagCount fixtureLabelBound
      (BS.pack [0x00, 0x03, 0x00, 0x00, 0x00, 0x01, 0x01, 0x01, 0x00]) 0)
  , asUnit (decodeExnFrameAt 8 8
      (BS.pack (encodeExnFrame (ExnFrame CK_CatchAll HopCatch 5 0 0 True True True 0))) 0)
  , asUnit (checkExnTable 8 8
      (ExnTable [(0, 0)] [ExnFrame CK_CatchAll HopCatch 5 0 0 True True True 0]))
  ]
  ++ [ asUnit (decodeExnTable fixtureTagCount fixtureLabelBound (BS.take cut goldenTableBs))
     | cut <- truncCuts goldenTableBs
     ]
  ++ [ asUnit (decodeExnTable fixtureTagCount fixtureLabelBound BS.empty)
     , asUnit (decodeExnTable fixtureTagCount fixtureLabelBound (BS.pack [0x00, 0x61, 0x73, 0x6D]))
     , asUnit (decodeExnTable fixtureTagCount fixtureLabelBound
         (goldenTableBs `BS.append` BS.pack [0x00]))
     ]

-- | Poll-free backedges, missing or unspilled frames, raw escapes,
-- finalizer cycles, duplicate frame/poll ids, bad descriptor bytes,
-- out-of-range or duplicate live slots, non-canonical bitmaps, and
-- truncated tables all fail closed.
safepointBoundRefusals :: [Either String ()]
safepointBoundRefusals =
  [ asUnit (checkLoopPolls fixturePolls [LoopEdge 0 False])
  , asUnit (checkLoopPolls fixturePolls [LoopEdge 5 True])
  , asUnit (checkLoopPolls [PollPoint 0 0] [LoopEdge 0 True])
  , asUnit (checkLoopPolls [] [LoopEdge 0 True])
  , asUnit (checkLoopPolls [PollPoint 0 1, PollPoint 0 2] [LoopEdge 0 True])
  , asUnit (checkLoopPollsB11 [PollPoint 0 1, PollPoint 0 2] [LoopEdge 0 True])
  , asUnit (checkSafepointLiveness dupIdFrames fixtureRoots)
  , asUnit (checkSafepointLiveness [StackFrame 0 FrUpdate [11] 0x00 True] fixtureRoots)
  , asUnit (checkYieldSpill [] 2)
  , asUnit (checkYieldSpill [StackFrame 0 FrUpdate [1] 0x00 False] 1)
  , asUnit (checkStackFrame (StackFrame 3 FrUnderflow [] 0x00 False))
  , asUnit (checkStackFrame (StackFrame 4 FrUpdate [1] 0x03 True))
  , asUnit (checkWeakRef fixtureRoots 11)
  , asUnit (checkWeakRef [] 7)
  , asUnit (checkWeakRef [RootDesc 7 RootWeak False] 7)
  , asUnit (checkWeakRef [RootDesc 7 RootEphemeronKey True] 7)
  , asUnit (checkWeakRef [RootDesc 9 RootEphemeronValue True] 9)
  , asUnit (checkEphemeronStep [4] (EphemeronStep 9 True True))
  , asUnit (checkEphemeronStep [4] (EphemeronStep 9 True False))
  , asUnit (checkFinalizerGraph [FinalizerEdge 7 7])
  , asUnit (checkFinalizerGraph [FinalizerEdge 7 8, FinalizerEdge 8 7])
  , asUnit (checkFinalizerGraph [FinalizerEdge 7 8, FinalizerEdge 8 9, FinalizerEdge 9 7])
  , asUnit (checkFinalizerGraphB11 [FinalizerEdge 7 7])
  , asUnit (checkLiveSlots [5000])
  , asUnit (checkLiveSlots [1, 1])
  , asUnit (canonLiveSlots [1, 1])
  , asUnit (canonSafepointTable (SafepointTable [PollPoint 0 1, PollPoint 0 2] []))
  , asUnit (canonSafepointTable (SafepointTable [] dupIdFrames))
  , asUnit (decodeFrameAt (BS.pack [0x00, 0x09, 0x00, 0x01, 0x00]) 0)
  , asUnit (decodeFrameAt (BS.pack [0x00, 0x00, 0x09, 0x01, 0x00]) 0)
  , asUnit (decodeFrameAt (BS.pack [0x00, 0x00, 0x00, 0x09, 0x00]) 0)
  , asUnit (decodeSpiMaskAt (BS.pack [0x03]) 0)
  , asUnit (decodeSpiMaskAt BS.empty 0)
  , asUnit (decodeLiveBitmap (replicate 513 0x00))
  , asUnit (decodeLiveBitmap [0x06, 0x00])
  ]
  ++ [ asUnit (decodeSafepointTable (BS.take cut goldenSptBs)) | cut <- truncCuts goldenSptBs ]
  ++ [ asUnit (decodeSafepointTable BS.empty)
     , asUnit (decodeSafepointTable (BS.pack [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]))
     , asUnit (decodeSafepointTable (goldenSptBs `BS.append` BS.pack [0x00]))
     , asUnit (decodeSafepointTable (BS.pack [0x53, 0x50, 0x54, 0x31, 0x01, 0x00, 0x00, 0x00, 0x00]))
     ]

-- | Cut points for the truncation probe: empty, 1-byte, mid-header,
-- mid-body, and all-but-last inputs.
truncCuts :: ByteString -> [Int]
truncCuts golden =
  [0, 1, 2, 3, BS.length golden `div` 2, BS.length golden - 1]

-- | Emit the probe module for the external wasmtime leg when
-- W190_WASM_OUT names a path; True when unset.
emitProbeBytes :: IO Bool
emitProbeBytes = do
  mOut <- lookupEnv "W190_WASM_OUT"
  case mOut of
    Nothing -> return True
    Just path ->
      case assembleExnProbe fixtureSigs fixtureTags of
        Left err -> do
          hPutStrLn stderr ("bytes emit failed: " ++ err)
          return False
        Right bytes -> do
          BS.writeFile path bytes
          return True
"""


REGRESSION_LINES = (
    "PASS regression/golden-tag-section",
    "PASS regression/golden-try-bytes",
    "PASS regression/golden-cast-dispatch",
    "PASS regression/golden-exn-table",
    "PASS regression/golden-safepoint-table",
    "PASS regression/golden-frame-poll-bytes",
    "PASS regression/unbalanced-dispatch-message",
    "PASS regression/dup-frame-id-message",
    "PASS regression/dup-poll-id-message",
    "PASS regression/flag-name-messages",
)

POSITIVE_LINES = (
    "PASS positive/exn-roundtrips",
    "PASS positive/dispatch-decodes",
    "PASS positive/table-roundtrip",
    "PASS positive/canon-deterministic",
    "PASS positive/delivery-tables",
    "PASS positive/safepoint-roundtrip",
    "PASS positive/liveness-admits",
    "PASS positive/probes-assemble",
)

NEGATIVE_LINES = (
    "PASS negative/unbalanced-empty",
    "PASS negative/dispatch-bounds",
    "PASS negative/table-bounds",
    "PASS negative/safepoint-bounds",
)

BYTES_LINES = ("PASS bytes/emit-ok",)

MAKE_TARGETS = (
    "check-wasmgc-exn-dispatch",
    "check-wasmgc-exn-table",
    "check-wasmgc-safepoint",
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
    """Build the w190 probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW190Probe.hs"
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
    env["W190_WASM_OUT"] = str(tmp / "w190-exn-probe.wasm")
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


class MbW190Triad(unittest.TestCase):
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
        cls.wasm_path = tmp / "w190-exn-probe.wasm"
        cls.make_runs = {t: _run_make(t, 900) for t in MAKE_TARGETS}

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- regression: byte-pinned goldens + exact refusal pins --------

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
            msg="probe did not emit w190-exn-probe.wasm")

    def test_wasmtime_compiles_probe_bytes(self) -> None:
        wasmtime = _wasmtime()
        if wasmtime is None:
            self.skipTest("no wasmtime available (WASMTIME/PATH)")
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w190-exn-probe.wasm")
        out = self.wasm_path.with_suffix(".cwasm")
        run = subprocess.run(
            [wasmtime, "compile", str(self.wasm_path), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(
            run.returncode, 0,
            msg="wasmtime compile rejected the exn probe module:\n"
            f"{(run.stdout + run.stderr)[-4000:]}")

    def test_wasmtime_rejects_truncated_bytes(self) -> None:
        wasmtime = _wasmtime()
        if wasmtime is None:
            self.skipTest("no wasmtime available (WASMTIME/PATH)")
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w190-exn-probe.wasm")
        trunc = self.wasm_path.with_suffix(".trunc.wasm")
        trunc.write_bytes(self.wasm_path.read_bytes()[:20])
        out = trunc.with_suffix(".cwasm")
        run = subprocess.run(
            [wasmtime, "compile", str(trunc), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertNotEqual(
            run.returncode, 0,
            msg="wasmtime compile accepted truncated exn probe bytes")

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

