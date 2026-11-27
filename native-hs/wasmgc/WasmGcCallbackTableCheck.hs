-- SPDX-License-Identifier: Apache-2.0
-- | Batch 40 Slot 5A (Class M) retained-author acceptance check for
-- the WasmGC indirect-call table bounds and re-entrant JS\/WASI
-- callback trampoline slice.
--
-- Drives ONLY the pure callback descriptors ('WasmGcCallbackTable')
-- over hand-built signature\/entry\/table fixtures -- no live
-- runtimes or hand-coded benchmark emitters (INV-TEST-004 scope
-- discipline) -- and asserts the INV-QUAL-007 @+@ \/ @-@ \/
-- regression triad in one @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the canonical
--   callback table (two signatures plus two sealed entries,
--   committed 2, budget 16), one sealed handle-table entry, and one
--   canonical signature all encode to byte-pinned goldens;
-- * positive (@+@): signature codec round-trips, table
--   decode\/re-encode round-trips, @table.grow@ within the
--   capability budget, matching @call_indirect@ type indices with
--   the @br_on_non_null@ null guard, and valid re-entrant
--   callbacks (sealed tokens into unmasked or interruptible
--   frames);
-- * negative (@-@): @table.grow@ above the capability budget, raw
--   @ClosureHdr@\/payload leaks as callback tokens (INV-HEAP-005),
--   mismatched @call_indirect@ type indices, re-entrant callbacks
--   into @maskAsync@ uninterruptible frames, null-@funcref@ trap
--   bypasses, and truncated callback table bytes, all fail closed
--   with a @callback-table:@ refusal and zero crashes.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Word (Word8)
import System.Exit (exitFailure, exitSuccess)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcCallbackTable

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Record one named result; failures print to stdout and fail the run.
-- The @class\/name@ label names the INV-QUAL-007 triad leg explicitly.
report :: IORef Int -> IORef Int -> String -> Bool -> IO ()
report passRef failRef name ok =
  if ok
    then do
      modifyIORef' passRef (1 +)
      putStrLn ("PASS " ++ name)
    else do
      modifyIORef' failRef (1 +)
      putStrLn ("FAIL " ++ name)

-- | Assert every refusal in a batch carries the @callback-table:@
-- prefix; any @Right@ value fails the check.
refusedAll
  :: IORef Int -> IORef Int -> String -> [Either String ()] -> IO ()
refusedAll passRef failRef name results =
  report passRef failRef name (all isRefusal results)
  where
    isRefusal (Left err) = "callback-table:" `isPrefixOf` err
    isRefusal (Right _) = False

-- | Forget a successful value; keeps heterogeneous refusal batches at
-- a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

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

-- | Both canonical entries in dense index order.
fixtureEntries :: [CallbackEntry]
fixtureEntries = [fixtureEntry0, fixtureEntry1]

-- | The canonical callback table: two signatures, two sealed
-- entries, committed size 2, capability budget 16.
fixtureTable :: CallbackTable
fixtureTable = CallbackTable fixtureSigs fixtureEntries 2 16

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

-- ---------------------------------------------------------------------------
-- Main triad
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  passRef <- newIORef 0
  failRef <- newIORef 0
  let step name ok = report passRef failRef name ok
      denyBatch name results = refusedAll passRef failRef name results
      goldenTable = BS.pack (fromHex goldenTableHex)
      goldenEntry = BS.pack (fromHex goldenEntryHex)
      goldenSig = BS.pack (fromHex goldenSigHex)

  -- Regression: byte-pinned goldens.
  step "regression/callback-table-bytes"
    (BS.pack (encodeCallbackTable fixtureTable) == goldenTable)
  step "regression/entry-bytes"
    (BS.pack (encodeEntry fixtureEntry0) == goldenEntry)
  step "regression/sig-bytes"
    (BS.pack (encodeSig fixtureSig0) == goldenSig)

  -- Positive: the signature codec round-trips exactly.
  step "positive/sig-codec-roundtrip" sigCodecOk

  -- Positive: the golden table decodes back and re-encodes
  -- byte-identically.
  step "positive/table-roundtrip"
    ( decodeCallbackTable goldenTable == Right fixtureTable
        && BS.pack (encodeCallbackTable fixtureTable) == goldenTable
    )

  -- Positive: @table.grow@ within the capability budget admits.
  step "positive/valid-grow-within-budget" validGrowOk

  -- Positive: matching @call_indirect@ type indices with the
  -- @br_on_non_null@ null guard admit.
  step "positive/valid-call-indirect-dispatch" validDispatchOk

  -- Positive: sealed tokens into unmasked or interruptible frames
  -- admit re-entry.
  step "positive/valid-reentry-trampoline" validReentryOk

  -- Negative: @table.grow@ above the capability budget fails
  -- closed.
  denyBatch "negative/grow-above-budget" badGrows

  -- Negative: raw guest references as callback tokens fail closed.
  denyBatch "negative/raw-token-leak" badTokens

  -- Negative: mismatched @call_indirect@ type indices fail closed.
  denyBatch "negative/mismatched-type-index" badTypeIdx

  -- Negative: re-entry into @maskAsync@ uninterruptible frames fails
  -- closed.
  denyBatch "negative/uninterruptible-reentry" badReentry

  -- Negative: null-@funcref@ dispatch without the @br_on_non_null@
  -- guard fails closed.
  denyBatch "negative/null-trap-bypass" badNulls

  -- Negative: truncated callback table bytes fail closed.
  denyBatch "negative/truncated-table-bytes"
    (truncRefusals goldenTable goldenEntry goldenSig)

  passed <- readIORef passRef
  failed <- readIORef failRef
  putStrLn ("callback-table: " ++ show passed ++ "/" ++ show (passed + failed) ++ " passed")
  if failed == 0 then exitSuccess else exitFailure

-- | Every signature re-encodes from its decode, and the value\/mask
-- bytes round-trip through their decoders.
sigCodecOk :: Bool
sigCodecOk =
  all roundTrips fixtureSigs
    && sigValOfByte 0x7F == Right CbI32
    && sigValOfByte 0x7E == Right CbI64
    && sigValOfByte 0x7D == Right CbF32
    && sigValOfByte 0x7C == Right CbF64
    && sigValOfByte 0x70 == Right CbFuncref
    && sigValOfByte 0x6F == Right CbExternref
    && sigValByte CbI32 == 0x7F
    && sigValByte CbExternref == 0x6F
    && maskOfByte 0x00 == Right CbUnmasked
    && maskOfByte 0x01 == Right CbMaskedInterruptible
    && maskOfByte 0x02 == Right CbMaskedUninterruptible
    && maskByte CbUnmasked == 0x00
    && maskByte CbMaskedUninterruptible == 0x02
    && tokenKindByte (TokSealed 7) == 0x00
    && tokenKindByte (TokRawClosure 3) == 0x01
    && tokenKindByte (TokRawI31 5) == 0x02
    && tokenId (TokSealed 7) == 7
    && canonSigs [fixtureSig0, fixtureSig1, fixtureSig0] == fixtureSigs
    && sigIndexOf fixtureSigs fixtureSig1 == Right 1
  where
    roundTrips :: CbSig -> Bool
    roundTrips sig = case decodeSigAt (BS.pack (encodeSig sig)) 0 of
      Right (back, next) ->
        back == sig && next == length (encodeSig sig)
      Left _err -> False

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
-- frames and return the verified token id.
validReentryOk :: Bool
validReentryOk =
  checkReentry CbUnmasked (TokSealed 7) == Right 7
    && checkReentry CbMaskedInterruptible (TokSealed 9) == Right 9
    && checkReentry CbUnmasked (TokSealed 7) == Right (tokenId (TokSealed 7))
    && checkTokenSealed (TokSealed 9) == Right 9

-- | Grows past the budget, commits past the budget, budgets past the
-- maximum bound, and entries past the committed size are refused.
badGrows :: [Either String ()]
badGrows =
  [ asUnit (growCallbackTable fixtureTable 15)
  , asUnit (growCallbackTable fixtureTable (maxBound - 1))
  , asUnit (checkCallbackTable (CallbackTable fixtureSigs fixtureEntries 2 2048))
  , asUnit (checkCallbackTable (CallbackTable fixtureSigs fixtureEntries 17 16))
  , asUnit (checkCallbackTable (CallbackTable fixtureSigs fixtureEntries 1 16))
  , asUnit (checkCallbackTable (CallbackTable fixtureSigs [fixtureEntry1] 2 16))
  , asUnit (checkCallbackTable (CallbackTable fixtureSigs [fixtureEntry0, fixtureEntry0] 2 16))
  ]

-- | Raw @ClosureHdr@ and raw payload tokens are refused at the seal
-- check, at the re-entry gate, and inside table validation.
badTokens :: [Either String ()]
badTokens =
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
badTypeIdx :: [Either String ()]
badTypeIdx =
  [ asUnit (checkCallIndirect fixtureSigs 0 1)
  , asUnit (checkCallIndirect fixtureSigs 1 0)
  , asUnit (checkCallIndirect fixtureSigs 0 9)
  , asUnit (checkCallIndirect fixtureSigs 9 0)
  , asUnit (checkCallIndirect [] 0 0)
  , asUnit (sigIndexOf fixtureSigs (CbSig [CbI64] [CbI64]))
  ]

-- | Re-entry into @maskAsync@ uninterruptible frames is refused for
-- sealed and raw tokens alike.
badReentry :: [Either String ()]
badReentry =
  [ asUnit (checkReentry CbMaskedUninterruptible (TokSealed 7))
  , asUnit (checkReentry CbMaskedUninterruptible (TokSealed 9))
  , asUnit (checkReentry CbMaskedUninterruptible (TokRawI31 5))
  ]

-- | A null target without the @br_on_non_null@ guard bypasses the
-- trap and is refused.
badNulls :: [Either String ()]
badNulls =
  [ asUnit (checkDispatchNull Nothing False)
  ]

-- | Cut points for the truncation probe: empty, 1-byte, mid-header,
-- mid-body, and all-but-last inputs.
truncCuts :: ByteString -> [Int]
truncCuts golden =
  [0, 1, 2, 3, BS.length golden `div` 2, BS.length golden - 1]

-- | Every truncation cut of the golden table, entry, and signature
-- bytes, plus empty inputs, wrong magic, bad value\/token\/mask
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
