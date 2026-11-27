-- SPDX-License-Identifier: Apache-2.0
-- | Batch 38 Slot 5B (Class M) retained-author acceptance check for
-- the WasmGC safepoint @throwTo@ \/ stack-underflow lowering and
-- weak\/finalizer root bridge slice.
--
-- Drives ONLY the pure safepoint descriptors ('WasmGcRtsSafepoint')
-- over hand-built frame\/poll\/root fixtures -- no live runtimes or
-- hand-coded benchmark emitters (INV-TEST-004 scope discipline) --
-- and asserts the INV-QUAL-007 @+@ \/ @-@ \/ regression triad in one
-- @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the canonical
--   safepoint table (two polls plus two spilled frames), one
--   explicit update frame, and one poll checkpoint all encode to
--   byte-pinned goldens; any encoder drift fails the run;
-- * positive (@+@): frame codec round-trips, table decode\/re-encode
--   round-trips, the full mask\/sync\/async delivery table, valid
--   yield spills with registered roots, valid ephemeron steps, and a
--   valid acyclic finalizer graph;
-- * negative (@-@): loop backedges without a safepoint poll,
--   missing (unspilled) explicit frames at a yield boundary, raw
--   reference escape across unregistered @Weak@ handles, cyclic
--   weak-finalizer self-revival traps, and truncated safepoint table
--   bytes all fail closed with an @rts-safepoint:@ refusal and zero
--   crashes.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Word (Word8)
import System.Exit (exitFailure, exitSuccess)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcRtsSafepoint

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

-- | Assert every refusal in a batch carries the @rts-safepoint:@
-- prefix; any @Right@ value fails the check.
refusedAll
  :: IORef Int -> IORef Int -> String -> [Either String ()] -> IO ()
refusedAll passRef failRef name results =
  report passRef failRef name (all isRefusal results)
  where
    isRefusal (Left err) = "rts-safepoint:" `isPrefixOf` err
    isRefusal (Right _) = False

-- | Forget a successful value; keeps heterogeneous refusal batches at
-- a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | The canonical poll checkpoints: loop 0 bounded at 1024, loop 1
-- bounded at 2048.
fixturePolls :: [PollPoint]
fixturePolls = [PollPoint 0 1024, PollPoint 1 2048]

-- | The canonical explicit frames: a spilled update frame holding
-- slots 1-2 unmasked, and a spilled catch frame holding slot 3
-- masked-interruptible.
fixtureFrame0 :: StackFrame
fixtureFrame0 = StackFrame 0 FrUpdate [1, 2] 0x00 True

-- | The second canonical frame: the spilled catch frame.
fixtureFrame1 :: StackFrame
fixtureFrame1 = StackFrame 1 FrCatch [3] 0x01 True

-- | Both canonical frames in id order.
fixtureFrames :: [StackFrame]
fixtureFrames = [fixtureFrame0, fixtureFrame1]

-- | The canonical safepoint table over the fixture polls and frames.
fixtureTable :: SafepointTable
fixtureTable = SafepointTable fixturePolls fixtureFrames

-- | The canonical semantic roots: registered weak handle 7 and
-- registered stable handle 9.
fixtureRoots :: [RootDesc]
fixtureRoots =
  [ RootDesc 7 RootWeak True
  , RootDesc 9 RootStable True
  ]

-- | Byte-pinned golden table bytes for 'fixtureTable'.
goldenTableHex :: String
goldenTableHex = "53505431020080080180100200000001020102010101010103"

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
      goldenFrame = BS.pack (fromHex goldenFrameHex)
      goldenPoll = BS.pack (fromHex goldenPollHex)

  -- Regression: byte-pinned goldens.
  step "regression/safepoint-table-bytes"
    (BS.pack (encodeSafepointTable fixtureTable) == goldenTable)
  step "regression/frame-bytes"
    (BS.pack (encodeFrame fixtureFrame0) == goldenFrame)
  step "regression/poll-bytes"
    (BS.pack (encodePoll (PollPoint 0 1024)) == goldenPoll)

  -- Positive: the frame codec round-trips exactly.
  step "positive/frame-codec-roundtrip" frameCodecOk

  -- Positive: the golden table decodes back and re-encodes
  -- byte-identically.
  step "positive/table-roundtrip"
    ( decodeSafepointTable goldenTable == Right fixtureTable
        && BS.pack (encodeSafepointTable fixtureTable) == goldenTable
    )

  -- Positive: the full mask/sync-async delivery table.
  step "positive/mask-delivery-table" deliveryTableOk

  -- Positive: valid yield spills with registered roots admit.
  step "positive/valid-yield-spill" validYieldOk

  -- Positive: valid ephemeron steps and an acyclic finalizer graph
  -- admit.
  step "positive/valid-ephemeron-finalizer" validEphemeronOk

  -- Negative: loop backedges without a safepoint poll fail closed.
  denyBatch "negative/loop-backedge-without-poll" badBackedges

  -- Negative: missing (unspilled) explicit frames at a yield
  -- boundary fail closed.
  denyBatch "negative/missing-frame-at-yield" badYields

  -- Negative: raw reference escape across unregistered handles fails
  -- closed.
  denyBatch "negative/raw-escape-unregistered" badEscapes

  -- Negative: cyclic weak-finalizer self-revival traps fail closed.
  denyBatch "negative/self-revival-cycle" badFinalizers

  -- Negative: truncated safepoint table bytes fail closed.
  denyBatch "negative/truncated-table-bytes"
    (truncRefusals goldenTable goldenFrame)

  passed <- readIORef passRef
  failed <- readIORef failRef
  putStrLn ("rts-safepoint: " ++ show passed ++ "/" ++ show (passed + failed) ++ " passed")
  if failed == 0 then exitSuccess else exitFailure

-- | Every frame re-encodes from its decode, and the kind\/root tag
-- bytes round-trip through their decoders.
frameCodecOk :: Bool
frameCodecOk =
  all roundTrips fixtureFrames
    && frameKindOfByte 0x00 == Right FrUpdate
    && frameKindOfByte 0x01 == Right FrCatch
    && frameKindOfByte 0x02 == Right FrApply
    && frameKindOfByte 0x03 == Right FrUnderflow
    && rootKindOfByte 0x00 == Right RootWeak
    && rootKindOfByte 0x01 == Right RootStable
    && rootKindOfByte 0x02 == Right RootEphemeronKey
    && rootKindOfByte 0x03 == Right RootEphemeronValue
    && frameKindByte FrUpdate == 0x00
    && rootKindByte RootStable == 0x01
    && encodeSpiMask SpiUnmasked == [0x00]
    && encodeSpiMask SpiMaskedInterruptible == [0x01]
    && encodeSpiMask SpiMaskedUninterruptible == [0x02]
    && decodeSpiMaskAt (BS.pack [0x02]) 0 == Right (SpiMaskedUninterruptible, 1)
  where
    roundTrips :: StackFrame -> Bool
    roundTrips frame = case decodeFrameAt (BS.pack (encodeFrame frame)) 0 of
      Right (back, next) ->
        back == frame && next == length (encodeFrame frame)
      Left _err -> False

-- | The six mask\/sync-async delivery decisions from the slice
-- contract: sync always delivers; async (@throwTo@) delivers only
-- when unmasked.
deliveryTableOk :: Bool
deliveryTableOk =
  spiDelivery SpiUnmasked True == SpiDeliverNow
    && spiDelivery SpiMaskedInterruptible True == SpiDeliverNow
    && spiDelivery SpiMaskedUninterruptible True == SpiDeliverNow
    && spiDelivery SpiUnmasked False == SpiDeliverNow
    && spiDelivery SpiMaskedInterruptible False == SpiDeferUntilUnmask
    && spiDelivery SpiMaskedUninterruptible False == SpiDeferUntilUnmask

-- | Spilled frames admit at a live yield boundary; registered weak
-- and stable handles admit reference uses; every fixture frame
-- descriptor checks clean.
validYieldOk :: Bool
validYieldOk =
  checkYieldSpill fixtureFrames 3 == Right ()
    && checkYieldSpill [] 0 == Right ()
    && checkLoopPolls fixturePolls [LoopEdge 0 True, LoopEdge 1 True] == Right ()
    && checkWeakRef fixtureRoots 7 == Right ()
    && checkWeakRef fixtureRoots 9 == Right ()
    && checkStackFrame fixtureFrame0 == Right ()
    && checkStackFrame fixtureFrame1 == Right ()
    && checkStackFrame (StackFrame 2 FrUnderflow [] 0x02 True) == Right ()

-- | Live-key steps admit, dead-key drops admit, and an acyclic
-- finalizer chain admits.
validEphemeronOk :: Bool
validEphemeronOk =
  checkEphemeronStep [4] (EphemeronStep 4 True True) == Right ()
    && checkEphemeronStep [4] (EphemeronStep 5 False False) == Right ()
    && checkFinalizerGraph [FinalizerEdge 7 8, FinalizerEdge 8 9] == Right ()
    && checkFinalizerGraph [] == Right ()

-- | Backedges with no poll, backedges naming an unpolled loop, empty
-- poll bounds, and unspilled underflow guards are refused.
badBackedges :: [Either String ()]
badBackedges =
  [ asUnit (checkLoopPolls fixturePolls [LoopEdge 0 False])
  , asUnit (checkLoopPolls fixturePolls [LoopEdge 5 True])
  , asUnit (checkLoopPolls [PollPoint 0 0] [LoopEdge 0 True])
  , asUnit (checkLoopPolls [] [LoopEdge 0 True])
  , asUnit (checkStackFrame (StackFrame 3 FrUnderflow [] 0x00 False))
  , asUnit (checkStackFrame (StackFrame 4 FrUpdate [1] 0x03 True))
  ]

-- | A live yield with no frames, a yield with an unspilled frame,
-- and a direct unspilled-frame descriptor are refused.
badYields :: [Either String ()]
badYields =
  [ asUnit (checkYieldSpill [] 2)
  , asUnit (checkYieldSpill [StackFrame 0 FrUpdate [1] 0x00 False] 1)
  , asUnit (checkYieldSpill (fixtureFrames ++ [StackFrame 5 FrApply [9] 0x00 False]) 4)
  ]

-- | Unknown handles, unregistered handles, and bare ephemeron halves
-- used as crossing roots are refused; only registered weak\/stable
-- handles carry references.
badEscapes :: [Either String ()]
badEscapes =
  [ asUnit (checkWeakRef fixtureRoots 11)
  , asUnit (checkWeakRef [] 7)
  , asUnit (checkWeakRef [RootDesc 7 RootWeak False] 7)
  , asUnit (checkWeakRef [RootDesc 7 RootStable False] 7)
  , asUnit (checkWeakRef [RootDesc 7 RootEphemeronKey True] 7)
  , asUnit (checkWeakRef [RootDesc 9 RootEphemeronValue True] 9)
  ]

-- | Self-revival edges and directed resurrection cycles are refused.
badFinalizers :: [Either String ()]
badFinalizers =
  [ asUnit (checkFinalizerGraph [FinalizerEdge 7 7])
  , asUnit (checkFinalizerGraph [FinalizerEdge 7 8, FinalizerEdge 8 7])
  , asUnit (checkFinalizerGraph [FinalizerEdge 7 8, FinalizerEdge 8 9, FinalizerEdge 9 7])
  ]

-- | Cut points for the truncation probe: empty, 1-byte, mid-header,
-- mid-body, and all-but-last inputs.
truncCuts :: ByteString -> [Int]
truncCuts golden =
  [0, 1, 2, 3, BS.length golden `div` 2, BS.length golden - 1]

-- | Every truncation cut of the golden table and frame bytes, plus
-- empty inputs, wrong magic, bad kind\/mask\/spill bytes, a bad
-- poll bound, and one trailing garbage byte, is refused.
truncRefusals :: ByteString -> ByteString -> [Either String ()]
truncRefusals goldenTable goldenFrame =
  [asUnit (decodeSafepointTable (BS.take cut goldenTable)) | cut <- truncCuts goldenTable]
    ++ [asUnit (decodeFrameAt (BS.take cut goldenFrame) 0) | cut <- truncCuts goldenFrame]
    ++ [ asUnit (decodeSafepointTable BS.empty)
       , asUnit (decodeSafepointTable (BS.pack [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]))
       , asUnit (decodeSafepointTable (goldenTable `BS.append` BS.pack [0x00]))
       , asUnit (decodeFrameAt (BS.pack [0x00, 0x09, 0x00, 0x01, 0x00]) 0)
       , asUnit (decodeFrameAt (BS.pack [0x00, 0x00, 0x09, 0x01, 0x00]) 0)
       , asUnit (decodeFrameAt (BS.pack [0x00, 0x00, 0x00, 0x09, 0x00]) 0)
       , asUnit (decodeSpiMaskAt (BS.pack [0x03]) 0)
       , asUnit (decodeSpiMaskAt BS.empty 0)
       , asUnit (decodeSafepointTable (BS.pack [0x53, 0x50, 0x54, 0x31, 0x01, 0x00, 0x00, 0x00, 0x00]))
       ]
