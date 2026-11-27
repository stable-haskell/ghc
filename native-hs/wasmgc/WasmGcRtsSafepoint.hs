-- SPDX-License-Identifier: Apache-2.0
-- | Batch 38 Slot 5B (Class M): WasmGC safepoint @throwTo@ \/ stack
-- underflow lowering and weak\/finalizer root bridge descriptors.
--
-- Pure specification data over explicit Haskell stack frames plus
-- fail-closed descriptor predicates (no live runtimes and no
-- hand-coded benchmark kernels, INV-TEST-004 scope discipline):
--
-- * explicit Haskell stack frames ('StackFrame') carrying the frame
--   kind, the live reference slots, the mask word, and the spill flag,
--   with bounded poll-yield checkpoints ('PollPoint': a loop-header
--   counter check plus an explicit frame spill onto the WasmGC
--   @StackSegStruct@) ensuring zero unique live Haskell state is lost
--   across a bounce or an asynchronous @throwTo@ (INV-STACK-001..003;
--   See Note [Explicit spill before yield]);
-- * mask-gated asynchronous delivery ('SpiDelivery' over 'SpiMask'):
--   synchronous exceptions always deliver, asynchronous ones defer
--   while masked (INV-RTS-001..002);
-- * semantic root registration ('RootDesc') versus the ephemeron
--   key-value trace step ('EphemeronStep'), which keeps the host
--   WasmGC collector distinct from Haskell semantic reachability: a
--   value kept alive past a dead key is refused, never silently
--   retained (INV-HEAP-002..003);
-- * fail-closed negative checks with the @rts-safepoint:@ prefix:
--   loop backedges without a safepoint poll, missing (unspilled)
--   explicit frames at a yield boundary, raw reference escape across
--   an unregistered @Weak@ handle (INV-HEAP-005), cyclic
--   weak-finalizer self-revival traps, and truncated safepoint table
--   bytes.
--
-- Note [Explicit spill before yield]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- At every yield boundary (poll-yield checkpoint, asynchronous
-- delivery point, or stack-underflow bounce) each live explicit frame
-- must already be spilled onto the WasmGC @StackSegStruct@: the Java
-- (host) stack and raw locals are never load-bearing for Haskell
-- correctness, so a bounce that preserved only host locals would drop
-- unique live Haskell state.  'checkYieldSpill' is the mechanical
-- enforcement of that spill discipline.
module WasmGcRtsSafepoint
  ( FrameKind (..)
  , StackFrame (..)
  , PollPoint (..)
  , LoopEdge (..)
  , SpiMask (..)
  , SpiDelivery (..)
  , RootKind (..)
  , RootDesc (..)
  , EphemeronStep (..)
  , FinalizerEdge (..)
  , SafepointTable (..)
  , safepointMagic
  , frameKindByte
  , frameKindOfByte
  , rootKindByte
  , rootKindOfByte
  , encodeSpiMask
  , decodeSpiMaskAt
  , spiDelivery
  , encodeFrame
  , decodeFrameAt
  , encodePoll
  , encodeSafepointTable
  , decodeSafepointTable
  , checkStackFrame
  , checkLoopPolls
  , checkYieldSpill
  , checkWeakRef
  , checkEphemeronStep
  , checkFinalizerGraph
  ) where

import Data.Word (Word8, Word32)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import qualified WasmGcLeb128 as L

-- ---------------------------------------------------------------------------
-- Error prefix
-- ---------------------------------------------------------------------------

-- | Attach the @rts-safepoint:@ prefix to any safepoint refusal.
safepointErr :: String -> Either String a
safepointErr msg = Left ("rts-safepoint: " ++ msg)

-- ---------------------------------------------------------------------------
-- Explicit Haskell stack frames and poll points
-- ---------------------------------------------------------------------------

-- | The sort of one explicit Haskell stack frame.  'FrUnderflow' is
-- the stack-underflow guard frame: it owns no caller state and must
-- already be spilled before any bounce (INV-STACK-001..003).
data FrameKind
  = FrUpdate
  | FrCatch
  | FrApply
  | FrUnderflow
  deriving (Eq, Show)

-- | One explicit Haskell stack frame: a frame id, its kind, the live
-- reference slots (indices into the spilled @StackSegStruct@), the
-- mask word carried on the explicit stack, and whether the frame is
-- already spilled onto the WasmGC @StackSegStruct@.
data StackFrame = StackFrame
  { sfId :: Word32
  , sfKind :: FrameKind
  , sfLive :: [Word32]
  , sfMask :: Word8
  , sfSpilled :: Bool
  } deriving (Eq, Show)

-- | One bounded poll-yield checkpoint: a loop-header counter check
-- ('ppBound' must be positive) plus the explicit frame spill it
-- guards.  The loop id names the loop header this poll covers.
data PollPoint = PollPoint
  { ppLoopId :: Word32
  , ppBound :: Word32
  } deriving (Eq, Show)

-- | One loop backedge in the lowered body: the loop id plus whether
-- the backedge carries a safepoint poll.  A backedge without a poll
-- can spin past asynchronous delivery forever and is refused by
-- 'checkLoopPolls'.
data LoopEdge = LoopEdge
  { leLoopId :: Word32
  , leHasPoll :: Bool
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Mask state and asynchronous delivery
-- ---------------------------------------------------------------------------

-- | The explicit Haskell mask word (INV-STACK-002): mask state lives
-- on the explicit Haskell stack and gates asynchronous delivery
-- (INV-RTS-001..002).
data SpiMask
  = SpiUnmasked
  | SpiMaskedInterruptible
  | SpiMaskedUninterruptible
  deriving (Eq, Show)

-- | The RTS delivery decision for one raised exception.
data SpiDelivery
  = SpiDeliverNow
  | SpiDeferUntilUnmask
  deriving (Eq, Show)

-- | Pair mask state with synchronous\/asynchronous class: synchronous
-- delivery always proceeds; asynchronous (@throwTo@) delivery
-- proceeds only when unmasked and is deferred otherwise.
spiDelivery :: SpiMask -> Bool -> SpiDelivery
spiDelivery _ True = SpiDeliverNow
spiDelivery SpiUnmasked False = SpiDeliverNow
spiDelivery SpiMaskedInterruptible False = SpiDeferUntilUnmask
spiDelivery SpiMaskedUninterruptible False = SpiDeferUntilUnmask

-- | Encode one mask word: @0x00@ unmasked, @0x01@
-- masked-interruptible, @0x02@ masked-uninterruptible.
encodeSpiMask :: SpiMask -> [Word8]
encodeSpiMask SpiUnmasked = [0x00]
encodeSpiMask SpiMaskedInterruptible = [0x01]
encodeSpiMask SpiMaskedUninterruptible = [0x02]

-- | Decode one mask byte at an offset, refusing anything outside
-- @0x00@-@0x02@ and truncated input.
decodeSpiMaskAt :: ByteString -> Int -> Either String (SpiMask, Int)
decodeSpiMaskAt bs off
  | off < 0 || off >= BS.length bs = safepointErr "truncated mask word"
  | otherwise =
      case BS.index bs off of
        0x00 -> Right (SpiUnmasked, off + 1)
        0x01 -> Right (SpiMaskedInterruptible, off + 1)
        0x02 -> Right (SpiMaskedUninterruptible, off + 1)
        byte -> safepointErr ("bad mask word byte " ++ show byte)

-- ---------------------------------------------------------------------------
-- Semantic roots versus ephemeron tracing
-- ---------------------------------------------------------------------------

-- | The sort of one semantic root registration: 'RootWeak' and
-- 'RootStable' name registered 'Weak#' \/ 'StableName#' handles,
-- while the ephemeron sorts name the key and value halves of one
-- ephemeron trace step.
data RootKind
  = RootWeak
  | RootStable
  | RootEphemeronKey
  | RootEphemeronValue
  deriving (Eq, Show)

-- | One semantic root registration: the handle id, its sort, and
-- whether the RTS registered it.  Only registered handles may carry
-- references across a yield boundary; anything else is a raw escape
-- (INV-HEAP-005).
data RootDesc = RootDesc
  { rdHandle :: Word32
  , rdKind :: RootKind
  , rdRegistered :: Bool
  } deriving (Eq, Show)

-- | One ephemeron key-value trace step: the key handle, whether the
-- key is semantically live, and whether the trace keeps the value.
-- Keeping a value past a dead key conflates host WasmGC liveness
-- with Haskell semantic reachability and is refused
-- (INV-HEAP-002..003).
data EphemeronStep = EphemeronStep
  { epKey :: Word32
  , epKeyLive :: Bool
  , epValueKept :: Bool
  } deriving (Eq, Show)

-- | One weak-finalizer edge: the weak handle whose finalizer may
-- resurrect the target handle.  A self-edge or a directed cycle
-- revives its own finalizer forever and is refused by
-- 'checkFinalizerGraph'.
data FinalizerEdge = FinalizerEdge
  { feWeak :: Word32
  , feTarget :: Word32
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Safepoint table framing
-- ---------------------------------------------------------------------------

-- | One safepoint table: the poll checkpoints plus the explicit
-- frames live at the yield boundary.
data SafepointTable = SafepointTable
  { stPolls :: [PollPoint]
  , stFrames :: [StackFrame]
  } deriving (Eq, Show)

-- | The safepoint table magic: @SPT1@.
safepointMagic :: [Word8]
safepointMagic = [0x53, 0x50, 0x54, 0x31]

-- | The tag byte of one frame kind.
frameKindByte :: FrameKind -> Word8
frameKindByte FrUpdate = 0x00
frameKindByte FrCatch = 0x01
frameKindByte FrApply = 0x02
frameKindByte FrUnderflow = 0x03

-- | Decode one frame-kind byte, refusing anything outside
-- @0x00@-@0x03@.
frameKindOfByte :: Word8 -> Either String FrameKind
frameKindOfByte 0x00 = Right FrUpdate
frameKindOfByte 0x01 = Right FrCatch
frameKindOfByte 0x02 = Right FrApply
frameKindOfByte 0x03 = Right FrUnderflow
frameKindOfByte byte = safepointErr ("bad frame kind byte " ++ show byte)

-- | The tag byte of one root kind.
rootKindByte :: RootKind -> Word8
rootKindByte RootWeak = 0x00
rootKindByte RootStable = 0x01
rootKindByte RootEphemeronKey = 0x02
rootKindByte RootEphemeronValue = 0x03

-- | Decode one root-kind byte, refusing anything outside
-- @0x00@-@0x03@.
rootKindOfByte :: Word8 -> Either String RootKind
rootKindOfByte 0x00 = Right RootWeak
rootKindOfByte 0x01 = Right RootStable
rootKindOfByte 0x02 = Right RootEphemeronKey
rootKindOfByte 0x03 = Right RootEphemeronValue
rootKindOfByte byte = safepointErr ("bad root kind byte " ++ show byte)

-- ---------------------------------------------------------------------------
-- Cursor readers
-- ---------------------------------------------------------------------------

-- | Read one byte at an offset, failing closed on truncation.
atOff :: ByteString -> Int -> Either String Word8
atOff bs off
  | off < 0 || off >= BS.length bs = safepointErr "truncated safepoint bytes"
  | otherwise = Right (BS.index bs off)

-- | Read an unsigned LEB128, relabelling codec failures as
-- safepoint refusals.
readU32At :: ByteString -> Int -> Either String (Word32, Int)
readU32At bs off = case L.decodeU32 bs off of
  Right pair -> Right pair
  Left err -> safepointErr ("bad u32 (" ++ err ++ ")")

-- ---------------------------------------------------------------------------
-- Frame and poll codecs
-- ---------------------------------------------------------------------------

-- | Encode one explicit frame: id, kind byte, mask byte, spill flag
-- byte (@0x00@\/@0x01@), then the live-slot vector.
encodeFrame :: StackFrame -> [Word8]
encodeFrame frame =
  L.encodeU32 (sfId frame)
    ++ [frameKindByte (sfKind frame), sfMask frame, spillByte]
    ++ L.encodeU32 (fromIntegral (length (sfLive frame)))
    ++ concatMap L.encodeU32 (sfLive frame)
  where
    spillByte :: Word8
    spillByte = if sfSpilled frame then 0x01 else 0x00

-- | Decode one explicit frame at an offset, refusing bad kind
-- bytes, bad mask words, bad spill flags, and truncation.
decodeFrameAt :: ByteString -> Int -> Either String (StackFrame, Int)
decodeFrameAt bs off = do
  (fid, afterId) <- readU32At bs off
  kindByte <- atOff bs afterId
  kind <- frameKindOfByte kindByte
  (mask, afterMask) <- decodeSpiMaskAt bs (afterId + 1)
  spillByte <- atOff bs afterMask
  spilled <- case spillByte of
    0x00 -> Right False
    0x01 -> Right True
    other -> safepointErr ("bad spill flag byte " ++ show other)
  (liveCount, afterCount) <- readU32At bs (afterMask + 1)
  (slots, final) <- decodeSlots afterCount liveCount
  Right (StackFrame fid kind slots (maskByte mask) spilled, final)
  where
    maskByte :: SpiMask -> Word8
    maskByte SpiUnmasked = 0x00
    maskByte SpiMaskedInterruptible = 0x01
    maskByte SpiMaskedUninterruptible = 0x02
    decodeSlots :: Int -> Word32 -> Either String ([Word32], Int)
    decodeSlots pos 0 = Right ([], pos)
    decodeSlots pos n = do
      (slot, mid) <- readU32At bs pos
      (rest, final) <- decodeSlots mid (n - 1)
      Right (slot : rest, final)

-- | Encode one poll checkpoint: loop id plus positive counter bound.
encodePoll :: PollPoint -> [Word8]
encodePoll poll = L.encodeU32 (ppLoopId poll) ++ L.encodeU32 (ppBound poll)

-- | Encode one safepoint table: magic, the poll vector, then the
-- frame vector.
encodeSafepointTable :: SafepointTable -> [Word8]
encodeSafepointTable table =
  safepointMagic
    ++ L.encodeU32 (fromIntegral (length (stPolls table)))
    ++ concatMap encodePoll (stPolls table)
    ++ L.encodeU32 (fromIntegral (length (stFrames table)))
    ++ concatMap encodeFrame (stFrames table)

-- | Decode one safepoint table, refusing wrong magic, truncation,
-- trailing bytes, unspillable frames, and non-positive poll bounds.
decodeSafepointTable :: ByteString -> Either String SafepointTable
decodeSafepointTable bs = do
  if BS.length bs < 4
    then safepointErr "truncated safepoint table"
    else if take 4 (BS.unpack bs) /= safepointMagic
      then safepointErr "wrong safepoint table magic (want SPT1)"
      else do
        (pollCount, afterPollCount) <- readU32At bs 4
        (polls, afterPolls) <- decodePolls afterPollCount pollCount
        (frameCount, afterFrameCount) <- readU32At bs afterPolls
        (frames, final) <- decodeFrames afterFrameCount frameCount
        if final /= BS.length bs
          then safepointErr "trailing bytes in safepoint table"
          else Right (SafepointTable polls frames)
  where
    decodePolls :: Int -> Word32 -> Either String ([PollPoint], Int)
    decodePolls pos 0 = Right ([], pos)
    decodePolls pos n = do
      (loopId, afterLoop) <- readU32At bs pos
      (bound, next) <- readU32At bs afterLoop
      if bound == 0
        then safepointErr "non-positive poll counter bound"
        else do
          (rest, final) <- decodePolls next (n - 1)
          Right (PollPoint loopId bound : rest, final)
    decodeFrames :: Int -> Word32 -> Either String ([StackFrame], Int)
    decodeFrames pos 0 = Right ([], pos)
    decodeFrames pos n = do
      (frame, mid) <- decodeFrameAt bs pos
      (rest, final) <- decodeFrames mid (n - 1)
      Right (frame : rest, final)

-- ---------------------------------------------------------------------------
-- Descriptor checks
-- ---------------------------------------------------------------------------

-- | Admit one explicit frame descriptor: the mask word must land in
-- @0x00@-@0x02@ (it travels on the explicit stack, never in a host
-- local), and an underflow guard frame must already be spilled.
checkStackFrame :: StackFrame -> Either String ()
checkStackFrame frame = do
  if sfMask frame > 0x02
    then safepointErr ("frame mask word out of range: " ++ show (sfId frame))
    else Right ()
  case sfKind frame of
    FrUnderflow ->
      if sfSpilled frame
        then Right ()
        else safepointErr ("unspilled underflow guard frame: " ++ show (sfId frame))
    FrUpdate -> Right ()
    FrCatch -> Right ()
    FrApply -> Right ()

-- | Require every loop backedge to carry a safepoint poll with a
-- positive counter bound: a polling backedge can always bounce for
-- asynchronous delivery, while a poll-free backedge can spin past a
-- pending @throwTo@ forever.
checkLoopPolls :: [PollPoint] -> [LoopEdge] -> Either String ()
checkLoopPolls polls edges = do
  mapM_ checkBound polls
  mapM_ checkEdge edges
  where
    checkBound :: PollPoint -> Either String ()
    checkBound poll =
      if ppBound poll == 0
        then safepointErr ("non-positive poll counter bound at loop "
          ++ show (ppLoopId poll))
        else Right ()
    checkEdge :: LoopEdge -> Either String ()
    checkEdge edge =
      if leHasPoll edge
        then case [poll | poll <- polls, ppLoopId poll == leLoopId edge] of
          [] -> safepointErr ("loop backedge without safepoint poll at loop "
            ++ show (leLoopId edge))
          (_ : _) -> Right ()
        else safepointErr ("loop backedge without safepoint poll at loop "
          ++ show (leLoopId edge))

-- | Require the full explicit frame set at a yield boundary
-- (See Note [Explicit spill before yield]): the boundary must name
-- at least one frame whenever live references exist, and every live
-- frame must already be spilled, so no unique live Haskell state
-- sits only in host locals across the bounce.
checkYieldSpill :: [StackFrame] -> Word32 -> Either String ()
checkYieldSpill frames liveCount = do
  if liveCount > 0 && null frames
    then safepointErr "missing explicit stack frame at yield boundary"
    else Right ()
  mapM_ checkSpilled frames
  where
    checkSpilled :: StackFrame -> Either String ()
    checkSpilled frame =
      if sfSpilled frame
        then Right ()
        else safepointErr ("unspilled frame at yield boundary: "
          ++ show (sfId frame))

-- | Admit one reference use across a yield boundary only through a
-- registered 'RootWeak' or 'RootStable' handle: a raw reference, an
-- unknown handle, an unregistered handle, or a bare ephemeron half
-- used as a crossing root escapes the semantic root set
-- (INV-HEAP-005) and is refused.
checkWeakRef :: [RootDesc] -> Word32 -> Either String ()
checkWeakRef roots handle =
  case [root | root <- roots, rdHandle root == handle] of
    [] -> safepointErr ("raw reference escape across unregistered handle: "
      ++ show handle)
    (root : _) ->
      if rdRegistered root
        then case rdKind root of
          RootWeak -> Right ()
          RootStable -> Right ()
          RootEphemeronKey ->
            safepointErr ("ephemeron key half escapes as crossing root: "
              ++ show handle)
          RootEphemeronValue ->
            safepointErr ("ephemeron value half escapes as crossing root: "
              ++ show handle)
        else safepointErr ("raw reference escape across unregistered handle: "
          ++ show handle)

-- | Admit one ephemeron trace step: a kept value requires a live
-- key.  Keeping a value past a dead key (or naming an unknown key)
-- conflates host WasmGC liveness with Haskell semantic reachability
-- and is refused.
checkEphemeronStep :: [Word32] -> EphemeronStep -> Either String ()
checkEphemeronStep liveKeys step
  | epValueKept step && not (epKey step `elem` liveKeys) =
      safepointErr ("ephemeron value kept past dead key: "
        ++ show (epKey step))
  | epKeyLive step && not (epKey step `elem` liveKeys) =
      safepointErr ("ephemeron key marked live outside live set: "
        ++ show (epKey step))
  | otherwise = Right ()

-- | Require a well-formed weak-finalizer graph: no self-revival edge
-- (a finalizer resurrecting its own weak handle traps the collector
-- in a revive-finalize loop) and no directed resurrection cycle.
checkFinalizerGraph :: [FinalizerEdge] -> Either String ()
checkFinalizerGraph edges = do
  mapM_ checkSelf edges
  mapM_ (visit []) (map feWeak edges)
  where
    childrenOf :: Word32 -> [Word32]
    childrenOf h = [feTarget edge | edge <- edges, feWeak edge == h]
    checkSelf :: FinalizerEdge -> Either String ()
    checkSelf edge =
      if feWeak edge == feTarget edge
        then safepointErr ("cyclic weak-finalizer self-revival trap: "
          ++ show (feWeak edge))
        else Right ()
    visit :: [Word32] -> Word32 -> Either String ()
    visit path h
      | h `elem` path =
          safepointErr ("cyclic weak-finalizer self-revival trap: "
            ++ show h)
      | otherwise = mapM_ (visit (h : path)) (childrenOf h)
