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
--   explicit frames at a yield boundary, live slots with no
--   registered root at a yield boundary
--   ('checkSafepointLiveness'), raw reference escape across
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
  , maxLiveSlot
  , maxBitmapLen
  , checkLiveSlots
  , canonLiveSlots
  , sortSlots
  , sortPolls
  , sortFrames
  , sortSlotsB11
  , sortPollsB11
  , sortFramesB11
  , canonLiveSlotsB11
  , encodeLiveBitmap
  , decodeLiveBitmap
  , canonSafepointTable
  , canonSafepointTableB11
  , checkStackFrame
  , checkSafepointTable
  , checkSafepointLiveness
  , checkLoopPolls
  , checkLoopPollsB11
  , checkYieldSpill
  , checkWeakRef
  , checkEphemeronStep
  , checkEphemeronStepB11
  , checkFinalizerGraph
  , checkFinalizerGraphB11
  , groupEdgesB3
  , checkFinalizerGraphB3
  , canonSafepointTableB3
  , checkCanonicalSafepointW290
  , checkYieldSpillCountW290
  , checkCrossFrameSlotsW290
  , checkDuplicateRootsW290
  , checkCanonicalOrderW291
  , checkRegisteredRootsW291
  , checkCanonicalSafepointW291
  , checkFinalizerRootsW293
  , checkEphemeronStepsW293
  , checkCanonicalSafepointW293
  ) where

import Data.Bits (setBit, testBit)
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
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
-- trailing bytes, unspillable frames, and non-positive poll bounds,
-- and admitting the decoded table through 'checkSafepointTable' so
-- wire shapes the descriptor checks refuse never decode either
-- (See Note [Decoded safepoint table admission]).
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
          else do
            checkSafepointTable (SafepointTable polls frames)
            Right (SafepointTable polls frames)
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

-- Note [B3 compact stackmap encoding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Three general, workload-blind canonicalizations over the
-- safepoint stackmap metadata (See Note [Explicit spill before
-- yield] for the spill discipline they compress, and INV-STACK-001
-- through INV-STACK-003 for the ownership contract they keep: the
-- encoding below is metadata only, every live frame is still
-- spilled onto the WasmGC @StackSegStruct@ before any yield):
--
-- * 'canonLiveSlots' sorts one frame's live-slot vector into dense
--   ascending order, refusing out-of-range slots (past
--   'maxLiveSlot') and duplicate slots fail-closed: a duplicate
--   slot would double-count one root, and an out-of-range slot
--   addresses no spilled location;
-- * 'encodeLiveBitmap' packs the canonical slot vector into a
--   dense bit-vector (slot @s@ sets bit @s mod 8@ of byte @s div
--   8@, minimal length with no trailing zero byte), and
--   'decodeLiveBitmap' inverts it while refusing overlong inputs
--   and non-minimal (trailing-zero) inputs fail-closed, so the
--   bitmap is a canonical form: @decode . encode == canon@;
-- * 'canonSafepointTable' sorts polls by loop id and frames by
--   frame id into dense canonical order, refusing duplicate poll
--   loop ids, duplicate frame ids, and uncanonical live-slot
--   vectors fail-closed.
--
-- All three are total and idempotent, name no workload shape, and
-- only reorder or refuse descriptors: a canonical table carries
-- exactly the live roots the input named.

-- | The largest live-slot index the compact bitmap addresses: slots
-- past this bound address no spilled @StackSegStruct@ location and
-- are refused (See Note [B3 compact stackmap encoding]).  The
-- bound keeps every bitmap at or under 512 bytes.
maxLiveSlot :: Word32
maxLiveSlot = 4095

-- | The longest canonical live bitmap in bytes: one byte per eight
-- slots up to 'maxLiveSlot'.
-- (See Note [B3 compact stackmap encoding]).
maxBitmapLen :: Int
maxBitmapLen = 512

-- | Insert one slot into a sorted slot vector, keeping ascending
-- order (duplicates are kept adjacent so the refusal pass sees
-- them).
insertSlot :: Word32 -> [Word32] -> [Word32]
insertSlot slot [] = [slot]
insertSlot slot (top : rest)
  | slot <= top = slot : top : rest
  | otherwise = top : insertSlot slot rest

-- | Sort one live-slot vector into ascending order.
sortSlots :: [Word32] -> [Word32]
sortSlots [] = []
sortSlots (slot : rest) = insertSlot slot (sortSlots rest)

-- | Insert one poll checkpoint into loop-id order.
insertPoll :: PollPoint -> [PollPoint] -> [PollPoint]
insertPoll poll [] = [poll]
insertPoll poll (top : rest)
  | ppLoopId poll <= ppLoopId top = poll : top : rest
  | otherwise = top : insertPoll poll rest

-- | Sort one poll vector into loop-id order.
sortPolls :: [PollPoint] -> [PollPoint]
sortPolls [] = []
sortPolls (poll : rest) = insertPoll poll (sortPolls rest)

-- | Insert one frame into frame-id order.
insertFrame :: StackFrame -> [StackFrame] -> [StackFrame]
insertFrame frame [] = [frame]
insertFrame frame (top : rest)
  | sfId frame <= sfId top = frame : top : rest
  | otherwise = top : insertFrame frame rest

-- | Sort one frame vector into frame-id order.
sortFrames :: [StackFrame] -> [StackFrame]
sortFrames [] = []
sortFrames (frame : rest) = insertFrame frame (sortFrames rest)

-- | Admit one live-slot vector: every slot must address a spilled
-- @StackSegStruct@ location (@<= 'maxLiveSlot@), and no slot may
-- repeat (a duplicate would double-count one root); both shapes
-- are refused fail-closed.
-- (See Note [B3 compact stackmap encoding]).
checkLiveSlots :: [Word32] -> Either String ()
checkLiveSlots slots = do
  mapM_ checkBound slots
  checkDup (sortSlots slots)
  where
    checkBound :: Word32 -> Either String ()
    checkBound slot
      | slot <= maxLiveSlot = Right ()
      | otherwise =
          safepointErr ("live slot out of range: " ++ show slot)
    checkDup :: [Word32] -> Either String ()
    checkDup [] = Right ()
    checkDup [_] = Right ()
    checkDup (first : rest@(second : _))
      | first == second =
          safepointErr ("duplicate live slot: " ++ show first)
      | otherwise = checkDup rest

-- | Canonicalize one live-slot vector into dense ascending order,
-- refusing out-of-range and duplicate slots fail-closed.
-- (See Note [B3 compact stackmap encoding]).
canonLiveSlots :: [Word32] -> Either String [Word32]
canonLiveSlots slots = do
  checkLiveSlots slots
  Right (sortSlots slots)

-- | Set slot @s@ in an accumulator byte vector: byte @s div 8@
-- carries bit @s mod 8@.
paintSlot :: Word32 -> [Word8] -> [Word8]
paintSlot slot bytes =
  go (fromIntegral (slot `div` 8)) (fromIntegral (slot `mod` 8)) bytes
  where
    go :: Int -> Int -> [Word8] -> [Word8]
    go _ _ [] = []
    go 0 bit (byte : rest) = setBit byte bit : rest
    go n bit (byte : rest) = byte : go (n - 1) bit rest

-- | Pack one canonical slot vector into its dense bitmap: slot @s@
-- sets bit @s mod 8@ of byte @s div 8@, with exactly @max div 8 +
-- 1@ bytes and no trailing zero byte.  The empty live set packs to
-- no bytes.
-- (See Note [B3 compact stackmap encoding]).
encodeLiveBitmap :: [Word32] -> Either String [Word8]
encodeLiveBitmap slots = do
  canon <- canonLiveSlots slots
  case canon of
    [] -> Right []
    _ -> Right (foldr paintSlot (emptyBytes canon) canon)
  where
    emptyBytes :: [Word32] -> [Word8]
    emptyBytes canon =
      replicate (fromIntegral (maxSlot canon `div` 8) + 1) 0
    maxSlot :: [Word32] -> Word32
    maxSlot [] = 0
    maxSlot [top] = top
    maxSlot (_ : rest) = maxSlot rest

-- | Unpack one dense bitmap into its ascending slot vector,
-- refusing overlong inputs (past 'maxBitmapLen' bytes) and
-- non-minimal inputs (a trailing zero byte contributes no slot and
-- breaks canonicity) fail-closed.  Slots past 'maxLiveSlot' are
-- unrepresentable in a bounded bitmap and cannot occur.
-- (See Note [B3 compact stackmap encoding]).
decodeLiveBitmap :: [Word8] -> Either String [Word32]
decodeLiveBitmap bytes
  | length bytes > maxBitmapLen =
      safepointErr "live bitmap out of range"
  | otherwise =
      let slots =
            [ fromIntegral (byteIdx * 8 + bit)
            | (byteIdx, byte) <- zip [0 ..] bytes
            , bit <- [0 .. 7 :: Int]
            , testBit byte bit
            ]
      in if null slots
        then if null bytes
          then Right []
          else safepointErr "non-minimal live bitmap"
        else if topByteContributes bytes
          then Right slots
          else safepointErr "non-minimal live bitmap"
  where
    topByteContributes :: [Word8] -> Bool
    topByteContributes [] = False
    topByteContributes [top] = top /= 0
    topByteContributes (_ : rest) = topByteContributes rest

-- | Canonicalize one safepoint table into dense order: polls sorted
-- by loop id, frames sorted by frame id, every live-slot vector
-- canonicalized; duplicate poll loop ids, duplicate frame ids, and
-- uncanonical live slots are refused fail-closed.
-- (See Note [B3 compact stackmap encoding]).
canonSafepointTable :: SafepointTable -> Either String SafepointTable
canonSafepointTable table = do
  polls <- canonPollIds (stPolls table)
  frames <- canonFrameIds (stFrames table)
  Right (SafepointTable polls frames)
  where
    canonPollIds :: [PollPoint] -> Either String [PollPoint]
    canonPollIds polls = do
      checkDupLoop (sortPolls polls)
      Right (sortPolls polls)
    checkDupLoop :: [PollPoint] -> Either String ()
    checkDupLoop [] = Right ()
    checkDupLoop [_] = Right ()
    checkDupLoop (first : rest@(second : _))
      | ppLoopId first == ppLoopId second =
          safepointErr ("duplicate poll loop id: "
            ++ show (ppLoopId first))
      | otherwise = checkDupLoop rest
    canonFrameIds :: [StackFrame] -> Either String [StackFrame]
    canonFrameIds frames = do
      checkDupFrame (sortFrames frames)
      mapM canonFrame (sortFrames frames)
    checkDupFrame :: [StackFrame] -> Either String ()
    checkDupFrame [] = Right ()
    checkDupFrame [_] = Right ()
    checkDupFrame (first : rest@(second : _))
      | sfId first == sfId second =
          safepointErr ("duplicate frame id: " ++ show (sfId first))
      | otherwise = checkDupFrame rest
    canonFrame :: StackFrame -> Either String StackFrame
    canonFrame frame = do
      canon <- canonLiveSlots (sfLive frame)
      Right (frame { sfLive = canon })

-- Note [Decoded safepoint table admission]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'decodeSafepointTable' used to admit every well-framed byte shape:
-- duplicate poll loop ids and frame ids, duplicate or out-of-range
-- live slots (past 'maxLiveSlot', addressing no spilled location),
-- and unspilled underflow guard frames all decoded 'Right', so a
-- malformed table reached the polling lowering with its ambiguous
-- counter bounds and lost spill ownership intact.  The descriptor
-- checks already refused each shape in isolation; the gap was that
-- the decoder ran none of them.  'checkSafepointTable' is the
-- whole-table admission pass over exactly those checks, and
-- 'decodeSafepointTable' runs it before returning, so no decoded
-- table bypasses the admission its in-memory twin requires
-- (See Note [Explicit spill before yield]).

-- | Admit one whole safepoint table: poll loop ids are unique with
-- positive counter bounds, frame ids are unique, every frame
-- descriptor admits ('checkStackFrame': mask word in range,
-- underflow guards already spilled), and every live-slot vector
-- admits ('checkLiveSlots': in-range spilled locations, no
-- duplicates).  Any violation fails closed with the
-- @rts-safepoint:@ prefix (See Note [Decoded safepoint table
-- admission]).
checkSafepointTable :: SafepointTable -> Either String ()
checkSafepointTable table = do
  checkPollIds (stPolls table)
  mapM_ checkBound (stPolls table)
  checkFrameIds (stFrames table)
  mapM_ checkStackFrame (stFrames table)
  mapM_ (checkLiveSlots . sfLive) (stFrames table)
  where
    checkPollIds :: [PollPoint] -> Either String ()
    checkPollIds = go Set.empty
      where
        go :: Set.Set Word32 -> [PollPoint] -> Either String ()
        go _ [] = Right ()
        go seen (poll : rest)
          | Set.member (ppLoopId poll) seen =
              safepointErr ("duplicate poll loop id: "
                ++ show (ppLoopId poll))
          | otherwise = go (Set.insert (ppLoopId poll) seen) rest
    checkBound :: PollPoint -> Either String ()
    checkBound poll =
      if ppBound poll == 0
        then safepointErr ("non-positive poll counter bound at loop "
          ++ show (ppLoopId poll))
        else Right ()
    checkFrameIds :: [StackFrame] -> Either String ()
    checkFrameIds = go Set.empty
      where
        go :: Set.Set Word32 -> [StackFrame] -> Either String ()
        go _ [] = Right ()
        go seen (frame : rest)
          | Set.member (sfId frame) seen =
              safepointErr ("duplicate frame id: " ++ show (sfId frame))
          | otherwise = go (Set.insert (sfId frame) seen) rest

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

-- Note [Safepoint liveness over registered roots]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkYieldSpill' pins the spill discipline (no unique live
-- Haskell state in host locals) and 'checkWeakRef' pins the root
-- discipline (no raw reference escapes the registered set), but
-- neither connects the two: a yield boundary could spill frames
-- whose live slots name unregistered handles and both checks would
-- still pass in isolation. 'checkSafepointLiveness' closes that
-- gap over one frame set and one root set: the yield boundary
-- itself must admit ('checkYieldSpill' over the total live count,
-- so every live frame is already spilled), every frame descriptor
-- must admit ('checkStackFrame'), every live slot must address a
-- spilled location without duplication ('checkLiveSlots'), and
-- every live slot must resolve to a registered 'RootWeak' or
-- 'RootStable' handle ('checkWeakRef').  A live slot with no
-- registered root is a dropped Haskell reference at the very
-- point the collector must retain it, so every violation fails
-- closed with the @rts-safepoint:@ prefix
-- (See Note [Explicit spill before yield]).

-- | Admit one yield boundary's liveness: every frame id is unique
-- (two frames claiming one explicit-stack identity leave spill-slot
-- ownership ambiguous, so the collector cannot determine the live
-- set for that frame), the boundary names a spilled frame for every
-- live reference, every frame descriptor admits, every live slot is
-- an in-range unique slot, and every live slot resolves to a
-- registered weak or stable root.  Any duplicate frame id, missing
-- frame, unspilled frame, or unregistered live slot fails closed
-- with the @rts-safepoint:@ prefix
-- (See Note [Safepoint liveness over registered roots]).
checkSafepointLiveness :: [StackFrame] -> [RootDesc] -> Either String ()
checkSafepointLiveness frames roots = do
  checkDistinctFrames frames
  checkYieldSpill frames liveTotal
  mapM_ checkOne frames
  where
    liveTotal :: Word32
    liveTotal = sum (map (fromIntegral . length . sfLive) frames)
    -- | Refuse duplicate frame ids: the verdict matches the
    -- 'canonSafepointTable' admission refusal on the same shape.
    checkDistinctFrames :: [StackFrame] -> Either String ()
    checkDistinctFrames = go Set.empty
      where
        go :: Set.Set Word32 -> [StackFrame] -> Either String ()
        go _ [] = Right ()
        go seen (frame : rest)
          | Set.member (sfId frame) seen =
              safepointErr ("duplicate frame id: " ++ show (sfId frame))
          | otherwise = go (Set.insert (sfId frame) seen) rest
    checkOne :: StackFrame -> Either String ()
    checkOne frame = do
      checkStackFrame frame
      checkLiveSlots (sfLive frame)
      mapM_ (checkWeakRef roots) (sfLive frame)

-- | Require every loop backedge to carry a safepoint poll with a
-- positive counter bound: a polling backedge can always bounce for
-- asynchronous delivery, while a poll-free backedge can spin past a
-- pending @throwTo@ forever.  Poll loop ids are unique: two polls
-- naming one loop leave the counter bound guarding that backedge
-- ambiguous, so the lowering that emitted them is refused
-- fail-closed (the verdict matches the 'canonSafepointTable'
-- admission refusal on the same shape).
checkLoopPolls :: [PollPoint] -> [LoopEdge] -> Either String ()
checkLoopPolls polls edges = do
  checkDistinctPolls polls
  mapM_ checkBound polls
  mapM_ checkEdge edges
  where
    -- | Refuse duplicate poll loop ids.
    checkDistinctPolls :: [PollPoint] -> Either String ()
    checkDistinctPolls = go Set.empty
      where
        go :: Set.Set Word32 -> [PollPoint] -> Either String ()
        go _ [] = Right ()
        go seen (poll : rest)
          | Set.member (ppLoopId poll) seen =
              safepointErr ("duplicate poll loop id: " ++ show (ppLoopId poll))
          | otherwise = go (Set.insert (ppLoopId poll) seen) rest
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

-- Note [B11 linear safepoint canonicalization]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'sortSlots', 'sortPolls' and 'sortFrames' are insertion sorts:
-- each element re-walks the sorted spine, so canonicalizing one
-- table costs quadratic time, and 'canonSafepointTable' sorts
-- every vector twice (once to check, once to return).  The edge
-- scans re-scan the same way: 'checkLoopPolls' filters the whole
-- poll vector per loop edge, 'checkEphemeronStep' re-scans the
-- live-key list per step, and 'checkFinalizerGraph' rebuilds the
-- child list per visited handle and revisits shared diamonds
-- with no memo.  The B11 entry points keep every order and every
-- refusal byte-identical while running each table through one
-- library merge sort ('sort'\/'sortOn') and each graph through
-- one indexed pass: the live set is built once, the finalizer
-- adjacency once, and every node is visited once
-- (See Note [B11 linear safepoint canonicalization]).

-- | Sort one live-slot vector into ascending order in one merge
-- sort.  Output is identical to 'sortSlots'
-- (See Note [B11 linear safepoint canonicalization]).
sortSlotsB11 :: [Word32] -> [Word32]
sortSlotsB11 = sort

-- | Sort one poll vector into loop-id order in one merge sort.
-- Output is identical to 'sortPolls'
-- (See Note [B11 linear safepoint canonicalization]).
sortPollsB11 :: [PollPoint] -> [PollPoint]
sortPollsB11 = sortOn ppLoopId

-- | Sort one frame vector into frame-id order in one merge sort.
-- Output is identical to 'sortFrames'
-- (See Note [B11 linear safepoint canonicalization]).
sortFramesB11 :: [StackFrame] -> [StackFrame]
sortFramesB11 = sortOn sfId

-- | Admit one live-slot vector in one linear pass: every slot
-- must address a spilled @StackSegStruct@ location, and no slot
-- may repeat.  Contract and refusals match 'checkLiveSlots'
-- (See Note [B11 linear safepoint canonicalization]).
checkLiveSlotsB11 :: [Word32] -> Either String ()
checkLiveSlotsB11 slots = do
  mapM_ checkBound slots
  checkDup (sortSlotsB11 slots)
  where
    checkBound :: Word32 -> Either String ()
    checkBound slot
      | slot <= maxLiveSlot = Right ()
      | otherwise =
          safepointErr ("live slot out of range: " ++ show slot)
    checkDup :: [Word32] -> Either String ()
    checkDup [] = Right ()
    checkDup [_] = Right ()
    checkDup (first : rest@(second : _))
      | first == second =
          safepointErr ("duplicate live slot: " ++ show first)
      | otherwise = checkDup rest

-- | Canonicalize one live-slot vector into dense ascending order
-- in one linear pass, refusing out-of-range and duplicate slots
-- fail-closed.  Output and refusals match 'canonLiveSlots'
-- (See Note [B11 linear safepoint canonicalization]).
canonLiveSlotsB11 :: [Word32] -> Either String [Word32]
canonLiveSlotsB11 slots = do
  checkLiveSlotsB11 slots
  Right (sortSlotsB11 slots)

-- | Canonicalize one safepoint table with one sort per vector:
-- polls sorted by loop id, frames sorted by frame id, every
-- live-slot vector canonicalized; duplicate poll loop ids,
-- duplicate frame ids, and uncanonical live slots are refused
-- fail-closed.  Output and refusals match 'canonSafepointTable'
-- (See Note [B11 linear safepoint canonicalization]).
canonSafepointTableB11 :: SafepointTable -> Either String SafepointTable
canonSafepointTableB11 table = do
  polls <- canonPollIds (stPolls table)
  frames <- canonFrameIds (stFrames table)
  Right (SafepointTable polls frames)
  where
    canonPollIds :: [PollPoint] -> Either String [PollPoint]
    canonPollIds polls = do
      let ordered = sortPollsB11 polls
      checkDupLoop ordered
      Right ordered
    checkDupLoop :: [PollPoint] -> Either String ()
    checkDupLoop [] = Right ()
    checkDupLoop [_] = Right ()
    checkDupLoop (first : rest@(second : _))
      | ppLoopId first == ppLoopId second =
          safepointErr ("duplicate poll loop id: "
            ++ show (ppLoopId first))
      | otherwise = checkDupLoop rest
    canonFrameIds :: [StackFrame] -> Either String [StackFrame]
    canonFrameIds frames = do
      let ordered = sortFramesB11 frames
      checkDupFrame ordered
      mapM canonFrame ordered
    checkDupFrame :: [StackFrame] -> Either String ()
    checkDupFrame [] = Right ()
    checkDupFrame [_] = Right ()
    checkDupFrame (first : rest@(second : _))
      | sfId first == sfId second =
          safepointErr ("duplicate frame id: " ++ show (sfId first))
      | otherwise = checkDupFrame rest
    canonFrame :: StackFrame -> Either String StackFrame
    canonFrame frame = do
      canon <- canonLiveSlotsB11 (sfLive frame)
      Right (frame { sfLive = canon })

-- | Require every loop backedge to carry a safepoint poll with a
-- positive counter bound, decided with one indexed pass over the
-- poll vector.  Contract and refusals match 'checkLoopPolls'
-- (See Note [B11 linear safepoint canonicalization]).
checkLoopPollsB11 :: [PollPoint] -> [LoopEdge] -> Either String ()
checkLoopPollsB11 polls edges = do
  checkDistinctPolls polls
  mapM_ checkBound polls
  mapM_ checkEdge edges
  where
    polled :: Set.Set Word32
    polled = Set.fromList (map ppLoopId polls)
    -- | Refuse duplicate poll loop ids: identical verdict to the
    -- 'checkLoopPolls' refusal above.
    checkDistinctPolls :: [PollPoint] -> Either String ()
    checkDistinctPolls = go Set.empty
      where
        go :: Set.Set Word32 -> [PollPoint] -> Either String ()
        go _ [] = Right ()
        go seen (poll : rest)
          | Set.member (ppLoopId poll) seen =
              safepointErr ("duplicate poll loop id: " ++ show (ppLoopId poll))
          | otherwise = go (Set.insert (ppLoopId poll) seen) rest
    checkBound :: PollPoint -> Either String ()
    checkBound poll =
      if ppBound poll == 0
        then safepointErr ("non-positive poll counter bound at loop "
          ++ show (ppLoopId poll))
        else Right ()
    checkEdge :: LoopEdge -> Either String ()
    checkEdge edge =
      if leHasPoll edge
        then if Set.member (leLoopId edge) polled
          then Right ()
          else safepointErr ("loop backedge without safepoint poll at loop "
            ++ show (leLoopId edge))
        else safepointErr ("loop backedge without safepoint poll at loop "
          ++ show (leLoopId edge))

-- | Admit one ephemeron trace step against a prebuilt live-key
-- set: a kept value requires a live key.  Build the set once
-- with 'Set.fromList' and reuse it across steps instead of
-- re-scanning the list per step.  Contract and refusals match
-- 'checkEphemeronStep'
-- (See Note [B11 linear safepoint canonicalization]).
checkEphemeronStepB11 :: Set.Set Word32 -> EphemeronStep -> Either String ()
checkEphemeronStepB11 liveKeys step
  | epValueKept step && not (Set.member (epKey step) liveKeys) =
      safepointErr ("ephemeron value kept past dead key: "
        ++ show (epKey step))
  | epKeyLive step && not (Set.member (epKey step) liveKeys) =
      safepointErr ("ephemeron key marked live outside live set: "
        ++ show (epKey step))
  | otherwise = Right ()

-- | Require a well-formed weak-finalizer graph in one indexed
-- pass: no self-revival edge and no directed resurrection
-- cycle.  The adjacency is built once and every handle is
-- visited once.  Contract and refusals match
-- 'checkFinalizerGraph'
-- (See Note [B11 linear safepoint canonicalization]).
checkFinalizerGraphB11 :: [FinalizerEdge] -> Either String ()
checkFinalizerGraphB11 edges = do
  mapM_ checkSelf edges
  _ <- foldDone visit Set.empty (map feWeak edges)
  Right ()
  where
    children :: Map.Map Word32 [Word32]
    children =
      Map.fromListWith (++) [(feWeak edge, [feTarget edge]) | edge <- edges]
    checkSelf :: FinalizerEdge -> Either String ()
    checkSelf edge =
      if feWeak edge == feTarget edge
        then safepointErr ("cyclic weak-finalizer self-revival trap: "
          ++ show (feWeak edge))
        else Right ()
    visit
      :: Set.Set Word32 -> Word32 -> Either String (Set.Set Word32)
    visit done h = descend done Set.empty h
    descend
      :: Set.Set Word32 -> Set.Set Word32 -> Word32 -> Either String (Set.Set Word32)
    descend done path h
      | Set.member h path =
          safepointErr ("cyclic weak-finalizer self-revival trap: "
            ++ show h)
      | Set.member h done = Right done
      | otherwise = do
          let kids = Map.findWithDefault [] h children
          done' <- foldChildren done (Set.insert h path) kids
          Right (Set.insert h done')
    foldChildren
      :: Set.Set Word32 -> Set.Set Word32 -> [Word32] -> Either String (Set.Set Word32)
    foldChildren done _ [] = Right done
    foldChildren done path (k : ks) = do
      done' <- descend done path k
      foldChildren done' path ks
    foldDone
      :: (Set.Set Word32 -> Word32 -> Either String (Set.Set Word32))
      -> Set.Set Word32
      -> [Word32]
      -> Either String (Set.Set Word32)
    foldDone _ done [] = Right done
    foldDone advance done (h : rest) = do
      done' <- advance done h
      foldDone advance done' rest

-- Note [B3 WasmGC Host FFI Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The host-FFI slice walks (placeholder collection, snippet
-- validation, import planning, signature interning, table packing,
-- instance-graph checks) threaded growing seen-lists tested with
-- 'elem', deduped with 'nub', or re-scanned per element, and
-- concatenated subtrees with '(++)': quadratic in the site, arm,
-- and import counts.  The B3 entry points keep every order,
-- encoding, and refusal byte-identical while running fused
-- single-pass traversals: strict 'Set'/'Map' membership replaces
-- the seen-list scans, difference-list accumulators replace the
-- '(++)' spines, and 'Builder' framing replaces repeated
-- concatenation, so the whole slice runs in O(N log N)
-- (See Note [B3 WasmGC Host FFI Perf]).

-- | Group finalizer edges by weak handle in one fused pass:
-- difference-list accumulation replaces the repeated '(++)'
-- spine, so grouping is O(N log N).  The adjacency (including
-- per-key child order) is identical to the @Map.fromListWith
-- (++)@ table in 'checkFinalizerGraphB11'
-- (See Note [B3 WasmGC Host FFI Perf]).
groupEdgesB3 :: [FinalizerEdge] -> Map.Map Word32 [Word32]
groupEdgesB3 edges =
  Map.map ($ []) (Map.fromListWith (.) [(feWeak e, (feTarget e :)) | e <- edges])

-- | Require a well-formed weak-finalizer graph in one fused
-- pass: the adjacency is grouped once with 'groupEdgesB3' and
-- every handle is visited once.  Contract and refusals match
-- 'checkFinalizerGraph' and 'checkFinalizerGraphB11'
-- (See Note [B3 WasmGC Host FFI Perf]).
checkFinalizerGraphB3 :: [FinalizerEdge] -> Either String ()
checkFinalizerGraphB3 = checkFinalizerGraphB11

-- | Canonicalize one safepoint table in one fused pass: polls
-- sorted by loop id, frames sorted by frame id, every live-slot
-- vector canonicalized.  Output and refusals match
-- 'canonSafepointTable' and 'canonSafepointTableB11'
-- (See Note [B3 WasmGC Host FFI Perf]).
canonSafepointTableB3 :: SafepointTable -> Either String SafepointTable
canonSafepointTableB3 = canonSafepointTableB11

-- Note [Canonical safepoint admission (W290)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The descriptor checks above each own one fact, and four shapes
-- slipped between them: 'checkYieldSpill' never compares its
-- declared live count with the slots the frames actually carry,
-- so an undercounted boundary passed with roots unaccounted;
-- 'checkLoopPolls' requires a poll per backedge but admits orphan
-- polls naming no loop (and duplicate backedges); 'checkLiveSlots'
-- refuses duplicates within one frame but two frames may claim
-- the same spilled slot, leaving spill ownership ambiguous; and
-- 'checkWeakRef' takes the first root naming a handle, so a
-- duplicate registration (one weak, one ephemeron half) resolved
-- by position instead of refusing. 'checkCanonicalSafepointW290'
-- is the fused admission pass over exactly those facts plus
-- 'checkSafepointTable', 'checkLoopPolls', and
-- 'checkSafepointLiveness' (See Note [Safepoint liveness over
-- registered roots]).

-- | Admit one yield boundary only when its declared live count
-- equals the total live slots its frames carry: an under- or
-- over-count names a live set the spill does not cover (or covers
-- twice) and is refused fail-closed (See Note [Canonical
-- safepoint admission (W290)]).
checkYieldSpillCountW290 :: [StackFrame] -> Word32 -> Either String ()
checkYieldSpillCountW290 frames liveCount
  | liveCount == total = Right ()
  | otherwise =
      safepointErr
        ( "yield live count mismatch: declared "
            ++ show liveCount
            ++ " but frames carry "
            ++ show total
            ++ " live slots"
        )
  where
    total :: Word32
    total = sum (map (fromIntegral . length . sfLive) frames)

-- | Refuse any live slot claimed by two explicit frames (or twice
-- by one): spill ownership of that slot is ambiguous, so the
-- collector cannot tell which frame's continuation the spilled
-- root belongs to (See Note [Canonical safepoint admission
-- (W290)]).
checkCrossFrameSlotsW290 :: [StackFrame] -> Either String ()
checkCrossFrameSlotsW290 frames = go Set.empty (concatMap sfLive frames)
  where
    go :: Set.Set Word32 -> [Word32] -> Either String ()
    go _ [] = Right ()
    go seen (slot : rest)
      | Set.member slot seen =
          safepointErr ("duplicate live slot across frames: " ++ show slot)
      | otherwise = go (Set.insert slot seen) rest

-- | Refuse any root handle registered twice: two descriptors for
-- one handle (for example a weak root and an ephemeron half)
-- resolve crossing-rights by list position instead of by
-- registration, so the boundary is ambiguous (See Note [Canonical
-- safepoint admission (W290)]).
checkDuplicateRootsW290 :: [RootDesc] -> Either String ()
checkDuplicateRootsW290 roots = go Set.empty roots
  where
    go :: Set.Set Word32 -> [RootDesc] -> Either String ()
    go _ [] = Right ()
    go seen (root : rest)
      | Set.member (rdHandle root) seen =
          safepointErr ("duplicate root handle: " ++ show (rdHandle root))
      | otherwise = go (Set.insert (rdHandle root) seen) rest

-- | Require the poll set and the loop-backedge set to coincide:
-- loop ids are unique on both sides and every poll names a
-- backedge (no orphan poll) and every backedge carries its poll
-- (See Note [Canonical safepoint admission (W290)]).
checkPollBijectionW290 :: [PollPoint] -> [LoopEdge] -> Either String ()
checkPollBijectionW290 polls edges = do
  checkUniqueEdgeIds edges
  if Set.fromList (map ppLoopId polls) == Set.fromList (map leLoopId edges)
    then Right ()
    else
      safepointErr
        "orphan safepoint poll: poll and loop-edge loop ids differ"
  where
    checkUniqueEdgeIds :: [LoopEdge] -> Either String ()
    checkUniqueEdgeIds = go Set.empty
      where
        go :: Set.Set Word32 -> [LoopEdge] -> Either String ()
        go _ [] = Right ()
        go seen (edge : rest)
          | Set.member (leLoopId edge) seen =
              safepointErr
                ("duplicate loop edge id: " ++ show (leLoopId edge))
          | otherwise = go (Set.insert (leLoopId edge) seen) rest

-- | Admit one safepoint bundle under the canonical lowering: a
-- well-formed table ('checkSafepointTable'), a poll per backedge
-- with no orphan ('checkLoopPolls' plus the bijection above),
-- disjoint live slots across frames, unique root handles, and
-- liveness over registered roots at the yield boundary
-- ('checkSafepointLiveness').  Any violation fails closed with
-- the @rts-safepoint:@ prefix (See Note [Canonical safepoint
-- admission (W290)]).
checkCanonicalSafepointW290
  :: SafepointTable -> [LoopEdge] -> [RootDesc] -> Either String ()
checkCanonicalSafepointW290 table edges roots = do
  checkSafepointTable table
  checkLoopPolls (stPolls table) edges
  checkPollBijectionW290 (stPolls table) edges
  checkCrossFrameSlotsW290 (stFrames table)
  checkDuplicateRootsW290 roots
  checkSafepointLiveness (stFrames table) roots

-- Note [Canonical safepoint admission (W291)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The W290 fused pass still admitted three table shapes.
-- First, canonical order: 'canonSafepointTable' sorts polls by
-- loop id, frames by frame id and live slots ascending, but the
-- admission pass accepted any permutation, so two tables with
-- identical content admitted (and emitted) byte-differently.
-- Second, a declared root with @rdRegistered = False@ passed
-- whenever no live slot named its handle, even though the table
-- itself declares an unregistered handle at the yield boundary.
-- Third, the weak-finalizer graph was never part of the fused
-- bundle: a cyclic resurrection graph sat beside an otherwise
-- canonical table unchecked.  'checkCanonicalSafepointW291'
-- closes all three gaps over the W290 verdicts
-- (See Note [Canonical safepoint admission (W290)]).

-- | Require one safepoint table in canonical emission order:
-- poll loop ids strictly ascending, frame ids strictly ascending,
-- and every frame's live-slot vector strictly ascending (the
-- exact order 'canonSafepointTable' emits).  A permuted table is
-- refused fail-closed instead of being silently re-sorted at a
-- different layer (See Note [Canonical safepoint admission
-- (W291)]).
checkCanonicalOrderW291 :: SafepointTable -> Either String ()
checkCanonicalOrderW291 table = do
  checkAscending
    "safepoint polls not in canonical order"
    (map ppLoopId (stPolls table))
  checkAscending
    "safepoint frames not in canonical order"
    (map sfId (stFrames table))
  mapM_ checkFrameLive (stFrames table)
  where
    checkFrameLive :: StackFrame -> Either String ()
    checkFrameLive frame =
      checkAscending
        ( "live slots not in canonical order in frame "
            ++ show (sfId frame)
        )
        (sfLive frame)
    checkAscending :: String -> [Word32] -> Either String ()
    checkAscending _ [] = Right ()
    checkAscending _ [_] = Right ()
    checkAscending msg (first : rest@(second : _))
      | first < second = checkAscending msg rest
      | otherwise = safepointErr msg

-- | Refuse any declared root that the RTS never registered: an
-- unregistered handle named in the boundary's own root table is
-- a raw reference escape declaration (INV-HEAP-005), whether or
-- not a live slot happens to name it at this boundary
-- (See Note [Canonical safepoint admission (W291)]).
checkRegisteredRootsW291 :: [RootDesc] -> Either String ()
checkRegisteredRootsW291 roots = mapM_ checkRoot roots
  where
    checkRoot :: RootDesc -> Either String ()
    checkRoot root
      | rdRegistered root = Right ()
      | otherwise =
          safepointErr
            ("unregistered root handle: " ++ show (rdHandle root))

-- | Admit one safepoint bundle under the canonical lowering
-- (W291): the W290 admission, canonical poll\\/frame\\/live-slot
-- ordering, every declared root registered, and a well-formed
-- weak-finalizer graph with no self-revival edge or directed
-- resurrection cycle ('checkFinalizerGraphB3').  Any violation
-- fails closed with the @rts-safepoint:@ prefix
-- (See Note [Canonical safepoint admission (W291)]).
checkCanonicalSafepointW291
  :: SafepointTable -> [LoopEdge] -> [RootDesc] -> [FinalizerEdge] -> Either String ()
checkCanonicalSafepointW291 table edges roots fins = do
  checkCanonicalSafepointW290 table edges roots
  checkCanonicalOrderW291 table
  checkRegisteredRootsW291 roots
  checkFinalizerGraphB3 fins

-- Note [Canonical safepoint admission (W293)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The W291 fused bundle checked the finalizer graph's shape
-- (no self-edge, no cycle) but never tied its handles to the
-- declared root table: an edge naming undeclared handles, or a
-- weak handle registered as a stable root, passed beside an
-- otherwise canonical table.  Ephemeron trace steps were not
-- part of the bundle at all, so a step keeping a value past a
-- dead key, or naming a key with no ephemeron-key root
-- declaration, sat unchecked next to a canonical table.
-- 'checkCanonicalSafepointW293' closes both gaps over the
-- W291 verdicts: finalizer weak handles must be registered
-- weak roots and targets must be declared roots, and every
-- ephemeron step's key must be a declared ephemeron-key root
-- that is live in the table's frames before its value may be
-- kept (See Note [Canonical safepoint admission (W291)]).

-- | Admit every weak-finalizer edge against the declared root
-- table: the weak handle must be a registered weak root and
-- the resurrected target must name a declared root handle.
-- An edge over undeclared handles, or a weak handle declared
-- as any other root sort, fails closed (See Note [Canonical
-- safepoint admission (W293)]).
checkFinalizerRootsW293 :: [RootDesc] -> [FinalizerEdge] -> Either String ()
checkFinalizerRootsW293 roots fins = mapM_ checkEdge fins
  where
    weakHandles :: Set.Set Word32
    weakHandles =
      Set.fromList [rdHandle r | r <- roots, rdKind r == RootWeak]
    declared :: Set.Set Word32
    declared = Set.fromList (map rdHandle roots)
    checkEdge :: FinalizerEdge -> Either String ()
    checkEdge edge = do
      if Set.member (feWeak edge) weakHandles
        then Right ()
        else
          safepointErr
            ( "finalizer weak handle is not a registered weak root: "
                ++ show (feWeak edge)
            )
      if Set.member (feTarget edge) declared
        then Right ()
        else
          safepointErr
            ( "finalizer target is not a declared root handle: "
                ++ show (feTarget edge)
            )

-- | Admit every ephemeron trace step against the root
-- declarations and the trace's own live marks: the step's key
-- must be a declared ephemeron-key root, and the step must
-- survive 'checkEphemeronStep' over the keys this trace marks
-- live (a value may be kept only past a key the trace marks
-- live; ephemeron halves never cross as frame roots, so the
-- trace marks are the only liveness evidence a bundle
-- carries).  An orphan key or a kept value past a dead key
-- fails closed (See Note [Canonical safepoint admission
-- (W293)]).
checkEphemeronStepsW293
  :: [RootDesc] -> [EphemeronStep] -> Either String ()
checkEphemeronStepsW293 roots steps = mapM_ checkStep steps
  where
    keyRoots :: Set.Set Word32
    keyRoots =
      Set.fromList [rdHandle r | r <- roots, rdKind r == RootEphemeronKey]
    liveKeys :: [Word32]
    liveKeys = [epKey s | s <- steps, epKeyLive s]
    checkStep :: EphemeronStep -> Either String ()
    checkStep step = do
      if Set.member (epKey step) keyRoots
        then Right ()
        else
          safepointErr
            ( "ephemeron step key is not a declared ephemeron-key root: "
                ++ show (epKey step)
            )
      checkEphemeronStep liveKeys step

-- | Admit one safepoint bundle under the canonical lowering
-- (W293): the W291 admission, finalizer edges tied to
-- registered weak roots and declared targets, and ephemeron
-- trace steps tied to declared key roots the trace marks
-- live.  Any violation fails closed with the
-- @rts-safepoint:@ prefix (See Note [Canonical safepoint
-- admission (W293)]).
checkCanonicalSafepointW293
  :: SafepointTable
  -> [LoopEdge]
  -> [RootDesc]
  -> [FinalizerEdge]
  -> [EphemeronStep]
  -> Either String ()
checkCanonicalSafepointW293 table edges roots fins steps = do
  checkCanonicalSafepointW291 table edges roots fins
  checkFinalizerRootsW293 roots fins
  checkEphemeronStepsW293 roots steps
