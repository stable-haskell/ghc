-- SPDX-License-Identifier: Apache-2.0
-- | Batch 44 Slot 5A (Class M): WasmGC structured @try_table@ unwinding
-- table for Haskell @catch#@ \/ @maskAsyncExceptions#@ \/
-- @uninterruptibleMask#@ handlers.
--
-- Slice 17 extends the Slice 16 exception-tag and cast-dispatch encoding
-- ('WasmGcExnDispatch': @exnref@ heap shape @0x69@, @tag@ section id 13,
-- @throw@ @0x08@ \/ @throw_ref@ @0x0A@ \/ @try_table@ @0x1F@, @catch@
-- clauses @0x00@-@0x03@) plus the safepoint explicit-stack discipline
-- ('WasmGcRtsSafepoint') with the per-handler unwinding table the
-- lowering needs:
--
-- * 'HandlerOp' maps each GHC primop to one handler sort: @catch#@
--   installs an interruptible catch frame, @maskAsyncExceptions#@ a
--   masked-interruptible frame, @uninterruptibleMask#@ a
--   masked-uninterruptible frame;
-- * 'ExnFrame' pairs one 'WasmGcExnDispatch.CatchClause' with the saved
--   mask depth, the mask-restore flag, the explicit-stack spill flag,
--   and the @exnref@ payload registration bit, so unwinding restores
--   the mask depth and the explicit Haskell stack frames cleanly
--   (INV-STACK-002: mask state lives on the explicit Haskell stack,
--   never in host locals);
-- * 'ExnTable' frames lower byte-for-byte to a
--   'WasmGcExnDispatch.TryTable' header via 'tableToTryTable', reusing
--   the Slice 16 opcode codecs so emission stays deterministic;
-- * 'assembleExnTableProbe' reuses the Slice 16 probe module
--   (magic, version, type section, tag section) and appends the table
--   as a @exn-table@ custom section, keeping the module valid for
--   external validators.
--
-- Every decoder is fail-closed with an @exn-table:@ refusal on
-- truncated input, wrong magic, trailing bytes, out-of-range catch
-- label depths, missing mask-restore clauses on protected frames,
-- unregistered (@exnref@-leaking) payload handles (INV-HEAP-005),
-- catch tag arity mismatches, dangling or duplicate arity-table
-- entries (See Note [Arity table bounds]), truncated @try_table@
-- immediate vectors, and clause opcodes past @0x03@.
--
-- Note [Mask restore on unwind]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A protected frame (either masked handler sort) owns the mask depth
-- saved in 'efSavedDepth'.  Unwinding that frame without a
-- mask-restore clause would leak the masked state into the handler
-- body and defer every later asynchronous delivery forever
-- (INV-RTS-002).  'checkExnTable' hence refuses any protected frame
-- with 'efRestoresMask' unset.  See Note [Mask restore on unwind].
module WasmGcExnTable
  ( HandlerOp (..)
  , ClauseKind (..)
  , ExnFrame (..)
  , ExnTable (..)
  , handlerByte
  , handlerOfByte
  , clauseByte
  , clauseOfByte
  , exnTableMagic
  , frameToCatchClause
  , tableToTryTable
  , tableTryBytes
  , encodeExnFrame
  , decodeExnFrameAt
  , encodeExnTable
  , decodeExnTable
  , coalesceExnFrames
  , canonExnTable
  , checkFrameRoute
  , checkExnTable
  , checkDistinctB3
  , coalesceExnFramesB3
  , canonExnTableB3
  , assembleExnTableProbe
  ) where

import Data.List (sortOn)
import qualified Data.Set as Set
import Data.Word (Word8, Word32)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcAst (FuncType)
import WasmGcExnDispatch
  ( CatchClause (..)
  , ExnTag (..)
  , TryTable (..)
  , TryResult (..)
  , encodeTryTable
  , assembleExnProbe
  )
import qualified WasmGcLeb128 as L

-- ---------------------------------------------------------------------------
-- Error prefix
-- ---------------------------------------------------------------------------

-- | Attach the @exn-table:@ prefix to any table refusal.
exnTableErr :: String -> Either String a
exnTableErr msg = Left ("exn-table: " ++ msg)

-- ---------------------------------------------------------------------------
-- Cursor readers
-- ---------------------------------------------------------------------------

-- | Read one byte at an offset, failing closed on truncation.
atOff :: ByteString -> Int -> Either String Word8
atOff bs off
  | off < 0 = exnTableErr "truncated table bytes"
  | off >= BS.length bs = exnTableErr "truncated table bytes"
  | otherwise = Right (BS.index bs off)

-- | Read an unsigned LEB128, relabelling codec failures as table
-- refusals.
readU32At :: ByteString -> Int -> Either String (Word32, Int)
readU32At bs off = case L.decodeU32 bs off of
  Right pair -> Right pair
  Left err -> exnTableErr ("bad u32 (" ++ err ++ ")")

-- | Read one named flag byte, refusing anything outside
-- @0x00@-@0x01@: the name (mask-restore, spill, registered) pins
-- which discipline the corrupt byte violated.
readFlagAt :: String -> ByteString -> Int -> Either String (Bool, Int)
readFlagAt name bs off = do
  byte <- atOff bs off
  case byte of
    0x00 -> Right (False, off + 1)
    0x01 -> Right (True, off + 1)
    _ -> exnTableErr ("bad " ++ name ++ " flag byte " ++ show byte)

-- ---------------------------------------------------------------------------
-- Handler and clause sorts
-- ---------------------------------------------------------------------------

-- | The GHC primop one unwinding frame serves: plain @catch#@,
-- @maskAsyncExceptions#@ (masked interruptible), or
-- @uninterruptibleMask#@ (masked uninterruptible).
data HandlerOp
  = HopCatch
  | HopMasked
  | HopUninterruptible
  deriving (Eq, Show)

-- | The @try_table@ clause sort one frame lowers to: @catch@,
-- @catch_ref@, @catch_all@, or @catch_all_ref@ (kind bytes
-- @0x00@-@0x03@, matching Slice 16).
data ClauseKind
  = CK_Catch
  | CK_CatchRef
  | CK_CatchAll
  | CK_CatchAllRef
  deriving (Eq, Show)

-- | The handler byte: @0x00@ plain catch, @0x01@ masked
-- interruptible, @0x02@ masked uninterruptible.
handlerByte :: HandlerOp -> Word8
handlerByte HopCatch = 0x00
handlerByte HopMasked = 0x01
handlerByte HopUninterruptible = 0x02

-- | Decode one handler byte, refusing anything past @0x02@.
handlerOfByte :: Word8 -> Either String HandlerOp
handlerOfByte 0x00 = Right HopCatch
handlerOfByte 0x01 = Right HopMasked
handlerOfByte 0x02 = Right HopUninterruptible
handlerOfByte byte = exnTableErr ("bad handler byte " ++ show byte)

-- | The clause byte, shared with the Slice 16 catch-kind bytes.
clauseByte :: ClauseKind -> Word8
clauseByte CK_Catch = 0x00
clauseByte CK_CatchRef = 0x01
clauseByte CK_CatchAll = 0x02
clauseByte CK_CatchAllRef = 0x03

-- | Decode one clause byte, refusing anything past @0x03@.
clauseOfByte :: Word8 -> Either String ClauseKind
clauseOfByte 0x00 = Right CK_Catch
clauseOfByte 0x01 = Right CK_CatchRef
clauseOfByte 0x02 = Right CK_CatchAll
clauseOfByte 0x03 = Right CK_CatchAllRef
clauseOfByte byte = exnTableErr ("bad clause opcode " ++ show byte)

-- ---------------------------------------------------------------------------
-- Frames and tables
-- ---------------------------------------------------------------------------

-- | One unwinding frame: the clause sort, the handler primop, the
-- tag index (meaningful for 'CK_Catch' \/ 'CK_CatchRef', pinned to 0
-- otherwise), the catch label depth, the saved mask depth restored on
-- unwind (See Note [Mask restore on unwind]), whether the frame
-- carries a mask-restore clause, whether the explicit frame is
-- already spilled onto the @StackSegStruct@ (INV-STACK-002), whether
-- the @exnref@ payload handle is registered (INV-HEAP-005), and the
-- handler payload arity checked against the tag arity table.
data ExnFrame = ExnFrame
  { efClause :: ClauseKind
  , efHandler :: HandlerOp
  , efTag :: Word32
  , efLabel :: Word32
  , efSavedDepth :: Word32
  , efRestoresMask :: Bool
  , efSpilled :: Bool
  , efRegistered :: Bool
  , efArity :: Word32
  } deriving (Eq, Show)

-- | One unwinding table: the tag arity table mapping tag indices to
-- payload arities, plus the frames in lowering order.
data ExnTable = ExnTable
  { etArities :: [(Word32, Word32)]
  , etFrames :: [ExnFrame]
  } deriving (Eq, Show)

-- | The table magic: @EXT1@.
exnTableMagic :: [Word8]
exnTableMagic = [0x45, 0x58, 0x54, 0x31]

-- | Lower one frame to its Slice 16 catch clause.
frameToCatchClause :: ExnFrame -> CatchClause
frameToCatchClause frame = case efClause frame of
  CK_Catch -> CatchTag (efTag frame) (efLabel frame)
  CK_CatchRef -> CatchRef (efTag frame) (efLabel frame)
  CK_CatchAll -> CatchAll (efLabel frame)
  CK_CatchAllRef -> CatchAllRef (efLabel frame)

-- | Lower a table to its Slice 16 @try_table@ header: empty result
-- plus one catch clause per frame, in order.
tableToTryTable :: ExnTable -> TryTable
tableToTryTable table =
  TryTable TryNoResult (map frameToCatchClause (etFrames table))

-- | The deterministic @try_table@ header bytes for a table, encoded
-- with the shared Slice 16 codec.
tableTryBytes :: ExnTable -> [Word8]
tableTryBytes = encodeTryTable . tableToTryTable

-- ---------------------------------------------------------------------------
-- Frame and table codecs
-- ---------------------------------------------------------------------------

-- | Encode one frame: clause byte, handler byte, tag, label, saved
-- depth, restore\/spill\/registered flags, then arity.
encodeExnFrame :: ExnFrame -> [Word8]
encodeExnFrame frame =
  [clauseByte (efClause frame), handlerByte (efHandler frame)]
    ++ L.encodeU32 (efTag frame)
    ++ L.encodeU32 (efLabel frame)
    ++ L.encodeU32 (efSavedDepth frame)
    ++ [flagByte (efRestoresMask frame)]
    ++ [flagByte (efSpilled frame)]
    ++ [flagByte (efRegistered frame)]
    ++ L.encodeU32 (efArity frame)
  where
    flagByte :: Bool -> Word8
    flagByte False = 0x00
    flagByte True = 0x01

-- | Decode one frame at an offset, refusing truncation, bad clause
-- opcodes, bad handler bytes, bad flags, tag payloads on
-- @catch_all@ clauses (which carry no tag, matching 'checkExnTable'),
-- and out-of-range tag and label indices.
decodeExnFrameAt
  :: Word32 -> Word32 -> ByteString -> Int
  -> Either String (ExnFrame, Int)
decodeExnFrameAt tagCount labelBound bs off = do
  clauseRaw <- atOff bs off
  clause <- clauseOfByte clauseRaw
  handlerRaw <- atOff bs (off + 1)
  handler <- handlerOfByte handlerRaw
  (tag, afterTag) <- readU32At bs (off + 2)
  (label, afterLabel) <- readU32At bs afterTag
  (depth, afterDepth) <- readU32At bs afterLabel
  (restores, afterRestore) <- readFlagAt "mask-restore" bs afterDepth
  (spilled, afterSpill) <- readFlagAt "spill" bs afterRestore
  (registered, afterReg) <- readFlagAt "registered" bs afterSpill
  (arity, next) <- readU32At bs afterReg
  if tag >= tagCount && isTagged clause
    then exnTableErr "catch tag index out of range"
    else if not (isTagged clause) && tag /= 0
      then exnTableErr "catch_all carries tag payload"
      else if label >= labelBound
        then exnTableErr "catch label depth out of range"
        else Right
        ( ExnFrame clause handler tag label depth restores spilled
            registered arity
        , next
        )
  where
    isTagged :: ClauseKind -> Bool
    isTagged CK_Catch = True
    isTagged CK_CatchRef = True
    isTagged CK_CatchAll = False
    isTagged CK_CatchAllRef = False

-- | Encode one table: magic, the arity vector, then the frame
-- vector.
encodeExnTable :: ExnTable -> [Word8]
encodeExnTable table =
  exnTableMagic
    ++ L.encodeU32 (fromIntegral (length (etArities table)))
    ++ concatMap encodeArity (etArities table)
    ++ L.encodeU32 (fromIntegral (length (etFrames table)))
    ++ concatMap encodeExnFrame (etFrames table)
  where
    encodeArity :: (Word32, Word32) -> [Word8]
    encodeArity (tag, arity) = L.encodeU32 tag ++ L.encodeU32 arity

-- | Decode one table, refusing wrong magic, truncation, trailing
-- bytes, and out-of-range indices.
decodeExnTable :: Word32 -> Word32 -> ByteString -> Either String ExnTable
decodeExnTable tagCount labelBound bs = do
  if BS.length bs < 4
    then exnTableErr "truncated table magic"
    else if take 4 (BS.unpack bs) /= exnTableMagic
      then exnTableErr "wrong table magic (want EXT1)"
      else do
        (arityCount, afterArityCount) <- readU32At bs 4
        (arities, afterArities) <- decodeArities afterArityCount arityCount
        (frameCount, afterFrameCount) <- readU32At bs afterArities
        (frames, final) <- decodeFrames afterFrameCount frameCount
        if final /= BS.length bs
          then exnTableErr "trailing bytes in table"
          else do
            checkFrameRoute frames
            Right (ExnTable arities frames)
  where
    decodeArities :: Int -> Word32 -> Either String ([(Word32, Word32)], Int)
    decodeArities pos 0 = Right ([], pos)
    decodeArities pos n = do
      (tag, afterTag) <- readU32At bs pos
      (arity, next) <- readU32At bs afterTag
      (rest, final) <- decodeArities next (n - 1)
      Right ((tag, arity) : rest, final)
    decodeFrames :: Int -> Word32 -> Either String ([ExnFrame], Int)
    decodeFrames pos 0 = Right ([], pos)
    decodeFrames pos n = do
      (frame, mid) <- decodeExnFrameAt tagCount labelBound bs pos
      (rest, final) <- decodeFrames mid (n - 1)
      Right (frame : rest, final)

-- ---------------------------------------------------------------------------
-- B3 packing: frame coalescing and arity canonicalization
-- ---------------------------------------------------------------------------

-- Note [B3 exn table packing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Lowering emits one frame per handler site, so duplicated handler
-- shapes (same clause, handler, tag, label, depths, and flags) unwind
-- identically: 'coalesceExnFrames' drops later exact duplicates keeping
-- first-occurrence order, mirroring 'coalesceCatches' on the Slice 16
-- clause vectors. 'canonExnTable' additionally sorts the arity table by
-- tag so encoding is a pure function of the arity set; it never drops
-- arity entries (a dangling or duplicate entry stays a corrupt-input
-- refusal under 'checkExnTable', See Note [Arity table bounds]).
-- See Note [B3 exn table packing].
--
-- | Drop later exact-duplicate unwinding frames, keeping first
-- occurrences in order (See Note [B3 exn table packing]).
coalesceExnFrames :: [ExnFrame] -> [ExnFrame]
coalesceExnFrames [] = []
coalesceExnFrames (frame : rest) =
  frame : coalesceExnFrames [other | other <- rest, other /= frame]

-- | Pack an unwinding table: sort the arity table by tag and coalesce
-- duplicate frames (See Note [B3 exn table packing]).
canonExnTable :: ExnTable -> ExnTable
canonExnTable table =
  table
    { etArities = sortOn fst (etArities table)
    , etFrames = coalesceExnFrames (etFrames table)
    }

-- Note [B3 WasmGC Emit Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'coalesceExnFrames' filters the trailing frames per kept frame
-- and the arity 'checkDistinct' re-scans the trailing tags per
-- entry: both quadratic in the table size. The B3 twins below
-- thread one strict 'Set' through a single pass instead:
-- 'coalesceExnFramesB3' drops later exact duplicates keeping
-- first-occurrence order (keyed by the structural 'show'
-- rendering, which coincides with '(==)' on these derived
-- instances), 'checkDistinctB3' refuses the same duplicate arity
-- tag, and 'canonExnTableB3' packs identically to
-- 'canonExnTable'. Refusals keep the @exn-table:@ prefix.

-- | Refuse a repeated arity tag in one strict set pass:
-- identical verdicts to the arity 'checkDistinct' inside
-- 'checkExnTable' (See Note [B3 WasmGC Emit Perf]).
checkDistinctB3 :: [Word32] -> Either String ()
checkDistinctB3 = go Set.empty
  where
    go _ [] = Right ()
    go seen (tag : rest)
      | Set.member tag seen =
          exnTableErr ("duplicate arity tag entry: " ++ show tag)
      | otherwise = go (Set.insert tag seen) rest

-- | Drop later exact-duplicate unwinding frames in one strict
-- set pass, keeping first occurrences in order: identical output
-- to 'coalesceExnFrames' (See Note [B3 WasmGC Emit Perf]).
coalesceExnFramesB3 :: [ExnFrame] -> [ExnFrame]
coalesceExnFramesB3 = go Set.empty
  where
    go _ [] = []
    go seen (frame : rest)
      | Set.member (show frame) seen = go seen rest
      | otherwise = frame : go (Set.insert (show frame) seen) rest

-- | Pack an unwinding table through the B3 coalescing pass:
-- identical output to 'canonExnTable'
-- (See Note [B3 WasmGC Emit Perf]).
canonExnTableB3 :: ExnTable -> ExnTable
canonExnTableB3 table =
  table
    { etArities = sortOn fst (etArities table)
    , etFrames = coalesceExnFramesB3 (etFrames table)
    }

-- ---------------------------------------------------------------------------
-- Table checks
-- ---------------------------------------------------------------------------

-- Note [Arity table bounds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The arity table maps tag indices to payload arities so 'checkArity'
-- can verify each tagged frame.  An entry naming a tag past the tag
-- table can never be exercised by a valid frame, and two entries
-- naming the same tag make the lookup ambiguous; both shapes are
-- corrupt input.  'checkExnTable' hence refuses dangling and
-- duplicate entries fail-closed before admitting any frame.
-- See Note [Arity table bounds].
--
-- Note [Unbalanced catch tables]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A table with no frames installs no handler: unwinding reaches it
-- with no frame to pop and no mask depth to restore, so the
-- @catch#@ \/ @maskAsyncExceptions#@ lowering that emitted it is
-- unbalanced.  'checkExnTable' hence refuses an empty frame vector
-- fail-closed before admitting any frame.  See Note [Unbalanced
-- catch tables].

-- | Refuse shadowed handler routing over the frame vector: any
-- frame after a @catch_all@\/@catch_all_ref@ frame, and any second
-- tagged frame for an already-routed tag (See Note [Shadowed catch
-- routing] in 'WasmGcExnDispatch').  The frame-level twin of
-- 'WasmGcExnDispatch.checkRouteOrder', with the @exn-table:@
-- prefix; called from 'checkExnTable' and 'decodeExnTable' so no
-- admitted or decoded table carries a dead handler frame.
-- 'coalesceExnFrames' repairs exact-duplicate frames only; a
-- same-tag frame at a different label stays a refusal.
checkFrameRoute :: [ExnFrame] -> Either String ()
checkFrameRoute = go Set.empty False
  where
    go _ _ [] = Right ()
    go _ True (_ : _) =
      exnTableErr "shadowed handler frame after catch_all"
    go seen False (frame : rest)
      | isBare (efClause frame) = go seen True rest
      | Set.member (efTag frame) seen =
          exnTableErr ("duplicate handler tag routing: "
            ++ show (efTag frame))
      | otherwise = go (Set.insert (efTag frame) seen) False rest
    isBare CK_CatchAll = True
    isBare CK_CatchAllRef = True
    isBare CK_Catch = False
    isBare CK_CatchRef = False

-- | Admit one unwinding table against ambient bounds: the frame
-- vector is non-empty (See Note [Unbalanced catch tables]), every
-- tagged clause names a known tag, every label lands in the label
-- bound, every arity-table entry names a known tag exactly once
-- (See Note [Arity table bounds]), every protected (masked) frame
-- carries a mask-restore clause (See Note [Mask restore on unwind]),
-- every explicit frame is already spilled (INV-STACK-002), and every
-- @exnref@ payload handle is registered (INV-HEAP-005), and every
-- clause arity matches its tag arity ('CK_CatchAll' clauses carry no
-- tag payload, arity 0).
checkExnTable :: Word32 -> Word32 -> ExnTable -> Either String ()
checkExnTable tagCount labelBound table = do
  requireLive table
  checkArityBounds (etArities table)
  checkFrameRoute (etFrames table)
  mapM_ checkFrame (etFrames table)
  where
    -- | Refuse a table with no frames: installing zero handlers is
    -- unbalanced (See Note [Unbalanced catch tables]).
    requireLive :: ExnTable -> Either String ()
    requireLive tab =
      if null (etFrames tab)
        then exnTableErr "unbalanced exn table: no catch frames"
        else Right ()
    -- | Refuse arity entries naming tags past the tag table or naming
    -- the same tag twice (See Note [Arity table bounds]).
    checkArityBounds :: [(Word32, Word32)] -> Either String ()
    checkArityBounds entries = do
      mapM_ checkEntry entries
      checkDistinct (map fst entries)
    checkEntry :: (Word32, Word32) -> Either String ()
    checkEntry (tag, _)
      | tag < tagCount = Right ()
      | otherwise =
          exnTableErr ("arity tag index out of range: " ++ show tag)
    checkDistinct :: [Word32] -> Either String ()
    checkDistinct = checkDistinctB3
    checkFrame :: ExnFrame -> Either String ()
    checkFrame frame = do
      checkLabel frame
      checkTag frame
      checkRestore frame
      checkSpill frame
      checkRegistered frame
      checkArity frame
    checkLabel :: ExnFrame -> Either String ()
    checkLabel frame =
      if efLabel frame < labelBound
        then Right ()
        else exnTableErr ("catch label depth out of range: "
          ++ show (efLabel frame))
    checkTag :: ExnFrame -> Either String ()
    checkTag frame = case efClause frame of
      CK_Catch -> checkTagIdx frame
      CK_CatchRef -> checkTagIdx frame
      CK_CatchAll -> checkBare frame
      CK_CatchAllRef -> checkBare frame
    checkTagIdx :: ExnFrame -> Either String ()
    checkTagIdx frame =
      if efTag frame < tagCount
        then Right ()
        else exnTableErr "catch tag index out of range"
    checkBare :: ExnFrame -> Either String ()
    checkBare frame =
      if efTag frame == 0
        then Right ()
        else exnTableErr "catch_all carries tag payload"
    checkRestore :: ExnFrame -> Either String ()
    checkRestore frame = case efHandler frame of
      HopCatch -> Right ()
      HopMasked -> requireRestore frame
      HopUninterruptible -> requireRestore frame
    requireRestore :: ExnFrame -> Either String ()
    requireRestore frame =
      if efRestoresMask frame
        then Right ()
        else exnTableErr "missing mask-restore clause on protected catch frame"
    checkSpill :: ExnFrame -> Either String ()
    checkSpill frame =
      if efSpilled frame
        then Right ()
        else exnTableErr ("unspilled explicit frame at catch depth: "
          ++ show (efLabel frame))
    checkRegistered :: ExnFrame -> Either String ()
    checkRegistered frame =
      if efRegistered frame
        then Right ()
        else exnTableErr "exnref raw closure leak: unregistered payload handle"
    checkArity :: ExnFrame -> Either String ()
    checkArity frame = case efClause frame of
      CK_Catch -> checkTaggedArity frame
      CK_CatchRef -> checkTaggedArity frame
      CK_CatchAll -> checkBareArity frame
      CK_CatchAllRef -> checkBareArity frame
    checkTaggedArity :: ExnFrame -> Either String ()
    checkTaggedArity frame =
      case lookup (efTag frame) (etArities table) of
        Nothing -> exnTableErr "catch tag without arity entry"
        Just want ->
          if efArity frame == want
            then Right ()
            else exnTableErr ("catch tag arity mismatch at tag: "
              ++ show (efTag frame))
    checkBareArity :: ExnFrame -> Either String ()
    checkBareArity frame =
      if efArity frame == 0
        then Right ()
        else exnTableErr "catch_all with non-empty arity"

-- ---------------------------------------------------------------------------
-- External-validation probe module
-- ---------------------------------------------------------------------------

-- | Assemble a probe module for external validators: the Slice 16
-- probe (magic, version, type section, tag section) plus the encoded
-- table as a @exn-table@ custom section.  The custom section keeps
-- the module valid for @wasm-tools validate@ and Node
-- @WebAssembly.validate@ while carrying the exact table bytes.
assembleExnTableProbe
  :: [FuncType]
  -> [ExnTag]
  -> ExnTable
  -> Either String ByteString
assembleExnTableProbe sigs tags table = do
  checkExnTable
    (fromIntegral (length tags))
    (fromIntegral (length (etFrames table) + 1))
    table
  base <- assembleExnProbe sigs tags
  Right (base `BS.append` BS.pack customSection)
  where
    tableBytes = encodeExnTable table
    sectionName :: [Word8]
    sectionName = [0x65, 0x78, 0x6E, 0x2D, 0x74, 0x61, 0x62, 0x6C, 0x65]
    payload =
      L.encodeU32 (fromIntegral (length sectionName))
        ++ sectionName
        ++ tableBytes
    customSection =
      [0x00]
        ++ L.encodeU32 (fromIntegral (length payload))
        ++ payload
