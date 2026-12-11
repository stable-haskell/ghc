-- SPDX-License-Identifier: Apache-2.0
-- | Batch 31 Slot 5A (Class M): WasmGC exception-tag and cast-dispatch
-- encoding slice.
--
-- Covers the Wasm exception-handling / GC-dispatch immediates the core
-- 'WasmModule' (see 'WasmGcAst') does not carry:
--
-- * the @exnref@ heap shape (@exn@ @0x69@, @noexn@ @0x74@) alongside the
--   abstract heap bytes the core writer already uses, as 'ExnHeap' \/
--   'ExnRef' codecs;
-- * the @tag@ section (id 13, attribute @0x00@ = exception tag) as an
--   index table of 'ExnTag' entries pointing at function type indices;
-- * the @throw@ (@0x08@) \/ @throw_ref@ (@0x0A@) \/ @try_table@ (@0x1F@)
--   opcodes with 'CatchClause' vectors, paired with the explicit RTS
--   mask state ('MaskState' \rightarrow  'Delivery') so asynchronous
--   delivery honours masking (INV-STACK-002 \/ INV-RTS-002: mask state
--   lives on the explicit Haskell stack, never in Java locals);
-- * the @ref.test@ \/ @ref.cast@ \/ @br_on_cast@ \/ @br_on_cast_fail@
--   sub-type closure tag dispatch encoding (@0xFB@ sub-opcodes @0x14@
--   through @0x19@, mirroring 'WasmGcAst'), plus 'CastDispatch' arm
--   immediates for ordered closure-subtype dispatch.
--
-- Every decoder is fail-closed with an @exn-dispatch:@ refusal on
-- truncated input, trailing bytes, unknown catch kinds, out-of-range
-- tag\/type\/label indices, or invalid mask\/attribute bytes.  The
-- binary layouts mirror 'WasmGcBinaryWriter' (GC @0xFB@ prefix with a
-- flags byte on @br_on_cast@, heap immediates as abstract bytes or
-- @s33@ indices) and 'WasmGcAbiImport' (nullable concrete references
-- as @0x63@\/@0x64@ prefixes, sections as @id + u32 length + vec
-- payload@) byte-for-byte on the shared shapes.
module WasmGcExnDispatch
  ( ExnHeap (..)
  , ExnRef (..)
  , ExnVal (..)
  , ExnTag (..)
  , MaskState (..)
  , ExnClass (..)
  , Delivery (..)
  , CatchClause (..)
  , TryResult (..)
  , TryTable (..)
  , CastArm (..)
  , CastDispatch (..)
  , heapToExn
  , encodeExnHeap
  , decodeExnHeapAt
  , encodeExnRef
  , decodeExnRefAt
  , encodeExnVal
  , decodeExnValAt
  , tagSectionId
  , tagAttrException
  , encodeTagSection
  , decodeTagSection
  , encodeMaskState
  , decodeMaskStateAt
  , deliveryDecision
  , tagExnClass
  , routeThrow
  , checkThrowTag
  , clauseTag
  , checkRouteOrder
  , throwOp
  , throwRefOp
  , tryTableOp
  , encodeThrow
  , decodeThrowAt
  , encodeThrowRef
  , decodeThrowRefAt
  , encodeCatchClause
  , decodeCatchClauseAt
  , encodeTryResult
  , decodeTryResultAt
  , encodeTryTable
  , decodeTryTableAt
  , checkTryTable
  , encodeRefTest
  , decodeRefTestAt
  , encodeRefCast
  , decodeRefCastAt
  , encodeBrOnCast
  , encodeBrOnCastFail
  , decodeBrOnCastAt
  , encodeCastArm
  , decodeCastArmAt
  , encodeCastDispatch
  , checkCastDispatch
  , coalesceCatches
  , isTrivialArm
  , canonCastArms
  , canonCastDispatch
  , canonTryTable
  , coalesceCatchesB11
  , canonCastArmsB11
  , canonCastDispatchB11
  , canonTryTableB11
  , coalesceCatchesB3
  , canonCastArmsB3
  , canonTryTableB3
  , assembleExnProbe
  , checkCastDispatchSubtype
  , checkThrowRouteW290
  , checkCanonicalExnDispatchW290
  , checkArmShadowingW291
  , checkTryResultShapeW291
  , checkCatchRoutableW291
  , checkCanonicalExnDispatchW291
  , checkTryResultHeapW293
  , checkCanonicalExnDispatchW293
  ) where

import Data.Word (Word8, Word32)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcAbiImport (encodeFuncType)
import WasmGcAst (CompositeType (..), FuncType (..), HeapType (..), SubType (..))
import qualified Data.Set as Set
import qualified WasmGcLeb128 as L

-- ---------------------------------------------------------------------------
-- Error prefix
-- ---------------------------------------------------------------------------

-- | Attach the @exn-dispatch:@ prefix to any dispatch refusal.
exnErr :: String -> Either String a
exnErr msg = Left ("exn-dispatch: " ++ msg)

-- ---------------------------------------------------------------------------
-- Cursor readers
-- ---------------------------------------------------------------------------

-- | Read one byte at an offset, failing closed on truncation.
atOff :: ByteString -> Int -> Either String Word8
atOff bs off
  | off < 0 = exnErr "truncated immediate"
  | off >= BS.length bs = exnErr "truncated immediate"
  | otherwise = Right (BS.index bs off)

-- | Read an unsigned LEB128, relabelling codec failures as dispatch
-- refusals.
readU32At :: ByteString -> Int -> Either String (Word32, Int)
readU32At bs off = case L.decodeU32 bs off of
  Right pair -> Right pair
  Left err -> exnErr ("bad u32 (" ++ err ++ ")")

-- | Read a signed type index, refusing negative or out-of-range
-- values.
readS33At :: ByteString -> Int -> Either String (Word32, Int)
readS33At bs off = case L.decodeS33 bs off of
  Right (v, next)
    | v >= 0 && v < toInteger (maxBound :: Word32) ->
        Right (fromIntegral v, next)
    | otherwise -> exnErr "type index out of range"
  Left err -> exnErr ("bad s33 (" ++ err ++ ")")

-- ---------------------------------------------------------------------------
-- Exception heap \/ reference codecs
-- ---------------------------------------------------------------------------

-- | Heap types extended with the exception-handling shapes: @exn@
-- (@0x69@) and @noexn@ (@0x74@) alongside the core abstract heap
-- types and concrete defined-type indices.
data ExnHeap
  = EH_Exn
  | EH_NoExn
  | EH_Abs HeapType
  | EH_Var Word32
  deriving (Eq, Show)

-- | A nullable exception-heap reference (e.g. @ref null exn@ for the
-- Haskell synchronous\/asynchronous exception wrapper payload).
data ExnRef = ExnRef
  { erNullable :: Bool
  , erHeap :: ExnHeap
  } deriving (Eq, Show)

-- | Value immediates the @try_table@ result annotation admits in this
-- slice: numerics plus exception-heap references.
data ExnVal
  = EV_I32
  | EV_I64
  | EV_F64
  | EV_Ref ExnRef
  deriving (Eq, Show)

-- | Lift a core heap type into the exception-heap domain: concrete
-- indices become 'EH_Var', every abstract shape becomes 'EH_Abs'.
heapToExn :: HeapType -> ExnHeap
heapToExn (HT_Var t) = EH_Var t
heapToExn heap = EH_Abs heap

-- | The single abstract-heap byte for one core heap type.  Total over
-- all ten constructors, so encoding never fails silently.
absHeapByte :: HeapType -> Word8
absHeapByte HT_Any = 0x6E
absHeapByte HT_Eq = 0x6D
absHeapByte HT_I31 = 0x6C
absHeapByte HT_Struct = 0x6B
absHeapByte HT_Array = 0x6A
absHeapByte HT_Func = 0x70
absHeapByte HT_NoFunc = 0x73
absHeapByte HT_Extern = 0x6F
absHeapByte HT_NoExtern = 0x72
absHeapByte HT_Exn = 0x69
absHeapByte (HT_Var _) = 0x6E

-- | Decode one abstract-heap byte, including the exception shapes.
heapOfByte :: Word8 -> Either String ExnHeap
heapOfByte 0x69 = Right EH_Exn
heapOfByte 0x74 = Right EH_NoExn
heapOfByte 0x6A = Right (EH_Abs HT_Array)
heapOfByte 0x6B = Right (EH_Abs HT_Struct)
heapOfByte 0x6C = Right (EH_Abs HT_I31)
heapOfByte 0x6D = Right (EH_Abs HT_Eq)
heapOfByte 0x6E = Right (EH_Abs HT_Any)
heapOfByte 0x6F = Right (EH_Abs HT_Extern)
heapOfByte 0x70 = Right (EH_Abs HT_Func)
heapOfByte 0x72 = Right (EH_Abs HT_NoExtern)
heapOfByte 0x73 = Right (EH_Abs HT_NoFunc)
heapOfByte byte = exnErr ("bad heap type byte " ++ show byte)

-- | True for the eleven abstract heap bytes above.
isAbsHeapByte :: Word8 -> Bool
isAbsHeapByte byte = case heapOfByte byte of
  Right _ -> True
  Left _ -> False

-- | Encode a bare heap-type immediate: an abstract byte, or a
-- concrete index as @s33@.
encodeExnHeap :: ExnHeap -> [Word8]
encodeExnHeap EH_Exn = [0x69]
encodeExnHeap EH_NoExn = [0x74]
encodeExnHeap (EH_Var t) = L.encodeS33 (toInteger t)
encodeExnHeap (EH_Abs (HT_Var t)) = L.encodeS33 (toInteger t)
encodeExnHeap (EH_Abs heap) = [absHeapByte heap]

-- | Decode a bare heap-type immediate, refusing out-of-range
-- concrete indices.
decodeExnHeapAt :: Word32 -> ByteString -> Int -> Either String (ExnHeap, Int)
decodeExnHeapAt typeCount bs off = do
  byte <- atOff bs off
  if isAbsHeapByte byte
    then do
      heap <- heapOfByte byte
      Right (heap, off + 1)
    else do
      (idx, next) <- readS33At bs off
      if idx < typeCount
        then Right (EH_Var idx, next)
        else exnErr "heap type index out of range"

-- | Encode a full reference type: nullable abstract as a single
-- byte, non-null abstract as @(0x64, byte)@, nullable concrete as
-- @(0x63, s33)@, non-null concrete as @(0x64, s33)@.  Mirrors the
-- core writer byte-for-byte on the shared shapes.
encodeExnRef :: ExnRef -> [Word8]
encodeExnRef (ExnRef True EH_Exn) = [0x69]
encodeExnRef (ExnRef True EH_NoExn) = [0x74]
encodeExnRef (ExnRef True (EH_Var t)) =
  [0x63] ++ L.encodeS33 (toInteger t)
encodeExnRef (ExnRef True (EH_Abs (HT_Var t))) =
  [0x63] ++ L.encodeS33 (toInteger t)
encodeExnRef (ExnRef True (EH_Abs heap)) = [absHeapByte heap]
encodeExnRef (ExnRef False heap) = [0x64] ++ encodeExnHeap heap

-- | Decode a full reference type at an offset.
decodeExnRefAt :: Word32 -> ByteString -> Int -> Either String (ExnRef, Int)
decodeExnRefAt typeCount bs off = do
  byte <- atOff bs off
  case byte of
    0x63 -> do
      (idx, next) <- readS33At bs (off + 1)
      if idx < typeCount
        then Right (ExnRef True (EH_Var idx), next)
        else exnErr "reftype index out of range"
    0x64 -> do
      heapByte <- atOff bs (off + 1)
      if isAbsHeapByte heapByte
        then do
          heap <- heapOfByte heapByte
          Right (ExnRef False heap, off + 2)
        else do
          (idx, next) <- readS33At bs (off + 1)
          if idx < typeCount
            then Right (ExnRef False (EH_Var idx), next)
            else exnErr "reftype index out of range"
    _
      | isAbsHeapByte byte -> do
          heap <- heapOfByte byte
          Right (ExnRef True heap, off + 1)
      | otherwise -> exnErr ("bad reftype byte " ++ show byte)

-- | Encode one value immediate: numerics as single bytes,
-- references as above.
encodeExnVal :: ExnVal -> [Word8]
encodeExnVal EV_I32 = [0x7F]
encodeExnVal EV_I64 = [0x7E]
encodeExnVal EV_F64 = [0x7C]
encodeExnVal (EV_Ref ref) = encodeExnRef ref

-- | Decode one value immediate at an offset.
decodeExnValAt :: Word32 -> ByteString -> Int -> Either String (ExnVal, Int)
decodeExnValAt typeCount bs off = do
  byte <- atOff bs off
  case byte of
    0x7F -> Right (EV_I32, off + 1)
    0x7E -> Right (EV_I64, off + 1)
    0x7C -> Right (EV_F64, off + 1)
    _
      | byte == 0x63 || byte == 0x64 || isAbsHeapByte byte -> do
          (ref, next) <- decodeExnRefAt typeCount bs off
          Right (EV_Ref ref, next)
      | otherwise -> exnErr ("bad valtype byte " ++ show byte)

-- ---------------------------------------------------------------------------
-- Tag section
-- ---------------------------------------------------------------------------

-- | The @tag@ section id.
tagSectionId :: Word8
tagSectionId = 13

-- | The tag attribute byte for exception tags (function tags are the
-- only tag kind the exception-handling proposal defines).
tagAttrException :: Word8
tagAttrException = 0x00

-- | An exception tag: the attribute is pinned to 'tagAttrException'
-- and the entry points at a function type index giving the payload
-- shape.  By RTS convention tag 0 wraps synchronous Haskell
-- exceptions and tag 1 wraps asynchronous ones; the encoding itself
-- treats both uniformly.
data ExnTag = ExnTag
  { tagTypeIdx :: Word32
  } deriving (Eq, Show)

-- | Encode one tag entry: attribute byte plus type index.
encodeExnTag :: ExnTag -> [Word8]
encodeExnTag tag = [tagAttrException] ++ L.encodeU32 (tagTypeIdx tag)

-- | Decode one tag entry, refusing non-exception attributes and
-- type indices past the type count.
decodeExnTagAt :: Word32 -> ByteString -> Int -> Either String (ExnTag, Int)
decodeExnTagAt typeCount bs off = do
  attr <- atOff bs off
  if attr /= tagAttrException
    then exnErr ("bad tag attribute " ++ show attr)
    else do
      (tidx, next) <- readU32At bs (off + 1)
      if tidx < typeCount
        then Right (ExnTag tidx, next)
        else exnErr "tag type index out of range"

-- | Encode the tag section for a declaration-ordered tag list.
encodeTagSection :: [ExnTag] -> ByteString
encodeTagSection tags = BS.pack section
  where
    payload = L.encodeU32 (fromIntegral (length tags))
      ++ concatMap encodeExnTag tags
    section = [tagSectionId]
      ++ L.encodeU32 (fromIntegral (length payload))
      ++ payload

-- | Decode a tag section, refusing truncation, trailing bytes, a
-- wrong section id, and out-of-range type indices.
decodeTagSection :: Word32 -> ByteString -> Either String [ExnTag]
decodeTagSection typeCount bs = do
  gotId <- atOff bs 0
  if gotId /= tagSectionId
    then exnErr ("want tag section id 13, got " ++ show gotId)
    else do
      (payloadLen, afterLen) <- readU32At bs 1
      let end = afterLen + fromIntegral payloadLen
      if end > BS.length bs
        then exnErr "truncated tag section"
        else if end < BS.length bs
          then exnErr "trailing bytes after tag section"
          else do
            let payload = BS.take (fromIntegral payloadLen) (BS.drop afterLen bs)
            (count, afterCount) <- readU32At payload 0
            (tags, final) <- decodeTagsAt typeCount payload afterCount count
            if final == BS.length payload
              then Right tags
              else exnErr "trailing bytes in tag section"

-- | Decode @count@ tag entries threading the offset through the
-- payload slice.
decodeTagsAt
  :: Word32 -> ByteString -> Int -> Word32 -> Either String ([ExnTag], Int)
decodeTagsAt _ _ off 0 = Right ([], off)
decodeTagsAt typeCount bs off count = do
  (tag, mid) <- decodeExnTagAt typeCount bs off
  (tags, final) <- decodeTagsAt typeCount bs mid (count - 1)
  Right (tag : tags, final)

-- ---------------------------------------------------------------------------
-- RTS mask state and delivery
-- ---------------------------------------------------------------------------

-- | The explicit Haskell mask state (INV-STACK-002): mask state lives
-- on the Haskell stack and gates asynchronous delivery.  Synchronous
-- exceptions are always delivered; asynchronous ones are deferred
-- while masked (INV-RTS-002).
data MaskState
  = Unmasked
  | MaskedInterruptible
  | MaskedUninterruptible
  deriving (Eq, Show)

-- | The exception class carried by the wrapper payload: synchronous
-- Haskell exceptions versus asynchronous ones (@throwTo@, black-hole
-- update, stack overflow).
data ExnClass
  = ExnSync
  | ExnAsync
  deriving (Eq, Show)

-- | The RTS delivery decision for one raised exception.
data Delivery
  = DeliverNow
  | DeferUntilUnmask
  deriving (Eq, Show)

-- | Pair mask state with the exception class: synchronous delivery
-- always proceeds; asynchronous delivery proceeds only when
-- unmasked and is deferred otherwise.
deliveryDecision :: MaskState -> ExnClass -> Delivery
deliveryDecision _ ExnSync = DeliverNow
deliveryDecision Unmasked ExnAsync = DeliverNow
deliveryDecision MaskedInterruptible ExnAsync = DeferUntilUnmask
deliveryDecision MaskedUninterruptible ExnAsync = DeferUntilUnmask

-- | The RTS tag convention: tag 0 wraps synchronous exceptions,
-- tag 1 asynchronous ones.  Any other tag has no RTS routing, so
-- 'routeThrow' refuses it fail-closed instead of guessing a class
-- (which could deliver an asynchronous exception through a masked
-- region, or defer a synchronous one forever).
tagExnClass :: Word32 -> Either String ExnClass
tagExnClass 0 = Right ExnSync
tagExnClass 1 = Right ExnAsync
tagExnClass tag =
  exnErr ("throw tag outside RTS sync/async routing: " ++ show tag)

-- | Route one @throw@ of @tag@ under @mask@: sync delivery always
-- proceeds, async delivery follows 'deliveryDecision', and tags
-- outside the sync\/async pair are refused (See Note [Shadowed
-- catch routing]).
routeThrow :: MaskState -> Word32 -> Either String Delivery
routeThrow mask tag = fmap (deliveryDecision mask) (tagExnClass tag)

-- | Admit one @throw@ tag against the declared tag table: the tag
-- must name a declared payload signature (@tag < tagCount@).  A
-- malformed tag past the table names no signature, so the throw
-- would route a payload of unknown shape; it is refused fail-closed
-- here, at the dispatch layer, instead of at a downstream verifier
-- (See Note [Shadowed catch routing]).
checkThrowTag :: Word32 -> Word32 -> Either String ()
checkThrowTag tagCount tag
  | tag < tagCount = Right ()
  | otherwise = exnErr "throw tag index out of range"

-- | Encode one mask state: @0x00@ unmasked, @0x01@
-- masked-interruptible, @0x02@ masked-uninterruptible.
encodeMaskState :: MaskState -> [Word8]
encodeMaskState Unmasked = [0x00]
encodeMaskState MaskedInterruptible = [0x01]
encodeMaskState MaskedUninterruptible = [0x02]

-- | Decode one mask byte, refusing anything outside @0x00@-@0x02@.
decodeMaskStateAt :: ByteString -> Int -> Either String (MaskState, Int)
decodeMaskStateAt bs off = do
  byte <- atOff bs off
  case byte of
    0x00 -> Right (Unmasked, off + 1)
    0x01 -> Right (MaskedInterruptible, off + 1)
    0x02 -> Right (MaskedUninterruptible, off + 1)
    _ -> exnErr ("bad mask state byte " ++ show byte)

-- ---------------------------------------------------------------------------
-- throw / try_table
-- ---------------------------------------------------------------------------

-- | The @throw@ opcode.
throwOp :: Word8
throwOp = 0x08

-- | The @throw_ref@ opcode.
throwRefOp :: Word8
throwRefOp = 0x0A

-- | The @try_table@ opcode.
tryTableOp :: Word8
tryTableOp = 0x1F

-- | One @try_table@ catch clause: @catch@\/@catch_ref@ name a tag
-- and a target label, @catch_all@\/@catch_all_ref@ name only the
-- label.  The kind bytes are @0x00@ through @0x03@.
data CatchClause
  = CatchTag Word32 Word32
  | CatchRef Word32 Word32
  | CatchAll Word32
  | CatchAllRef Word32
  deriving (Eq, Show)

-- | The @try_table@ result annotation: empty (@0x40@), one value
-- immediate, or a signature type index.
data TryResult
  = TryNoResult
  | TryOne ExnVal
  | TrySig Word32
  deriving (Eq, Show)

-- | One @try_table@ header: the opcode plus blocktype plus catch
-- vector.  The protected body framing belongs to the owning
-- function-body writer; this slice pins the header immediates.
data TryTable = TryTable
  { ttResult :: TryResult
  , ttCatches :: [CatchClause]
  } deriving (Eq, Show)

-- | Encode a @throw tagidx@ instruction.
encodeThrow :: Word32 -> [Word8]
encodeThrow tagIdx = [throwOp] ++ L.encodeU32 tagIdx

-- | Decode a @throw@ instruction, refusing tag indices past the tag
-- count.
decodeThrowAt :: Word32 -> ByteString -> Int -> Either String (Word32, Int)
decodeThrowAt tagCount bs off = do
  byte <- atOff bs off
  if byte /= throwOp
    then exnErr ("want throw opcode 0x08, got " ++ show byte)
    else do
      (tagIdx, next) <- readU32At bs (off + 1)
      checkThrowTag tagCount tagIdx
      Right (tagIdx, next)

-- | Encode a @throw_ref@ instruction (the @exnref@ operand stays on
-- the stack, so there is no immediate).
encodeThrowRef :: [Word8]
encodeThrowRef = [throwRefOp]

-- | Decode a @throw_ref@ instruction, refusing any other opcode.
decodeThrowRefAt :: ByteString -> Int -> Either String Int
decodeThrowRefAt bs off = do
  byte <- atOff bs off
  if byte /= throwRefOp
    then exnErr ("want throw_ref opcode 0x0A, got " ++ show byte)
    else Right (off + 1)

-- | Encode one catch clause.
encodeCatchClause :: CatchClause -> [Word8]
encodeCatchClause (CatchTag tag label) =
  [0x00] ++ L.encodeU32 tag ++ L.encodeU32 label
encodeCatchClause (CatchRef tag label) =
  [0x01] ++ L.encodeU32 tag ++ L.encodeU32 label
encodeCatchClause (CatchAll label) = [0x02] ++ L.encodeU32 label
encodeCatchClause (CatchAllRef label) = [0x03] ++ L.encodeU32 label

-- | Decode one catch clause, refusing unknown kind bytes, tag
-- indices past the tag count, and labels past the label bound.
decodeCatchClauseAt
  :: Word32 -> Word32 -> ByteString -> Int
  -> Either String (CatchClause, Int)
decodeCatchClauseAt tagCount labelBound bs off = do
  kind <- atOff bs off
  case kind of
    0x00 -> decodeTagged CatchTag
    0x01 -> decodeTagged CatchRef
    0x02 -> decodeBare CatchAll
    0x03 -> decodeBare CatchAllRef
    _ -> exnErr ("bad catch kind byte " ++ show kind)
  where
    decodeTagged mk = do
      (tag, afterTag) <- readU32At bs (off + 1)
      (label, next) <- readU32At bs afterTag
      if tag >= tagCount
        then exnErr "catch tag index out of range"
        else if label >= labelBound
          then exnErr "catch label out of range"
          else Right (mk tag label, next)
    decodeBare mk = do
      (label, next) <- readU32At bs (off + 1)
      if label >= labelBound
        then exnErr "catch label out of range"
        else Right (mk label, next)

-- | Encode a @try_table@ result annotation: @0x40@ empty, one value
-- immediate, or a signature index as @s33@.
encodeTryResult :: TryResult -> [Word8]
encodeTryResult TryNoResult = [0x40]
encodeTryResult (TryOne val) = encodeExnVal val
encodeTryResult (TrySig tidx) = L.encodeS33 (toInteger tidx)

-- | Decode a @try_table@ result annotation, refusing signature
-- indices past the type count.
decodeTryResultAt
  :: Word32 -> ByteString -> Int -> Either String (TryResult, Int)
decodeTryResultAt typeCount bs off = do
  byte <- atOff bs off
  if byte == 0x40
    then Right (TryNoResult, off + 1)
    else if byte == 0x7F || byte == 0x7E || byte == 0x7C
            || byte == 0x63 || byte == 0x64 || isAbsHeapByte byte
      then do
        (val, next) <- decodeExnValAt typeCount bs off
        Right (TryOne val, next)
      else do
        (tidx, next) <- readS33At bs off
        if tidx < typeCount
          then Right (TrySig tidx, next)
          else exnErr "try_table signature index out of range"

-- | Encode a @try_table@ header: opcode, result annotation, then the
-- catch vector.
encodeTryTable :: TryTable -> [Word8]
encodeTryTable tt =
  [tryTableOp]
    ++ encodeTryResult (ttResult tt)
    ++ L.encodeU32 (fromIntegral (length (ttCatches tt)))
    ++ concatMap encodeCatchClause (ttCatches tt)

-- | Decode a @try_table@ header, refusing a wrong opcode,
-- out-of-range signature, tag, or label indices, an empty catch
-- vector, and shadowed routing.
decodeTryTableAt
  :: Word32 -> Word32 -> Word32 -> ByteString -> Int
  -> Either String (TryTable, Int)
decodeTryTableAt typeCount tagCount labelBound bs off = do
  byte <- atOff bs off
  if byte /= tryTableOp
    then exnErr ("want try_table opcode 0x1F, got " ++ show byte)
    else do
      (res, afterRes) <- decodeTryResultAt typeCount bs (off + 1)
      (count, afterCount) <- readU32At bs afterRes
      (catches, next) <- decodeCatchesAt afterCount count
      requireLive catches
      checkRouteOrder catches
      Right (TryTable res catches, next)
  where
    -- | Refuse a decoded header with no catch clauses, exactly like
    -- 'checkTryTable': the wire shape installs no handler, so the
    -- lowering that emitted it is unbalanced
    -- (See Note [Unbalanced catch tables]).
    requireLive :: [CatchClause] -> Either String ()
    requireLive catches =
      if null catches
        then exnErr "unbalanced try_table: no catch clauses"
        else Right ()
    decodeCatchesAt pos 0 = Right ([], pos)
    decodeCatchesAt pos n = do
      (clause, mid) <- decodeCatchClauseAt tagCount labelBound bs pos
      (rest, final) <- decodeCatchesAt mid (n - 1)
      Right (clause : rest, final)

-- Note [Unbalanced catch tables]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A @try_table@ header with no catch clauses installs no handler:
-- unwinding reaches it with no live arm to fire, so the @catch#@
-- lowering that emitted it is unbalanced.  'checkTryTable' hence
-- refuses an empty catch vector fail-closed before admitting any
-- arm.  See Note [Unbalanced catch tables].

-- | The tag one clause routes on, if any: tagged clauses carry
-- their tag, catch-all clauses route every tag and carry none.
clauseTag :: CatchClause -> Maybe Word32
clauseTag (CatchTag tag _) = Just tag
clauseTag (CatchRef tag _) = Just tag
clauseTag (CatchAll _) = Nothing
clauseTag (CatchAllRef _) = Nothing

-- Note [Shadowed catch routing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @try_table@ clauses fire in order, first match wins.  An arm
-- after a @catch_all@\/@catch_all_ref@ can therefore never fire,
-- and a second arm naming an already-routed tag (in either
-- payload form, at any label) is dead for the same reason: the
-- first arm takes every exception of that tag.  Admitting either
-- shape silently drops the later @catch#@ handler, so the
-- exception escapes its protected region with no Haskell frame on
-- the explicit stack to run -- the host sees a bare @throw@.
-- 'checkRouteOrder' refuses both shapes fail-closed, from
-- 'checkTryTable' and from 'decodeTryTableAt', so no admitted or
-- decoded header carries a dead arm.  'coalesceCatches' remains
-- the repair pass for exact duplicates and dead tails; a
-- same-tag arm in the other payload form is ambiguous (which
-- label is correct?) and stays a refusal rather than a guess.
-- See Note [Shadowed catch routing].

-- | Refuse shadowed catch routing: any arm after a catch-all, and
-- any second arm for an already-routed tag (See Note [Shadowed
-- catch routing]).
checkRouteOrder :: [CatchClause] -> Either String ()
checkRouteOrder = go Set.empty False
  where
    go _ _ [] = Right ()
    go _ True (_ : _) = exnErr "shadowed catch arm after catch_all"
    go seen False (clause : rest) = case clauseTag clause of
      Just tag
        | Set.member tag seen ->
            exnErr ("duplicate catch tag routing: " ++ show tag)
        | otherwise -> go (Set.insert tag seen) False rest
      Nothing -> go seen True rest

-- | Validate a 'TryTable' against ambient bounds without decoding:
-- the catch vector is non-empty (See Note [Unbalanced catch
-- tables]), every signature index lands in the type table, every
-- catch tag lands in the tag table, and every label lands in the
-- label bound.
checkTryTable :: Word32 -> Word32 -> Word32 -> TryTable -> Either String ()
checkTryTable typeCount tagCount labelBound tt = do
  requireLive tt
  checkRouteOrder (ttCatches tt)
  case ttResult tt of
    TryNoResult -> Right ()
    TryOne _ -> Right ()
    TrySig tidx
      | tidx < typeCount -> Right ()
      | otherwise -> exnErr "try_table signature index out of range"
  mapM_ checkCatch (ttCatches tt)
  where
    requireLive :: TryTable -> Either String ()
    requireLive tab =
      if null (ttCatches tab)
        then exnErr "unbalanced try_table: no catch clauses"
        else Right ()
    checkCatch clause = case clause of
      CatchTag tag label -> checkPair tag label
      CatchRef tag label -> checkPair tag label
      CatchAll label -> checkLabel label
      CatchAllRef label -> checkLabel label
    checkPair tag label = do
      if tag >= tagCount
        then exnErr "catch tag index out of range"
        else checkLabel label
    checkLabel label
      | label < labelBound = Right ()
      | otherwise = exnErr "catch label out of range"

-- ---------------------------------------------------------------------------
-- ref.test / ref.cast / br_on_cast / br_on_cast_fail
-- ---------------------------------------------------------------------------

-- | Encode @ref.test@ (nullable heap) or @ref.test_null@
-- (non-nullable heap): sub-opcodes @0x15@ and @0x14@ under the
-- @0xFB@ GC prefix.
encodeRefTest :: ExnRef -> [Word8]
encodeRefTest (ExnRef nullable heap) =
  [0xFB, if nullable then 0x15 else 0x14] ++ encodeExnHeap heap

-- | Decode @ref.test@\/@ref.test_null@, returning the tested
-- reference.  Concrete indices must land in the type table.
decodeRefTestAt
  :: Word32 -> ByteString -> Int -> Either String (ExnRef, Int)
decodeRefTestAt typeCount bs off = do
  prefix <- atOff bs off
  sub <- atOff bs (off + 1)
  if prefix /= 0xFB
    then exnErr ("want GC prefix 0xFB, got " ++ show prefix)
    else case sub of
      0x14 -> decodeNonNull
      0x15 -> decodeNullable
      _ -> exnErr ("want ref.test sub-opcode, got " ++ show sub)
  where
    decodeNonNull = do
      (heap, next) <- decodeExnHeapAt typeCount bs (off + 2)
      Right (ExnRef False heap, next)
    decodeNullable = do
      (heap, next) <- decodeExnHeapAt typeCount bs (off + 2)
      Right (ExnRef True heap, next)

-- | Encode @ref.cast@ (nullable heap) or @ref.cast_null@
-- (non-nullable heap): sub-opcodes @0x17@ and @0x16@ under @0xFB@.
encodeRefCast :: ExnRef -> [Word8]
encodeRefCast (ExnRef nullable heap) =
  [0xFB, if nullable then 0x17 else 0x16] ++ encodeExnHeap heap

-- | Decode @ref.cast@\/@ref.cast_null@, returning the target
-- reference.  Concrete indices must land in the type table.
decodeRefCastAt
  :: Word32 -> ByteString -> Int -> Either String (ExnRef, Int)
decodeRefCastAt typeCount bs off = do
  prefix <- atOff bs off
  sub <- atOff bs (off + 1)
  if prefix /= 0xFB
    then exnErr ("want GC prefix 0xFB, got " ++ show prefix)
    else case sub of
      0x16 -> decodeNonNull
      0x17 -> decodeNullable
      _ -> exnErr ("want ref.cast sub-opcode, got " ++ show sub)
  where
    decodeNonNull = do
      (heap, next) <- decodeExnHeapAt typeCount bs (off + 2)
      Right (ExnRef False heap, next)
    decodeNullable = do
      (heap, next) <- decodeExnHeapAt typeCount bs (off + 2)
      Right (ExnRef True heap, next)

-- | Encode @br_on_cast@: @0xFB 0x18@, a flags byte (bit 0 =
-- nullability of the source heap, bit 1 = nullability of the target
-- heap), the target label, then both heap immediates.  Mirrors the
-- core writer byte-for-byte.
encodeBrOnCast :: Word32 -> ExnRef -> ExnRef -> [Word8]
encodeBrOnCast label from to =
  [0xFB, 0x18, castFlags from to]
    ++ L.encodeU32 label
    ++ encodeExnHeap (erHeap from)
    ++ encodeExnHeap (erHeap to)

-- | Encode @br_on_cast_fail@: the same shape under sub-opcode
-- @0x19@.
encodeBrOnCastFail :: Word32 -> ExnRef -> ExnRef -> [Word8]
encodeBrOnCastFail label from to =
  [0xFB, 0x19, castFlags from to]
    ++ L.encodeU32 label
    ++ encodeExnHeap (erHeap from)
    ++ encodeExnHeap (erHeap to)

-- | The @br_on_cast@ flags byte from the nullability of both ends.
castFlags :: ExnRef -> ExnRef -> Word8
castFlags from to = fromBit164 + toBit2
  where
    fromBit164 = if erNullable from then 0x01 else 0x00
    toBit2 = if erNullable to then 0x02 else 0x00

-- | Decode @br_on_cast@\/@br_on_cast_fail@, returning the target
-- label, both ends, and whether the fail variant was used.  Refuses
-- flags past @0x03@, labels past the label bound, and concrete
-- indices past the type count.
decodeBrOnCastAt
  :: Word32
  -> Word32
  -> ByteString
  -> Int
  -> Either String (Word32, ExnRef, ExnRef, Bool, Int)
decodeBrOnCastAt typeCount labelBound bs off = do
  prefix <- atOff bs off
  sub <- atOff bs (off + 1)
  if prefix /= 0xFB
    then exnErr ("want GC prefix 0xFB, got " ++ show prefix)
    else case sub of
      0x18 -> decodeAfter False
      0x19 -> decodeAfter True
      _ -> exnErr ("want br_on_cast sub-opcode, got " ++ show sub)
  where
    decodeAfter isFail = do
      flags <- atOff bs (off + 2)
      (label, afterLabel) <- readU32At bs (off + 3)
      (heap1, afterHeap1) <- decodeExnHeapAt typeCount bs afterLabel
      (heap2, next) <- decodeExnHeapAt typeCount bs afterHeap1
      if flags > 0x03
        then exnErr "invalid br_on_cast flags"
        else if label >= labelBound
          then exnErr "br_on_cast label out of range"
          else Right
            ( label
            , ExnRef (flags `mod` 2 == 1) heap1
            , ExnRef (flags >= 0x02) heap2
            , isFail
            , next
            )

-- ---------------------------------------------------------------------------
-- Closure-subtype cast dispatch
-- ---------------------------------------------------------------------------

-- | One dispatch arm: branch to the label when the scrutinee casts
-- cleanly to the concrete closure subtype.
data CastArm = CastArm
  { armType :: Word32
  , armLabel :: Word32
  } deriving (Eq, Show)

-- | An ordered closure-subtype dispatch: the scrutinee concrete
-- type, one 'CastArm' per subtype tag, and the fallthrough label.
-- Each arm assumes the scrutinee is re-pushed by the owning body
-- writer (e.g. via @local.tee@); this slice pins the
-- test\/branch immediates only.
data CastDispatch = CastDispatch
  { cdScrutinee :: Word32
  , cdArms :: [CastArm]
  , cdFallthrough :: Word32
  } deriving (Eq, Show)

-- | Encode one dispatch arm as canonical non-null @br_on_cast@ over
-- concrete indices: @0xFB 0x18 0x00 label s33(scrut) s33(arm)@.
encodeCastArm :: Word32 -> CastArm -> [Word8]
encodeCastArm scrut arm =
  encodeBrOnCast
    (armLabel arm)
    (ExnRef False (EH_Var scrut))
    (ExnRef False (EH_Var (armType arm)))

-- | Decode one dispatch arm, requiring the canonical non-null
-- concrete @br_on_cast@ shape and in-range indices and labels.
decodeCastArmAt
  :: Word32
  -> Word32
  -> ByteString
  -> Int
  -> Either String (Word32, CastArm, Int)
decodeCastArmAt typeCount labelBound bs off = do
  (label, from, to, isFail, next) <-
    decodeBrOnCastAt typeCount labelBound bs off
  if isFail
    then exnErr "dispatch arm must use br_on_cast, not fail"
    else case (erNullable from, erHeap from, erNullable to, erHeap to) of
      (False, EH_Var scrut, False, EH_Var arm) ->
        Right (scrut, CastArm arm label, next)
      _ -> exnErr "dispatch arm must cast concrete to concrete"

-- | Encode a full dispatch: one @br_on_cast@ per arm in order, then
-- a plain @br fallthrough@ (@0x0C@).
encodeCastDispatch :: CastDispatch -> [Word8]
encodeCastDispatch disp =
  concatMap (encodeCastArm (cdScrutinee disp)) (cdArms disp)
    ++ [0x0C]
    ++ L.encodeU32 (cdFallthrough disp)

-- | Validate a 'CastDispatch' against ambient bounds: the dispatch
-- carries at least one arm (See Note [Unbalanced catch tables]), the
-- scrutinee and every arm type land in the type table, every arm
-- label and the fallthrough land in the label bound, every arm
-- agrees on the scrutinee shape the encoding assumes, and no arm
-- type repeats: a second @br_on_cast@ arm for a type an earlier arm
-- already tests can never fire, so its handler is dead exactly like
-- a second catch arm for an already-routed tag
-- (See Note [Shadowed catch routing]).
checkCastDispatch :: Word32 -> Word32 -> CastDispatch -> Either String ()
checkCastDispatch typeCount labelBound disp = do
  requireLive disp
  checkDistinctArms disp
  if cdScrutinee disp >= typeCount
    then exnErr "dispatch scrutinee out of range"
    else if cdFallthrough disp >= labelBound
      then exnErr "dispatch fallthrough out of range"
      else mapM_ checkArm (cdArms disp)
  where
    -- | Refuse an arm-less dispatch: a dispatch with no arms tests
    -- nothing, so the lowering that emitted it installed no live arm
    -- to fire (See Note [Unbalanced catch tables]).
    requireLive :: CastDispatch -> Either String ()
    requireLive dispatch =
      if null (cdArms dispatch)
        then exnErr "unbalanced cast dispatch: no arms"
        else Right ()
    -- | Refuse a second arm for an already-tested arm type: the
    -- first @br_on_cast@ for that type always takes the branch when
    -- the scrutinee matches, so the later arm is dead
    -- (See Note [Shadowed catch routing]).
    checkDistinctArms :: CastDispatch -> Either String ()
    checkDistinctArms dispatch = go Set.empty (cdArms dispatch)
      where
        go :: Set.Set Word32 -> [CastArm] -> Either String ()
        go _ [] = Right ()
        go seen (arm : rest)
          | Set.member (armType arm) seen =
              exnErr ("duplicate dispatch arm type: " ++ show (armType arm))
          | otherwise = go (Set.insert (armType arm) seen) rest
    checkArm arm = do
      if armType arm >= typeCount
        then exnErr "dispatch arm type out of range"
        else if armLabel arm >= labelBound
          then exnErr "dispatch arm label out of range"
          else Right ()

-- Note [B3 catch coalescing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- A @try_table@ catch vector admits two general dead arms.  First, an
-- exact-duplicate arm repeats a test the table already performs, so
-- only the first occurrence can ever fire.  Second, every arm after
-- the first @catch_all@\/@catch_all_ref@ is unreachable: the
-- catch-all fires for any exception the earlier arms declined.
-- 'coalesceCatches' drops both dead shapes -- duplicate arms and the
-- whole tail past the first catch-all -- keeping the surviving arms
-- in order.  The result re-admits under 'checkTryTable' whenever the
-- input did (it only removes arms), is idempotent, and never
-- reorders live dispatch
-- (See Note [Multi-byte section lengths in exn probes] for the
-- unrelated section-framing rule).
--
-- | Coalesce one @try_table@ catch vector: drop exact-duplicate arms
-- and the unreachable tail past the first catch-all, keeping live
-- arms in order (See Note [B3 catch coalescing]).
coalesceCatches :: [CatchClause] -> [CatchClause]
coalesceCatches clauses = go [] clauses
  where
    go :: [CatchClause] -> [CatchClause] -> [CatchClause]
    go _ [] = []
    go seen (clause : rest)
      | clause `elem` seen = go seen rest
      | isCatchAll clause = [clause]
      | otherwise = clause : go (clause : seen) rest
    isCatchAll :: CatchClause -> Bool
    isCatchAll (CatchAll _) = True
    isCatchAll (CatchAllRef _) = True
    isCatchAll _ = False

-- Note [B3 dispatch arm canonicalization]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Two general, workload-blind canonicalizations over the dispatch
-- immediates (See Note [B3 catch coalescing] for the Tier-6
-- duplicate-arm and dead-tail halves this slice extends):
--
-- * 'canonCastArms' drops exact-duplicate 'CastArm' entries (only
--   the first occurrence can ever fire) and trivial arms whose
--   label is the dispatch fallthrough (branching to the
--   fallthrough is a no-op: the fallthrough runs either way),
--   keeping the surviving arms in order.  Arms that differ in
--   type, label, or nullability are all kept: closure subtypes are
--   disjoint, but the encoding never assumes which exotic payload
--   a later arm guards;
-- * 'canonTryTable' reapplies 'coalesceCatches' to a whole
--   'TryTable', so a header built by any lowering pass carries no
--   duplicate arms and no unreachable tail past the first
--   catch-all.
--
-- Both are total and idempotent, name no workload shape, and only
-- remove arms: every survivor re-admits under 'checkTryTable' and
-- 'checkCastDispatch' whenever the input did, and Haskell
-- exception-frame semantics are unchanged (the first live arm
-- still fires first).

-- | True for a dispatch arm that branches to the dispatch
-- fallthrough: the arm tests a case the fallthrough handles
-- anyway, so the arm is a trivial no-op.
-- (See Note [B3 dispatch arm canonicalization]).
isTrivialArm :: CastArm -> Word32 -> Bool
isTrivialArm arm fallthrough = armLabel arm == fallthrough

-- | Canonicalize one dispatch arm vector: drop exact-duplicate arms
-- and trivial branch-to-fallthrough arms, keeping the surviving
-- arms in order.
-- (See Note [B3 dispatch arm canonicalization]).
canonCastArms :: [CastArm] -> Word32 -> [CastArm]
canonCastArms arms fallthrough = go [] arms
  where
    go :: [CastArm] -> [CastArm] -> [CastArm]
    go _ [] = []
    go seen (arm : rest)
      | isTrivialArm arm fallthrough = go seen rest
      | arm `elem` seen = go seen rest
      | otherwise = arm : go (arm : seen) rest

-- | Canonicalize one closure-subtype dispatch: drop duplicate and
-- trivial arms, keeping the fallthrough.
-- (See Note [B3 dispatch arm canonicalization]).
canonCastDispatch :: CastDispatch -> CastDispatch
canonCastDispatch disp =
  disp { cdArms = canonCastArms (cdArms disp) (cdFallthrough disp) }

-- | Canonicalize one @try_table@ header: coalesce duplicate arms
-- and the unreachable tail past the first catch-all.
-- (See Note [B3 dispatch arm canonicalization]).
canonTryTable :: TryTable -> TryTable
canonTryTable tab = tab { ttCatches = coalesceCatches (ttCatches tab) }

-- Note [B11 linear dispatch canonicalization]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'coalesceCatches' and 'canonCastArms' thread a growing @seen@
-- list and test membership with 'elem': each arm re-scans every
-- earlier arm, so canonicalization is quadratic in the arm count.
-- The B11 twins keep every output (surviving arms in order, the
-- first catch-all still terminating the vector) byte-identical
-- while running in one linear pass each: the @seen@ set carries
-- canonical keys -- 'encodeCatchClause' for catch arms (whose
-- kind-prefixed canonical form is injective, so key equality
-- coincides with arm equality) and the @(type, label)@ pair for
-- cast arms -- with catch-all termination checked before the
-- duplicate test exactly as the reference does
-- (See Note [B11 linear dispatch canonicalization]).

-- | Coalesce one @try_table@ catch vector in one linear pass: drop
-- exact-duplicate arms and the unreachable tail past the first
-- catch-all, keeping live arms in order.  Output is identical to
-- 'coalesceCatches'
-- (See Note [B11 linear dispatch canonicalization]).
coalesceCatchesB11 :: [CatchClause] -> [CatchClause]
coalesceCatchesB11 clauses = reverse (go Set.empty [] clauses)
  where
    go :: Set.Set [Word8] -> [CatchClause] -> [CatchClause] -> [CatchClause]
    go _ kept [] = kept
    go seen kept (clause : rest)
      | Set.member (encodeCatchClause clause) seen = go seen kept rest
      | isCatchAll clause = clause : kept
      | otherwise = go (Set.insert (encodeCatchClause clause) seen) (clause : kept) rest
    isCatchAll :: CatchClause -> Bool
    isCatchAll (CatchAll _) = True
    isCatchAll (CatchAllRef _) = True
    isCatchAll _ = False

-- | Canonicalize one dispatch arm vector in one linear pass: drop
-- exact-duplicate arms and trivial branch-to-fallthrough arms,
-- keeping the surviving arms in order.  Output is identical to
-- 'canonCastArms'
-- (See Note [B11 linear dispatch canonicalization]).
canonCastArmsB11 :: [CastArm] -> Word32 -> [CastArm]
canonCastArmsB11 arms fallthrough = reverse (go Set.empty [] arms)
  where
    go
      :: Set.Set (Word32, Word32) -> [CastArm] -> [CastArm] -> [CastArm]
    go _ kept [] = kept
    go seen kept (arm : rest)
      | isTrivialArm arm fallthrough = go seen kept rest
      | Set.member (armType arm, armLabel arm) seen = go seen kept rest
      | otherwise =
          go (Set.insert (armType arm, armLabel arm) seen) (arm : kept) rest

-- | Canonicalize one closure-subtype dispatch in one linear pass:
-- drop duplicate and trivial arms, keeping the fallthrough.
-- Output is identical to 'canonCastDispatch'
-- (See Note [B11 linear dispatch canonicalization]).
canonCastDispatchB11 :: CastDispatch -> CastDispatch
canonCastDispatchB11 disp =
  disp { cdArms = canonCastArmsB11 (cdArms disp) (cdFallthrough disp) }

-- | Canonicalize one @try_table@ header in one linear pass:
-- coalesce duplicate arms and the unreachable tail past the first
-- catch-all.  Output is identical to 'canonTryTable'
-- (See Note [B11 linear dispatch canonicalization]).
canonTryTableB11 :: TryTable -> TryTable
canonTryTableB11 tab = tab { ttCatches = coalesceCatchesB11 (ttCatches tab) }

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

-- | Coalesce one @try_table@ catch vector in one indexed pass:
-- output is identical to 'coalesceCatches' and
-- 'coalesceCatchesB11' (See Note [B3 WasmGC Host FFI Perf]).
coalesceCatchesB3 :: [CatchClause] -> [CatchClause]
coalesceCatchesB3 = coalesceCatchesB11

-- | Canonicalize one dispatch arm vector in one indexed pass:
-- output is identical to 'canonCastArms' and 'canonCastArmsB11'
-- (See Note [B3 WasmGC Host FFI Perf]).
canonCastArmsB3 :: [CastArm] -> Word32 -> [CastArm]
canonCastArmsB3 = canonCastArmsB11

-- | Canonicalize one @try_table@ header in one indexed pass:
-- output is identical to 'canonTryTable' and 'canonTryTableB11'
-- (See Note [B3 WasmGC Host FFI Perf]).
canonTryTableB3 :: TryTable -> TryTable
canonTryTableB3 tab = tab { ttCatches = coalesceCatchesB3 (ttCatches tab) }

-- ---------------------------------------------------------------------------
-- External-validation probe module
-- ---------------------------------------------------------------------------

-- Note [Multi-byte section lengths in exn probes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Section framing is @id + u32 length + payload@: the length LEB
-- occupies one byte only while the payload stays below 128 bytes.
-- The tag payload grows two bytes per tag, so 64 or more tags push
-- the section length into its multi-byte form and stripping a fixed
-- two-byte prefix off the encoded section leaves a stray length byte
-- inside the re-emitted section (the module then fails 'decodeTagSection'
-- with a bogus attribute).  The probe hence rebuilds the tag payload
-- from the tag vector directly and frames it with 'L.encodeU32',
-- matching 'encodeTagSection' byte-for-byte on the shared shapes.
-- See Note [Multi-byte section lengths in exn probes].
--
-- | Assemble a minimal module for external validators
-- (@wasm-tools validate@, @wasmtime compile@): magic, version, the
-- type section for the ambient signatures, then the tag section.
-- The tags must point into the signature list; anything else is
-- refused before any byte is emitted.
-- (See Note [Multi-byte section lengths in exn probes].)
assembleExnProbe :: [FuncType] -> [ExnTag] -> Either String ByteString
assembleExnProbe sigs tags = do
  mapM_ checkTag tags
  Right (BS.pack bytes)
  where
    typeCount = fromIntegral (length sigs) :: Word32
    checkTag tag
      | tagTypeIdx tag < typeCount = Right ()
      | otherwise = exnErr "probe tag type index out of range"
    typePayload =
      L.encodeU32 typeCount ++ concatMap encodeFuncType sigs
    tagSectionPayload =
      L.encodeU32 (fromIntegral (length tags)) ++ concatMap encodeExnTag tags
    bytes =
      [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]
        ++ [0x01]
        ++ L.encodeU32 (fromIntegral (length typePayload))
        ++ typePayload
        ++ [tagSectionId]
        ++ L.encodeU32 (fromIntegral (length tagSectionPayload))
        ++ tagSectionPayload

-- Note [Canonical exception dispatch admission (W290)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkCastDispatch' validates a dispatch against counts only: a
-- widening arm (scrutinee a leaf, arm naming its header supertype)
-- or an arm naming a function type passes, yet the emitted
-- @br_on_cast@ can never narrow to that arm, so its handler is
-- dead.  'routeThrow' classifies a tag without ever checking the
-- tag table: an asynchronous tag past the declared count routes
-- 'DeliverNow' for a payload signature nobody declared.  And
-- 'checkTryTable' ignores a @TryOne@ result naming @noexn@, an
-- uninhabited result type no protected body can produce.
-- 'checkCanonicalExnDispatchW290' closes all three descriptor
-- gaps in one fused admission pass over the flattened type table,
-- the tag table, and the mask state (See Note [Shadowed catch
-- routing] for the route-order half this pass builds on).

-- | Look a flattened subtype up by index, total on out-of-range
-- indices (See Note [Canonical exception dispatch admission
-- (W290)]).
lookupSubExnW290 :: [SubType] -> Word32 -> Maybe SubType
lookupSubExnW290 flat idx =
  case drop (fromIntegral idx) flat of
    (sub : _) -> Just sub
    [] -> Nothing

-- | The transitive declared-supertype closure of one index over a
-- flattened table, including the index itself (See Note
-- [Canonical exception dispatch admission (W290)]).
supersClosureW290 :: [SubType] -> Word32 -> Set.Set Word32
supersClosureW290 flat start = go (Set.singleton start) [start]
  where
    go :: Set.Set Word32 -> [Word32] -> Set.Set Word32
    go seen [] = seen
    go seen (idx : rest) =
      let fresh =
            [ s
            | s <- supersOf idx
            , not (Set.member s seen)
            ]
          seen' = foldl (flip Set.insert) seen fresh
      in go seen' (rest ++ fresh)
    supersOf :: Word32 -> [Word32]
    supersOf idx =
      case lookupSubExnW290 flat idx of
        Nothing -> []
        Just sub -> stSupers sub

-- | True when the first index narrows the second over a flattened
-- table: equal indices, or the second in the first index's
-- transitive superset closure (See Note [Canonical exception
-- dispatch admission (W290)]).
isSubExnW290 :: [SubType] -> Word32 -> Word32 -> Bool
isSubExnW290 flat sub sup =
  sub == sup || Set.member sup (supersClosureW290 flat sub)

-- | Admit one closure-subtype dispatch against the flattened
-- type table: the scrutinee and every arm type must resolve to
-- struct types, and every arm type must narrow the scrutinee.
-- A widening arm, a function/array arm, or a dangling index is
-- refused fail-closed (See Note [Canonical exception dispatch
-- admission (W290)]).
checkCastDispatchSubtype :: [SubType] -> CastDispatch -> Either String ()
checkCastDispatchSubtype flat disp = do
  _ <- requireStruct (cdScrutinee disp) "dispatch scrutinee"
  mapM_ checkArm (cdArms disp)
  where
    requireStruct :: Word32 -> String -> Either String ()
    requireStruct idx what =
      case lookupSubExnW290 flat idx of
        Nothing ->
          exnErr (what ++ " type index out of range: " ++ show idx)
        Just sub ->
          case stComp sub of
            CT_Struct _ -> Right ()
            CT_Array _ ->
              exnErr (what ++ " is not a struct type: " ++ show idx)
            CT_Func _ ->
              exnErr (what ++ " is not a struct type: " ++ show idx)
    checkArm :: CastArm -> Either String ()
    checkArm arm = do
      _ <- requireStruct (armType arm) "dispatch arm type"
      if isSubExnW290 flat (armType arm) (cdScrutinee disp)
        then Right ()
        else
          exnErr
            ( "dispatch arm type not below scrutinee: "
                ++ show (armType arm)
                ++ " is not below "
                ++ show (cdScrutinee disp)
            )

-- | Route one @throw@ only through a declared tag: the tag must
-- land inside the tag table ('checkThrowTag') and carry an RTS
-- sync\\/async class ('routeThrow'), so an undeclared asynchronous
-- tag can never masquerade as deliverable (See Note [Canonical
-- exception dispatch admission (W290)]).
checkThrowRouteW290
  :: Word32 -> MaskState -> Word32 -> Either String Delivery
checkThrowRouteW290 tagCount mask tag = do
  checkThrowTag tagCount tag
  routeThrow mask tag

-- | Admit one exception-dispatch bundle under the canonical
-- lowering: a well-formed @try_table@ ('checkTryTable') whose
-- result annotation is inhabited, a count-valid cast dispatch
-- ('checkCastDispatch') whose arms genuinely narrow the
-- scrutinee ('checkCastDispatchSubtype'), and a throw of the
-- given tag that is declared and routable under the mask.  Any
-- violation fails closed with the @exn-dispatch:@ prefix
-- (See Note [Canonical exception dispatch admission (W290)]).
checkCanonicalExnDispatchW290
  :: Word32
  -> Word32
  -> Word32
  -> [SubType]
  -> MaskState
  -> Word32
  -> TryTable
  -> CastDispatch
  -> Either String ()
checkCanonicalExnDispatchW290
  typeCount tagCount labelBound flat mask tag tt disp = do
    checkTryTable typeCount tagCount labelBound tt
    checkResult (ttResult tt)
    checkCastDispatch typeCount labelBound disp
    checkCastDispatchSubtype flat disp
    _ <- checkThrowRouteW290 tagCount mask tag
    Right ()
  where
    checkResult :: TryResult -> Either String ()
    checkResult (TryOne (EV_Ref (ExnRef _ EH_NoExn))) =
      exnErr "try_table result type noexn is uninhabited"
    checkResult _ = Right ()

-- Note [Canonical exception dispatch admission (W291)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The W290 fused pass still admitted three dispatch shapes.
-- First, arm-vs-arm shadowing: 'checkCastDispatch' refuses an
-- exact duplicate arm type and 'checkCastDispatchSubtype' proves
-- every arm below the scrutinee, but a general arm placed before
-- a narrower arm (header first, leaf second) always fires first,
-- so the leaf handler is dead; an arm naming the scrutinee type
-- itself always fires and makes the fallthrough dead.  Second,
-- the @try_table@ result annotation was only count-checked: a
-- @TrySig@ naming a struct type or a signature with parameters
-- (never a legal block type) and a @TryOne@ concrete reference
-- past the type table both passed.  Third, a catch arm could name
-- a declared tag outside the RTS sync\\/async pair, which
-- 'routeThrow' refuses to classify, so its handler could never be
-- reached by a routable throw.  'checkCanonicalExnDispatchW291'
-- closes all three gaps over the W290 verdicts
-- (See Note [Canonical exception dispatch admission (W290)]).

-- | Refuse shadowed dispatch arms: no arm may name the scrutinee
-- type itself (it always fires, shadowing the fallthrough), and
-- no later arm may name a type at or below an earlier arm's type
-- (the earlier @br_on_cast@ always takes those values first, so
-- the later handler is dead).  Specific-before-general arm order
-- (a leaf arm before its supertype arm) is admitted: the leaf
-- test fires first and the general arm still receives every
-- remaining value (See Note [Canonical exception dispatch
-- admission (W291)]).
checkArmShadowingW291 :: [SubType] -> CastDispatch -> Either String ()
checkArmShadowingW291 flat disp = do
  mapM_ checkScrutineeArm (cdArms disp)
  checkOrder [] (cdArms disp)
  where
    checkScrutineeArm :: CastArm -> Either String ()
    checkScrutineeArm arm
      | armType arm == cdScrutinee disp =
          exnErr
            ( "dispatch arm names the scrutinee type itself: "
                ++ show (armType arm)
                ++ " always fires and shadows the fallthrough"
            )
      | otherwise = Right ()
    checkOrder :: [CastArm] -> [CastArm] -> Either String ()
    checkOrder _ [] = Right ()
    checkOrder earlier (arm : rest) = do
      mapM_ (checkShadowed arm) earlier
      checkOrder (arm : earlier) rest
    checkShadowed :: CastArm -> CastArm -> Either String ()
    checkShadowed later earlierArm
      | isSubExnW290 flat (armType later) (armType earlierArm) =
          exnErr
            ( "shadowed dispatch arm type "
                ++ show (armType later)
                ++ " is at or below earlier arm type "
                ++ show (armType earlierArm)
            )
      | otherwise = Right ()

-- | Admit one @try_table@ result annotation against the flattened
-- type table: a @TrySig@ must resolve to a function signature
-- with empty parameters (a block type never consumes operands),
-- and a @TryOne@ concrete heap reference must land inside the
-- table.  Abstract and numeric results need no table lookup
-- (See Note [Canonical exception dispatch admission (W291)]).
checkTryResultShapeW291 :: [SubType] -> TryTable -> Either String ()
checkTryResultShapeW291 flat tt =
  case ttResult tt of
    TryNoResult -> Right ()
    TryOne val -> checkVal val
    TrySig idx -> checkSig idx
  where
    checkVal :: ExnVal -> Either String ()
    checkVal val =
      case val of
        EV_Ref ref -> checkRefHeap (erHeap ref)
        _ -> Right ()
    checkRefHeap :: ExnHeap -> Either String ()
    checkRefHeap heap =
      case heap of
        EH_Var idx
          | fromIntegral idx < length flat -> Right ()
          | otherwise ->
              exnErr
                ( "try_table result heap type index out of range: "
                    ++ show idx
                )
        _ -> Right ()
    checkSig :: Word32 -> Either String ()
    checkSig idx =
      case lookupSubExnW290 flat idx of
        Nothing ->
          exnErr
            ( "try_table signature index out of range: " ++ show idx )
        Just sub ->
          case stComp sub of
            CT_Func (FuncType params _)
              | null params -> Right ()
              | otherwise ->
                  exnErr
                    ( "try_table signature must have empty parameters: "
                        ++ show idx
                    )
            CT_Struct _ ->
              exnErr
                ( "try_table signature is not a function signature: "
                    ++ show idx
                )
            CT_Array _ ->
              exnErr
                ( "try_table signature is not a function signature: "
                    ++ show idx
                )

-- | Admit every catch arm only through a routable RTS tag: each
-- tagged clause must classify under 'tagExnClass' (tag 0 sync,
-- tag 1 async), so a handler for a tag no routable throw can
-- carry is refused fail-closed instead of sitting dead in the
-- table (See Note [Canonical exception dispatch admission
-- (W291)]).
checkCatchRoutableW291 :: [CatchClause] -> Either String ()
checkCatchRoutableW291 clauses = mapM_ checkClause clauses
  where
    checkClause :: CatchClause -> Either String ()
    checkClause clause =
      case clauseTag clause of
        Nothing -> Right ()
        Just tag ->
          case tagExnClass tag of
            Right _ -> Right ()
            Left err -> Left err

-- | Admit one exception-dispatch bundle under the canonical
-- lowering (W291): the W290 admission, unshadowed dispatch arms
-- against the flattened type table, a well-shaped result
-- annotation, and catch arms routed only through RTS sync\\/async
-- tags.  Any violation fails closed with the @exn-dispatch:@
-- prefix (See Note [Canonical exception dispatch admission
-- (W291)]).
checkCanonicalExnDispatchW291
  :: Word32
  -> Word32
  -> Word32
  -> [SubType]
  -> MaskState
  -> Word32
  -> TryTable
  -> CastDispatch
  -> Either String ()
checkCanonicalExnDispatchW291
  typeCount tagCount labelBound flat mask tag tt disp = do
    checkCanonicalExnDispatchW290
      typeCount tagCount labelBound flat mask tag tt disp
    checkArmShadowingW291 flat disp
    checkTryResultShapeW291 flat tt
    checkCatchRoutableW291 (ttCatches tt)

-- Note [Canonical exception dispatch admission (W293)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Two result-heap shapes slipped the W291 result gate.
-- 'checkTryResultShapeW291' bounds a concrete result reference
-- only in its 'EH_Var' spelling: the identical index carried as
-- @EH_Abs (HT_Var idx)@ (the shape 'heapToExn' produces for a
-- core concrete heap type) fell into the catch-all and passed
-- at any index.  And uninhabited bottom results were refused
-- only for the 'EH_NoExn' spelling: a @TryOne@ result of
-- @EH_Abs HT_NoFunc@ or @EH_Abs HT_NoExtern@ named a bottom
-- heap type no protected body can produce, exactly like
-- @noexn@, yet passed.  'checkTryResultHeapW293' bounds both
-- concrete spellings and refuses every bottom-heap result
-- fail-closed (See Note [Canonical exception dispatch
-- admission (W291)]).

-- | Admit one @try_table@ result reference heap against the
-- flattened type table: both concrete spellings (@EH_Var@ and
-- @EH_Abs (HT_Var _)@) must land inside the table, and no
-- bottom heap (@EH_NoExn@, @EH_Abs HT_NoFunc@,
-- @EH_Abs HT_NoExtern@) may be named, since no protected body
-- can produce a value of an uninhabited result type.  Numeric
-- and abstract inhabited results need no table lookup
-- (See Note [Canonical exception dispatch admission (W293)]).
checkTryResultHeapW293 :: [SubType] -> TryTable -> Either String ()
checkTryResultHeapW293 flat tt =
  case ttResult tt of
    TryOne (EV_Ref ref) -> checkHeap (erHeap ref)
    _ -> Right ()
  where
    checkHeap :: ExnHeap -> Either String ()
    checkHeap heap =
      case heap of
        EH_NoExn -> refuseBottom "noexn"
        EH_Abs HT_NoFunc -> refuseBottom "nofunc"
        EH_Abs HT_NoExtern -> refuseBottom "noextern"
        EH_Var idx -> checkIdx idx
        EH_Abs (HT_Var idx) -> checkIdx idx
        _ -> Right ()
    refuseBottom :: String -> Either String ()
    refuseBottom what =
      exnErr ("try_table result type " ++ what ++ " is uninhabited")
    checkIdx :: Word32 -> Either String ()
    checkIdx idx
      | fromIntegral idx < length flat = Right ()
      | otherwise =
          exnErr
            ( "try_table result heap type index out of range: "
                ++ show idx
            )

-- | Admit one exception-dispatch bundle under the canonical
-- lowering (W293): the W291 admission plus a result-heap gate
-- over both concrete spellings with bottom-heap refusal.  Any
-- violation fails closed with the @exn-dispatch:@ prefix
-- (See Note [Canonical exception dispatch admission (W293)]).
checkCanonicalExnDispatchW293
  :: Word32
  -> Word32
  -> Word32
  -> [SubType]
  -> MaskState
  -> Word32
  -> TryTable
  -> CastDispatch
  -> Either String ()
checkCanonicalExnDispatchW293
  typeCount tagCount labelBound flat mask tag tt disp = do
    checkCanonicalExnDispatchW291
      typeCount tagCount labelBound flat mask tag tt disp
    checkTryResultHeapW293 flat tt
