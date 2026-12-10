{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Batch 41 Slot 5A (Class M): WasmGC unboxed @Array#@\/@MutableArray#@\/
-- @ByteArray#@ linear\/GC lowering plus 128-bit @v128@ SIMD vector emission.
--
-- Pure specification\/encoding module over the canonical WasmGC pipeline
-- types (no live runtimes and no hand-coded benchmark kernels,
-- INV-TEST-004 scope discipline):
--
-- * GHC unboxed arrays as WasmGC arrays: @ByteArray#@ lowers to
--   @array (mut i8)@ (packed 8-bit elements, the same shape
--   'MstgToWasmGc' instantiates for @ref:ByteArr@), boxed @Array#@\/
--   @MutableArray#@ lower to @array (mut (ref null ...))@ (GC reference
--   elements that never leak into scalar linear stores, INV-HEAP-005),
--   with @array.new_default@\/@array.get@\/@array.set@\/@array.copy@\/
--   @array.len@ lowering, explicit @br_on_null@ null guards on every
--   access, and fail-closed bounds trapping (@copyByteArray#@
--   overlapping copies run in memmove order with non-negative,
--   in-range bounds);
-- * Wasm @v128@ SIMD vector emission (@0xFD@ prefix) for the Slice 16
--   leaf ALU the counted-loop unroller targets: @i32x4@\/@i64x2@\/
--   @f64x2@ @add@\/@sub@\/@mul@\/@splat@, @i8x16.shuffle@,
--   @v128.load@\/@v128.store@, validating the strict 16-byte shuffle
--   mask and legal lane indices @0..31@ plus strict memarg alignment.
--
-- Sub-opcode and opcode numbers were confirmed by executing probe
-- modules under @node@ @WebAssembly.validate@\/@instantiate@ (node
-- v24): @i32x4@ @add@=174\/@sub@=177\/@mul@=181\/@splat@=17\/
-- @extract@=27\/@replace@=28, @i64x2@ @add@=206\/@sub@=209\/@mul@=213\/
-- @splat@=18\/@extract@=29\/@replace@=30, @f64x2@ @add@=240\/@sub@=241\/
-- @mul@=242\/@splat@=20\/@extract@=33\/@replace@=34,
-- @i8x16.shuffle@=13\/@extract_s@=21\/@extract_u@=22\/@replace@=23,
-- @v128.load@=0\/@v128.store@=11, @array.new_default@=7\/@get@=11\/
-- @get_s@=12\/@get_u@=13\/@set@=14\/@len@=15\/@fill@=16\/@copy@=17,
-- @br_on_null@=@0xD5@ (control-only label: the operand is consumed and
-- the non-null reference stays for the fallthrough) and
-- @br_on_non_null@=@0xD6@ (the reference is forwarded to the label).
--
-- Note [Overlapping array.copy order]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @array.copy@ on overlapping ranges inside one array must run in
-- memmove order: when the destination starts strictly inside the
-- source range (@dstOff > srcOff@ and @dstOff < srcOff + len@) the
-- copy descends from the last lane, otherwise it ascends from the
-- first lane.  Ascending through a forward overlap would reread
-- already-written lanes and corrupt the tail.  'checkArrayCopyBounds'
-- pins the direction and 'simArrayCopy' executes it over the pure
-- byte-list model (See Note [Shuffle lanes select from 32] for the
-- unrelated lane-mask rule).
--
-- Note [Shuffle lanes select from 32]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @i8x16.shuffle@ concatenates its two @v128@ operands into 32 lanes
-- and selects 16 of them, so every mask byte must land in @0..31@
-- (not @0..15@) and the mask itself must hold exactly 16 bytes --
-- one selector per result lane.  A mask byte at or past 32, or a
-- short\/long mask, is refused fail-closed (See Note [Overlapping
-- array.copy order] for the unrelated copy-direction rule).
--
-- Note [Same primop contract as MstgToWasmGc]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'arrayPrimopTable' keys GHC unboxed-array primops by the exact
-- @...#@ spelling the canonical compiler matches on (see the
-- @intrinsicArgCounts@ table in MstgToWasmGc) with value-argument
-- arities (the state token is erased, as in that table).  Slice 16
-- extends the pipeline by contract rather than by editing the
-- evaluator, so the canonical end-to-end goldens stay byte-identical:
-- the pipeline instantiates the array types and this slice pins the
-- per-primop instruction shapes that lower against them (See Note
-- [Overlapping array.copy order] for the copy-order half of that
-- contract).
--
-- Note [Bulk byte-array copy and fill]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The remaining @ByteArray#@ bulk spellings join 'arrayPrimopTable'
-- on the same packed-@i8@ lane: @copyMutableByteArray#@ and
-- @copyMutableByteArrayNonOverlapping#@ (arity 5) lower to the one
-- 'ArrCopy' instruction, and @setByteArray#@ (arity 4) lowers to the
-- new 'ArrFill' instruction (@array.fill@, @0xFB 0x10@).  WasmGC
-- @array.copy@ is specified as if through a temporary copy, so it
-- is overlap-safe (memmove) for both mutable spellings on this
-- lane, matching the counted-loop directions the canonical
-- pipeline pins (See Note [Overlapping array.copy order]); the
-- packed @i8@ value operand of @array.fill@ truncates exactly like
-- the @setByteArray#@ fill value.  'checkArrayFillBounds' and
-- 'simArrayFill' pin the fail-closed bounds discipline (negative
-- offset\/count and out-of-range spans refuse before any lane is
-- written, in the pure model).
module WasmGcArraySimd
  ( ArrayElem (..)
  , ArrayVal (..)
  , ArrayOp (..)
  , NullGuard (..)
  , CopyOrder (..)
  , CopySpec (..)
  , FillSpec (..)
  , PrimopLowering (..)
  , SimdWidth (..)
  , VecArith (..)
  , SimdVec (..)
  , BranchOp (..)
  , arrCopySub
  , arrFillSub
  , brOnNullOp
  , brOnNonNullOp
  , simdPrefix
  , arrayElemBytes
  , arrayElemOfBytes
  , checkStoreVal
  , checkArrayOp
  , checkArrayAccess
  , checkCopyWidths
  , checkArrayCopyBounds
  , simArrayCopy
  , checkArrayFillBounds
  , simArrayFill
  , arrayPrimopTable
  , lookupPrimopLowering
  , checkPrimopTable
  , checkPrimopTableB11
  , canonVecTableB11
  , encodeArrayOp
  , decodeArrayOpAt
  , decodeArrayOpAll
  , encodeBranch
  , decodeBranchAt
  , vecSubOp
  , encodeVec
  , decodeVecAt
  , decodeVecAll
  , checkVec
  , identityShuffleMask
  , isIdentityShuffle
  , simplifyVecs
  , simplifyCopy
  , splatConstLanes
  , isSplatConst
  , isZeroLanes
  , simplifySplatChain
  , simplifyCopySelf
  , canonVecTable
  , canonVecTableB3
  , checkPrimopTableB3
  , encodeVecB3
  , encodeVecBytesB3
  , assembleArraySimdProbe
  , probeFuncName
  , probeExpected
  ) where

import Data.Word (Word8, Word32)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import qualified WasmGcLeb128 as L

-- Note [B3 WasmGC Runner Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy 'encodeVec' threads (@++@) through the prefix, sub-opcode
-- and immediates, copying the prefix per operand, and 'canonVecTable'
-- re-scans the deduplicated prefix per input ('indexOfVec' plus
-- @(++ [vec])@ growth: O(N^2)). The B3 twins emit one 'BB.Builder'
-- per instruction in a single pass ('encodeVecB3', byte-identical to
-- 'encodeVec') and reuse the linear 'canonVecTableB11'/'checkPrimopTableB11'
-- single-pass table validation under B3 names ('canonVecTableB3',
-- 'checkPrimopTableB3') so the runner slice pins the O(N log N)
-- shapes (See Note [B3 WasmGC Runner Perf]).

-- ---------------------------------------------------------------------------
-- Error prefix
-- ---------------------------------------------------------------------------

-- | Attach the @array-simd:@ prefix to any slice refusal.
arrSimdErr :: String -> Either String a
arrSimdErr msg = Left ("array-simd: " ++ msg)

-- ---------------------------------------------------------------------------
-- Cursor readers
-- ---------------------------------------------------------------------------

-- | Read one byte at an offset, failing closed on truncation.
atOff :: ByteString -> Int -> Either String Word8
atOff bs off
  | off < 0 = arrSimdErr "truncated immediate"
  | off >= BS.length bs = arrSimdErr "truncated immediate"
  | otherwise = Right (BS.index bs off)

-- | Read an unsigned LEB128, relabelling codec failures as slice
-- refusals.
readU32At :: ByteString -> Int -> Either String (Word32, Int)
readU32At bs off = case L.decodeU32 bs off of
  Right pair -> Right pair
  Left err -> arrSimdErr ("bad u32 (" ++ err ++ ")")

-- | Read a signed type index, refusing negative or out-of-range
-- values.
readS33At :: ByteString -> Int -> Either String (Word32, Int)
readS33At bs off = case L.decodeS33 bs off of
  Right (v, next)
    | v >= 0 && v < toInteger (maxBound :: Word32) ->
        Right (fromIntegral v, next)
    | otherwise -> arrSimdErr "type index out of range"
  Left err -> arrSimdErr ("bad s33 (" ++ err ++ ")")

-- ---------------------------------------------------------------------------
-- Array element shapes
-- ---------------------------------------------------------------------------

-- | One array element shape: packed 8-bit lanes (@ByteArray#@, the
-- same @array (mut i8)@ shape the canonical pipeline instantiates),
-- packed 64-bit lanes (word-viewed buffers), or GC references
-- (boxed @Array#@\/@MutableArray#@, carrying the element heap type
-- index).
data ArrayElem
  = ArrW8
  | ArrW64
  | ArrRef Word32
  deriving (Eq, Show)

-- | One stored value shape: a scalar lane or a GC reference.  The
-- value travels on the operand stack; only its shape matters here so
-- a raw reference smuggled into a scalar linear store has a name to
-- be refused under (INV-HEAP-005).
data ArrayVal
  = ValI32
  | ValRef
  deriving (Eq, Show)

-- | The storage byte of one element shape: packed @i8@ is @0x78@,
-- unpacked @i64@ is @0x7E@, and a nullable concrete reference is
-- @0x63@ plus the element type index as @s33@ (storage first, then
-- the mutability byte, matching the canonical writer).
arrayElemBytes :: ArrayElem -> [Word8]
arrayElemBytes ArrW8 = [0x78]
arrayElemBytes ArrW64 = [0x7E]
arrayElemBytes (ArrRef typeIdx) = [0x63] ++ L.encodeS33 (toInteger typeIdx)

-- | Decode one element storage byte, refusing anything outside the
-- three canonical shapes.
arrayElemOfBytes :: ByteString -> Int -> Either String (ArrayElem, Int)
arrayElemOfBytes bs off = do
  byte <- atOff bs off
  if byte == 0x78
    then Right (ArrW8, off + 1)
    else if byte == 0x7E
      then Right (ArrW64, off + 1)
      else if byte == 0x63
        then do
          (typeIdx, next) <- readS33At bs (off + 1)
          Right (ArrRef typeIdx, next)
        else arrSimdErr ("bad array element storage " ++ show byte)

-- | Admit one stored value into one element shape: scalars into
-- packed lanes, references into reference arrays.  A raw reference
-- into a scalar linear store (or a scalar into a reference array)
-- leaks across the heap\/linear boundary and is refused.
checkStoreVal :: ArrayElem -> ArrayVal -> Either String ()
checkStoreVal ArrW8 ValI32 = Right ()
checkStoreVal ArrW64 ValI32 = Right ()
checkStoreVal (ArrRef _) ValRef = Right ()
checkStoreVal ArrW8 ValRef =
  arrSimdErr "raw reference leaks into scalar linear store"
checkStoreVal ArrW64 ValRef =
  arrSimdErr "raw reference leaks into scalar linear store"
checkStoreVal (ArrRef _) ValI32 =
  arrSimdErr "scalar leaks into reference array"

-- ---------------------------------------------------------------------------
-- Array instructions
-- ---------------------------------------------------------------------------

-- | The @array.copy@ GC sub-opcode (@0xFB 0x11@, two array type
-- indices).  The remaining sub-opcodes (@new_default@=7, @get@=11,
-- @get_s@=12, @get_u@=13, @set@=14, @len@=15) are shared with the
-- canonical pipeline's byte writer.
arrCopySub :: Word32
arrCopySub = 0x11

-- | The @br_on_null@ opcode (@0xD5@): consumes the reference,
-- takes the label on null (forwarding the null reference, which
-- carries no value when the operand is already statically null),
-- and leaves the non-null reference for the fallthrough.
brOnNullOp :: Word8
brOnNullOp = 0xD5

-- | The @br_on_non_null@ opcode (@0xD6@): the dual of 'brOnNullOp',
-- forwarding the non-null reference to the label and continuing with
-- an empty stack on null.
brOnNonNullOp :: Word8
brOnNonNullOp = 0xD6

-- | One null guard on an array access: only a @br_on_null@-guarded
-- reference may be dereferenced.
data NullGuard
  = Guarded
  | Unguarded
  deriving (Eq, Show)

-- | One array instruction in this slice, carrying its array type
-- index (two indices for @array.copy@: destination then source).
data ArrayOp
  = ArrNewDefault Word32
  | ArrGet Word32
  | ArrGetS Word32
  | ArrGetU Word32
  | ArrSet Word32
  | ArrLen
  | ArrCopy Word32 Word32
  | ArrFill Word32
  deriving (Eq, Show)

-- | Admit one array instruction against a type-table bound: every
-- carried type index must land inside the table.
checkArrayOp :: Word32 -> ArrayOp -> Either String ()
checkArrayOp typeCount op = case op of
  ArrNewDefault typeIdx -> checkIdx typeIdx
  ArrGet typeIdx -> checkIdx typeIdx
  ArrGetS typeIdx -> checkIdx typeIdx
  ArrGetU typeIdx -> checkIdx typeIdx
  ArrSet typeIdx -> checkIdx typeIdx
  ArrLen -> Right ()
  ArrCopy dst src -> checkIdx dst >> checkIdx src >> Right ()
  ArrFill typeIdx -> checkIdx typeIdx
  where
    checkIdx typeIdx
      | typeIdx < typeCount = Right ()
      | otherwise = arrSimdErr "array type index out of range"

-- | Admit one array access under its null guard: creation can never
-- be null, while every dereference (@get@\/@set@\/@copy@\/@len@)
-- behind an unguarded nullable reference bypasses the null trap and
-- is refused.
checkArrayAccess :: NullGuard -> ArrayOp -> Either String ()
checkArrayAccess _ (ArrNewDefault _) = Right ()
checkArrayAccess Guarded _ = Right ()
checkArrayAccess Unguarded ArrLen =
  arrSimdErr "unguarded array access without br_on_null"
checkArrayAccess Unguarded (ArrGet _) =
  arrSimdErr "unguarded array access without br_on_null"
checkArrayAccess Unguarded (ArrGetS _) =
  arrSimdErr "unguarded array access without br_on_null"
checkArrayAccess Unguarded (ArrGetU _) =
  arrSimdErr "unguarded array access without br_on_null"
checkArrayAccess Unguarded (ArrSet _) =
  arrSimdErr "unguarded array access without br_on_null"
checkArrayAccess Unguarded (ArrCopy _ _) =
  arrSimdErr "unguarded array access without br_on_null"
checkArrayAccess Unguarded (ArrFill _) =
  arrSimdErr "unguarded array access without br_on_null"

-- | Admit one @array.copy@ element pairing: both sides must share
-- the storage width.  An @i8@\/@i64@ (or packed\/reference) mismatch
-- would reinterpret lanes across widths and is refused.
checkCopyWidths :: ArrayElem -> ArrayElem -> Either String ()
checkCopyWidths ArrW8 ArrW8 = Right ()
checkCopyWidths ArrW64 ArrW64 = Right ()
checkCopyWidths (ArrRef _) (ArrRef _) = Right ()
checkCopyWidths dst src =
  arrSimdErr ("array.copy element width mismatch: "
    ++ show dst ++ " against " ++ show src)

-- ---------------------------------------------------------------------------
-- Copy bounds and the overlapping-copy model
-- ---------------------------------------------------------------------------

-- | The @array.copy@ direction (See Note [Overlapping array.copy
-- order]).
data CopyOrder
  = CopyAsc
  | CopyDesc
  deriving (Eq, Show)

-- | One bounds-checked @array.copy@ site: whether both sides name
-- the same array, the two @array.len@ bounds, and the offsets plus
-- length as 'Integer' so 32-bit wraparound can never smuggle an
-- overrun past the bound.
data CopySpec = CopySpec
  { csSame :: Bool
  , csSrcLen :: Word32
  , csDstLen :: Word32
  , csSrcOff :: Integer
  , csDstOff :: Integer
  , csLen :: Integer
  } deriving (Eq, Show)

-- | Admit one @array.copy@ site: offsets and length must be
-- non-negative and both ranges must sit inside their @array.len@
-- bounds, then pin the memmove direction (See Note [Overlapping
-- array.copy order]).
checkArrayCopyBounds :: CopySpec -> Either String CopyOrder
checkArrayCopyBounds spec
  | csSrcOff spec < 0 = arrSimdErr "negative array.copy bound"
  | csDstOff spec < 0 = arrSimdErr "negative array.copy bound"
  | csLen spec < 0 = arrSimdErr "negative array.copy bound"
  | csSrcOff spec + csLen spec > toInteger (csSrcLen spec) =
      arrSimdErr "array.copy source out of bounds"
  | csDstOff spec + csLen spec > toInteger (csDstLen spec) =
      arrSimdErr "array.copy destination out of bounds"
  | csSame spec
    && csDstOff spec > csSrcOff spec
    && csDstOff spec < csSrcOff spec + csLen spec = Right CopyDesc
  | otherwise = Right CopyAsc

-- | Read one lane of the pure byte-list model, failing closed past
-- the end (the bounds check above runs first, so this only fires on
-- internal misuse).
readAt :: [Word8] -> Int -> Either String Word8
readAt bytes i = case drop i bytes of
  (lane : _) -> Right lane
  [] -> arrSimdErr "copy read out of range"

-- | Write one lane of the pure byte-list model, failing closed past
-- the end.
replaceAt :: [Word8] -> Int -> Word8 -> Either String [Word8]
replaceAt bytes i lane =
  case splitAt i bytes of
    (pre, _ : post) -> Right (pre ++ lane : post)
    (_, []) -> arrSimdErr "copy write out of range"

-- | Copy one lane count in a pinned direction: ascending walks up
-- from the first lane, descending walks down from the last lane
-- (See Note [Overlapping array.copy order]).  Offsets fit in 'Int'
-- on the 64-bit machine model: the bounds check above pins them
-- below the 'Word32' buffer lengths.
simCopyDir :: [Word8] -> Int -> Int -> Integer -> CopyOrder
  -> Either String [Word8]
simCopyDir bytes _ _ n _
  | n <= 0 = Right bytes
simCopyDir bytes src dst n CopyAsc = do
  lane <- readAt bytes src
  written <- replaceAt bytes dst lane
  simCopyDir written (src + 1) (dst + 1) (n - 1) CopyAsc
simCopyDir bytes src dst n CopyDesc = do
  let lastSrc = src + fromInteger (n - 1)
      lastDst = dst + fromInteger (n - 1)
  lane <- readAt bytes lastSrc
  written <- replaceAt bytes lastDst lane
  simCopyDir written src dst (n - 1) CopyDesc

-- | Execute one same-array @array.copy@ over the pure packed-byte
-- model with memmove order.  Two-buffer copies compose per-buffer
-- and are refused here so overlapping direction can never default
-- silently.
simArrayCopy :: [Word8] -> CopySpec -> Either String [Word8]
simArrayCopy bytes spec
  | csSame spec == False =
      arrSimdErr "two-array copy needs distinct buffers"
  | toInteger (length bytes) /= toInteger (csSrcLen spec) =
      arrSimdErr "copy buffer length disagrees with source bound"
  | toInteger (length bytes) /= toInteger (csDstLen spec) =
      arrSimdErr "copy buffer length disagrees with destination bound"
  | otherwise = do
      order <- checkArrayCopyBounds spec
      simCopyDir bytes (fromInteger (csSrcOff spec))
        (fromInteger (csDstOff spec)) (csLen spec) order

-- | One bounds-checked @array.fill@ site: the @array.len@ bound and
-- the offset plus count as 'Integer' (same wraparound discipline as
-- 'CopySpec'), plus the packed byte stored into every lane.
data FillSpec = FillSpec
  { fsLen :: Word32
  , fsOff :: Integer
  , fsCount :: Integer
  , fsVal :: Word8
  } deriving (Eq, Show)

-- | Admit one @array.fill@ site: offset and count must be
-- non-negative and the filled range must sit inside the bound.
checkArrayFillBounds :: FillSpec -> Either String ()
checkArrayFillBounds spec
  | fsOff spec < 0 = arrSimdErr "negative array.fill bound"
  | fsCount spec < 0 = arrSimdErr "negative array.fill bound"
  | fsOff spec + fsCount spec > toInteger (fsLen spec) =
      arrSimdErr "array.fill out of bounds"
  | otherwise = Right ()

-- | Execute one @array.fill@ over the pure packed-byte model: the
-- bounds check runs first, then @fsCount@ lanes starting at @fsOff@
-- take @fsVal@ (the packed @i8@ store truncates, exactly as the
-- @setByteArray#@ fill value is truncated in 'MstgToWasmGc'; See
-- Note [Bulk byte-array copy and fill]).
simArrayFill :: [Word8] -> FillSpec -> Either String [Word8]
simArrayFill bytes spec
  | toInteger (length bytes) /= toInteger (fsLen spec) =
      arrSimdErr "fill buffer length disagrees with bound"
  | otherwise = do
      checkArrayFillBounds spec
      let (pre, post) = splitAt (fromInteger (fsOff spec)) bytes
          count = fromInteger (fsCount spec)
      Right (pre ++ replicate count (fsVal spec) ++ drop count post)

-- ---------------------------------------------------------------------------
-- GHC primop lowering contract
-- ---------------------------------------------------------------------------

-- | One GHC unboxed-array primop lowering: the exact @...#@ spelling
-- the canonical pipeline matches on, the value-argument arity (the
-- state token is erased, per the @intrinsicArgCounts@ convention --
-- See Note [Same primop contract as MstgToWasmGc]), the instruction
-- shapes it lowers to, and the null guard every access carries.
data PrimopLowering = PrimopLowering
  { plName :: String
  , plArity :: Int
  , plOps :: [ArrayOp]
  , plGuard :: NullGuard
  } deriving (Eq, Show)

-- | The Slice 16 primop lowering table: @ByteArray#@ primops lower
-- against packed-@i8@ arrays, boxed @Array#@ primops against
-- reference arrays (See Note [Same primop contract as MstgToWasmGc]).
arrayPrimopTable :: [PrimopLowering]
arrayPrimopTable =
  [ PrimopLowering "newByteArray#" 1 [ArrNewDefault 1] Unguarded
  , PrimopLowering "readWord8Array#" 2 [ArrGetU 1] Guarded
  , PrimopLowering "writeWord8Array#" 3 [ArrSet 1] Guarded
  , PrimopLowering "indexWord8Array#" 2 [ArrGetU 1] Guarded
  , PrimopLowering "copyByteArray#" 5 [ArrCopy 1 1] Guarded
  -- See Note [Bulk byte-array copy and fill].
  , PrimopLowering "copyMutableByteArray#" 5 [ArrCopy 1 1] Guarded
  , PrimopLowering "copyMutableByteArrayNonOverlapping#" 5 [ArrCopy 1 1] Guarded
  , PrimopLowering "setByteArray#" 4 [ArrFill 1] Guarded
  , PrimopLowering "sizeofByteArray#" 1 [ArrLen] Guarded
  , PrimopLowering "sizeofMutableByteArray#" 1 [ArrLen] Guarded
  , PrimopLowering "getSizeofMutableByteArray#" 1 [ArrLen] Guarded
  , PrimopLowering "newArray#" 2 [ArrNewDefault 0] Unguarded
  , PrimopLowering "readArray#" 2 [ArrGet 0] Guarded
  , PrimopLowering "writeArray#" 3 [ArrSet 0] Guarded
  , PrimopLowering "indexArray#" 2 [ArrGet 0] Guarded
  , PrimopLowering "sizeofArray#" 1 [ArrLen] Guarded
  , PrimopLowering "copyArray#" 5 [ArrCopy 0 0] Guarded
  ]

-- | Look one primop lowering up by spelling, refusing unknown
-- spellings rather than defaulting them.
lookupPrimopLowering :: String -> Either String PrimopLowering
lookupPrimopLowering want = go arrayPrimopTable
  where
    go [] = arrSimdErr ("unknown array primop: " ++ want)
    go (entry : rest)
      | plName entry == want = Right entry
      | otherwise = go rest

-- | Admit the whole lowering table: no duplicate spellings, every
-- name carries the @#@ suffix, every arity is non-negative, every
-- entry lowers to at least one instruction that checks clean against
-- the two fixture array types, and every dereference carries its
-- @br_on_null@ guard.
checkPrimopTable :: Either String ()
checkPrimopTable = checkNames arrayPrimopTable >> checkEntries arrayPrimopTable
  where
    checkNames [] = Right ()
    checkNames (entry : rest) = do
      if [other | other <- rest, plName other == plName entry] == []
        then Right ()
        else arrSimdErr ("duplicate array primop: " ++ plName entry)
      case reverse (plName entry) of
        ('#' : _) -> Right ()
        [] -> arrSimdErr ("array primop misses # suffix: " ++ plName entry)
        (_ : _) -> arrSimdErr ("array primop misses # suffix: " ++ plName entry)
      if plArity entry < 0
        then arrSimdErr ("negative primop arity: " ++ plName entry)
        else Right ()
      checkNames rest
    checkEntries [] = Right ()
    checkEntries (entry : rest) = do
      if null (plOps entry)
        then arrSimdErr ("empty lowering: " ++ plName entry)
        else Right ()
      mapM_ (checkArrayOp 2) (plOps entry)
      mapM_ (checkArrayAccess (plGuard entry)) (plOps entry)
      checkEntries rest

-- ---------------------------------------------------------------------------
-- Array instruction codecs
-- ---------------------------------------------------------------------------

-- | The shared GC sub-opcodes this slice reuses from the canonical
-- pipeline's byte writer.
arrNewDefaultSub, arrGetSub, arrGetSSub, arrGetUSub :: Word32
arrNewDefaultSub = 0x07
arrGetSub = 0x0B
arrGetSSub = 0x0C
arrGetUSub = 0x0D

-- | The shared GC sub-opcodes for @array.set@ (14) and @array.len@
-- (15).
arrSetSub, arrLenSub, arrFillSub :: Word32
arrSetSub = 0x0E
arrLenSub = 0x0F
arrFillSub = 0x10

-- | Encode one array instruction: the @0xFB@ prefix, the sub-opcode
-- as unsigned LEB128, then one type index (two for @array.copy@).
encodeArrayOp :: ArrayOp -> [Word8]
encodeArrayOp (ArrNewDefault typeIdx) =
  [0xFB] ++ L.encodeU32 arrNewDefaultSub ++ L.encodeU32 typeIdx
encodeArrayOp (ArrGet typeIdx) =
  [0xFB] ++ L.encodeU32 arrGetSub ++ L.encodeU32 typeIdx
encodeArrayOp (ArrGetS typeIdx) =
  [0xFB] ++ L.encodeU32 arrGetSSub ++ L.encodeU32 typeIdx
encodeArrayOp (ArrGetU typeIdx) =
  [0xFB] ++ L.encodeU32 arrGetUSub ++ L.encodeU32 typeIdx
encodeArrayOp (ArrSet typeIdx) =
  [0xFB] ++ L.encodeU32 arrSetSub ++ L.encodeU32 typeIdx
encodeArrayOp ArrLen = [0xFB] ++ L.encodeU32 arrLenSub
encodeArrayOp (ArrCopy dst src) =
  [0xFB] ++ L.encodeU32 arrCopySub ++ L.encodeU32 dst ++ L.encodeU32 src
encodeArrayOp (ArrFill typeIdx) =
  [0xFB] ++ L.encodeU32 arrFillSub ++ L.encodeU32 typeIdx

-- | Decode one array instruction at an offset, failing closed on a
-- wrong prefix, an unknown sub-opcode, or a truncated type index.
decodeArrayOpAt :: ByteString -> Int -> Either String (ArrayOp, Int)
decodeArrayOpAt bs off = do
  prefix <- atOff bs off
  if prefix /= 0xFB
    then arrSimdErr ("want array GC prefix 0xFB, got " ++ show prefix)
    else do
      (sub, afterSub) <- readU32At bs (off + 1)
      if sub == arrNewDefaultSub
        then do
          (typeIdx, next) <- readU32At bs afterSub
          Right (ArrNewDefault typeIdx, next)
        else if sub == arrGetSub
          then do
            (typeIdx, next) <- readU32At bs afterSub
            Right (ArrGet typeIdx, next)
          else if sub == arrGetSSub
            then do
              (typeIdx, next) <- readU32At bs afterSub
              Right (ArrGetS typeIdx, next)
            else if sub == arrGetUSub
              then do
                (typeIdx, next) <- readU32At bs afterSub
                Right (ArrGetU typeIdx, next)
              else if sub == arrSetSub
                then do
                  (typeIdx, next) <- readU32At bs afterSub
                  Right (ArrSet typeIdx, next)
                else if sub == arrLenSub
                  then Right (ArrLen, afterSub)
                  else if sub == arrCopySub
                    then do
                      (dst, afterDst) <- readU32At bs afterSub
                      (src, next) <- readU32At bs afterDst
                      Right (ArrCopy dst src, next)
                    else if sub == arrFillSub
                      then do
                        (typeIdx, next) <- readU32At bs afterSub
                        Right (ArrFill typeIdx, next)
                      else arrSimdErr ("unknown array sub-opcode "
                        ++ show sub)

-- | Decode a whole array-instruction stream, refusing trailing
-- bytes.
decodeArrayOpAll :: ByteString -> Either String [ArrayOp]
decodeArrayOpAll bs = go 0
  where
    go pos
      | pos == BS.length bs = Right []
      | pos > BS.length bs = arrSimdErr "trailing bytes in array stream"
      | otherwise = do
          (op, next) <- decodeArrayOpAt bs pos
          ops <- go next
          Right (op : ops)

-- ---------------------------------------------------------------------------
-- Null-dispatch branch codecs
-- ---------------------------------------------------------------------------

-- | One null-dispatch branch: @br_on_null@ takes the label on null
-- with no forwarded value (the operand is consumed and the non-null
-- reference stays for the fallthrough), @br_on_non_null@ forwards
-- the non-null reference to the label.
data BranchOp
  = BrOnNull Word32
  | BrOnNonNull Word32
  deriving (Eq, Show)

-- | Encode one null-dispatch branch: the opcode plus the label
-- index.
encodeBranch :: BranchOp -> [Word8]
encodeBranch (BrOnNull label) = [brOnNullOp] ++ L.encodeU32 label
encodeBranch (BrOnNonNull label) = [brOnNonNullOp] ++ L.encodeU32 label

-- | Decode one null-dispatch branch at an offset, failing closed on
-- any other opcode or a truncated label.
decodeBranchAt :: ByteString -> Int -> Either String (BranchOp, Int)
decodeBranchAt bs off = do
  byte <- atOff bs off
  if byte == brOnNullOp
    then do
      (label, next) <- readU32At bs (off + 1)
      Right (BrOnNull label, next)
    else if byte == brOnNonNullOp
      then do
        (label, next) <- readU32At bs (off + 1)
        Right (BrOnNonNull label, next)
      else arrSimdErr ("want br_on_null/br_on_non_null, got "
        ++ show byte)

-- ---------------------------------------------------------------------------
-- 128-bit v128 SIMD vector emission
-- ---------------------------------------------------------------------------

-- | The SIMD prefix byte: every @v128@ instruction starts with
-- @0xFD@ followed by the sub-opcode as unsigned LEB128.
simdPrefix :: Word8
simdPrefix = 0xFD

-- | One vector lane width in this slice.
data SimdWidth
  = W32x4
  | W64x2
  | WF64x2
  deriving (Eq, Show)

-- | One lane-width arithmetic shape.
data VecArith
  = VAdd
  | VSub
  | VMul
  deriving (Eq, Show)

-- | One Slice 16 vector instruction: lane-width arithmetic or
-- splat, an @i8x16.shuffle@ mask (See Note [Shuffle lanes select
-- from 32]), or a @v128@ memory access with its memarg alignment
-- and offset.
data SimdVec
  = VecOp VecArith SimdWidth
  | VecSplat SimdWidth
  | VecShuffle [Word8]
  | VecLoad Word32 Word32
  | VecStore Word32 Word32
  deriving (Eq, Show)

-- | The sub-opcode of one vector instruction, confirmed by executing
-- probe modules under @node@ @WebAssembly@ (see the module header).
vecSubOp :: SimdVec -> Word32
vecSubOp (VecOp VAdd W32x4) = 174
vecSubOp (VecOp VSub W32x4) = 177
vecSubOp (VecOp VMul W32x4) = 181
vecSubOp (VecOp VAdd W64x2) = 206
vecSubOp (VecOp VSub W64x2) = 209
vecSubOp (VecOp VMul W64x2) = 213
vecSubOp (VecOp VAdd WF64x2) = 240
vecSubOp (VecOp VSub WF64x2) = 241
vecSubOp (VecOp VMul WF64x2) = 242
vecSubOp (VecSplat W32x4) = 17
vecSubOp (VecSplat W64x2) = 18
vecSubOp (VecSplat WF64x2) = 20
vecSubOp (VecShuffle _) = 13
vecSubOp (VecLoad _ _) = 0
vecSubOp (VecStore _ _) = 11

-- | Check one vector instruction without decoding it: shuffles need
-- the strict 16-byte mask with every lane in @0..31@ (See Note
-- [Shuffle lanes select from 32]) and memory accesses need a
-- natural memarg alignment (@2^align <= 16@).
checkVec :: SimdVec -> Either String ()
checkVec (VecShuffle mask)
  | length mask /= 16 = arrSimdErr "shuffle mask needs 16 bytes"
  | allBalanced mask = Right ()
  | otherwise = arrSimdErr "shuffle lane index out of range"
  where
    allBalanced lanes = all underThirtyTwo lanes
    underThirtyTwo lane = lane < 32
checkVec (VecLoad align _)
  | align <= 4 = Right ()
  | otherwise = arrSimdErr "v128.load align out of range"
checkVec (VecStore align _)
  | align <= 4 = Right ()
  | otherwise = arrSimdErr "v128.store align out of range"
checkVec (VecOp _ _) = Right ()
checkVec (VecSplat _) = Right ()

-- Note [B3 array/SIMD peepholes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Two lowering worklists admit general, workload-blind dead lanes.
-- First, an @i8x16.shuffle@ whose mask is the identity permutation
-- (@[0..15]@, selecting each lane of the first operand in order)
-- returns its first operand unchanged: the shuffle is a wasted copy
-- of a lane the producer already holds, so 'simplifyVecs' drops
-- exactly those shuffles from a vector worklist and keeps every other
-- instruction (including non-identity shuffles, whose second-operand
-- lanes in @16..31@ carry real blends,
-- See Note [Shuffle lanes select from 32]).  Second, an @array.copy@
-- nothing: 'simplifyCopy' maps it to 'Nothing' so the lowering pass
-- emits no copy sequence at all, while every positive-length copy
-- (and every negative length, which 'checkArrayCopyBounds' still owns
-- and refuses) maps to 'Just' unchanged.  Both peepholes are total and
-- idempotent, and neither names any workload shape (See Note [Same
-- primop contract as MstgToWasmGc] for the untouched lowering
-- contract they compress).
--
-- | The identity shuffle mask: lane @i@ selects lane @i@ of the first
-- operand, so the shuffle returns it unchanged (See Note [B3
-- array/SIMD peepholes]).
identityShuffleMask :: [Word8]
identityShuffleMask = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]

-- | True when a shuffle mask is exactly the identity permutation
-- (See Note [B3 array/SIMD peepholes]).
isIdentityShuffle :: [Word8] -> Bool
isIdentityShuffle mask = mask == identityShuffleMask

-- | Drop every identity-shuffle no-op from a vector worklist, keeping
-- all other instructions in order
-- (See Note [B3 array/SIMD peepholes]).
simplifyVecs :: [SimdVec] -> [SimdVec]
simplifyVecs vecs = [ vec | vec <- vecs, not (isDropped vec) ]
  where
    isDropped :: SimdVec -> Bool
    isDropped (VecShuffle mask) = isIdentityShuffle mask
    isDropped _ = False

-- | Eliminate a zero-length @array.copy@ ('Nothing': no copy sequence
-- to emit); every other bound specification passes through for the
-- bounds checker to own (See Note [B3 array/SIMD peepholes]).
simplifyCopy :: CopySpec -> Maybe CopySpec
simplifyCopy spec
  | csLen spec == 0 = Nothing
  | otherwise = Just spec

-- Note [B3 constant splat and self-copy identities]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Four general, workload-blind canonicalizations over the Slice 16
-- lowering worklists (See Note [B3 array/SIMD peepholes] for the
-- Tier-6 identity-shuffle and zero-length-copy halves this slice
-- extends, and See Note [Same primop contract as MstgToWasmGc] for
-- the untouched lowering contract they compress):
--
-- * 'splatConstLanes' is the canonical 16-fold splat of one lane
--   byte, 'isSplatConst' recognizes exactly those uniform 16-byte
--   lanes (and 'isZeroLanes' the all-zero member): a shuffle or
--   constant whose every lane carries the same byte is one splat
--   descriptor, never sixteen independent lane decisions;
-- * 'simplifySplatChain' drops an earlier adjacent duplicate
--   @VecSplat@ of the same width (the later splat overwrites the
--   same lane unconditionally, so the earlier descriptor is dead);
-- * 'simplifyCopySelf' maps a same-buffer same-offset @array.copy@
--   (any length) and a zero-length copy to 'Nothing': copying a
--   range onto itself is the identity, and an empty copy emits no
--   sequence at all, while every other bound specification passes
--   through 'Just' for 'checkArrayCopyBounds' to own;
-- * 'canonVecTable' deduplicates identical 'SimdVec' descriptors
--   into dense first-occurrence order with a use-site remap (the
--   same pooling shape as the callback signature table), so
--   repeated vector forms share one canonical index.
--
-- All four are total and idempotent, name no workload shape, and
-- only remove descriptors: every survivor re-admits under
-- 'checkVec'.

-- | The canonical 16-fold splat of one lane byte: sixteen copies
-- of the lane, matching the @v128.const@ lane count.
-- (See Note [B3 constant splat and self-copy identities]).
splatConstLanes :: Word8 -> [Word8]
splatConstLanes lane = replicate 16 lane

-- | Recognize a canonical constant splat: exactly 16 lanes that all
-- carry the same byte.  Anything shorter, longer, or non-uniform is
-- not a splat descriptor.
-- (See Note [B3 constant splat and self-copy identities]).
isSplatConst :: [Word8] -> Maybe Word8
isSplatConst [] = Nothing
isSplatConst (first : rest)
  | length rest /= 15 = Nothing
  | all (== first) rest = Just first
  | otherwise = Nothing

-- | True for the all-zero 16-lane constant: the zero identity of
-- the constant-splat family.
-- (See Note [B3 constant splat and self-copy identities]).
isZeroLanes :: [Word8] -> Bool
isZeroLanes lanes = case isSplatConst lanes of
  Just byte -> byte == 0
  Nothing -> False

-- | Drop an earlier adjacent duplicate @VecSplat@ of the same width:
-- the later splat overwrites the same lane unconditionally, so the
-- earlier descriptor is dead.  Different widths and every other
-- instruction pass through in order.
-- (See Note [B3 constant splat and self-copy identities]).
simplifySplatChain :: [SimdVec] -> [SimdVec]
simplifySplatChain [] = []
simplifySplatChain [vec] = [vec]
simplifySplatChain (VecSplat first : rest@(VecSplat second : _))
  | first == second = simplifySplatChain rest
simplifySplatChain (vec : rest) = vec : simplifySplatChain rest

-- | Eliminate a self-copy or zero-length @array.copy@: a same-buffer
-- copy with identical source and destination offsets is the
-- identity at any length, and an empty copy emits no sequence, so
-- both map to 'Nothing'; every other bound specification maps to
-- 'Just' for 'checkArrayCopyBounds' to own.
-- (See Note [B3 constant splat and self-copy identities]).
simplifyCopySelf :: CopySpec -> Maybe CopySpec
simplifyCopySelf spec
  | csLen spec == 0 = Nothing
  | csSame spec && csSrcOff spec == csDstOff spec = Nothing
  | otherwise = Just spec

-- Note [B11 linear primop and vector table validation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkPrimopTable' finds duplicate spellings with a @filter@
-- scan per entry, and 'canonVecTable' re-scans the @uniq@ table
-- with 'indexOfVec' for every descriptor while growing it with
-- @(++ [vec])@: both quadratic in the table size.  The B11 twins
-- keep every table, remap, and refusal byte-identical while
-- running in one linear pass each: 'checkPrimopTableB11' carries
-- a 'Set' of already-seen spellings through the same two phases
-- (name checks before entry checks, so error precedence is
-- unchanged), and 'canonVecTableB11' threads a 'Map' from
-- canonical encoding to dense index beside a count and a
-- reversed @uniq@ accumulator (reversed once at the end).  The
-- key is 'encodeVec', whose opcode-prefixed canonical form is
-- injective, so key equality coincides with descriptor equality
-- (See Note [B11 linear primop and vector table validation]).

-- | Admit the whole lowering table in one linear pass: no duplicate
-- spellings, every name carries the @#@ suffix, every arity is
-- non-negative, every entry lowers to at least one instruction
-- that checks clean against the two fixture array types, and every
-- dereference carries its @br_on_null@ guard.  Contract and error
-- precedence match 'checkPrimopTable'
-- (See Note [B11 linear primop and vector table validation]).
checkPrimopTableB11 :: Either String ()
checkPrimopTableB11 =
  checkNames Set.empty arrayPrimopTable >> checkEntries arrayPrimopTable
  where
    checkNames :: Set.Set String -> [PrimopLowering] -> Either String ()
    checkNames _ [] = Right ()
    checkNames seen (entry : rest) = do
      if Set.member (plName entry) seen
        then arrSimdErr ("duplicate array primop: " ++ plName entry)
        else Right ()
      case reverse (plName entry) of
        ('#' : _) -> Right ()
        [] -> arrSimdErr ("array primop misses # suffix: " ++ plName entry)
        (_ : _) -> arrSimdErr ("array primop misses # suffix: " ++ plName entry)
      if plArity entry < 0
        then arrSimdErr ("negative primop arity: " ++ plName entry)
        else Right ()
      checkNames (Set.insert (plName entry) seen) rest
    checkEntries :: [PrimopLowering] -> Either String ()
    checkEntries [] = Right ()
    checkEntries (entry : rest) = do
      if null (plOps entry)
        then arrSimdErr ("empty lowering: " ++ plName entry)
        else Right ()
      mapM_ (checkArrayOp 2) (plOps entry)
      mapM_ (checkArrayAccess (plGuard entry)) (plOps entry)
      checkEntries rest

-- | Look one descriptor up in a dense canonical table, returning its
-- first-occurrence index.
indexOfVec :: SimdVec -> [SimdVec] -> Maybe Int
indexOfVec _ [] = Nothing
indexOfVec want (vec : rest)
  | want == vec = Just 0
  | otherwise = fmap (1 +) (indexOfVec want rest)

-- | Deduplicate identical 'SimdVec' descriptors into dense
-- first-occurrence order with a use-site remap: the returned table
-- holds each distinct descriptor once, and the returned indices map
-- every input position onto its canonical slot.
-- (See Note [B3 constant splat and self-copy identities]).
canonVecTable :: [SimdVec] -> ([SimdVec], [Int])
canonVecTable vecs = go vecs []
  where
    go :: [SimdVec] -> [SimdVec] -> ([SimdVec], [Int])
    go [] uniq = (uniq, [])
    go (vec : rest) uniq = case indexOfVec vec uniq of
      Just idx ->
        let (uniqNext, remap) = go rest uniq
        in (uniqNext, idx : remap)
      Nothing ->
        let idx = length uniq
            (uniqNext, remap) = go rest (uniq ++ [vec])
        in (uniqNext, idx : remap)

-- | Deduplicate identical 'SimdVec' descriptors in one linear pass
-- into dense first-occurrence order with a use-site remap: the
-- returned table holds each distinct descriptor once, and the
-- returned indices map every input position onto its canonical
-- slot.  Output is identical to 'canonVecTable'
-- (See Note [B11 linear primop and vector table validation]).
canonVecTableB11 :: [SimdVec] -> ([SimdVec], [Int])
canonVecTableB11 vecs = (reverse uniqRev, reverse remapRev)
  where
    (_, _, uniqRev, remapRev) = go vecs Map.empty 0 [] []
    go :: [SimdVec]
       -> Map.Map [Word8] Int
       -> Int
       -> [SimdVec]
       -> [Int]
       -> (Map.Map [Word8] Int, Int, [SimdVec], [Int])
    go [] !indexAcc !nextAcc !uniqAcc !remapAcc =
      (indexAcc, nextAcc, uniqAcc, remapAcc)
    go (vec : rest) !indexAcc !nextAcc !uniqAcc !remapAcc =
      case Map.lookup (encodeVec vec) indexAcc of
        Just dense -> go rest indexAcc nextAcc uniqAcc (dense : remapAcc)
        Nothing ->
          go rest
            (Map.insert (encodeVec vec) nextAcc indexAcc)
            (nextAcc + 1)
            (vec : uniqAcc)
            (nextAcc : remapAcc)

-- | Encode one vector instruction: @0xFD@, the sub-opcode, then the
-- shuffle mask or the memarg pair.
encodeVec :: SimdVec -> [Word8]
encodeVec op@(VecShuffle mask) =
  [simdPrefix] ++ L.encodeU32 (vecSubOp op) ++ mask
encodeVec op@(VecLoad align memOff) =
  [simdPrefix] ++ L.encodeU32 (vecSubOp op)
    ++ L.encodeU32 align ++ L.encodeU32 memOff
encodeVec op@(VecStore align memOff) =
  [simdPrefix] ++ L.encodeU32 (vecSubOp op)
    ++ L.encodeU32 align ++ L.encodeU32 memOff
encodeVec op = [simdPrefix] ++ L.encodeU32 (vecSubOp op)

-- | B3 twin of 'encodeVec': one 'BB.Builder' pass, byte-identical
-- output (See Note [B3 WasmGC Runner Perf]).
encodeVecB3 :: SimdVec -> BB.Builder
encodeVecB3 op@(VecShuffle mask) =
  BB.word8 simdPrefix <> foldMap BB.word8 (L.encodeU32 (vecSubOp op)) <> foldMap BB.word8 mask
encodeVecB3 op@(VecLoad align memOff) =
  BB.word8 simdPrefix <> foldMap BB.word8 (L.encodeU32 (vecSubOp op))
    <> foldMap BB.word8 (L.encodeU32 align) <> foldMap BB.word8 (L.encodeU32 memOff)
encodeVecB3 op@(VecStore align memOff) =
  BB.word8 simdPrefix <> foldMap BB.word8 (L.encodeU32 (vecSubOp op))
    <> foldMap BB.word8 (L.encodeU32 align) <> foldMap BB.word8 (L.encodeU32 memOff)
encodeVecB3 op =
  BB.word8 simdPrefix <> foldMap BB.word8 (L.encodeU32 (vecSubOp op))

-- | B3 bytes of one vector instruction (rendered once).
encodeVecBytesB3 :: SimdVec -> [Word8]
encodeVecBytesB3 = BL.unpack . BB.toLazyByteString . encodeVecB3

-- | B3 canonical table: the linear 'canonVecTableB11' single-pass
-- shape under the runner-slice name (See Note [B3 WasmGC Runner Perf]).
canonVecTableB3 :: [SimdVec] -> ([SimdVec], [Int])
canonVecTableB3 = canonVecTableB11

-- | B3 primop table check: the linear 'checkPrimopTableB11'
-- single-pass shape under the runner-slice name
-- (See Note [B3 WasmGC Runner Perf]).
checkPrimopTableB3 :: Either String ()
checkPrimopTableB3 = checkPrimopTableB11

-- | Look one lane-width arithmetic sub-opcode up, refusing anything
-- outside the nine oracle-pinned forms.
arithOfSub :: Word32 -> Either String (VecArith, SimdWidth)
arithOfSub sub
  | sub == 174 = Right (VAdd, W32x4)
  | sub == 177 = Right (VSub, W32x4)
  | sub == 181 = Right (VMul, W32x4)
  | sub == 206 = Right (VAdd, W64x2)
  | sub == 209 = Right (VSub, W64x2)
  | sub == 213 = Right (VMul, W64x2)
  | sub == 240 = Right (VAdd, WF64x2)
  | sub == 241 = Right (VSub, WF64x2)
  | sub == 242 = Right (VMul, WF64x2)
  | otherwise = arrSimdErr ("unknown vector sub-opcode " ++ show sub)

-- | Look one splat sub-opcode up, refusing anything outside the
-- three oracle-pinned forms.
splatOfSub :: Word32 -> Either String SimdWidth
splatOfSub sub
  | sub == 17 = Right W32x4
  | sub == 18 = Right W64x2
  | sub == 20 = Right WF64x2
  | otherwise = arrSimdErr ("unknown vector sub-opcode " ++ show sub)

-- | Decode one shuffle mask: exactly 16 bytes, every lane in
-- @0..31@ (See Note [Shuffle lanes select from 32]).
decodeMaskAt :: ByteString -> Int -> Either String ([Word8], Int)
decodeMaskAt bs off = do
  let end = off + 16
  if end > BS.length bs
    then arrSimdErr "truncated shuffle mask"
    else do
      let mask = [BS.index bs i | i <- [off .. end - 1]]
      checkVec (VecShuffle mask)
      Right (mask, end)

-- | Decode one memarg pair (alignment plus offset).
decodeMemargAt :: ByteString -> Int -> Either String (Word32, Word32, Int)
decodeMemargAt bs off = do
  (align, afterAlign) <- readU32At bs off
  (memOff, next) <- readU32At bs afterAlign
  if align <= 4
    then Right (align, memOff, next)
    else arrSimdErr "v128.load align out of range"

-- | Decode one vector instruction at an offset, failing closed on a
-- wrong prefix, an unknown sub-opcode, an out-of-range lane or
-- alignment, or a truncated immediate.
decodeVecAt :: ByteString -> Int -> Either String (SimdVec, Int)
decodeVecAt bs off = do
  prefix <- atOff bs off
  if prefix /= simdPrefix
    then arrSimdErr ("want SIMD prefix 0xFD, got " ++ show prefix)
    else do
      (sub, afterSub) <- readU32At bs (off + 1)
      if sub == 13
        then do
          (mask, next) <- decodeMaskAt bs afterSub
          Right (VecShuffle mask, next)
        else if sub == 0
          then do
            (align, memOff, next) <- decodeMemargAt bs afterSub
            Right (VecLoad align memOff, next)
          else if sub == 11
            then do
              (align, memOff, next) <- decodeMemargAt bs afterSub
              Right (VecStore align memOff, next)
            else case arithSplat sub of
              Right vec -> Right (vec, afterSub)
              Left err -> Left err
  where
    arithSplat sub = case arithOfSub sub of
      Right (arith, width) -> Right (VecOp arith width)
      Left _arithErr -> case splatOfSub sub of
        Right width -> Right (VecSplat width)
        Left err -> Left err

-- | Decode a whole vector stream, refusing trailing bytes.
decodeVecAll :: ByteString -> Either String [SimdVec]
decodeVecAll bs = go 0
  where
    go pos
      | pos == BS.length bs = Right []
      | pos > BS.length bs = arrSimdErr "trailing bytes in vector stream"
      | otherwise = do
          (op, next) <- decodeVecAt bs pos
          ops <- go next
          Right (op : ops)

-- ---------------------------------------------------------------------------
-- Probe module assembler (external validators only)
-- ---------------------------------------------------------------------------

-- | The exported probe function name.
probeFuncName :: String
probeFuncName = "f"

-- | The value the probe function returns: @4 + 40 + 0 = 44@ (the
-- doubled round-trip lane, the copied array lane, and the null arm
-- of the @br_on_null@ guard).
probeExpected :: Int
probeExpected = 44

-- | The first probe constant: lanes @1..16@.
probeC1 :: [Word8]
probeC1 = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16]

-- | The second probe constant: lanes @16..1@.
probeC2 :: [Word8]
probeC2 = [16, 15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1]

-- | The probe shuffle mask: even lanes from the first operand, odd
-- lanes from the second operand (every lane in @0..31@).
probeMask :: [Word8]
probeMask = [0, 16, 1, 17, 2, 18, 3, 19, 4, 20, 5, 21, 6, 22, 7, 23]

-- | The probe round-trip constant: lane @0@ carries @2@, the value
-- the probe returns through @v128.store@\/@v128.load@.
probeC3 :: [Word8]
probeC3 = 2 : replicate 15 0

-- | Encode one @v128.const@: the @0xFD@ prefix, sub-opcode 12, then
-- the 16 lane bytes.
probeConstV128 :: [Word8] -> [Word8]
probeConstV128 lanes = [simdPrefix, 0x0C] ++ lanes

-- | Frame one section payload as @id + u32 length + payload@.
frameSection :: Word8 -> [Word8] -> [Word8]
frameSection sid payload =
  [sid] ++ L.encodeU32 (fromIntegral (length payload)) ++ payload

-- | The probe function body: allocate a 4-lane @i8@ array, set lane
-- 1 to 40, copy lanes @0..1@ over lanes @2..3@ (forward overlap),
-- shuffle two constants, round-trip a constant through linear
-- memory, double the loaded lane, add the result to array lane 1,
-- then add the null arm (@0@) of a
-- @br_on_null@ guard over @ref.null extern@.  Every array and vector
-- instruction rides the slice's own encoders.
probeBody :: [Word8]
probeBody =
  [0x41, 0x04]
    ++ encodeArrayOp (ArrNewDefault 1)
    ++ [0x21, 0x00]
    ++ [0x20, 0x00, 0x41, 0x01, 0x41, 0x28]
    ++ encodeArrayOp (ArrSet 1)
    ++ [0x20, 0x00, 0x41, 0x02, 0x20, 0x00, 0x41, 0x00, 0x41, 0x02]
    ++ encodeArrayOp (ArrCopy 1 1)
    ++ probeConstV128 probeC1
    ++ probeConstV128 probeC2
    ++ encodeVec (VecShuffle probeMask)
    ++ [0x1A]
    ++ [0x41, 0x10]
    ++ probeConstV128 probeC3
    ++ encodeVec (VecStore 2 0)
    ++ [0x41, 0x10]
    ++ encodeVec (VecLoad 2 0)
    ++ probeConstV128 probeC3
    ++ encodeVec (VecOp VAdd W32x4)
    -- Lane 0 is read back with the Slice 13
    -- @i32x4.extract_lane_u@ encoding (@0x1B@ = 27,
    -- oracle-executed) so this slice does not re-emit lane extract
    -- immediates.
    ++ [0xFD, 0x1B, 0x00]
    ++ [0x20, 0x00, 0x41, 0x01]
    ++ encodeArrayOp (ArrGetU 1)
    ++ [0x6A]
    ++ [0x02, 0x7F, 0x02, 0x40, 0xD0, 0x6F]
    ++ encodeBranch (BrOnNull 0)
    -- The null arm carries no value: the operand is @ref.null
    -- extern@, so the branch forwards the statically-null bottom
    -- reference (nothing to drop).  The fallthrough keeps the
    -- non-null reference and drops it before pushing @2@.
    ++ [0x1A, 0x41, 0x02, 0x0C, 0x01, 0x0B, 0x41, 0x00, 0x0B]
    ++ [0x6A]

-- | Assemble the probe module: the magic and version, then the
-- type, function, memory, export, and code sections in ascending
-- section-id order.  Type index 0 is @() -> (i32)@ and type index 1
-- is @array (mut i8)@, each in its own single-subtype group per the
-- canonical pipeline convention.
assembleArraySimdProbe :: ByteString
assembleArraySimdProbe = BS.pack (magic ++ version ++ sections)
  where
    funcRec = [0x4E] ++ L.encodeU32 1 ++ [0x60, 0x00, 0x01, 0x7F]
    arrayRec = [0x4E] ++ L.encodeU32 1 ++ [0x5E, 0x78, 0x01]
    typePayload = L.encodeU32 2 ++ funcRec ++ arrayRec
    funcPayload = L.encodeU32 1 ++ [0x00]
    memPayload = L.encodeU32 1 ++ [0x00, 0x01]
    exportPayload =
      L.encodeU32 1 ++ L.encodeU32 (fromIntegral (length probeFuncName))
        ++ map (fromIntegral . fromEnum) probeFuncName
        ++ [0x00] ++ L.encodeU32 0
    localsBytes = L.encodeU32 1 ++ [0x01, 0x63, 0x01]
    inner = localsBytes ++ probeBody ++ [0x0B]
    codePayload =
      L.encodeU32 1 ++ L.encodeU32 (fromIntegral (length inner)) ++ inner
    sections =
      frameSection 1 typePayload
        ++ frameSection 3 funcPayload
        ++ frameSection 5 memPayload
        ++ frameSection 7 exportPayload
        ++ frameSection 10 codePayload
    magic = [0x00, 0x61, 0x73, 0x6D]
    version = [0x01, 0x00, 0x00, 0x00]
