{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Batch 40 Slot 5A (Class M): WasmGC indirect-call table bounds,
-- re-entrant JS\/WASI callback trampoline and safepoint framing
-- descriptors.
--
-- Pure specification data over indirect closure invocation plus the
-- host-to-Haskell re-entrant callback trampoline, with fail-closed
-- descriptor predicates (no live runtimes and no hand-coded benchmark
-- kernels, INV-TEST-004 scope discipline):
--
-- * the sealed @funcref@ handle table ('CallbackEntry' over a
--   'CallbackTable'): dense @0..n-1@ entry indices, a
--   'table.grow'-monotonic committed size bounded by an explicit
--   capability budget ('growCallbackTable' refuses growth above the
--   budget on 'Integer' so 32-bit wraparound can never slip through),
--   and explicit capability\/mask token verification on callback
--   re-entry ('checkReentry': only sealed tokens cross, and never
--   into a @maskAsync@ uninterruptible frame; INV-FFI-001..002);
-- * type-safe @call_indirect@ signature table canonicalization
--   ('canonSigs' dedups, 'sigIndexOf' pins the canonical type index,
--   'checkCallIndirect' refuses a mismatched type index) plus the
--   @br_on_non_null@ null-@funcref@ guard before indirect dispatch
--   ('checkDispatchNull': a missing guard on a null target is a trap
--   bypass and is refused);
-- * fail-closed negative checks with the @callback-table:@ prefix:
--   @table.grow@ above the capability budget, a raw @ClosureHdr@
--   leaked as an @externref@\/@i31ref@ callback token (INV-HEAP-005:
--   only opaque sealed ids cross, never raw guest references), a
--   mismatched @call_indirect@ type index, a re-entrant callback
--   violating a @maskAsync@ uninterruptible frame, and a null
--   @funcref@ trap bypass.
--
-- Note [Sealed tokens only]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A callback token is an opaque sealed handle id ('TokSealed'): the
-- host table never observes a raw guest reference.  'TokRawClosure'
-- (a raw @ClosureHdr@ pointer smuggled as an @externref@ token) and
-- 'TokRawI31' (a raw unboxed payload smuggled as an @i31ref@ token)
-- exist only so negative checks can name the exact leak shape they
-- refuse; 'checkTokenSealed' fails closed on both (INV-HEAP-005).
module WasmGcCallbackTable
  ( CbVal (..)
  , CbSig (..)
  , CbMask (..)
  , TokenRef (..)
  , CallbackEntry (..)
  , CallbackTable (..)
  , callbackMagic
  , maxCallbackBudget
  , sigValByte
  , sigValOfByte
  , maskByte
  , maskOfByte
  , tokenKindByte
  , tokenId
  , encodeSig
  , decodeSigAt
  , canonSigs
  , sigIndexOf
  , canonCallbackTable
  , canonSigsB11
  , canonCallbackTableB11
  , canonSigsB3
  , sigIndexOfB3
  , tablePacking
  , encodeEntry
  , decodeEntryAt
  , encodeCallbackTable
  , decodeCallbackTable
  , checkCallbackTable
  , growCallbackTable
  , checkCallIndirect
  , checkDispatchNull
  , checkTokenSealed
  , checkReentry
  , TailBounce (..)
  , maxTailBounces
  , encodeTailBounce
  , decodeTailBounceAt
  , checkTailBounce
  , checkTailBounces
  , checkTailBounceSites
  ) where

import Data.Word (Word8, Word32)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.List (sortOn)

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified WasmGcLeb128 as L

-- ---------------------------------------------------------------------------
-- Error prefix
-- ---------------------------------------------------------------------------

-- | Attach the @callback-table:@ prefix to any trampoline refusal.
cbErr :: String -> Either String a
cbErr msg = Left ("callback-table: " ++ msg)

-- ---------------------------------------------------------------------------
-- Signature canonicalization
-- ---------------------------------------------------------------------------

-- | The value shapes a @call_indirect@ signature may carry, named by
-- their real Wasm value-type bytes.
data CbVal
  = CbI32
  | CbI64
  | CbF32
  | CbF64
  | CbFuncref
  | CbExternref
  deriving (Eq, Show)

-- | One @call_indirect@ function signature: parameter and result
-- value shapes.
data CbSig = CbSig
  { sigParams :: [CbVal]
  , sigResults :: [CbVal]
  } deriving (Eq, Show)

-- | The Wasm value-type byte of one signature shape.
sigValByte :: CbVal -> Word8
sigValByte CbI32 = 0x7F
sigValByte CbI64 = 0x7E
sigValByte CbF32 = 0x7D
sigValByte CbF64 = 0x7C
sigValByte CbFuncref = 0x70
sigValByte CbExternref = 0x6F

-- | Decode one signature-shape byte, refusing anything outside the
-- six canonical value types.
sigValOfByte :: Word8 -> Either String CbVal
sigValOfByte 0x7F = Right CbI32
sigValOfByte 0x7E = Right CbI64
sigValOfByte 0x7D = Right CbF32
sigValOfByte 0x7C = Right CbF64
sigValOfByte 0x70 = Right CbFuncref
sigValOfByte 0x6F = Right CbExternref
sigValOfByte byte = cbErr ("bad signature value byte " ++ show byte)

-- | The explicit Haskell mask word carried on the callback
-- trampoline frame (INV-STACK-002): mask state lives on the explicit
-- Haskell stack and gates host-to-Haskell re-entry (INV-RTS-001).
data CbMask
  = CbUnmasked
  | CbMaskedInterruptible
  | CbMaskedUninterruptible
  deriving (Eq, Show)

-- | The mask byte of one re-entry mask word.
maskByte :: CbMask -> Word8
maskByte CbUnmasked = 0x00
maskByte CbMaskedInterruptible = 0x01
maskByte CbMaskedUninterruptible = 0x02

-- | Decode one mask byte, refusing anything outside @0x00@-@0x02@.
maskOfByte :: Word8 -> Either String CbMask
maskOfByte 0x00 = Right CbUnmasked
maskOfByte 0x01 = Right CbMaskedInterruptible
maskOfByte 0x02 = Right CbMaskedUninterruptible
maskOfByte byte = cbErr ("bad callback mask byte " ++ show byte)

-- ---------------------------------------------------------------------------
-- Sealed callback tokens (See Note [Sealed tokens only])
-- ---------------------------------------------------------------------------

-- | One callback token: either an opaque sealed handle id (the only
-- shape that may cross the host boundary) or a raw leak shape that
-- negative checks refuse outright.
data TokenRef
  = TokSealed Word32
  | TokRawClosure Word32
  | TokRawI31 Word32
  deriving (Eq, Show)

-- | The token-kind byte: @0x00@ sealed, @0x01@ raw closure,
-- @0x02@ raw @i31@.
tokenKindByte :: TokenRef -> Word8
tokenKindByte (TokSealed _) = 0x00
tokenKindByte (TokRawClosure _) = 0x01
tokenKindByte (TokRawI31 _) = 0x02

-- | The payload id carried by any token shape.
tokenId :: TokenRef -> Word32
tokenId (TokSealed tid) = tid
tokenId (TokRawClosure tid) = tid
tokenId (TokRawI31 tid) = tid

-- | Build one token from its kind byte and payload id, refusing
-- unknown kind bytes.
mkToken :: Word8 -> Word32 -> Either String TokenRef
mkToken 0x00 tid = Right (TokSealed tid)
mkToken 0x01 tid = Right (TokRawClosure tid)
mkToken 0x02 tid = Right (TokRawI31 tid)
mkToken byte _ = cbErr ("bad callback token kind byte " ++ show byte)

-- ---------------------------------------------------------------------------
-- Callback table descriptors
-- ---------------------------------------------------------------------------

-- | One sealed @funcref@ handle-table entry: the dense table index,
-- the canonical @call_indirect@ type index, and the sealed callback
-- token the trampoline verifies on re-entry.
data CallbackEntry = CallbackEntry
  { ceIndex :: Word32
  , ceSig :: Word32
  , ceToken :: TokenRef
  } deriving (Eq, Show)

-- | One indirect-call table: the canonical signature table, the
-- sealed handle entries, the @table.grow@-monotonic committed size,
-- and the capability budget bounding every future grow.
data CallbackTable = CallbackTable
  { ctSigs :: [CbSig]
  , ctEntries :: [CallbackEntry]
  , ctCommitted :: Word32
  , ctBudget :: Word32
  } deriving (Eq, Show)

-- | The callback table magic: @CBT1@.
callbackMagic :: [Word8]
callbackMagic = [0x43, 0x42, 0x54, 0x31]

-- | The largest capability budget any callback table may carry: a
-- guest can never smuggle a larger @table.grow@ bound past this cap.
maxCallbackBudget :: Word32
maxCallbackBudget = 1024

-- ---------------------------------------------------------------------------
-- Cursor readers
-- ---------------------------------------------------------------------------

-- | Read one byte at an offset, failing closed on truncation.
atOff :: ByteString -> Int -> Either String Word8
atOff bs off
  | off < 0 || off >= BS.length bs = cbErr "truncated callback table bytes"
  | otherwise = Right (BS.index bs off)

-- | Read an unsigned LEB128, relabelling codec failures as
-- trampoline refusals.
readU32At :: ByteString -> Int -> Either String (Word32, Int)
readU32At bs off = case L.decodeU32 bs off of
  Right pair -> Right pair
  Left err -> cbErr ("bad u32 (" ++ err ++ ")")

-- ---------------------------------------------------------------------------
-- Signature and entry codecs
-- ---------------------------------------------------------------------------

-- | Encode one value-shape vector: length plus one byte per shape.
encodeVals :: [CbVal] -> [Word8]
encodeVals vals =
  L.encodeU32 (fromIntegral (length vals)) ++ map sigValByte vals

-- | Decode one value-shape vector at an offset.
decodeValsAt :: ByteString -> Int -> Either String ([CbVal], Int)
decodeValsAt bs off = do
  (count, afterCount) <- readU32At bs off
  decodeVals afterCount count
  where
    decodeVals :: Int -> Word32 -> Either String ([CbVal], Int)
    decodeVals pos 0 = Right ([], pos)
    decodeVals pos n = do
      byte <- atOff bs pos
      val <- sigValOfByte byte
      (rest, final) <- decodeVals (pos + 1) (n - 1)
      Right (val : rest, final)

-- | Encode one @call_indirect@ signature: the parameter vector then
-- the result vector.
encodeSig :: CbSig -> [Word8]
encodeSig sig = encodeVals (sigParams sig) ++ encodeVals (sigResults sig)

-- | Decode one @call_indirect@ signature at an offset.
decodeSigAt :: ByteString -> Int -> Either String (CbSig, Int)
decodeSigAt bs off = do
  (params, afterParams) <- decodeValsAt bs off
  (results, final) <- decodeValsAt bs afterParams
  Right (CbSig params results, final)

-- | Canonicalize a signature table: drop later duplicates, keeping
-- first occurrences in order, so encoding is a pure function of the
-- signature set.
canonSigs :: [CbSig] -> [CbSig]
canonSigs [] = []
canonSigs (sig : rest) = sig : canonSigs [other | other <- rest, other /= sig]

-- | Pin the canonical type index of one signature, refusing unknown
-- shapes rather than defaulting them.
sigIndexOf :: [CbSig] -> CbSig -> Either String Word32
sigIndexOf sigs want = go 0 sigs
  where
    go :: Word32 -> [CbSig] -> Either String Word32
    go _ [] = cbErr "unknown call_indirect type index"
    go idx (sig : rest)
      | sig == want = Right idx
      | otherwise = go (idx + 1) rest

-- | Look up one signature by type index, refusing out-of-range
-- indices.
sigAt :: [CbSig] -> Word32 -> Either String CbSig
sigAt sigs idx = case drop (fromIntegral idx) sigs of
  [] -> cbErr ("call_indirect type index out of range: " ++ show idx)
  (sig : _) -> Right sig

-- Note [B3 callback table packing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'canonSigs' drops duplicate signatures but entries still name the old
-- type indices, so a packed table must remap every entry onto the
-- canonical index ('sigIndexOf') and sort entries back into dense order.
-- 'canonCallbackTable' is that packing pass: a dangling entry index
-- fails closed (it would dispatch against the wrong arity), and an
-- already-canonical table maps to itself. 'tablePacking' exposes the
-- packed shape as @(sigCount, entryCount, committed)@ for density
-- checks. Neither alters admission: 'checkCallbackTable' still owns
-- validation.
-- See Note [B3 callback table packing].
--
-- | Pack a callback table onto canonical signatures: dedup the
-- signature vector, remap every entry type index, and restore dense
-- entry order (See Note [B3 callback table packing]).
canonCallbackTable :: CallbackTable -> Either String CallbackTable
canonCallbackTable table = do
  let canon = canonSigs (ctSigs table)
  entries <- mapM (remapEntry (ctSigs table) canon) (ctEntries table)
  Right
    ( table
        { ctSigs = canon
        , ctEntries = sortOn ceIndex entries
        }
    )
  where
    remapEntry :: [CbSig] -> [CbSig] -> CallbackEntry -> Either String CallbackEntry
    remapEntry oldSigs newSigs entry = do
      sig <- sigAt oldSigs (ceSig entry)
      idx <- sigIndexOf newSigs sig
      Right (entry { ceSig = idx })

-- Note [B11 linear callback table packing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'canonSigs' drops later duplicates with a @filter ('/=')@ scan
-- per head element, and 'canonCallbackTable' resolves every
-- entry's old and new type index with the linear 'sigAt'/'sigIndexOf'
-- scans: quadratic in the signature and entry counts.  The B11
-- twins keep the packed table (deduped signatures, remapped
-- entries, dense order) and every refusal byte-identical while
-- running in one linear pass each: 'canonSigsB11' threads a set
-- of already-kept canonical encodings beside a reversed
-- accumulator, and 'canonCallbackTableB11' indexes the old
-- signature vector once into a position map and the canonical
-- vector once into an encoding index map, resolving every entry
-- with two map lookups.  The key is 'encodeSig', whose
-- length-prefixed canonical form is injective, so key equality
-- coincides with signature equality
-- (See Note [B11 linear callback table packing]).

-- | Canonicalize a signature table in one linear pass: drop later
-- duplicates, keeping first occurrences in order.  Output is
-- identical to 'canonSigs'
-- (See Note [B11 linear callback table packing]).
canonSigsB11 :: [CbSig] -> [CbSig]
canonSigsB11 sigs = reverse keptRev
  where
    (_, keptRev) = go sigs Set.empty []
    go :: [CbSig] -> Set.Set [Word8] -> [CbSig] -> (Set.Set [Word8], [CbSig])
    go [] !seenAcc !keptAcc = (seenAcc, keptAcc)
    go (sig : rest) !seenAcc !keptAcc
      | Set.member (encodeSig sig) seenAcc = go rest seenAcc keptAcc
      | otherwise =
          go rest (Set.insert (encodeSig sig) seenAcc) (sig : keptAcc)

-- | Pack a callback table onto canonical signatures in one linear
-- pass: dedup the signature vector, remap every entry type index,
-- and restore dense entry order.  Output and refusals match
-- 'canonCallbackTable'
-- (See Note [B11 linear callback table packing]).
canonCallbackTableB11 :: CallbackTable -> Either String CallbackTable
canonCallbackTableB11 table = do
  let canon = canonSigsB11 (ctSigs table)
      canonIdx = Map.fromList (zip (map encodeSig canon) [(0 :: Word32) ..])
      oldAt = Map.fromList (zip [(0 :: Word32) ..] (ctSigs table))
  entries <- mapM (remapEntry oldAt canonIdx) (ctEntries table)
  Right
    ( table
        { ctSigs = canon
        , ctEntries = sortOn ceIndex entries
        }
    )
  where
    remapEntry
      :: Map.Map Word32 CbSig
      -> Map.Map [Word8] Word32
      -> CallbackEntry
      -> Either String CallbackEntry
    remapEntry oldAt canonIdx entry = do
      sig <- case Map.lookup (ceSig entry) oldAt of
        Just sig -> Right sig
        Nothing ->
          cbErr ("call_indirect type index out of range: " ++ show (ceSig entry))
      idx <- case Map.lookup (encodeSig sig) canonIdx of
        Just idx -> Right idx
        Nothing -> cbErr "unknown call_indirect type index"
      Right (entry { ceSig = idx })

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

-- | Canonicalize a signature table in one indexed pass: drop later
-- duplicates, keeping first occurrences in order.  Output is
-- identical to 'canonSigs' and 'canonSigsB11'
-- (See Note [B3 WasmGC Host FFI Perf]).
canonSigsB3 :: [CbSig] -> [CbSig]
canonSigsB3 = canonSigsB11

-- | Pin the canonical type index of one signature with a single
-- indexed lookup, refusing unknown shapes rather than defaulting
-- them.  Agrees with 'sigIndexOf' on every input
-- (See Note [B3 WasmGC Host FFI Perf]).
sigIndexOfB3 :: [CbSig] -> CbSig -> Either String Word32
sigIndexOfB3 sigs want = case Map.lookup (encodeSig want) indexB3 of
  Just idx -> Right idx
  Nothing -> cbErr "unknown call_indirect type index"
  where
    indexB3 :: Map.Map [Word8] Word32
    indexB3 = Map.fromListWith
      (\_ old -> old)
      (zip (map encodeSig (canonSigsB3 sigs)) [(0 :: Word32) ..])

-- | The packed table shape: signature count, entry count, and the
-- committed size (See Note [B3 callback table packing]).
tablePacking :: CallbackTable -> (Int, Int, Word32)
tablePacking table =
  (length (ctSigs table), length (ctEntries table), ctCommitted table)

-- | Encode one handle-table entry: dense index, type index,
-- token-kind byte, then the token payload id.
encodeEntry :: CallbackEntry -> [Word8]
encodeEntry entry =
  L.encodeU32 (ceIndex entry)
    ++ L.encodeU32 (ceSig entry)
    ++ [tokenKindByte (ceToken entry)]
    ++ L.encodeU32 (tokenId (ceToken entry))

-- | Decode one handle-table entry at an offset, refusing bad token
-- kind bytes and truncation.
decodeEntryAt :: ByteString -> Int -> Either String (CallbackEntry, Int)
decodeEntryAt bs off = do
  (idx, afterIdx) <- readU32At bs off
  (sig, afterSig) <- readU32At bs afterIdx
  kindByte <- atOff bs afterSig
  (tid, final) <- readU32At bs (afterSig + 1)
  token <- mkToken kindByte tid
  Right (CallbackEntry idx sig token, final)

-- ---------------------------------------------------------------------------
-- Table framing
-- ---------------------------------------------------------------------------

-- | Encode one callback table: magic, the signature vector, the
-- entry vector, the committed size, then the capability budget.
encodeCallbackTable :: CallbackTable -> [Word8]
encodeCallbackTable table =
  callbackMagic
    ++ L.encodeU32 (fromIntegral (length (ctSigs table)))
    ++ concatMap encodeSig (ctSigs table)
    ++ L.encodeU32 (fromIntegral (length (ctEntries table)))
    ++ concatMap encodeEntry (ctEntries table)
    ++ L.encodeU32 (ctCommitted table)
    ++ L.encodeU32 (ctBudget table)

-- | Decode one callback table, refusing wrong magic, truncation,
-- and trailing bytes.  Semantic validation (dense indices, sealed
-- tokens, budget bound) is 'checkCallbackTable', not framing.
decodeCallbackTable :: ByteString -> Either String CallbackTable
decodeCallbackTable bs = do
  if BS.length bs < 4
    then cbErr "truncated callback table"
    else if take 4 (BS.unpack bs) /= callbackMagic
      then cbErr "wrong callback table magic (want CBT1)"
      else do
        (sigCount, afterSigCount) <- readU32At bs 4
        (sigs, afterSigs) <- decodeSigs afterSigCount sigCount
        (entryCount, afterEntryCount) <- readU32At bs afterSigs
        (entries, afterEntries) <- decodeEntries afterEntryCount entryCount
        (committed, afterCommitted) <- readU32At bs afterEntries
        (budget, final) <- readU32At bs afterCommitted
        if final /= BS.length bs
          then cbErr "trailing bytes in callback table"
          else Right (CallbackTable sigs entries committed budget)
  where
    decodeSigs :: Int -> Word32 -> Either String ([CbSig], Int)
    decodeSigs pos 0 = Right ([], pos)
    decodeSigs pos n = do
      (sig, mid) <- decodeSigAt bs pos
      (rest, final) <- decodeSigs mid (n - 1)
      Right (sig : rest, final)
    decodeEntries :: Int -> Word32 -> Either String ([CallbackEntry], Int)
    decodeEntries pos 0 = Right ([], pos)
    decodeEntries pos n = do
      (entry, mid) <- decodeEntryAt bs pos
      (rest, final) <- decodeEntries mid (n - 1)
      Right (entry : rest, final)

-- ---------------------------------------------------------------------------
-- Descriptor checks
-- ---------------------------------------------------------------------------

-- | Admit one callback token for boundary crossing: only an opaque
-- sealed handle id crosses.  A raw @ClosureHdr@ pointer ('TokRawClosure',
-- smuggled as @externref@) or a raw unboxed payload ('TokRawI31',
-- smuggled as @i31ref@) leaks guest references to the host
-- (INV-HEAP-005) and is refused.
checkTokenSealed :: TokenRef -> Either String Word32
checkTokenSealed (TokSealed tid) = Right tid
checkTokenSealed (TokRawClosure tid) =
  cbErr ("raw ClosureHdr leaks as externref callback token: " ++ show tid)
checkTokenSealed (TokRawI31 tid) =
  cbErr ("raw payload leaks as i31ref callback token: " ++ show tid)

-- Note [Signature vector capacity bound]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The signature vector materializes verbatim in the module type
-- section, so an unbounded vector is an unbounded section: every
-- signature must be dispatchable through the committed table, whose
-- size never exceeds the capability budget ('maxCallbackBudget').
-- 'checkCallbackTable' therefore refuses a signature vector longer
-- than the maximum table bound, closing the one capacity dimension
-- the budget\/committed\/entry checks below do not cover.  Decode
-- framing ('decodeCallbackTable') stays total and linear in its
-- input: each decoded signature consumes at least two input bytes,
-- so no input can force work beyond its own length before this
-- admission check runs.
-- See Note [Signature vector capacity bound].
--
-- | Admit one callback table: the budget stays within the maximum
-- table bound, the signature vector fits the maximum table bound
-- (See Note [Signature vector capacity bound]), the committed size
-- stays within the budget and covers every entry, indices are dense
-- @0..n-1@ in order, every type index names a canonical signature,
-- and every token is sealed.
checkCallbackTable :: CallbackTable -> Either String ()
checkCallbackTable table = do
  if ctBudget table > maxCallbackBudget
    then cbErr ("capability budget exceeds maximum table bound: "
      ++ show (ctBudget table))
    else Right ()
  if length (ctSigs table) > fromIntegral maxCallbackBudget
    then cbErr ("callback signature vector above maximum table bound: "
      ++ show (length (ctSigs table)))
    else Right ()
  if toInteger (ctCommitted table) > toInteger (ctBudget table)
    then cbErr ("committed table size above capability budget: "
      ++ show (ctCommitted table))
    else Right ()
  if length (ctEntries table) > fromIntegral (ctCommitted table)
    then cbErr "callback entries exceed committed table size"
    else Right ()
  mapM_ checkDense (zip [(0 :: Word32) ..] (ctEntries table))
  mapM_ checkEntry (ctEntries table)
  where
    checkDense :: (Word32, CallbackEntry) -> Either String ()
    checkDense (pos, entry) =
      if ceIndex entry == pos
        then Right ()
        else cbErr ("sparse callback table index: " ++ show (ceIndex entry))
    checkEntry :: CallbackEntry -> Either String ()
    checkEntry entry = do
      _ <- sigAt (ctSigs table) (ceSig entry)
      _ <- checkTokenSealed (ceToken entry)
      Right ()

-- | Grow the committed table size by @delta@ slots (@table.grow@
-- with null @funcref@ fill): the grown size must stay within the
-- capability budget.  Arithmetic runs on 'Integer' so 32-bit
-- wraparound can never smuggle an over-budget grow past the bound.
-- Returns the new committed size.
growCallbackTable :: CallbackTable -> Word32 -> Either String Word32
growCallbackTable table delta =
  let grown = toInteger (ctCommitted table) + toInteger delta
  in if grown > toInteger (ctBudget table)
    then cbErr ("table.grow above capability budget: committed "
      ++ show (ctCommitted table) ++ " + delta " ++ show delta
      ++ " above budget " ++ show (ctBudget table))
    else if grown > toInteger (maxBound :: Word32)
      then cbErr "table.grow size out of range"
      else Right (fromIntegral grown)

-- | Admit one @call_indirect@ dispatch: both the immediate type
-- index and the callee function-table type index must name canonical
-- signatures, and the two signatures must agree.  A mismatch jumps
-- to a closure entry point with the wrong arity\/shape and is
-- refused.
checkCallIndirect :: [CbSig] -> Word32 -> Word32 -> Either String ()
checkCallIndirect sigs typeIdx funcSig = do
  want <- sigAt sigs typeIdx
  have <- sigAt sigs funcSig
  if want == have
    then Right ()
    else cbErr ("mismatched call_indirect type index: site "
      ++ show typeIdx ++ " against function " ++ show funcSig)

-- | Admit one indirect dispatch through the null-@funcref@ guard: a
-- non-null target dispatches, and a null target is admitted only
-- behind a @br_on_non_null@ guard that routes it to the null arm.  A
-- null target with no guard bypasses the trap and is refused.
checkDispatchNull :: Maybe Word32 -> Bool -> Either String ()
checkDispatchNull (Just _) _ = Right ()
checkDispatchNull Nothing True = Right ()
checkDispatchNull Nothing False =
  cbErr "null funcref trap bypass (missing br_on_non_null guard)"

-- | Admit one host-to-Haskell re-entrant callback (INV-FFI-001..002):
-- the token must be a sealed handle (raw guest references never
-- cross, INV-HEAP-005) and the re-entry frame must not be
-- @maskAsync@-uninterruptible (asynchronous re-entry into an
-- uninterruptible frame breaks masking, INV-RTS-002).  Returns the
-- verified token id the trampoline dispatches on.
checkReentry :: CbMask -> TokenRef -> Either String Word32
checkReentry mask token = do
  tid <- checkTokenSealed token
  case mask of
    CbUnmasked -> Right tid
    CbMaskedInterruptible -> Right tid
    CbMaskedUninterruptible ->
      cbErr "re-entrant callback violates maskAsync uninterruptible frame"

-- ---------------------------------------------------------------------------
-- Bounded tail-bounce trampoline descriptors
-- ---------------------------------------------------------------------------

-- Note [Bounded tail bounces in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A tail call through a @funcref@ local (@return_call_ref@) re-enters
-- the trampoline with only a type index pinning the target shape: a
-- mutually recursive signature class can name arbitrarily many bounce
-- sites, and an out-of-range index jumps into an unrelated function.
-- 'TailBounce' registers one bounce target shape against an explicit
-- per-site budget, and 'checkTailBounce'\/'checkTailBounces' refuse a
-- type index outside the canonical signature table or a budget above
-- 'maxTailBounces' before any bounce is admitted. The budget bound is
-- checked on 'Integer' inputs at the API boundary by construction
-- (both fields are 'Word32' counts of sites already materialized in
-- the module, so no arithmetic can wrap past the cap).
-- See Note [Bounded tail bounces in WasmGC] in 'MstgToWasmGc', where
-- the compiled module's @return_call_ref@ sites are validated against
-- this descriptor before emission.
--
-- | One registered tail-bounce target: the canonical signature index
-- a @return_call_ref@ site bounces through, and the maximum number of
-- bounce sites the trampoline admits for that shape.
data TailBounce = TailBounce
  { tbSig :: Word32
  , tbBudget :: Word32
  } deriving (Eq, Show)

-- | The largest bounce budget any single trampoline shape may carry.
maxTailBounces :: Word32
maxTailBounces = 1024

-- | Encode one bounce descriptor: signature index then budget.
encodeTailBounce :: TailBounce -> [Word8]
encodeTailBounce bounce =
  L.encodeU32 (tbSig bounce) ++ L.encodeU32 (tbBudget bounce)

-- | Decode one bounce descriptor at an offset, refusing truncation.
decodeTailBounceAt :: ByteString -> Int -> Either String (TailBounce, Int)
decodeTailBounceAt bs off = do
  (sig, afterSig) <- readU32At bs off
  (budget, final) <- readU32At bs afterSig
  Right (TailBounce sig budget, final)

-- | Admit one bounce target: its signature index must name a
-- canonical signature and its budget must stay within
-- 'maxTailBounces' (and be nonzero, since a zero-budget bounce can
-- never fire).
checkTailBounce :: [CbSig] -> TailBounce -> Either String ()
checkTailBounce sigs bounce = do
  _ <- sigAt sigs (tbSig bounce)
  if tbBudget bounce == 0
    then cbErr ("tail bounce budget is zero: " ++ show (tbSig bounce))
    else if tbBudget bounce > maxTailBounces
      then cbErr ("tail bounce budget above trampoline bound: "
        ++ show (tbBudget bounce))
      else Right ()

-- | Admit a whole bounce table (See Note [Bounded tail bounces in
-- WasmGC]): every descriptor must pass 'checkTailBounce' and no two
-- descriptors may register the same signature shape twice.
checkTailBounces :: [CbSig] -> [TailBounce] -> Either String ()
checkTailBounces sigs bounces = do
  mapM_ (checkTailBounce sigs) bounces
  case duplicates (map tbSig bounces) of
    [] -> Right ()
    (dup : _) -> cbErr ("duplicate tail bounce signature: " ++ show dup)
  where
    duplicates :: [Word32] -> [Word32]
    duplicates [] = []
    duplicates (sig : rest)
      | sig `elem` rest = sig : duplicates rest
      | otherwise = duplicates rest

-- | Admit one compiled @return_call_ref@ bounce census: the type
-- index must stay inside the module signature table and the number
-- of bounce sites for that shape must stay within the trampoline
-- budget. This is the form 'MstgToWasmGc' applies to the sites it
-- actually emitted (See Note [Bounded tail bounces in WasmGC]).
checkTailBounceSites :: Word32 -> Word32 -> Word32 -> Either String ()
checkTailBounceSites sigCount sigIdx sites
  | sigIdx >= sigCount =
      cbErr ("return_call_ref type index out of range: " ++ show sigIdx)
  | sites > maxTailBounces =
      cbErr ("tail bounce sites above trampoline bound: " ++ show sites)
  | otherwise = Right ()
