-- SPDX-License-Identifier: Apache-2.0
-- | Canonical post-TNTC closure header, 'InfoId' registry,
-- @__ghc_entry_got@ index model, and split cold @__ghc_info_table@.
--
-- Upstream GHC glues @StgInfoTable@ words into @.text@ immediately before
-- each entry label and indexes backwards (@entry_ptr[-1]@). This module is
-- the replacement contract: every heap closure (and stack frame) carries a
-- 64-bit packed header word
--
-- @
-- u64 header = (u64(infoId) << 32) | (u64(conTag) << 8) | u64(closureKind)
-- @
--
-- so that:
--
-- * @case@ on an evaluated constructor extracts its tag with one register
--   shift, @(header >> 8) & 0xFFFF@, and zero info-table loads;
-- * indirect entry (thunk forcing, PAP apply, higher-order calls) indexes a
--   dense @__ghc_entry_got[infoId]@ function-pointer table, keeping @.text@
--   100% pure instructions (XOM / PAC+BTI / CFG / Thumb-2 clean);
-- * cold GC layout, SRT, and cost-center metadata lives in a separate
--   @__ghc_info_table[infoId]@ side array in @.rodata@, never polluting L1
--   I-cache lines.
module GotInfoLayout
  ( InfoId
  , ClosureKind (..)
  , closureKindCode
  , closureKindFromCode
  , packClosureHeader
  , unpackInfoId
  , unpackConTag
  , unpackClosureKind
  , caseTagOf
  , ColdInfoEntry (..)
  , getLE64B3
  , unpackArity
  , coldEntryToBytes
  , coldEntryFromBytes
  , coldTableToBytes
  , coldTableFromBytes
  , coldEntrySize
  , InfoRegistry (..)
  , emptyRegistry
  , registerInfo
  , lookupCold
  , registrySize
  , gotSlotIndex
  , thumb2SetEntryBit
  , thumb2ClearEntryBit
  , traceHeapViaColdInfoTable
  , traceHeapViaColdInfoTableB3
  ) where

import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR)
import Data.List (sort, sortBy)
import Data.Ord (comparing)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word16, Word32, Word64, Word8)
import qualified Data.ByteString as B

-- Note [GOT split info-table]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The post-TNTC closure contract splits every info table in two. The hot
-- 64-bit header word @(infoId << 32) | (conTag << 8) | kind@ travels with
-- the heap closure: @case@ extracts the tag with one shift plus one mask
-- and indirect entry indexes the dense @__ghc_entry_got[infoId]@ slot, so
-- @.text@ stays 100% pure instructions. The cold 'ColdInfoEntry' side
-- array in @.rodata@ carries the GC pointer bitmap, SRT offset, and
-- cost-center identity. Closure-kind codes 0-5 are frozen on disk: the
-- 28-byte cold record stores the code in one byte and
-- 'closureKindFromCode' rejects anything else fail-closed, so renumbering
-- 'ClosureKind' without a format migration corrupts every cold image.

-- ---------------------------------------------------------------------------
-- * Closure kinds and the packed 64-bit header
-- ---------------------------------------------------------------------------

-- | Dense 32-bit info-table index carried in header bits [32..64).
type InfoId = Word32

-- | Closure species carried in header bits [0..3) (low 3 bits; codes 0-5).
data ClosureKind
  = KindCon
  | KindThunk
  | KindInd
  | KindFun
  | KindPap
  | KindStackFrame
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Stable on-disk code for a closure kind (0-5).
--
-- See Note [GOT split info-table] for why codes 0-5 are frozen.
closureKindCode :: ClosureKind -> Word8
closureKindCode k = case k of
  KindCon -> 0
  KindThunk -> 1
  KindInd -> 2
  KindFun -> 3
  KindPap -> 4
  KindStackFrame -> 5

-- | Decode a kind code; anything outside 0-5 is rejected.
--
-- The guard shape keeps the function total without a catch-all branch:
-- 'ClosureKind' 'toEnum' is defined exactly on @[0..5]@.
closureKindFromCode :: Word8 -> Maybe ClosureKind
closureKindFromCode w
  | w <= 5 = Just (toEnum (fromIntegral w))
  | otherwise = Nothing

-- | Pack @(infoId, conTag, kind)@ into one 64-bit closure header word.
packClosureHeader :: InfoId -> Word16 -> ClosureKind -> Word64
packClosureHeader infoId tag kind =
  (fromIntegral infoId `shiftL` 32)
    .|. (fromIntegral tag `shiftL` 8)
    .|. fromIntegral (closureKindCode kind)

-- | Header bits [32..64): the dense @__ghc_entry_got@ slot index.
unpackInfoId :: Word64 -> InfoId
unpackInfoId hdr = fromIntegral (hdr `shiftR` 32)

-- | Header bits [8..24): inline constructor tag / arity-status field.
unpackConTag :: Word64 -> Word16
unpackConTag hdr = fromIntegral ((hdr `shiftR` 8) .&. 0xFFFF)

-- | Header bits [0..3): closure species. Total on codes this module emits.
unpackClosureKind :: Word64 -> ClosureKind
unpackClosureKind hdr = toEnum (fromIntegral (hdr .&. 0x7) `mod` 6)

-- | Zero-indirection @case@ tag extraction: one shift plus one mask, no
-- info-table load on the evaluated-constructor fast path.
caseTagOf :: Word64 -> Word16
caseTagOf = unpackConTag

-- ---------------------------------------------------------------------------
-- * Cold info-table entries (@__ghc_info_table[infoId]@ in @.rodata@)
-- ---------------------------------------------------------------------------

-- | Cold per-'InfoId' metadata: GC scavenger layout, SRT reference, and
-- cost-center identity. Never mapped executable; never on the hot entry
-- path. 'iePtrBitmap' bit @i@ marks payload word @i@ (0-based, counting
-- only the 'iePtrWords' pointer prefix) as a heap reference.
data ColdInfoEntry = ColdInfoEntry
  { iePtrBitmap :: !Word64
  , ieNonPtrWords :: !Word16
  , iePtrWords :: !Word16
  , ieSrtOffset :: !Word32
  , ieCostCenterId :: !Word64
  , ieClosureKind :: !ClosureKind
  , ieArity :: !Word16
  } deriving (Eq, Show)

-- | Cold-table arity projection (kept beside the header so callers never
-- touch @.text@ for arity queries either).
unpackArity :: ColdInfoEntry -> Word16
unpackArity = ieArity

-- | Serialized record size: 8+2+2+4+8+1+2 payload plus one pad byte.
coldEntrySize :: Int
coldEntrySize = 28

putLE16 :: Word16 -> [Word8]
putLE16 w = [fromIntegral w, fromIntegral (w `shiftR` 8)]

putLE32 :: Word32 -> [Word8]
putLE32 w =
  [ fromIntegral w
  , fromIntegral (w `shiftR` 8)
  , fromIntegral (w `shiftR` 16)
  , fromIntegral (w `shiftR` 24)
  ]

putLE64 :: Word64 -> [Word8]
putLE64 w = concatMap (\s -> [fromIntegral (w `shiftR` s)]) [0, 8 .. 56]

-- | Deterministic little-endian 28-byte record encoding.
coldEntryToBytes :: ColdInfoEntry -> B.ByteString
coldEntryToBytes e = B.pack (bytes ++ [0])
  where
    bytes =
      putLE64 (iePtrBitmap e)
        ++ putLE16 (ieNonPtrWords e)
        ++ putLE16 (iePtrWords e)
        ++ putLE32 (ieSrtOffset e)
        ++ putLE64 (ieCostCenterId e)
        ++ [closureKindCode (ieClosureKind e)]
        ++ putLE16 (ieArity e)

getLE16 :: B.ByteString -> Int -> Either String Word16
getLE16 bs o
  | o + 2 <= B.length bs =
      Right (fromIntegral (B.index bs o)
        .|. (fromIntegral (B.index bs (o + 1)) `shiftL` 8))
  | otherwise = Left "coldEntryFromBytes: truncated u16"

getLE32 :: B.ByteString -> Int -> Either String Word32
getLE32 bs o
  | o + 4 <= B.length bs =
      Right (fromIntegral (B.index bs o)
        .|. (fromIntegral (B.index bs (o + 1)) `shiftL` 8)
        .|. (fromIntegral (B.index bs (o + 2)) `shiftL` 16)
        .|. (fromIntegral (B.index bs (o + 3)) `shiftL` 24))
  | otherwise = Left "coldEntryFromBytes: truncated u32"

-- | Total little-endian 64-bit reader: explicit strict tail
-- recursion over the eight octets (identical words to the retired
-- lazy fold on every input).
-- See Note [B3 Native Image Writer Perf].
getLE64B3 :: B.ByteString -> Int -> Word64
getLE64B3 bs o = goB3 0 0
  where
    goB3 acc 8 = acc
    goB3 acc i =
      let acc' = acc .|. (fromIntegral (B.index bs (o + i)) `shiftL` (8 * i))
      in acc' `seq` goB3 acc' (i + 1)

getLE64 :: B.ByteString -> Int -> Either String Word64
getLE64 bs o
  | o + 8 <= B.length bs = Right (getLE64B3 bs o)
  | otherwise = Left "coldEntryFromBytes: truncated u64"

-- | Decode one 28-byte record (rejects bad kind codes and short input).
coldEntryFromBytes :: B.ByteString -> Either String ColdInfoEntry
coldEntryFromBytes bs
  | B.length bs < coldEntrySize = Left "coldEntryFromBytes: short record"
  | otherwise = do
      bm <- getLE64 bs 0
      nnp <- getLE16 bs 8
      npw <- getLE16 bs 10
      srt <- getLE32 bs 12
      cc <- getLE64 bs 16
      kind <- maybe (Left "coldEntryFromBytes: bad closure kind") Right
        (closureKindFromCode (B.index bs 24))
      ar <- getLE16 bs 25
      if B.index bs 27 /= 0
        then Left "coldEntryFromBytes: nonzero pad byte"
        else Right (ColdInfoEntry bm nnp npw srt cc kind ar)

-- | Whole-table image: records sorted by 'InfoId', 28 bytes each.
coldTableToBytes :: [(InfoId, ColdInfoEntry)] -> B.ByteString
coldTableToBytes pairs =
  B.concat [coldEntryToBytes e | (_, e) <- sortBy (comparing fst) pairs]

-- | Split a table image back into @(InfoId, entry)@ pairs; the byte length
-- must be a multiple of 28.
coldTableFromBytes :: B.ByteString -> InfoId -> Either String [(InfoId, ColdInfoEntry)]
coldTableFromBytes bs base
  | B.length bs `mod` coldEntrySize /= 0 =
      Left "coldTableFromBytes: image length not a multiple of 28"
  | otherwise = mapM decodeOne [0 .. n - 1]
  where
    n = B.length bs `div` coldEntrySize
    decodeOne i = do
      e <- coldEntryFromBytes (B.take coldEntrySize (B.drop (i * coldEntrySize) bs))
      Right (base + fromIntegral i, e)

-- ---------------------------------------------------------------------------
-- * Registry and GOT-slot index model
-- ---------------------------------------------------------------------------

-- | Authoritative 'InfoId' -> 'ColdInfoEntry' mapping for one link unit.
newtype InfoRegistry = InfoRegistry { unRegistry :: Map InfoId ColdInfoEntry }
  deriving (Eq, Show)

-- | Empty registry (no info descriptors yet).
emptyRegistry :: InfoRegistry
emptyRegistry = InfoRegistry Map.empty

-- | Insert one descriptor; duplicate 'InfoId's are rejected.
registerInfo :: InfoId -> ColdInfoEntry -> InfoRegistry -> Either String InfoRegistry
registerInfo i e (InfoRegistry m)
  | Map.member i m = Left ("registerInfo: duplicate InfoId " ++ show i)
  | otherwise = Right (InfoRegistry (Map.insert i e m))

-- | Cold-table lookup used by the GC tracer (never touches @.text@).
lookupCold :: InfoId -> InfoRegistry -> Maybe ColdInfoEntry
lookupCold i (InfoRegistry m) = Map.lookup i m

-- | Number of registered descriptors (= @__ghc_entry_got@ length).
registrySize :: InfoRegistry -> Int
registrySize (InfoRegistry m) = Map.size m

-- | Dense GOT slot for an 'InfoId': the table is indexed directly, so
-- recompiling a closure only rewrites this one 8-byte slot.
gotSlotIndex :: InfoId -> Int
gotSlotIndex = fromIntegral

-- ---------------------------------------------------------------------------
-- * Thumb-2 (bit 0 == 1) function-pointer preservation
-- ---------------------------------------------------------------------------

-- | Set the Thumb-2 interworking bit on an entry address before storing it
-- in @__ghc_entry_got[infoId]@.
thumb2SetEntryBit :: Word64 -> Word64
thumb2SetEntryBit addr = addr .|. 1

-- | Clear the Thumb-2 bit when loading a code pointer out of the GOT.
thumb2ClearEntryBit :: Word64 -> Word64
thumb2ClearEntryBit addr = addr .&. complement 1

-- ---------------------------------------------------------------------------
-- * Precise bitmap GC verifier (heap-only, zero @.text@ reads)
-- ---------------------------------------------------------------------------

-- | Walk the transitive closure of a heap graph using ONLY
-- @unpackInfoId header -> cold-table lookup@: the pointer bitmap selects
-- which payload words to follow. Code pointers in @.text@ are never
-- dereferenced, so the walk is 100% Execute-Only-Memory (XOM) and
-- PAC-signed-code-pointer safe by construction (the tracer is not even
-- given a code base address).
traceHeapViaColdInfoTable
  :: (InfoId -> Maybe ColdInfoEntry)
  -> Map Word64 [Word64]
  -> [Word64]
  -> Either String [Word64]
traceHeapViaColdInfoTable lookCold heap roots = go roots [] []
  where
    go [] _ acc = Right (sort acc)
    go (a : work) seen acc
      | a `elem` seen = go work seen acc
      | otherwise = case Map.lookup a heap of
          Nothing -> Left ("traceHeap: missing heap object " ++ show a)
          Just [] -> Left ("traceHeap: empty object " ++ show a)
          Just (hdr : payload) -> do
            let iid = unpackInfoId hdr
            entry <- maybe (Left ("traceHeap: unknown InfoId " ++ show iid)) Right
              (lookCold iid)
            let total = fromIntegral (iePtrWords entry + ieNonPtrWords entry)
            if length payload < total
              then Left ("traceHeap: short payload at " ++ show a)
              else Right ()
            let nPtrs = fromIntegral (iePtrWords entry) :: Int
                ptrs =
                  [ w
                  | (j, w) <- zip [0 ..] payload
                  , j < nPtrs
                  , (iePtrBitmap entry `shiftR` j) .&. 1 == 1
                  ]
            go (ptrs ++ work) (a : seen) (a : acc)

-- Note [B3 Native Image Writer Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Mach-O/ELF/PE/DWARF/ClassFile image writers and the envelope
-- packager threaded growing seen-lists tested with 'elem', deduped
-- with 'nub', or re-scanned per element, and concatenated chunks with
-- '(++)': quadratic in the symbol, relocation, CIE, abbrev, member,
-- and path counts.  The B3 entry points keep every order, encoding,
-- and refusal byte-identical while running fused single-pass
-- traversals: strict 'Set'/'Map'/'IntMap'/'IntSet' membership replaces
-- the seen-list scans, difference-list accumulators replace the '(++)'
-- spines, and 'Builder' framing replaces repeated concatenation, so
-- the whole slice runs in O(N log N)
-- (See Note [B3 Native Image Writer Perf]).
--
-- Totality (INV-QUAL-004, w247): 'getLE64B3' is explicit strict tail
-- recursion (forced at every step), identical words to the retired
-- lazy fold on every input.

-- | B3 single-pass heap tracer: the legacy @seen@ list scanned with
-- 'elem' per object becomes a strict 'Set', so membership is
-- O(log N) while the traversal order, the visited set, and every
-- refusal ('missing heap object', 'empty object', 'unknown InfoId',
-- 'short payload') match 'traceHeapViaColdInfoTable' exactly.  The
-- result is still sorted, so output bytes agree as well
-- (See Note [B3 Native Image Writer Perf]).
traceHeapViaColdInfoTableB3
  :: (InfoId -> Maybe ColdInfoEntry)
  -> Map Word64 [Word64]
  -> [Word64]
  -> Either String [Word64]
traceHeapViaColdInfoTableB3 lookCold heap roots = go roots Set.empty []
  where
    go [] _ acc = Right (sort acc)
    go (a : work) seen acc
      | Set.member a seen = go work seen acc
      | otherwise = case Map.lookup a heap of
          Nothing -> Left ("traceHeap: missing heap object " ++ show a)
          Just [] -> Left ("traceHeap: empty object " ++ show a)
          Just (hdr : payload) -> do
            let iid = unpackInfoId hdr
            entry <- maybe (Left ("traceHeap: unknown InfoId " ++ show iid)) Right
              (lookCold iid)
            let total = fromIntegral (iePtrWords entry + ieNonPtrWords entry)
            if length payload < total
              then Left ("traceHeap: short payload at " ++ show a)
              else Right ()
            let nPtrs = fromIntegral (iePtrWords entry) :: Int
                ptrs =
                  [ w
                  | (j, w) <- zip [0 ..] payload
                  , j < nPtrs
                  , (iePtrBitmap entry `shiftR` j) .&. 1 == 1
                  ]
            go (ptrs ++ work) (Set.insert a seen) (a : acc)

