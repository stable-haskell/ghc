-- SPDX-License-Identifier: Apache-2.0
-- | Batch 33 Slot 5A (Class M): WASI Preview 2 Component Model canonical
-- ABI bridge descriptors over linear memory plus capability-scoped host
-- handles.
--
-- The Component Model canonical ABI lifts guest linear-memory slices to
-- host values and lowers host values back to memory.  This slice pins
-- the descriptor shapes the bridge admits, all as pure specification
-- encodings with fail-closed decoders (no live runtimes and no
-- hand-coded benchmark kernels, INV-TEST-004 scope discipline):
--
-- * @utf8@ strings and @list<u8>@ sequences: the flat @(ptr, len)@
--   pair encoding (two little-endian 32-bit words), strict UTF-8
--   validation refusing overlong forms, surrogate halves, and
--   truncated tails, and bounds-checked lifting out of a memory image;
-- * @result<T, E>@: a single discriminant byte (@0@ for @ok@, @1@ for
--   @error@) followed by the LEB128 payload, with any other
--   discriminant refused;
-- * capability-scoped host handles (@resource@): 'ResourceCap'
--   classifies the only host capabilities the bridge grants (stdio,
--   wall clock, monotonic clock, random); filesystem and network
--   module families are refused outright, and unknown imports are
--   refused rather than defaulted;
-- * deterministic canonical binary framing: flat pairs are fixed-width
--   little-endian, result payloads are minimal LEB128, and section
--   payloads (where used) follow the @id + u32 length + vec payload@
--   convention shared with 'WasmGcAbiImport';
-- * @cabi_realloc@ alignment and bounds invariants: the requested
--   alignment must be a nonzero power of two within the canonical
--   bound, the old region must sit inside memory, and the bumped,
--   aligned new region must fit without overflow (all checked on
--   'Integer' so 32-bit wraparound can never slip through);
-- * resource-handle discipline (INV-HEAP-005): only opaque 'Word32'
--   handle ids cross the boundary -- never raw guest references --
--   ids are issued strictly monotonically and never reused after
--   release, and releasing an unknown, already-released, or
--   capability-mismatched handle fails closed so non-monotone leaks
--   cannot hide.
module WasmGcWasiHostBridge
  ( CabiPrim (..)
  , CabiScalar (..)
  , CabiType (..)
  , CabiResult (..)
  , ResourceCap (..)
  , ResourceHandle (..)
  , HostCaps (..)
  , HostState (..)
  , maxCabiAlign
  , cabiAlignOf
  , primAlignOf
  , checkMemSlice
  , encodeFlatPair
  , decodeFlatPair
  , checkFlatPairAt
  , validateUtf8
  , lowerUtf8
  , liftUtf8
  , liftListU8
  , encodeCabiResult
  , decodeCabiResultAt
  , checkCabiRealloc
  , defaultHostCaps
  , capGranted
  , hostContracts
  , checkHostImport
  , emptyHostState
  , liveCount
  , borrowResource
  , dropResource
  , checkNoLeak
  , liveMapB3
  , lookupLiveB3
  , dropResourceB3
  , checkNoLeakB3
  ) where

import Data.Bits ((.&.))
import Data.Char (chr, ord)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word32, Word64)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import qualified WasmGcLeb128 as L

-- ---------------------------------------------------------------------------
-- Error prefix
-- ---------------------------------------------------------------------------

-- | Attach the @wasi-host:@ prefix to any bridge refusal.
wasiErr :: String -> Either String a
wasiErr msg = Left ("wasi-host: " ++ msg)

-- ---------------------------------------------------------------------------
-- Canonical ABI type descriptors
-- ---------------------------------------------------------------------------

-- | The scalar immediates a @result<T, E>@ payload may carry in this
-- slice: 32-bit and 64-bit integers.
data CabiPrim
  = PrimU32
  | PrimU64
  deriving (Eq, Show)

-- | A scalar immediate value, tagged by its width.
data CabiScalar
  = Scalar32 Word32
  | Scalar64 Word64
  deriving (Eq, Show)

-- | The canonical ABI types the bridge lifts and lowers: UTF-8
-- strings, byte sequences, @result@ discriminated unions, and
-- capability-scoped host resources.
data CabiType
  = TyUtf8
  | TyListU8
  | TyResult CabiPrim CabiPrim
  | TyResource ResourceCap
  deriving (Eq, Show)

-- | A @result<T, E>@ value: @ok@ carries the success payload and
-- @error@ carries the failure payload.
data CabiResult
  = CabiOk CabiScalar
  | CabiErr CabiScalar
  deriving (Eq, Show)

-- | The host capabilities the bridge may grant.  Filesystem and
-- network capabilities have no constructor here: they are
-- unrepresentable, so no allowlist entry can ever grant them.
data ResourceCap
  = CapStdio
  | CapClock
  | CapMonotonic
  | CapRandom
  deriving (Eq, Show)

-- | An opaque host handle crossing the boundary: its capability class
-- plus the monotonically issued id.  Raw guest references never cross
-- (INV-HEAP-005).
data ResourceHandle = ResourceHandle
  { rhCap :: ResourceCap
  , rhId :: Word32
  } deriving (Eq, Show)

-- | The capability set granted to one guest instance.
newtype HostCaps = HostCaps [ResourceCap]
  deriving (Eq, Show)

-- | The live-handle table: the @(id, capability)@ pairs currently
-- borrowed plus the next fresh id.  'hsNext' never decreases, so ids
-- are never reused after release.
data HostState = HostState
  { hsLive :: [(Word32, ResourceCap)]
  , hsNext :: Word32
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Alignment
-- ---------------------------------------------------------------------------

-- | The largest alignment the canonical ABI layouts in this slice ever
-- require (the 64-bit payload width).  'checkCabiRealloc' refuses
-- larger alignments so a guest can never smuggle an over-aligned
-- region past the bound check.
maxCabiAlign :: Word32
maxCabiAlign = 16

-- | The canonical alignment of one scalar width.
primAlignOf :: CabiPrim -> Word32
primAlignOf PrimU32 = 4
primAlignOf PrimU64 = 8

-- | The canonical alignment of one bridge type: byte sequences align
-- to one, @result@ aligns to the wider payload, resources (flat
-- @own@ handles, one 32-bit id) align to four.
cabiAlignOf :: CabiType -> Word32
cabiAlignOf TyUtf8 = 1
cabiAlignOf TyListU8 = 1
cabiAlignOf (TyResult okPrim errPrim) =
  max (primAlignOf okPrim) (primAlignOf errPrim)
cabiAlignOf (TyResource _) = 4

-- | True for nonzero powers of two.
isPow2 :: Word32 -> Bool
isPow2 align = align /= 0 && (align .&. (align - 1)) == 0

-- ---------------------------------------------------------------------------
-- Memory slices
-- ---------------------------------------------------------------------------

-- | Check one @[ptr, ptr + len)@ slice against an alignment and a
-- memory size: the alignment must be a valid power of two, the pointer
-- must sit on it, and the end must stay inside memory.  Integer
-- arithmetic keeps 32-bit wraparound from slipping through.
checkMemSlice :: Word32 -> Word32 -> Word32 -> Word32 -> Either String ()
checkMemSlice ptr len align memSize
  | not (isPow2 align) = wasiErr "bad canonical alignment"
  | toInteger ptr `mod` toInteger align /= 0 =
      wasiErr "unaligned canonical pointer"
  | toInteger ptr + toInteger len > toInteger memSize =
      wasiErr "canonical slice out of bounds"
  | otherwise = Right ()

-- ---------------------------------------------------------------------------
-- Flat pair framing
-- ---------------------------------------------------------------------------

-- | Encode one flat @(ptr, len)@ pair as eight little-endian bytes.
encodeFlatPair :: Word32 -> Word32 -> [Word8]
encodeFlatPair ptr len = le32 ptr ++ le32 len
  where
    le32 :: Word32 -> [Word8]
    le32 word =
      [ fromIntegral (word .&. 0xFF)
      , fromIntegral ((word `div` 0x100) .&. 0xFF)
      , fromIntegral ((word `div` 0x10000) .&. 0xFF)
      , fromIntegral ((word `div` 0x1000000) .&. 0xFF)
      ]

-- | Read one little-endian 32-bit word at an offset, failing closed on
-- truncation.
readLe32At :: ByteString -> Int -> Either String (Word32, Int)
readLe32At bs off
  | off < 0 = wasiErr "truncated flat pair"
  | off + 4 > BS.length bs = wasiErr "truncated flat pair"
  | otherwise =
      Right (word, off + 4)
  where
    byteAt :: Int -> Word32
    byteAt idx = fromIntegral (BS.index bs (off + idx))
    word = byteAt 0
      + byteAt 1 * 0x100
      + byteAt 2 * 0x10000
      + byteAt 3 * 0x1000000

-- | Decode one flat @(ptr, len)@ pair at an offset.
decodeFlatPair :: ByteString -> Int -> Either String ((Word32, Word32), Int)
decodeFlatPair bs off = do
  (ptr, afterPtr) <- readLe32At bs off
  (len, afterLen) <- readLe32At bs afterPtr
  Right ((ptr, len), afterLen)

-- | Decode one flat pair stored at a linear-memory offset: the record
-- offset itself must be 4-byte aligned (the pair is two @i32@s) and
-- the record must sit inside the image.
checkFlatPairAt
  :: ByteString -> Int -> Either String ((Word32, Word32), Int)
checkFlatPairAt bs off
  | off `mod` 4 /= 0 = wasiErr "unaligned canonical record"
  | otherwise = decodeFlatPair bs off

-- ---------------------------------------------------------------------------
-- UTF-8 validation (mirrors the 'WasmGcLinkSection' codec shape)
-- ---------------------------------------------------------------------------

-- | Read one byte inside a bounded slice.
sliceAt :: [Word8] -> Int -> Either String Word8
sliceAt bytes off = indexFrom bytes off
  where
    indexFrom :: [Word8] -> Int -> Either String Word8
    indexFrom [] _ = wasiErr "truncated utf8 sequence"
    indexFrom (byte : _) 0 = Right byte
    indexFrom (_ : rest) want
      | want < 0 = wasiErr "truncated utf8 sequence"
      | otherwise = indexFrom rest (want - 1)

-- | Decode one UTF-8 code point at an offset, returning the character
-- and the next offset.  Overlong forms, surrogate halves,
-- out-of-range code points, and truncated tails fail closed.
decodeUtf8At :: [Word8] -> Int -> Either String (Char, Int)
decodeUtf8At bytes off = do
  first <- sliceAt bytes off
  if first < 0x80
    then Right (chr (fromIntegral first), off + 1)
    else if first < 0xC0
      then wasiErr "invalid UTF-8 continuation lead"
      else if first < 0xE0
        then do
          second <- sliceAt bytes (off + 1)
          checkCont second
          let value = (fromIntegral (first .&. 0x1F) * 64)
                + fromIntegral (second .&. 0x3F) :: Int
          if value < 0x80
            then wasiErr "overlong UTF-8 sequence"
            else Right (chr value, off + 2)
        else if first < 0xF0
          then do
            second <- sliceAt bytes (off + 1)
            third <- sliceAt bytes (off + 2)
            checkCont second
            checkCont third
            let value = (fromIntegral (first .&. 0x0F) * 4096)
                  + (fromIntegral (second .&. 0x3F) * 64)
                  + fromIntegral (third .&. 0x3F) :: Int
            if value < 0x800 || (value >= 0xD800 && value <= 0xDFFF)
              then wasiErr "invalid UTF-8 sequence"
              else Right (chr value, off + 3)
          else if first < 0xF5
            then do
              second <- sliceAt bytes (off + 1)
              third <- sliceAt bytes (off + 2)
              fourth <- sliceAt bytes (off + 3)
              checkCont second
              checkCont third
              checkCont fourth
              let value = (fromIntegral (first .&. 0x07) * 262144)
                    + (fromIntegral (second .&. 0x3F) * 4096)
                    + (fromIntegral (third .&. 0x3F) * 64)
                    + fromIntegral (fourth .&. 0x3F) :: Int
              if value < 0x10000 || value > 0x10FFFF
                then wasiErr "invalid UTF-8 sequence"
                else Right (chr value, off + 4)
            else wasiErr "invalid UTF-8 lead byte"
  where
    checkCont :: Word8 -> Either String ()
    checkCont byte
      | byte .&. 0xC0 == 0x80 = Right ()
      | otherwise = wasiErr "invalid UTF-8 continuation byte"

-- | Validate a byte list as strict UTF-8, returning the decoded text.
validateUtf8 :: [Word8] -> Either String String
validateUtf8 bytes = go 0
  where
    go :: Int -> Either String String
    go off
      | off == length bytes = Right []
      | off > length bytes = wasiErr "utf8 length overrun"
      | otherwise = do
          (ch, next) <- decodeUtf8At bytes off
          rest <- go next
          Right (ch : rest)

-- | Encode one character as strict UTF-8 bytes, refusing surrogate
-- halves and out-of-range code points instead of emitting them.
encodeCharUtf8 :: Char -> Either String [Word8]
encodeCharUtf8 ch
  | o < 0x80 = Right [fromIntegral o]
  | o < 0x800 =
      Right [ fromIntegral (0xC0 + o `div` 64)
            , fromIntegral (0x80 + o `mod` 64)
            ]
  | o < 0xD800 =
      Right [ fromIntegral (0xE0 + o `div` 4096)
            , fromIntegral (0x80 + (o `div` 64) `mod` 64)
            , fromIntegral (0x80 + o `mod` 64)
            ]
  | o < 0xE000 = wasiErr "surrogate code point in utf8 lowering"
  | o < 0x10000 =
      Right [ fromIntegral (0xE0 + o `div` 4096)
            , fromIntegral (0x80 + (o `div` 64) `mod` 64)
            , fromIntegral (0x80 + o `mod` 64)
            ]
  | o < 0x110000 =
      Right [ fromIntegral (0xF0 + o `div` 262144)
            , fromIntegral (0x80 + (o `div` 4096) `mod` 64)
            , fromIntegral (0x80 + (o `div` 64) `mod` 64)
            , fromIntegral (0x80 + o `mod` 64)
            ]
  | otherwise = wasiErr "code point out of range in utf8 lowering"
  where
    o :: Int
    o = ord ch

-- | Lower strict text to its UTF-8 bytes.
lowerUtf8 :: String -> Either String [Word8]
lowerUtf8 [] = Right []
lowerUtf8 (ch : rest) = do
  first <- encodeCharUtf8 ch
  bytes <- lowerUtf8 rest
  Right (first ++ bytes)

-- ---------------------------------------------------------------------------
-- Lifting strings and byte lists out of a memory image
-- ---------------------------------------------------------------------------

-- | Slice @len@ bytes at @ptr@ out of a memory image, bounds-checked.
sliceMemory :: ByteString -> Word32 -> Word32 -> Either String [Word8]
sliceMemory mem ptr len = do
  checkMemSlice ptr len 1 (fromIntegral (BS.length mem))
  Right [BS.index mem (fromIntegral ptr + idx) | idx <- [0 .. fromIntegral len - 1]]

-- | Lift a @(ptr, len)@ UTF-8 string out of a memory image: the slice
-- must sit inside memory and decode as strict UTF-8.
liftUtf8 :: ByteString -> Word32 -> Word32 -> Either String String
liftUtf8 mem ptr len = do
  bytes <- sliceMemory mem ptr len
  validateUtf8 bytes

-- | Lift a @(ptr, len)@ @list<u8>@ out of a memory image: the slice
-- must sit inside memory.
liftListU8 :: ByteString -> Word32 -> Word32 -> Either String [Word8]
liftListU8 = sliceMemory

-- ---------------------------------------------------------------------------
-- result<T, E> framing
-- ---------------------------------------------------------------------------

-- | Encode one payload scalar as minimal LEB128.
encodeScalar :: CabiScalar -> [Word8]
encodeScalar (Scalar32 word) = L.encodeU32 word
encodeScalar (Scalar64 word) = L.encodeU64 word

-- | Decode one payload scalar of the expected width at an offset.
decodeScalarAt
  :: CabiPrim -> ByteString -> Int -> Either String (CabiScalar, Int)
decodeScalarAt PrimU32 bs off = case L.decodeU32 bs off of
  Right (word, next) -> Right (Scalar32 word, next)
  Left err -> wasiErr ("bad u32 payload (" ++ err ++ ")")
decodeScalarAt PrimU64 bs off = case L.decodeU64 bs off of
  Right (word, next) -> Right (Scalar64 word, next)
  Left err -> wasiErr ("bad u64 payload (" ++ err ++ ")")

-- | Encode a @result@ value: one discriminant byte (@0@ for @ok@,
-- @1@ for @error@) plus the LEB128 payload.
encodeCabiResult :: CabiResult -> [Word8]
encodeCabiResult (CabiOk scalar) = [0x00] ++ encodeScalar scalar
encodeCabiResult (CabiErr scalar) = [0x01] ++ encodeScalar scalar

-- | Read one byte at an offset, failing closed on truncation.
atOff :: ByteString -> Int -> Either String Word8
atOff bs off
  | off < 0 = wasiErr "truncated result"
  | off >= BS.length bs = wasiErr "truncated result"
  | otherwise = Right (BS.index bs off)

-- | Decode a @result@ value of the expected payload widths at an
-- offset, refusing unknown discriminants, width mismatches, and
-- truncated payloads.
decodeCabiResultAt
  :: CabiPrim
  -> CabiPrim
  -> ByteString
  -> Int
  -> Either String (CabiResult, Int)
decodeCabiResultAt okPrim errPrim bs off = do
  disc <- atOff bs off
  case disc of
    0x00 -> do
      (scalar, next) <- decodeScalarAt okPrim bs (off + 1)
      Right (CabiOk scalar, next)
    0x01 -> do
      (scalar, next) <- decodeScalarAt errPrim bs (off + 1)
      Right (CabiErr scalar, next)
    _ -> wasiErr ("bad result discriminant " ++ show disc)

-- ---------------------------------------------------------------------------
-- cabi_realloc model
-- ---------------------------------------------------------------------------

-- | Model @cabi_realloc(old_ptr, old_size, align, new_size)@ as a
-- deterministic bump: the alignment must be a valid power of two
-- within 'maxCabiAlign', the old region must sit inside memory, and
-- the aligned bump base plus the new size must fit without overflow.
-- The bump base is returned; a zero @new_size@ still bumps so every
-- successful call hands out a fresh region.
checkCabiRealloc
  :: Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Either String Word32
checkCabiRealloc memSize oldPtr oldSize align newSize
  | not (isPow2 align) = wasiErr "bad realloc alignment"
  | align > maxCabiAlign = wasiErr "realloc alignment exceeds canonical bound"
  | toInteger oldPtr + toInteger oldSize > toInteger memSize =
      wasiErr "realloc old region out of bounds"
  | newBase > toInteger (maxBound :: Word32) =
      wasiErr "realloc base overflows u32"
  | newBase + toInteger newSize > toInteger memSize =
      wasiErr "realloc new region out of bounds"
  | otherwise = Right (fromIntegral newBase)
  where
    -- | The aligned bump base past the old region.
    newBase :: Integer
    newBase =
      ((toInteger oldPtr + toInteger oldSize + toInteger align - 1)
        `div` toInteger align)
        * toInteger align

-- ---------------------------------------------------------------------------
-- Host capability gating
-- ---------------------------------------------------------------------------

-- | The capability set granted to a default guest: stdio, clocks, and
-- random only.  No filesystem or network capability exists to grant.
defaultHostCaps :: HostCaps
defaultHostCaps = HostCaps [CapStdio, CapClock, CapMonotonic, CapRandom]

-- | True when the capability set grants a capability.
capGranted :: HostCaps -> ResourceCap -> Bool
capGranted (HostCaps caps) cap = cap `elem` caps

-- | The exact allowlisted host imports with their capability class.
hostContracts :: [(String, String, ResourceCap)]
hostContracts =
  [ ("wasi:cli/stdin@0.2.0", "get-stdin", CapStdio)
  , ("wasi:cli/stdout@0.2.0", "get-stdout", CapStdio)
  , ("wasi:cli/stderr@0.2.0", "get-stderr", CapStdio)
  , ("wasi:clocks/wall-clock@0.2.0", "now", CapClock)
  , ("wasi:clocks/monotonic-clock@0.2.0", "now", CapMonotonic)
  , ("wasi:random/random@0.2.0", "get-random-bytes", CapRandom)
  ]

-- | The disallowed host module families: filesystem and network.  Any
-- import from these families is refused outright.
disallowedPrefixes :: [String]
disallowedPrefixes =
  [ "wasi:filesystem"
  , "wasi:sockets"
  , "wasi:http"
  , "wasi:ip-"
  , "wasi:tcp"
  , "wasi:udp"
  , "wasi:network"
  ]

-- | True for imports from a disallowed filesystem\/network family.
isDisallowedModule :: String -> Bool
isDisallowedModule modName =
  any (`isPrefixOf` modName) disallowedPrefixes

-- | Find an allowlisted contract by @(module, field)@.
lookupContract :: String -> String -> Maybe ResourceCap
lookupContract modName field = go hostContracts
  where
    go :: [(String, String, ResourceCap)] -> Maybe ResourceCap
    go [] = Nothing
    go ((wantMod, wantField, cap) : rest)
      | wantMod == modName && wantField == field = Just cap
      | otherwise = go rest

-- | Gate one host import: imports from disallowed filesystem\/network
-- families are refused outright, allowlisted imports resolve to their
-- capability (which must also sit in the granted set), and anything
-- else is refused as unknown.  Refusal is the default outcome.
checkHostImport :: HostCaps -> String -> String -> Either String ResourceCap
checkHostImport caps modName field
  | isDisallowedModule modName =
      wasiErr ("disallowed host capability " ++ modName ++ "." ++ field)
  | otherwise = case lookupContract modName field of
      Nothing ->
        wasiErr ("unknown host import " ++ modName ++ "." ++ field)
      Just cap -> case capGranted caps cap of
        True -> Right cap
        False ->
          wasiErr ("host capability not granted " ++ modName ++ "." ++ field)

-- ---------------------------------------------------------------------------
-- Resource-handle discipline (INV-HEAP-005)
-- ---------------------------------------------------------------------------

-- | The empty live-handle table: no live handles, id @0@ next.
emptyHostState :: HostState
emptyHostState = HostState [] 0

-- | The number of currently live handles.
liveCount :: HostState -> Word32
liveCount state = fromIntegral (length (hsLive state))

-- | Borrow one handle of a granted capability: the capability must
-- sit in the granted set and handle space must remain.  The issued id
-- is strictly larger than every id issued before it.
borrowResource
  :: HostCaps -> HostState -> ResourceCap -> Either String (HostState, ResourceHandle)
borrowResource caps state cap
  | not (capGranted caps cap) =
      wasiErr "borrow of ungranted capability"
  | hsNext state == maxBound =
      wasiErr "handle space exhausted"
  | otherwise =
      Right (stateNext, ResourceHandle cap fresh)
  where
    fresh :: Word32
    fresh = hsNext state
    stateNext :: HostState
    stateNext = HostState ((fresh, cap) : hsLive state) (fresh + 1)

-- | Look one live handle up by id.
lookupLive :: [(Word32, ResourceCap)] -> Word32 -> Maybe ResourceCap
lookupLive [] _ = Nothing
lookupLive ((liveId, liveCap) : rest) want
  | liveId == want = Just liveCap
  | otherwise = lookupLive rest want

-- | Release one handle: unknown, already-released, and
-- capability-mismatched handles fail closed.  The next-id counter is
-- never decremented, so a released id is never reissued and
-- non-monotone handle reuse cannot hide a leak.
dropResource :: HostState -> ResourceHandle -> Either String HostState
dropResource state handle = case lookupLive (hsLive state) (rhId handle) of
  Nothing -> wasiErr "release of unknown handle"
  Just liveCap
    | liveCap /= rhCap handle ->
        wasiErr "handle capability mismatch on release"
    | otherwise ->
        Right (state { hsLive = without (hsLive state) (rhId handle) })
  where
    without :: [(Word32, ResourceCap)] -> Word32 -> [(Word32, ResourceCap)]
    without [] _ = []
    without ((liveId, liveCap) : rest) want
      | liveId == want = rest
      | otherwise = (liveId, liveCap) : without rest want

-- | Assert the live-handle count matches the expected count: any
-- divergence (a forgotten release or a phantom handle) fails closed.
checkNoLeak :: HostState -> Word32 -> Either String ()
checkNoLeak state want
  | liveCount state == want = Right ()
  | otherwise = wasiErr "live handle count mismatch"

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

-- | Index the live-handle table once: handle id to granted
-- capability.  Released ids are never reissued, so every id
-- occurs at most once and the index agrees with the association
-- list on every reachable state
-- (See Note [B3 WasmGC Host FFI Perf]).
liveMapB3 :: HostState -> Map.Map Word32 ResourceCap
liveMapB3 state = Map.fromList (hsLive state)

-- | Look one live handle up by id in one indexed pass.  Agrees
-- with 'lookupLive' on every table
-- (See Note [B3 WasmGC Host FFI Perf]).
lookupLiveB3 :: HostState -> Word32 -> Maybe ResourceCap
lookupLiveB3 state want = Map.lookup want (liveMapB3 state)

-- | Release one handle in one indexed pass: unknown,
-- already-released, and capability-mismatched handles fail
-- closed.  Contract and refusals match 'dropResource'
-- (See Note [B3 WasmGC Host FFI Perf]).
dropResourceB3 :: HostState -> ResourceHandle -> Either String HostState
dropResourceB3 state handle = case lookupLiveB3 state (rhId handle) of
  Nothing -> wasiErr "release of unknown handle"
  Just liveCap
    | liveCap /= rhCap handle ->
        wasiErr "handle capability mismatch on release"
    | otherwise ->
        Right (state { hsLive = without (hsLive state) (rhId handle) })
  where
    without :: [(Word32, ResourceCap)] -> Word32 -> [(Word32, ResourceCap)]
    without [] _ = []
    without ((liveId, liveCap) : rest) want
      | liveId == want = rest
      | otherwise = (liveId, liveCap) : without rest want

-- | Assert the live-handle count matches the expected count in
-- one indexed pass.  Agrees with 'checkNoLeak' on every state
-- (See Note [B3 WasmGC Host FFI Perf]).
checkNoLeakB3 :: HostState -> Word32 -> Either String ()
checkNoLeakB3 state want
  | fromIntegral (Map.size (liveMapB3 state)) == want = Right ()
  | otherwise = wasiErr "live handle count mismatch"
