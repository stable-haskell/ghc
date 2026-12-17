-- SPDX-License-Identifier: Apache-2.0
-- | Zero-@\/tmp@ @PATH=""@-safe in-memory loader for prebuilt @.pkg-cas@ v1
-- unit archives, plus deterministic multi-unit dependency resolution
-- (Slice 6, @WO-P1@).
--
-- The whole pipeline is pure over a caller-held read-only 'B.ByteString':
-- no file opens, no @\/tmp@\/@TMPDIR@ staging, no @mmap@, and no external
-- processes, so the loader stays green with @PATH=""@ and a read-only or
-- unwritable @TMPDIR@. The only FFI is the OS-crypto SHA-256 core
-- ('PkgCasHash.sha256') plus pure @xxh3_64@ arithmetic, neither of which
-- spawns a subprocess.
--
-- Multi-unit resolution ('resolveUnitPacks') reads each unit's dependency
-- edges from its Section 1 re-export table (the @sha256(targetUnitId)@
-- target hashes), verifies the shared ABI\/version tags
-- (@wire@\/@call@\/@rts@ digests plus backend\/bits\/purity) across the
-- closure, and emits a deterministic dependencies-first order
-- (lexicographic unit-id tie-break over Kahn's algorithm), so identical
-- inputs always yield the identical resolution order.
--
-- Note [PkgCas Zero-Tmp In-Memory Pipeline]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'openUnitPack' never touches the filesystem: it parses and verifies the
-- exact pack bytes already resident in memory. Every section's SHA-256 is
-- rechecked against its TOC digest, the header\/TOC digest against the
-- auth prefix, and the unit-id hash against the auth suffix, exactly as
-- the file-backed @PkgCasReader@ open path does, but without @open(2)@,
-- @pread(2)@, @mmap(2)@, or temporary files. Symbol lookup
-- ('lookupUnitSymbol') replays the normative SwissTable probe
-- (@PkgCasHash.symDigest@ \/ @posHash@ \/ @h2Of@ with @(modIdx, occIdx,
-- ns, slice-equality)@ hit identity) purely over the resident bytes.
-- This module imports no @System.Process@, @System.Directory@, or
-- @System.IO.Temp@ surface; inspection of its import list is part of the
-- Slice 6 @+@ leg.
--
-- Note [PkgCas Multi-Unit Resolution Order]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Dependency edges come from the Section 1 re-export rows: each row
-- carries @sha256(targetUnitId)@, matched against the loaded packs'
-- self hashes. Self-edges are dropped (a unit re-exporting its own
-- symbols is not a dependency). Missing providers, ABI-skewed units,
-- duplicate unit ids, and dependency cycles all fail closed with an
-- attributed 'PkgCasError'. Emission is Kahn's algorithm over
-- lexicographically sorted ready sets, so the output order is a pure
-- function of the input set (input list order is irrelevant).
--
-- Note [PkgCas Dynamic-Too Way Projection]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One prebuilt @.pkg-cas@ unit archive serves the static (@normal@),
-- dynamic (@dyn@), and profiled (@prof@) ways from a single canonical
-- MSTG\/interface payload, abolishing @-dynamic-too@ double compilation:
-- the writer ('PkgCasWriter.buildWaySec') emits exactly one @WAY@ section
-- with three rows (way codes 1\/2\/3 with object and RTS flavours)
-- derived from the same in-memory unit that produced Section 4 and the
-- header interface hash, and 'openUnitPack' verifies the table (row count
-- and @elemCount@ agree on 3, the ABI version matches 'wayAbiVersion',
-- reserved flags are zero, codes are exactly {1,2,3} with object\/RTS
-- flavours in 1..3). 'resolveWayView' projects one row together with the
-- shared interface hash, so every view of a pack carries the identical
-- interface identity and resolves symbols through the identical shared
-- index: the observable proof that no second compilation ran. Unknown way
-- codes, corrupt tables, and ABI-version skew all fail closed with
-- 'PkgCasError'. The section-count bound grows to 4..11 to admit the new
-- section alongside the ten v1 sections.
--
-- Note [PkgCas Stacked Package-DB Shadowing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'resolveStackedUnitPacks' takes DB layers in priority order (head =
-- topmost): the highest layer carrying a unit-id wins, lower copies are
-- shadowed and excluded entirely, so a shadowed copy's edges never pull
-- providers. Shadowing is an explicit layer rule, never an accident of
-- list order: duplicates within one layer, duplicate self-hashes, or a
-- pack whose self-hash does not match its unit-id bytes (a corrupt
-- index, refused by 'checkUnitPackIndex') fail closed before any
-- 'Map.fromList' by-hash\/by-id index is built — a later row must never
-- silently shadow an earlier one. Winners then go through
-- 'resolveUnitPacks' (epoch agreement, known providers, deterministic
-- Kahn order), so stacked resolution is a pure function of the layer
-- set. 'PkgCasReader.resolveStackedPacks' mirrors the same rule over
-- file-backed packs.
module PkgCasUnitLoader
  ( UnitAbi (..)
  , UnitPack (..)
  , Way (..)
  , WayView (..)
  , wayCode
  , wayFromCode
  , wayName
  , openUnitPack
  , epochOfPackBytes
  , checkEpochsAgree
  , unitSelfHash
  , unitWays
  , unitWayRange
  , resolveWayView
  , resolveWayViewByCode
  , resolveUnitPacks
  , resolveStackedUnitPacks
  , checkUnitPackIndex
  , sameEpoch
  , epochMismatch
  , lookupUnitSymbol
  ) where

import qualified Data.ByteString as B
import Data.Bits (complement, (.&.))
import Data.List (sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Set as Set
import Data.Word (Word8, Word16, Word32, Word64)
import PkgCasFormat
import PkgCasHash
  ( h2Of
  , isBoundSha256Digest
  , posHash
  , sameSha256Digest
  , sha256
  , sha256Matches
  , symDigest
  , toHexLower
  , xxh3_64
  )

-- | ABI\/version tags stamped in the 128 B header: the three content
-- digests plus the backend\/bits\/purity codes, plus the CAS-schema
-- tag. A resolution closure must agree on all seven, so any
-- compiler\/RTS\/codegen\/CAS change deterministically misses stale
-- entries instead of reusing an incompatible artifact.
-- See Note [PkgCas Multi-Unit Resolution Order] and
-- Note [PkgCas INV-COMP-008 Fingerprint Inclusion] in PkgCasFormat.
data UnitAbi = UnitAbi
  { abiWire :: !B.ByteString
  , abiCall :: !B.ByteString
  , abiRts :: !B.ByteString
  , abiBackend :: !Word8
  , abiBits :: !Word8
  , abiPurity :: !Word8
  , abiCasSchema :: !B.ByteString
  } deriving (Eq, Show)

-- Note [PkgCas Epoch Drift Cache Miss]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008 binds every @.pkg-cas@ cache key to the full compiler,
-- RTS, codegen, and CAS-schema epoch: the three content digests
-- (@abiWire@\/@abiCall@\/@abiRts@), the backend\/bits\/purity codes,
-- and @abiCasSchema@. 'sameEpoch' compares all seven; any drift is a
-- deterministic cache miss ('resolveUnitPacks' fails closed with an
-- attributed @"epoch drift: <field>"@ diagnostic), never a stale-artefact
-- reuse. Shard GC may only collect a shard after its epoch misses: a
-- drifted shard is unreachable by key, so collection is safe without
-- invalidating live shards. The Kahn indegree traversal below is
-- total strict tail recursion (every accumulator forced per step) so
-- hostile shard fan-in cannot pile thunks.
--
-- | True when two opened packs share the full INV-COMP-008 epoch.
-- Any single-component drift is a deterministic cache miss, never a
-- stale reuse. See Note [PkgCas Epoch Drift Cache Miss].
sameEpoch :: UnitAbi -> UnitAbi -> Bool
sameEpoch a b = epochMismatch a b == Nothing

-- | First drifted epoch component, if any, for attributed refusal.
-- Field order is the cache-key order: wire, call, rts, backend, bits,
-- purity, cas-schema. See Note [PkgCas Epoch Drift Cache Miss].
epochMismatch :: UnitAbi -> UnitAbi -> Maybe String
epochMismatch a b
  | not (bound (abiWire a) && bound (abiWire b)) = Just "wire"
  | abiWire a /= abiWire b = Just "wire"
  | not (bound (abiCall a) && bound (abiCall b)) = Just "call"
  | abiCall a /= abiCall b = Just "call"
  | not (bound (abiRts a) && bound (abiRts b)) = Just "rts"
  | abiRts a /= abiRts b = Just "rts"
  | abiBackend a /= abiBackend b = Just "backend"
  | abiBits a /= abiBits b = Just "bits"
  | abiPurity a /= abiPurity b = Just "purity"
  | abiCasSchema a /= abiCasSchema b = Just "cas-schema"
  | abiCasSchema a /= pkgCasSchemaTag = Just "cas-schema"
  | otherwise = Nothing
  where
    -- Truncated or all-zero epoch components are corrupt key material,
    -- never an agreeing epoch: shape-check before equality so two
    -- equally broken stamps cannot pass as a cache hit.
    -- See Note [PkgCas SHA-256 Digest Shape] in PkgCasHash.
    bound = isBoundSha256Digest

-- | A verified in-memory unit pack: the resident bytes plus the parsed
-- index needed for dependency resolution and symbol lookup.
-- See Note [PkgCas Zero-Tmp In-Memory Pipeline].
-- | A compilation way served from one canonical payload: static
-- (@normal@), dynamic (@dyn@), or profiled (@prof@).
-- See Note [PkgCas Dynamic-Too Way Projection].
data Way
  = WayNormal
  | WayDyn
  | WayProf
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Wire code for a way (@1..3@).
-- See Note [PkgCas Dynamic-Too Way Projection].
wayCode :: Way -> Word8
wayCode WayNormal = wayCodeNormal
wayCode WayDyn = wayCodeDyn
wayCode WayProf = wayCodeProf

-- | Decode a way tag, failing closed on unknown codes.
-- See Note [PkgCas Dynamic-Too Way Projection].
wayFromCode :: Word8 -> Maybe Way
wayFromCode c
  | c == wayCodeNormal = Just WayNormal
  | c == wayCodeDyn = Just WayDyn
  | c == wayCodeProf = Just WayProf
  | otherwise = Nothing

-- | Flag-name for a way (@normal@\/@dyn@\/@prof@).
-- See Note [PkgCas Dynamic-Too Way Projection].
wayName :: Way -> String
wayName WayNormal = "normal"
wayName WayDyn = "dyn"
wayName WayProf = "prof"

-- | One validated @WAY@ table row: @(wayCode, objKind, rtsKind, flags)@.
type WayRow = (Word32, Word32, Word32, Word32)

-- | A projected per-way view of a unit pack: the way's object\/RTS
-- flavours together with the canonical interface hash shared by all
-- views of the pack (single-payload proof).
-- See Note [PkgCas Dynamic-Too Way Projection].
data WayView = WayView
  { wvWay :: !Way
  , wvWayCode :: !Word8
  , wvObjKind :: !Word32
  , wvRtsKind :: !Word32
  , wvFlags :: !Word32
  , wvUnitId :: !String
  , wvIface :: !B.ByteString
  } deriving (Eq, Show)

data UnitPack = UnitPack
  { upBytes :: !B.ByteString
  , upUnitId :: !String
  , upUnitIdBytes :: !B.ByteString
  , upSelfHash :: !B.ByteString
  , upIface :: !B.ByteString
  , upAbi :: !UnitAbi
  , upWays :: ![WayRow]
  , upWayOff :: !Word64
  , upWayLen :: !Word64
  , upDepHashes :: ![B.ByteString]
  , upStrs :: !(Map Word32 B.ByteString)
  , upStrIndex :: !(Map B.ByteString Word32)
  , upMods :: ![(B.ByteString, B.ByteString)]
  , upModRanges :: ![(Word32, Word32)]
  , upTabCap :: !Word32
  , upH2 :: !B.ByteString
  , upSlots :: !B.ByteString
  , upSccCount :: !Word32
  } deriving (Eq, Show)

-- | Content hash identifying this unit to dependents:
-- @sha256(unitId)@, the re-export target key.
unitSelfHash :: UnitPack -> B.ByteString
unitSelfHash = upSelfHash

-- | The ways a pack projects, in canonical code order.
-- See Note [PkgCas Dynamic-Too Way Projection].
unitWays :: UnitPack -> [Way]
unitWays pack =
  [ way
  | (c, _, _, _) <- upWays pack
  , Just way <- [codeToWay c]
  ]
  where
    codeToWay c
      | c == fromIntegral wayCodeNormal = Just WayNormal
      | c == fromIntegral wayCodeDyn = Just WayDyn
      | c == fromIntegral wayCodeProf = Just WayProf
      | otherwise = Nothing

-- | Absolute @(offset, length)@ of the @WAY@ section body (tooling and
-- negative tests use it to target the projection table precisely).
-- See Note [PkgCas Dynamic-Too Way Projection].
unitWayRange :: UnitPack -> (Word64, Word64)
unitWayRange pack = (upWayOff pack, upWayLen pack)

-- | Project one way view: the way's object\/RTS flavours together with
-- the canonical interface hash shared by every view of the pack. Symbol
-- resolution through 'lookupUnitSymbol' is identical in every view
-- because the index is shared.
-- See Note [PkgCas Dynamic-Too Way Projection].
resolveWayView :: UnitPack -> Way -> Either PkgCasError WayView
resolveWayView pack way = resolveWayViewByCode pack (wayCode way)

-- | Project a way view from a raw wire tag (flag parsing, tooling):
-- unknown tags fail closed.
-- See Note [PkgCas Dynamic-Too Way Projection].
resolveWayViewByCode :: UnitPack -> Word8 -> Either PkgCasError WayView
resolveWayViewByCode pack code = case wayFromCode code of
  Nothing ->
    Left (pkgCasCorrupt "mem-way" 0 0 ("unknown way tag: " ++ show code))
  Just way -> case [(obj, rts, fl) | (c, obj, rts, fl) <- upWays pack, c == fromIntegral code] of
    [(obj, rts, fl)] ->
      Right
        ( WayView
            { wvWay = way
            , wvWayCode = code
            , wvObjKind = obj
            , wvRtsKind = rts
            , wvFlags = fl
            , wvUnitId = upUnitId pack
            , wvIface = upIface pack
            }
        )
    -- Total shape enumeration over the candidate row list: the empty
    -- list is a miss and two or more rows are a corrupt duplicate
    -- projection (was a silent catch-all).
    [] -> Left (pkgCasCorrupt "mem-way" 0 0 ("way not projected: " ++ show code))
    (_ : _ : _) -> Left (pkgCasCorrupt "mem-way" 0 0 ("way not projected: " ++ show code))

-- | Parsed TOC row (offsets absolute from pack start).
data MemToc = MemToc
  { mtTag :: !Word32
  , mtOff :: !Word64
  , mtLen :: !Word64
  , mtElems :: !Word64
  , mtSha :: !B.ByteString
  } deriving (Eq, Show)

-- | Slice a resident buffer with overflow-checked bounds.
memSlice :: B.ByteString -> Word64 -> Word64 -> Either PkgCasError B.ByteString
memSlice bytes off len = do
  checkRange "mem-slice" (fromIntegral (B.length bytes)) off len
  return (B.take (fromIntegral len) (B.drop (fromIntegral off) bytes))

-- | Header facts shared by the verifying open and the cheap epoch
-- pre-check: the stamped 'UnitAbi' plus the section-count geometry.
data MemHeader = MemHeader
  { mhAbi :: !UnitAbi
  , mhTotal :: !Word64
  , mhSc :: !Word64
  , mhTl :: !Word64
  , mhFlags :: !Word16
  } deriving (Eq, Show)

-- | Parse only the 128 B header: size\/magic\/version\/flags, the
-- three epoch digests and target codes, the claimed total, and the
-- section-count\/TOC-length bounds. No section is hashed and no
-- index is deserialised here.
parseMemHeader :: B.ByteString -> Either PkgCasError MemHeader
parseMemHeader bytes = do
  let total = fromIntegral (B.length bytes) :: Word64
  if total < headerSize + authSize
    then Left (pkgCasCorrupt "mem-header" 0 total "pack smaller than header+auth")
    else Right ()
  if total `mod` 64 /= 0
    then Left (pkgCasCorrupt "mem-header" 0 total "pack size not 64-multiple")
    else Right ()
  magic <- memSlice bytes 0 8
  if magic /= pkgCasMagic
    then Left (pkgCasCorrupt "mem-header" 0 8 "bad magic")
    else Right ()
  ver <- getU16le bytes 0x08
  if ver /= pkgCasVersion
    then Left (pkgCasCorrupt "mem-header" 0x08 2 "unsupported version")
    else Right ()
  flags <- getU16le bytes 0x0A
  if flags .&. complement pkgCasKnownFlags /= 0
    then Left (pkgCasCorrupt "mem-header" 0x0A 2 "unknown header flag bits")
    else Right ()
  wire <- memSlice bytes 0x0C 32
  callH <- memSlice bytes 0x2C 32
  rtsH <- memSlice bytes 0x4C 32
  -- Epoch key components must be bound digests: an all-zero wire\/call\/rts
  -- field is a corrupt header (unbound epoch), not a matching stamp.
  -- Mirrors the file-backed reader's header digest shape check.
  mapM_
    (\(off, nm, dg) ->
       if isBoundSha256Digest dg
         then Right ()
         else Left (pkgCasCorrupt "mem-header" off 32 (nm ++ ": unbound SHA-256 digest")))
    [(0x0C, "wireHash", wire), (0x2C, "callHash", callH), (0x4C, "rtsHash", rtsH)]
  target <- memSlice bytes 0x6C 4
  if B.index target 3 /= 0
    then Left (pkgCasCorrupt "mem-header" 0x6F 1 "non-zero target reserved byte")
    else Right ()
  let abi =
        UnitAbi wire callH rtsH (B.index target 0) (B.index target 1) (B.index target 2) pkgCasSchemaTag
  totalClaimed <- getU64le bytes 0x70
  if totalClaimed /= total
    then Left (pkgCasCorrupt "mem-header" 0x70 8 "totalByteSize mismatch")
    else Right ()
  sc32 <- getU32le bytes 0x78
  tl32 <- getU32le bytes 0x7C
  let sc = fromIntegral sc32 :: Word64
      tl = fromIntegral tl32 :: Word64
  if sc > maxSectionCount
    then Left (pkgCasCorrupt "mem-header" 0x78 4 "sectionCount exceeds bound")
    else Right ()
  -- Upper bound 11: the ten v1 sections plus the Lane 28 @WAY@
  -- way-projection section.
  -- See Note [PkgCas Dynamic-Too Way Projection].
  if sc < 4 || sc > 11
    then Left (pkgCasCorrupt "mem-header" 0x78 4 "sectionCount outside v1 4..11")
    else Right ()
  if tl /= sc * tocEntrySize
    then Left (pkgCasCorrupt "mem-header" 0x7C 4 "tocByteLen != sectionCount*64")
    else Right ()
  if tocBase + tl > total
    then Left (pkgCasCorrupt "mem-header" 0xC0 tl "TOC past end of pack")
    else Right ()
  return (MemHeader abi total sc tl flags)

-- Note [PkgCas Header Epoch Precheck]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'openUnitPack' hashes every section and deserialises both string
-- maps plus the slot table per pack, so a multi-unit load paid that
-- full index cost even when the batch was doomed by epoch drift in
-- its last pack. 'epochOfPackBytes' runs only 'parseMemHeader'
-- (128 B of reads, no hashing, no index) and 'checkEpochsAgree'
-- refuses a drifted batch up front with the same attributed
-- @"epoch drift: <field>"@ diagnostic 'resolveUnitPacks' uses, so
-- the full opens (and their index builds) never start. The
-- pre-check is not a trust root: it verifies no digest, and every
-- pack still goes through 'openUnitPack' before use.

-- | The INV-COMP-008 epoch stamped in one pack's header, without
-- hashing any section or deserialising any index. See
-- Note [PkgCas Header Epoch Precheck].
epochOfPackBytes :: B.ByteString -> Either PkgCasError UnitAbi
epochOfPackBytes bytes = mhAbi <$> parseMemHeader bytes

-- | Refuse a batch whose pack headers disagree on the INV-COMP-008
-- epoch, before any pack is opened. Empty and singleton batches
-- only run the header checks. See Note [PkgCas Header Epoch Precheck].
checkEpochsAgree :: [B.ByteString] -> Either PkgCasError ()
checkEpochsAgree [] = Right ()
checkEpochsAgree (first : rest) = do
  abi0 <- epochOfPackBytes first
  mapM_ (checkOne abi0) (zip [1 :: Int ..] rest)
  where
    checkOne abi0 (i, bytes) = do
      abi <- epochOfPackBytes bytes
      case epochMismatch abi0 abi of
        Nothing -> Right ()
        Just field ->
          Left
            ( pkgCasCorrupt "mem-epoch" 0 0
                ("epoch drift: " ++ field ++ " (pack " ++ show i ++ ")")
            )

-- | Pure in-memory open: parse and verify a resident pack image.
-- Every failure is a 'Left'; nothing is read from or written to disk.
-- See Note [PkgCas Zero-Tmp In-Memory Pipeline].
openUnitPack :: B.ByteString -> Either PkgCasError UnitPack
openUnitPack bytes = do
  hdrInfo <- parseMemHeader bytes
  let abi = mhAbi hdrInfo
      total = mhTotal hdrInfo
      sc = mhSc hdrInfo
      tl = mhTl hdrInfo
      tocEnd = tocBase + tl
  hdr <- memSlice bytes 0 headerSize
  tocRaw <- memSlice bytes tocBase tl
  auth <- memSlice bytes headerSize authSize
  if not (sha256Matches (hdr `B.append` tocRaw) (B.take 32 auth))
    then Left (pkgCasCorrupt "mem-header" 0 192 "header+TOC digest mismatch")
    else Right ()
  tocs <- parseMemToc tocRaw sc total tocEnd
  checkMemFlagPresence (mhFlags hdrInfo) tocs
  mapM_ (verifyMemSection bytes) tocs
  (uidBytes, uidStr, ifaceH) <- parseMemUnit bytes tocs auth
  (wayRows, wayOff, wayLen) <- parseMemWay bytes tocs
  let selfH = sha256 uidBytes
  (strCount, modCount, strs, strIndex, mods, modRanges, depHs) <-
    parseMemStr bytes tocs selfH
  (cap, h2bytes, slots) <- parseMemTab bytes tocs
  sccCount <- parseMemSccCount tocs
  parseMemCohCheck bytes tocs
  validateMemSlots h2bytes slots cap modCount strCount modRanges sccCount
  return
    ( UnitPack
        { upBytes = bytes
        , upUnitId = uidStr
        , upUnitIdBytes = uidBytes
        , upSelfHash = selfH
        , upIface = ifaceH
        , upAbi = abi
        , upWays = wayRows
        , upWayOff = wayOff
        , upWayLen = wayLen
        , upDepHashes = depHs
        , upStrs = strs
        , upStrIndex = strIndex
        , upMods = mods
        , upModRanges = modRanges
        , upTabCap = cap
        , upH2 = h2bytes
        , upSlots = slots
        , upSccCount = sccCount
        }
    )

-- | @[0..n-1]@ as a list, empty when @n == 0@ (no 'Word32' wrap-around).
memUpto :: Word32 -> [Word32]
memUpto n
  | n == 0 = []
  | otherwise = [0 .. n - 1]

-- | @[0..n-1]@ over 'Word64', empty when @n == 0@ (no wrap-around).
-- Used for bounded TOC indices instead of @take n [0..]@ over an
-- infinite enumeration.
memUpto64 :: Word64 -> [Word64]
memUpto64 n
  | n == 0 = []
  | otherwise = [0 .. n - 1]

-- | Header-flag \/ section-presence agreement in memory, mirroring
-- the file-backed reader: a stamped CODE\/DOCS\/HDRS\/LINK\/BKPK flag
-- whose section is absent (or a section whose flag was cleared) is a
-- corrupt header, refused before any section is trusted.
checkMemFlagPresence :: Word16 -> [MemToc] -> Either PkgCasError ()
checkMemFlagPresence flags tocs = do
  let tags = map mtTag tocs
      has t = t `elem` tags
      wantBit tag bit name =
        if has tag == ((flags .&. bit) /= 0)
          then Right ()
          else Left (pkgCasCorrupt "mem-header" 0 0 ("flag/tag mismatch: " ++ name))
  wantBit tagCODE flagHasCode "CODE"
  wantBit tagDOCS flagHasDocs "DOCS"
  wantBit tagHDRS flagHasHdrs "HDRS"
  wantBit tagLINK flagHasLink "LINK"
  wantBit tagBKPK flagHasBkpk "BKPK"

-- | Range-checked single-byte read: corrupt offsets fail closed
-- instead of raising a partial-index exception.
memU8 :: B.ByteString -> Word64 -> Either PkgCasError Word8
memU8 bs off = do
  checkRange "mem-slice" (fromIntegral (B.length bs)) off 1
  return (B.index bs (fromIntegral off))

-- | Parse the raw TOC into range-checked rows.
parseMemToc :: B.ByteString -> Word64 -> Word64 -> Word64 -> Either PkgCasError [MemToc]
parseMemToc tocRaw sc total tocEnd = do
  -- Defense in depth: callers bound @sc@ to 4..11, but an unbounded @sc@
  -- here would materialize a huge index list before any range check runs.
  if sc > maxSectionCount
    then Left (pkgCasCorrupt "mem-toc" 0 0 "sectionCount exceeds bound")
    else Right ()
  entries <- mapM parseOne (memUpto64 sc)
  mapM_ checkEntry entries
  checkDuplicateTags entries
  checkOverlap (sortBy (comparing mtOff) entries)
  checkRequired entries
  return entries
  where
    parseOne :: Word64 -> Either PkgCasError MemToc
    parseOne i = do
      let base = i * tocEntrySize
      tag <- getU32le tocRaw base
      tocFlags <- getU32le tocRaw (base + 4)
      -- Writer stamps zero TOC flags for every v1 section; unknown
      -- bits are a corrupt TOC, refused instead of ignored.
      if tocFlags /= 0
        then Left (pkgCasCorrupt "mem-toc" (base + 4) 4 "non-zero TOC flags")
        else Right ()
      off <- getU64le tocRaw (base + 8)
      len <- getU64le tocRaw (base + 16)
      elems <- getU64le tocRaw (base + 24)
      sha <- memSlice tocRaw (base + 32) 32
      return (MemToc tag off len elems sha)
    -- Duplicate tags would let two TOC rows alias distinct bodies
    -- under one section name; the file-backed reader refuses them
    -- at open ('PkgCasReader.parseToc'), and this loader must too,
    -- including for sections it never looks up itself (CODE et al.,
    -- where 'findMemToc' never runs). See Note [PkgCas Stacked
    -- Package-DB Shadowing].
    checkDuplicateTags entries = case firstDuplicate (map mtTag entries) of
      Just tg -> Left (pkgCasCorrupt "mem-toc" 0 0 ("duplicate TOC section tag: " ++ show tg))
      Nothing -> Right ()
    checkEntry e = do
      checkRange "mem-toc" total (mtOff e) (mtLen e)
      -- Zero-length sections alias whatever lives at their offset
      -- and evade the overlap scan; every honest section is
      -- 64-padded. Mirrors the file-backed reader ('PkgCasReader').
      if mtLen e == 0
        then Left (pkgCasCorrupt "mem-toc" (mtOff e) 0 "zero-length section")
        else Right ()
      if mtElems e > maxTableElems
        then Left (pkgCasCorrupt "mem-toc" (mtOff e) (mtElems e) "elemCount exceeds bound")
        else Right ()
      if isBoundSha256Digest (mtSha e)
        then Right ()
        else Left (pkgCasCorrupt "mem-toc" (mtOff e) 32 "sectionSha: unbound SHA-256 digest")
      checkAligned "mem-toc" (mtOff e) 64 (mtLen e)
      if mtLen e `mod` 64 /= 0
        then Left (pkgCasCorrupt "mem-toc" (mtOff e) (mtLen e) "section length not 64-multiple")
        else Right ()
      if mtOff e < tocEnd
        then Left (pkgCasCorrupt "mem-toc" (mtOff e) (mtLen e) "section overlaps header/TOC")
        else Right ()
    checkOverlap entries = case entries of
      [] -> Right ()
      [_] -> Right ()
      (a : b : rest)
        | mtOff b < mtOff a + mtLen a ->
            Left (pkgCasCorrupt "mem-toc" (mtOff b) (mtLen b) "overlapping sections")
        | otherwise -> checkOverlap (b : rest)
    checkRequired entries = do
      let tags = map mtTag entries
          need t name =
            if t `elem` tags
              then Right ()
              else Left (pkgCasCorrupt "mem-toc" 0 0 ("missing section: " ++ name))
      need tagSTR "STR"
      need tagTAB "TAB"
      need tagCOH "COH"
      need tagSCC "SCC"
      need tagWAY "WAY"

-- | Re-verify one section's SHA-256 over its exact resident bytes.
verifyMemSection :: B.ByteString -> MemToc -> Either PkgCasError ()
verifyMemSection bytes e = do
  body <- memSlice bytes (mtOff e) (mtLen e)
  if not (sha256Matches body (mtSha e))
    then Left (pkgCasCorrupt "mem-verify" (mtOff e) (mtLen e) "section digest mismatch")
    else Right ()

-- | Find the TOC row for a section tag (duplicates fail closed).
findMemToc :: Word32 -> [MemToc] -> Either PkgCasError MemToc
findMemToc tag tocs = case [t | t <- tocs, mtTag t == tag] of
  [t] -> Right t
  [] -> Left (pkgCasCorrupt "mem-toc" 0 0 "missing section")
  -- Total shape enumeration: two or more rows are a corrupt duplicate
  -- (was a silent catch-all).
  (_ : _ : _) -> Left (pkgCasCorrupt "mem-toc" 0 0 "duplicate section")

-- | Parse the UNIT payload: interface hash, unit id, and hash agreement.
parseMemUnit
  :: B.ByteString
  -> [MemToc]
  -> B.ByteString
  -> Either PkgCasError (B.ByteString, String, B.ByteString)
parseMemUnit bytes tocs auth = do
  e <- findMemToc tagUNIT tocs
  if mtElems e /= 1
    then Left (pkgCasCorrupt "mem-UNIT" (mtOff e) (mtLen e) "elemCount != 1")
    else Right ()
  body <- memSlice bytes (mtOff e) (mtLen e)
  uidLen <- getU32le body 32
  let uidLen64 = fromIntegral uidLen :: Word64
  checkRange "mem-UNIT" (mtLen e) 36 uidLen64
  let uidBytes = B.take (fromIntegral uidLen) (B.drop 36 body)
      padStart = 36 + uidLen64
      padLen = mtLen e - padStart
  checkRange "mem-UNIT" (mtLen e) padStart padLen
  let pad = B.take (fromIntegral padLen) (B.drop (fromIntegral padStart) body)
  if B.any (/= 0) pad
    then Left (pkgCasCorrupt "mem-UNIT" padStart padLen "non-zero padding")
    else Right ()
  uidStr <- utf8Decode uidBytes
  if not (sha256Matches uidBytes (B.take 32 (B.drop 32 auth)))
    then Left (pkgCasCorrupt "mem-UNIT" 0 32 "unitIdHash mismatch")
    else Right ()
  return (uidBytes, uidStr, B.take 32 body)

-- | Parse the @WAY@ way-projection table: header counts agree with the
-- TOC element count, the ABI version matches, reserved flags are zero,
-- and the rows are exactly the canonical ways {1,2,3} with object\/RTS
-- flavours in 1..3. Returns the rows sorted by way code plus the section
-- body range (for tooling\/negative tests).
-- See Note [PkgCas Dynamic-Too Way Projection].
parseMemWay :: B.ByteString -> [MemToc] -> Either PkgCasError ([WayRow], Word64, Word64)
parseMemWay bytes tocs = do
  e <- findMemToc tagWAY tocs
  body <- memSlice bytes (mtOff e) (mtLen e)
  nWays <- getU32le body 0
  abiVer <- getU32le body 4
  flags <- getU32le body 8
  reserved <- getU32le body 12
  if nWays /= 3
    then Left (pkgCasCorrupt "mem-WAY" (mtOff e) 4 "nWays != 3")
    else Right ()
  if abiVer /= wayAbiVersion
    then Left (pkgCasCorrupt "mem-WAY" (mtOff e + 4) 4 "way ABI version mismatch")
    else Right ()
  if flags /= 0
    then Left (pkgCasCorrupt "mem-WAY" (mtOff e + 8) 4 "non-zero WAY flags")
    else Right ()
  if reserved /= 0
    then Left (pkgCasCorrupt "mem-WAY" (mtOff e + 12) 4 "non-zero WAY reserved")
    else Right ()
  if mtElems e /= fromIntegral nWays
    then Left (pkgCasCorrupt "mem-WAY" (mtOff e) (mtLen e) "elemCount mismatch")
    else Right ()
  let need = wayHeaderSize + fromIntegral nWays * wayRowSize
  if need > mtLen e
    then Left (pkgCasCorrupt "mem-WAY" 0 0 "table overruns section")
    else Right ()
  rows <- mapM (parseRow body (mtOff e)) [0 .. nWays - 1]
  let codes = sortBy compare [c | (c, _, _, _) <- rows]
  if codes /= [fromIntegral wayCodeNormal, fromIntegral wayCodeDyn, fromIntegral wayCodeProf]
    then Left (pkgCasCorrupt "mem-WAY" (mtOff e) (mtLen e) "way codes are not exactly {1,2,3}")
    else Right ()
  return (sortBy (comparing (\(c, _, _, _) -> c)) rows, mtOff e, mtLen e)
  where
    parseRow body base i = do
      let off = wayHeaderSize + fromIntegral i * wayRowSize
      wc <- getU32le body off
      obj <- getU32le body (off + 4)
      rts <- getU32le body (off + 8)
      fl <- getU32le body (off + 12)
      if wc < fromIntegral wayCodeNormal || wc > fromIntegral wayCodeProf
        then Left (pkgCasCorrupt "mem-WAY" (base + off) 4 "way code outside 1..3")
        else Right ()
      if obj < 1 || obj > 3
        then Left (pkgCasCorrupt "mem-WAY" (base + off + 4) 4 "objKind outside 1..3")
        else Right ()
      if rts < 1 || rts > 3
        then Left (pkgCasCorrupt "mem-WAY" (base + off + 8) 4 "rtsKind outside 1..3")
        else Right ()
      if fl /= 0
        then Left (pkgCasCorrupt "mem-WAY" (base + off + 12) 4 "non-zero way flags")
        else Right ()
      return (wc, obj, rts, fl)

-- | Drop adjacent duplicates from a sorted list.
dedupSorted :: [B.ByteString] -> [B.ByteString]
dedupSorted [] = []
dedupSorted [x] = [x]
dedupSorted (x : y : rest)
  | x == y = dedupSorted (y : rest)
  | otherwise = x : dedupSorted (y : rest)

-- | Parse Section 1: arena, string descriptors (with @xxh3@ recheck),
-- modules, and re-export target hashes.
parseMemStr
  :: B.ByteString
  -> [MemToc]
  -> B.ByteString
  -> Either PkgCasError
       (Word32, Word32, Map Word32 B.ByteString, Map B.ByteString Word32,
        [(B.ByteString, B.ByteString)], [(Word32, Word32)], [B.ByteString])
parseMemStr bytes tocs selfH = do
  e <- findMemToc tagSTR tocs
  body <- memSlice bytes (mtOff e) (mtLen e)
  arenaLen <- getU64le body 0
  strCount32 <- getU32le body 8
  modCount32 <- getU32le body 12
  availCount32 <- getU32le body 16
  let need =
        20 + toInteger arenaLen + toInteger strCount32 * 24
          + toInteger modCount32 * 20 + toInteger availCount32 * 52
  if need > toInteger (mtLen e)
    then Left (pkgCasCorrupt "mem-STR" 0 0 "table overruns section")
    else Right ()
  if mtElems e /= fromIntegral strCount32
    then Left (pkgCasCorrupt "mem-STR" (mtOff e) (mtLen e) "elemCount mismatch")
    else Right ()
  let strCount64 = fromIntegral strCount32 :: Word64
      descBase = 20 + arenaLen
  -- A corrupt @arenaLen@ near @maxBound@ wraps @descBase@ to a small
  -- value; every later read is still range-checked, but refuse the wrap
  -- here with attribution instead of misparsing downstream.
  if descBase < 20
    then Left (pkgCasCorrupt "mem-STR" 20 arenaLen "descriptor base wraps")
    else Right ()
  arena <- memSlice body 20 arenaLen
  -- One shared enumeration: the old code regenerated the index
  -- list and re-zipped the descriptors for each of the two maps.
  let indices = memUpto strCount32
  descPairs <- mapM (parseDesc body arena arenaLen descBase) indices
  let strs = Map.fromList (zip indices descPairs)
      strIndex = Map.fromList [(bs, i) | (i, bs) <- zip indices descPairs]
      modBase = descBase + strCount64 * 24
  if modBase < descBase
    then Left (pkgCasCorrupt "mem-STR" descBase modBase "module base wraps")
    else Right ()
  mods <- mapM (parseMod body strs strCount64 modBase) (memUpto modCount32)
  let availBase = modBase + fromIntegral modCount32 * 20
  if availBase < modBase
    then Left (pkgCasCorrupt "mem-STR" modBase availBase "re-export base wraps")
    else Right ()
  targets <- mapM (parseAvail body strCount64 availBase) (memUpto availCount32)
  let depHs = dedupSorted (sortBy compare [h | h <- targets, h /= selfH])
      modPairs = [(p, n) | (p, n, _, _) <- mods]
      modRanges = [(b, c) | (_, _, b, c) <- mods]
  return (strCount32, modCount32, strs, strIndex, modPairs, modRanges, depHs)
  where
    parseDesc body arena arenaLen descBase i = do
      let base = descBase + fromIntegral i * 24
      off <- getU64le body base
      len <- getU32le body (base + 8)
      _flags <- getU32le body (base + 12)
      xxh <- getU64le body (base + 16)
      checkRange "mem-STR.arena" arenaLen off (fromIntegral len)
      let bs = B.take (fromIntegral len) (B.drop (fromIntegral off) arena)
      if xxh3_64 bs /= xxh
        then Left (pkgCasCorrupt "mem-STR.desc" base 24 "xxh3 accelerator mismatch")
        else Right ()
      return bs
    parseMod body strs strCount64 modBase i = do
      let base = modBase + fromIntegral i * 20
      p <- getU32le body base
      n <- getU32le body (base + 4)
      _safe <- memU8 body (base + 8)
      _trust <- memU8 body (base + 9)
      _flags <- getU16le body (base + 10)
      cnt <- getU32le body (base + 12)
      baseRec <- getU32le body (base + 16)
      if fromIntegral p >= strCount64 || fromIntegral n >= strCount64
        then Left (pkgCasCorrupt "mem-STR.mod" base 20 "string index out of range")
        else Right ()
      case (Map.lookup p strs, Map.lookup n strs) of
        (Just pbs, Just nbs) -> Right (pbs, nbs, baseRec, cnt)
        -- Total pair enumeration: every missing-string shape fails
        -- closed (was a silent catch-all).
        (Nothing, _) -> Left (pkgCasCorrupt "mem-STR.mod" base 20 "string missing")
        (_, Nothing) -> Left (pkgCasCorrupt "mem-STR.mod" base 20 "string missing")
    parseAvail body strCount64 availBase i = do
      let base = availBase + fromIntegral i * 52
      fm <- getU32le body base
      fo <- getU32le body (base + 4)
      fns <- memU8 body (base + 8)
      th <- memSlice body (base + 12) 32
      tm <- getU32le body (base + 44)
      to <- getU32le body (base + 48)
      if fromIntegral fm >= strCount64 || fromIntegral fo >= strCount64
        then Left (pkgCasCorrupt "mem-STR.avail" base 52 "from index out of range")
        else Right ()
      if fromIntegral tm >= strCount64 || fromIntegral to >= strCount64
        then Left (pkgCasCorrupt "mem-STR.avail" base 52 "target index out of range")
        else Right ()
      case nsTagFromCode fns of
        Nothing -> Left (pkgCasCorrupt "mem-STR.avail" base 52 "bad name-space")
        Just _ -> Right th

-- | Parse Section 2: capacity\/count geometry plus the EMPTY-sentinel
-- proof. Returns the capacity, the raw @h2@ bytes, and the raw slot area.
parseMemTab
  :: B.ByteString
  -> [MemToc]
  -> Either PkgCasError (Word32, B.ByteString, B.ByteString)
parseMemTab bytes tocs = do
  e <- findMemToc tagTAB tocs
  body <- memSlice bytes (mtOff e) (mtLen e)
  cap32 <- getU32le body 0
  count32 <- getU32le body 4
  let cap = fromIntegral cap32 :: Word64
      count = fromIntegral count32 :: Word64
  if cap == 0 || cap .&. (cap - 1) /= 0
    then Left (pkgCasCorrupt "mem-TAB" 0 4 "capacity not a power of two")
    else Right ()
  if count * 8 > cap * 7
    then Left (pkgCasCorrupt "mem-TAB" 4 4 "load factor exceeds 7/8")
    else Right ()
  let need = 16 + toInteger cap + toInteger cap * 16
  if need > toInteger (mtLen e)
    then Left (pkgCasCorrupt "mem-TAB" 0 0 "index overruns section")
    else Right ()
  if mtElems e /= count
    then Left (pkgCasCorrupt "mem-TAB" (mtOff e) (mtLen e) "elemCount mismatch")
    else Right ()
  h2bytes <- memSlice body 16 cap
  if B.any (== ctrlEmpty) h2bytes
    then Right ()
    else Left (pkgCasCorrupt "mem-TAB" 16 cap "EMPTY-less table")
  slots <- memSlice body (16 + cap) (cap * 16)
  return (cap32, h2bytes, slots)

-- | Section 4 record count from the TOC element count.
parseMemSccCount :: [MemToc] -> Either PkgCasError Word32
parseMemSccCount tocs = do
  e <- findMemToc tagSCC tocs
  if mtElems e > fromIntegral (maxBound :: Word32)
    then Left (pkgCasCorrupt "mem-SCC" (mtOff e) (mtLen e) "record count exceeds 32 bits")
    else Right ()
  let n = toInteger (mtElems e)
  if n * 128 > toInteger (mtLen e)
    then Left (pkgCasCorrupt "mem-SCC" (mtOff e) (mtLen e) "records overrun section")
    else Right ()
  return (fromIntegral (mtElems e))

-- | Section 3 bounds check: header counts fit the section and the TOC
-- element count agrees with the bucket count.
parseMemCohCheck :: B.ByteString -> [MemToc] -> Either PkgCasError ()
parseMemCohCheck bytes tocs = do
  e <- findMemToc tagCOH tocs
  body <- memSlice bytes (mtOff e) (mtLen e)
  bucketCount32 <- getU32le body 0
  entryTotal32 <- getU32le body 4
  fixityCount32 <- getU32le body 8
  let need =
        16 + toInteger bucketCount32 * 16 + toInteger entryTotal32 * 4
          + toInteger fixityCount32 * 12
  if need > toInteger (mtLen e)
    then Left (pkgCasCorrupt "mem-COH" 0 0 "table overruns section")
    else Right ()
  if mtElems e /= fromIntegral bucketCount32
    then Left (pkgCasCorrupt "mem-COH" (mtOff e) (mtLen e) "elemCount mismatch")
    else Right ()

-- | Read one raw index slot: @(modIdx, occIdx, recIdx, nsCode)@.
readMemSlot :: B.ByteString -> Word32 -> Either PkgCasError (Word32, Word32, Word32, Word8)
readMemSlot slots i = do
  let base = fromIntegral i * 16 :: Word64
  mi <- getU32le slots base
  oi <- getU32le slots (base + 4)
  ri <- getU32le slots (base + 8)
  flags <- getU32le slots (base + 12)
  return (mi, oi, ri, fromIntegral (flags .&. 0xFF))

-- | Validate every filled index slot at open time: module\/occurrence
-- indices in range, known name-space, and record targets that agree with
-- the module ranges (a dangling @0xFFFFFFFF@ is only legal on a module
-- slot of an empty module).
-- See Note [PkgCas Zero-Tmp In-Memory Pipeline].
validateMemSlots
  :: B.ByteString
  -> B.ByteString
  -> Word32
  -> Word32
  -> Word32
  -> [(Word32, Word32)]
  -> Word32
  -> Either PkgCasError ()
validateMemSlots h2bytes slots cap modCount strCount modRanges sccCount =
  mapM_ validate (memUpto cap)
  where
    validate i = do
      h <- memU8 h2bytes (fromIntegral i)
      if h == ctrlEmpty || h == ctrlDeleted
            then Right ()
            else do
              (mi, oi, ri, nsCode) <- readMemSlot slots i
              if mi >= modCount
                then Left (pkgCasCorrupt "mem-TAB" 0 0 "slot module out of range")
                else Right ()
              if oi >= strCount
                then Left (pkgCasCorrupt "mem-TAB" 0 0 "slot occurrence out of range")
                else Right ()
              case nsTagFromCode nsCode of
                Nothing -> Left (pkgCasCorrupt "mem-TAB" 0 0 "bad slot name-space")
                Just _ -> Right ()
              if ri == 0xFFFFFFFF
                then case listAt modRanges (fromIntegral mi) of
                  Just (base, cnt)
                    | nsCode == nsCodeModule && base == 0xFFFFFFFF && cnt == 0 -> Right ()
                    | otherwise -> Left (pkgCasCorrupt "mem-TAB" 0 0 "dangling slot index")
                  Nothing -> Left (pkgCasCorrupt "mem-TAB" 0 0 "slot module out of range")
                else
                  if ri >= sccCount
                    then Left (pkgCasCorrupt "mem-TAB" 0 0 "slot record out of range")
                    else Right ()

-- | Refuse a pack whose in-memory index disagrees with itself: the
-- unit-id string must be the UTF-8 decoding of the unit-id bytes and
-- the self-hash must be @sha256@ of those bytes. A hand-built or
-- corrupted record otherwise enters the by-hash index under a key no
-- dependent can derive, silently shadowing or orphaning the real one.
-- See Note [PkgCas Stacked Package-DB Shadowing].
checkUnitPackIndex :: UnitPack -> Either PkgCasError ()
checkUnitPackIndex p = do
  uidStr <- utf8Decode (upUnitIdBytes p)
  if uidStr /= upUnitId p
    then Left (pkgCasCorrupt "mem-resolve" 0 0 ("unitId index mismatch: " ++ upUnitId p))
    else Right ()
  if not (sameSha256Digest (sha256 (upUnitIdBytes p)) (upSelfHash p))
    then Left (pkgCasCorrupt "mem-resolve" 0 0 ("selfHash index mismatch: " ++ upUnitId p))
    else Right ()
  -- Interface and epoch stamps must be bound digests: a hand-built or
  -- corrupted record with truncated key material never enters
  -- resolution. See Note [PkgCas SHA-256 Digest Shape] in PkgCasHash.
  mapM_
    (\(nm, dg) ->
       if isBoundSha256Digest dg
         then Right ()
         else Left (pkgCasCorrupt "mem-resolve" 0 0 (nm ++ " index mismatch: " ++ upUnitId p)))
    [ ("ifaceHash", upIface p)
    , ("wireHash", abiWire (upAbi p))
    , ("callHash", abiCall (upAbi p))
    , ("rtsHash", abiRts (upAbi p))
    ]
  if abiCasSchema (upAbi p) /= pkgCasSchemaTag
    then Left (pkgCasCorrupt "mem-resolve" 0 0 ("casSchema index mismatch: " ++ upUnitId p))
    else Right ()

-- | Refuse duplicate unit-ids or self-hashes within one pack set.
-- See Note [PkgCas Stacked Package-DB Shadowing].
checkUniquePacks :: [UnitPack] -> Either PkgCasError ()
checkUniquePacks packs = do
  mapM_ checkUnitPackIndex packs
  case firstDuplicate (map upUnitId packs) of
    Just d -> Left (pkgCasCorrupt "mem-resolve" 0 0 ("duplicate unit: " ++ d))
    Nothing -> Right ()
  case firstDuplicate (map upSelfHash packs) of
    Just hh -> Left (pkgCasCorrupt "mem-resolve" 0 0 ("duplicate unit hash: " ++ toHexLower hh))
    Nothing -> Right ()

-- | Deterministic multi-unit resolution, dependencies first.
-- Fails closed on corrupt indices, duplicate unit ids, ABI\/version
-- skew, unknown providers, and dependency cycles.
-- See Note [PkgCas Multi-Unit Resolution Order] and
-- Note [PkgCas Stacked Package-DB Shadowing].
resolveUnitPacks :: [UnitPack] -> Either PkgCasError [UnitPack]
resolveUnitPacks packs = do
  checkUniquePacks packs
  case packs of
    [] -> Right []
    (first : _) -> do
      let abi0 = upAbi first
      mapM_ (checkAbi abi0) packs
      let byHash = Map.fromList [(upSelfHash p, p) | p <- packs]
          byUid = Map.fromList [(upUnitId p, p) | p <- packs]
      depUids <- mapM (resolveDeps byHash) packs
      ordered <- kahn depUids
      mapM (toPack byUid) ordered
  where
    checkAbi abi0 p = case epochMismatch abi0 (upAbi p) of
      Nothing -> Right ()
      Just field ->
        Left
          ( pkgCasCorrupt "mem-resolve" 0 0
              ("epoch drift: " ++ field ++ " (ABI skew: " ++ upUnitId p ++ ")")
          )
    resolveDeps byHash p = do
      providers <- mapM (lookupDep byHash p) (upDepHashes p)
      return (upUnitId p, dedupStrs (sortBy compare providers))
    lookupDep byHash p h = case Map.lookup h byHash of
      Nothing ->
        Left
          ( pkgCasCorrupt "mem-resolve" 0 0
              ("unknown unit dependency " ++ toHexLower h ++ " required by " ++ upUnitId p)
          )
      Just q -> Right (upUnitId q)
    toPack byUid u = case Map.lookup u byUid of
      Just p -> Right p
      Nothing -> Left (pkgCasCorrupt "mem-resolve" 0 0 ("unknown unit: " ++ u))

-- | Resolve a stack of package-DB layers (head = topmost layer).
-- The highest layer carrying a unit-id wins; lower copies are
-- shadowed and excluded. Duplicates within a single layer or corrupt
-- pack indices refuse; winners then resolve exactly as
-- 'resolveUnitPacks' (epoch, providers, deterministic order).
-- See Note [PkgCas Stacked Package-DB Shadowing].
resolveStackedUnitPacks :: [[UnitPack]] -> Either PkgCasError [UnitPack]
resolveStackedUnitPacks layers = do
  mapM_ checkUniquePacks layers
  resolveUnitPacks (winners layers)
  where
    -- Set-backed seen set: the old @notElem@ seen-list plus
    -- @(++)@ accumulation was quadratic over a large stacked load.
    winners = go Set.empty
    go _ [] = []
    go seen (layer : rest) =
      let fresh = [p | p <- layer, Set.notMember (upUnitId p) seen]
       in fresh ++ go (Set.union seen (Set.fromList (map upUnitId fresh))) rest

-- | Drop adjacent duplicates from a sorted string list.
dedupStrs :: [String] -> [String]
dedupStrs [] = []
dedupStrs [x] = [x]
dedupStrs (x : y : rest)
  | x == y = dedupStrs (y : rest)
  | otherwise = x : dedupStrs (y : rest)

-- | Linear merge of two sorted string lists. The Kahn use below
-- feeds disjoint ascending inputs; the 'EQ' arm keeps both copies so
-- the merge always equals sorting the concatenation.
mergeSorted :: [String] -> [String] -> [String]
mergeSorted [] ys = ys
mergeSorted xs [] = xs
mergeSorted (x : xs) (y : ys) = case compare x y of
  LT -> x : mergeSorted xs (y : ys)
  GT -> y : mergeSorted (x : xs) ys
  EQ -> x : y : mergeSorted xs ys

-- | Kahn's algorithm over lexicographically sorted ready sets:
-- dependencies are emitted before their dependents, and the output is a
-- pure function of the input set.
--
-- The ready set stays sorted by merging the (sorted) newly-ready
-- units into it: the old @sortBy compare (us ++ newly)@ re-sorted and
-- re-allocated the whole set via @(++)@ per emitted unit.
-- See Note [PkgCas Multi-Unit Resolution Order].
kahn :: [(String, [String])] -> Either PkgCasError [String]
kahn depUids = go initialReady indeg []
  where
    rdepMap = Map.fromListWith (++) [(d, [u]) | (u, ds) <- depUids, d <- ds]
    indeg = Map.fromList [(u, length ds) | (u, ds) <- depUids]
    initialReady = sortBy compare [u | (u, n) <- Map.toList indeg, n == 0]
    go ready indegM emitted = case ready of
      [] ->
        if length emitted == length depUids
          then Right (reverse emitted)
          else Left (pkgCasCorrupt "mem-resolve" 0 0 "cyclic unit dependency")
      (u : us) ->
        let ds = Map.findWithDefault [] u rdepMap
            (indegM2, newly) = goDec (indegM, []) ds
         in go (mergeSorted us (sortBy compare newly)) indegM2 (u : emitted)
    -- Total strict tail recursion over the dependent spine (was a
    -- strict left fold): the indegree pair is forced at every step,
    -- byte-identical output.
    goDec acc [] = acc
    goDec acc (d : rest) =
      let acc' = dec acc d in acc' `seq` goDec acc' rest
    dec (m, ns) d = case Map.lookup d m of
      Nothing -> (m, ns)
      Just n ->
        let n2 = n - 1
         in (Map.insert d n2 m, if n2 == 0 then d : ns else ns)

-- | Resolve @(package, module, occurrence, name-space)@ to a Section 4
-- record index purely over the resident image. Returns 'Nothing' for
-- absent symbols (not corruption).
-- See Note [PkgCas Zero-Tmp In-Memory Pipeline].
lookupUnitSymbol
  :: UnitPack -> String -> String -> String -> NsTag -> Either PkgCasError (Maybe Word32)
lookupUnitSymbol pack pkg modStr occ ns = do
  let pkgB = utf8Encode pkg
      modB = utf8Encode modStr
      occB = utf8Encode occ
  case findModules pkgB modB (upMods pack) 0 [] of
    [] -> Right Nothing
    [mi] -> lookupInModule pack mi modB occB ns
    -- Total shape enumeration: two or more candidate modules are an
    -- ambiguous (corrupt) resolution (was a silent catch-all).
    (_ : _ : _) -> Left (pkgCasCorrupt "mem-lookup" 0 0 "ambiguous module")
  where
    -- Single scan that stops after two matches: full ambiguity
    -- detection without zipping an index list or materializing the
    -- whole match list.
    findModules
      :: B.ByteString -> B.ByteString -> [(B.ByteString, B.ByteString)] -> Word32 -> [Word32] -> [Word32]
    findModules _ _ [] _ hits = hits
    findModules _ _ _ _ hits@(_ : _ : _) = hits
    findModules wantPkg wantMod ((p, m) : ms) mi hits
      | p == wantPkg && m == wantMod = findModules wantPkg wantMod ms (mi + 1) (mi : hits)
      | otherwise = findModules wantPkg wantMod ms (mi + 1) hits

-- | Probe within a known module index.
lookupInModule
  :: UnitPack -> Word32 -> B.ByteString -> B.ByteString -> NsTag -> Either PkgCasError (Maybe Word32)
lookupInModule pack mi modB occB ns =
  case Map.lookup occB (upStrIndex pack) of
    Nothing -> Right Nothing
    Just oi -> probeMem pack mi oi ns modB occB

-- | Normative SwissTable probe, pure and bounded: at most @cap@ steps,
-- ending at the first EMPTY sentinel.
-- See Note [PkgCas Zero-Tmp In-Memory Pipeline].
probeMem
  :: UnitPack -> Word32 -> Word32 -> NsTag -> B.ByteString -> B.ByteString
  -> Either PkgCasError (Maybe Word32)
probeMem pack mi oi ns modB occB =
  if cap == 0 || h2Len /= cap64 || slotLen /= cap64 * 16
    then Left (pkgCasCorrupt "mem-lookup" 0 0 "corrupt table geometry")
    else go 0 start
  where
    cap = upTabCap pack
    cap64 = fromIntegral cap :: Word64
    h2Len = fromIntegral (B.length (upH2 pack)) :: Word64
    slotLen = fromIntegral (B.length (upSlots pack)) :: Word64
    digest = symDigest (upUnitIdBytes pack) modB occB ns
    h2 = h2Of digest
    start = fromIntegral (posHash digest `mod` fromIntegral cap) :: Word32
    nsCode = nsTagCode ns
    go steps slot
      | steps >= cap =
          Left (pkgCasCorrupt "mem-lookup" 0 0 "probe bound exceeded: no EMPTY sentinel")
      | otherwise =
          let h = B.index (upH2 pack) (fromIntegral slot)
           in if h == ctrlEmpty
                then Right Nothing
                else
                  if h == ctrlDeleted || h /= h2
                    then go (steps + 1) ((slot + 1) `mod` cap)
                    else do
                      s <- readMemSlot (upSlots pack) slot
                      case s of
                        (smi, soi, sri, sns)
                          | smi == mi && soi == oi && sns == nsCode ->
                              confirm steps slot soi sri
                          | otherwise -> go (steps + 1) ((slot + 1) `mod` cap)
    confirm steps slot soi sri = do
      ob <- case Map.lookup soi (upStrs pack) of
        Nothing -> Left (pkgCasCorrupt "mem-lookup" 0 0 "string index out of range")
        Just b -> Right b
      if ob /= occB
        then go (steps + 1) ((slot + 1) `mod` cap)
        else case listAt (upMods pack) (fromIntegral mi) of
          Nothing -> Left (pkgCasCorrupt "mem-lookup" 0 0 "module index out of range")
          Just (_, mb) ->
            if mb /= modB
              then go (steps + 1) ((slot + 1) `mod` cap)
              else Right (Just sri)
