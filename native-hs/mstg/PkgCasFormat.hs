-- SPDX-License-Identifier: Apache-2.0
-- | @.pkg-cas@ v1 wire format: constants, little-endian codec, layout model.
--
-- Implements PRD @PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md@ sections 3.0,
-- 3.1 (fixed 128 B header, 64 B auth prefix, 64 B TOC entries), 3.2 (string
-- pool), 3.3 (SwissTable index), 3.4 (coherence buckets), 3.5 (128 B
-- @DeclSCC@ records), 3.6 (code atom arena + cold sections) and 3.7
-- (integrity rules).
--
-- [@Decision@] Canonical SCC order is @(moduleIdx, hSem, occBytes, nsCode)@.
-- The module table format (@sccBase@\/@nSccs@ range per module) requires each
-- module's records to be contiguous in Section 4, which a global @hSem@
-- sort cannot provide; within a module records are @hSem@-sorted so the
-- per-@DeclSCC@ early cutoff keeps working.
module PkgCasFormat
  ( -- * Magic / version / flags
    pkgCasMagic
  , pkgCasVersion
  , flagHasCode
  , flagPureProfile
  , flagHasDocs
  , flagHasHdrs
  , flagHasLink
  , flagHasBkpk
  , flagIndefinite
    -- * Section tags (FourCC, little-endian u32)
  , tagUNIT
  , tagSTR
  , tagTAB
  , tagCOH
  , tagSCC
  , tagCODE
  , tagDOCS
  , tagHDRS
  , tagLINK
  , tagBKPK
  , tagWAY
    -- * Layout sizes
  , headerSize
  , authSize
  , tocBase
  , tocEntrySize
  , maxSectionCount
  , sccRecordSize
  , strDescSize
  , modEntrySize
  , availEntrySize
  , tabSlotSize
  , tabHeaderSize
  , cohBucketSize
  , cohMemberSize
  , fixityEntrySize
  , codeEntrySize
  , relocEntrySize
  , coldEntrySize
  , wayHeaderSize
  , wayRowSize
  , wayCodeNormal
  , wayCodeDyn
  , wayCodeProf
  , wayAbiVersion
  , pkgCasSchemaVersion
  , pkgCasSchemaTag
  , pkgCasLinkSchemaVersion
  , pkgCasLinkFormatTag
  , pkgCasOptLevelTag
  , pkgCasKnownFlags
  , minPkgCasSectionCount
  , maxPkgCasSectionCount
  , maxTableElems
  , validatePkgCasHeader
  , checkTableLength
  , isSha256Digest
  , isBoundEpochDigest
  , isSha256HexDigest
  , checkSha256Digest
  , checkBoundEpochDigest
  , maxCasDepKeys
  , maxReexportDepth
  , maxTypesynDepth
    -- * Name-space / kind / arch codes
  , nsCodeValue
  , nsCodeDataCon
  , nsCodeTyVar
  , nsCodeTyCon
  , nsCodeModule
  , nsCodeFamily
  , nsCodeRule
  , kindValue
  , kindTyCon
  , kindDataCon
  , kindClass
  , kindFamily
  , kindRule
  , visExported
  , visPrivate
  , visInstanceOnly
  , cohKindClsInst
  , cohKindDataFamAx
  , cohKindTypeFamAx
  , cohKindRule
  , cohKindComplete
  , ctrlEmpty
  , ctrlDeleted
    -- * Errors and bounds checking
  , PkgCasError (..)
  , pkgCasCorrupt
  , checkRange
  , checkAligned
  , alignUp64
  , alignUp64Checked
  , listAt
  , firstDuplicate
    -- * Little-endian codec
  , putU16le
  , putU32le
  , putU64le
  , putI32le
  , getU16le
  , getU32le
  , getU64le
  , getI32le
  , utf8Encode
  , utf8Decode
    -- * Builder model (shared by writer and reader)
  , NsTag (..)
  , nsTagCode
  , nsTagFromCode
  , SccKind (..)
  , sccKindCode
  , sccKindFromCode
  , SccSpec (..)
  , CohSpec (..)
  , FixitySpec (..)
  , RelocSpec (..)
  , CodeSpec (..)
  , ReExportSpec (..)
  , ModuleSpec (..)
  , PkgCasUnit (..)
  , renderBuilder
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits (complement, (.&.), (.|.), shiftL, shiftR)
import Data.Char (ord)
import Data.List (sort)
import Data.Word (Word8, Word16, Word32, Word64)

-- ------------------------------------------------------------ magic/version

-- | 8-byte magic @\"GHCPKGC1\"@ at offset @0x0000@.
pkgCasMagic :: B.ByteString
pkgCasMagic = B.pack [0x47, 0x48, 0x43, 0x50, 0x4B, 0x47, 0x43, 0x31]

-- | Format major version at offset @0x0008@.
pkgCasVersion :: Word16
pkgCasVersion = 1

-- | Header flags (offset @0x000A@).
flagHasCode, flagPureProfile, flagHasDocs, flagHasHdrs :: Word16
flagHasCode = 0x0001
flagPureProfile = 0x0002
flagHasDocs = 0x0004
flagHasHdrs = 0x0008

flagHasLink, flagHasBkpk, flagIndefinite :: Word16
flagHasLink = 0x0010
flagHasBkpk = 0x0020
flagIndefinite = 0x0040

-- ------------------------------------------------------------ section tags

-- | TOC entry tags as little-endian u32 over the ASCII FourCC bytes.
tagUNIT, tagSTR, tagTAB, tagCOH, tagSCC :: Word32
tagUNIT = 0x54494E55 -- "UNIT"
tagSTR = 0x20525453 -- "STR "
tagTAB = 0x20424154 -- "TAB "
tagCOH = 0x20484F43 -- "COH "
tagSCC = 0x20434353 -- "SCC "

tagCODE, tagDOCS, tagHDRS, tagLINK, tagBKPK :: Word32
tagCODE = 0x45444F43 -- "CODE"
tagDOCS = 0x53434F44 -- "DOCS"
tagHDRS = 0x53524448 -- "HDRS"
tagLINK = 0x4B4E494C -- "LINK"
tagBKPK = 0x4B504B42 -- "BKPK"

-- | The @WAY@ way-projection section tag (FourCC @"WAY "@).
-- See Note [PkgCas Dynamic-Too Way Projection] in PkgCasUnitLoader.
tagWAY :: Word32
tagWAY = 0x20594157 -- "WAY "

-- ------------------------------------------------------------ layout sizes

-- | Fixed header (@0x00..0x7F@), auth prefix (@0x80..0xBF@), TOC base.
headerSize, authSize, tocBase, tocEntrySize :: Word64
headerSize = 128
authSize = 64
tocBase = 0xC0
tocEntrySize = 64

-- | Overflow guard: at most 32 TOC entries are ever accepted.
maxSectionCount :: Word64
maxSectionCount = 32

-- | Section 4 stride: exactly two 64 B cache lines.
sccRecordSize :: Word64
sccRecordSize = 128

-- | Section 1 descriptor sizes. Avail entries carry the from-side
-- @(mod, occ, ns)@ plus the @(unitHash, mod, occ)@ target: @52 B@.
strDescSize, modEntrySize, availEntrySize :: Word64
strDescSize = 24
modEntrySize = 20
availEntrySize = 52

-- | Section 2 slot/header sizes.
tabSlotSize, tabHeaderSize :: Word64
tabSlotSize = 16
tabHeaderSize = 16

-- | Section 3 bucket/member/fixity sizes.
cohBucketSize, cohMemberSize, fixityEntrySize :: Word64
cohBucketSize = 16
cohMemberSize = 4
fixityEntrySize = 12

-- | Section 5 entry/reloc sizes.
codeEntrySize, relocEntrySize :: Word64
codeEntrySize = 112
relocEntrySize = 16

-- | Cold-section entry size (DOCS\/HDRS 24 B, LINK\/BKPK 8 B entries share it).
coldEntrySize :: Word64
coldEntrySize = 24

-- | @WAY@ section geometry: a 16 B header (@nWays@, @abiVer@, @flags@,
-- @reserved@) followed by one 16 B row per way (@wayCode@, @objKind@,
-- @rtsKind@, @flags@, all little-endian u32).
-- See Note [PkgCas Dynamic-Too Way Projection] in PkgCasUnitLoader.
wayHeaderSize, wayRowSize :: Word64
wayHeaderSize = 16
wayRowSize = 16

-- Note [PkgCas v1 Header & Section Alignment]
-- A pack is one contiguous byte string: a 128 B header (@0x00..0x7F@),
-- a 64 B auth prefix (@0x80..0xBF@) carrying the header\/TOC digests, a
-- TOC of 64 B entries from @0xC0@, then the section bodies. Every
-- section base is rounded up to a 64 B multiple and every body is
-- zero-padded to a 64 B multiple (padding is SHA-covered), so every
-- total and every section length is a multiple of 64. The gate asserts
-- the multiple-64 invariant plus the fixed header geometry and the TOC
-- entry stride.

-- | Bounded traversal limits (fail closed, never hang).
maxReexportDepth, maxTypesynDepth :: Int
maxReexportDepth = 64
maxTypesynDepth = 256

-- ------------------------------------------------------------ codes

-- | 'NameSpaceTag' vocabulary (matches @CoreSemHasher.nameSpaceTag@ tags).
nsCodeValue, nsCodeDataCon, nsCodeTyVar, nsCodeTyCon :: Word8
nsCodeValue = 1
nsCodeDataCon = 2
nsCodeTyVar = 3
nsCodeTyCon = 4

nsCodeModule, nsCodeFamily, nsCodeRule :: Word8
nsCodeModule = 5
nsCodeFamily = 6
nsCodeRule = 7

-- | Section 4 @kind@ field.
kindValue, kindTyCon, kindDataCon, kindClass, kindFamily, kindRule :: Word8
kindValue = 1
kindTyCon = 2
kindDataCon = 3
kindClass = 4
kindFamily = 5
kindRule = 6

-- | Section 4 visibility field.
visExported, visPrivate, visInstanceOnly :: Word8
visExported = 1
visPrivate = 2
visInstanceOnly = 3

-- | Section 3 @InstanceKind@.
cohKindClsInst, cohKindDataFamAx, cohKindTypeFamAx :: Word8
cohKindClsInst = 1
cohKindDataFamAx = 2
cohKindTypeFamAx = 3

cohKindRule, cohKindComplete :: Word8
cohKindRule = 4
cohKindComplete = 5

-- | SwissTable control bytes: EMPTY @0x80@, DELETED @0xFE@, full @0x00..0x7F@.
ctrlEmpty, ctrlDeleted :: Word8
ctrlEmpty = 0x80
ctrlDeleted = 0xFE

-- | Way tags for the @WAY@ section: @1@ static (@normal@), @2@ dynamic
-- (@dyn@, @-dynamic@ objects against the shared interface), @3@ profiled
-- (@prof@). The three rows project ONE canonical MSTG\/interface payload
-- (Section 4 plus the header interface hash) into per-way object\/RTS
-- flavours, abolishing @-dynamic-too@ double compilation.
-- See Note [PkgCas Dynamic-Too Way Projection] in PkgCasUnitLoader.
wayCodeNormal, wayCodeDyn, wayCodeProf :: Word8
wayCodeNormal = 1
wayCodeDyn = 2
wayCodeProf = 3

-- | @WAY@ section ABI version stamped in the section header. A pack whose
-- way table carries any other version is refused at open.
-- See Note [PkgCas Dynamic-Too Way Projection] in PkgCasUnitLoader.
wayAbiVersion :: Word32
wayAbiVersion = 1

-- Note [PkgCas INV-COMP-008 Fingerprint Inclusion]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'INV-COMP-008' requires every @.pkg-cas@ cache key to bind the
-- compiler, RTS, codegen, and CAS-schema fingerprints, so any
-- compiler\/RTS\/codegen\/CAS change deterministically misses stale
-- entries instead of reusing an incompatible artifact. The 128 B
-- header already carries the three content digests (@wire@ at @0x0C@,
-- @call@ at @0x2C@, @rts@ at @0x4C@) plus the backend\/bits\/purity
-- codes at @0x6C@: those six tags are the compiler\/RTS\/codegen
-- half of the key and 'PkgCasUnitLoader.UnitAbi' compares all of
-- them across a resolution closure. The remaining half is the
-- CAS-schema identity below: 'pkgCasSchemaVersion' mirrors the
-- pack format version as a 'Word32' key component, and
-- 'pkgCasSchemaTag' is the canonical schema descriptor (magic,
-- format version, @WAY@ ABI version, header\/auth\/TOC\/record
-- geometry). 'PkgCasUnitLoader' stamps the tag into every opened
-- pack's 'UnitAbi', so a future schema revision changes the key
-- and fails closed instead of aliasing old bytes. The external
-- @ghc-jvm-link@ metadata schema is a second, explicit cache-key
-- leg: 'pkgCasLinkSchemaVersion' (currently @3@, superseding the
-- v2 link metadata) and 'pkgCasLinkFormatTag' are folded into
-- every production cache-key derivation in 'PkgCasHash',
-- 'PkgCasWriter', and 'PkgCasReader', so every pre-v3 @.pkg-cas@
-- entry (bytecode pack and metadata sidecars alike) derives a
-- different, missing key and can never be served stale. Unknown header
-- flag bits ('pkgCasKnownFlags' mask) and the reserved target byte
-- at @0x6F@ are refused at open: silently accepting them would let
-- a corrupt header smuggle a key change past the fingerprint check.
--
-- | CAS-schema version component of the INV-COMP-008 cache key.
-- Mirrors 'pkgCasVersion' (@1@) as a 'Word32' so resolution keys
-- carry the schema identity alongside the content digests.
pkgCasSchemaVersion :: Word32
pkgCasSchemaVersion = 1

-- | Canonical CAS-schema descriptor for the INV-COMP-008 cache key:
-- @magic : format version : WAY ABI : header : auth : TOC : record@.
-- Opened packs stamp this tag into 'PkgCasUnitLoader.UnitAbi'.
-- See Note [PkgCas INV-COMP-008 Fingerprint Inclusion].
pkgCasSchemaTag :: B.ByteString
pkgCasSchemaTag = B.pack
  [ 0x70, 0x6B, 0x67, 0x2D, 0x63, 0x61, 0x73, 0x2D, 0x73, 0x63, 0x68
  , 0x65, 0x6D, 0x61, 0x2D, 0x76, 0x31, 0x3A, 0x47, 0x48, 0x43, 0x50
  , 0x4B, 0x47, 0x43, 0x31, 0x3A, 0x76, 0x31, 0x3A, 0x77, 0x61, 0x79
  , 0x31, 0x3A, 0x31, 0x32, 0x38, 0x3A, 0x36, 0x34, 0x3A, 0x36, 0x34
  , 0x3A, 0x31, 0x32, 0x38
  ]

-- | External @ghc-jvm-link@ metadata schema version component of
-- the INV-COMP-008 cache key: @3@, superseding the v2 link
-- metadata. Every production cache-key derivation folds this
-- version in explicitly, so pre-v3 entries miss by construction.
-- See Note [PkgCas INV-COMP-008 Fingerprint Inclusion].
pkgCasLinkSchemaVersion :: Word32
pkgCasLinkSchemaVersion = 3

-- | Canonical @ghc-jvm-link@ format tag for the INV-COMP-008 cache
-- key: @ghc-jvm-link\/3@ as UTF-8 bytes, length-prefixed by every
-- caller alongside 'pkgCasLinkSchemaVersion'.
-- See Note [PkgCas INV-COMP-008 Fingerprint Inclusion].
pkgCasLinkFormatTag :: B.ByteString
pkgCasLinkFormatTag = utf8Encode "ghc-jvm-link/3"

-- | Canonical optimization-level component of the INV-COMP-008 cache
-- key: @pkg-cas-opt\/1:<level>@ as UTF-8 bytes. Total over every
-- 'Word8' level (the decimal rendering is injective), so tier-bound
-- keys derived by 'UnifiedMstgPhasePipe.casEpochKeyOpt' can never
-- alias across tiers even when a caller-built fingerprint carries a
-- stale @cfOptLevel@. See Note [PkgCas INV-COMP-008 Fingerprint
-- Inclusion] and Note [Opt-tier CAS isolation] in
-- 'UnifiedMstgPhasePipe'.
pkgCasOptLevelTag :: Word8 -> B.ByteString
pkgCasOptLevelTag lvl = utf8Encode ("pkg-cas-opt/1:" ++ show lvl)

-- | Mask of known header flag bits at offset @0x0A@. Any other bit
-- is reserved and refused at open (corrupt-header fail-closed).
-- See Note [PkgCas INV-COMP-008 Fingerprint Inclusion].
pkgCasKnownFlags :: Word16
pkgCasKnownFlags =
  flagHasCode .|. flagPureProfile .|. flagHasDocs .|. flagHasHdrs
    .|. flagHasLink .|. flagHasBkpk .|. flagIndefinite

-- | V1 packs carry the four required sections plus the optional
-- DOCS\/HDRS\/LINK\/BKPK\/WAY projections: @4..11@ TOC entries.
minPkgCasSectionCount, maxPkgCasSectionCount :: Word64
minPkgCasSectionCount = 4
maxPkgCasSectionCount = 11

-- | Hard cap on any single table's element count (@STR@ descriptors,
-- @TAB@ slots, @COH@ buckets\/members, @SCC@ records, @CODE@ atoms):
-- refused before any multiplication or allocation derives from it.
maxTableElems :: Word64
maxTableElems = 16777216

-- Note [PkgCas Versioned Header Magic & Bounded Tables]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The magic's final byte is an ASCII version digit (@GHCPKGC1@):
-- 'validatePkgCasHeader' refuses a pack whose digit disagrees with
-- the version word at @0x08@, so a version bump cannot alias the old
-- magic. It also pins the reserved target byte (@0x6F@), the known
-- flag mask, 'sectionCount' in @4..11@ and @<= 'maxSectionCount'@,
-- @tocByteLen == sectionCount*64@, and the claimed total against the
-- caller-supplied file size. 'checkTableLength' is the table-side
-- twin: element count capped by 'maxTableElems', the byte length
-- multiplication overflow-checked, and the result pinned inside the
-- section\/file total before any reader slices by it.
--
-- | Validate the 128 B header against a caller-supplied total size.
-- Returns @(flags, sectionCount, tocByteLen)@; every check fails
-- closed with the offending offset. See Note [PkgCas Versioned
-- Header Magic & Bounded Tables] and Note [PkgCas INV-COMP-008
-- Fingerprint Inclusion].
validatePkgCasHeader :: Word64 -> B.ByteString -> Either PkgCasError (Word16, Word64, Word64)
validatePkgCasHeader total hdr = do
  checkRange "header" (fromIntegral (B.length hdr)) 0 headerSize
  if B.take 8 hdr /= pkgCasMagic
    then Left (pkgCasCorrupt "header" 0 8 "bad magic (expected GHCPKGC1)")
    else Right ()
  ver <- getU16le hdr 0x08
  if ver /= pkgCasVersion
    then Left (pkgCasCorrupt "header" 0x08 2 "unsupported version")
    else Right ()
  if digitAt7 /= fromIntegral (0x30 + pkgCasVersion)
    then Left (pkgCasCorrupt "header" 7 1 "magic version digit disagrees with version word")
    else Right ()
  flags <- getU16le hdr 0x0A
  if flags .&. complement pkgCasKnownFlags /= 0
    then Left (pkgCasCorrupt "header" 0x0A 2 "unknown header flag bits")
    else Right ()
  -- INV-COMP-008: the wire/call/rts header digests are epoch key
  -- material; each must be a present 32-byte SHA-256 field. The
  -- range check pins the field inside the 128 B header before the
  -- shape check reads it, so a truncated header fails closed here
  -- rather than slicing short bytes into a fingerprint.
  -- See Note [PkgCas Strict SHA-256 Key Components].
  mapM_
    (\(off, nm) -> do
       checkRange "header" (fromIntegral (B.length hdr)) off 32
       checkBoundEpochDigest "header" off nm (B.take 32 (B.drop (fromIntegral off) hdr)))
    [(0x0C, "wireHash"), (0x2C, "callHash"), (0x4C, "rtsHash")]
  _ <- checkRange "header" (fromIntegral (B.length hdr)) 0x6F 1
  if B.index hdr 0x6F /= 0
    then Left (pkgCasCorrupt "header" 0x6F 1 "reserved target byte must be zero")
    else Right ()
  totalClaimed <- getU64le hdr 0x70
  sectionCount <- getU32le hdr 0x78
  tocLen <- getU32le hdr 0x7C
  if totalClaimed /= total
    then Left (pkgCasCorrupt "header" 0x70 8 "st_size != totalByteSize")
    else Right ()
  -- See Note [PkgCas v1 Header & Section Alignment]: every honest
  -- pack size is a 64 B multiple (sections are 64 B padded), so an
  -- unaligned claimed total is corrupt, never a truncated pack.
  if total `mod` 64 /= 0
    then Left (pkgCasCorrupt "header" 0x70 8 "pack size not 64-multiple")
    else Right ()
  let sc = fromIntegral sectionCount :: Word64
      tl = fromIntegral tocLen :: Word64
  if sc < minPkgCasSectionCount || sc > maxPkgCasSectionCount || sc > maxSectionCount
    then Left (pkgCasCorrupt "header" 0x78 4 "sectionCount outside v1 4..11 bound")
    else Right ()
  if tl /= sc * tocEntrySize
    then Left (pkgCasCorrupt "header" 0x7C 4 "tocByteLen != sectionCount*64")
    else Right ()
  _ <- checkRange "header" total tocBase tl
  return (flags, sc, tl)
  where
    digitAt7 = B.index hdr 7

-- | Bounded table length: @checkTableLength section total elems size@
-- returns the checked byte length. Refuses zero element size, counts
-- above 'maxTableElems', multiplication overflow, and byte lengths
-- past @total@. See Note [PkgCas Versioned Header Magic & Bounded
-- Tables].
checkTableLength :: String -> Word64 -> Word64 -> Word64 -> Either PkgCasError Word64
checkTableLength section total elems elemSize
  | elemSize == 0 =
      Left (pkgCasCorrupt section 0 elems "zero table element size")
  | elems > maxTableElems =
      Left (pkgCasCorrupt section elems elemSize "table element count exceeds bound")
  | elems > maxBound `div` elemSize =
      Left (pkgCasCorrupt section elems elemSize "table byte length wraps")
  | elems * elemSize > total =
      Left (pkgCasCorrupt section elems (elems * elemSize) "table byte length past total")
  | otherwise = Right (elems * elemSize)

-- Note [PkgCas Strict SHA-256 Key Components]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008 keying is only as strict as its weakest component:
-- a fingerprint field that is 31 bytes, empty, or the all-zero
-- sentinel would derive keys no honest SHA-256 output can reach
-- (or, for the zero sentinel, silently mean "unbound epoch").
-- 'isSha256Digest' pins the 32-byte shape every SHA-256 output has;
-- 'isBoundEpochDigest' additionally refuses the all-zero sentinel,
-- which no caller-supplied identity string hashes to in practice
-- and which therefore marks a component that was never bound.
-- 'isSha256HexDigest' is the same shape check for the lowercase
-- hex rendering used as on-disk CAS entry names and in @.meta@
-- markers. 'checkSha256Digest' is the fail-closed form for header
-- fields. 'maxCasDepKeys' bounds the dependency-key list folded
-- into one store key, so key derivation never allocates or sorts
-- an unbounded attacker-supplied list. Epoch entry points in
-- 'PkgCasWriter' refuse fingerprints failing 'isBoundEpochDigest'
-- on any component (plus opt level > 3) before any key is derived
-- or any file is touched; the pure total key functions keep their
-- length-prefixed framing for already-validated inputs.
-- See Note [PkgCas INV-COMP-008 Fingerprint Inclusion].

-- | @True@ iff the bytes are exactly one SHA-256 digest (32 B).
isSha256Digest :: B.ByteString -> Bool
isSha256Digest bs = B.length bs == 32

-- | Strict epoch-component shape: a 32-byte digest that is not the
-- all-zero "unbound" sentinel. See Note above.
isBoundEpochDigest :: B.ByteString -> Bool
isBoundEpochDigest bs = isSha256Digest bs && B.any (/= 0) bs

-- | @True@ iff the string is a 64-character lowercase SHA-256 hex
-- digest (the on-disk CAS key shape).
isSha256HexDigest :: String -> Bool
isSha256HexDigest s =
  length s == 64 && all (\c -> ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')) s

-- | Fail closed unless a header/key field is a 32-byte digest.
checkSha256Digest :: String -> Word64 -> String -> B.ByteString -> Either PkgCasError ()
checkSha256Digest section off field bs
  | isSha256Digest bs = Right ()
  | otherwise = Left (pkgCasCorrupt section off (fromIntegral (B.length bs)) (field ++ ": expected 32-byte SHA-256 digest"))

-- | Fail closed unless a field is a /bound/ epoch digest: exactly
-- 32 bytes and not the all-zero unbound sentinel. Header epoch
-- fields (wire\/call\/rts) and per-atom code epochs are key material
-- under 'INV-COMP-008': a zero field would key every such pack to
-- the same unbound epoch, aliasing distinct compiler\/RTS\/CAS
-- identities. See Note [PkgCas Strict SHA-256 Key Components].
checkBoundEpochDigest :: String -> Word64 -> String -> B.ByteString -> Either PkgCasError ()
checkBoundEpochDigest section off field bs
  | isBoundEpochDigest bs = Right ()
  | otherwise = Left (pkgCasCorrupt section off (fromIntegral (B.length bs)) (field ++ ": expected bound 32-byte SHA-256 digest (non-zero)"))

-- | Hard bound on dependency keys folded into one CAS store key:
-- refused before sorting/hashing, never silently truncated.
maxCasDepKeys :: Int
maxCasDepKeys = 65536

-- ------------------------------------------------------------ errors

-- | Fail-closed diagnostic: section, byte offset\/length, human reason.
-- Every offset\/length pair is checked before slicing; violations never
-- become unchecked dereferences or partial results.
data PkgCasError = PkgCasError
  { pceSection :: String
  , pceOff :: Word64
  , pceLen :: Word64
  , pceReason :: String
  } deriving (Eq, Show)

-- | Build a corruption diagnostic.
pkgCasCorrupt :: String -> Word64 -> Word64 -> String -> PkgCasError
pkgCasCorrupt = PkgCasError

-- | @checkRange section total off len@: @off..off+len@ must lie in the file.
-- Uses overflow-checked arithmetic: 64-bit add\/mul wrap fails closed.
checkRange :: String -> Word64 -> Word64 -> Word64 -> Either PkgCasError ()
checkRange section total off len
  | off > total = Left (pkgCasCorrupt section off len "offset past end of file")
  | len > total = Left (pkgCasCorrupt section off len "length exceeds file size")
  | off + len < off = Left (pkgCasCorrupt section off len "offset+length wraps")
  | off + len > total = Left (pkgCasCorrupt section off len "slice past end of file")
  | otherwise = Right ()

-- | Alignment assertion (never assumed).
checkAligned :: String -> Word64 -> Word64 -> Word64 -> Either PkgCasError ()
checkAligned section off align len
  | align == 0 = Left (pkgCasCorrupt section off len "zero alignment")
  | off `mod` align /= 0 =
      Left (pkgCasCorrupt section off len "misaligned offset")
  | otherwise = Right ()

-- | Round up to a 64 B multiple (section bases and file size).
-- See Note [PkgCas v1 Header & Section Alignment].
alignUp64 :: Word64 -> Word64
alignUp64 n = ((n + 63) `div` 64) * 64

-- Note [PkgCas I32 Codec Range and Align Overflow]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'putI32le' emits the low 32 bits of an 'Int'; values outside the signed
-- 32-bit range would wrap, so every writer call site range-checks its
-- input and fails closed before emitting (see the @relAddend@ guard in
-- 'PkgCasWriter.buildCodeSec'). 'getI32le' sign-extends the wire word:
-- a naive @fromIntegral w32 -> Int@ zero-extends on 64-bit targets and
-- turns @0xFFFFFFFF@ into @4294967295@ instead of @-1@, so the decoder
-- subtracts @2^32@ above @0x7FFFFFFF@. Codec offsets convert @Word64@
-- to 'Int' only after 'checkRange' pins @off + len@ inside the resident
-- buffer, whose length fits 'maxBound :: Int', so the conversion is
-- exact. 'alignUp64' wraps near @maxBound@, so untrusted sizes must go
-- through 'alignUp64Checked', which fails closed instead of wrapping.
--
-- | Overflow-checked 64 B round-up for untrusted sizes: fails closed
-- instead of wrapping near @maxBound@.
-- See Note [PkgCas I32 Codec Range and Align Overflow].
alignUp64Checked :: String -> Word64 -> Either PkgCasError Word64
alignUp64Checked section n
  | n > maxBound - 63 =
      Left (pkgCasCorrupt section n 63 "size rounds past 64-bit range")
  | otherwise = Right (alignUp64 n)

-- | Total list indexing for (INV-QUAL-004): 'Nothing' on negative or
-- out-of-range offsets, so no partial indexing operator remains here.
listAt :: [a] -> Int -> Maybe a
listAt xs i
  | i < 0 = Nothing
  | otherwise = go xs i
  where
    go [] _ = Nothing
    go (y : _) 0 = Just y
    go (_ : rest) k = go rest (k - 1)

-- | First duplicated key in a list, if any (smallest such key).
-- Index builders shared by the in-memory loader and the file-backed
-- reader refuse on 'Just' instead of letting a later 'Map.fromList'
-- row silently shadow an earlier one.
-- See Note [PkgCas Stacked Package-DB Shadowing] in PkgCasUnitLoader.
firstDuplicate :: Ord a => [a] -> Maybe a
firstDuplicate xs = go (sort xs)
  where
    go [] = Nothing
    go [_] = Nothing
    go (a : b : rest)
      | a == b = Just a
      | otherwise = go (b : rest)

-- ------------------------------------------------------------ LE codec

putU16le :: Word16 -> BB.Builder
putU16le w =
  BB.word8 (fromIntegral w)
    <> BB.word8 (fromIntegral (w `shiftR` 8))

putU32le :: Word32 -> BB.Builder
putU32le w =
  BB.word8 (fromIntegral w)
    <> BB.word8 (fromIntegral (w `shiftR` 8))
    <> BB.word8 (fromIntegral (w `shiftR` 16))
    <> BB.word8 (fromIntegral (w `shiftR` 24))

putU64le :: Word64 -> BB.Builder
putU64le w =
  putU32le (fromIntegral w)
    <> putU32le (fromIntegral (w `shiftR` 32))

-- | Emit the low 32 bits of an 'Int' as a signed little-endian word.
-- The caller must range-check to @[-2^31, 2^31-1]@ first: out-of-range
-- inputs would wrap silently.
-- See Note [PkgCas I32 Codec Range and Align Overflow].
putI32le :: Int -> BB.Builder
putI32le i = putU32le (fromIntegral i)

getU16le :: B.ByteString -> Word64 -> Either PkgCasError Word16
getU16le bs off = do
  checkRange "codec" (fromIntegral (B.length bs)) off 2
  let o = fromIntegral off :: Int
      b0 = fromIntegral (B.index bs o) :: Word16
      b1 = fromIntegral (B.index bs (o + 1)) :: Word16
  return (b0 .|. (b1 `shiftL` 8))

getU32le :: B.ByteString -> Word64 -> Either PkgCasError Word32
getU32le bs off = do
  checkRange "codec" (fromIntegral (B.length bs)) off 4
  let o = fromIntegral off :: Int
      b i = fromIntegral (B.index bs (o + i)) :: Word32
  return (b 0 .|. (b 1 `shiftL` 8) .|. (b 2 `shiftL` 16) .|. (b 3 `shiftL` 24))

getU64le :: B.ByteString -> Word64 -> Either PkgCasError Word64
getU64le bs off = do
  checkRange "codec" (fromIntegral (B.length bs)) off 8
  let o = fromIntegral off :: Int
      b i = fromIntegral (B.index bs (o + i)) :: Word64
  return
    ( b 0 .|. (b 1 `shiftL` 8) .|. (b 2 `shiftL` 16) .|. (b 3 `shiftL` 24)
        .|. (b 4 `shiftL` 32) .|. (b 5 `shiftL` 40) .|. (b 6 `shiftL` 48)
        .|. (b 7 `shiftL` 56)
    )

getI32le :: B.ByteString -> Word64 -> Either PkgCasError Int
getI32le bs off = do
  w <- getU32le bs off
  -- Sign-extend: 'fromIntegral' alone would zero-extend on 64-bit
  -- targets and decode @0xFFFFFFFF@ as @4294967295@ instead of @-1@.
  -- See Note [PkgCas I32 Codec Range and Align Overflow].
  return (if w < 0x80000000 then fromIntegral w else fromIntegral w - 0x100000000)

-- ------------------------------------------------------------ UTF-8

-- | Encode a 'String' as UTF-8 (no NUL terminators in the arena).
--
-- Single-pass 'BB.Builder' fold: no intermediate @[Word8]@ list per
-- character and no whole-output list for 'B.pack' to re-traverse.
utf8Encode :: String -> B.ByteString
utf8Encode = renderBuilder . foldMap encChar
  where
    encChar c =
      let o = ord c
       in if o < 0x80
            then BB.word8 (fromIntegral o)
            else
              if o < 0x800
                then
                  BB.word8 (fromIntegral (0xC0 .|. (o `shiftR` 6)))
                    <> BB.word8 (fromIntegral (0x80 .|. (o .&. 0x3F)))
                else
                  if o < 0x10000
                    then
                      BB.word8 (fromIntegral (0xE0 .|. (o `shiftR` 12)))
                        <> BB.word8 (fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F)))
                        <> BB.word8 (fromIntegral (0x80 .|. (o .&. 0x3F)))
                    else
                      BB.word8 (fromIntegral (0xF0 .|. (o `shiftR` 18)))
                        <> BB.word8 (fromIntegral (0x80 .|. ((o `shiftR` 12) .&. 0x3F)))
                        <> BB.word8 (fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F)))
                        <> BB.word8 (fromIntegral (0x80 .|. (o .&. 0x3F)))

-- | Decode UTF-8, failing closed on malformed input.
utf8Decode :: B.ByteString -> Either PkgCasError String
utf8Decode bs = go 0
  where
    n = B.length bs
    go i
      | i >= n = Right []
      | otherwise =
          let b0 = fromIntegral (B.index bs i) :: Int
           in if b0 < 0x80
                then fmap (toEnum b0 :) (go (i + 1))
                else
                  if b0 < 0xC0
                    then Left (pkgCasCorrupt "utf8" (fromIntegral i) 1 "stray continuation byte")
                    else
                      if b0 < 0xE0
                        then twoByte i b0
                        else
                          if b0 < 0xF0
                            then threeByte i b0
                            else
                              if b0 < 0xF5
                                then fourByte i b0
                                else Left (pkgCasCorrupt "utf8" (fromIntegral i) 1 "byte out of range")
    cont i =
      let b = fromIntegral (B.index bs i) :: Int
       in if b .&. 0xC0 == 0x80 then Right (b .&. 0x3F) else Left (pkgCasCorrupt "utf8" (fromIntegral i) 1 "bad continuation")
    twoByte i b0
      | i + 1 >= n = Left (pkgCasCorrupt "utf8" (fromIntegral i) 1 "truncated 2-byte sequence")
      | otherwise = do
          c1 <- cont (i + 1)
          let cp = ((b0 .&. 0x1F) `shiftL` 6) .|. c1
          if cp < 0x80
            then Left (pkgCasCorrupt "utf8" (fromIntegral i) 2 "overlong encoding")
            else fmap (toEnum cp :) (go (i + 2))
    threeByte i b0
      | i + 2 >= n = Left (pkgCasCorrupt "utf8" (fromIntegral i) 1 "truncated 3-byte sequence")
      | otherwise = do
          c1 <- cont (i + 1)
          c2 <- cont (i + 2)
          let cp = ((b0 .&. 0x0F) `shiftL` 12) .|. (c1 `shiftL` 6) .|. c2
          if cp < 0x800 || (cp >= 0xD800 && cp <= 0xDFFF)
            then Left (pkgCasCorrupt "utf8" (fromIntegral i) 3 "overlong or surrogate")
            else fmap (toEnum cp :) (go (i + 3))
    fourByte i b0
      | i + 3 >= n = Left (pkgCasCorrupt "utf8" (fromIntegral i) 1 "truncated 4-byte sequence")
      | otherwise = do
          c1 <- cont (i + 1)
          c2 <- cont (i + 2)
          c3 <- cont (i + 3)
          let cp = ((b0 .&. 0x07) `shiftL` 18) .|. (c1 `shiftL` 12) .|. (c2 `shiftL` 6) .|. c3
          if cp < 0x10000 || cp > 0x10FFFF
            then Left (pkgCasCorrupt "utf8" (fromIntegral i) 4 "code point out of range")
            else fmap (toEnum cp :) (go (i + 4))

-- ------------------------------------------------------------ model

-- | Symbol name-space tag.
data NsTag
  = NsValue
  | NsDataCon
  | NsTyVar
  | NsTyCon
  | NsModule
  | NsFamily
  | NsRule
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Wire code for a name-space tag (@1..7@).
nsTagCode :: NsTag -> Word8
nsTagCode NsValue = nsCodeValue
nsTagCode NsDataCon = nsCodeDataCon
nsTagCode NsTyVar = nsCodeTyVar
nsTagCode NsTyCon = nsCodeTyCon
nsTagCode NsModule = nsCodeModule
nsTagCode NsFamily = nsCodeFamily
nsTagCode NsRule = nsCodeRule

-- | Decode a name-space tag, failing closed on unknown codes.
nsTagFromCode :: Word8 -> Maybe NsTag
nsTagFromCode c
  | c == nsCodeValue = Just NsValue
  | c == nsCodeDataCon = Just NsDataCon
  | c == nsCodeTyVar = Just NsTyVar
  | c == nsCodeTyCon = Just NsTyCon
  | c == nsCodeModule = Just NsModule
  | c == nsCodeFamily = Just NsFamily
  | c == nsCodeRule = Just NsRule
  | otherwise = Nothing

-- | @DeclSCC@ declaration kind.
data SccKind
  = KindValue
  | KindTyCon
  | KindDataCon
  | KindClass
  | KindFamily
  | KindRule
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Wire code for a declaration kind (@1..6@).
sccKindCode :: SccKind -> Word8
sccKindCode KindValue = kindValue
sccKindCode KindTyCon = kindTyCon
sccKindCode KindDataCon = kindDataCon
sccKindCode KindClass = kindClass
sccKindCode KindFamily = kindFamily
sccKindCode KindRule = kindRule

-- | Decode a declaration kind.
sccKindFromCode :: Word8 -> Maybe SccKind
sccKindFromCode c
  | c == kindValue = Just KindValue
  | c == kindTyCon = Just KindTyCon
  | c == kindDataCon = Just KindDataCon
  | c == kindClass = Just KindClass
  | c == kindFamily = Just KindFamily
  | c == kindRule = Just KindRule
  | otherwise = Nothing

-- | One per-@DeclSCC@ interface record (writer input \/ reader output).
data SccSpec = SccSpec
  { sccModPkg :: String
  , sccModName :: String
  , sccOcc :: String
  , sccNs :: NsTag
  , sccKind :: SccKind
  , sccVis :: Word8
  , sccHole :: Bool
  , sccArity :: Word8
  , sccInline :: Word8
  , sccFixity :: Word8
  , sccSafe :: Word8
  , sccDemand :: Word16
  , sccCprTag :: Word16
  , sccRoles :: [Word8]
  , sccBangs :: [(Word8, Word8)]
  , sccPragFlags :: Word8
  , sccPragRefs :: [(String, String, NsTag)]
  , sccTypePayload :: B.ByteString
  , sccUnfolding :: B.ByteString
  , sccSem :: B.ByteString
  , sccMstg :: B.ByteString
  , sccDoc :: Maybe B.ByteString
  } deriving (Eq, Show)

-- | One coherence bucket: key @(pkg, name, kind)@ plus member SCCs.
data CohSpec = CohSpec
  { cohKeyPkg :: String
  , cohKeyName :: String
  , cohKind :: Word8
  , cohMembers :: [(String, String, NsTag)]
  } deriving (Eq, Show)

-- | One exported fixity declaration.
data FixitySpec = FixitySpec
  { fixPkg :: String
  , fixName :: String
  , fixAssoc :: Word8
  , fixPrec :: Word8
  } deriving (Eq, Ord, Show)

-- | One machine-code relocation entry.
data RelocSpec = RelocSpec
  { relOff :: Word32
  , relKind :: Word8
  , relTarget :: Word32
  , relAddend :: Int
  } deriving (Eq, Show)

-- | One Section 5 code atom.
data CodeSpec = CodeSpec
  { codeMstg :: B.ByteString
  , codeArch :: Word8
  , codeEpoch :: B.ByteString
  , codeBytes :: B.ByteString
  , codeRodata :: B.ByteString
  , codeRelocs :: [RelocSpec]
  } deriving (Eq, Show)

-- | One cross-unit re-export projection entry.
data ReExportSpec = ReExportSpec
  { reFromMod :: String
  , reFromOcc :: String
  , reFromNs :: NsTag
  , reTargetUnit :: String
  , reTargetMod :: String
  , reTargetOcc :: String
  } deriving (Eq, Show)

-- | One module descriptor.
data ModuleSpec = ModuleSpec
  { modPkg :: String
  , modName :: String
  , modSafe :: Word8
  , modTrust :: Word8
  , modFlags :: Word16
  } deriving (Eq, Show)

-- | Whole-unit writer input.
data PkgCasUnit = PkgCasUnit
  { puUnitId :: String
  , puWireHash :: B.ByteString
  , puCallHash :: B.ByteString
  , puRtsHash :: B.ByteString
  , puIfaceHash :: B.ByteString
  , puBackend :: Word8
  , puBits :: Word8
  , puPurity :: Word8
  , puPureProfile :: Bool
  , puIndefinite :: Bool
  , puModules :: [ModuleSpec]
  , puSccs :: [SccSpec]
  , puReexports :: [ReExportSpec]
  , puCoh :: [CohSpec]
  , puFixities :: [FixitySpec]
  , puCodes :: [CodeSpec]
  , puHeaders :: [(String, B.ByteString)]
  , puLibs :: [(String, Word8)]
  , puHoles :: [(String, Word32)]
  } deriving (Eq, Show)

-- | Render a lazy builder strictly.
renderBuilder :: BB.Builder -> B.ByteString
renderBuilder = BL.toStrict . BB.toLazyByteString
