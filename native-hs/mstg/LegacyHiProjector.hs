-- SPDX-License-Identifier: Apache-2.0
-- | On-demand @PkgCas ->@ legacy @.hi@ deterministic projector
-- (Boundary C of @docs\/architecture\/PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md@).
--
-- Renders canonical interface records (exports, types, 'Role's,
-- strictness\/demand summaries, fixities, 'H_sig'\/'H_sem' fingerprints)
-- into deterministic legacy @.hi@ wire bytes strictly on demand
-- (@--emit-legacy-hi@). The projector is a pure function: it performs zero
-- codegen passes by construction (no 'IO', no artifact inputs), and its
-- output is byte-identical for a given record set on every run.
--
-- Wire layout (canonical little-endian):
--
-- @
-- magic(9) <> u16(version=1) <> u32(count) <> records... <> u32(fnv1a32)
-- @
--
-- where each record is the fixed-order sequence of length-prefixed fields
-- below, records are sorted by their full 'Ord' key, and @fnv1a32@ is the
-- FNV-1a checksum (non-cryptographic integrity tag only) over
-- @version <> count <> records@. Decoding fails closed on bad magic,
-- version skew, truncation, checksum mismatch, or trailing bytes.
module LegacyHiProjector
  ( Role (..)
  , Assoc (..)
  , FixitySpec (..)
  , IfaceRecord (..)
  , LegacyHiBlob (..)
  , projectLegacyHi
  , projectLegacyHiChecked
  , decodeLegacyHi
  , decodeLegacyHiChecked
  , validateIfaceRecords
  , recordsEpochDigests
  , hiDigestBytes
  , legacyHiMagic
  , legacyHiVersion
  , legacyHiMaxFieldBytes
  , legacyHiMaxRecords
  , legacyHiMinRecordBytes
  ) where

import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (ord)
import Data.List (sort)
import Data.Word (Word16, Word32, Word8)
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL

-- | 'TyCon' parameter role ('Coercible' \/ @GeneralizedNewtypeDeriving@
-- soundness surface).
data Role
  = RoleNominal
  | RoleRepresentational
  | RolePhantom
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Fixity associativity.
data Assoc
  = AssocLeft
  | AssocRight
  | AssocNone
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Exported fixity declaration ('infixl'\/'infixr'\/'infix' with
-- precedence), or the absence of an operator fixity.
data FixitySpec
  = NoFixity
  | FixitySpec Assoc Int
  deriving (Eq, Ord, Show)

-- | One canonical interface record projected from @PkgCas@
-- ('CoreSemCache' summary + Section-4 'DeclSCC' row + coherence bucket).
-- 'H_sig' is the interface early-cutoff hash, 'H_sem' the transitive Core
-- hash; both ride as opaque digests (equality only, never recomputed).
data IfaceRecord = IfaceRecord
  { irModule :: String
  , irOccName :: String
  , irNameSpace :: String
  , irTypeRepr :: String
  , irRoles :: [Role]
  , irStrictness :: String
  , irDemand :: String
  , irFixity :: FixitySpec
  , irHSig :: B.ByteString
  , irHSem :: B.ByteString
  } deriving (Eq, Ord, Show)

-- | A decoded legacy @.hi@ blob: the wire version plus records in
-- canonical (sorted) order.
data LegacyHiBlob = LegacyHiBlob
  { blobVersion :: Int
  , blobRecords :: [IfaceRecord]
  } deriving (Eq, Show)

-- | Eight-plus-one-byte wire magic: @GHCLegHi1@.
legacyHiMagic :: B.ByteString
legacyHiMagic = B.pack [0x47, 0x48, 0x43, 0x4C, 0x65, 0x67, 0x48, 0x69, 0x31]

-- | Length of the wire magic, hoisted out of the per-call decode path.
legacyHiMagicLen :: Int
legacyHiMagicLen = B.length legacyHiMagic

-- | Current wire version.
legacyHiVersion :: Word16
legacyHiVersion = 1

-- Note [LegacyHi Bounded Tables]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Table lengths are bounded before any slicing or looping derives
-- from them: the record count is refused when it exceeds
-- 'legacyHiMaxRecords' or when @count * 'legacyHiMinRecordBytes'@
-- cannot fit the bytes remaining, and every length-prefixed field
-- is refused above 'legacyHiMaxFieldBytes' before 'takeBytes' runs.
-- A corrupt count therefore fails closed at the table header with a
-- bounded-length diagnostic instead of dying mid-record as generic
-- truncation (or looping over a forged count).

-- | Maximum bytes in any one length-prefixed field (64 MiB).
legacyHiMaxFieldBytes :: Int
legacyHiMaxFieldBytes = 64 * 1024 * 1024

-- | Maximum records in one blob.
legacyHiMaxRecords :: Int
legacyHiMaxRecords = 1000000

-- | Minimum wire bytes per record: nine u32 length prefixes (the
-- fixity pair carries none), plus the two fixity bytes.
legacyHiMinRecordBytes :: Int
legacyHiMinRecordBytes = 38

-- | Project records to deterministic legacy @.hi@ bytes. Sorting by the
-- full record key makes input order irrelevant; fixed field order and
-- zero timestamps make repeated runs byte-identical.
--
-- 'foldMap' streams the sorted records into one 'BB.Builder': no
-- intermediate @[BB.Builder]@ list from @map@ is ever materialized.
projectLegacyHi :: [IfaceRecord] -> B.ByteString
projectLegacyHi records = BL.toStrict (BB.toLazyByteString body)
  where
    sorted = sort records
    payload =
      putU16 legacyHiVersion
        <> putU32 (fromIntegral (length sorted))
        <> foldMap encodeRecord sorted
    payloadBytes = BL.toStrict (BB.toLazyByteString payload)
    body =
      BB.byteString legacyHiMagic
        <> BB.byteString payloadBytes
        <> putU32 (fnv1a32 payloadBytes)

-- | Validate canonical records before projection, failing closed on
-- every defect the total encoder would otherwise saturate or silently
-- duplicate: record\/field table bounds, empty module\/occurrence
-- names, fixity precedences outside @0..9@ (the wire encoder saturates
-- those into range, so @prec=99@ and @prec=9@ would collide), and
-- duplicate @(module, occurrence, namespace)@ keys (two records for
-- one export with different digests). Total on every input.
--
-- See Note [Hi epoch checked projection].
validateIfaceRecords :: [IfaceRecord] -> Either String ()
validateIfaceRecords records
  | length records > legacyHiMaxRecords =
      Left "LegacyHi: record count exceeds bounded table length (max records)"
  | otherwise = validateSorted (0 :: Int) (sort records)
  where
    validateSorted _ [] = Right ()
    validateSorted idx (record : rest) = do
      validateRecord idx record
      case rest of
        (next : _)
          | recordKey record == recordKey next ->
              Left
                ( "LegacyHi: duplicate record key at sorted index "
                    ++ show idx
                    ++ " (module="
                    ++ irModule record
                    ++ ", occurrence="
                    ++ irOccName record
                    ++ ", namespace="
                    ++ irNameSpace record
                    ++ ")"
                )
          | otherwise -> validateSorted (idx + 1) rest
        [] -> validateSorted (idx + 1) rest
    recordKey record = (irModule record, irOccName record, irNameSpace record)
    validateRecord idx record = do
      if null (irModule record)
        then Left ("LegacyHi: empty module name at sorted index " ++ show idx)
        else Right ()
      if null (irOccName record)
        then Left ("LegacyHi: empty occurrence name at sorted index " ++ show idx)
        else Right ()
      case irFixity record of
        NoFixity -> Right ()
        FixitySpec _ prec
          | prec < 0 || prec > 9 ->
              Left ("LegacyHi: fixity precedence out of range at sorted index " ++ show idx ++ " (expected 0..9, got " ++ show prec ++ ")")
          | otherwise -> Right ()
      mapM_ (checkFieldSize idx) (fieldSizes record)
    fieldSizes record =
      [ ("module", B.length (utf8Bytes (irModule record)))
      , ("occurrence", B.length (utf8Bytes (irOccName record)))
      , ("namespace", B.length (utf8Bytes (irNameSpace record)))
      , ("type", B.length (utf8Bytes (irTypeRepr record)))
      , ("strictness", B.length (utf8Bytes (irStrictness record)))
      , ("demand", B.length (utf8Bytes (irDemand record)))
      , ("roles", length (irRoles record))
      , ("H_sig", B.length (irHSig record))
      , ("H_sem", B.length (irHSem record))
      ]
    checkFieldSize idx (name, size)
      | size > legacyHiMaxFieldBytes =
          Left ("LegacyHi: " ++ name ++ " field exceeds bounded table length at sorted index " ++ show idx)
      | otherwise = Right ()

-- | Checked projection: 'validateIfaceRecords' first, then the exact
-- bytes of 'projectLegacyHi' (identical bytes for valid input, so
-- checked and legacy consumers can never drift apart).
--
-- See Note [Hi epoch checked projection].
projectLegacyHiChecked :: [IfaceRecord] -> Either String B.ByteString
projectLegacyHiChecked records = do
  validateIfaceRecords records
  Right (projectLegacyHi records)

-- | Decode and then validate the recovered records, refusing wire
-- blobs the plain decoder accepts but the checked projector would
-- never emit (duplicate record keys, out-of-range precedences are
-- already refused by the codec). Total on every input.
--
-- See Note [Hi epoch checked projection].
decodeLegacyHiChecked :: B.ByteString -> Either String LegacyHiBlob
decodeLegacyHiChecked input = do
  blob <- decodeLegacyHi input
  validateIfaceRecords (blobRecords blob)
  Right blob

-- | The framed per-record digests ('hiDigestBytes') in canonical
-- sorted order: the exact input list 'UnifiedReuse.hiEpochFingerprint'
-- \/ @checkHiEpoch@ expect for an epoch \/ stale-digest check over
-- this record set. Pure and total; duplicate records keep duplicate
-- digests here (the epoch fold deduplicates set-wise).
recordsEpochDigests :: [IfaceRecord] -> [B.ByteString]
recordsEpochDigests records = map hiDigestBytes (sort records)

{-
Note [Hi epoch checked projection]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The total 'projectLegacyHi' encoder cannot refuse anything: its
'putFixity' saturates precedences into @0..9@ and it happily encodes
duplicate export keys, so a record whose fixity drifted from 9 to 99,
or a second conflicting record for the same occurrence, projects to
bytes downstream resume checks may treat as fresh. The checked path
is therefore the epoch-caching contract: 'validateIfaceRecords'
refuses saturation-masked precedences, empty names, oversized fields,
and duplicate @(module, occurrence, namespace)@ keys before any byte
is emitted, while 'projectLegacyHiChecked' returns byte-identical
output to 'projectLegacyHi' for valid sets. 'decodeLegacyHiChecked'
applies the same validation after decoding, so a hand-forged blob
with a valid checksum but duplicate keys fails closed at the reader
too. Callers caching by epoch feed 'recordsEpochDigests' to
'UnifiedReuse.checkHiEpoch', which additionally requires the
cached epoch tag to be a well-formed 32-byte fingerprint matching
the current set exactly.
-}

-- | Decode projected bytes back, failing closed on any corruption.
decodeLegacyHi :: B.ByteString -> Either String LegacyHiBlob
decodeLegacyHi input = do
  -- Versioned header: magic (digit encodes the version, mirroring
  -- GHCPKGC1) + u16 version + u32 count + u32 checksum is the floor.
  -- See Note [LegacyHi Bounded Tables].
  if B.length input < legacyHiMagicLen + 2 + 4 + 4
    then Left "LegacyHi: truncated header (magic+version+count+checksum)"
    else Right ()
  (magic, rest0) <- takeBytes legacyHiMagicLen input
  if magic /= legacyHiMagic
    then Left "LegacyHi: bad magic (expected GHCLegHi1)"
    else do
      (version, rest1) <- takeU16 rest0
      if version /= legacyHiVersion
        then Left "LegacyHi: unsupported version (expected 1)"
        else do
          (count, rest2) <- takeU32 rest1
          -- Bounded table length, refused at the header before any
          -- record loop: see Note [LegacyHi Bounded Tables].
          if fromIntegral count > legacyHiMaxRecords
            then Left "LegacyHi: record count exceeds bounded table length (max records)"
            else if fromIntegral count * legacyHiMinRecordBytes > B.length rest2
              then Left "LegacyHi: record count exceeds bounded table length (count*min-record > remaining bytes)"
              else Right ()
          (records, rest3) <- takeRecords (fromIntegral count) rest2
          (checksum, rest4) <- takeU32 rest3
          if not (B.null rest4)
            then Left "LegacyHi: trailing bytes after checksum"
            else do
              let framed = B.take (B.length input - legacyHiMagicLen - 4) (B.drop legacyHiMagicLen input)
              if checksum /= fnv1a32 framed
                then Left "LegacyHi: checksum mismatch (tampered blob)"
                else Right (LegacyHiBlob { blobVersion = fromIntegral version, blobRecords = records })

-- | Framed fingerprint input for one record: its @H_sig@ and @H_sem@
-- digests, each behind its own u32 length prefix (the wire 'putBytes'
-- framing), so the digest boundary is unambiguous -- @(sig="ab",
-- sem="c")@ and @(sig="a", sem="bc")@ frame differently and can never
-- collide downstream. Total on every digest length (empty digests
-- frame as zero-length fields); see Note [Hi digest framing].
hiDigestBytes :: IfaceRecord -> B.ByteString
hiDigestBytes record =
  BL.toStrict (BB.toLazyByteString (putBytes (irHSig record) <> putBytes (irHSem record)))

{-
Note [Hi digest framing]
~~~~~~~~~~~~~~~~~~~~~~~~
'hiDigestBytes' is the single byte string a record contributes to any
upstream fingerprint ('RealGhcHi.recordFingerprint' feeds it to GHC's
own 'GHC.Utils.Fingerprint.fingerprintByteString'). Length framing --
not bare concatenation -- is what makes the projection injective over
the @(H_sig, H_sem)@ pair: with bare concatenation the two digest
splits above would hash identically and a signature/semantics swap
across the boundary would be invisible to recompilation checks.
-}

-- ------------------------------------------------------------ record codec

-- | Fixed field order: module, occurrence, namespace, type, roles,
-- strictness, demand, fixity, H_sig, H_sem.
encodeRecord :: IfaceRecord -> BB.Builder
encodeRecord record =
  putText (irModule record)
    <> putText (irOccName record)
    <> putText (irNameSpace record)
    <> putText (irTypeRepr record)
    <> putRoles (irRoles record)
    <> putText (irStrictness record)
    <> putText (irDemand record)
    <> putFixity (irFixity record)
    <> putBytes (irHSig record)
    <> putBytes (irHSem record)

-- | Decode one record in 'encodeRecord' field order.
takeRecord :: B.ByteString -> Either String (IfaceRecord, B.ByteString)
takeRecord input = do
  (modName, r1) <- takeText input
  (occ, r2) <- takeText r1
  (ns, r3) <- takeText r2
  (typeRepr, r4) <- takeText r3
  (roles, r5) <- takeRoles r4
  (strictness, r6) <- takeText r5
  (demand, r7) <- takeText r6
  (fixity, r8) <- takeFixity r7
  (hSig, r9) <- takeField r8
  (hSem, r10) <- takeField r9
  Right
    ( IfaceRecord
        { irModule = modName
        , irOccName = occ
        , irNameSpace = ns
        , irTypeRepr = typeRepr
        , irRoles = roles
        , irStrictness = strictness
        , irDemand = demand
        , irFixity = fixity
        , irHSig = hSig
        , irHSem = hSem
        }
    , r10
    )

-- | Decode exactly @n@ records.
--
-- Tail-recursive accumulator loop: constant stack for large blobs (the
-- old version held one frame per record) with a single 'reverse' at
-- the end. Failure and truncation behavior are unchanged.
takeRecords :: Int -> B.ByteString -> Either String ([IfaceRecord], B.ByteString)
takeRecords count input
  | count < 0 = Left "LegacyHi: negative record count"
  | otherwise = go count input []
  where
    go 0 rest acc = Right (reverse acc, rest)
    go k rest acc = do
      (record, rest2) <- takeRecord rest
      go (k - 1) rest2 (record : acc)

-- ------------------------------------------------------------ field codecs

-- | Roles as @N@\/@R@\/@P@ bytes.
putRoles :: [Role] -> BB.Builder
putRoles roles = putBytes (B.pack (map roleByte roles))
  where
    roleByte :: Role -> Word8
    roleByte RoleNominal = 0x4E
    roleByte RoleRepresentational = 0x52
    roleByte RolePhantom = 0x50

-- | Parse @N@\/@R@\/@P@ bytes back, refusing unknown role tags.
takeRoles :: B.ByteString -> Either String ([Role], B.ByteString)
takeRoles input = do
  (bytes, rest) <- takeField input
  roles <- mapM roleOf (B.unpack bytes)
  Right (roles, rest)
  where
    roleOf :: Word8 -> Either String Role
    roleOf byte = case byte of
      0x4E -> Right RoleNominal
      0x52 -> Right RoleRepresentational
      0x50 -> Right RolePhantom
      _ -> Left "LegacyHi: unknown role tag"

-- | Fixity as @(assoc, precedence)@ bytes; @0x00@ assoc means absent.
--
-- See Note [Fixity precedence bounds].
putFixity :: FixitySpec -> BB.Builder
putFixity NoFixity = BB.word8 0x00 <> BB.word8 0x00
putFixity (FixitySpec assoc prec) =
  BB.word8 (assocByte assoc) <> BB.word8 (fromIntegral (clampPrec prec))
  where
    assocByte :: Assoc -> Word8
    assocByte AssocLeft = 0x4C
    assocByte AssocRight = 0x52
    assocByte AssocNone = 0x4E
    -- | The wire format carries one precedence byte, but only @0..9@ is
    -- meaningful (matching GHC's own 'maxPrecedence'). Out-of-range inputs
    -- saturate instead of wrapping modulo 256; producers must still validate
    -- (see 'RealGhcHi.projectToGhcModIface', which refuses them loudly).
    clampPrec :: Int -> Int
    clampPrec p
      | p < 0 = 0
      | p > 9 = 9
      | otherwise = p

-- | Parse a fixity pair back, refusing unknown associativity tags,
-- out-of-range precedences, and a nonzero precedence byte on 'NoFixity'.
--
-- See Note [Fixity precedence bounds].
takeFixity :: B.ByteString -> Either String (FixitySpec, B.ByteString)
takeFixity input = do
  (assocByte, r1) <- takeByte input
  (precByte, r2) <- takeByte r1
  fixity <- case assocByte of
    0x00
      | precByte == 0 -> Right NoFixity
      | otherwise -> Left "LegacyHi: nonzero precedence with absent fixity"
    0x4C -> boundedFixity AssocLeft precByte
    0x52 -> boundedFixity AssocRight precByte
    0x4E -> boundedFixity AssocNone precByte
    _ -> Left "LegacyHi: unknown fixity associativity"
  Right (fixity, r2)
  where
    boundedFixity :: Assoc -> Word8 -> Either String FixitySpec
    boundedFixity assoc precByte
      | precByte <= 9 = Right (FixitySpec assoc (fromIntegral precByte))
      | otherwise = Left "LegacyHi: fixity precedence out of range (expected 0..9)"

{-
Note [Fixity precedence bounds]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC accepts precedences @0..9@ ('GHC.Types.Fixity.maxPrecedence' is 9).
'putFixity' saturates out-of-range inputs into @0..9@ so encoding is total
and can never wrap modulo 256; 'takeFixity' refuses any precedence byte
above 9 and any nonzero precedence paired with the absent-fixity tag, so
corrupt inputs fail closed. Producers that can report errors (notably
'RealGhcHi.projectToGhcModIface', which maps these specs onto real GHC
'Fixity' values) must refuse out-of-range precedences loudly instead of
relying on saturation.
-}

-- ------------------------------------------------------------ primitives

-- | Length-prefixed UTF-8 text field.
putText :: String -> BB.Builder
putText text = putBytes (utf8Bytes text)

-- | Decode a length-prefixed UTF-8 text field.
takeText :: B.ByteString -> Either String (String, B.ByteString)
takeText input = do
  (bytes, rest) <- takeField input
  case utf8Decode bytes of
    Just text -> Right (text, rest)
    Nothing -> Left "LegacyHi: field is not valid UTF-8"

-- | Length-prefixed byte field.
putBytes :: B.ByteString -> BB.Builder
putBytes bytes = putU32 (fromIntegral (B.length bytes)) <> BB.byteString bytes

-- | Decode a length-prefixed byte field, refusing truncation and
-- lengths above 'legacyHiMaxFieldBytes' (bounded at the prefix,
-- before any bytes are sliced). See Note [LegacyHi Bounded Tables].
takeField :: B.ByteString -> Either String (B.ByteString, B.ByteString)
takeField input = do
  (len, rest) <- takeU32 input
  if len > fromIntegral legacyHiMaxFieldBytes
    then Left "LegacyHi: field length exceeds bounded table length (max field bytes)"
    else takeBytes (fromIntegral len) rest

-- | Little-endian 16-bit prefix (shifts, never @div@).
putU16 :: Word16 -> BB.Builder
putU16 word =
  BB.word8 (fromIntegral word)
    <> BB.word8 (fromIntegral (word `shiftR` 8))

-- | Take a little-endian 16-bit prefix, refusing truncation.
takeU16 :: B.ByteString -> Either String (Word16, B.ByteString)
takeU16 input
  | B.length input < 2 = Left "LegacyHi: truncated u16 prefix"
  | otherwise =
      let lo = fromIntegral (B.index input 0) :: Word16
          hi = fromIntegral (B.index input 1) :: Word16
       in Right (lo .|. (hi `shiftL` 8), B.drop 2 input)

-- | Little-endian 32-bit prefix (shifts, never @div@).
putU32 :: Word32 -> BB.Builder
putU32 word =
  BB.word8 (fromIntegral (word .&. 0xFF))
    <> BB.word8 (fromIntegral ((word `shiftR` 8) .&. 0xFF))
    <> BB.word8 (fromIntegral ((word `shiftR` 16) .&. 0xFF))
    <> BB.word8 (fromIntegral ((word `shiftR` 24) .&. 0xFF))

-- | Take a little-endian 32-bit prefix, refusing truncation.
takeU32 :: B.ByteString -> Either String (Word32, B.ByteString)
takeU32 input
  | B.length input < 4 = Left "LegacyHi: truncated u32 prefix"
  | otherwise =
      let b0 = fromIntegral (B.index input 0) :: Word32
          b1 = fromIntegral (B.index input 1) :: Word32
          b2 = fromIntegral (B.index input 2) :: Word32
          b3 = fromIntegral (B.index input 3) :: Word32
       in Right (b0 .|. (b1 `shiftL` 8) .|. (b2 `shiftL` 16) .|. (b3 `shiftL` 24), B.drop 4 input)

-- | Take one byte, refusing truncation.
takeByte :: B.ByteString -> Either String (Word8, B.ByteString)
takeByte input = case B.uncons input of
  Nothing -> Left "LegacyHi: truncated byte"
  Just (byte, rest) -> Right (byte, rest)

-- | Take @n@ bytes, refusing truncation.
takeBytes :: Int -> B.ByteString -> Either String (B.ByteString, B.ByteString)
takeBytes count input
  | B.length input < count =
      Left
        ( "LegacyHi: truncated field (need "
            ++ show count
            ++ " bytes, have "
            ++ show (B.length input)
            ++ ")"
        )
  | otherwise = Right (B.take count input, B.drop count input)

-- | FNV-1a 32-bit checksum (integrity tag only, not a security claim).
--
-- Totality (INV-QUAL-004): explicit strict tail recursion over the
-- byte indices (identical checksum to the retired strict library
-- fold on every input).
fnv1a32 :: B.ByteString -> Word32
fnv1a32 bs = goB3 2166136261 0
  where
    len = B.length bs
    goB3 :: Word32 -> Int -> Word32
    goB3 hash i
      | i >= len = hash
      | otherwise =
          let hash' = step hash (B.index bs i)
           in hash' `seq` goB3 hash' (i + 1)
    step :: Word32 -> Word8 -> Word32
    step hash byte = (hash `xor` fromIntegral byte) * 16777619

-- | UTF-8 encoding of a 'String' (ASCII fast path; surrogate-free).
--
-- Strict single-pass 'BB.Builder' fold: no intermediate @[Word8]@
-- list per character, shifts instead of @div@\/@mod@ (identical bytes).
utf8Bytes :: String -> B.ByteString
utf8Bytes = BL.toStrict . BB.toLazyByteString . go mempty
  where
    -- Total: explicit strict recursion replacing the former
    -- 'Data.List.foldl'' site (identical bytes).
    go acc [] = acc
    go acc (c : cs) =
      let acc' = acc <> encodeChar c in acc' `seq` go acc' cs
    encodeChar :: Char -> BB.Builder
    encodeChar c =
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

-- | Strict UTF-8 decode; 'Nothing' on any invalid input.
--
-- See Note [Strict UTF-8 decoding].
utf8Decode :: B.ByteString -> Maybe String
utf8Decode bytes = decode (B.unpack bytes)
  where
    decode :: [Word8] -> Maybe String
    decode [] = Just []
    decode (b : rest)
      | b < 0x80 = fmap (toEnum (fromIntegral b) :) (decode rest)
      | b >= 0xC2 && b < 0xE0 = case rest of
          (c1 : rest1)
            | isCont c1 ->
                let o = (fromIntegral b - 0xC0) * 64 + (fromIntegral c1 - 0x80)
                 in emitChar 0x80 0x7FF o rest1
            | otherwise -> Nothing
          _ -> Nothing
      | b >= 0xE0 && b < 0xF0 = case rest of
          (c1 : c2 : rest2)
            | isCont c1 && isCont c2 ->
                let o =
                      (fromIntegral b - 0xE0) * 4096
                        + (fromIntegral c1 - 0x80) * 64
                        + (fromIntegral c2 - 0x80)
                 in emitChar 0x800 0xFFFF o rest2
            | otherwise -> Nothing
          _ -> Nothing
      | b >= 0xF0 && b < 0xF5 = case rest of
          (c1 : c2 : c3 : rest3)
            | isCont c1 && isCont c2 && isCont c3 ->
                let o =
                      (fromIntegral b - 0xF0) * 262144
                        + (fromIntegral c1 - 0x80) * 4096
                        + (fromIntegral c2 - 0x80) * 64
                        + (fromIntegral c3 - 0x80)
                 in emitChar 0x10000 0x10FFFF o rest3
            | otherwise -> Nothing
          _ -> Nothing
      | otherwise = Nothing
    isCont :: Word8 -> Bool
    isCont c = c >= 0x80 && c < 0xC0
    -- | Emit a decoded code point only when it lies inside the range that
    -- requires its sequence length (rejecting overlongs), is a Unicode
    -- scalar value (rejecting UTF-16 surrogates), and fits in 'Char'
    -- (rejecting out-of-range values before 'toEnum', which must never see
    -- them). See Note [Strict UTF-8 decoding].
    emitChar :: Int -> Int -> Int -> [Word8] -> Maybe String
    emitChar lo hi o rest
      | o < lo = Nothing
      | o > hi = Nothing
      | o >= 0xD800 && o <= 0xDFFF = Nothing
      | otherwise = fmap (toEnum o :) (decode rest)

{-
Note [Strict UTF-8 decoding]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'utf8Decode' must be total over arbitrary bytes: it returns 'Nothing' for
every invalid sequence and never throws ('Prelude.chr: bad argument' from an
unchecked 'toEnum'/'chr' call was a corrupt-input crash). Concretely:
overlong leaders @0xC0..0xC1@ are excluded by requiring @b >= 0xC2@;
overlong payloads are excluded by requiring the decoded value to reach the
floor value for its sequence length (@0x80@, @0x800@, @0x10000@); UTF-16
surrogates @0xD800..0xDFFF@ are refused explicitly; and values above
@0x10FFFF@ (notably @0xF4 0x90 0x80 0x80@, which decodes to @0x110000@) are
refused before 'toEnum' ever runs.
-}
