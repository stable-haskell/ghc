-- SPDX-License-Identifier: Apache-2.0
-- | Layered, self-describing 'ArtifactABI' stamps for every build product.
--
-- The legacy build stamps @.hi@, @.o@, @.jar@ and package DBs with the
-- monolithic @ghc@ executable hash, so touching any line in @compiler/@
-- (an error message, a CLI flag, an unrelated backend) forces all 207
-- @boot-archive@ modules and stage-2 to recompile. This module replaces
-- that conflation with an explicit content hash over exactly the
-- 'INV-COMP-003' dimensions plus the four ABI layers from @TODO.md@:
--
--   * 'abiWireSchemaHash': serialized IR wire schema version and tag table
--     (@jstg-2.2@/@2.3@, @bmstg-3.0@, @.bcore@, @wired-image-v2@).
--   * 'abiCallingAndClosureHash': closure/info-table layout, constructor
--     tag and unarise rules, register/stack-frame calling conventions.
--   * 'abiRtsAndPrimopHash': RTS entry descriptors, primop signatures and
--     exception/masking/MVar/STM ABI contracts.
--   * 'abiExportedInterfaceHash': module/SCC exported symbol signatures,
--     constructor tags and reps, unfolding 'H_sem' \/ 'H_mstg' digests.
--
-- 'BackendPassEpoch' is deliberately NOT an ABI layer: an ABI-preserving
-- optimization tweak changes the epoch digest without invalidating
-- 'ArtifactABI'-compatible artifacts.
--
-- All hashing goes through 'MstgCasHasher.sha256' (OS crypto); no
-- hand-written cryptography anywhere in this package.
module ArtifactAbi
  ( TargetBackend (..)
  , MachineWordBits (..)
  , PlatformPurity (..)
  , TargetProfileId (..)
  , ArtifactABI (..)
  , BackendPassEpoch (..)
  , AbiMismatch (..)
  , backendName
    -- * Layer hashing (all via 'MstgCasHasher.sha256')
  , hashBytes
  , hashText
  , wireSchemaHash
  , callingClosureHash
  , rtsPrimopHash
  , exportedInterfaceHash
  , epochZero
  , epochOf
  , validSha256Digest
  , sameTarget
  , sameAbiLayers
    -- * Cryptographic epoch (INV-COMP-008)
  , validateArtifactAbi
  , sameEpoch
  , cryptographicEpoch
  , checkEpochCompatible
    -- * Deterministic binary envelope
  , abiMagic
  , encodeAbiHeader
  , decodeAbiHeader
  , wrapArtifactWithAbi
  , unwrapArtifactWithAbi
  , unwrapAndCheck
  , unwrapAndCheckEpoch
    -- * Canonical JSON
  , artifactAbiToJson
  , artifactAbiFromJson
    -- * Link compatibility
  , checkLinkCompatible
  , checkModuleLinkCompatible
    -- * Encoding helpers (also used by sibling modules)
  , toHex
  , fromHex
  , utf8Bytes
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftR)
import Data.Char (ord)
import Data.Word (Word32, Word8)
import qualified MstgCasHasher as Cas
import MstgTotal (hexDigitChar)

-- ------------------------------------------------------------ target profile

-- | Codegen backend lane. Mirrors the 'INV-COMP-003' target dimension.
data TargetBackend
  = TargetJvm25
  | TargetClr10
  | TargetLlvmBc
  | TargetNativeArm64
  | TargetNativeX86_64
  | TargetNativeArm32
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Machine word width of the target (part of 'INV-COMP-003').
data MachineWordBits = Bits64 | Bits32 deriving (Eq, Ord, Show)

-- | Whether the target profile permits native FFI calls.
data PlatformPurity = ProfilePure | ProfileNativeFFI deriving (Eq, Ord, Show)

-- | Full 'INV-COMP-003' target identity carried by every stamp.
data TargetProfileId = TargetProfileId
  { tpGhcSource :: String
  , tpBackend :: TargetBackend
  , tpBits :: MachineWordBits
  , tpPurity :: PlatformPurity
  } deriving (Eq, Ord, Show)

-- | Non-ABI optimization pass digest. Bumping the epoch (e.g. tweaking an
-- optimization heuristic without changing calling conventions or the wire
-- schema) never invalidates 'ArtifactABI'-compatible artifacts.
newtype BackendPassEpoch = BackendPassEpoch
  { unBackendEpoch :: B.ByteString
  } deriving (Eq, Ord, Show)

-- | The four independently content-hashed ABI layers plus target and epoch.
data ArtifactABI = ArtifactABI
  { abiTarget :: TargetProfileId
  , abiWireSchemaHash :: B.ByteString
  , abiCallingAndClosureHash :: B.ByteString
  , abiRtsAndPrimopHash :: B.ByteString
  , abiExportedInterfaceHash :: B.ByteString
  , abiBackendEpoch :: BackendPassEpoch
  } deriving (Eq, Show)

-- | A refused link: which layer (or field) mismatched, and how.
data AbiMismatch = AbiMismatch
  { mismatchLayer :: String
  , mismatchDetail :: String
  } deriving (Eq, Show)

-- ------------------------------------------------------------ hashing

-- | Plain SHA-256 of raw bytes (OS crypto via 'MstgCasHasher.sha256').
hashBytes :: B.ByteString -> B.ByteString
hashBytes = Cas.sha256

-- | Plain SHA-256 of the UTF-8 encoding of a 'String'.
hashText :: String -> B.ByteString
hashText = Cas.sha256 . utf8Bytes

-- | Domain-separated hash over length-prefixed parts. The tag and every
-- part are length-prefixed so no two distinct @(tag, parts)@ inputs share
-- an encoding.
domainHash :: String -> [B.ByteString] -> B.ByteString
domainHash tag parts = Cas.sha256 (BL.toStrict (BB.toLazyByteString body))
  where
    tagBytes = utf8Bytes tag
    body =
      putU32 (fromIntegral (B.length tagBytes))
        <> BB.byteString tagBytes
        <> putU32 (fromIntegral (length parts))
        <> mconcat
          [ putU32 (fromIntegral (B.length part)) <> BB.byteString part
          | part <- parts
          ]

-- | Hash of one wire-schema descriptor (e.g. @"jstg-2.2"@, @"bmstg-3.0"@,
-- @".bcore"@, @"wired-image-v2"@).
wireSchemaHash :: String -> B.ByteString
wireSchemaHash schema = domainHash "ABI-WIRE-SCHEMA-v1" [utf8Bytes schema]

-- | Hash of the calling-convention \/ closure-layout descriptor lines.
callingClosureHash :: [String] -> B.ByteString
callingClosureHash descriptors =
  domainHash "ABI-CALLING-CLOSURE-v1" (map utf8Bytes descriptors)

-- | Hash of the RTS-entry \/ primop-signature descriptor lines.
rtsPrimopHash :: [String] -> B.ByteString
rtsPrimopHash descriptors =
  domainHash "ABI-RTS-PRIMOP-v1" (map utf8Bytes descriptors)

-- | Hash of the exported-interface descriptor lines (symbol signatures,
-- constructor tags and reps, unfolding 'H_sem' \/ 'H_mstg' digests).
exportedInterfaceHash :: [String] -> B.ByteString
exportedInterfaceHash descriptors =
  domainHash "ABI-EXPORTED-INTERFACE-v1" (map utf8Bytes descriptors)

-- | The zero optimization epoch.
epochZero :: BackendPassEpoch
epochZero = epochOf "epoch-zero"

-- | Epoch digest for a named optimization-pass configuration.
epochOf :: String -> BackendPassEpoch
epochOf label = BackendPassEpoch (domainHash "ABI-BACKEND-EPOCH-v1" [utf8Bytes label])

-- | A well-formed SHA256 fingerprint digest is a /bound/ digest:
-- exactly 32 bytes and not the all-zero sentinel. Empty, truncated,
-- oversized, or all-zero digests are missing fingerprints, never
-- matches (INV-COMP-008): two empty (or zero-stamped) stamps must not
-- compare equal. Mirrors 'PkgCasFormat.isBoundEpochDigest' so the ABI
-- and PKG-CAS epoch gates cannot drift apart on the sentinel.
validSha256Digest :: B.ByteString -> Bool
validSha256Digest digest = B.length digest == 32 && B.any (/= 0) digest

-- | Target identity equality (GHC source profile, backend, bits, purity).
sameTarget :: TargetProfileId -> TargetProfileId -> Bool
sameTarget = (==)

-- | The three global ABI layers agree (wire schema, calling\/closure,
-- RTS\/primop) AND every compared digest on both sides is a well-formed
-- 32-byte SHA256 fingerprint: equal malformed digests are missing
-- fingerprints, not matches. The per-module exported-interface layer is
-- compared separately by the reuse planner over reverse-dependency cones.
sameAbiLayers :: ArtifactABI -> ArtifactABI -> Bool
sameAbiLayers expected actual =
  globalLayersWellFormed expected
    && globalLayersWellFormed actual
    && abiWireSchemaHash expected == abiWireSchemaHash actual
    && abiCallingAndClosureHash expected == abiCallingAndClosureHash actual
    && abiRtsAndPrimopHash expected == abiRtsAndPrimopHash actual

-- | Every digest carried by one stamp is a well-formed 32-byte SHA256
-- fingerprint: the three global layers, the exported-interface layer,
-- and the backend epoch. Any other length is a missing fingerprint
-- (INV-COMP-008), never a match.
validateArtifactAbi :: ArtifactABI -> Either AbiMismatch ()
validateArtifactAbi abi
  | not (validSha256Digest (abiWireSchemaHash abi)) =
      Left (malformedMismatch "wireSchemaHash" "wire schema hash")
  | not (validSha256Digest (abiCallingAndClosureHash abi)) =
      Left (malformedMismatch "callingAndClosureHash" "calling/closure hash")
  | not (validSha256Digest (abiRtsAndPrimopHash abi)) =
      Left (malformedMismatch "rtsAndPrimopHash" "RTS/primop hash")
  | not (validSha256Digest (abiExportedInterfaceHash abi)) =
      Left (malformedMismatch "exportedInterfaceHash" "exported interface hash")
  | not (validSha256Digest (unBackendEpoch (abiBackendEpoch abi))) =
      Left (malformedMismatch "backendEpoch" "backend epoch")
  | otherwise = Right ()

-- | Fail-closed epoch equality: both digests must be well-formed
-- 32-byte SHA256 fingerprints and byte-identical. Two equal malformed
-- epochs are missing fingerprints, not a match (INV-COMP-008).
sameEpoch :: BackendPassEpoch -> BackendPassEpoch -> Bool
sameEpoch expected actual =
  validSha256Digest (unBackendEpoch expected)
    && validSha256Digest (unBackendEpoch actual)
    && expected == actual

-- | Cryptographic epoch digest over the four INV-COMP-008 fingerprint
-- components (compiler, RTS, codegen, CAS schema), each itself a
-- 32-byte SHA256 fingerprint. Any malformed component refuses: an
-- underspecified component must never mint a reusable epoch. The
-- domain-separated, length-framed hash binds component order, so any
-- single-component drift deterministically changes the epoch and
-- stale artifacts miss.
cryptographicEpoch ::
  B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString ->
  Either AbiMismatch BackendPassEpoch
cryptographicEpoch compiler rts codegen casSchema
  | not (validSha256Digest compiler) =
      Left (malformedMismatch "compilerFingerprint" "compiler fingerprint")
  | not (validSha256Digest rts) =
      Left (malformedMismatch "rtsFingerprint" "RTS fingerprint")
  | not (validSha256Digest codegen) =
      Left (malformedMismatch "codegenFingerprint" "codegen fingerprint")
  | not (validSha256Digest casSchema) =
      Left (malformedMismatch "casSchemaFingerprint" "CAS-schema fingerprint")
  | otherwise =
      Right
        (BackendPassEpoch
           (domainHash "ABI-CRYPTO-EPOCH-v1" [compiler, rts, codegen, casSchema]))

-- | Epoch compatibility gate: both epochs must be well-formed and
-- identical, else a named refusal. Unlike 'checkLinkCompatible',
-- which intentionally ignores the epoch for ABI-preserving pass
-- tweaks, this gate is the INV-COMP-008 check that artifacts minted
-- under a prior compiler\/RTS\/codegen\/CAS epoch are stale.
checkEpochCompatible :: ArtifactABI -> ArtifactABI -> Either AbiMismatch ()
checkEpochCompatible expected actual
  | not (sameEpoch (abiBackendEpoch expected) (abiBackendEpoch actual)) =
      if validSha256Digest (unBackendEpoch (abiBackendEpoch expected))
          && validSha256Digest (unBackendEpoch (abiBackendEpoch actual))
        then
          Left
            ( AbiMismatch
                { mismatchLayer = "backendEpoch"
                , mismatchDetail =
                    "cryptographic epoch changed; artifacts from the prior compiler/RTS/codegen/CAS epoch are stale (INV-COMP-008)"
                }
            )
        else Left (malformedMismatch "backendEpoch" "backend epoch")
  | otherwise = Right ()

-- | All three global layer digests of one stamp are well-formed SHA256
-- fingerprints (exactly 32 bytes each).
globalLayersWellFormed :: ArtifactABI -> Bool
globalLayersWellFormed abi =
  validSha256Digest (abiWireSchemaHash abi)
    && validSha256Digest (abiCallingAndClosureHash abi)
    && validSha256Digest (abiRtsAndPrimopHash abi)

-- ------------------------------------------------------------ binary envelope

-- | Eight-byte envelope header: @GABI@ magic plus version @1@.
abiMagic :: B.ByteString
abiMagic = B.pack [0x47, 0x41, 0x42, 0x49, 0x00, 0x00, 0x00, 0x01]

-- | Backend lane tag used in the binary header.
backendTag :: TargetBackend -> Word8
backendTag TargetJvm25 = 0
backendTag TargetClr10 = 1
backendTag TargetLlvmBc = 2
backendTag TargetNativeArm64 = 3
backendTag TargetNativeX86_64 = 4
backendTag TargetNativeArm32 = 5

-- | Parse a backend lane tag, refusing unknown lanes loudly.
backendFromTag :: Word8 -> Either String TargetBackend
backendFromTag 0 = Right TargetJvm25
backendFromTag 1 = Right TargetClr10
backendFromTag 2 = Right TargetLlvmBc
backendFromTag 3 = Right TargetNativeArm64
backendFromTag 4 = Right TargetNativeX86_64
backendFromTag 5 = Right TargetNativeArm32
backendFromTag tag = Left ("ArtifactABI: unknown backend tag " ++ show tag)

-- | Canonical backend lane name used in JSON.
backendName :: TargetBackend -> String
backendName TargetJvm25 = "jvm25"
backendName TargetClr10 = "clr10"
backendName TargetLlvmBc = "llvmbc"
backendName TargetNativeArm64 = "native-arm64"
backendName TargetNativeX86_64 = "native-x86_64"
backendName TargetNativeArm32 = "native-arm32"

-- | Parse a canonical backend lane name.
backendFromName :: String -> Either String TargetBackend
backendFromName name = case name of
  "jvm25" -> Right TargetJvm25
  "clr10" -> Right TargetClr10
  "llvmbc" -> Right TargetLlvmBc
  "native-arm64" -> Right TargetNativeArm64
  "native-x86_64" -> Right TargetNativeX86_64
  "native-arm32" -> Right TargetNativeArm32
  _ -> Left ("ArtifactABI: unknown backend name " ++ show name)

-- | Machine word-width tag used in the binary header.
bitsTag :: MachineWordBits -> Word8
bitsTag Bits64 = 64
bitsTag Bits32 = 32

-- | Parse a machine word-width tag.
bitsFromTag :: Word8 -> Either String MachineWordBits
bitsFromTag 64 = Right Bits64
bitsFromTag 32 = Right Bits32
bitsFromTag tag = Left ("ArtifactABI: unknown word-bits tag " ++ show tag)

-- | Platform purity tag used in the binary header.
purityTag :: PlatformPurity -> Word8
purityTag ProfilePure = 0
purityTag ProfileNativeFFI = 1

-- | Parse a platform purity tag.
purityFromTag :: Word8 -> Either String PlatformPurity
purityFromTag 0 = Right ProfilePure
purityFromTag 1 = Right ProfileNativeFFI
purityFromTag tag = Left ("ArtifactABI: unknown purity tag " ++ show tag)

-- | A layer hash must be exactly one bound SHA-256 digest: 32 bytes
-- and not the all-zero unbound sentinel (INV-COMP-008). A zero field
-- in a hand-crafted header is corrupt key material, not a stamp.
expectHash32 :: String -> B.ByteString -> Either String B.ByteString
expectHash32 layer digest
  | validSha256Digest digest = Right digest
  | otherwise =
      Left
        ( "ArtifactABI: layer "
            ++ layer
            ++ " is "
            ++ show (B.length digest)
            ++ " bytes, expected one bound 32-byte SHA-256 digest (non-zero)"
        )

-- | Deterministic binary header for an 'ArtifactABI':
--
-- @
-- magic(8) <> u32(ghcLen) <> ghc <> backend(1) <> bits(1) <> purity(1)
--   <> wire(32) <> calling(32) <> rts(32) <> interface(32) <> epoch(32)
-- @
encodeAbiHeader :: ArtifactABI -> B.ByteString
encodeAbiHeader abi = BL.toStrict (BB.toLazyByteString body)
  where
    target = abiTarget abi
    ghcBytes = utf8Bytes (tpGhcSource target)
    body =
      BB.byteString abiMagic
        <> putU32 (fromIntegral (B.length ghcBytes))
        <> BB.byteString ghcBytes
        <> BB.word8 (backendTag (tpBackend target))
        <> BB.word8 (bitsTag (tpBits target))
        <> BB.word8 (purityTag (tpPurity target))
        <> BB.byteString (abiWireSchemaHash abi)
        <> BB.byteString (abiCallingAndClosureHash abi)
        <> BB.byteString (abiRtsAndPrimopHash abi)
        <> BB.byteString (abiExportedInterfaceHash abi)
        <> BB.byteString (unBackendEpoch (abiBackendEpoch abi))

-- | Decode one header, returning the stamp plus the trailing bytes.
-- Refuses wrong magic, truncated input, unknown tags and short hashes.
decodeAbiHeader :: B.ByteString -> Either String (ArtifactABI, B.ByteString)
decodeAbiHeader input = do
  (magic, rest0) <- takeBytes 8 input
  if magic /= abiMagic
    then Left "ArtifactABI: bad magic (expected GABI\\0\\0\\01)"
    else do
      (ghcLen, rest1) <- takeU32 rest0
      (ghcBytes, rest2) <- takeBytes (fromIntegral ghcLen) rest1
      (backendByte, rest3) <- takeByte rest2
      (bitsByte, rest4) <- takeByte rest3
      (purityByte, rest5) <- takeByte rest4
      backend <- backendFromTag backendByte
      bits <- bitsFromTag bitsByte
      purity <- purityFromTag purityByte
      ghcText <- case utf8Decode ghcBytes of
        Just text -> Right text
        Nothing -> Left "ArtifactABI: GHC profile is not valid UTF-8"
      (wireRaw, rest6) <- takeBytes 32 rest5
      wire <- expectHash32 "wire" wireRaw
      (callingRaw, rest7) <- takeBytes 32 rest6
      calling <- expectHash32 "calling" callingRaw
      (rtsRaw, rest8) <- takeBytes 32 rest7
      rts <- expectHash32 "rts" rtsRaw
      (interfaceRaw, rest9) <- takeBytes 32 rest8
      interface <- expectHash32 "interface" interfaceRaw
      (epochRaw, rest10) <- takeBytes 32 rest9
      epoch <- expectHash32 "epoch" epochRaw
      let target =
            TargetProfileId
              { tpGhcSource = ghcText
              , tpBackend = backend
              , tpBits = bits
              , tpPurity = purity
              }
      let abi =
            ArtifactABI
              { abiTarget = target
              , abiWireSchemaHash = wire
              , abiCallingAndClosureHash = calling
              , abiRtsAndPrimopHash = rts
              , abiExportedInterfaceHash = interface
              , abiBackendEpoch = BackendPassEpoch epoch
              }
      Right (abi, rest10)

-- | Wrap a payload with its stamp:
--
-- @
-- header <> u32(payloadLen) <> payload <> sha256(payload)
-- @
--
-- Refuses payloads that do not fit the 32-bit length prefix, and
-- stamps carrying any malformed (non-32-byte) layer, interface, or
-- epoch digest: wrapping a missing fingerprint would mint an envelope
-- whose fixed-width header fields are shifted or absent
-- (INV-COMP-008 fail-closed).
wrapArtifactWithAbi ::
  ArtifactABI -> B.ByteString -> Either String B.ByteString
wrapArtifactWithAbi abi payload
  | Left mismatch <- validateArtifactAbi abi =
      Left
        ( "ArtifactABI: refusing to wrap malformed stamp: "
            ++ mismatchLayer mismatch
            ++ ": "
            ++ mismatchDetail mismatch
        )
  | B.length payload > fromIntegral (maxBound :: Word32) =
      Left "ArtifactABI: payload exceeds 32-bit length range (refusing to wrap)"
  | otherwise =
      Right
        ( BL.toStrict
            ( BB.toLazyByteString
                ( BB.byteString (encodeAbiHeader abi)
                    <> putU32 (fromIntegral (B.length payload))
                    <> BB.byteString payload
                    <> BB.byteString (Cas.sha256 payload)
                )
            )
        )

-- | Unwrap an envelope, verifying payload SHA-256 integrity. Refuses
-- tampered, truncated, or over-long envelopes loudly: bytes after the
-- payload digest are trailing corruption, never part of the envelope
-- (INV-QUAL-003), and a zero-sentinel layer digest decoded from a
-- hand-crafted header is refused by 'expectHash32' during decode.
unwrapArtifactWithAbi ::
  B.ByteString -> Either String (ArtifactABI, B.ByteString)
unwrapArtifactWithAbi input = do
  (abi, rest0) <- decodeAbiHeader input
  (payloadLen, rest1) <- takeU32 rest0
  (payload, rest2) <- takeBytes (fromIntegral payloadLen) rest1
  (digest, rest3) <- takeBytes 32 rest2
  if not (B.null rest3)
    then Left "ArtifactABI: trailing bytes after payload digest (corrupt envelope)"
    else
      if digest /= Cas.sha256 payload
        then Left "ArtifactABI: payload SHA-256 mismatch (tampered envelope)"
        else Right (abi, payload)

-- | Unwrap and additionally require link compatibility with the expected
-- stamp ('checkLinkCompatible'). Used at link time to refuse mixing
-- artifacts across an ABI change.
unwrapAndCheck ::
  ArtifactABI -> B.ByteString -> Either String B.ByteString
unwrapAndCheck expected input = do
  (actual, payload) <- unwrapArtifactWithAbi input
  case checkLinkCompatible expected actual of
    Left mismatch ->
      Left
        ( "ArtifactABI: refusing to link: "
            ++ mismatchLayer mismatch
            ++ ": "
            ++ mismatchDetail mismatch
        )
    Right () -> Right payload

-- | Unwrap and require both link compatibility and cryptographic-epoch
-- compatibility ('checkEpochCompatible'). Used where stale-epoch
-- artifacts must never link, even when their ABI layers still match.
unwrapAndCheckEpoch ::
  ArtifactABI -> B.ByteString -> Either String B.ByteString
unwrapAndCheckEpoch expected input = do
  (actual, payload) <- unwrapArtifactWithAbi input
  case checkLinkCompatible expected actual of
    Left mismatch ->
      Left
        ( "ArtifactABI: refusing to link: "
            ++ mismatchLayer mismatch
            ++ ": "
            ++ mismatchDetail mismatch
        )
    Right () -> case checkEpochCompatible expected actual of
      Left mismatch ->
        Left
          ( "ArtifactABI: refusing to link stale epoch: "
              ++ mismatchLayer mismatch
              ++ ": "
              ++ mismatchDetail mismatch
          )
      Right () -> Right payload

-- ------------------------------------------------------------ canonical JSON

-- | Canonical JSON encoding with fixed key order (suitable for @.link.json@
-- and @.hi@ metadata inspection).
--
-- @
-- {"format":"gabi","version":1,"ghc":"...","backend":"...","bits":64,
--  "purity":"...","wire":"...","calling":"...","rts":"...",
--  "interface":"...","epoch":"..."}
-- @
artifactAbiToJson :: ArtifactABI -> String
artifactAbiToJson abi = render ""
  where
    target = abiTarget abi
    -- Right-nested 'ShowS' composition: the old left-nested '(++)'
    -- chain re-copied the growing prefix per field (quadratic in the
    -- field count); this allocates the output once with identical
    -- bytes and key order.
    render =
      showString "{\"format\":\"gabi\",\"version\":1"
      . showString ",\"ghc\":" . showString (jsonString (tpGhcSource target))
      . showString ",\"backend\":" . showString (jsonString (backendName (tpBackend target)))
      . showString ",\"bits\":" . showString (case tpBits target of Bits64 -> "64"; Bits32 -> "32")
      . showString ",\"purity\":" . showString (jsonString (case tpPurity target of ProfilePure -> "pure"; ProfileNativeFFI -> "native-ffi"))
      . showString ",\"wire\":" . showString (jsonString (toHex (abiWireSchemaHash abi)))
      . showString ",\"calling\":" . showString (jsonString (toHex (abiCallingAndClosureHash abi)))
      . showString ",\"rts\":" . showString (jsonString (toHex (abiRtsAndPrimopHash abi)))
      . showString ",\"interface\":" . showString (jsonString (toHex (abiExportedInterfaceHash abi)))
      . showString ",\"epoch\":" . showString (jsonString (toHex (unBackendEpoch (abiBackendEpoch abi))))
      . showString "}"

-- | Parse the canonical JSON encoding back. Accepts exactly the shape
-- produced by 'artifactAbiToJson' (whitespace-tolerant, fixed key set).
artifactAbiFromJson :: String -> Either String ArtifactABI
artifactAbiFromJson input = do
  fields <- parseJsonObject input
  rejectUnknownFields fields
  format <- requireField "format" fields
  version <- requireField "version" fields
  ghc <- requireField "ghc" fields
  backendText <- requireField "backend" fields
  bitsText <- requireField "bits" fields
  purityText <- requireField "purity" fields
  wireText <- requireField "wire" fields
  callingText <- requireField "calling" fields
  rtsText <- requireField "rts" fields
  interfaceText <- requireField "interface" fields
  epochText <- requireField "epoch" fields
  if format /= "\"gabi\""
    then Left "ArtifactABI JSON: bad format tag (expected \"gabi\")"
    else
      if version /= "1"
        then Left "ArtifactABI JSON: unsupported version (expected 1)"
        else do
          ghcName <- unquote ghc
          backend <- backendFromName =<< unquote backendText
          bits <- case bitsText of
            "64" -> Right Bits64
            "32" -> Right Bits32
            _ -> Left "ArtifactABI JSON: bad bits (expected 64 or 32)"
          purity <- unquote purityText >>= purityFromJsonName
          wire <- parseHexField "wire" wireText
          calling <- parseHexField "calling" callingText
          rts <- parseHexField "rts" rtsText
          interface <- parseHexField "interface" interfaceText
          epoch <- parseHexField "epoch" epochText
          Right
            ArtifactABI
              { abiTarget =
                  TargetProfileId
                    { tpGhcSource = ghcName
                    , tpBackend = backend
                    , tpBits = bits
                    , tpPurity = purity
                    }
              , abiWireSchemaHash = wire
              , abiCallingAndClosureHash = calling
              , abiRtsAndPrimopHash = rts
              , abiExportedInterfaceHash = interface
              , abiBackendEpoch = BackendPassEpoch epoch
              }
  where
    -- Exactly-once required fields over the fixed canonical key set:
    -- a duplicate field (first-wins lookup would shadow the honest
    -- value) or an unknown extra field is corrupt JSON, refused
    -- (INV-QUAL-003), never silently ignored.
    knownKeys =
      [ "format", "version", "ghc", "backend", "bits", "purity"
      , "wire", "calling", "rts", "interface", "epoch" ]
    requireField key fields = case [v | (k, v) <- fields, k == key] of
      [value] -> Right value
      [] -> Left ("ArtifactABI JSON: missing field " ++ show key)
      _ -> Left ("ArtifactABI JSON: duplicate field " ++ show key)
    rejectUnknownFields fields = case [k | (k, _) <- fields, k `notElem` knownKeys] of
      [] -> Right ()
      (k : _) -> Left ("ArtifactABI JSON: unknown field " ++ show k)
    parseHexField key text = do
      quoted <- unquote text
      case fromHex quoted of
        Right digest
          | validSha256Digest digest -> Right digest
          | otherwise ->
              Left ("ArtifactABI JSON: field " ++ show key ++ " is not one bound 32-byte SHA-256 digest (non-zero)")
        Left err -> Left ("ArtifactABI JSON: field " ++ show key ++ ": " ++ err)
    purityFromJsonName name = case name of
      "pure" -> Right ProfilePure
      "native-ffi" -> Right ProfileNativeFFI
      _ -> Left "ArtifactABI JSON: bad purity (expected pure or native-ffi)"

-- ------------------------------------------------------------ link compat

-- | Refusal payload for one malformed (non-32-byte) layer fingerprint.
-- Equal malformed digests are missing fingerprints, never a match
-- (INV-COMP-008 fail-closed discipline).
malformedMismatch :: String -> String -> AbiMismatch
malformedMismatch layer name =
  AbiMismatch
    { mismatchLayer = layer
    , mismatchDetail =
        name
          ++ " is a malformed SHA256 fingerprint (expected one bound 32-byte non-zero digest on both sides)"
    }


-- | Link compatibility: the target identity and the three global ABI
-- layers must agree, and every compared layer digest on both sides must
-- be a well-formed 32-byte SHA256 fingerprint. The optimization epoch
-- is intentionally ignored (ABI-preserving pass tweaks stay
-- link-compatible), and the per-module exported-interface layer is
-- checked per module ('checkModuleLinkCompatible').
checkLinkCompatible :: ArtifactABI -> ArtifactABI -> Either AbiMismatch ()
checkLinkCompatible expected actual
  | abiTarget expected /= abiTarget actual =
      Left
        ( AbiMismatch
            { mismatchLayer = "target"
            , mismatchDetail =
                show (abiTarget expected) ++ " /= " ++ show (abiTarget actual)
            }
        )
  | not (validSha256Digest (abiWireSchemaHash expected) && validSha256Digest (abiWireSchemaHash actual)) =
      Left (malformedMismatch "wireSchemaHash" "wire schema hash")
  | not (validSha256Digest (abiCallingAndClosureHash expected) && validSha256Digest (abiCallingAndClosureHash actual)) =
      Left (malformedMismatch "callingAndClosureHash" "calling/closure hash")
  | not (validSha256Digest (abiRtsAndPrimopHash expected) && validSha256Digest (abiRtsAndPrimopHash actual)) =
      Left (malformedMismatch "rtsAndPrimopHash" "RTS/primop hash")
  | abiWireSchemaHash expected /= abiWireSchemaHash actual =
      Left
        ( AbiMismatch
            { mismatchLayer = "wireSchemaHash"
            , mismatchDetail = "wire schema changed; regenerate codegen"
            }
        )
  | abiCallingAndClosureHash expected /= abiCallingAndClosureHash actual =
      Left
        ( AbiMismatch
            { mismatchLayer = "callingAndClosureHash"
            , mismatchDetail = "calling convention or closure layout changed"
            }
        )
  | abiRtsAndPrimopHash expected /= abiRtsAndPrimopHash actual =
      Left
        ( AbiMismatch
            { mismatchLayer = "rtsAndPrimopHash"
            , mismatchDetail = "RTS or primop ABI changed"
            }
        )
  | otherwise = Right ()

-- | Module-level link compatibility: global layers plus the exported
-- interface of the exact module being linked. The interface digests on
-- both sides must be well-formed 32-byte SHA256 fingerprints: two equal
-- malformed interface digests are missing fingerprints, not a match.
checkModuleLinkCompatible :: ArtifactABI -> ArtifactABI -> Either AbiMismatch ()
checkModuleLinkCompatible expected actual = do
  checkLinkCompatible expected actual
  if not (validSha256Digest (abiExportedInterfaceHash expected) && validSha256Digest (abiExportedInterfaceHash actual))
    then Left (malformedMismatch "exportedInterfaceHash" "exported interface hash")
    else
      if abiExportedInterfaceHash expected /= abiExportedInterfaceHash actual
        then
          Left
            ( AbiMismatch
                { mismatchLayer = "exportedInterfaceHash"
                , mismatchDetail = "exported interface of this module changed"
                }
            )
        else Right ()

-- ------------------------------------------------------------ byte helpers

-- | Big-endian 32-bit length prefix.
putU32 :: Word32 -> BB.Builder
putU32 word =
  BB.word8 (fromIntegral (word `shiftR` 24))
    <> BB.word8 (fromIntegral (word `shiftR` 16))
    <> BB.word8 (fromIntegral (word `shiftR` 8))
    <> BB.word8 (fromIntegral word)

-- | Take a big-endian 32-bit prefix, refusing truncation.
takeU32 :: B.ByteString -> Either String (Word32, B.ByteString)
takeU32 input
  | B.length input < 4 = Left "ArtifactABI: truncated u32 prefix"
  | otherwise =
      let b0 = fromIntegral (B.index input 0) :: Word32
          b1 = fromIntegral (B.index input 1) :: Word32
          b2 = fromIntegral (B.index input 2) :: Word32
          b3 = fromIntegral (B.index input 3) :: Word32
          word = b0 * 16777216 + b1 * 65536 + b2 * 256 + b3
       in Right (word, B.drop 4 input)

-- | Take one byte, refusing truncation.
takeByte :: B.ByteString -> Either String (Word8, B.ByteString)
takeByte input = case B.uncons input of
  Nothing -> Left "ArtifactABI: truncated byte"
  Just (byte, rest) -> Right (byte, rest)

-- | Take @n@ bytes, refusing truncation.
takeBytes :: Int -> B.ByteString -> Either String (B.ByteString, B.ByteString)
takeBytes count input
  | B.length input < count =
      Left
        ( "ArtifactABI: truncated field (need "
            ++ show count
            ++ " bytes, have "
            ++ show (B.length input)
            ++ ")"
        )
  | otherwise = Right (B.take count input, B.drop count input)

-- | UTF-8 encoding of a 'String' (ASCII-superset; mirrors the repository
-- convention used by the CAS hashers).
utf8Bytes :: String -> B.ByteString
utf8Bytes = B.pack . concatMap encodeChar
  where
    encodeChar c =
      let o = ord c
       in if o < 0x80
            then [fromIntegral o]
            else
              if o < 0x800
                then
                  [ fromIntegral (0xC0 .|. (o `shiftR` 6))
                  , fromIntegral (0x80 .|. (o .&. 0x3F))
                  ]
                else
                  if o < 0x10000
                    then
                      [ fromIntegral (0xE0 .|. (o `shiftR` 12))
                      , fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F))
                      , fromIntegral (0x80 .|. (o .&. 0x3F))
                      ]
                    else
                      [ fromIntegral (0xF0 .|. (o `shiftR` 18))
                      , fromIntegral (0x80 .|. ((o `shiftR` 12) .&. 0x3F))
                      , fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F))
                      , fromIntegral (0x80 .|. (o .&. 0x3F))
                      ]

-- | Strict UTF-8 decode; 'Nothing' on invalid input. Refuses
-- continuation/lead bytes outside their class, overlong encodings
-- (a value below its form's minimum), UTF-16 surrogate code points,
-- and values above U+10FFFF -- a corrupt GHC profile in a header must
-- fail closed (INV-QUAL-003), never alias a distinct honest profile
-- through an overlong spelling. All four forms 'utf8Bytes' can emit
-- (including astral U+10000..U+10FFFF) round-trip.
utf8Decode :: B.ByteString -> Maybe String
utf8Decode bytes = decode (B.unpack bytes)
  where
    decode [] = Just []
    decode (b : rest)
      | b < 0x80 = fmap (toEnum (fromIntegral b) :) (decode rest)
      | b >= 0xC0 && b < 0xE0 = case rest of
          (c1 : rest1)
            | isCont c1 ->
                let o = (fromIntegral b - 0xC0) * 64 + (fromIntegral c1 - 0x80) :: Int
                 in if o >= 0x80 then fmap (toEnum o :) (decode rest1) else Nothing
            | otherwise -> Nothing
          _ -> Nothing
      | b >= 0xE0 && b < 0xF0 = case rest of
          (c1 : c2 : rest2)
            | isCont c1 && isCont c2 ->
                let o =
                      (fromIntegral b - 0xE0) * 4096
                        + (fromIntegral c1 - 0x80) * 64
                        + (fromIntegral c2 - 0x80) :: Int
                 in if o >= 0x800 && not (o >= 0xD800 && o < 0xE000)
                      then fmap (toEnum o :) (decode rest2)
                      else Nothing
            | otherwise -> Nothing
          _ -> Nothing
      | b >= 0xF0 && b < 0xF8 = case rest of
          (c1 : c2 : c3 : rest3)
            | isCont c1 && isCont c2 && isCont c3 ->
                let o =
                      (fromIntegral b - 0xF0) * 262144
                        + (fromIntegral c1 - 0x80) * 4096
                        + (fromIntegral c2 - 0x80) * 64
                        + (fromIntegral c3 - 0x80) :: Int
                 in if o >= 0x10000 && o <= 0x10FFFF
                      then fmap (toEnum o :) (decode rest3)
                      else Nothing
            | otherwise -> Nothing
          _ -> Nothing
      | otherwise = Nothing
    isCont c = c >= 0x80 && c < 0xC0

-- | Lowercase hex rendering of a digest.
toHex :: B.ByteString -> String
toHex bytes = concatMap hexByte (B.unpack bytes)
  where
    hexByte word =
      let hi = fromIntegral (word `shiftR` 4) :: Int
          lo = fromIntegral (word .&. 0xF) :: Int
       in [hexDigit hi, hexDigit lo]
    -- See Note [Total indexing over guarded lists] in MstgTotal:
    -- the nibbles are masked to 0..15; the fallback is unreachable.
    hexDigit digit = case hexDigitChar digit of
      Just c -> c
      Nothing -> '?'

-- | Parse lowercase (or uppercase) hex back into bytes.
fromHex :: String -> Either String B.ByteString
fromHex text
  | odd (length text) = Left "odd-length hex string"
  | otherwise = fmap B.pack (parsePairs text)
  where
    parsePairs [] = Right []
    parsePairs (hi : lo : rest) = do
      high <- hexVal hi
      low <- hexVal lo
      bytes <- parsePairs rest
      Right (fromIntegral (high * 16 + low) : bytes)
    parsePairs [_] = Left "odd-length hex string"
    hexVal c
      | c >= '0' && c <= '9' = Right (ord c - ord '0')
      | c >= 'a' && c <= 'f' = Right (ord c - ord 'a' + 10)
      | c >= 'A' && c <= 'F' = Right (ord c - ord 'A' + 10)
      | otherwise = Left ("invalid hex digit " ++ show c)

-- | JSON string literal with the escapes this encoder can emit.
jsonString :: String -> String
jsonString text = '"' : concatMap escape text ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape c
      | c < ' ' = "\\u" ++ pad4 (showHex (ord c))
      | otherwise = [c]
    pad4 digits = replicate (4 - length digits) '0' ++ digits
    showHex n
      | n == 0 = "0"
      | otherwise = reverse (hexOf n)
    hexOf 0 = ""
    -- See Note [Total indexing over guarded lists] in MstgTotal:
    -- 'mod' 16 is provably 0..15; the fallback is unreachable.
    hexOf n = case hexDigitChar (n `mod` 16) of
      Just c -> c : hexOf (n `div` 16)
      Nothing -> '?' : hexOf (n `div` 16)

-- | Minimal JSON object parser for flat string\/number-valued objects.
-- Returns @(key, rawValue)@ pairs where string values keep their quotes
-- and numbers stay unquoted; 'unquote' interprets them.
parseJsonObject :: String -> Either String [(String, String)]
parseJsonObject input = do
  rest0 <- skipWs input >>= expectChar '{'
  (fields, rest) <- parseMembers rest0
  -- Trailing non-whitespace after the closing brace is corrupt input,
  -- never an ignored suffix (INV-QUAL-003).
  if all (`elem` " \t\n\r") rest
    then Right fields
    else Left "ArtifactABI JSON: trailing characters after object"
  where
    parseMembers rest = do
      chars <- skipWs rest
      case chars of
        ('}' : more) -> Right ([], more)
        _ -> do
          (key, afterKey) <- parseJsonString chars
          afterColon <- skipWs afterKey >>= expectChar ':'
          (value, afterValue) <- parseJsonValue afterColon
          afterComma <- skipWs afterValue
          case afterComma of
            (',' : more) -> do
              (fields, rest') <- parseMembers more
              Right ((key, value) : fields, rest')
            ('}' : more) -> Right ([(key, value)], more)
            _ -> Left "ArtifactABI JSON: expected , or } in object"

-- | Parse one JSON value (string or bare number), returning its raw text.
-- String values keep their JSON quoting so 'unquote' can decode them.
parseJsonValue :: String -> Either String (String, String)
parseJsonValue chars = case chars of
  ('"' : _) -> do
    (text, rest) <- parseJsonString chars
    Right (jsonString text, rest)
  (c : _)
    -- One 'span' pass: the old code ran 'takeWhile', then 'length',
    -- then 'drop' (three traversals of the raw number).
    | c == '-' || (c >= '0' && c <= '9') ->
        let (raw, rest) = span (\x -> x /= ',' && x /= '}') chars
         in Right (raw, rest)
    | otherwise -> Left "ArtifactABI JSON: expected string or number value"
  [] -> Left "ArtifactABI JSON: unexpected end of input"

-- | Parse a JSON string literal, returning the decoded text.
parseJsonString :: String -> Either String (String, String)
parseJsonString ('"' : rest) = gather rest
  where
    gather [] = Left "ArtifactABI JSON: unterminated string"
    gather ('"' : tailChars) = Right ([], tailChars)
    gather ('\\' : esc : tailChars) = do
      decoded <- decodeEscape esc tailChars
      (more, done) <- gather (snd decoded)
      Right (fst decoded ++ more, done)
    gather (c : tailChars) = do
      (more, done) <- gather tailChars
      Right (c : more, done)
parseJsonString _ = Left "ArtifactABI JSON: expected string"

-- | Decode one JSON escape; returns the decoded char plus remaining input.
decodeEscape :: Char -> String -> Either String (String, String)
decodeEscape esc rest = case esc of
  '"' -> Right ("\"", rest)
  '\\' -> Right ("\\", rest)
  '/' -> Right ("/", rest)
  'n' -> Right ("\n", rest)
  't' -> Right ("\t", rest)
  'r' -> Right ("\r", rest)
  'u' -> case rest of
    (h1 : h2 : h3 : h4 : tailChars) -> do
      high <- hexVal h1
      midHigh <- hexVal h2
      midLow <- hexVal h3
      low <- hexVal h4
      Right ([toEnum (high * 4096 + midHigh * 256 + midLow * 16 + low)], tailChars)
    _ -> Left "ArtifactABI JSON: truncated \\u escape"
  _ -> Left ("ArtifactABI JSON: bad escape \\" ++ [esc])
  where
    hexVal c
      | c >= '0' && c <= '9' = Right (ord c - ord '0')
      | c >= 'a' && c <= 'f' = Right (ord c - ord 'a' + 10)
      | c >= 'A' && c <= 'F' = Right (ord c - ord 'A' + 10)
      | otherwise = Left ("ArtifactABI JSON: bad hex digit " ++ show c)

-- | Interpret a raw JSON value: quoted strings decode escapes, bare
-- numbers pass through.
unquote :: String -> Either String String
unquote raw = case raw of
  ('"' : _) -> case parseJsonString raw of
    Right (text, rest)
      | all (`elem` " \t\n\r") rest -> Right text
      | otherwise -> Left "ArtifactABI JSON: trailing characters after string"
    Left err -> Left err
  _ -> Right raw

-- | Skip JSON whitespace.
skipWs :: String -> Either String String
skipWs chars = Right (dropWhile (`elem` " \t\n\r") chars)

-- | Expect one exact character after optional whitespace.
expectChar :: Char -> String -> Either String String
expectChar _ [] = Left "ArtifactABI JSON: unexpected end of input"
expectChar wanted (c : rest)
  | c == wanted = Right rest
  | otherwise =
      Left ("ArtifactABI JSON: expected " ++ show wanted ++ ", found " ++ show c)
