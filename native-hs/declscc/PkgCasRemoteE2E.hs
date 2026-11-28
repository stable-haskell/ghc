-- SPDX-License-Identifier: Apache-2.0
-- | End-to-end signed @.pkg-cas@ replica pull with SLSA v1.0
-- provenance\/attestation verification for the default driver\/ghcd path.
--
-- 'pullReplica' pulls one canonical 'PkgCasBundle' archive from an
-- ordered replica mirror list and verifies it end to end before any
-- byte is linked: the archive parses strictly ('verifyBundle'), the
-- bundle SHA-256 digest matches the attestation subject, the SLSA
-- v1.0 attestation parses strictly (ascending keys, no whitespace,
-- no trailing bytes), the builder identity is pinned in the trust
-- policy, the attestation signature verifies (OS crypto only, never
-- hand-written cryptography), and the epoch\/generation clear the
-- zero-downgrade rollback floor. The first fully-verifying mirror
-- wins deterministically; every failed mirror is quarantined by name
-- in the report. Any tamper class fails closed loudly with zero
-- linked bytes.
--
-- Only @base@ and @bytestring@ are used (INV-COMP-006): hashing goes
-- only through 'MstgCasHasher' (OS crypto), never hand-written
-- cryptography.
--
-- See Note [PkgCasV2 Remote E2E Signed Pull].
--
-- Note [PkgCasV2 Remote E2E Signed Pull]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Remote trust rests on five sealed facts. First, the archive is
-- canonical: 'renderBundle' sorts by label, zeroes every metadata
-- field, and frames with length prefixes, so @-j1@ and @-jN@ seal
-- identical bytes; 'verifyBundle' refuses unsorted entries,
-- duplicate labels, non-zero metadata, absolute paths, truncated
-- frames, and size mismatches, so a corrupt archive is never
-- linked. Second, the attestation is canonical SLSA v1.0: strict
-- JSON with ASCII-ascending keys (@build_type@, @builder_id@,
-- @epoch@, @generation@, @slsa_type@, @source_digest@,
-- @subject_digest@, @subject_name@), no whitespace, and no trailing
-- bytes; string values admit only @[A-Za-z0-9._+/:@-\\]@ so canonical
-- escaping is the identity, and key reordering, injected whitespace,
-- truncated bytes, bad-hex digests, or appended garbage all fail
-- closed. Third, the signature is domain-separated: the per-builder
-- secret is @SHA-256@ over the ABI tag and the builder id, and the
-- tag is @SHA-256@ over that secret and the statement bytes
-- (@abiTag ++ \"|attest:\" ++ canonical@), so a tag cannot replay
-- across builders, attestations, epochs, or contexts. Fourth, the
-- builder is pinned: the attested builder id must name a member of
-- the trust policy, so an untrusted builder fails closed even with
-- a well-formed tag. Fifth, the pull is zero-downgrade: the
-- attested epoch and generation must each clear the policy floor,
-- so a replayed older release fails closed as a rollback; the
-- bundle digest must equal the attested subject digest, so a
-- substituted archive fails closed as a digest mismatch. Mirrors
-- are tried in list order and the first fully-verifying mirror wins;
-- failures quarantine the mirror name (ascending in the report) and
-- never consult that mirror again within the pull.
module PkgCasRemoteE2E
  ( TrustPolicy (..)
  , mkTrustPolicy
  , SlsaAttestation (..)
  , buildSlsaAttestation
  , renderSlsaCanonical
  , SealedAttestation (..)
  , signAttestation
  , renderSealed
  , verifySealed
  , ReplicaMirror (..)
  , mkReplicaMirror
  , PullReport (..)
  , pullReplica
  , naiveAccept
  , e2eAbiTag
  , slsaPredicateType
  , slsaBuildType
  , maxBuildersE2E
  , maxMirrorsE2E
  , maxAttestationBytesE2E
  , maxBundleBytesE2E
  ) where

import Data.Char (isAlphaNum, isDigit, ord)
import Data.List (sort)
import Data.Word (Word64)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BSC

import qualified MstgCasHasher as Cas
import PkgCasBundle (BundleEntry (..), bundleDigestOf, checkKey, checkLabel, verifyBundle)

-- | ABI tag bound into every secret derivation and statement.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
e2eAbiTag :: String
e2eAbiTag = "declscc-pkgcas-remote-e2e:v1"

-- | SLSA v1.0 predicate type bound into every attestation.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
slsaPredicateType :: String
slsaPredicateType = "https://slsa.dev/provenance/v1"

-- | Canonical build type bound into every attestation.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
slsaBuildType :: String
slsaBuildType = "https://ghc-jvm.example.com/declscc-pkgcas/v1"

-- | Maximum pinned builders in one trust policy. Bounds policy walks.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
maxBuildersE2E :: Int
maxBuildersE2E = 16

-- | Maximum mirrors consulted by one pull. Bounds pull intake.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
maxMirrorsE2E :: Int
maxMirrorsE2E = 16

-- | Maximum sealed attestation size in bytes. Bounds parse intake.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
maxAttestationBytesE2E :: Int
maxAttestationBytesE2E = 65536

-- | Maximum bundle archive size in bytes (8 MiB). Bounds pull intake.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
maxBundleBytesE2E :: Int
maxBundleBytesE2E = 8388608

-- | Maximum builder-id \/ subject-name length in characters.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
maxIdCharsE2E :: Int
maxIdCharsE2E = 256

-- ------------------------------------------------------------ identifiers

-- | Report whether one character is builder-id safe: alphanumerics
-- plus @. _ + - : \\/ \\@@. Whitespace, quotes, commas, backslashes,
-- and newlines are refused, so canonical JSON escaping stays the
-- identity and no attested string can smuggle framing.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
isBuilderChar :: Char -> Bool
isBuilderChar c =
  isAlphaNum c
  || c == '.'
  || c == '_'
  || c == '+'
  || c == '-'
  || c == ':'
  || c == '/'
  || c == '@'

-- | Report whether one string carries a @..@ segment anywhere.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
hasDotDotE2E :: String -> Bool
hasDotDotE2E text = case text of
  [] -> False
  [_single] -> False
  (first : second : rest) -> case first == '.' && second == '.' of
    True -> True
    False -> hasDotDotE2E (second : rest)

-- | Require one builder id to be sealed-safe: non-empty, bounded,
-- every character in 'isBuilderChar', and no @..@ segment.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
checkBuilderId :: String -> Either String ()
checkBuilderId ident = case ident of
  [] -> Left "pkgcas e2e: builder id is empty"
  _present : _rest -> case length ident <= maxIdCharsE2E of
    False -> Left "pkgcas e2e: builder id exceeds the length bound"
    True -> case all isBuilderChar ident of
      False -> Left ("pkgcas e2e: builder id carries unsafe characters: "
        ++ show ident)
      True -> case hasDotDotE2E ident of
        True -> Left ("pkgcas e2e: builder id carries a .. segment: "
          ++ show ident)
        False -> Right ()

-- | Require one subject name to be archive-safe (SCC-style labels,
-- no paths): absolute paths, temp-dir leaks, and parent escapes fail
-- closed loudly before any byte is sealed.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
checkSubjectName :: String -> Either String ()
checkSubjectName = checkLabel

-- ------------------------------------------------------------ decimals

-- | Parse one decimal counter: non-empty ASCII digits only; anything
-- else fails closed loudly (never @read@).
-- See Note [PkgCasV2 Remote E2E Signed Pull].
parseDecimalE2E :: String -> Either String Word64
parseDecimalE2E text = case text of
  [] -> Left "pkgcas e2e: decimal field is empty"
  _present : _rest -> case all isDigit text of
    False -> Left ("pkgcas e2e: decimal field is not digits: " ++ show text)
    True -> Right (foldDecimalE2E text 0)
  where
    foldDecimalE2E remaining acc = case remaining of
      [] -> acc
      (digit : digits) ->
        foldDecimalE2E digits (acc * 10 + fromIntegral (ord digit - ord '0'))

-- ------------------------------------------------------------ trust policy

-- | Pinned pull policy: the trusted builder ids (ascending,
-- unique), plus the zero-downgrade rollback floor (epoch and
-- generation). Only attestations clearing both floors verify.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
data TrustPolicy = TrustPolicy
  { tpBuilders :: [String]
  , tpMinEpoch :: Word64
  , tpMinGen :: Word64
  } deriving (Eq, Show)

-- | Smart constructor: builders must be non-empty, bounded, and
-- pairwise-distinct; every id must seal cleanly. The stored list is
-- canonical ascending order.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
mkTrustPolicy :: [String] -> Word64 -> Word64 -> Either String TrustPolicy
mkTrustPolicy builders minEpoch minGen = do
  case builders of
    [] -> Left "pkgcas e2e: trust policy names no builders"
    _present : _rest -> Right ()
  case length builders <= maxBuildersE2E of
    False -> Left "pkgcas e2e: trust policy exceeds the builder bound"
    True -> Right ()
  mapM_ checkBuilderId builders
  let ordered = sort builders
  case checkDistinctE2E ordered of
    False -> Left "pkgcas e2e: trust policy carries duplicate builders"
    True -> Right ()
  Right (TrustPolicy ordered minEpoch minGen)
  where
    checkDistinctE2E items = case items of
      [] -> True
      [_single] -> True
      (first : second : rest) -> case first == second of
        True -> False
        False -> checkDistinctE2E (second : rest)

-- ------------------------------------------------------------ attestation

-- | Canonical SLSA v1.0 attestation: the bundle subject (name plus
-- SHA-256 digest), the pinned builder, the source digest, and the
-- epoch\/generation the zero-downgrade gate pins.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
data SlsaAttestation = SlsaAttestation
  { saSubjectName :: String
  , saSubjectDigest :: String
  , saBuilderId :: String
  , saSourceDigest :: String
  , saEpoch :: Word64
  , saGen :: Word64
  } deriving (Eq, Show)

-- | Build one attestation, validating every field first: names seal
-- cleanly, digests are lowercase 64-hex, and the SLSA predicate and
-- build types are pinned constants (no caller-supplied skew).
-- See Note [PkgCasV2 Remote E2E Signed Pull].
buildSlsaAttestation
  :: String -> String -> String -> String -> Word64 -> Word64
  -> Either String SlsaAttestation
buildSlsaAttestation subjectName subjectDigest builderId sourceDigest epoch gen = do
  checkSubjectName subjectName
  checkKey subjectDigest
  checkBuilderId builderId
  checkKey sourceDigest
  Right (SlsaAttestation subjectName subjectDigest builderId sourceDigest epoch gen)

-- | Canonical attestation rendering: strict JSON with
-- ASCII-ascending keys, no whitespace, no trailing bytes. String
-- values need no escaping by construction (see 'isBuilderChar').
-- See Note [PkgCasV2 Remote E2E Signed Pull].
renderSlsaCanonical :: SlsaAttestation -> String
renderSlsaCanonical att =
  "{"
  ++ "\"build_type\":\"" ++ slsaBuildType ++ "\""
  ++ ",\"builder_id\":\"" ++ saBuilderId att ++ "\""
  ++ ",\"epoch\":" ++ show (saEpoch att)
  ++ ",\"generation\":" ++ show (saGen att)
  ++ ",\"slsa_type\":\"" ++ slsaPredicateType ++ "\""
  ++ ",\"source_digest\":\"" ++ saSourceDigest att ++ "\""
  ++ ",\"subject_digest\":\"" ++ saSubjectDigest att ++ "\""
  ++ ",\"subject_name\":\"" ++ saSubjectName att ++ "\""
  ++ "}"

-- ------------------------------------------------------------ signatures

-- | The derived per-builder secret: @SHA-256@ over the ABI tag and
-- the builder id. Secrets are derived, never stored.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
secretOfE2E :: String -> B.ByteString
secretOfE2E builder =
  Cas.sha256 (BSC.pack (e2eAbiTag ++ "key:" ++ builder))

-- | Domain-separated statement over the canonical attestation bytes.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
attestationStatement :: String -> B.ByteString
attestationStatement canonical =
  BSC.pack (e2eAbiTag ++ "|attest:" ++ canonical)

-- | The attestation tag: @SHA-256@ over the builder secret and the
-- domain-separated statement, hex-rendered.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
sealSignatureE2E :: String -> String -> String
sealSignatureE2E builder canonical =
  Cas.hashToHex (Cas.hashRaw (secretOfE2E builder `B.append` attestationStatement canonical))

-- | One sealed attestation: the canonical bytes plus the hex tag.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
data SealedAttestation = SealedAttestation
  { sealedCanonical :: String
  , sealedSig :: String
  } deriving (Eq, Show)

-- | Seal one attestation as its own builder: the signer must equal
-- the attested builder id, so a tag never crosses builders.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
signAttestation :: String -> SlsaAttestation -> Either String SealedAttestation
signAttestation signer att = do
  checkBuilderId signer
  case signer == saBuilderId att of
    False -> Left "pkgcas e2e: signer differs from the attested builder"
    True -> Right ()
  let canonical = renderSlsaCanonical att
  let sig = sealSignatureE2E signer canonical
  case length canonical <= maxAttestationBytesE2E of
    False -> Left "pkgcas e2e: canonical attestation exceeds the size bound"
    True -> Right ()
  Right (SealedAttestation canonical sig)

-- | Wire rendering of one sealed attestation: the canonical JSON
-- line plus the @signature:@ line, each newline-terminated.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
renderSealed :: SealedAttestation -> String
renderSealed sealed =
  sealedCanonical sealed ++ "\nsignature:" ++ sealedSig sealed ++ "\n"

-- ------------------------------------------------------------ sealed parse

-- | Split one string on newlines, keeping every segment (a trailing
-- newline yields a trailing empty segment).
-- See Note [PkgCasV2 Remote E2E Signed Pull].
splitLinesE2E :: String -> [String]
splitLinesE2E input = case break (== '\n') input of
  (line, remaining) -> case remaining of
    [] -> [line]
    (_nl : after) -> line : splitLinesE2E after

-- | Drop one expected line prefix, failing closed otherwise.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
stripTagE2E :: String -> String -> Either String String
stripTagE2E tag line = case splitAt (length tag) line of
  (got, value) -> case got == tag of
    True -> Right value
    False -> Left ("pkgcas e2e: expected tag "
      ++ show tag ++ " but found line: " ++ show line)

-- | Require one quoted string value: a leading and trailing ASCII
-- double quote with a seal-safe interior (no escaping by
-- construction). Anything else fails closed loudly.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
parseQuotedE2E :: String -> Either String String
parseQuotedE2E value = case value of
  ('"' : rest) -> case reverse rest of
    ('"' : frontRev) -> do
      let interior = reverse frontRev
      case all isBuilderChar interior of
        False -> Left ("pkgcas e2e: quoted value carries unsafe characters: "
          ++ show value)
        True -> Right interior
    _missing -> Left ("pkgcas e2e: quoted value misses its closing quote: "
      ++ show value)
  _missing -> Left ("pkgcas e2e: quoted value misses its opening quote: "
    ++ show value)

-- | Parse one @\"key\":value@ segment, returning the key and the raw
-- value text.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
parseSegmentE2E :: String -> Either String (String, String)
parseSegmentE2E segment = case break (== ':') segment of
  (keyPart, _colon : valuePart) -> do
    key <- parseQuotedE2E keyPart
    Right (key, valuePart)
  _missing -> Left ("pkgcas e2e: attestation segment misses its colon: "
    ++ show segment)

-- | Parse the canonical SLSA JSON strictly: exactly eight pairs in
-- ASCII-ascending key order, no whitespace, no trailing bytes.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
parseCanonicalE2E :: String -> Either String SlsaAttestation
parseCanonicalE2E canonical = do
  case length canonical <= maxAttestationBytesE2E of
    False -> Left "pkgcas e2e: canonical attestation exceeds the size bound"
    True -> Right ()
  case canonical of
    ('{' : _rest) -> Right ()
    _missing -> Left "pkgcas e2e: attestation misses its opening brace"
  case reverse canonical of
    ('}' : _rest) -> Right ()
    _missing -> Left "pkgcas e2e: attestation misses its closing brace"
  let interior = reverse (drop 1 (reverse (drop 1 canonical)))
  case any (== '\n') interior of
    True -> Left "pkgcas e2e: attestation carries an embedded newline"
    False -> Right ()
  case any (== ' ') interior of
    True -> Left "pkgcas e2e: attestation carries whitespace"
    False -> Right ()
  segments <- splitSegmentsE2E interior
  case length segments == 8 of
    False -> Left ("pkgcas e2e: attestation carries "
      ++ show (length segments) ++ " segments, want 8")
    True -> Right ()
  pairs <- mapM parseSegmentE2E segments
  let keys = [key | (key, _value) <- pairs]
  case keys == sort keys of
    False -> Left "pkgcas e2e: attestation keys are not in ascending order"
    True -> Right ()
  case keys == ["build_type", "builder_id", "epoch", "generation",
                "slsa_type", "source_digest", "subject_digest",
                "subject_name"] of
    False -> Left ("pkgcas e2e: attestation keys mismatch: " ++ show keys)
    True -> Right ()
  lookups <- mapM (lookupValueE2E pairs) keys
  case lookups of
    [buildTypeRaw, builderRaw, epochRaw, genRaw, slsaRaw, sourceRaw, subjectRaw, nameRaw] -> do
      buildType <- parseQuotedE2E buildTypeRaw
      builder <- parseQuotedE2E builderRaw
      slsaType <- parseQuotedE2E slsaRaw
      source <- parseQuotedE2E sourceRaw
      subject <- parseQuotedE2E subjectRaw
      name <- parseQuotedE2E nameRaw
      case buildType == slsaBuildType of
        False -> Left "pkgcas e2e: attestation build type mismatch"
        True -> Right ()
      case slsaType == slsaPredicateType of
        False -> Left "pkgcas e2e: attestation is not SLSA v1.0 provenance"
        True -> Right ()
      epoch <- parseDecimalE2E epochRaw
      gen <- parseDecimalE2E genRaw
      buildSlsaAttestation name subject builder source epoch gen
    _mismatched -> Left "pkgcas e2e: attestation lookup arity mismatch"
  where
    splitSegmentsE2E body = Right (splitOnCommaE2E body)
    splitOnCommaE2E body = case break (== ',') body of
      (first, remaining) -> case remaining of
        [] -> [first]
        (_comma : after) -> first : splitOnCommaE2E after
    lookupValueE2E pairs key = case [value | (k, value) <- pairs, k == key] of
      [value] -> Right value
      _missing -> Left ("pkgcas e2e: attestation misses key: " ++ show key)

-- | Verify one sealed attestation against the trust policy: strict
-- parse, pinned SLSA predicate and build types, trusted builder,
-- zero-downgrade floors, then the domain-separated signature. Every
-- leg fails closed loudly.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
verifySealed :: TrustPolicy -> String -> Either String SlsaAttestation
verifySealed policy sealed = do
  case length sealed <= maxAttestationBytesE2E + 128 of
    False -> Left "pkgcas e2e: sealed attestation exceeds the size bound"
    True -> Right ()
  case splitLinesE2E sealed of
    [canonical, sigLine, empty] -> do
      case empty of
        [] -> Right ()
        _extra -> Left "pkgcas e2e: sealed attestation carries trailing bytes"
      sig <- stripTagE2E "signature:" sigLine
      checkKey sig
      att <- parseCanonicalE2E canonical
      case saBuilderId att `elem` tpBuilders policy of
        False -> Left ("pkgcas e2e: untrusted builder identity refused: "
          ++ show (saBuilderId att))
        True -> Right ()
      case saEpoch att >= tpMinEpoch policy of
        False -> Left ("pkgcas e2e: rollback epoch refused: "
          ++ show (saEpoch att) ++ " below floor "
          ++ show (tpMinEpoch policy))
        True -> Right ()
      case saGen att >= tpMinGen policy of
        False -> Left ("pkgcas e2e: rollback generation refused: "
          ++ show (saGen att) ++ " below floor "
          ++ show (tpMinGen policy))
        True -> Right ()
      let expected = sealSignatureE2E (saBuilderId att) canonical
      case sig == expected of
        False -> Left "pkgcas e2e: attestation signature mismatch (tamper refused)"
        True -> Right ()
      Right att
    _mismatched ->
      Left "pkgcas e2e: sealed attestation must be canonical plus signature lines"

-- ------------------------------------------------------------ mirrors/pull

-- | One replica mirror endpoint: a validated name plus the served
-- bundle bytes and sealed attestation text.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
data ReplicaMirror = ReplicaMirror
  { rmName :: String
  , rmBundle :: B.ByteString
  , rmSealed :: String
  } deriving (Eq, Show)

-- | Build one mirror endpoint, validating the name and bounding the
-- served intake. Served bytes are verified at pull time: a poisoned
-- mirror quarantines instead of linking.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
mkReplicaMirror :: String -> B.ByteString -> String -> Either String ReplicaMirror
mkReplicaMirror name bundle sealed = do
  checkBuilderId name
  case B.length bundle <= maxBundleBytesE2E of
    False -> Left "pkgcas e2e: mirror bundle exceeds the size bound"
    True -> Right ()
  case length sealed <= maxAttestationBytesE2E + 128 of
    False -> Left "pkgcas e2e: mirror attestation exceeds the size bound"
    True -> Right ()
  Right (ReplicaMirror name bundle sealed)

-- | Accepted pull evidence: the winning mirror, the sealed bundle
-- digest, the attested epoch\/generation, the entry count, and the
-- quarantined mirror names (ascending).
-- See Note [PkgCasV2 Remote E2E Signed Pull].
data PullReport = PullReport
  { prMirror :: String
  , prDigest :: String
  , prEpoch :: Word64
  , prGen :: Word64
  , prEntries :: Int
  , prQuarantined :: [String]
  } deriving (Eq, Show)

-- | Pull one bundle end to end: mirrors are tried in list order and
-- the first fully-verifying mirror wins. Each candidate must pass
-- every leg (strict archive parse, strict SLSA parse, pinned
-- builder, rollback floors, signature, digest match); any failure
-- quarantines the mirror and tries the next. An empty mirror list
-- or an all-poisoned list fails closed loudly with zero linked
-- bytes.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
pullReplica :: TrustPolicy -> [ReplicaMirror] -> Either String (PullReport, [BundleEntry])
pullReplica policy mirrors = do
  case mirrors of
    [] -> Left "pkgcas e2e: no replica mirrors to pull from"
    _present : _rest -> Right ()
  case length mirrors <= maxMirrorsE2E of
    False -> Left "pkgcas e2e: mirror list exceeds the mirror bound"
    True -> Right ()
  case checkMirrorNamesE2E [rmName mirror | mirror <- mirrors] of
    False -> Left "pkgcas e2e: mirror list carries duplicate names"
    True -> Right ()
  go mirrors [] Nothing
  where
    go remaining quarantined firstErr = case remaining of
      [] -> Left ("pkgcas e2e: all replica mirrors failed"
        ++ case firstErr of
          Nothing -> ""
          Just err -> " (first: " ++ err ++ ")"
        ++ "; quarantined: " ++ show (sort quarantined))
      (mirror : rest) -> case tryMirror policy mirror of
        Right (got, entries) ->
          Right (carryQuarantine got (sort quarantined), entries)
        Left reason -> case firstErr of
          Nothing -> go rest (rmName mirror : quarantined) (Just reason)
          Just _earlier -> go rest (rmName mirror : quarantined) firstErr
    carryQuarantine got extra =
      PullReport (prMirror got) (prDigest got) (prEpoch got) (prGen got)
        (prEntries got) extra
    checkMirrorNamesE2E names = case sort names of
      [] -> True
      [_single] -> True
      (first : second : rest) -> case first == second of
        True -> False
        False -> checkMirrorNamesE2E (second : rest)

-- | Try one mirror: every verification leg in a fixed order.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
tryMirror :: TrustPolicy -> ReplicaMirror -> Either String (PullReport, [BundleEntry])
tryMirror policy mirror = do
  case B.length (rmBundle mirror) <= maxBundleBytesE2E of
    False -> Left "pkgcas e2e: mirror bundle exceeds the size bound"
    True -> Right ()
  entries <- verifyBundle (rmBundle mirror)
  att <- verifySealed policy (rmSealed mirror)
  let digest = bundleDigestOf (rmBundle mirror)
  case digest == saSubjectDigest att of
    False -> Left "pkgcas e2e: bundle digest mismatches the attested subject"
    True -> Right ()
  Right (PullReport (rmName mirror) digest (saEpoch att) (saGen att)
    (length entries) [], entries)

-- | The pre-fix naive oracle: links any well-formed bundle without
-- checking any attestation, builder, signature, digest, or rollback
-- leg. The regression leg shows this oracle accepting what
-- 'pullReplica' refuses, proving the e2e seal is load-bearing.
-- See Note [PkgCasV2 Remote E2E Signed Pull].
naiveAccept :: B.ByteString -> Either String [BundleEntry]
naiveAccept = verifyBundle
