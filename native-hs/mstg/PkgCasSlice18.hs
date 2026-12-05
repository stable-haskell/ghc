-- SPDX-License-Identifier: Apache-2.0
-- | Slice 18: multi-signature quorum release trust chains with epoch
-- key rotation, signed Certificate-Revocation-List (CRL) propagation
-- across offline replicas, and a zero-downgrade rollback gate.
--
-- A release trust root pins an epoch, a key generation, a @K@-of-@N@
-- quorum threshold, and a sorted unique member list. Quorum signatures
-- are verified over sorted unique signer IDs: unsorted inputs fail
-- with @s18-order@, a repeated signer fails with @s18-dup@ (a replayed
-- duplicate never advances toward quorum), unknown signers fail with
-- @s18-member@, bad tags with @s18-sig@, and fewer
-- than @K@ distinct valid signatures fail with @s18-quorum@.
--
-- Epoch rotation ('rotateCasTrustRoot') authorizes successor keys only
-- with a previous-root quorum sign-off over the rotation statement,
-- requires strict epoch monotonicity (@new_epoch > cur_epoch@),
-- strict generation monotonicity (@new_gen > cur_gen@, the
-- zero-downgrade rollback gate), a bounded rotation window
-- (@new_epoch - cur_epoch <= maxRotationWindow18@), and rejects
-- rotation sign-offs from revoked keys. Signed CRLs ('SignedCrl')
-- propagate revocations across offline replicas: the CRL epoch must
-- match the trusting epoch (forged CRL epochs fail closed) and
-- 'verifyArtifact' rejects artifacts signed by revoked keys even when
-- the epoch bounds are otherwise valid.
--
-- Positive (+): quorum verification accepts exactly @K@ distinct valid
-- signatures and more; rotation advances epoch and generation with a
-- valid previous-root quorum; CRL propagation revokes and stays
-- verifiable offline; manifests round-trip bit-identically.
-- Negative (-): duplicate signer replay, unsorted signers, unknown
-- signers, bad signatures, sub-quorum sets, epoch non-monotonicity,
-- generation downgrades, expired rotation windows, forged CRL epochs,
-- revoked-signer artifacts, validity-window escapes, and truncated
-- trust manifests are all refused. Regression: rotation chains and
-- manifest digests are byte-identical across processes.
--
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
module PkgCasSlice18
  ( Slice18Error (..)
  , s18Fail
  , s18AbiTag
  , s18MstgAbiVersion
  , s18ManifestMagic
  , s18ManifestVersion
  , s18ManifestHeaderLen
  , maxSigners18
  , maxQuorumSigs18
  , maxCrlEntries18
  , maxManifestBytes18
  , maxRotationWindow18
  , maxArtifactBytes18
  , TrustRoot (..)
  , mkTrustRoot
  , trustMemberSet
  , revokedSetOf
  , QuorumSig (..)
  , secretOf18
  , signWith18
  , checkOneSig
  , checkOneSigWith
  , verifyQuorum
  , SignedCrl (..)
  , signCrl18
  , checkRevokedMember
  , checkRevokedMemberWith
  , verifyCrl
  , rotateCasTrustRoot
  , verifyArtifact
  , encodeTrustManifest
  , decodeTrustManifest
  , artifactStatement
  , rotationStatement
  , crlStatement
  , probeByte
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import Data.Bits ((.|.), shiftL)
import Data.List (sort)
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)
import PkgCasFormat (putU32le, putU64le, renderBuilder, utf8Encode)
import PkgCasHash (sha256)

-- Note [PkgCas Slice 18 Quorum Trust Chains]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The trust model is deliberately small so every leg stays total and
-- auditable. Key material is derived, never stored: 'secretOf18' is
-- @SHA-256@ over the ABI tag and the little-endian signer ID, and a
-- signature ('signWith18') is @SHA-256@ over that secret and the
-- domain-separated statement bytes. Statements ('artifactStatement',
-- 'rotationStatement', 'crlStatement') each bind the ABI tag, a
-- context label, and every authorized field, so a signature cannot be
-- replayed across contexts (artifact vs rotation vs CRL), epochs, or
-- generations.
--
-- Quorum verification ('verifyQuorum') walks the signer list once and
-- enforces, in order: a count bound, strict ascending signer order
-- (@s18-order@), duplicate rejection (@s18-dup@: the equality case of
-- the order walk, so a replayed duplicate never counts twice toward
-- @K@), membership (@s18-member@), tag validity (@s18-sig@), and the
-- @K@ threshold itself (@s18-quorum@). Rotation
-- ('rotateCasTrustRoot') layers strict epoch monotonicity
-- (@s18-epoch@), strict generation monotonicity (@s18-generation@,
-- the zero-downgrade rollback gate: equal generations are also
-- refused), a bounded rotation window (@s18-window@), validity-window
-- containment (@s18-validity@), revoked-signer refusal (@s18-revoked@),
-- and previous-root quorum sign-off (@s18-quorum@ and friends).
--
-- CRLs are quorum-signed statements over an epoch and a sorted unique
-- revocation list. 'verifyCrl' pins the CRL epoch to the trusting
-- epoch (forged CRL epochs fail with @s18-crl-epoch@) and checks list
-- shape (@s18-crl-order@, @s18-crl-dup@, @s18-crl-member@) before the
-- quorum. 'verifyArtifact' pins the artifact epoch to the root epoch
-- (older epochs fail with @s18-downgrade@, newer with @s18-epoch@),
-- checks the validity window, refuses revoked signers (@s18-revoked@)
-- even when the signature itself is well-formed, and only then checks
-- the quorum. The trust manifest ('encodeTrustManifest' /
-- 'decodeTrustManifest') is the canonical offline-replica wire form:
-- fixed little-endian header, member list, revocation list, and
-- quorum signatures, with every read bounds-checked so truncations,
-- forgeries, and appended garbage fail closed with an attributed
-- @s18-*@ section, zero acceptances, zero crashes, zero hangs.
--
-- Note [B3 PkgCas Slices Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 linearizes this slice to @O(N log N)@: 'trustMemberSet'
-- and 'revokedSetOf' build one strict 'Set.Set' per trust root and
-- CRL, so 'verifyQuorum' checks every signature against a single
-- member index, 'verifyCrl' checks every revoked key against a
-- single member index, and rotation/artifact liveness checks test
-- against a single revocation index instead of a linear 'elem' scan
-- per key. Order, quorum, tag, and revocation semantics are
-- byte-identical.

-- | Attributed Slice 18 failure. Every leg fails closed with one of these.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
data Slice18Error = Slice18Error
  { s18Section :: !String
  , s18Off :: !Word64
  , s18Len :: !Word64
  , s18Reason :: !String
  } deriving (Eq, Show)

-- | Fail closed with an attributed error.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
s18Fail :: String -> Word64 -> Word64 -> String -> Either Slice18Error a
s18Fail section off len reason =
  Left (Slice18Error section off len reason)

-- | ABI tag bound into every Slice 18 derivation.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
s18AbiTag :: String
s18AbiTag = "mstg-3.0/pkgcas-slice18/v1"

-- | The MSTG ABI version every statement binds (no skew admitted).
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
s18MstgAbiVersion :: String
s18MstgAbiVersion = "mstg-3.0"

-- | Trust-manifest magic: ASCII @PC18@.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
s18ManifestMagic :: B.ByteString
s18ManifestMagic = B.pack [0x50, 0x43, 0x31, 0x38]

-- | Manifest version carried as a @u32@ (exactly one is admitted).
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
s18ManifestVersion :: Word32
s18ManifestVersion = 1

-- | Fixed manifest header length in bytes
-- (4 magic + 4 version + 4 flags + 8 epoch + 8 gen + 4 quorum-K +
-- 4 member-count + 8 valid-from + 8 valid-to).
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
s18ManifestHeaderLen :: Int
s18ManifestHeaderLen = 52

-- | Maximum member count of one trust root. Bounds quorum walks.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
maxSigners18 :: Int
maxSigners18 = 64

-- | Maximum signatures carried on one statement. Bounds verify intake.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
maxQuorumSigs18 :: Int
maxQuorumSigs18 = 64

-- | Maximum revocation entries of one CRL. Bounds CRL walks.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
maxCrlEntries18 :: Int
maxCrlEntries18 = 64

-- | Maximum manifest size in bytes (64 KiB). Bounds decode intake.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
maxManifestBytes18 :: Int
maxManifestBytes18 = 65536

-- | Maximum epoch step of one rotation. Larger jumps are expired
-- rotation windows and fail closed.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
maxRotationWindow18 :: Word64
maxRotationWindow18 = 16

-- | Maximum artifact payload in bytes (8 MiB). Bounds verify intake.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
maxArtifactBytes18 :: Int
maxArtifactBytes18 = 8388608

-- ------------------------------------------------------------ statements

-- | Domain-separated statement over an artifact hash and epoch.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
artifactStatement :: B.ByteString -> Word64 -> B.ByteString
artifactStatement artifactHash epoch =
  renderBuilder
    ( BB.byteString (utf8Encode s18AbiTag)
        <> BB.byteString (utf8Encode "artifact:")
        <> BB.byteString artifactHash
        <> putU64le epoch
    )

-- | Domain-separated statement authorizing a successor trust root.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
rotationStatement :: Word64 -> Word64 -> Word32 -> [Word32] -> B.ByteString
rotationStatement newEpoch newGen newK newMembers =
  renderBuilder
    ( BB.byteString (utf8Encode s18AbiTag)
        <> BB.byteString (utf8Encode "rotate:")
        <> putU64le newEpoch
        <> putU64le newGen
        <> putU32le newK
        <> putU32le (fromIntegral (length newMembers))
        <> mconcat [putU32le member | member <- newMembers]
    )

-- | Domain-separated statement binding a CRL epoch and revocation list.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
crlStatement :: Word64 -> [Word32] -> B.ByteString
crlStatement crlEpoch revoked =
  renderBuilder
    ( BB.byteString (utf8Encode s18AbiTag)
        <> BB.byteString (utf8Encode "crl:")
        <> putU64le crlEpoch
        <> putU32le (fromIntegral (length revoked))
        <> mconcat [putU32le key | key <- revoked]
    )

-- ------------------------------------------------------------ trust root

-- | A release trust root: epoch, key generation, @K@-of-@N@ threshold,
-- sorted unique members, and the validity window.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
data TrustRoot = TrustRoot
  { trEpoch :: !Word64
  , trGen :: !Word64
  , trQuorumK :: !Word32
  , trMembers :: ![Word32]
  , trValidFrom :: !Word64
  , trValidTo :: !Word64
  } deriving (Eq, Show)

-- | Smart constructor: members must be non-empty, bounded, strictly
-- ascending and unique; @K@ must satisfy @1 <= K <= N@; the validity
-- window must satisfy @from <= to@.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
mkTrustRoot :: Word64 -> Word64 -> Word32 -> [Word32] -> Word64 -> Word64 -> Either Slice18Error TrustRoot
mkTrustRoot epoch gen quorumK members validFrom validTo = do
  checkMembers members
  if quorumK < 1
    then s18Fail "s18-quorum" 0 (fromIntegral quorumK) "quorum threshold below one"
    else Right ()
  if fromIntegral quorumK > length members
    then s18Fail "s18-quorum" 0 (fromIntegral quorumK) "quorum threshold exceeds member count"
    else Right ()
  if validFrom > validTo
    then s18Fail "s18-validity" validFrom validTo "validity window is inverted"
    else Right ()
  return (TrustRoot epoch gen quorumK members validFrom validTo)

-- | Check one member list: non-empty, bounded, strictly ascending.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
checkMembers :: [Word32] -> Either Slice18Error ()
checkMembers members = do
  if null members
    then s18Fail "s18-member" 0 0 "empty member list"
    else Right ()
  if length members > maxSigners18
    then s18Fail "s18-member" 0 (fromIntegral (length members)) "member list exceeds the signer bound"
    else Right ()
  checkAscending "s18-member" "member list is not strictly ascending" members

-- | Require a @Word32@ list to be strictly ascending (the equality
-- case is the duplicate case; callers relabel it).
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
checkAscending :: String -> String -> [Word32] -> Either Slice18Error ()
checkAscending section reason values = go values
  where
    go rest = case rest of
      [] -> Right ()
      [_single] -> Right ()
      (first : second : remaining) ->
        if first < second
          then go (second : remaining)
          else s18Fail section (fromIntegral first) (fromIntegral second) reason

-- ------------------------------------------------------------ signatures

-- | One quorum signature: signer ID plus the 32-byte tag.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
data QuorumSig = QuorumSig
  { qsSigner :: !Word32
  , qsSig :: !B.ByteString
  } deriving (Eq, Show)

-- | The derived per-signer secret: @SHA-256@ over the ABI tag and the
-- little-endian signer ID. Secrets are derived, never stored.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
secretOf18 :: Word32 -> B.ByteString
secretOf18 signer =
  sha256 (renderBuilder (BB.byteString (utf8Encode s18AbiTag) <> BB.byteString (utf8Encode "key:") <> putU32le signer))

-- | Sign a statement with a raw secret.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
signWith18 :: B.ByteString -> B.ByteString -> B.ByteString
signWith18 secret stmt = sha256 (secret `B.append` stmt)

-- | Sign a statement as one member signer.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
signAs18 :: Word32 -> B.ByteString -> QuorumSig
signAs18 signer stmt = QuorumSig signer (signWith18 (secretOf18 signer) stmt)

-- | Verify a @K@-of-@N@ quorum over sorted unique signer IDs against
-- one trust root and statement. Duplicate signer replay fails with
-- @s18-dup@ and never advances toward quorum; unsorted input fails
-- with @s18-order@.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
-- | Strict member index over one trust root: one 'Set.Set' build
-- replaces the per-signature linear 'elem' scan over the members.
-- See Note [B3 PkgCas Slices Perf].
trustMemberSet :: TrustRoot -> Set.Set Word32
trustMemberSet root = Set.fromList (trMembers root)

-- | Strict revocation index over one CRL: one 'Set.Set' build
-- replaces the per-signature linear 'elem' scan over the revoked list.
-- See Note [B3 PkgCas Slices Perf].
revokedSetOf :: SignedCrl -> Set.Set Word32
revokedSetOf crl = Set.fromList (scRevoked crl)

verifyQuorum :: TrustRoot -> B.ByteString -> [QuorumSig] -> Either Slice18Error ()
verifyQuorum root stmt sigs = do
  if null sigs
    then s18Fail "s18-quorum" 0 0 "empty signature set cannot reach quorum"
    else Right ()
  if length sigs > maxQuorumSigs18
    then s18Fail "s18-sig" 0 (fromIntegral (length sigs)) "signature set exceeds the quorum bound"
    else Right ()
  checkSigOrder sigs
  -- One member index shared by every signature in the set
  -- (see Note [B3 PkgCas Slices Perf]).
  let members = trustMemberSet root
  mapM_ (checkOneSigWith members root stmt) sigs
  if length sigs >= fromIntegral (trQuorumK root)
    then Right ()
    else s18Fail "s18-quorum" 0 (fromIntegral (length sigs)) "fewer distinct valid signatures than the quorum threshold"

-- | Require strictly ascending signer IDs: the equality case is
-- duplicate replay (@s18-dup@), any other inversion is @s18-order@.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
checkSigOrder :: [QuorumSig] -> Either Slice18Error ()
checkSigOrder sigs = go sigs
  where
    go rest = case rest of
      [] -> Right ()
      [_single] -> Right ()
      (first : second : remaining) ->
        if qsSigner first < qsSigner second
          then go (second : remaining)
          else
            if qsSigner first == qsSigner second
              then s18Fail "s18-dup" (fromIntegral (qsSigner first)) (fromIntegral (qsSigner second)) "duplicate signer replay toward quorum"
              else s18Fail "s18-order" (fromIntegral (qsSigner first)) (fromIntegral (qsSigner second)) "signer IDs are not sorted ascending"

-- | Check one signature: membership, 32-byte tag, tag validity.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
checkOneSig :: TrustRoot -> B.ByteString -> QuorumSig -> Either Slice18Error ()
checkOneSig root stmt sig = checkOneSigWith (trustMemberSet root) root stmt sig

-- | Check one signature against a prebuilt member index: same
-- refusals as 'checkOneSig', one shared 'Set.Set' per quorum.
-- See Note [B3 PkgCas Slices Perf].
checkOneSigWith :: Set.Set Word32 -> TrustRoot -> B.ByteString -> QuorumSig -> Either Slice18Error ()
checkOneSigWith members _root stmt sig = do
  if qsSigner sig `Set.member` members
    then Right ()
    else s18Fail "s18-member" (fromIntegral (qsSigner sig)) 0 "signer is not a trust-root member"
  if B.length (qsSig sig) == 32
    then Right ()
    else s18Fail "s18-sig" (fromIntegral (qsSigner sig)) (fromIntegral (B.length (qsSig sig))) "signature tag has the wrong length"
  let expected = signWith18 (secretOf18 (qsSigner sig)) stmt
  if qsSig sig == expected
    then Right ()
    else s18Fail "s18-sig" (fromIntegral (qsSigner sig)) 0 "signature tag does not verify"

-- ------------------------------------------------------------ CRL

-- | A signed Certificate-Revocation-List: the trusting epoch, the
-- sorted unique revoked signer IDs, and the quorum sign-off.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
data SignedCrl = SignedCrl
  { scEpoch :: !Word64
  , scRevoked :: ![Word32]
  , scSigs :: ![QuorumSig]
  } deriving (Eq, Show)

-- | Sign a CRL for one epoch as the given member signers.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
signCrl18 :: Word64 -> [Word32] -> [Word32] -> SignedCrl
signCrl18 crlEpoch revoked signers =
  SignedCrl crlEpoch (sort revoked) [signAs18 signer (crlStatement crlEpoch (sort revoked)) | signer <- sort signers]

-- | Verify a CRL against one trust root: the CRL epoch must equal the
-- trusting epoch (forged CRL epochs fail closed), the revocation list
-- must be sorted unique and name only members, and the sign-off must
-- reach quorum.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
verifyCrl :: TrustRoot -> SignedCrl -> Either Slice18Error ()
verifyCrl root crl = do
  if scEpoch crl == trEpoch root
    then Right ()
    else s18Fail "s18-crl-epoch" (scEpoch crl) (trEpoch root) "CRL epoch does not match the trusting epoch"
  if length (scRevoked crl) > maxCrlEntries18
    then s18Fail "s18-crl" 0 (fromIntegral (length (scRevoked crl))) "revocation list exceeds the CRL bound"
    else Right ()
  checkRevokedOrder (scRevoked crl)
  -- One member index shared by every revoked-key check
  -- (see Note [B3 PkgCas Slices Perf]).
  let members = trustMemberSet root
  mapM_ (checkRevokedMemberWith members) (scRevoked crl)
  verifyQuorum root (crlStatement (scEpoch crl) (scRevoked crl)) (scSigs crl)

-- | Require a strictly ascending revocation list.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
checkRevokedOrder :: [Word32] -> Either Slice18Error ()
checkRevokedOrder revoked = go revoked
  where
    go rest = case rest of
      [] -> Right ()
      [_single] -> Right ()
      (first : second : remaining) ->
        if first < second
          then go (second : remaining)
          else
            if first == second
              then s18Fail "s18-crl-dup" (fromIntegral first) (fromIntegral second) "duplicate revocation entry"
              else s18Fail "s18-crl-order" (fromIntegral first) (fromIntegral second) "revocation list is not sorted ascending"

-- | Require a revoked key to name a trust-root member.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
checkRevokedMember :: TrustRoot -> Word32 -> Either Slice18Error ()
checkRevokedMember root key = checkRevokedMemberWith (trustMemberSet root) key

-- | Require a revoked key to name a member of a prebuilt member
-- index: same refusals as 'checkRevokedMember', one shared 'Set.Set'.
-- See Note [B3 PkgCas Slices Perf].
checkRevokedMemberWith :: Set.Set Word32 -> Word32 -> Either Slice18Error ()
checkRevokedMemberWith members key =
  if key `Set.member` members
    then Right ()
    else s18Fail "s18-crl-member" (fromIntegral key) 0 "revoked key is not a trust-root member"

-- ------------------------------------------------------------ rotation

-- | Rotate a release trust root: the successor epoch, generation,
-- threshold, members, and validity window are authorized only by a
-- previous-root quorum sign-off. Strict epoch monotonicity
-- (@new_epoch > cur_epoch@), strict generation monotonicity
-- (@new_gen > cur_gen@, the zero-downgrade rollback gate), the
-- bounded rotation window, and revoked-signer refusal all fail closed.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
rotateCasTrustRoot
  :: TrustRoot
  -> SignedCrl
  -> Word64
  -> Word64
  -> Word32
  -> [Word32]
  -> Word64
  -> Word64
  -> [QuorumSig]
  -> Either Slice18Error TrustRoot
rotateCasTrustRoot curRoot crl newEpoch newGen newK newMembers newFrom newTo rotationSigs = do
  if newEpoch > trEpoch curRoot
    then Right ()
    else s18Fail "s18-epoch" newEpoch (trEpoch curRoot) "successor epoch is not strictly newer"
  if newEpoch - trEpoch curRoot <= maxRotationWindow18
    then Right ()
    else s18Fail "s18-window" (trEpoch curRoot) newEpoch "rotation jumps past the rotation window"
  if newGen > trGen curRoot
    then Right ()
    else s18Fail "s18-generation" newGen (trGen curRoot) "successor key generation is not strictly newer (downgrade refused)"
  verifyCrl curRoot crl
  -- One revocation index shared by every rotation sign-off liveness
  -- check (see Note [B3 PkgCas Slices Perf]).
  let revoked = revokedSetOf crl
  mapM_ (checkRotationSignerLive revoked) rotationSigs
  verifyQuorum curRoot (rotationStatement newEpoch newGen newK (sort newMembers)) rotationSigs
  if sort newMembers /= newMembers
    then s18Fail "s18-order" 0 0 "successor member list is not sorted ascending"
    else Right ()
  mkTrustRoot newEpoch newGen newK newMembers newFrom newTo >>= checkRotationValidity newEpoch
  where
    checkRotationSignerLive revokedSet sig =
      if qsSigner sig `Set.member` revokedSet
        then s18Fail "s18-revoked" (fromIntegral (qsSigner sig)) newEpoch "rotation sign-off uses a revoked key"
        else Right ()
    checkRotationValidity epoch root =
      if trValidFrom root <= epoch && epoch <= trValidTo root
        then Right root
        else s18Fail "s18-validity" (trValidFrom root) (trValidTo root) "successor epoch lies outside its validity window"

-- ------------------------------------------------------------ artifacts

-- | Verify one release artifact: the artifact epoch must equal the
-- root epoch (older epochs fail with @s18-downgrade@, newer with
-- @s18-epoch@), the epoch must lie inside the validity window, keys
-- named by the CRL are refused (@s18-revoked@) even when the epoch
-- bounds are otherwise valid, and the signer set must reach quorum.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
verifyArtifact
  :: TrustRoot
  -> SignedCrl
  -> B.ByteString
  -> Word64
  -> [QuorumSig]
  -> Either Slice18Error ()
verifyArtifact root crl artifactBytes artEpoch sigs = do
  if B.length artifactBytes > maxArtifactBytes18
    then s18Fail "s18-artifact" 0 (fromIntegral (B.length artifactBytes)) "artifact exceeds the payload bound"
    else Right ()
  if artEpoch == trEpoch root
    then Right ()
    else
      if artEpoch < trEpoch root
        then s18Fail "s18-downgrade" artEpoch (trEpoch root) "artifact epoch is older than the trust root (rollback refused)"
        else s18Fail "s18-epoch" artEpoch (trEpoch root) "artifact epoch is newer than the trust root"
  if trValidFrom root <= artEpoch && artEpoch <= trValidTo root
    then Right ()
    else s18Fail "s18-validity" (trValidFrom root) (trValidTo root) "artifact epoch lies outside the validity window"
  verifyCrl root crl
  -- One revocation index shared by every artifact signer liveness
  -- check (see Note [B3 PkgCas Slices Perf]).
  let revoked = revokedSetOf crl
  mapM_ (checkArtifactSignerLive revoked) sigs
  verifyQuorum root (artifactStatement (sha256 artifactBytes) artEpoch) sigs
  where
    checkArtifactSignerLive revokedSet sig =
      if qsSigner sig `Set.member` revokedSet
        then s18Fail "s18-revoked" (fromIntegral (qsSigner sig)) artEpoch "artifact is signed by a revoked key"
        else Right ()

-- ------------------------------------------------------------ manifest

-- | Read one byte (total: bounds are checked first, never partial).
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
byteAt :: String -> B.ByteString -> Int -> Either Slice18Error Word8
byteAt section bytes off = do
  checkBounds section bytes off 1
  return (B.index bytes off)

-- | Read a little-endian @u32@ (total: bounds are checked first).
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
u32At :: String -> B.ByteString -> Int -> Either Slice18Error Word32
u32At section bytes off = do
  checkBounds section bytes off 4
  let word idx = fromIntegral (B.index bytes (off + idx)) :: Word32
  return
    ( word 0
        .|. (word 1 `shiftL` 8)
        .|. (word 2 `shiftL` 16)
        .|. (word 3 `shiftL` 24)
    )

-- | Read a little-endian @u64@ (total: bounds are checked first).
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
u64At :: String -> B.ByteString -> Int -> Either Slice18Error Word64
u64At section bytes off = do
  checkBounds section bytes off 8
  let word idx = fromIntegral (B.index bytes (off + idx)) :: Word64
  return
    ( word 0
        .|. (word 1 `shiftL` 8)
        .|. (word 2 `shiftL` 16)
        .|. (word 3 `shiftL` 24)
        .|. (word 4 `shiftL` 32)
        .|. (word 5 `shiftL` 40)
        .|. (word 6 `shiftL` 48)
        .|. (word 7 `shiftL` 56)
    )

-- | Bounds-check one read: the half-open range must lie inside input.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
checkBounds :: String -> B.ByteString -> Int -> Int -> Either Slice18Error ()
checkBounds section bytes off len
  | off < 0 = s18Fail section (fromIntegral off) (fromIntegral len) "negative manifest offset"
  | len < 0 = s18Fail section (fromIntegral off) (fromIntegral len) "negative manifest length"
  | off + len <= B.length bytes = Right ()
  | otherwise = s18Fail section (fromIntegral off) (fromIntegral len) "manifest read past the end of input"

-- | Slice a byte range (total: bounds are checked first, never partial).
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
takeAt :: String -> B.ByteString -> Int -> Int -> Either Slice18Error B.ByteString
takeAt section bytes off len = do
  checkBounds section bytes off len
  return (B.take len (B.drop off bytes))

-- | Encode the canonical offline-replica trust manifest: fixed header
-- (magic, version, flags, epoch, generation, quorum-@K@,
-- member-count, validity window), member IDs, revocation count plus
-- IDs, signature count plus @(signer, 32-byte tag)@ records.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
encodeTrustManifest :: TrustRoot -> SignedCrl -> Either Slice18Error B.ByteString
encodeTrustManifest root crl = do
  verifyCrl root crl
  if length (scSigs crl) > maxQuorumSigs18
    then s18Fail "s18-manifest" 0 (fromIntegral (length (scSigs crl))) "manifest carries too many CRL signatures"
    else Right ()
  return
    ( renderBuilder
        ( BB.byteString s18ManifestMagic
            <> putU32le s18ManifestVersion
            <> putU32le 0
            <> putU64le (trEpoch root)
            <> putU64le (trGen root)
            <> putU32le (trQuorumK root)
            <> putU32le (fromIntegral (length (trMembers root)))
            <> putU64le (trValidFrom root)
            <> putU64le (trValidTo root)
            <> mconcat [putU32le member | member <- trMembers root]
            <> putU32le (fromIntegral (length (scRevoked crl)))
            <> mconcat [putU32le key | key <- scRevoked crl]
            <> putU32le (fromIntegral (length (scSigs crl)))
            <> mconcat [putU32le (qsSigner sig) <> BB.byteString (qsSig sig) | sig <- scSigs crl]
        )
    )

-- | Decode and verify one trust manifest: header shape, member and
-- revocation lists, quorum sign-off, and exact-length containment
-- (trailing garbage is refused). Truncations fail closed.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
decodeTrustManifest :: B.ByteString -> Either Slice18Error (TrustRoot, SignedCrl)
decodeTrustManifest bytes = do
  if B.length bytes > maxManifestBytes18
    then s18Fail "s18-manifest" 0 (fromIntegral (B.length bytes)) "manifest exceeds the manifest bound"
    else Right ()
  checkBounds "s18-manifest" bytes 0 s18ManifestHeaderLen
  magic <- takeAt "s18-magic" bytes 0 4
  if magic == s18ManifestMagic
    then Right ()
    else s18Fail "s18-magic" 0 4 "manifest magic mismatch"
  version <- u32At "s18-version" bytes 4
  if version == s18ManifestVersion
    then Right ()
    else s18Fail "s18-version" 0 (fromIntegral version) "manifest version mismatch"
  flags <- u32At "s18-flags" bytes 8
  if flags == 0
    then Right ()
    else s18Fail "s18-flags" 0 (fromIntegral flags) "manifest flags must be zero"
  epoch <- u64At "s18-epoch" bytes 12
  gen <- u64At "s18-generation" bytes 20
  quorumK <- u32At "s18-quorum" bytes 28
  nmem <- u32At "s18-member" bytes 32
  validFrom <- u64At "s18-validity" bytes 36
  validTo <- u64At "s18-validity" bytes 44
  if fromIntegral nmem > maxSigners18
    then s18Fail "s18-member" 0 (fromIntegral nmem) "manifest member count exceeds the signer bound"
    else Right ()
  members <- readU32List "s18-member" bytes s18ManifestHeaderLen (fromIntegral nmem)
  let afterMembers = s18ManifestHeaderLen + 4 * fromIntegral nmem
  nrevRaw <- u32At "s18-crl" bytes afterMembers
  if fromIntegral nrevRaw > maxCrlEntries18
    then s18Fail "s18-crl" 0 (fromIntegral nrevRaw) "manifest revocation count exceeds the CRL bound"
    else Right ()
  revoked <- readU32List "s18-crl" bytes (afterMembers + 4) (fromIntegral nrevRaw)
  let afterRevoked = afterMembers + 4 + 4 * fromIntegral nrevRaw
  nsigRaw <- u32At "s18-sig" bytes afterRevoked
  if fromIntegral nsigRaw > maxQuorumSigs18
    then s18Fail "s18-sig" 0 (fromIntegral nsigRaw) "manifest signature count exceeds the quorum bound"
    else Right ()
  sigs <- readSigs bytes (afterRevoked + 4) (fromIntegral nsigRaw)
  let endOff = afterRevoked + 4 + fromIntegral nsigRaw * 36
  if endOff == B.length bytes
    then Right ()
    else s18Fail "s18-length" (fromIntegral endOff) (fromIntegral (B.length bytes)) "manifest has trailing garbage"
  root <- mkTrustRoot epoch gen quorumK members validFrom validTo
  let crl = SignedCrl epoch revoked sigs
  verifyCrl root crl
  return (root, crl)

-- | Read @count@ little-endian @u32@ values from an offset.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
readU32List :: String -> B.ByteString -> Int -> Int -> Either Slice18Error [Word32]
readU32List section bytes off count = go 0
  where
    go idx
      | idx >= count = Right []
      | otherwise = do
          value <- u32At section bytes (off + 4 * idx)
          rest <- go (idx + 1)
          return (value : rest)

-- | Read @count@ @(signer, 32-byte tag)@ records from an offset.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
readSigs :: B.ByteString -> Int -> Int -> Either Slice18Error [QuorumSig]
readSigs bytes off count = go 0
  where
    go idx
      | idx >= count = Right []
      | otherwise = do
          signer <- u32At "s18-sig" bytes (off + 36 * idx)
          tag <- takeAt "s18-sig" bytes (off + 36 * idx + 4) 32
          rest <- go (idx + 1)
          return (QuorumSig signer tag : rest)

-- | Single-byte probe kept to pin the one-byte bounds-check path.
-- See Note [PkgCas Slice 18 Quorum Trust Chains].
probeByte :: B.ByteString -> Int -> Either Slice18Error Word8
probeByte bytes off = byteAt "s18-manifest" bytes off
