-- SPDX-License-Identifier: Apache-2.0
-- | Content-addressed on-disk+in-memory SCC build store.
--
-- Each full-graph value SCC lowered by 'DeclSccToMstg' is cached under a
-- content key @(H_sem, H_mstg, TargetId, ArtifactABI)@:
--
-- * @H_sem@ is the canonical surface hash ('DeclSccToMstg.sccHsem'),
-- * @H_mstg@ is the canonical lowered-bind hash
--   ('DeclSccToMstg.sccHmstg'),
-- * @TargetId@ is the full 'INV-COMP-003' target identity, and
-- * @ArtifactABI@ is the layered stamp from 'ArtifactAbi' with a
--   per-SCC exported-interface layer derived from the SCC key and both
--   content hashes ('sccArtifactAbi').
--
-- Required semantics:
--
-- * @--reuse-abi@: an unrelated 'BackendPassEpoch' change causes zero
--   re-typechecks and zero re-emits. The epoch never feeds the store
--   digest ('storeKeyDigest') or any equality used here, mirroring
--   'AbiReusePlanner.ModeReuseAbi'.
-- * @--regen-codegen@: on an epoch change with matching wire schema,
--   'RegenBackendFromMstg' regenerates only backend artifacts from the
--   cached 'MstgModule' via 'regenBackend'. No re-parse, no re-typecheck:
--   the cached module is the only input.
-- * Selective downstream-cone invalidation: a one-leaf edit changes only
--   that leaf's @(H_sem, H_mstg)@, so only its digest misses; every
--   transitive dependent is recompiled via 'downstreamCone' while
--   unaffected SCCs reuse their binaries byte-for-byte.
-- * File-split invariance: 'DeclSccToMstg' names every global identity
--   and canonical encoding by occurrence name only, so moving a
--   declaration across files preserves @H_sem@, @H_mstg@, the store
--   digest, and every cached binary byte.
-- * A @CallingAndClosureLayoutABI@ mismatch fails closed: 'planUnitReuse'
--   deterministically invalidates stale artifacts ('RecompileScc'), and
--   'linkCheckedEntries' refuses to link them ('AbiMismatch') on a
--   @--reuse-abi@ link instead of silently reusing them.
--
-- Hashing goes only through 'MstgCasHasher' (OS crypto) and the
-- 'ArtifactAbi' layer hashes built on it; no hand-written SHA-256
-- anywhere. Disk persistence is pure bytes ('freezeEntry',
-- 'wrapEntryForDisk', 'loadEntryFromDiskBytes'); the caller performs
-- file IO. Only @base@, @bytestring@ and @containers@ are used
-- (INV-COMP-006): no @.hs-boot@, no Python, no @clang@\/@javac@
-- invocation, and this module never shells out to @ghc@ or @java@.
module DeclSccAbiCasStore
  ( TargetId
  , SccStoreKey (..)
  , SccCacheEntry (..)
  , SccCasStore (..)
  , SccReuseAction (..)
  , SccReusePlan (..)
  , emptyStore
  , storeKeyFor
  , sccArtifactAbi
  , storeKeyDigest
  , storePathFor
  , sccFragmentModule
  , insertFreshEntry
  , insertEntry
  , lookupEntry
  , entryMatchesKey
  , planUnitReuse
  , downstreamCone
  , regenBackend
  , linkCheckedEntries
  , freezeEntry
  , thawEntry
  , verifyEntryDigest
  , wrapEntryForDisk
  , loadEntryFromDiskBytes
  , countReuse
  , countRecompile
  , countRegen
  ) where

import Data.Bits (shiftR)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word32)
import qualified Data.ByteString as B

import AbiReusePlanner (ReuseMode (..))
import qualified AbiReusePlanner as Planner
import qualified ArtifactAbi as ABI
import DeclSccToMstg (SccWork (..))
import MstgAst (MstgItem (..), MstgModule (..), mstgVersion)
import qualified MstgCodec as Codec
import qualified MstgCasHasher as Cas

-- ------------------------------------------------------------ key

-- | Full 'INV-COMP-003' target identity carried by every store key.
type TargetId = ABI.TargetProfileId

-- | Content key of one cached SCC: the SCC label plus its @H_sem@ and
-- @H_mstg@ digests, the target identity, and the per-SCC layered stamp.
-- Occurrence-name-only encodings upstream make this key file-split
-- invariant by construction.
data SccStoreKey = SccStoreKey
  { skScc :: String
  , skHsem :: String
  , skHmstg :: String
  , skTarget :: TargetId
  , skAbi :: ABI.ArtifactABI
  } deriving (Eq, Show)

-- | One cached SCC: its content key, key digest, per-SCC 'MstgModule'
-- fragment, and emitted backend blobs by backend lane.
data SccCacheEntry = SccCacheEntry
  { sceKey :: SccStoreKey
  , sceDigest :: String
  , sceModule :: MstgModule
  , sceBackend :: Map ABI.TargetBackend B.ByteString
  } deriving (Eq, Show)

-- | In-memory CAS: key digest ('storeKeyDigest') to entry.
newtype SccCasStore = SccCasStore
  { unSccStore :: Map String SccCacheEntry
  } deriving (Eq, Show)

-- | Per-SCC rebuild decision for one unit build.
data SccReuseAction
  = ReuseBinary
  | RegenBackendFromMstg
  | RecompileScc
  deriving (Eq, Show)

-- | Reuse plan for one unit build, keyed by SCC label ('swKey').
newtype SccReusePlan = SccReusePlan
  { unSccReusePlan :: Map String SccReuseAction
  } deriving (Eq, Show)

-- | The empty in-memory store.
emptyStore :: SccCasStore
emptyStore = SccCasStore Map.empty

-- | Per-SCC layered stamp: the compiler-global stamp with the
-- exported-interface layer re-derived from this SCC's key and content
-- hashes (via 'ArtifactAbi.exportedInterfaceHash', OS crypto
-- underneath). Global layers (wire, calling\/closure, RTS) pass
-- through untouched.
sccArtifactAbi :: SccWork -> ABI.ArtifactABI -> ABI.ArtifactABI
sccArtifactAbi work globalAbi =
  globalAbi
    { ABI.abiExportedInterfaceHash =
        ABI.exportedInterfaceHash [swKey work, swHsem work, swHmstg work]
    }

-- | Build the content key of one lowered SCC work item.
storeKeyFor :: SccWork -> TargetId -> ABI.ArtifactABI -> SccStoreKey
storeKeyFor work target globalAbi =
  SccStoreKey
    { skScc = swKey work
    , skHsem = swHsem work
    , skHmstg = swHmstg work
    , skTarget = target
    , skAbi = sccArtifactAbi work globalAbi
    }

-- | Canonical target-identity descriptor lines.
targetParts :: TargetId -> [String]
targetParts target =
  [ ABI.tpGhcSource target
  , ABI.backendName (ABI.tpBackend target)
  , bitsPart
  , purityPart
  ]
  where
    bitsPart = case ABI.tpBits target of
      ABI.Bits64 -> "64"
      ABI.Bits32 -> "32"
    purityPart = case ABI.tpPurity target of
      ABI.ProfilePure -> "pure"
      ABI.ProfileNativeFFI -> "native-ffi"

-- | Hex content digest of a store key: one OS-crypto SHA-256
-- ('MstgCasHasher.hashRaw') over length-prefixed canonical parts. The
-- optimization epoch is deliberately excluded, so an unrelated epoch
-- bump keeps every digest (and every cached binary) valid under
-- @--reuse-abi@; the per-SCC interface layer is included, so an
-- interface change deterministically misses.
storeKeyDigest :: SccStoreKey -> String
storeKeyDigest key = Cas.hashToHex (Cas.hashRaw (B.concat (map frame parts)))
  where
    abi = skAbi key
    parts =
      [ skScc key
      , skHsem key
      , skHmstg key
      ]
        ++ targetParts (skTarget key)
        ++ map
          ABI.toHex
          [ ABI.abiWireSchemaHash abi
          , ABI.abiCallingAndClosureHash abi
          , ABI.abiRtsAndPrimopHash abi
          , ABI.abiExportedInterfaceHash abi
          ]
    frame s =
      let bs = ABI.utf8Bytes s
       in putU32 (fromIntegral (B.length bs)) `B.append` bs

-- | On-disk envelope path for an entry under a store root directory.
storePathFor :: FilePath -> SccCacheEntry -> FilePath
storePathFor root entry = root ++ "/scc-" ++ sceDigest entry ++ ".gabi"

-- | Per-SCC 'MstgModule' fragment cached for @--regen-codegen@: one
-- recursive-flagged bind group over this SCC's lowered bindings, with
-- the same fixed header conventions as 'DeclSccToMstg.compileDeclUnit'.
sccFragmentModule :: SccWork -> MstgModule
sccFragmentModule work =
  MstgModule
    { mstgUnit = "declscc"
    , mstgName = swKey work
    , mstgTarget = "declscc-mstg-3.0"
    , mstgJstgVersion = mstgVersion
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = []
    , mstgTyCons = []
    , mstgExternals = []
    , mstgItems = [MBindGroup (length (swBinds work) > 1) (swBinds work)]
    }

-- | Build a fresh cache entry for one lowered SCC work item.
insertFreshEntry ::
  SccWork
  -> TargetId
  -> ABI.ArtifactABI
  -> Map ABI.TargetBackend B.ByteString
  -> SccCacheEntry
insertFreshEntry work target globalAbi blobs =
  let key = storeKeyFor work target globalAbi
   in SccCacheEntry
        { sceKey = key
        , sceDigest = storeKeyDigest key
        , sceModule = sccFragmentModule work
        , sceBackend = blobs
        }

-- | Insert an entry into the in-memory store (keyed by recomputed
-- digest, so a stale 'sceDigest' can never misaddress the entry).
insertEntry :: SccCacheEntry -> SccCasStore -> SccCasStore
insertEntry entry (SccCasStore entries) =
  SccCasStore (Map.insert (storeKeyDigest (sceKey entry)) entry entries)

-- | Look an entry up by content key. A digest hit additionally
-- re-checks the stored digest against the entry key (refusing corrupt
-- index rows whose digest no longer matches, per INV-COMP-008) plus
-- target identity, global ABI layers and the per-SCC interface layer,
-- failing closed on any mismatch. This is where the 'verifyEntryDigest'
-- recheck is enforced on the trust path: a tampered in-memory or
-- on-disk row becomes a miss (and therefore a recompile) instead of a
-- silently trusted hit.
lookupEntry :: SccStoreKey -> SccCasStore -> Maybe SccCacheEntry
lookupEntry key (SccCasStore entries) =
  case Map.lookup (storeKeyDigest key) entries of
    Just entry
      | sceDigest entry == storeKeyDigest (sceKey entry)
      , entryMatchesKey key entry -> Just entry
    _ -> Nothing

-- | Explicit key compatibility: target identity, the three global ABI
-- layers ('ArtifactAbi.sameAbiLayers') and the per-SCC exported
-- interface agree. Epoch and compiler-binary identity are ignored, as
-- with 'AbiReusePlanner.ModeReuseAbi'.
entryMatchesKey :: SccStoreKey -> SccCacheEntry -> Bool
entryMatchesKey key entry =
  skTarget stored == skTarget key
    && ABI.sameAbiLayers (skAbi stored) (skAbi key)
    && ABI.abiExportedInterfaceHash (skAbi stored)
      == ABI.abiExportedInterfaceHash (skAbi key)
  where
    stored = sceKey entry

-- ------------------------------------------------------------ reuse plan

-- | Transitive reverse-dependency cone of a seed set (including the
-- seeds): every SCC that directly or transitively depends on a changed
-- SCC. This is the selective-invalidation cone: a one-leaf edit
-- recompiles exactly its cone, nothing else.
downstreamCone :: Planner.DependencyGraph -> Set String -> Set String
downstreamCone graph changed =
  Planner.transitiveCone (Planner.reverseDependents graph) changed

-- | Plan one unit build over the SCC dependency graph (@swKey@ nodes,
-- direct dependencies as edges). A changed leaf is exactly the set of
-- SCCs whose content key misses the store or fails the layer check; its
-- downstream cone recompiles while every other SCC reuses or
-- regenerates:
--
-- * 'ModeReuseAbi': hits reuse binaries with zero re-typechecks and
--   zero re-emits, even across an unrelated epoch change.
-- * 'ModeRegenCodegen': hits regenerate backend artifacts from cached
--   'MstgModule's ('RegenBackendFromMstg'); no re-parse, no re-typecheck.
-- * 'ModeStrictLegacy': the CAS is bypassed and every SCC recompiles,
--   matching legacy full-rebuild semantics.
--
-- A calling\/closure layer change deterministically invalidates: the
-- stale entry fails 'entryMatchesKey', joins the changed set, and its
-- whole cone recompiles.
planUnitReuse ::
  ReuseMode
  -> TargetId
  -> ABI.ArtifactABI
  -> Planner.DependencyGraph
  -> [SccWork]
  -> SccCasStore
  -> SccReusePlan
planUnitReuse mode target globalAbi graph works store =
  SccReusePlan (Map.fromList (map decide works))
  where
    keyed :: [(String, SccStoreKey)]
    keyed = [(swKey work, storeKeyFor work target globalAbi) | work <- works]
    hit :: SccStoreKey -> Bool
    hit key = case lookupEntry key store of
      Just _ -> True
      Nothing -> False
    changed :: Set String
    changed =
      Set.fromList [label | (label, key) <- keyed, not (hit key)]
    cone :: Set String
    cone = downstreamCone graph changed
    decide :: SccWork -> (String, SccReuseAction)
    decide work
      | mode == ModeStrictLegacy = (swKey work, RecompileScc)
      | swKey work `Set.member` cone = (swKey work, RecompileScc)
      | otherwise = case mode of
          ModeReuseAbi -> (swKey work, ReuseBinary)
          ModeRegenCodegen -> (swKey work, RegenBackendFromMstg)
          ModeStrictLegacy -> (swKey work, RecompileScc)

-- | Regenerate one backend lane from the cached 'MstgModule' fragment:
-- the emitter runs over cached IR only, so there is no re-parse and no
-- re-typecheck by construction. The regenerated blob replaces any
-- previous blob for that lane.
regenBackend ::
  (MstgModule -> ABI.TargetBackend -> B.ByteString)
  -> ABI.TargetBackend
  -> SccCacheEntry
  -> SccCacheEntry
regenBackend emit lane entry =
  entry
    { sceBackend =
        Map.insert lane (emit (sceModule entry) lane) (sceBackend entry)
    }

-- | Fail-closed @--reuse-abi@ link of cached entries against the
-- current stamp: every entry must satisfy
-- 'ArtifactAbi.checkModuleLinkCompatible' (global layers plus the
-- exact per-SCC exported interface). A calling\/closure mismatch is
-- refused as 'AbiMismatch', never silently reused.
linkCheckedEntries ::
  ABI.ArtifactABI -> [SccCacheEntry] -> Either ABI.AbiMismatch [MstgModule]
linkCheckedEntries expected = mapM checkOne
  where
    checkOne :: SccCacheEntry -> Either ABI.AbiMismatch MstgModule
    checkOne entry =
      case ABI.checkModuleLinkCompatible expected (skAbi (sceKey entry)) of
        Left mismatch -> Left mismatch
        Right () -> Right (sceModule entry)

-- | Count planned binary reuses.
countReuse :: SccReusePlan -> Int
countReuse = countAction ReuseBinary

-- | Count planned source recompiles.
countRecompile :: SccReusePlan -> Int
countRecompile = countAction RecompileScc

-- | Count planned backend regenerations from cached IR.
countRegen :: SccReusePlan -> Int
countRegen = countAction RegenBackendFromMstg

-- | Count planned occurrences of one action: total strict walk over the
-- plan values (the total replacement for the strict container fold).
-- Identical counts on every input; the accumulator is forced at each
-- step so no thunks accumulate.
countAction :: SccReuseAction -> SccReusePlan -> Int
countAction action (SccReusePlan actions) = go 0 (Map.elems actions)
  where
    go acc [] = acc
    go acc (assigned : rest) =
      let acc2 = if assigned == action then acc + 1 else acc
       in acc2 `seq` go acc2 rest

-- ------------------------------------------------------------ on-disk envelope

-- | Big-endian 32-bit length prefix (binary framing only; every digest
-- this module handles comes from 'MstgCasHasher' or 'ArtifactAbi').
putU32 :: Word32 -> B.ByteString
putU32 word =
  B.pack
    [ fromIntegral (word `shiftR` 24)
    , fromIntegral (word `shiftR` 16)
    , fromIntegral (word `shiftR` 8)
    , fromIntegral word
    ]

-- | Latin-1 byte\/char codec for length-prefixed names. Occurrence
-- keys, hex digests and backend names are ASCII in practice; latin-1
-- keeps the codec a lossless byte round-trip regardless.
encodeName :: String -> B.ByteString
encodeName = B.pack . map (fromIntegral . fromEnum)

decodeName :: B.ByteString -> String
decodeName = map (toEnum . fromIntegral) . B.unpack

-- | Take a big-endian 32-bit prefix, refusing truncation.
takeU32 :: B.ByteString -> Either String (Word32, B.ByteString)
takeU32 input
  | B.length input < 4 = Left "DeclSccAbiCasStore: truncated u32 prefix"
  | otherwise =
      let b0 = fromIntegral (B.index input 0) :: Word32
          b1 = fromIntegral (B.index input 1) :: Word32
          b2 = fromIntegral (B.index input 2) :: Word32
          b3 = fromIntegral (B.index input 3) :: Word32
       in Right (b0 * 16777216 + b1 * 65536 + b2 * 256 + b3, B.drop 4 input)

-- | Take @n@ bytes, refusing truncation.
takeBytes :: Int -> B.ByteString -> Either String (B.ByteString, B.ByteString)
takeBytes count input
  | B.length input < count =
      Left
        ( "DeclSccAbiCasStore: truncated field (need "
            ++ show count
            ++ " bytes, have "
            ++ show (B.length input)
            ++ ")"
        )
  | otherwise = Right (B.take count input, B.drop count input)

-- | Frame one name with a 32-bit length prefix.
frameName :: String -> B.ByteString
frameName s =
  let bs = encodeName s
   in putU32 (fromIntegral (B.length bs)) `B.append` bs

-- | Parse one length-prefixed name.
takeName :: B.ByteString -> Either String (String, B.ByteString)
takeName input = do
  (len, rest0) <- takeU32 input
  (bs, rest1) <- takeBytes (fromIntegral len) rest0
  Right (decodeName bs, rest1)

-- | Frame opaque bytes with a 32-bit length prefix.
frameBytes :: B.ByteString -> B.ByteString
frameBytes bs = putU32 (fromIntegral (B.length bs)) `B.append` bs

-- | Parse length-prefixed opaque bytes.
takeFramed :: B.ByteString -> Either String (B.ByteString, B.ByteString)
takeFramed input = do
  (len, rest0) <- takeU32 input
  takeBytes (fromIntegral len) rest0

-- | Canonical backend lane name, mirroring 'ArtifactAbi.backendName'.
laneName :: ABI.TargetBackend -> String
laneName = ABI.backendName

-- | Parse a canonical backend lane name, refusing unknown lanes loudly.
laneFromName :: String -> Either String ABI.TargetBackend
laneFromName name = case name of
  "jvm25" -> Right ABI.TargetJvm25
  "clr10" -> Right ABI.TargetClr10
  "llvmbc" -> Right ABI.TargetLlvmBc
  "native-arm64" -> Right ABI.TargetNativeArm64
  "native-x86_64" -> Right ABI.TargetNativeX86_64
  "native-arm32" -> Right ABI.TargetNativeArm32
  _ -> Left ("DeclSccAbiCasStore: unknown backend lane " ++ show name)

-- | Deterministic entry payload (no envelope):
--
-- @
-- sccName <> hsem <> hmstg <> abiHeader <> module <> blobs
-- @
--
-- where names and blobs are 32-bit length-prefixed, @abiHeader@ is the
-- 'ArtifactAbi.encodeAbiHeader' encoding of the per-SCC stamp (parsed
-- back with 'ArtifactAbi.decodeAbiHeader'), @module@ is the
-- 'MstgCodec.freezeBinary' encoding of the cached fragment, and
-- @blobs@ is @u32(count) <> [laneName <> blob]*@. File-split
-- invariance is preserved: the payload derives only from
-- occurrence-keyed content, never from file layout.
freezeEntry :: SccCacheEntry -> B.ByteString
freezeEntry entry =
  B.concat
    ( [ frameName (skScc key)
      , frameName (skHsem key)
      , frameName (skHmstg key)
      , ABI.encodeAbiHeader (skAbi key)
      , frameBytes (Codec.freezeBinary (sceModule entry))
      , putU32 (fromIntegral (Map.size (sceBackend entry)))
      ]
        ++ concatMap
          frameBlob
          (Map.toList (sceBackend entry))
    )
  where
    key = sceKey entry
    frameBlob (lane, blob) = [frameName (laneName lane), frameBytes blob]

-- | Parse 'freezeEntry' output back, thawing the cached fragment with
-- 'MstgCodec.thawBinary'. Refuses truncated input, unknown backend
-- lanes, undecodable modules, and trailing bytes past the blob table
-- loudly: a frozen entry is an exact byte image, so any suffix is a
-- corrupt index row, never an extension.
thawEntry :: B.ByteString -> Either String SccCacheEntry
thawEntry input = do
  (scc, rest0) <- takeName input
  (hsem, rest1) <- takeName rest0
  (hmstg, rest2) <- takeName rest1
  (abi, rest3) <- ABI.decodeAbiHeader rest2
  (moduleBytes, rest4) <- takeFramed rest3
  fragment <- Codec.thawBinary moduleBytes
  (blobs, rest5) <- takeBlobs rest4
  let key =
        SccStoreKey
          { skScc = scc
          , skHsem = hsem
          , skHmstg = hmstg
          , skTarget = ABI.abiTarget abi
          , skAbi = abi
          }
  if B.null rest5
    then
      Right
        SccCacheEntry
          { sceKey = key
          , sceDigest = storeKeyDigest key
          , sceModule = fragment
          , sceBackend = blobs
          }
    else Left "DeclSccAbiCasStore: trailing bytes after entry blobs (refusing corrupt index)"
  where
    takeBlobs :: B.ByteString -> Either String (Map ABI.TargetBackend B.ByteString, B.ByteString)
    takeBlobs bytes = do
      (count, rest0) <- takeU32 bytes
      go (fromIntegral count) rest0 Map.empty
    go ::
      Int
      -> B.ByteString
      -> Map ABI.TargetBackend B.ByteString
      -> Either String (Map ABI.TargetBackend B.ByteString, B.ByteString)
    go 0 bytes acc = Right (acc, bytes)
    go n bytes acc = do
      (name, rest0) <- takeName bytes
      lane <- laneFromName name
      (blob, rest1) <- takeFramed rest0
      go (n - 1) rest1 (Map.insert lane blob acc)

-- | Fail-closed digest recheck: recompute the content digest of the
-- entry's key and require it to equal the stored digest, then require
-- the key to match itself ('entryMatchesKey'). Any in-memory or
-- on-disk tampering with @H_sem@, @H_mstg@, the target identity, or a
-- global\/per-SCC ABI layer is refused loudly instead of addressing or
-- linking a suspect entry. The granular declaration cutoff reuses this
-- recheck before trusting a cached cone member, and 'lookupEntry'
-- enforces it on the store trust path, so a digest-corrupt row is a
-- miss (hence a recompile) rather than a trusted hit.
-- See Note [Granular Decl-SCC Cutoff] in 'DeclSccGranularCutoff'.
verifyEntryDigest :: SccCacheEntry -> Either String ()
verifyEntryDigest entry
  | sceDigest entry /= storeKeyDigest (sceKey entry) =
      Left "DeclSccAbiCasStore: entry digest mismatch (tampered content key)"
  | not (entryMatchesKey (sceKey entry) entry) =
      Left "DeclSccAbiCasStore: entry key mismatch (tampered target or ABI stamp)"
  | otherwise = Right ()

-- | Wrap an entry for disk with its per-SCC stamp
-- ('ArtifactAbi.wrapArtifactWithAbi'): header, payload length, payload,
-- payload SHA-256. The envelope refuses oversized payloads loudly.
wrapEntryForDisk :: SccCacheEntry -> Either String B.ByteString
wrapEntryForDisk entry =
  ABI.wrapArtifactWithAbi (skAbi (sceKey entry)) (freezeEntry entry)

-- | Load an entry from envelope bytes, verifying payload SHA-256
-- integrity ('ArtifactAbi.unwrapArtifactWithAbi') and requiring the
-- envelope stamp to equal the entry's embedded per-SCC stamp.
loadEntryFromDiskBytes :: B.ByteString -> Either String SccCacheEntry
loadEntryFromDiskBytes bytes = do
  (abi, payload) <- ABI.unwrapArtifactWithAbi bytes
  entry <- thawEntry payload
  if skAbi (sceKey entry) == abi
    then Right entry
    else Left "DeclSccAbiCasStore: envelope stamp differs from entry stamp"
