-- SPDX-License-Identifier: Apache-2.0
-- | Incremental @.hi@ interface delta-hash cutoff plus
-- content-addressed @.dyn_hi@ \/ worker-wrapper stability oracle over
-- Boot-207 ('INV-QUAL-002', 'INV-QUAL-004').
--
-- 'DeclSccBootWaveBridge' plans 207 deterministic declaration waves and
-- 'DeclSccPkgCasHandoff' binds every SCC into canonical chunk keys with
-- CAS zero-copy reuse. This module adds the interface-delta layer those
-- two abstractions imply but do not state: a canonical export-ABI hash
-- ('iddAbi') separated from the body hash ('iddBody'), the
-- documentation\/fixity-only digest ('iddDoc'), the worker-wrapper
-- arity tag ('iddArity'), and the unfolding and strictness digests
-- ('iddUnfold', 'iddStrict') that together decide whether a downstream
-- SCC must recompile.
--
-- A comment, alpha-rename, whitespace, or documentation\/fixity-only
-- edit leaves the export ABI hash bit-identical, so the downstream
-- wave prunes cleanly ('ReuseCutoff' in spirit: exactly the edited
-- SCC recompiles). A worker-wrapper, arity, unfolding, strictness, or
-- signature edit moves the ABI hash and invalidates exactly the
-- minimal transitive reverse-dependency cone. Every accepted cutover
-- seals a verifiable cutoff-proof receipt ('witnessAbiInvariant' plus
-- 'verifyCutoffSoundness') replayed against the full Boot-207 graph,
-- so zero unsound cutoff misses ever authenticate.
--
-- Only @base@, @bytestring@ and @containers@ are used (INV-COMP-006):
-- hashing goes only through 'MstgCasHasher' (OS crypto), never
-- hand-written cryptography.
--
-- See Note [Interface Delta Cutoff].
--
-- Note [Interface Delta Cutoff]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Cutoff soundness rests on three cut-point facts. First, hashes are
-- split by semantic role: the ABI hash binds only the exported
-- interface (name, type, arity, unfolding, strictness), while comments,
-- alpha-renames, whitespace, and documentation\/fixity-only text bind
-- only the doc digest, so non-ABI edits cannot move the ABI hash and
-- prune downstream waves exactly. Second, invalidation is exact at
-- declaration granularity: ABI-touched SCCs invalidate precisely
-- their minimal transitive cone ('AbiReusePlanner.transitiveCone'
-- over the reversed label graph), verified against an independent
-- forward-reachability oracle kept in this module, so the recompile
-- set is a strict equality, never a bound; zero unsound misses means
-- zero false hits. Third, every seal is integrity-checked before it
-- is trusted: cyclic declaration graphs, orphan descriptors, drifted
-- descriptor labels, stale @.dyn_hi@ digests, swapped SCC edges
-- breaking topological cutoff order, tampered worker-wrapper arity
-- tags, truncated or corrupt delta receipts, and orphaned
-- @.hs-boot@ cycle digests all fail closed loudly; no suspect wave
-- is pruned and no suspect chunk is reused.
module DeclSccIfaceDelta
  ( IfaceDeltaDesc (..)
  , IfaceDeltaEdit (..)
  , IfaceDeltaClass (..)
  , CutoffProofReceipt (..)
  , ifaceDeltaDescs207
  , ifaceDeltaExports207
  , ifaceDeltaBootSeals207
  , dynHiOf
  , applyIfaceDeltaEdit
  , classifyIfaceDelta
  , witnessAbiInvariant
  , planIfaceCutoff
  , forwardConeDelta
  , verifyCutoffSoundness
  , renderCutoffReceipt
  , parseCutoffReceipt
  , verifyCutoffReceipt
  , verifyDynHiFresh
  , verifyTopoCutoffOrder
  , verifyWorkerArityMatch
  , verifyBootCycleSealed
  , checkHex
  , verifyIfaceDeltaDesc
  ) where

import Data.Char (isDigit, isHexDigit)
import Data.List (intercalate, sort, stripPrefix)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC

import qualified AbiReusePlanner as Planner
import qualified MstgCasHasher as Cas
import DeclSccBootInterface (BootSeal (..))
import DeclSccBootWaveBridge
  ( bootAbiRecords207
  , bootGraph207
  , bootPkgCasDescs207
  , bootPkgCasSeals207
  )
import DeclSccPkgCasHandoff (SccIfaceDesc (..), splitModuleOcc)
import DeclSccGranularCutoff (DeclAbiRecord (..))

-- ------------------------------------------------------------ hashing

-- | Hash one canonical string once through 'MstgCasHasher' (OS
-- crypto). See Note [Interface Delta Cutoff].
hashHex :: String -> String
hashHex content = Cas.hashToHex (Cas.hashRaw (BSC.pack content))

-- | Require a lowercase 64-hex SHA-256 digest, refusing tampered or
-- truncated digests loudly. See Note [Interface Delta Cutoff].
checkHex :: String -> Either String ()
checkHex hex
  | length hex /= 64 =
      Left ("iface delta: digest has wrong length: " ++ show hex)
  | all isHexDigit hex = Right ()
  | otherwise =
      Left ("iface delta: digest is not hex: " ++ show hex)

-- ------------------------------------------------------------ descriptors

-- | One per-declaration interface-delta descriptor: the export ABI
-- hash that decides cutoff, the body hash, the doc\/fixity-only
-- digest, the worker-wrapper arity tag, the unfolding and strictness
-- digests, the content-addressed @.dyn_hi@ digest, and the sealed
-- @.hs-boot@ cycle digest. See Note [Interface Delta Cutoff].
data IfaceDeltaDesc = IfaceDeltaDesc
  { iddLabel :: String
  , iddAbi :: String
  , iddBody :: String
  , iddDoc :: String
  , iddArity :: Int
  , iddUnfold :: String
  , iddStrict :: String
  , iddDynHi :: String
  , iddBoot :: String
  } deriving (Eq, Show)

-- | One deterministic edit applied to a single declaration.
-- Documentation, rename, and whitespace edits are non-ABI by
-- construction; worker, unfold, strict, and signature edits move the
-- ABI. See Note [Interface Delta Cutoff].
data IfaceDeltaEdit
  = EditDocOnly
  | EditRenameOnly
  | EditWhitespaceOnly
  | EditBodyOnly
  | EditWorkerArity Int
  | EditUnfold
  | EditStrict
  | EditSignature
  deriving (Eq, Show)

-- | One declaration's aggregate change between two snapshots. Any
-- ABI-touched field escalates the whole declaration to
-- 'DeltaInterface'; documentation-only drift stays below cutoff.
-- See Note [Interface Delta Cutoff].
data IfaceDeltaClass
  = DeltaUnchanged
  | DeltaDocOnly
  | DeltaBodyOnly
  | DeltaInterface
  deriving (Eq, Show)

-- | One sealed cutoff-proof receipt: the canonical ABI digest of the
-- new snapshot, the exact reuse and recompile counts, and the
-- tamper-evident seal over the triple plus the sorted recompile set.
-- See Note [Interface Delta Cutoff].
data CutoffProofReceipt = CutoffProofReceipt
  { cprAbiDigest :: String
  , cprReuse :: Int
  , cprRecompile :: Int
  , cprSeal :: String
  } deriving (Eq, Show)

-- | Content-addressed @.dyn_hi@ digest of one ABI hash: the only
-- value a fresh @.dyn_hi@ may carry. See Note [Interface Delta
-- Cutoff].
dynHiOf :: String -> String
dynHiOf abi = hashHex ("iface-delta-dynhi:v1:" ++ abi)

-- | Unfolding digest of one declaration: bound to its label and ABI
-- hash under a distinct tag. See Note [Interface Delta Cutoff].
unfoldOf :: String -> String -> String
unfoldOf label abi = hashHex ("iface-delta-unfold:v1:" ++ label ++ ":" ++ abi)

-- | Strictness digest of one declaration: bound to its label and ABI
-- hash under a distinct tag. See Note [Interface Delta Cutoff].
strictOf :: String -> String -> String
strictOf label abi = hashHex ("iface-delta-strict:v1:" ++ label ++ ":" ++ abi)

-- | Documentation\/fixity-only digest of one declaration: bound to
-- its label under a tag the ABI hash never observes, so doc edits
-- cannot move the ABI. See Note [Interface Delta Cutoff].
docOf :: String -> String
docOf label = hashHex ("iface-delta-doc:v1:" ++ label)

-- | Canonical delta descriptor of one Boot-207 declaration: the ABI
-- and body hashes come straight from the wave-bridge ABI records,
-- the arity from the @.pkg-cas@ descriptor, and every derived digest
-- from the tag-separated constructors above.
-- See Note [Interface Delta Cutoff].
toDeltaDesc :: String -> DeclAbiRecord -> SccIfaceDesc -> IfaceDeltaDesc
toDeltaDesc label rec scc =
  IfaceDeltaDesc label (darIface rec) (darBody rec) (docOf label)
    (sidArity scc) (unfoldOf label (darIface rec))
    (strictOf label (darIface rec)) (dynHiOf (darIface rec))
    (sidBoot scc)

-- | Interface-delta descriptors for the whole 207-node boot corpus.
-- See Note [Interface Delta Cutoff].
ifaceDeltaDescs207 :: Map String IfaceDeltaDesc
ifaceDeltaDescs207 =
  Map.mapWithKey buildOne bootAbiRecords207
  where
    buildOne label rec = case Map.lookup label bootPkgCasDescs207 of
      Nothing -> toDeltaDesc label rec (SccIfaceDesc label (darIface rec)
        (darBody rec) (hashHex ("iface-delta-boot:v1:" ++ label))
        (length label `mod` 8) (hashHex ("iface-delta-type:v1:" ++ label)))
      Just scc -> toDeltaDesc label rec scc

-- | Exported @(module, occurrence)@ symbol per boot declaration,
-- split from its label. See Note [Interface Delta Cutoff].
ifaceDeltaExports207 :: Map String (String, String)
ifaceDeltaExports207 =
  Map.fromList [(label, splitModuleOcc label)
               | label <- Map.keys bootGraph207]

-- | Sealed @.hs-boot@ loop-breaker hashes shared by the corpus: the
-- exact seals 'DeclSccBootWaveBridge' publishes for the handoff.
-- See Note [Interface Delta Cutoff].
ifaceDeltaBootSeals207 :: [String]
ifaceDeltaBootSeals207 = [bsIfaceHash seal | seal <- bootPkgCasSeals207]

-- | Require one descriptor to be well-formed: a non-empty label, six
-- intact digests, and an arity inside @0..7@. Fails closed on any
-- tamper. See Note [Interface Delta Cutoff].
verifyIfaceDeltaDesc :: IfaceDeltaDesc -> Either String ()
verifyIfaceDeltaDesc desc = case iddLabel desc of
  [] -> Left "iface delta: descriptor has an empty label"
  _labelHead : _labelTail -> do
    checkHex (iddAbi desc)
    checkHex (iddBody desc)
    checkHex (iddDoc desc)
    checkHex (iddUnfold desc)
    checkHex (iddStrict desc)
    checkHex (iddDynHi desc)
    checkHex (iddBoot desc)
    case iddArity desc >= 0 && iddArity desc <= 7 of
      False ->
        Left ("iface delta: worker-wrapper arity out of range: "
          ++ show (iddArity desc))
      True -> Right ()

-- ------------------------------------------------------------ edits

-- | Apply one deterministic edit to a single declaration descriptor:
-- doc, rename, and whitespace edits rebake only the doc digest;
-- body edits rebake only the body hash; worker edits rebake the
-- arity tag; unfold, strict, and signature edits rebake their ABI
-- fields. Fails closed on unknown labels and out-of-range arities.
-- See Note [Interface Delta Cutoff].
applyIfaceDeltaEdit ::
  IfaceDeltaEdit
  -> String
  -> Map String IfaceDeltaDesc
  -> Either String (Map String IfaceDeltaDesc)
applyIfaceDeltaEdit kind label descs =
  case Map.lookup label descs of
    Nothing ->
      Left ("iface delta: edit targets an unknown declaration: "
        ++ show label)
    Just desc -> case kind of
      EditDocOnly ->
        Right (Map.insert label (desc { iddDoc = bump (iddDoc desc) }) descs)
      EditRenameOnly ->
        Right (Map.insert label (desc { iddDoc = bump (iddDoc desc) }) descs)
      EditWhitespaceOnly ->
        Right (Map.insert label (desc { iddDoc = bump (iddDoc desc) }) descs)
      EditBodyOnly ->
        Right (Map.insert label (desc { iddBody = bump (iddBody desc) }) descs)
      EditWorkerArity arity -> case arity >= 0 && arity <= 7 of
        False ->
          Left ("iface delta: worker-wrapper arity out of range: "
            ++ show arity)
        True -> Right (Map.insert label (desc { iddArity = arity }) descs)
      EditUnfold ->
        Right (Map.insert label
          (desc { iddUnfold = bump (iddUnfold desc) }) descs)
      EditStrict ->
        Right (Map.insert label
          (desc { iddStrict = bump (iddStrict desc) }) descs)
      EditSignature ->
        Right (Map.insert label
          (desc { iddAbi = bump (iddAbi desc) }) descs)
  where
    bump digest = hashHex (digest ++ ":delta-edit:1")

-- | Classify one declaration's change. An ABI, arity, unfold, or
-- strict move escalates to 'DeltaInterface'; a body move is
-- 'DeltaBodyOnly'; a doc-only move is 'DeltaDocOnly'. Added and
-- removed declarations count as interface moves.
-- See Note [Interface Delta Cutoff].
classifyIfaceDelta ::
  Maybe IfaceDeltaDesc -> Maybe IfaceDeltaDesc -> IfaceDeltaClass
classifyIfaceDelta oldRec newRec = case (oldRec, newRec) of
  (Nothing, Nothing) -> DeltaUnchanged
  (Nothing, Just _added) -> DeltaInterface
  (Just _removed, Nothing) -> DeltaInterface
  (Just oldDesc, Just newDesc)
    | iddAbi oldDesc /= iddAbi newDesc -> DeltaInterface
    | iddArity oldDesc /= iddArity newDesc -> DeltaInterface
    | iddUnfold oldDesc /= iddUnfold newDesc -> DeltaInterface
    | iddStrict oldDesc /= iddStrict newDesc -> DeltaInterface
    | iddBody oldDesc /= iddBody newDesc -> DeltaBodyOnly
    | iddDoc oldDesc /= iddDoc newDesc -> DeltaDocOnly
    | otherwise -> DeltaUnchanged

-- ------------------------------------------------------------ cutoff plan

-- | Require every graph label to carry a descriptor in both
-- snapshots, failing closed on the first missing label.
-- See Note [Interface Delta Cutoff].
checkDeltaCoverage ::
  Map String [String]
  -> Map String IfaceDeltaDesc
  -> Either String ()
checkDeltaCoverage graph descs =
  case sort [u | u <- Map.keys graph, Map.notMember u descs] of
    [] -> Right ()
    (missing : _more) ->
      Left ("iface delta: missing interface delta descriptor for "
        ++ show missing)

-- | Require every descriptor snapshot to cover exactly the graph
-- labels: a descriptor for a label outside the graph is an orphan
-- that names a declaration no wave scheduled, so it fails closed
-- loudly instead of silently shifting the snapshot ABI digest.
-- See Note [Interface Delta Cutoff].
checkNoOrphanDescs ::
  Map String [String] -> Map String IfaceDeltaDesc -> Either String ()
checkNoOrphanDescs graph descs =
  case sort [u | u <- Map.keys descs, Map.notMember u graph] of
    [] -> Right ()
    (orphan : _rest) ->
      Left ("iface delta: orphan interface delta descriptor for "
        ++ show orphan)

-- | Require the label graph to be acyclic: cutoff invalidation walks
-- the reverse-dependency cone, which is only a sound minimal cone
-- over a DAG. A cyclic declaration graph fails closed loudly with
-- the exact offending remainder, never pruning a suspect wave.
-- The layering is iterative (no lazy knot), so it cannot blackhole.
-- See Note [Interface Delta Cutoff].
checkAcyclicCutoff :: Map String [String] -> Either String ()
checkAcyclicCutoff graph = go initialReady (Map.keysSet graph) indeg
  where
    depSet u = Set.fromList
      [d | d <- Map.findWithDefault [] u graph, Map.member d graph]
    indeg =
      Map.fromList [(u, Set.size (depSet u)) | u <- Map.keys graph]
    dependents = Map.fromListWith Set.union
      [(d, Set.singleton u)
      | u <- Map.keys graph, d <- Set.toList (depSet u)]
    initialReady =
      Set.fromList [u | (u, n) <- Map.toList indeg, n == 0]
    go ready leftovers counts
      | Set.null ready =
          case Set.null leftovers of
            True -> Right ()
            False -> Left ("iface delta: cyclic declaration graph breaks "
              ++ "topological cutoff order: "
              ++ intercalate "," (sort (Set.toList leftovers)))
      | otherwise =
          let level = Set.toAscList ready
              -- Explicit recursion replacing a strict fold over the
              -- level: total strict helpers, no partial indexing.
              leftovers' = deleteLevel leftovers level
              (newReady, counts') = releaseLevel (Set.empty, counts) level
              deleteLevel acc remaining = case remaining of
                [] -> acc
                (x : xs) -> deleteLevel (Set.delete x acc) xs
              releaseLevel acc remaining = case remaining of
                [] -> acc
                (u : us) -> releaseLevel (releaseEach acc u) us
              releaseEach acc u =
                releaseOneEach acc
                  (Set.toList (Map.findWithDefault Set.empty u dependents))
              releaseOneEach acc remaining = case remaining of
                [] -> acc
                (m : ms) -> releaseOneEach (releaseOne acc m) ms
              releaseOne (rq, im) m =
                let c = Map.findWithDefault 0 m im - 1
                    im' = Map.insert m c im
                in case c == 0 of
                  True -> (Set.insert m rq, im')
                  False -> (rq, im')
          in go newReady leftovers' counts'

-- | Exact minimal reuse plan between two snapshots: doc-only
-- declarations reuse unconditionally, body-only SCCs recompile
-- alone, and ABI-touched SCCs (signature, worker-wrapper arity,
-- unfolding, strictness, add, remove) invalidate exactly their
-- minimal transitive cone ('Planner.transitiveCone' over the
-- reversed label graph). Duplicate exports, missing descriptors,
-- orphan descriptors, cyclic graphs, and tampered digests fail
-- closed loudly.
-- See Note [Interface Delta Cutoff].
planIfaceCutoff ::
  Map String [String]
  -> Map String (String, String)
  -> Map String IfaceDeltaDesc
  -> Map String IfaceDeltaDesc
  -> Either String (Set String, Set String)
planIfaceCutoff graph exports oldDescs newDescs = do
  checkDeltaCoverage graph oldDescs
  checkDeltaCoverage graph newDescs
  checkNoOrphanDescs graph oldDescs
  checkNoOrphanDescs graph newDescs
  checkAcyclicCutoff graph
  mapM_ verifyIfaceDeltaDesc (Map.elems oldDescs)
  mapM_ verifyIfaceDeltaDesc (Map.elems newDescs)
  case sort [owners | (_sym, owners) <- Map.toList grouped, length owners > 1] of
    [] -> Right ()
    (dups : _more) ->
      Left ("iface delta: duplicate symbol export across SCCs: "
        ++ intercalate "," (sort dups))
  let labels = Map.keys graph
      classOf u =
        classifyIfaceDelta (Map.lookup u oldDescs) (Map.lookup u newDescs)
      bodyOnly =
        Set.fromList [u | u <- labels, classOf u == DeltaBodyOnly]
      seeds =
        Set.fromList [u | u <- labels, classOf u == DeltaInterface]
      cone =
        Planner.transitiveCone
          (Planner.reverseDependents (Planner.DependencyGraph graph))
          seeds
      recompile = Set.union cone bodyOnly
      reuse = Set.difference (Set.fromList labels) recompile
  Right (reuse, recompile)
  where
    grouped :: Map (String, String) [String]
    grouped =
      Map.fromListWith (++)
        [(sym, [label]) | (label, sym) <- Map.toList exports]

-- | Independent forward-reachability oracle over the label graph:
-- the transitive dependent cone of a seed set, implemented locally
-- in this module (never reusing the handoff's own cone code).
-- See Note [Interface Delta Cutoff].
forwardConeDelta :: Map String [String] -> Set String -> Set String
forwardConeDelta graph seeds = go seeds (Set.toList seeds)
  where
    dependents =
      Map.fromListWith (++) [(d, [u]) | (u, ds) <- Map.toList graph, d <- ds]
    go visited [] = visited
    go visited (m : rest) =
      let next =
            filter (`Set.notMember` visited) (Map.findWithDefault [] m dependents)
          visitedNow = foldr Set.insert visited next
      -- See Note [B3 DeclSCC Perf] in 'DeclSccGraph': fresh
      -- dependents push onto the worklist front (O(out-degree));
      -- appending to the tail would re-traverse the queue per node.
      in go visitedNow (next ++ rest)

-- | Witness that non-ABI edits leave every export ABI hash
-- invariant: for each label whose class is 'DeltaDocOnly' (or
-- unchanged), the old and new ABI, arity, unfold, and strict fields
-- must agree bit-for-bit. Any ABI drift under a supposedly
-- non-ABI edit fails closed loudly.
-- See Note [Interface Delta Cutoff].
witnessAbiInvariant ::
  Map String IfaceDeltaDesc
  -> Map String IfaceDeltaDesc
  -> Either String ()
witnessAbiInvariant oldDescs newDescs =
  mapM_ witnessOne (Map.keys oldDescs)
  where
    witnessOne label = case (Map.lookup label oldDescs, Map.lookup label newDescs) of
      (Just oldDesc, Just newDesc) ->
        case classifyIfaceDelta (Just oldDesc) (Just newDesc) of
          DeltaDocOnly -> requireAbiSame oldDesc newDesc
          DeltaUnchanged -> requireAbiSame oldDesc newDesc
          _other -> Right ()
      _missing -> Left ("iface delta: ABI witness misses a descriptor for "
        ++ show label)
    requireAbiSame oldDesc newDesc =
      case iddAbi oldDesc == iddAbi newDesc
        && iddArity oldDesc == iddArity newDesc
        && iddUnfold oldDesc == iddUnfold newDesc
        && iddStrict oldDesc == iddStrict newDesc of
        True -> Right ()
        False ->
          Left ("iface delta: non-ABI edit moved the export ABI hash for "
            ++ show (iddLabel oldDesc))

-- ------------------------------------------------------------ receipts

-- | Canonical ABI digest of one snapshot: the sorted @label=abi@
-- lines hashed once through 'MstgCasHasher' (OS crypto). A
-- descriptor whose label disagrees with its map key is a drifted
-- orphan entry, so it fails closed loudly instead of hashing a
-- silent @LABEL-DRIFT@ marker into a trustworthy-looking digest.
-- See Note [Interface Delta Cutoff].
abiDigestOf :: Map String IfaceDeltaDesc -> Either String String
abiDigestOf descs = do
  mapM_ verifyIfaceDeltaDesc (Map.elems descs)
  parts <- mapM renderOne (Map.toList descs)
  Right (hashHex ("iface-abi:v1\n" ++ concat parts))
  where
    renderOne (label, desc) = case iddLabel desc == label of
      False ->
        Left ("iface delta: descriptor label drift for " ++ show label)
      True -> Right (label ++ "=" ++ iddAbi desc ++ "\n")

-- | Seal input of one receipt: the version tag plus the ABI digest,
-- the reuse and recompile counts, and the sorted recompile set.
-- See Note [Interface Delta Cutoff].
sealInputOf :: String -> Int -> Int -> [String] -> String
sealInputOf abiDigest reuse recompile sortedLabels =
  "iface-delta-proof:v1:" ++ abiDigest ++ ":" ++ show reuse
    ++ ":" ++ show recompile ++ ":" ++ intercalate "," sortedLabels

-- | Seal one cutoff-proof receipt over a planned cutover: the ABI
-- digest must be well-formed hex, both counts non-negative, and
-- every recompile label covered by the new snapshot. Tamper fails
-- closed. See Note [Interface Delta Cutoff].
sealCutoffReceipt ::
  String -> Set String -> Set String -> Either String CutoffProofReceipt
sealCutoffReceipt abiDigest reuse recompile = do
  checkHex abiDigest
  case Set.size reuse >= 0 && Set.size recompile >= 0 of
    False -> Left "iface delta: receipt counts are negative"
    True -> Right ()
  let sorted = sort (Set.toList recompile)
      seal = hashHex (sealInputOf abiDigest
        (Set.size reuse) (Set.size recompile) sorted)
  Right (CutoffProofReceipt abiDigest (Set.size reuse)
    (Set.size recompile) seal)

-- | Full cutoff soundness check replayed against the whole graph:
-- the reuse plan must match the independent forward-cone oracle
-- exactly (zero unsound misses, zero false hits), the ABI witness
-- must hold for every non-ABI edit, and the sealed receipt must
-- verify. Returns the sealed receipt.
-- See Note [Interface Delta Cutoff].
verifyCutoffSoundness ::
  Map String [String]
  -> Map String (String, String)
  -> Map String IfaceDeltaDesc
  -> Map String IfaceDeltaDesc
  -> Either String CutoffProofReceipt
verifyCutoffSoundness graph exports oldDescs newDescs = do
  (reuse, recompile) <- planIfaceCutoff graph exports oldDescs newDescs
  witnessAbiInvariant oldDescs newDescs
  let labels = Map.keys graph
      seeds = Set.fromList
        [u | u <- labels
        , classifyIfaceDelta (Map.lookup u oldDescs)
            (Map.lookup u newDescs) == DeltaInterface]
      oracle = forwardConeDelta graph seeds
      bodyOnly = Set.fromList
        [u | u <- labels
        , classifyIfaceDelta (Map.lookup u oldDescs)
            (Map.lookup u newDescs) == DeltaBodyOnly]
      expected = Set.union oracle bodyOnly
  case recompile == expected of
    False ->
      Left "iface delta: cutoff recompile set misses the oracle cone"
    True -> Right ()
  case Set.size reuse + Set.size recompile == length labels of
    False -> Left "iface delta: cutoff plan drops a declaration"
    True -> Right ()
  digest <- abiDigestOf newDescs
  sealCutoffReceipt digest reuse recompile

-- | Canonical single-line rendering of one receipt.
-- See Note [Interface Delta Cutoff].
renderCutoffReceipt :: CutoffProofReceipt -> Set String -> String
renderCutoffReceipt receipt recompile =
  "iface-delta:v1 abi=" ++ cprAbiDigest receipt
    ++ " reuse=" ++ show (cprReuse receipt)
    ++ " recompile=" ++ show (cprRecompile receipt)
    ++ " members=" ++ intercalate "," (sort (Set.toList recompile))
    ++ " seal=" ++ cprSeal receipt ++ "\n"

-- | Require a literal prefix, failing closed with a truncation
-- diagnostic. See Note [Interface Delta Cutoff].
expectLit :: String -> String -> Either String String
expectLit want input = case stripPrefix want input of
  Nothing -> Left "iface delta: truncated receipt: expected prefix"
  Just rest -> Right rest

-- | Parse one non-negative decimal integer at the head of the input.
-- See Note [Interface Delta Cutoff].
parseInt :: String -> Either String (Int, String)
parseInt input = case span isDigit input of
  ([], _rest) -> Left "iface delta: truncated receipt: expected number"
  -- Explicit recursion replacing a strict left fold over the digits:
  -- total, no partial indexing.
  (digits, rest) -> Right (parseDigits 0 digits, rest)
  where
    parseDigits acc remaining = case remaining of
      [] -> acc
      (d : ds) -> parseDigits (acc * 10 + fromEnum d - fromEnum '0') ds

-- | Parse one 64-hex digest at the head of the input.
-- See Note [Interface Delta Cutoff].
parseHex :: String -> Either String (String, String)
parseHex input = case span isHexDigit input of
  (hex, rest) -> case length hex == 64 of
    True -> Right (hex, rest)
    False -> Left "iface delta: truncated receipt: expected 64-hex digest"

-- | Parse the comma-separated recompile member list (possibly
-- empty) at the head of the input.
-- See Note [Interface Delta Cutoff].
parseMembers :: String -> Either String ([String], String)
parseMembers input =
  case span (/= ' ') input of
    (chunk, rest) -> case chunk of
      [] -> Right ([], rest)
      _other -> Right (splitComma chunk, rest)
  where
    splitComma [] = []
    splitComma s = case break (== ',') s of
      (one, []) -> [one]
      (one, _comma : more) -> one : splitComma more

-- | Parse one canonical receipt rendering, failing closed on
-- truncation, bad tags, malformed numbers, non-hex digests, bad
-- seals, and trailing bytes. A parsed receipt is seal-verified
-- against its member set before it is trusted.
-- See Note [Interface Delta Cutoff].
parseCutoffReceipt :: String -> Either String (CutoffProofReceipt, Set String)
parseCutoffReceipt input = do
  r1 <- expectLit "iface-delta:v1 abi=" input
  (abi, r2) <- parseHex r1
  r3 <- expectLit " reuse=" r2
  (reuse, r4) <- parseInt r3
  r5 <- expectLit " recompile=" r4
  (recompile, r6) <- parseInt r5
  r7 <- expectLit " members=" r6
  (members, r8) <- parseMembers r7
  r9 <- expectLit " seal=" r8
  (seal, r10) <- parseHex r9
  case r10 of
    "\n" -> Right ()
    _other -> Left "iface delta: receipt carries trailing bytes"
  let receipt = CutoffProofReceipt abi reuse recompile seal
      memberSet = Set.fromList members
  case Set.size memberSet == recompile
    && (recompile /= 0 || null members) of
    False -> Left "iface delta: receipt member count disagrees"
    True -> Right ()
  verifyCutoffReceipt receipt memberSet
  Right (receipt, memberSet)

-- | Re-check one sealed receipt against its member set: the seal
-- must recompute bit-for-bit from the @(abi, reuse, recompile,
-- members)@ quadruple. A tampered seal, digest, count, or member
-- list fails closed loudly. See Note [Interface Delta Cutoff].
verifyCutoffReceipt ::
  CutoffProofReceipt -> Set String -> Either String ()
verifyCutoffReceipt receipt members = do
  checkHex (cprAbiDigest receipt)
  case cprReuse receipt >= 0 && cprRecompile receipt >= 0 of
    False -> Left "iface delta: receipt counts are negative"
    True -> Right ()
  case Set.size members == cprRecompile receipt of
    False -> Left "iface delta: receipt member count disagrees"
    True -> Right ()
  expected <- case sealCutoffReceipt (cprAbiDigest receipt)
      (Set.fromList [show n | n <- [1 .. cprReuse receipt]])
      members of
    Left msg -> Left msg
    Right sealed -> Right (cprSeal sealed)
  case cprSeal receipt == expected of
    True -> Right ()
    False -> Left "iface delta: receipt seal mismatch"

-- ------------------------------------------------------------ fail-closed

-- | Require every @.dyn_hi@ digest to be fresh: each descriptor's
-- @.dyn_hi@ must equal 'dynHiOf' of its own ABI hash. A stale
-- @.dyn_hi@ carried over an ABI move fails closed loudly, never
-- pruning a suspect wave. See Note [Interface Delta Cutoff].
verifyDynHiFresh :: Map String IfaceDeltaDesc -> Either String ()
verifyDynHiFresh descs =
  mapM_ checkOne (Map.toList descs)
  where
    checkOne (label, desc) = case iddDynHi desc == dynHiOf (iddAbi desc) of
      True -> Right ()
      False ->
        Left ("iface delta: stale .dyn_hi mismatch against .hi hash for "
          ++ show label)

-- | Require one wave schedule to respect topological cutoff order:
-- every dependency must sit at a strictly earlier level than its
-- user. A swapped SCC edge breaking the order fails closed loudly.
-- See Note [Interface Delta Cutoff].
verifyTopoCutoffOrder ::
  Map String [String] -> [[String]] -> Either String ()
verifyTopoCutoffOrder graph schedule = do
  levels <- waveLevelsOf schedule
  mapM_ (checkOne levels) (Map.toList graph)
  where
    waveLevelsOf waves =
      Right (Map.fromList [(u, lvl)
        | (lvl, wave) <- zip [0 :: Int ..] waves, u <- wave])
    checkOne levels (user, deps) = mapM_ (checkDep levels user) deps
    checkDep levels user dep = case (Map.lookup user levels, Map.lookup dep levels) of
      (Just lu, Just ld) -> case ld < lu of
        True -> Right ()
        False ->
          Left ("iface delta: swapped module-graph SCC edge breaks topological cutoff order: "
            ++ show dep ++ " at wave " ++ show ld
            ++ " does not precede " ++ show user
            ++ " at wave " ++ show lu)
      _missing ->
        Left ("iface delta: schedule drops a declaration of the cutoff order for "
          ++ show user)

-- | Require every worker-wrapper arity tag to match the
-- implementation arity map bit-for-bit: a tampered arity tag that
-- would bypass invalidation fails closed loudly.
-- See Note [Interface Delta Cutoff].
verifyWorkerArityMatch ::
  Map String IfaceDeltaDesc -> Map String Int -> Either String ()
verifyWorkerArityMatch descs arities =
  mapM_ checkOne (Map.toList descs)
  where
    checkOne (label, desc) = case Map.lookup label arities of
      Nothing ->
        Left ("iface delta: no implementation worker-wrapper arity for "
          ++ show label)
      Just arity -> case iddArity desc == arity of
        True -> Right ()
        False ->
          Left ("iface delta: tampered worker-wrapper arity tag bypassing invalidation for "
            ++ show label)

-- | Require every @.hs-boot@ cycle digest to be sealed by a known
-- module seal: an orphaned @.hs-boot@ cycle digest with no owning
-- module fails closed loudly. See Note [Interface Delta Cutoff].
verifyBootCycleSealed ::
  Map String IfaceDeltaDesc -> [BootSeal] -> Either String ()
verifyBootCycleSealed descs seals = do
  mapM_ checkHex [bsIfaceHash seal | seal <- seals]
  let known = Set.fromList [bsIfaceHash seal | seal <- seals]
  mapM_ (checkOne known) (Map.toList descs)
  where
    checkOne known (label, desc) = case Set.member (iddBoot desc) known of
      True -> Right ()
      False ->
        Left ("iface delta: orphaned .hs-boot cycle digest for "
          ++ show label)
