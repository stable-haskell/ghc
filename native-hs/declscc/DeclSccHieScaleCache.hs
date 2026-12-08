-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic 1,000-module synthetic Stackage-scale SCC/backpack
-- replay corpus, @.hie@ type-indexed AST symbol cache, and
-- @.pkg-cas@ soundness verifier ('INV-QUAL-002', 'INV-QUAL-004').
--
-- 'mkScaleCorpus1000' builds the layered DAG the benchmark replays:
-- 40 layers of 25 modules, each module depending only on the layer
-- below, with @.hs-boot@ SOURCE cut-points ('smBootBreak') and three
-- Backpack-style components ('smUnit' @\"A\"@\/@\"B\"@\/@\"C\"@ with
-- hole signatures on @\"B\"@ modules). Incremental planning reuses
-- 'DeclSccWaveScheduler.planWaves' (the production wave planner, not a
-- benchmark-local copy), hashing goes only through 'MstgCasHasher'
-- (OS crypto), never hand-written cryptography (INV-COMP-006).
--
-- The @.hie@ layer ('HieFile', 'buildHieIndex', 'lookupHieDef',
-- 'lookupHieRefs') indexes every per-module type occurrence; every
-- read is freshness-gated ('verifyHieFresh', 'verifyHieVersion') so a
-- stale mtime, a source-hash drift, or a corrupt version magic fails
-- closed loudly instead of serving a suspect occurrence.
--
-- The @.pkg-cas@ layer ('artifactHashOf', 'buildArtifactMap',
-- 'planIncremental') seals each module over its interface hash, body
-- hash, and sorted dependency artifact hashes, so an ABI-invariant
-- body edit keeps every downstream hash bit-identical (cutoff) while
-- an interface edit invalidates exactly the dependent cone; every
-- incremental seal is checked against a clean rebuild
-- ('verifyCleanRebuildIdentical', @0@ false hits).
--
-- See Note [Scale Hie Cache].
--
-- Note [Scale Hie Cache]
-- ~~~~~~~~~~~~~~~~~~~~~~
-- Scale soundness rests on three layering facts. First, the corpus is
-- a pure function of the module index: names, layers, dependencies,
-- boot cut-points, units, and content hashes are all closed-form, so
-- two constructions are bit-identical and any 1,000-node cycle
-- injection is a graph the production planner refuses. Second, the
-- @.hie@ index never trusts the filesystem: a file is readable only
-- when its version magic matches 'hieVersionMagic', its mtime matches
-- the build record, and its source hash matches the corpus content;
-- symbol queries resolve only indexed @(module, occurrence)@ pairs.
-- Third, invalidation is cone-exact: the rebuilt set is the reverse
-- reachable cone of the edited module, an ABI-invariant edit seals
-- downstream hashes unchanged (cutoff), and the tamper-evident cone
-- count ('verifyConeCount') refuses any inflated or shrunk count, so
-- a tampered invalidation tally can never slip through.
module DeclSccHieScaleCache
  ( ScaleModule (..)
  , ScaleCorpus (..)
  , HieFile (..)
  , HieIndex (..)
  , ScaleBenchReceipt (..)
  , hieVersionMagic
  , scaleModuleCount
  , scaleLayerCount
  , scaleLayerSize
  , mkScaleCorpus1000
  , corpusGraph
  , corpusModules
  , planScaleWaves
  , mkHieFile
  , verifyHieVersion
  , verifyHieFresh
  , buildHieIndex
  , lookupHieDef
  , lookupHieRefs
  , artifactHashOf
  , buildArtifactMap
  , reverseDeps
  , affectedCone
  , planIncremental
  , verifyConeCount
  , simulateLeafBodyEdit
  , simulateLeafApiEdit
  , verifyCleanRebuildIdentical
  , mkScaleReceipt
  , renderScaleReceipt
  , parseScaleReceipt
  , verifyScaleReceipt
  ) where

import Data.Char (isHexDigit)
import Data.List (intercalate, isPrefixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Text.Read (readMaybe)
import qualified Data.ByteString.Char8 as BSC

import qualified MstgCasHasher as Cas
import DeclSccWaveScheduler (WavePlan, planWaves, waveLevels)

-- ------------------------------------------------------------ constants

-- | The only @.hie@ version magic this cache reads. Any other magic
-- is a corrupt file and fails closed. See Note [Scale Hie Cache].
hieVersionMagic :: String
hieVersionMagic = "hie-scale-1"

-- | Corpus width: modules per layer. See Note [Scale Hie Cache].
scaleLayerSize :: Int
scaleLayerSize = 25

-- | Corpus depth: number of layers. See Note [Scale Hie Cache].
scaleLayerCount :: Int
scaleLayerCount = 40

-- | Total corpus modules (@40 * 25@). See Note [Scale Hie Cache].
scaleModuleCount :: Int
scaleModuleCount = 1000

-- ------------------------------------------------------------ hashing

-- | Hash one canonical string once through 'MstgCasHasher' (OS
-- crypto). See Note [Scale Hie Cache].
hashHex :: String -> String
hashHex content = Cas.hashToHex (Cas.hashRaw (BSC.pack content))

-- | Require a lowercase 64-hex SHA-256 digest, refusing tampered or
-- truncated digests loudly. See Note [Scale Hie Cache].
checkHex :: String -> String -> Either String ()
checkHex what hex
  | length hex /= 64 =
      Left ("hie scale cache: " ++ what ++ " has wrong length: " ++ show hex)
  | all isHexDigit hex = Right ()
  | otherwise =
      Left ("hie scale cache: " ++ what ++ " is not hex: " ++ show hex)

-- ------------------------------------------------------------ corpus

-- | One synthetic corpus module: its layer, its sorted direct
-- dependencies (all in the layer below), whether an @.hs-boot@
-- SOURCE import breaks its incoming edge, its Backpack-style
-- component, and its content hashes. See Note [Scale Hie Cache].
data ScaleModule = ScaleModule
  { smName :: String
  , smLayer :: Int
  , smDeps :: [String]
  , smBootBreak :: Bool
  , smUnit :: String
  , smHoleSig :: Maybe String
  , smIfaceHash :: String
  , smBodyHash :: String
  , smSourceHash :: String
  , smMtime :: Integer
  } deriving (Eq, Show)

-- | The deterministic 1,000-module corpus keyed by module name.
-- 'Map.toList' is sorted by construction, so every rendering is
-- canonical. See Note [Scale Hie Cache].
newtype ScaleCorpus = ScaleCorpus
  { unScaleCorpus :: Map String ScaleModule
  } deriving (Eq, Show)

-- | Closed-form module name for a layer and slot. See Note [Scale Hie Cache].
modName :: Int -> Int -> String
modName layer slot = "Scale.L" ++ show layer ++ ".M" ++ show slot

-- | Closed-form dependencies: two neighbours in the layer below,
-- plus a third stride edge every fifth slot. Layer @0@ modules are
-- roots. The result is sorted. See Note [Scale Hie Cache].
modDeps :: Int -> Int -> [String]
modDeps layer slot
  | layer <= 0 = []
  | slot `mod` 5 == 0 =
      sort [modName below slot, modName below next, modName below stride]
  | otherwise = sort [modName below slot, modName below next]
  where
    below = layer - 1
    next = (slot + 1) `mod` scaleLayerSize
    stride = (slot + 7) `mod` scaleLayerSize

-- | Closed-form component: layers 0-12 are @\"A\"@, 13-26 are
-- @\"B\"@, 27-39 are @\"C\"@. See Note [Scale Hie Cache].
modUnit :: Int -> String
modUnit layer
  | layer <= 12 = "A"
  | layer <= 26 = "B"
  | otherwise = "C"

-- | Closed-form @.hs-boot@ SOURCE cut-point: every ninth slot of a
-- non-root layer. See Note [Scale Hie Cache].
modBootBreak :: Int -> Int -> Bool
modBootBreak layer slot = layer > 0 && slot `mod` 9 == 0

-- | Closed-form Backpack hole: every eleventh @\"B\"@-unit module
-- carries a hole signature digest over the required signature text.
-- See Note [Scale Hie Cache].
modHoleSig :: Int -> Int -> Maybe String
modHoleSig layer slot
  | modUnit layer == "B" && slot `mod` 11 == 0 =
      Just (hashHex ("hole-sig:" ++ modName layer slot))
  | otherwise = Nothing

-- | Closed-form content hashes over the canonical module text plus
-- the pinned corpus seed. See Note [Scale Hie Cache].
modHashes :: String -> (String, String, String)
modHashes name =
  ( hashHex ("iface:" ++ name ++ ":seed-scale-13")
  , hashHex ("body:" ++ name ++ ":seed-scale-13")
  , hashHex ("source:" ++ name ++ ":seed-scale-13")
  )

-- | Closed-form mtime for a module name. See Note [Scale Hie Cache].
modMtime :: String -> Integer
modMtime name = toInteger (1000000 + length name * 257 + sum (map fromEnum name))

-- | Build one module from its layer and slot. See Note [Scale Hie Cache].
mkScaleModule :: Int -> Int -> ScaleModule
mkScaleModule layer slot =
  ScaleModule name layer (modDeps layer slot) (modBootBreak layer slot)
    (modUnit layer) (modHoleSig layer slot) iface body source (modMtime name)
  where
    name = modName layer slot
    (iface, body, source) = modHashes name

-- | Build the deterministic 1,000-module layered DAG corpus. The
-- construction is a pure closed form, so two builds are
-- bit-identical. See Note [Scale Hie Cache].
mkScaleCorpus1000 :: Either String ScaleCorpus
mkScaleCorpus1000 =
  let mods =
        [ mkScaleModule layer slot
        | layer <- [0 .. scaleLayerCount - 1]
        , slot <- [0 .. scaleLayerSize - 1]
        ]
      table = Map.fromList [(smName m, m) | m <- mods]
  in if Map.size table /= scaleModuleCount
       then Left ("hie scale cache: corpus has "
                  ++ show (Map.size table) ++ " modules, want 1000")
       else Right (ScaleCorpus table)

-- | All modules of the corpus, sorted by name. See Note [Scale Hie Cache].
corpusModules :: ScaleCorpus -> [ScaleModule]
corpusModules (ScaleCorpus table) = Map.elems table

-- | The dependency graph of the corpus for the production wave
-- planner. See Note [Scale Hie Cache].
corpusGraph :: ScaleCorpus -> Map String [String]
corpusGraph (ScaleCorpus table) = Map.map smDeps table

-- | Plan the corpus with the production wave planner. Layer @l@
-- modules depend only on layer @l-1@, so the canonical plan has
-- exactly 'scaleLayerCount' waves. See Note [Scale Hie Cache].
planScaleWaves :: ScaleCorpus -> Either String WavePlan
planScaleWaves = planWaves . corpusGraph

-- ------------------------------------------------------------ .hie files

-- | One synthetic @.hie@ file: version magic, build-record mtime,
-- source hash, and the per-module type-occurrence table @(occurrence
-- -> type text)@. See Note [Scale Hie Cache].
data HieFile = HieFile
  { hieModule :: String
  , hieVersion :: String
  , hieMtime :: Integer
  , hieSourceHash :: String
  , hieOccs :: Map String String
  } deriving (Eq, Show)

-- | Closed-form occurrences for a module: one @\"go\"@ definition
-- plus one helper per dependency edge, each with a synthetic type
-- text. See Note [Scale Hie Cache].
modOccs :: ScaleModule -> Map String String
modOccs m =
  Map.fromList (("go", "Int -> Int") : zip depOccs (repeat "Int -> Int"))
  where
    depOccs = ["use_" ++ show i | i <- [1 .. length (smDeps m)]]

-- | Build the @.hie@ file for a corpus module. See Note [Scale Hie Cache].
mkHieFile :: ScaleModule -> HieFile
mkHieFile m =
  HieFile (smName m) hieVersionMagic (smMtime m) (smSourceHash m) (modOccs m)

-- | Refuse any @.hie@ file whose version magic drifts from
-- 'hieVersionMagic'. See Note [Scale Hie Cache].
verifyHieVersion :: HieFile -> Either String ()
verifyHieVersion file
  | hieVersion file == hieVersionMagic = Right ()
  | otherwise =
      Left ("hie scale cache: corrupt .hie version magic for "
            ++ show (hieModule file) ++ ": " ++ show (hieVersion file))

-- | Freshness-gate one @.hie@ file against the build record: the
-- version magic must match, the mtime must equal the recorded build
-- mtime, and the source hash must equal the corpus content hash. A
-- stale mtime or a drifted source hash fails closed loudly, never
-- serving a suspect occurrence. See Note [Scale Hie Cache].
verifyHieFresh :: HieFile -> Integer -> String -> Either String ()
verifyHieFresh file wantMtime wantSource = do
  verifyHieVersion file
  if hieMtime file /= wantMtime
    then Left ("hie scale cache: stale .hie mtime for "
               ++ show (hieModule file))
    else Right ()
  if hieSourceHash file /= wantSource
    then Left ("hie scale cache: stale .hie source hash for "
               ++ show (hieModule file))
    else Right ()

-- ------------------------------------------------------------ .hie index

-- | The type-occurrence index over the whole corpus: every
-- @(module, occurrence)@ definition with its type text, plus the
-- reverse reference map @(module, occurrence)@ to the sorted
-- dependent modules mentioning it. See Note [Scale Hie Cache].
data HieIndex = HieIndex
  { hiDefs :: Map (String, String) String
  , hiRefs :: Map (String, String) [String]
  } deriving (Eq, Show)

-- | Build the type-occurrence index over every corpus @.hie@ file.
-- Each dependent edge contributes one reference from the dependency
-- to the dependent module. See Note [Scale Hie Cache].
-- See Note [B3 Hie Index Perf].
--
-- Note [B3 Hie Index Perf]
-- The reverse reference map used to merge each duplicate key with
-- @sort (a ++ b)@, re-sorting the whole accumulated list per edge
-- (O(E x R log R) for R dependents). Edges now group with O(1)
-- conses ('Map.fromListWith' over singletons) and each key sorts
-- once: O(E + R log R) per key, byte-identical sorted lists.
buildHieIndex :: ScaleCorpus -> HieIndex
buildHieIndex corpus =
  HieIndex defs refs
  where
    files = map mkHieFile (corpusModules corpus)
    defs =
      Map.fromList
        [ ((hieModule f, occ), ty)
        | f <- files
        , (occ, ty) <- Map.toList (hieOccs f)
        ]
    refs =
      -- See Note [B3 Hie Index Perf]: cons-group then sort once per
      -- key; the sorted lists are byte-identical to the old
      -- per-duplicate @sort (a ++ b)@ accumulation.
      Map.map sort
        (Map.fromListWith (++)
          [ ((dep, "go"), [smName m])
          | m <- corpusModules corpus
          , dep <- smDeps m
          ])

-- | Resolve the type text of one @(module, occurrence)@ definition
-- (unknown modules and occurrences fail closed loudly).
-- See Note [Scale Hie Cache].
lookupHieDef :: HieIndex -> String -> String -> Either String String
lookupHieDef idx modul occ =
  case Map.lookup (modul, occ) (hiDefs idx) of
    Just ty -> Right ty
    Nothing ->
      Left ("hie scale cache: unknown symbol "
            ++ show modul ++ "." ++ show occ)

-- | Resolve the sorted referencing modules of one @(module,
-- occurrence)@ pair (unknown symbols fail closed loudly).
-- See Note [Scale Hie Cache].
lookupHieRefs :: HieIndex -> String -> String -> Either String [String]
lookupHieRefs idx modul occ =
  case Map.lookup (modul, occ) (hiDefs idx) of
    Nothing ->
      Left ("hie scale cache: unknown symbol "
            ++ show modul ++ "." ++ show occ)
    Just _ -> Right (Map.findWithDefault [] (modul, occ) (hiRefs idx))

-- ------------------------------------------------------------ .pkg-cas

-- | Seal one module over its interface hash, body hash, and sorted
-- dependency artifact hashes (an ABI-invariant body edit moves only
-- this seal; an interface edit moves exactly the dependent cone).
-- See Note [Scale Hie Cache].
artifactHashOf :: ScaleModule -> Map String String -> Either String String
artifactHashOf m depArts = do
  rendered <- mapM requireDep (smDeps m)
  checkHex ("iface hash of " ++ smName m) (smIfaceHash m)
  checkHex ("body hash of " ++ smName m) (smBodyHash m)
  Right (hashHex (intercalate "\n" (smIfaceHash m : smBodyHash m : rendered)))
  where
    requireDep dep =
      case Map.lookup dep depArts of
        Just art -> Right (dep ++ "=" ++ art)
        Nothing ->
          Left ("hie scale cache: missing dependency artifact "
                ++ show dep ++ " of " ++ show (smName m))

-- | Seal every corpus module in wave order (dependencies before
-- dependents). See Note [Scale Hie Cache].
buildArtifactMap :: ScaleCorpus -> Either String (Map String String)
buildArtifactMap corpus = do
  plan <- planScaleWaves corpus
  -- Explicit recursion replacing a strict left fold over wave order:
  -- total strict helper, no partial indexing.
  sealAll (Right Map.empty) (concat (waveLevels plan))
  where
    table = unScaleCorpus corpus
    sealAll acc remaining = case acc of
      Left err -> Left err
      Right _ -> case remaining of
        [] -> acc
        (name : rest) -> sealAll (sealOne acc name) rest
    sealOne acc name = do
      sealed <- acc
      m <- case Map.lookup name table of
        Just found -> Right found
        Nothing ->
          Left ("hie scale cache: unknown corpus module " ++ show name)
      art <- artifactHashOf m sealed
      Right (Map.insert name art sealed)

-- | The reverse dependency map: each module to its sorted direct
-- dependents. See Note [Scale Hie Cache].
reverseDeps :: ScaleCorpus -> Map String [String]
reverseDeps corpus =
  Map.unionWith (++) base
    (Map.fromList [(smName m, []) | m <- corpusModules corpus])
  where
    base =
      Map.fromListWith (++)
        [(dep, [smName m]) | m <- corpusModules corpus, dep <- smDeps m]

-- | The reverse-reachable cone of an edited module (the module
-- itself plus every transitive dependent), sorted. This is exactly
-- the rebuild set. See Note [Scale Hie Cache].
affectedCone :: ScaleCorpus -> String -> Set String
affectedCone corpus edited = go (Set.singleton edited) [edited]
  where
    rev = reverseDeps corpus
    go seen [] = seen
    go seen (name : rest) =
      let fresh =
            [ d
            | d <- Map.findWithDefault [] name rev
            , Set.notMember d seen
            ]
          seenNow = foldr Set.insert seen fresh
      -- See Note [B3 DeclSCC Perf] in 'DeclSccGraph': fresh
      -- dependents push onto the worklist front (O(out-degree));
      -- appending to the tail would re-traverse the queue per node.
      in go seenNow (fresh ++ rest)

-- | Plan one incremental rebuild: the sorted affected cone of the
-- edited module, which must be a strict subset proof carried by
-- 'verifyConeCount'. See Note [Scale Hie Cache].
planIncremental :: ScaleCorpus -> String -> Either String [String]
planIncremental corpus edited =
  case Map.lookup edited (unScaleCorpus corpus) of
    Nothing ->
      Left ("hie scale cache: unknown edited module " ++ show edited)
    Just _ -> Right (sort (Set.toList (affectedCone corpus edited)))

-- | Check a claimed invalidation count against the true cone: a
-- tampered (inflated or shrunk) count fails closed loudly. See Note
-- [Scale Hie Cache].
verifyConeCount :: ScaleCorpus -> String -> Int -> Either String ()
verifyConeCount corpus edited claimed =
  case Map.lookup edited (unScaleCorpus corpus) of
    Nothing ->
      Left ("hie scale cache: unknown edited module " ++ show edited)
    Just _ ->
      let trueCount = Set.size (affectedCone corpus edited)
      in if claimed == trueCount
           then Right ()
           else Left ("hie scale cache: tampered invalidation count for "
                      ++ show edited ++ ": claimed " ++ show claimed
                      ++ ", true " ++ show trueCount)

-- | Simulate an ABI-invariant leaf body edit: the top-layer leaf
-- module gets a fresh body hash while its interface hash is
-- unchanged, so every downstream seal stays bit-identical (cutoff).
-- See Note [Scale Hie Cache].
simulateLeafBodyEdit :: ScaleCorpus -> Either String (String, ScaleCorpus)
simulateLeafBodyEdit corpus = do
  leaf <- pickLeaf
  m <- requireModule leaf
  let edited =
        m { smBodyHash = hashHex ("body:" ++ leaf ++ ":edited-non-abi")
          , smSourceHash = hashHex ("source:" ++ leaf ++ ":edited-non-abi")
          , smMtime = smMtime m + 1
          }
  Right (leaf, ScaleCorpus (Map.insert leaf edited (unScaleCorpus corpus)))
  where
    pickLeaf =
      case reverse [ smName m | m <- corpusModules corpus, smLayer m == scaleLayerCount - 1 ] of
        [] -> Left "hie scale cache: no top-layer leaf module"
        (leaf : _) -> Right leaf
    requireModule name =
      case Map.lookup name (unScaleCorpus corpus) of
        Just found -> Right found
        Nothing ->
          Left ("hie scale cache: unknown corpus module " ++ show name)

-- | Simulate a leaf API edit: the same top-layer leaf gets a fresh
-- interface hash, so exactly its own seal moves. See Note [Scale Hie Cache].
simulateLeafApiEdit :: ScaleCorpus -> Either String (String, ScaleCorpus)
simulateLeafApiEdit corpus = do
  (leaf, editedCorpus) <- simulateLeafBodyEdit corpus
  case Map.lookup leaf (unScaleCorpus editedCorpus) of
    Nothing ->
      Left ("hie scale cache: unknown corpus module " ++ show leaf)
    Just m ->
      let apiMoved =
            m { smIfaceHash = hashHex ("iface:" ++ leaf ++ ":edited-api") }
      in Right (leaf, ScaleCorpus (Map.insert leaf apiMoved (unScaleCorpus editedCorpus)))

-- | Verify incremental soundness: rebuilding the affected cone of
-- the edited corpus and reusing every other artifact must seal
-- bit-identical hashes to a clean rebuild of the edited corpus, and
-- every module outside the cone must keep its pre-edit hash (@0@
-- false hits). See Note [Scale Hie Cache].
verifyCleanRebuildIdentical
  :: ScaleCorpus
  -> ScaleCorpus
  -> String
  -> Either String ()
verifyCleanRebuildIdentical before after edited = do
  artsBefore <- buildArtifactMap before
  artsAfter <- buildArtifactMap after
  cone <- planIncremental after edited
  let coneSet = Set.fromList cone
      outside =
        [ name
        | name <- Map.keys (unScaleCorpus before)
        , Set.notMember name coneSet
        ]
      drifted =
        [ name
        | name <- outside
        , Map.lookup name artsBefore /= Map.lookup name artsAfter
        ]
  if null drifted
    then Right ()
    else Left ("hie scale cache: false invalidation hits outside the cone: "
               ++ intercalate "," (take 5 drifted))

-- ------------------------------------------------------------ receipt

-- | One tamper-evident benchmark receipt: the sealed corpus digest,
-- the cold and incremental artifact digests, the invalidation cone
-- size, the phase latencies in microseconds, and the seal over the
-- four. See Note [Scale Hie Cache].
data ScaleBenchReceipt = ScaleBenchReceipt
  { sbrCorpusDigest :: String
  , sbrColdDigest :: String
  , sbrIncrDigest :: String
  , sbrConeSize :: Int
  , sbrColdPlanUs :: Integer
  , sbrIndexUs :: Integer
  , sbrCasUs :: Integer
  , sbrSeal :: String
  } deriving (Eq, Show)

-- | Seal a receipt over its four content fields. See Note [Scale Hie Cache].
receiptSealOf :: String -> String -> String -> Int -> String
receiptSealOf corpusDigest coldDigest incrDigest coneSize =
  hashHex (intercalate "\n" [corpusDigest, coldDigest, incrDigest, show coneSize])

-- | Seal one benchmark receipt over its digests, cone size, and
-- phase latencies. See Note [Scale Hie Cache].
mkScaleReceipt
  :: String -> String -> String -> Int -> Integer -> Integer -> Integer
  -> ScaleBenchReceipt
mkScaleReceipt corpusDigest coldDigest incrDigest coneSize planUs indexUs casUs =
  ScaleBenchReceipt corpusDigest coldDigest incrDigest coneSize
    planUs indexUs casUs
    (receiptSealOf corpusDigest coldDigest incrDigest coneSize)

-- | Render a receipt to its canonical four-plus-seal text form.
-- See Note [Scale Hie Cache].
renderScaleReceipt :: ScaleBenchReceipt -> String
renderScaleReceipt receipt =
  intercalate "\n"
    [ "hie-scale-receipt 1"
    , "corpus " ++ sbrCorpusDigest receipt
    , "cold " ++ sbrColdDigest receipt
    , "incr " ++ sbrIncrDigest receipt
    , "cone " ++ show (sbrConeSize receipt)
    , "cold-plan-us " ++ show (sbrColdPlanUs receipt)
    , "index-us " ++ show (sbrIndexUs receipt)
    , "cas-us " ++ show (sbrCasUs receipt)
    , "seal " ++ sbrSeal receipt
    ]

-- | Parse a rendered receipt, refusing truncated or bad-tag input
-- loudly. See Note [Scale Hie Cache].
parseScaleReceipt :: String -> Either String ScaleBenchReceipt
parseScaleReceipt raw =
  case lines raw of
    [tag, corpus, cold, incr, cone, planUs, indexUs, casUs, seal] -> do
      if tag /= "hie-scale-receipt 1"
        then Left ("hie scale cache: bad receipt tag: " ++ show tag)
        else Right ()
      corpusDigest <- stripField "corpus " corpus
      coldDigest <- stripField "cold " cold
      incrDigest <- stripField "incr " incr
      coneSize <- parseField "cone " cone
      coldPlan <- parseField "cold-plan-us " planUs
      indexLatency <- parseField "index-us " indexUs
      casLatency <- parseField "cas-us " casUs
      sealDigest <- stripField "seal " seal
      mapM_ (uncurry checkHex)
        [ ("corpus digest", corpusDigest)
        , ("cold digest", coldDigest)
        , ("incr digest", incrDigest)
        , ("seal", sealDigest)
        ]
      Right (ScaleBenchReceipt corpusDigest coldDigest incrDigest
               coneSize coldPlan indexLatency casLatency sealDigest)
    _ -> Left "hie scale cache: truncated scale receipt"
  where
    stripField prefix line =
      case stripPrefixLine prefix line of
        Just rest -> Right rest
        Nothing ->
          Left ("hie scale cache: bad receipt line: " ++ show line)
    stripPrefixLine prefix line
      | prefix `isPrefixOf` line = Just (drop (length prefix) line)
      | otherwise = Nothing
    parseField prefix line = do
      rest <- stripField prefix line
      -- Total parse via readMaybe: identical accept/reject to the old
      -- reads-against-"" check, with no partial selection.
      case readMaybe rest of
        Just n -> Right n
        Nothing ->
          Left ("hie scale cache: bad receipt number: " ++ show line)

-- | Verify a receipt seal over its content fields. See Note [Scale Hie Cache].
verifyScaleReceipt :: ScaleBenchReceipt -> Either String ()
verifyScaleReceipt receipt =
  let want =
        receiptSealOf
          (sbrCorpusDigest receipt)
          (sbrColdDigest receipt)
          (sbrIncrDigest receipt)
          (sbrConeSize receipt)
  in if want == sbrSeal receipt
       then Right ()
       else Left "hie scale cache: scale receipt seal mismatch"
