-- SPDX-License-Identifier: Apache-2.0
-- | Differential rebuild and @.pkg-cas@ speedup oracle over real
-- multi-module Haskell subgraphs in the pinned Boot-207 shape.
--
-- The oracle parses real multi-module Haskell sources (a diamond
-- @Leaf \/ MidL \/ MidR \/ Top@, a mutually recursive @LoopA \<-\>
-- @LoopB@ pair mirroring the boot slice's @.hs-boot@ loop breakers,
-- and a @ReExp@ signature-transparent forwarder) through
-- 'ParallelUnitParser.parseUnitParallel', resolves the whole unit
-- with 'UnitSymbolResolver.resolveUnit', condenses declaration SCCs
-- with 'DeclSccGraph.sccCallGraph', and binds every SCC into
-- canonical @.pkg-cas@ chunk keys with
-- 'DeclSccPkgCasHandoff.buildManifest'. A cold whole-graph rebuild
-- and an incremental rebuild therefore share one evidence pipeline:
-- MSTG hashes ('DeclSccToMstg.sccHsem' hashed once through
-- 'MstgCasHasher'), the canonical chunk bundle
-- ('DeclSccPkgCasHandoff.renderManifest' plus per-label
-- 'DeclSccPkgCasHandoff.renderChunkFrame' frames), and the ABI
-- manifest digest.
--
-- Only @base@, @bytestring@ and @containers@ are used
-- (INV-COMP-006): hashing goes only through 'MstgCasHasher' (OS
-- crypto), never hand-written cryptography.
--
-- See Note [Boot-207 Differential Rebuild Oracle].
--
-- Note [Boot-207 Differential Rebuild Oracle]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Differential soundness rests on three cut-point facts. First, the
-- pipeline is file-split invariant end to end: occurrence-only SCC
-- labels ('DeclSccGraph.declSccLabelOf'), sorted manifest lines, and
-- canonically sorted waves keep every digest identical for every
-- schedule permutation of the same graph, so a worker that renders
-- waves in any order (or races a sibling) cannot move a single byte
-- of the sealed output. Second, invalidation is exact at declaration
-- granularity: a body-only edit recompiles exactly its own SCC while
-- an exported-signature or @.hs-boot@-type edit invalidates exactly
-- its minimal transitive cone, so every reused SCC keeps a
-- bit-identical chunk key, MSTG hash, and manifest line across cold
-- and incremental rebuilds (CAS zero-copy), and the reuse counts are
-- strict equalities, not bounds. Third, staleness fails closed:
-- bare module cycles without a @.hs-boot@ breaker, orphaned
-- @.hs-boot@ files, inverted or regrouped wave schedules, tampered
-- chunk digests, and signature mutations that keep a stale chunk key
-- are all refused loudly before any byte is addressed or reused.
module DeclSccBoot207Oracle
  ( OracleSnapshot (..)
  , OracleDiff (..)
  , oracleFixtureCold
  , oracleFixtureBodyEdit
  , oracleFixtureSigEdit
  , oracleFixtureBootEdit
  , oracleBootTextCold
  , oracleBootTextEdited
  , parseOracleUnit
  , resolveOracleUnit
  , snapshotOf
  , oracleMstgHashOf
  , oracleDescsOf
  , oracleExportsOf
  , oracleModuleGraphOf
  , planOracleCutover
  , verifyOracleCutover
  , verifyOracleByteIdentity
  , oracleBootSealOf
  , oracleForwardCone
  , renderOracleWavesParallel
  , refuseBareCycle
  , refuseOrphanBoot
  , refuseInvertedSchedule
  , refuseTamperedChunk
  , refuseStaleAbiReuse
  , bootFileOf
  , implSigsOf
  , implDataOf
  ) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Data.List (intercalate, isInfixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC

import qualified MstgCasHasher as Cas
import DeclSccBootInterface
  ( BootIfaceDecl (..)
  , BootIfaceFile (..)
  , ModuleDepGraph (..)
  , SourceEdge (..)
  , planBootModuleWaves
  , verifyBootOrphan
  )
import Data.Maybe (maybeToList)
import DeclSccGranularCutoff (DeclAbiRecord (..), unitDeclAbi)
import DeclSccGraph
  ( sccCallGraph
  , sccMembersByKey
  , valueGraphFull
  )
import DeclSccPkgCasHandoff
  ( SccIfaceDesc (..)
  , buildManifest
  , manifestDigestOf
  , planPkgCasReuse
  , renderChunkFrame
  , splitModuleOcc
  , verifyChunkFrame
  , verifyStableKeysUnderSchedule
  )
import DeclSccToMstg (renderTy, sccHsem)
import DeclSccWaveScheduler (WavePlan, planWaves, waveLevels)
import ParallelUnitParser (ParseError, parseUnitParallel)
import SurfaceSyntax
  ( BootDecl (..)
  , ImportDecl (..)
  , Module (..)
  )
import UnitSymbolResolver
  ( QName
  , ResError (..)
  , ResType (..)
  , ResVal (..)
  , ResolvedUnit (..)
  , TypeKind (..)
  , qnameMod
  , qnameOcc
  , resolveUnit
  )

-- ------------------------------------------------------------ hashing

-- | Hash one canonical string once through 'MstgCasHasher' (OS
-- crypto). See Note [Boot-207 Differential Rebuild Oracle].
hashHex :: String -> String
hashHex content = Cas.hashToHex (Cas.hashRaw (BSC.pack content))

-- ------------------------------------------------------------ fixtures

-- | The cold @Leaf@ implementation: the deep diamond base.
-- See Note [Boot-207 Differential Rebuild Oracle].
leafCold :: String
leafCold = unlines
  [ "module Leaf where"
  , "data Box = Box Int"
  , "leaf :: Int"
  , "leaf = 1"
  ]

-- | Body-only edit of @leaf@: the right-hand side moves, the
-- published signature does not.
-- See Note [Boot-207 Differential Rebuild Oracle].
leafBodyEdit :: String
leafBodyEdit = unlines
  [ "module Leaf where"
  , "data Box = Box Int"
  , "leaf :: Int"
  , "leaf = 2"
  ]

-- | Exported-signature edit of @leaf@: the published interface
-- moves, so the whole downstream cone must go. The body is
-- deliberately untouched: name resolution (not typechecking)
-- drives the oracle, so only the interface hash moves.
-- See Note [Boot-207 Differential Rebuild Oracle].
leafSigEdit :: String
leafSigEdit = unlines
  [ "module Leaf where"
  , "data Box = Box Int"
  , "leaf :: Bool"
  , "leaf = 1"
  ]

-- | The cold seven-module oracle corpus: the @Leaf \/ MidL \/ MidR
-- \/ Top@ diamond, the mutually recursive @LoopA \<-\> @LoopB@ pair
-- (Boot-207 @.hs-boot@ loop-breaker shape), and the @ReExp@
-- signature-transparent forwarder.
-- See Note [Boot-207 Differential Rebuild Oracle].
oracleFixtureCold :: [(String, String)]
oracleFixtureCold =
  [ ("Leaf.hs", leafCold)
  , ("MidL.hs", unlines
      [ "module MidL where"
      , "import Leaf"
      , "midL :: Int"
      , "midL = leaf"
      ])
  , ("MidR.hs", unlines
      [ "module MidR where"
      , "import Leaf"
      , "midR :: Int"
      , "midR = leaf"
      ])
  , ("Top.hs", unlines
      [ "module Top where"
      , "import MidL"
      , "import MidR"
      , "import LoopA"
      , "top :: Int"
      , "top = midL"
      , "top2 :: Int"
      , "top2 = midR"
      , "top3 :: Int"
      , "top3 = ping"
      ])
  , ("LoopA.hs", unlines
      [ "module LoopA where"
      , "import LoopB"
      , "ping :: Int"
      , "ping = pong"
      ])
  , ("LoopB.hs", unlines
      [ "module LoopB where"
      , "import LoopA"
      , "pong :: Int"
      , "pong = ping"
      ])
  , ("ReExp.hs", unlines
      [ "module ReExp (leafAlias) where"
      , "import Leaf"
      , "leafAlias :: Int"
      , "leafAlias = leaf"
      ])
  ]

-- | Replace the @Leaf@ source of a fixture list with the given
-- variant. See Note [Boot-207 Differential Rebuild Oracle].
withLeaf :: String -> [(String, String)] -> [(String, String)]
withLeaf leafSrc files =
  [ case fname of
      "Leaf.hs" -> (fname, leafSrc)
      _other -> (fname, src)
  | (fname, src) <- files
  ]

-- | Incremental fixture: body-only edit of the deep leaf.
-- See Note [Boot-207 Differential Rebuild Oracle].
oracleFixtureBodyEdit :: [(String, String)]
oracleFixtureBodyEdit = withLeaf leafBodyEdit oracleFixtureCold

-- | Incremental fixture: exported-signature edit of the deep leaf.
-- See Note [Boot-207 Differential Rebuild Oracle].
oracleFixtureSigEdit :: [(String, String)]
oracleFixtureSigEdit = withLeaf leafSigEdit oracleFixtureCold

-- | Incremental fixture: @.hs-boot@-type edit of @LoopB.pong@
-- applied consistently to the implementation signature, so the
-- sealed boot hash moves together with the interface.
-- See Note [Boot-207 Differential Rebuild Oracle].
oracleFixtureBootEdit :: [(String, String)]
oracleFixtureBootEdit =
  [ case fname of
      "LoopB.hs" -> (fname, unlines
        [ "module LoopB where"
        , "import LoopA"
        , "pong :: Bool"
        , "pong = ping"
        ])
      _other -> (fname, src)
  | (fname, src) <- oracleFixtureCold
  ]

-- | The cold @LoopB.hs-boot@ text: the abstract loop-breaker
-- interface. See Note [Boot-207 Differential Rebuild Oracle].
oracleBootTextCold :: String
oracleBootTextCold = unlines
  [ "module LoopB where"
  , "pong :: Int"
  ]

-- | The edited @LoopB.hs-boot@ text: the abstract signature moves.
-- See Note [Boot-207 Differential Rebuild Oracle].
oracleBootTextEdited :: String
oracleBootTextEdited = unlines
  [ "module LoopB where"
  , "pong :: Bool"
  ]

-- ------------------------------------------------------------ snapshots

-- | One sealed rebuild snapshot: the resolved unit, its SCC call
-- graph, per-SCC chunk descriptors and keys, the canonical
-- manifest, its digest, per-SCC MSTG hashes, and the canonical
-- wave plan. See Note [Boot-207 Differential Rebuild Oracle].
data OracleSnapshot = OracleSnapshot
  { osModules :: [Module]
  , osResolved :: ResolvedUnit
  , osGraph :: Map String [String]
  , osDescs :: Map String SccIfaceDesc
  , osManifest :: [(String, String)]
  , osDigest :: String
  , osMstg :: Map String String
  , osWaves :: WavePlan
  }

-- | Accepted differential evidence between a cold and an
-- incremental snapshot: the exact zero-copy reuse set, the exact
-- minimal recompile set, and both manifest digests.
-- See Note [Boot-207 Differential Rebuild Oracle].
data OracleDiff = OracleDiff
  { odReuse :: Set String
  , odRecompile :: Set String
  , odOldDigest :: String
  , odNewDigest :: String
  } deriving (Eq, Show)

-- | Parse every fixture file concurrently, preserving input order.
-- See Note [Boot-207 Differential Rebuild Oracle].
parseOracleUnit :: [(String, String)] -> IO (Either String [Module])
parseOracleUnit files = do
  results <- parseUnitParallel files
  return (collect results)
  where
    collect :: [Either ParseError Module] -> Either String [Module]
    collect xs = case [err | Left err <- xs] of
      (first : _) -> Left ("oracle: parse failed: " ++ show first)
      [] -> Right [mo | Right mo <- xs]

-- | Resolve one parsed unit, reporting every 'UnitSymbolResolver'
-- error loudly. See Note [Boot-207 Differential Rebuild Oracle].
resolveOracleUnit :: [Module] -> Either String ResolvedUnit
resolveOracleUnit mods = case resolveUnit mods of
  Left errs ->
    Left ("oracle: resolveUnit failed: "
      ++ intercalate "; " [reMod e ++ ": " ++ reMsg e | e <- errs])
  Right ru -> Right ru

-- ------------------------------------------------------------ descriptors

-- | MSTG bundle hash of one SCC: the real 'sccHsem' canonical
-- encoding hashed once through 'MstgCasHasher' (OS crypto), so the
-- cold and incremental rebuilds agree byte-for-byte exactly when
-- the lowering input is unchanged.
-- See Note [Boot-207 Differential Rebuild Oracle].
oracleMstgHashOf :: ResolvedUnit -> [QName] -> String
oracleMstgHashOf ru members =
  hashHex ("oracle-mstg:v1:" ++ sccHsem ru members)

-- | Sealed boot hash shared by one SCC: the single owning module
-- seals exactly 'sealModuleBoot'-style (matching the @.pkg-cas@
-- handoff convention for single-module SCCs), while a
-- cross-module SCC seals the sorted owning-module set, so the seal
-- never observes member order.
-- See Note [Boot-207 Differential Rebuild Oracle].
oracleBootSealOf :: [QName] -> String
-- See Note [B3 Oracle Cone Perf]: 'Set.toAscList' is exactly
-- 'sort' . 'nub' in O(N log N).
oracleBootSealOf members =
  hashHex ("oracle-boot:v1:" ++ intercalate ","
    (Set.toAscList (Set.fromList [qnameMod q | q <- members])))

-- | One per-SCC chunk descriptor: the interface aggregate binds the
-- sorted member interface hashes under an interface tag, the body
-- aggregate binds the sorted member body hashes under a body tag,
-- and the exported-type digest binds the label to its interface
-- aggregate under a distinct tag. A body-only edit therefore moves
-- exactly the edited SCC's body aggregate while every dependent
-- keeps its key; an interface move escalates through the aggregate.
-- See Note [Boot-207 Differential Rebuild Oracle].
oracleDescsOf :: ResolvedUnit -> Either String (Map String SccIfaceDesc)
oracleDescsOf ru =
  Map.fromList <$> mapM buildOne (Map.toList membersByKey)
  where
    membersByKey = sccMembersByKey (valueGraphFull ru)
    abi = unitDeclAbi ru
    buildOne (label, members) = do
      ifaceParts <- mapM (ifacePart label) members
      bodyParts <- mapM (bodyPart label) members
      let ifaceAgg = hashHex ("oracle-iface:v1:" ++ concat (sort ifaceParts))
          bodyAgg = hashHex ("oracle-body:v1:" ++ concat (sort bodyParts))
          typed = hashHex ("oracle-type:v1:" ++ label ++ ":" ++ ifaceAgg)
          arity = length members `mod` 8
      Right (label, SccIfaceDesc label ifaceAgg bodyAgg
        (oracleBootSealOf members) arity typed)
    ifacePart label q = case Map.lookup q abi of
      Nothing ->
        Left ("oracle: missing ABI record for " ++ show q
          ++ " in SCC " ++ show label)
      Just rec -> Right (darIface rec)
    bodyPart label q = case Map.lookup q abi of
      Nothing ->
        Left ("oracle: missing ABI record for " ++ show q
          ++ " in SCC " ++ show label)
      Just rec -> Right (darBody rec)

-- | Exported @(module, occurrence)@ symbol per SCC label, split
-- from the label itself: the duplicate-export refusal input. Every
-- oracle label is occurrence-unique by fixture construction, so no
-- two SCCs share a symbol.
-- See Note [Boot-207 Differential Rebuild Oracle].
oracleExportsOf :: Map String SccIfaceDesc -> Map String (String, String)
oracleExportsOf descs =
  Map.fromList [(label, splitModuleOcc label) | label <- Map.keys descs]

-- | Module dependency graph of one parsed unit: ordinary imports
-- stay ordered while @{-# SOURCE #-}@ imports are cut-points.
-- See Note [Boot-207 Differential Rebuild Oracle].
oracleModuleGraphOf :: [Module] -> ModuleDepGraph
oracleModuleGraphOf mods =
  ModuleDepGraph (Map.fromList [(modName m, modEdges m) | m <- mods])
  where
    modEdges m =
      [SourceEdge (impMod i) (impSource i) | i <- modImports m]

-- ------------------------------------------------------------ snapshots

-- | Seal one parsed unit into a rebuild snapshot: resolution, the
-- SCC call graph, chunk descriptors, the canonical manifest and
-- its digest, per-SCC MSTG hashes, and the canonical wave plan.
-- Any parse, resolution, descriptor, manifest, or wave failure is
-- reported loudly; no partial snapshot is sealed.
-- See Note [Boot-207 Differential Rebuild Oracle].
snapshotOf :: [Module] -> Either String OracleSnapshot
snapshotOf mods = do
  ru <- resolveOracleUnit mods
  let graph = sccCallGraph (valueGraphFull ru)
  descs <- oracleDescsOf ru
  manifest <- buildManifest descs
  digest <- manifestDigestOf manifest
  let membersByKey = sccMembersByKey (valueGraphFull ru)
      mstg = Map.mapWithKey (\_label ms -> oracleMstgHashOf ru ms) membersByKey
  waves <- case planWaves graph of
    Left msg -> Left ("oracle: SCC graph has no wave plan: " ++ msg)
    Right plan -> Right plan
  Right (OracleSnapshot mods ru graph descs manifest digest mstg waves)

-- ------------------------------------------------------------ differentials

-- | Plan the incremental cutover between a cold and an edited
-- snapshot: the exact zero-copy reuse set, the exact minimal
-- recompile set, and both manifest digests.
-- See Note [Boot-207 Differential Rebuild Oracle].
planOracleCutover ::
  OracleSnapshot -> OracleSnapshot -> Either String OracleDiff
planOracleCutover cold inc = do
  (reuse, recompile) <- planPkgCasReuse
    (osGraph cold) (oracleExportsOf (osDescs cold))
    (osDescs cold) (osDescs inc)
  Right (OracleDiff reuse recompile (osDigest cold) (osDigest inc))

-- | Require byte-identity across the reuse set: every SCC whose
-- chunk key survived the edit keeps a bit-identical manifest line
-- (immediate from the shared key) and a bit-identical MSTG hash.
-- An MSTG drift under a stable chunk key fails closed loudly: the
-- incremental output could not be trusted as a cold rebuild.
-- See Note [Boot-207 Differential Rebuild Oracle].
verifyOracleByteIdentity ::
  OracleSnapshot -> OracleSnapshot -> Either String ()
verifyOracleByteIdentity cold inc =
  mapM_ checkOne (Map.keys (osDescs cold))
  where
    oldKeys = Map.fromList (osManifest cold)
    newKeys = Map.fromList (osManifest inc)
    checkOne label = case (Map.lookup label oldKeys, Map.lookup label newKeys) of
      (Just oldKey, Just newKey) -> case oldKey == newKey of
        False -> Right ()
        True -> case (Map.lookup label (osMstg cold), Map.lookup label (osMstg inc)) of
          (Just oldMstg, Just newMstg) -> case oldMstg == newMstg of
            True -> Right ()
            False ->
              Left ("oracle: MSTG drift under a stable chunk key for "
                ++ show label)
          _missing ->
            Left ("oracle: reused SCC misses its MSTG hash for "
              ++ show label)
      _missing ->
        Left ("oracle: rebuilt snapshot drops a manifest line for "
          ++ show label)

-- | Full differential cutover: the reuse plan matches the expected
-- minimal set exactly and every reused SCC is byte-identical
-- (chunk key, manifest line, and MSTG hash), so the incremental
-- output IS the cold output on the reuse set with strict reuse
-- counts. Any divergence fails closed.
-- See Note [Boot-207 Differential Rebuild Oracle].
verifyOracleCutover ::
  OracleSnapshot -> OracleSnapshot -> Set String -> Either String OracleDiff
verifyOracleCutover cold inc expected = do
  diff <- planOracleCutover cold inc
  case odRecompile diff == expected of
    False ->
      Left "oracle: recompile set is not the expected minimal set"
    True -> Right ()
  verifyOracleByteIdentity cold inc
  Right diff

-- | Independent forward-reachability oracle over the label graph:
-- the transitive dependent cone of a seed set, implemented locally
-- in the oracle (never reusing the handoff's own cone code).
-- See Note [Boot-207 Differential Rebuild Oracle].
-- See Note [B3 Oracle Cone Perf].
-- Note [B3 Oracle Cone Perf]
-- The cone worklist used to append each frontier to the queue tail
-- with @rest ++ next@, copying the whole queue per visited node
-- (O(N^2) total). The worklist below is a two-list queue: the
-- frontier conses onto the back list and the back list reverses
-- onto the front exactly when the front empties, so every edge is
-- processed once (O(N + E) total). The collected result is a 'Set',
-- so the traversal order never observes: the sealed cone is
-- byte-identical. 'oracleBootSealOf' likewise builds its sorted
-- owner set with one 'Set' construction instead of 'sort' . 'nub'.
oracleForwardCone :: Map String [String] -> Set String -> Set String
oracleForwardCone graph seeds = go seeds (Set.toList seeds) []
  where
    dependents =
      Map.fromListWith (++) [(d, [u]) | (u, ds) <- Map.toList graph, d <- ds]
    go visited [] [] = visited
    go visited [] back = go visited (reverse back) []
    go visited (m : rest) back =
      let next =
            filter (`Set.notMember` visited) (Map.findWithDefault [] m dependents)
          visitedNow = foldr Set.insert visited next
      in go visitedNow rest (foldr (:) back next)

-- | Render every wave frame concurrently (one lightweight thread
-- per wave, mirroring the parallel lowering workers) and
-- concatenate the frames in barrier order. The manifest is only
-- ever read, so worker arrival order is unobservable: the parallel
-- rendering must agree byte-for-byte with the sequential one.
-- See Note [Boot-207 Differential Rebuild Oracle].
renderOracleWavesParallel ::
  [[String]] -> [(String, String)] -> IO (Either String String)
renderOracleWavesParallel waves manifest = do
  mvars <- mapM spawn (zip [0 :: Int ..] waves)
  frames <- mapM takeMVar mvars
  return (fmap concat (mapM id frames))
  where
    keyed = Map.fromList manifest
    spawn (lvl, wave) = do
      mv <- newEmptyMVar
      _ <- forkIO (putMVar mv (renderWave lvl wave))
      return mv
    renderWave lvl wave = do
      memberLines <- mapM renderMember (sort wave)
      Right ("wave:" ++ show lvl ++ "\n" ++ concat memberLines)
    renderMember u = case Map.lookup u keyed of
      Nothing ->
        Left ("oracle: parallel render misses a chunk key for " ++ show u)
      Just key -> Right (u ++ "=" ++ key ++ "\n")

-- ------------------------------------------------------------ boot files

-- | Build one @.hs-boot@ interface file from parsed boot
-- declarations: abstract types seal as 'BootData', signatures seal
-- with their canonical rendering. Newtypes and synonyms seal as
-- abstract data: the boot file publishes only the type name, never
-- its representation.
-- See Note [Boot-207 Differential Rebuild Oracle].
bootFileOf :: String -> [BootDecl] -> BootIfaceFile
bootFileOf mo decls = BootIfaceFile mo (concatMap one decls)
  where
    one decl = case decl of
      BData name -> [BootData name]
      BNewtype name -> [BootData name]
      BTypeSyn name -> [BootData name]
      BSig name ty -> [BootSig name (renderTy ty)]

-- | Implementation signatures per module: occurrence name to the
-- canonical rendering of its explicit top-level signature, the
-- exact alphabet 'verifyBootConsistency' compares byte-for-byte.
-- See Note [Boot-207 Differential Rebuild Oracle].
implSigsOf :: ResolvedUnit -> Map String (Map String String)
implSigsOf ru =
  Map.fromListWith Map.union
    [ (qnameMod q, Map.singleton (qnameOcc q) (renderTy ty))
    | (q, rv) <- Map.toList (ruValues ru)
    , ty <- maybeToList (rvSig rv)
    ]

-- | Implemented data\/newtype names per module backing the
-- @.hs-boot@ abstract-data assertions.
-- See Note [Boot-207 Differential Rebuild Oracle].
implDataOf :: ResolvedUnit -> Map String (Set String)
implDataOf ru =
  Map.fromListWith Set.union
    [ (qnameMod q, Set.singleton (qnameOcc q))
    | (q, rt) <- Map.toList (ruTypes ru)
    , isDataKind (rtKind rt)
    ]
  where
    isDataKind kind = case kind of
      TkData -> True
      TkNewtype -> True
      TkSynonym _maybe -> False

-- ------------------------------------------------------------ negatives

-- | Refuse a bare module cycle with no @.hs-boot@ breaker: the
-- @LoopA \<-\> LoopB@ pair wired with ordinary edges must fail
-- 'planBootModuleWaves' with an un-broken-cycle diagnostic, so no
-- wave is ever scheduled over it.
-- See Note [Boot-207 Differential Rebuild Oracle].
refuseBareCycle :: Either String ()
refuseBareCycle = case planBootModuleWaves bare of
  Left msg -> case "un-broken" `isInfixOf` msg of
    True -> Right ()
    False ->
      Left ("oracle: bare cycle refused without the un-broken diagnostic: "
        ++ msg)
  Right _plan ->
    Left "oracle: bare cycle without .hs-boot was scheduled"
  where
    bare = ModuleDepGraph (Map.fromList
      [ ("LoopA", [SourceEdge "LoopB" False])
      , ("LoopB", [SourceEdge "LoopA" False])
      ])

-- | Refuse an orphaned @.hs-boot@: a boot file for @Ghost@ with no
-- matching @.hs@ must fail 'verifyBootOrphan' loudly, never
-- sealing a loop breaker for absent code.
-- See Note [Boot-207 Differential Rebuild Oracle].
refuseOrphanBoot :: Either String ()
refuseOrphanBoot = case verifyBootOrphan impls ghost of
  Left msg -> case "orphan" `isInfixOf` msg of
    True -> Right ()
    False ->
      Left ("oracle: orphan boot refused without the orphan diagnostic: "
        ++ msg)
  Right () -> Left "oracle: orphan .hs-boot without .hs was accepted"
  where
    impls = Set.fromList ["LoopA", "LoopB"]
    ghost = BootIfaceFile "Ghost" []

-- | Refuse a cross-wave inversion: swapping the first two canonical
-- waves must fail 'verifyStableKeysUnderSchedule' with the
-- inversion diagnostic, so a racing worker that delivers waves out
-- of order can never seal a manifest.
-- See Note [Boot-207 Differential Rebuild Oracle].
refuseInvertedSchedule ::
  Map String SccIfaceDesc -> WavePlan -> Either String ()
refuseInvertedSchedule descs plan = case waveLevels plan of
  (first : second : rest) ->
    case verifyStableKeysUnderSchedule plan descs canonical inverted of
      Left msg -> case "inverts" `isInfixOf` msg of
        True -> Right ()
        False ->
          Left ("oracle: inversion refused without the inversion diagnostic: "
            ++ msg)
      Right _digest -> Left "oracle: inverted wave order sealed a digest"
    where
      canonical = waveLevels plan
      inverted = (second : first : rest)
  _shallow -> Left "oracle: wave plan too shallow to invert"

-- | Refuse tampered @.pkg-cas@ chunk digests: a non-hex key and a
-- truncated key must both fail 'verifyChunkFrame' loudly, so a
-- tampered chunk is never addressed.
-- See Note [Boot-207 Differential Rebuild Oracle].
refuseTamperedChunk :: (String, String) -> Either String ()
refuseTamperedChunk (label, key) = do
  case verifyChunkFrame (renderChunkFrame label nonHex) of
    Left msg -> case "not hex" `isInfixOf` msg of
      True -> Right ()
      False ->
        Left ("oracle: non-hex chunk refused without the hex diagnostic: "
          ++ msg)
    Right _entry -> Left "oracle: non-hex chunk key was accepted"
  case verifyChunkFrame (renderChunkFrame label short) of
    Left msg -> case "wrong length" `isInfixOf` msg of
      True -> Right ()
      False ->
        Left ("oracle: truncated chunk refused without the length diagnostic: "
          ++ msg)
    Right _entry -> Left "oracle: truncated chunk key was accepted"
  where
    nonHex = 'z' : drop 1 key
    short = take 63 key

-- | Refuse stale ABI reuse under a signature mutation: the edited
-- label's chunk key must move (the stale cache entry is unusable)
-- and the label must sit in the minimal recompile set, so no
-- incremental wave ever reuses the pre-mutation binary.
-- See Note [Boot-207 Differential Rebuild Oracle].
refuseStaleAbiReuse ::
  OracleSnapshot -> OracleSnapshot -> String -> Either String ()
refuseStaleAbiReuse cold inc label = do
  (reuse, recompile) <- planPkgCasReuse
    (osGraph cold) (oracleExportsOf (osDescs cold))
    (osDescs cold) (osDescs inc)
  case label `Set.member` recompile of
    False ->
      Left ("oracle: mutated label missing from the recompile set: "
        ++ show label)
    True -> Right ()
  case label `Set.member` reuse of
    True ->
      Left ("oracle: mutated label wrongly kept in the reuse set: "
        ++ show label)
    False -> Right ()
  let oldKeys = Map.fromList (osManifest cold)
      newKeys = Map.fromList (osManifest inc)
  case (Map.lookup label oldKeys, Map.lookup label newKeys) of
    (Just oldKey, Just newKey) -> case oldKey /= newKey of
      True -> Right ()
      False ->
        Left ("oracle: chunk key survived a signature mutation for "
          ++ show label)
    _missing ->
      Left ("oracle: mutated label misses a manifest line for "
        ++ show label)
