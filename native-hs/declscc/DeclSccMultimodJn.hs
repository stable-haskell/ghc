-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic parallel multi-module + @.hs-boot@ + package builds
-- for reproducible @-jN@ compilation.
--
-- The dissolved-unit pipeline ('DeclSccToMstg.compileDeclUnit') never
-- observes @.hs-boot@ files: a boot\/implementation signature drift
-- seals the exact same digests as a clean tree, so the SOURCE
-- cut-point is unenforced there. This module lifts the real
-- module\/package structure into the @-jN@ contract: @.hs-boot@ files
-- are redundant compatibility assertions checked loudly
-- ('DeclSccGraph.verifyBoot'), module waves come from the SOURCE-cut
-- graph ('DeclSccBootInterface.planBootModuleWaves'), per-module seals
-- and per-package builds run on a round-robin @forkIO@ pool, and
-- every merge is in canonical order. @-j1@ keeps the exact sequential
-- reference, so every worker count seals bit-for-bit identical module
-- manifests, boot seals, package digests, and combined digests
-- regardless of thread scheduling order.
--
-- Only @base@, @bytestring@ and @containers@ are used
-- (INV-COMP-006): hashing goes only through 'MstgCasHasher' (OS
-- crypto), never hand-written cryptography.
--
-- See Note [Deterministic Multimodule -jN Builds].
--
-- Note [Deterministic Multimodule -jN Builds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Reproducibility rests on four barrier facts. First, tasks are
-- schedule-blind: boot parsing hashes only boot text, module sealing
-- hashes only owned SCC content plus the sealed boot hash, and package
-- digests hash only dissolved-unit content, so no task observes
-- sibling scheduling; worker sharding is a pure function of canonical
-- task position (@i `mod` n@), never of thread timing. Second, the
-- merge is canonical: tasks return through per-task slots in
-- canonical order (sorted modules, chain-order packages) and unions
-- are over disjoint keys, so arrival order is unobservable; the first
-- failure in canonical order wins on every worker count. Third,
-- evidence is reporting-only: per-task worker assignment proves the
-- parallel lanes engaged, but no digest, manifest, or emitted byte
-- reads it. Fourth, boots are enforced before any wave compiles: an
-- orphan boot, a signature drift, or an un-broken SOURCE-less cycle
-- fails closed loudly, so no suspect module seals a digest.
module DeclSccMultimodJn
  ( MultimodReceipt (..)
  , ChainReceipt (..)
  , parseBootParallel
  , moduleGraphOf
  , checkBoots
  , renderMultimodManifest
  , verifyModuleManifest
  , multimodCombinedOf
  , moduleDigestOf
  , moduleDigestOfIx
  , ownerIndexOf
  , compileMultimodJn
  , compilePackageChain
  ) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Data.List (intercalate, sort, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC

import qualified MstgCasHasher as Cas
import SurfaceSyntax
  ( BootDecl (..)
  , ImportDecl (..)
  , Module (..)
  )
import ParallelUnitParser (ParseError (..), parseBootText, parseUnitParallel)
import UnitSymbolResolver (ResolvedUnit (..), resolveUnit)
import DeclSccGraph (BootMismatch (..), verifyBoot)
import DeclSccBootInterface
  ( BootIfaceDecl (..)
  , BootIfaceFile (..)
  , ModuleDepGraph (..)
  , SourceEdge (..)
  , bootIfaceHash
  , planBootModuleWaves
  )
import DeclSccToMstg
  ( DeclUnit (..)
  , SccWork (..)
  , compileDeclUnit
  , compileModulesIO
  , renderTy
  )
import DeclSccWaveScheduler (waveLevels)
import HindleyMilnerTc (Scheme)

-- | One sealed multi-module build: SOURCE-cut module waves, sorted
-- boot seals, the sorted module manifest with its digest, the
-- combined digest, the reporting-only lane count, and the dissolved
-- value-SCC count.
-- See Note [Deterministic Multimodule -jN Builds].
data MultimodReceipt = MultimodReceipt
  { mmWaves :: [[String]]
  , mmBootSeals :: [(String, String)]
  , mmManifest :: [(String, String)]
  , mmManifestDigest :: String
  , mmCombined :: String
  , mmWorkersUsed :: Int
  , mmValueSccCount :: Int
  } deriving (Eq, Show)

-- | One sealed package-chain build: per-package digests in chain
-- order, the chain digest, and the reporting-only lane count.
-- See Note [Deterministic Multimodule -jN Builds].
data ChainReceipt = ChainReceipt
  { crPackages :: [(String, String)]
  , crChainDigest :: String
  , crChainWorkers :: Int
  } deriving (Eq, Show)

-- | Hash one canonical string once through 'MstgCasHasher' (OS
-- crypto). See Note [Deterministic Multimodule -jN Builds].
hashHex :: String -> String
hashHex content = Cas.hashToHex (Cas.hashRaw (BSC.pack content))

-- | Canonical module dependency graph: ordinary imports stay while
-- @{-# SOURCE #-}@ imports are cut-points.
-- See Note [Deterministic Multimodule -jN Builds].
moduleGraphOf :: [Module] -> ModuleDepGraph
moduleGraphOf mods =
  ModuleDepGraph (Map.fromList [(modName m, modEdges m) | m <- mods])
  where
    modEdges m =
      [SourceEdge (impMod i) (impSource i) | i <- modImports m]

-- | Seal one boot file: sorted declaration lines hashed once through
-- 'MstgCasHasher' (OS crypto), reusing the canonical boot renderer so
-- declaration order never moves the seal.
-- See Note [Deterministic Multimodule -jN Builds].
bootFileSeal :: String -> [BootDecl] -> String
bootFileSeal modName decls =
  bootIfaceHash (BootIfaceFile modName (map toIface decls))
  where
    toIface one = case one of
      BData name -> BootData name
      BNewtype name -> BootData name
      BTypeSyn name -> BootData name
      BSig name ty -> BootSig name (renderTy ty)

-- | Deterministic parallel @.hs-boot@ parser over @N@ workers (@N <
-- 1@ means one worker). Inputs are sorted by module name first, tasks
-- shard round-robin over canonical position, and results merge in
-- that same order, so worker count and thread timing are
-- unobservable. Duplicate boot modules and the first parse failure in
-- canonical module order fail closed loudly.
-- See Note [Deterministic Multimodule -jN Builds].
parseBootParallel ::
  Int -> [(String, String)] -> IO (Either String [(String, [BootDecl])])
parseBootParallel nWorkers boots = case sort boots of
  [] -> return (Right [])
  ordered -> case dupBoot ordered of
    Just name ->
      return (Left ("multimod-jn: duplicate .hs-boot for module: " ++ show name))
    Nothing -> do
      results <- runBootTasks (max 1 nWorkers) ordered
      case firstBootFailure results of
        Just err -> return (Left err)
        Nothing -> return (Right [(name, decls) | (Right (name, decls), _wid) <- results])
  where
    dupBoot pairs = case pairs of
      [] -> Nothing
      [_single] -> Nothing
      ((m1, _) : (m2, _) : rest) -> case m1 == m2 of
        True -> Just m1
        False -> dupBoot ((m2, "") : rest)

-- | First boot parse failure in canonical module order, if any.
-- See Note [Deterministic Multimodule -jN Builds].
firstBootFailure ::
  [(Either String (String, [BootDecl]), Int)] -> Maybe String
firstBootFailure remaining = case remaining of
  [] -> Nothing
  ((Left err, _wid) : _rest) -> Just err
  ((Right _parsed, _wid) : rest) -> firstBootFailure rest

-- | Parse one wave of boot files on a pool of @N@ workers. Worker
-- assignment is a pure function of canonical task position, and
-- results return in task order, so scheduling is deterministic.
-- See Note [Deterministic Multimodule -jN Builds].
runBootTasks ::
  Int
  -> [(String, String)]
  -> IO [(Either String (String, [BootDecl]), Int)]
runBootTasks nWorkers ordered = do
  slots <- mapM (const newEmptyMVar) ordered
  let pairs = zip ordered slots
      n = min (max 1 nWorkers) (length pairs)
      indexed = zip [0 :: Int ..] pairs
      byWorker wid =
        [((name, src), slot) | (i, ((name, src), slot)) <- indexed, i `mod` n == wid]
  mapM_ (\wid -> forkIO (mapM_ (runBootTask wid) (byWorker wid))) [0 .. n - 1]
  mapM takeMVar slots
  where
    runBootTask wid ((name, src), slot) =
      putMVar slot (parseOne name src, wid)
    parseOne name src = case parseBootText (name ++ ".hs-boot") src of
      Left err -> Left ("multimod-jn: boot parse: " ++ peFile err ++ ": " ++ peMsg err)
      Right decls -> Right (name, decls)

-- | Canonical rendering of one module manifest: a version header plus
-- sorted @module=digest@ lines.
-- See Note [Deterministic Multimodule -jN Builds].
renderMultimodManifest :: [(String, String)] -> String
renderMultimodManifest entries =
  "multimod-manifest:v1\n" ++ concatMap renderOne entries
  where
    renderOne (modName, digest) = modName ++ "=" ++ digest ++ "\n"

-- | Require canonical manifest order plus well-formed module names
-- and 64-hex digests: unsorted, empty, or tampered lines fail closed
-- loudly and never seal a combined digest.
-- See Note [Deterministic Multimodule -jN Builds].
verifyModuleManifest :: [(String, String)] -> Either String ()
verifyModuleManifest entries = do
  mapM_ checkOne entries
  requireSorted entries
  where
    checkOne (modName, digest) = do
      case null modName of
        True -> Left "multimod-jn: manifest holds an empty module name"
        False -> Right ()
      case length digest == 64 && all isHex digest of
        True -> Right ()
        False -> Left ("multimod-jn: manifest holds a tampered digest for "
          ++ show modName)
    isHex c = c `elem` "0123456789abcdef"
    requireSorted remaining = case remaining of
      [] -> Right ()
      [_single] -> Right ()
      ((first, _d1) : rest@((second, _d2) : _more)) -> case first < second of
        True -> requireSorted rest
        False -> Left "multimod-jn: manifest is not canonically ordered"

-- | Seal one combined digest over the rendered module manifest plus
-- the dissolved scheme digest: any module, boot, or scheme move moves
-- the combined seal.
-- See Note [Deterministic Multimodule -jN Builds].
multimodCombinedOf :: [(String, String)] -> String -> String
multimodCombinedOf manifest schemeDigest =
  hashHex ("multimod-combined:v1\n" ++ renderMultimodManifest manifest
    ++ "schemes=" ++ schemeDigest ++ "\n")

-- | Canonical scheme digest: occurrence-sorted rendering of the
-- sealed schemes.
-- See Note [Deterministic Multimodule -jN Builds].
schemesDigestOf :: Map (String, String) Scheme -> String
schemesDigestOf schemes = hashHex (unlines entries)
  where
    entries =
      [show q ++ "=" ++ show scheme | (q, scheme) <- Map.toList schemes]

-- | Modules owning one SCC: every member module observes the shared
-- SCC, so a cross-module cycle SCC seals into each member module.
-- Sorted for determinism; one sorted-set construction, never 'nub'.
-- See Note [Deterministic Multimodule -jN Builds].
-- See Note [B3 DeclSCC Perf] in 'DeclSccGraph'.
ownersOf :: SccWork -> [String]
ownersOf work = Set.toAscList (Set.fromList [fst q | q <- swMembers work])

-- | Owner index of a dissolved unit: each module maps to the SCCs it
-- owns. Built once per batch, consulted per module, so sealing @M@
-- modules costs one O(S * m) pass plus O(M log M) lookups instead of
-- one O(S * m) scan per module.
-- See Note [B3 DeclSCC Perf] in 'DeclSccGraph'.
ownerIndexOf :: DeclUnit -> Map String [SccWork]
ownerIndexOf unit = Map.fromListWith (++)
  [(m, [w]) | w <- duSccWork unit, m <- ownersOf w]

-- | Canonical module digest: sorted owned-SCC content lines plus the
-- sealed boot line. Pure in the dissolved unit and the boot seals, so
-- the task is schedule-blind.
-- See Note [Deterministic Multimodule -jN Builds].
moduleDigestOf :: DeclUnit -> Map String String -> String -> String
moduleDigestOf unit bootSeals modName =
  moduleDigestOfIx (ownerIndexOf unit) bootSeals modName

-- | Index-driven worker of 'moduleDigestOf': the owner index is built
-- once per batch and shared by every module digest.
-- See Note [Deterministic Multimodule -jN Builds].
moduleDigestOfIx :: Map String [SccWork] -> Map String String -> String -> String
moduleDigestOfIx ownerIx bootSeals modName = hashHex body
  where
    owned = Map.findWithDefault [] modName ownerIx
    content =
      [swKey w ++ " " ++ swHsem w ++ " " ++ swHmstg w
      | w <- sortOn swKey owned
      ]
    bootLine = case Map.lookup modName bootSeals of
      Nothing -> "boot=none"
      Just seal -> "boot=" ++ seal
    body = "multimod-module:v1:" ++ modName ++ "\n"
      ++ unlines content ++ bootLine ++ "\n"

-- | Deterministic parallel module sealer over @N@ workers: tasks shard
-- round-robin over sorted module position and merge back in that same
-- order, so @-j1@ and @-jN@ seal identical manifests. The first failure
-- in canonical module order wins; worker evidence is reporting-only.
-- See Note [Deterministic Multimodule -jN Builds].
sealModulesPar ::
  Int -> DeclUnit -> Map String String -> [String]
  -> IO (Either String ([(String, String)], Int))
sealModulesPar nWorkers unit bootSeals mods = case mods of
  [] -> return (Right ([], 0))
  _nonEmpty -> do
    results <- runSealTasks (max 1 nWorkers) unit bootSeals mods
    case firstSealFailure results of
      Just err -> return (Left err)
      Nothing ->
        let manifest = [(modName, digest) | (Right (modName, digest), _wid) <- results]
            used = Set.size (Set.fromList [wid | (_res, wid) <- results])
        in return (Right (manifest, used))

-- | First module seal failure in canonical module order, if any.
-- See Note [Deterministic Multimodule -jN Builds].
firstSealFailure ::
  [(Either String (String, String), Int)] -> Maybe String
firstSealFailure remaining = case remaining of
  [] -> Nothing
  ((Left err, _wid) : _rest) -> Just err
  ((Right _sealed, _wid) : rest) -> firstSealFailure rest

-- | Seal one wave of modules on a pool of @N@ workers. Worker
-- assignment is a pure function of canonical module position, and
-- results return in module order, so scheduling is deterministic.
-- See Note [Deterministic Multimodule -jN Builds].
runSealTasks ::
  Int -> DeclUnit -> Map String String -> [String]
  -> IO [(Either String (String, String), Int)]
runSealTasks nWorkers unit bootSeals mods = do
  slots <- mapM (const newEmptyMVar) mods
  let pairs = zip mods slots
      n = min (max 1 nWorkers) (length pairs)
      indexed = zip [0 :: Int ..] pairs
      -- See Note [B3 DeclSCC Perf] in 'DeclSccGraph': one
      -- owner-index build shared by every task (not one scan per
      -- task), and one Map from canonical position to task (not one
      -- full scan per worker lane).
      byWorkerMap = Map.fromListWith (++)
        [(wid, [(modName, slot)])
        | (i, (modName, slot)) <- indexed, let wid = i `mod` n]
      byWorker wid =
        reverse (Map.findWithDefault [] wid byWorkerMap)
  mapM_ (\wid -> forkIO (mapM_ (runSealTask wid) (byWorker wid))) [0 .. n - 1]
  mapM takeMVar slots
  where
    ownerIx = ownerIndexOf unit
    runSealTask wid (modName, slot) = case null modName of
      True -> putMVar slot (Left "multimod-jn: manifest holds an empty module name", wid)
      False -> putMVar slot
        (Right (modName, moduleDigestOfIx ownerIx bootSeals modName), wid)

-- | Compile many modules plus their @.hs-boot@ files end to end:
-- parallel boot parsing, boot enforcement, SOURCE-cut wave planning,
-- dissolved compilation through the @-jN@ pipeline, and parallel
-- module sealing. The worker count selects every parallel schedule:
-- @1@ is the sequential reference while @N > 1@ runs every wave on
-- the deterministic pool. All schedules seal bit-for-bit identical
-- receipts. See Note [Deterministic Multimodule -jN Builds].
compileMultimodJn ::
  Int -> [(String, String)] -> [(String, String)]
  -> IO (Either String MultimodReceipt)
compileMultimodJn jobs hsFiles bootFiles = do
  parsed <- parseUnitParallel hsFiles
  case sequence parsed of
    Left err ->
      return (Left ("multimod-jn: parse: " ++ peFile err ++ ": " ++ peMsg err))
    Right mods -> do
      eBoots <- parseBootParallel jobs bootFiles
      case eBoots of
        Left err -> return (Left err)
        Right boots -> case resolveUnit mods of
          Left errs -> return (Left ("multimod-jn: resolve: "
            ++ intercalate "; " (map show errs)))
          Right ru -> case checkBoots ru boots of
            Left err -> return (Left err)
            Right bootSeals -> case planBootModuleWaves (moduleGraphOf mods) of
              Left msg -> return (Left ("multimod-jn: un-broken cycle: " ++ msg))
              Right plan -> do
                eUnit <- compileModulesIO (max 1 jobs) mods
                case eUnit of
                  Left err -> return (Left ("multimod-jn: compile: " ++ err))
                  Right unit -> do
                    let waves = waveLevels plan
                        modNames = sort (map modName mods)
                    eSealed <- sealModulesPar jobs unit bootSeals modNames
                    case eSealed of
                      Left err -> return (Left err)
                      Right (manifest, used) -> case verifyModuleManifest manifest of
                        Left err -> return (Left err)
                        Right () ->
                          let combined = multimodCombinedOf manifest
                                (schemesDigestOf (duSchemes unit))
                          in return (Right MultimodReceipt
                            { mmWaves = waves
                            , mmBootSeals = Map.toList bootSeals
                            , mmManifest = manifest
                            , mmManifestDigest = hashHex (renderMultimodManifest manifest)
                            , mmCombined = combined
                            , mmWorkersUsed = used
                            , mmValueSccCount = duValueSccCount unit
                            })

-- | Enforce every boot file: the owner must exist among the
-- implementing modules (orphans fail closed) and every boot
-- declaration must match the implementation. Returns the sorted boot
-- seals. The first failure in canonical module order wins.
-- See Note [Deterministic Multimodule -jN Builds].
-- See Note [B3 Boot Check Perf].
--
-- Note [B3 Boot Check Perf]
-- The boot-file orphan probe tested @modName `elem` ruModules ru@
-- per boot file (O(B x M) list scans). The unit module set is now
-- built once per 'checkBoots' call, so each probe costs O(log M);
-- the first failure in canonical module order still wins, so error
-- strings are byte-identical.
checkBoots :: ResolvedUnit -> [(String, [BootDecl])] -> Either String (Map String String)
checkBoots ru boots = go boots Map.empty
  where
    modSet = Set.fromList (ruModules ru)
    go remaining acc = case remaining of
      [] -> Right acc
      ((modName, decls) : rest) -> case null modName of
        True -> Left "multimod-jn: boot file has an empty module name"
        False -> case modName `Set.member` modSet of
          False -> Left ("multimod-jn: orphan .hs-boot without .hs for module "
            ++ show modName)
          True -> case verifyBoot ru modName decls of
            Left mismatches -> Left ("multimod-jn: boot mismatch in "
              ++ show modName ++ ": "
              ++ intercalate "; " [bmMsg m | m <- mismatches])
            Right () ->
              go rest (Map.insert modName (bootFileSeal modName decls) acc)

-- | Canonical per-package digest: sorted SCC content lines plus the
-- sorted scheme lines of one dissolved package unit.
-- See Note [Deterministic Multimodule -jN Builds].
packageDigestOf :: DeclUnit -> String
packageDigestOf unit = hashHex body
  where
    content =
      [swKey w ++ " " ++ swHsem w ++ " " ++ swHmstg w | w <- duSccWork unit]
    schemes =
      [show q ++ "=" ++ show scheme | (q, scheme) <- Map.toList (duSchemes unit)]
    body = "multimod-package:v1\n" ++ unlines content ++ unlines schemes

-- | Compile a chain of self-contained packages deterministically in
-- parallel: tasks shard round-robin over chain position and merge
-- back in chain order, so @-j1@ and @-jN@ seal identical per-package
-- digests and chain digests. Duplicate or empty package names fail
-- closed; the first package failure in chain order wins. Worker
-- evidence is reporting-only.
-- See Note [Deterministic Multimodule -jN Builds].
compilePackageChain ::
  Int -> [(String, [(String, String)])] -> IO (Either String ChainReceipt)
compilePackageChain jobs pkgs = case pkgs of
  [] -> return (Right (ChainReceipt [] (hashHex "pkgchain:v1:\n") 0))
  _nonEmpty -> case dupPkg (map fst pkgs) of
    Just name ->
      return (Left ("multimod-jn: duplicate package name in chain: " ++ show name))
    Nothing -> case filter (null . fst) pkgs of
      (_bad : _) -> return (Left "multimod-jn: package has an empty name")
      [] -> do
        results <- runPkgTasks (max 1 jobs) pkgs
        case firstPkgFailure results of
          Just err -> return (Left err)
          Nothing ->
            let digests = [(name, digest) | (Right (name, digest), _wid) <- results]
                used = Set.size (Set.fromList [wid | (_res, wid) <- results])
            in return (Right (ChainReceipt digests (chainDigestOf digests) used))
  where
    dupPkg names = case sort names of
      [] -> Nothing
      [_single] -> Nothing
      (first : second : rest) -> case first == second of
        True -> Just first
        False -> dupPkg (second : rest)
    chainDigestOf digests =
      hashHex ("pkgchain:v1:\n" ++ concatMap renderOne digests)
    renderOne (name, digest) = name ++ "=" ++ digest ++ ";\n"

-- | First package failure in chain order, if any.
-- See Note [Deterministic Multimodule -jN Builds].
firstPkgFailure ::
  [(Either String (String, String), Int)] -> Maybe String
firstPkgFailure remaining = case remaining of
  [] -> Nothing
  ((Left err, _wid) : _rest) -> Just err
  ((Right _built, _wid) : rest) -> firstPkgFailure rest

-- | Build one wave of packages on a pool of @N@ workers. Worker
-- assignment is a pure function of chain position, and results return
-- in chain order, so scheduling is deterministic.
-- See Note [Deterministic Multimodule -jN Builds].
runPkgTasks ::
  Int -> [(String, [(String, String)])]
  -> IO [(Either String (String, String), Int)]
runPkgTasks nWorkers pkgs = do
  slots <- mapM (const newEmptyMVar) pkgs
  let pairs = zip pkgs slots
      n = min (max 1 nWorkers) (length pairs)
      indexed = zip [0 :: Int ..] pairs
      byWorker wid =
        [((name, files), slot) | (i, ((name, files), slot)) <- indexed, i `mod` n == wid]
  mapM_ (\wid -> forkIO (mapM_ (runPkgTask wid) (byWorker wid))) [0 .. n - 1]
  mapM takeMVar slots
  where
    runPkgTask wid ((name, files), slot) = do
      result <- compileDeclUnit (max 1 nWorkers) files
      case result of
        Left err -> putMVar slot
          (Left ("multimod-jn: package " ++ show name ++ ": " ++ err), wid)
        Right unit -> putMVar slot (Right (name, packageDigestOf unit), wid)
