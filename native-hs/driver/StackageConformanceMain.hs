-- SPDX-License-Identifier: Apache-2.0
-- | @ghc-stackage-conformance@: gather, plan, build, test and report the
-- Stackage 9.14 snapshot conformance campaign. Pure Haskell over boot
-- libraries only; SHA-256 via 'MstgCasHasher' (OS crypto, never
-- hand-rolled); integrity encodings (nix base32, SRI base64) decoded by
-- small pure functions below (encodings, not cryptography).
module Main (main) where

import Data.Char (isDigit, isSpace, toLower)
import Data.List (intercalate, isInfixOf, isPrefixOf, isSuffixOf, sort, sortBy, stripPrefix)
import Data.Ord (comparing)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC8
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Directory
  ( createDirectoryIfMissing, doesDirectoryExist, doesFileExist
  , getDirectoryContents, makeAbsolute, removeDirectoryRecursive
  )
import Control.Concurrent (threadDelay)
import Data.IORef (IORef, modifyIORef, newIORef, readIORef)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>), makeRelative, takeDirectory)
import System.IO (hPutStrLn, stderr)
import MstgCasHasher (hashRaw, hashToHex)
import StackageBuilder
  ( BuildArtifacts (..), BuildOutcome (..), LinkEnv (..), TargetProbe (..)
  , Toolchain (..), archiveObjects, bootOracleLibs, bootPackageVersions
  , bootUnitIds
  , collectObjects, compileLibrary, compileTestMain, dependsUnitIds
  , detectToolchain
  , findCabalFile, firstExistingFile, ghcGlobalDb, initPkgDb
  , jvmFromSourceBootLibs
  , jvmPreemittedBootLibs, libModuleSources, libSrcDirsOf
  , linkTestMain, installedBootLibs, nativeCodeSkip, packageFlags, pkgArchivePath
  , probeJvmTarget, registerUnit, runJvmGraalLeg, runJvmLeg, safeWarningFlags, splitBucket
  , stanzaCppOptions, stanzaExtensions
  , stanzaIncludeDirs, stanzaLinkOpts, suiteMainEntry, targetProbeStatus
  , graalProbeStatus, unitConfText, waveUnitFlags
  , unlitArgsFor, unpackSdist, wavePkgDb, writeCabalMacros, macrosIncludeArgs, generatePathsModule, ghciLoadOpts
  )
import StackageCabalParser
  ( CabalFile (..), RawStanza (..), parseCabalFile, stanzaDepNames
  , closureDepNames, stanzaField, stanzaFieldList
  )
import StackageClassifier
  ( Profile (..)
  , TestSuiteType (..)
  , classifyPackage
  , profileLabel
  , testSuiteType
  )
import StackageDagPlanner
  ( DepNode (..), WavePlan (..), buildKey, planWaves, testKey
  )
import StackageDrivers (driverFor)
import StackageHashUtil
  ( expectedHex, fileShaHex, nix32ToSri, toSri
  )
import StackagePixelFacet (emitPixelJson, emitPixelPng)
import StackageProcess (ProcResult (..), runBounded)
import StackageReportEmitter
  ( CampaignReport (..), PackageRecord (..), SuiteRecord (..)
  , emitReportJson, emitReportMarkdown, emptyReport
  )
import StackageSnapshotModel
  ( HashKind (..), PackageEntry (..), PackageSource (..), Snapshot (..)
  , defaultTargetProfile, emitSnapshotJson, entryKey, parseSnapshotJson
  )
import StackageTestRunner
  ( LegResult (..), compareLegs, defaultTestEnv, runLeg, verdictLabel
  )

-- ------------------------------------------------------------- CLI options

-- | Parse @--key value@ \/ @--flag@ arguments.
parseOpts :: [String] -> Map.Map String String
parseOpts [] = Map.empty
parseOpts (a:rest)
  | "--" `isPrefixOf` a =
      case break (== '=') (drop 2 a) of
        (k, '=':v) -> Map.insert k v (parseOpts rest)
        (k, _) -> case rest of
          (v:vs)
            | not ("--" `isPrefixOf` v) -> Map.insert k v (parseOpts vs)
            | otherwise -> Map.insert k "1" (parseOpts rest)
          [] -> Map.insert k "1" Map.empty
  | otherwise = parseOpts rest

opt :: Map.Map String String -> String -> String -> String
opt m k def = Map.findWithDefault def k m

-- Note [B3 Stackage Driver Perf]
--   Quadratic list scans are replaced without changing any output:
--   order-preserving nubOrd (O(N log N) Set dedup) for every former
--   quadratic dedup; strict Set probes for package and dependency
--   membership (bootOracleSet, jvmFromSourceSet, closure and seed
--   key sets); one shared field Map per snapshot object is handled
--   in StackageSnapshotModel; Data.List.isInfixOf replaces the
--   hand-rolled suffix scans; closure resolution threads
--   visited-pair and name sets instead of rescanning the done list;
--   wave indices are hoisted into a Map. Zero new flags.

-- | Order-preserving deduplication in O(N log N) via a 'Set' probe
-- (see Note [B3 Stackage Driver Perf]).
nubOrd :: Ord a => [a] -> [a]
nubOrd = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Strict boot-library probes (see Note [B3 Stackage Driver Perf]):
-- O(log N) membership over the pinned boot sets.
bootOracleSet :: Set.Set String
bootOracleSet = Set.fromList bootOracleLibs

-- | Strict from-source boot-library probe (see Note [B3 Stackage
-- Driver Perf]).
jvmFromSourceSet :: Set.Set String
jvmFromSourceSet = Set.fromList jvmFromSourceBootLibs

usage :: String
usage =
  unlines
    [ "ghc-stackage-conformance: Stackage 9.14 snapshot conformance campaign"
    , "  gather --yaml SNAP.yaml --pins A.nix [--pins B.nix] [--manifest PREFETCH] --out-json S.json --out-nix S.nix --upstream NAME"
    , "  prefetch-list --snapshot S.json --tiers a,b,c --out LIST [--cabal-dir DIR]"
    , "  plan --snapshot S.json [--index-dir IDX] [--tiers a,b] [--out PLAN] [--cabal-dir DIR]"
    , "  run-all --snapshot S.json --sdists DIR --work DIR --report-dir DIR [--index-dir IDX] [--tiers a,b] [--resume] [--target-ghc none]"
    , "  report --snapshot S.json --work DIR --report-dir DIR"
    ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("gather":rest) -> cmdGather (parseOpts rest)
    ("prefetch-list":rest) -> cmdPrefetchList (parseOpts rest)
    ("plan":rest) -> cmdPlan (parseOpts rest)
    ("run-all":rest) -> cmdRunAll (parseOpts rest)
    ("report":rest) -> cmdReport (parseOpts rest)
    ("probe-pkg":rest) -> cmdProbePkg (parseOpts rest)
    _ -> do
      hPutStrLn stderr usage
      exitFailure

-- ------------------------------------------------------- snapshot.yaml

-- | Split @name-ver@: version is the trailing @-DIGIT...@ segment run.
splitPkgId :: String -> (String, String)
splitPkgId s =
  let parts = splitDash s
   in case breakRev parts of
        Just (n, v) -> (n, v)
        Nothing -> (s, "0")
  where
    splitDash x = case break (== '-') x of
      (a, '-':b) -> a : splitDash b
      (a, _) -> [a]
    breakRev ps =
      let (vsegs, rest) = span isVerSeg (reverse ps)
       in if null vsegs
            then Nothing
            else
              Just
                ( intercalate "-" (reverse rest)
                , intercalate "-" (reverse vsegs)
                )
    isVerSeg seg = case seg of
      (c:_) -> isDigit c
      [] -> False

parseSnapshotYaml :: String -> (String, [(String, String, String, Integer)])
parseSnapshotYaml content = (compiler, pkgs)
  where
    ls = lines content
    compiler =
      case [trim (drop (length ("compiler:" :: String)) (trim l)) | l <- ls, "compiler:" `isInfixOf` l] of
        (c:_) -> c
        [] -> "ghc-9.12"
    pkgs = go ls
    go [] = []
    go (l:rest)
      | "- hackage: " `isPrefixOf` trim l =
          let spec = drop (length ("- hackage: " :: String)) (trim l)
              (nv, hashSize) = break (== '@') spec
              (name, ver) = splitPkgId nv
              (h, sz) = case hashSize of
                ('@':hs) ->
                  let (hh, ss) = break (== ',') hs
                   in (drop (length ("sha256:" :: String)) hh, readInt (drop 1 ss))
                _ -> ("", 0)
              (ph, psz, rest2) = pantry rest
           in (name, ver, if null h then ph else "pantry:" ++ ph, fromIntegral (if sz == 0 then psz else sz))
                : go rest2
      | otherwise = go rest
    -- Real Stackage yaml nests the content-tree hash on following lines:
    -- @  pantry-tree:@, @    sha256: <hex>@, @    size: <n>@.
    pantry (a:b:c:rest)
      | "pantry-tree:" `isInfixOf` a
      , "sha256:" `isInfixOf` b =
          let h = trim (dropAfter ':' b)
              s =
                if "size" `isInfixOf` c
                  then readInt (trim (dropAfter ':' c))
                  else 0
           in (h, s, rest)
    pantry rest = ("", 0, rest)
    readInt s = case reads (takeWhile (\c -> isDigit c || c == '-') s) of
      [(n, _)] -> n :: Integer
      _ -> 0
    dropAfter c s = case dropWhile (/= c) s of
      (_:r) -> r
      [] -> []
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- ------------------------------------------------------- nix pins

-- | Parse @"<pkg-ver>" = fetchurl { url = "U"; sha256 = "H"; };@ and
-- @hash = "sha256-..."@ (SRI) forms.
parseNixPins :: String -> [(String, String, String, String)]
parseNixPins content = go (lines content) Nothing
  where
    go [] _ = []
    go (l:ls) cur =
      let t = trim l
       in case cur of
            Nothing ->
              case quotedPkg t of
                Just pv -> go ls (Just (pv, "", "", ""))
                Nothing -> go ls Nothing
            Just (pv, url, hash, kind) ->
              let url2 = if "url = " `isPrefixOf` t then extractQ t else url
                  (hash2, kind2) =
                    if "sha256 = " `isPrefixOf` t
                      then (extractQ t, "nix32")
                      else
                        if "hash = " `isPrefixOf` t
                          then (extractQ t, "sri")
                          else (hash, kind)
               in if "}" `isPrefixOf` t
                    then
                      if null url2 || null hash2
                        then go ls Nothing
                        else (pv, url2, hash2, kind2) : go ls Nothing
                    else go ls (Just (pv, url2, hash2, kind2))
    quotedPkg t = case t of
      ('"':r) -> case break (== '"') r of
        (pv, '"':_) -> Just pv
        _ -> Nothing
      _ -> Nothing
    extractQ t = case dropWhile (/= '"') t of
      ('"':r) -> takeWhile (/= '"') r
      _ -> ""
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- ------------------------------------------------------- prefetch manifest

-- | Manifest lines: @name ver url sri-hex-or-sri [tier|test]@.
parseManifest :: String -> [(String, String, String, String, String)]
parseManifest = foldr add []
  . filter (not . null)
  . map (takeWhile (/= '#'))
  . lines
  where
    add l acc = case words l of
      (n:v:u:h:rest) -> (n, v, u, h, srcOf rest) : acc
      _ -> acc
    srcOf ("test":_) = "test"
    srcOf ("infra":_) = "test"
    srcOf _ = "tier"

-- ------------------------------------------------------- gather

cmdGather :: Map.Map String String -> IO ()
cmdGather m = do
  let yamlPath = opt m "yaml" ""
      pinsPaths = words (opt m "pins" "")
      manifestPath = opt m "manifest" ""
      outJson = opt m "out-json" "stackage-914-snapshot.json"
      outNix = opt m "out-nix" "stackage-914-snapshot.nix"
      upstream = opt m "upstream" "nightly-2026-11-22"
  yaml <- readFile yamlPath
  let (compiler, pkgs) = parseSnapshotYaml yaml
  pinsContent <- mapM readFile pinsPaths
  let pins = concatMap parseNixPins pinsContent
      pinMap = Map.fromList [(pv, (u, h, k)) | (pv, u, h, k) <- pins]
  manif <- if null manifestPath
    then return []
    else fmap parseManifest (readFile manifestPath)
  let manifMap = Map.fromList [((n ++ "-" ++ v), (u, h, s)) | (n, v, u, h, s) <- manif]
      mkEntry (name, ver, pantryInfo, size) =
        let key = name ++ "-" ++ ver
         in case Map.lookup key manifMap of
              Just (u, h, s) ->
                let src = if s == "test" then SourceTestInfra else SourceTierPrefetch
                 in PackageEntry name ver HashSdistSri (toSri h) (Just size) src (Just u)
              Nothing -> case Map.lookup key pinMap of
                Just (u, h, k) ->
                  let (hk, sri) =
                        if k == "sri"
                          then (HashSdistSri, h)
                          else (HashNixBase32, h)
                   in PackageEntry name ver hk sri (Just size) SourcePinnedNix (Just u)
                Nothing ->
                  let (ph, psz) = case stripPrefix "pantry:" pantryInfo of
                        Just x -> (x, size)
                        Nothing -> (pantryInfo, size)
                   in PackageEntry name ver (if null ph then HashNone else HashPantryTree) ph (Just psz) SourceSnapshotNightly Nothing
      entries = map mkEntry pkgs
      yamlKeys = map (\(n, v, _, _) -> n ++ "-" ++ v) pkgs
      yamlKeySet = Set.fromList yamlKeys
      -- Manifest/pin entries absent from the upstream yaml (e.g. tier
      -- packages at oracle-9.14 versions newer than the nightly's) are
      -- added explicitly so every build-seed package has a catalog entry.
      extra =
        [ PackageEntry n v HashSdistSri (toSri h) Nothing src (Just u)
        | (n, v, u, h, s) <- manif
        , Set.notMember (n ++ "-" ++ v) yamlKeySet
        , let src = if s == "test" then SourceTestInfra else SourceTierPrefetch
        ]
      snap =
        Snapshot
          { snapName = "stackage-914"
          , snapUpstream = upstream
          , snapCompiler = compiler
          , snapPackages = entries ++ extra
          }
  writeFile outJson (emitSnapshotJson snap)
  writeFile outNix (emitSnapshotNix snap)
  putStrLn
    ("gather: " ++ show (length entries + length extra) ++ " packages ("
      ++ show (length extra) ++ " tier/infra extras), compiler " ++ compiler)

-- | @fetchurl@ map over entries with real sdist hashes.
emitSnapshotNix :: Snapshot -> String
emitSnapshotNix snap =
  unlines
    ( [ "# SPDX-License-Identifier: Apache-2.0"
      , "# Stackage 9.14 snapshot sdist pins (upstream " ++ snapUpstream snap ++ ")."
      , "# Generated by ghc-stackage-conformance gather; do not edit by hand."
      , "# Pantry-tree hashes are content-tree hashes, NOT sdist hashes, and are"
      , "# therefore absent here; only entries with verified sdist SHA-256 appear."
      , "{ fetchurl }:"
      , "{"
      ]
       ++ [ "  \"" ++ entryKey e ++ "\" = fetchurl {"
              ++ " url = \"" ++ maybe "" id (peUrl e) ++ "\";"
              ++ " hash = \"" ++ sriOf e ++ "\";"
              ++ " };"
          | e <- sortBy (comparing entryKey) (snapPackages snap)
          , hasSdist e
          ]
       ++ ["}"]
    )
  where
    hasSdist e = peHashKind e == HashSdistSri || peHashKind e == HashNixBase32
    sriOf e = case peHashKind e of
      HashSdistSri -> peHash e
      HashNixBase32 -> nix32ToSri (peHash e)
      _ -> ""

-- ------------------------------------------------------- shared campaign helpers

loadSnapshot :: FilePath -> IO Snapshot
loadSnapshot p = do
  content <- readFile p
  case parseSnapshotJson content of
    Right s -> return s
    Left e -> do
      hPutStrLn stderr ("snapshot parse failed: " ++ e)
      exitFailure

tierKeys :: Map.Map String String -> [String]
tierKeys m = words (map commaToSpace (opt m "tiers" ""))
  where
    commaToSpace ',' = ' '
    commaToSpace c = c

-- | Optional on-disk .cabal cache (--cabal-dir).
cacheOpt :: Map.Map String String -> Maybe FilePath
cacheOpt m = case opt m "cabal-dir" "" of
  "" -> Nothing
  d -> Just d

snapshotVersionMap :: Snapshot -> Map.Map String String
snapshotVersionMap snap =
  Map.fromListWith (\_ old -> old) [(peName e, peVersion e) | e <- snapPackages snap]

-- | Fetch a @.cabal@ file from Hackage (curl; hermetic campaign host
-- only), with bounded retries against transient network failures.
fetchCabal :: String -> String -> IO (Either String String)
fetchCabal name ver = attempt (3 :: Int)
  where
    url =
      "https://hackage.haskell.org/package/" ++ name ++ "-" ++ ver
        ++ "/" ++ name ++ ".cabal"
    attempt :: Int -> IO (Either String String)
    attempt n = do
      r <- runBounded 60 "curl" ["-fsS", "--max-time", "30", url] Nothing []
      case prExit r of
        ExitSuccess ->
          if null (prStdout r) || "Page not found" `isPrefixOf` prStdout r
            then return (Left ("cabal fetch empty/404: " ++ url))
            else return (Right (prStdout r))
        _
          | n > 1 -> attempt (n - 1)
          | otherwise -> return (Left ("curl failed: " ++ take 200 (prStderr r)))

-- | Resolve the full build closure: tier seeds (lib+test deps) plus
-- recursive lib deps, versions from the snapshot (tier keys pinned).
-- Returns @(name, version, raw .cabal content, parsed file)@.
resolveClosure
  :: Snapshot -> [String] -> Maybe FilePath -> IO [(String, String, String, CabalFile)]
resolveClosure snap seeds mCacheDir = go [] Set.empty Set.empty normSeeds
  where
    vmap = snapshotVersionMap snap
    seedVers = Map.fromList (map splitKey seeds)
    splitKey k =
      let (n, v) = splitPkgId k
       in (n, v)
    pickVer n = case Map.lookup n seedVers of
      Just v | v /= "0" -> v
      _ -> Map.findWithDefault "0" n vmap
    normSeeds = nubOrd [(n, pickVer n) | (n, _) <- map splitKey seeds]
    isNameLine l =
      let t = map toLower (dropWhile isSpace l)
       in "name:" `isPrefixOf` t
    go done _ _ [] = return (reverse done)
    go done pairSet nameSet ((n, v) : todo)
      | Set.member (n, v) pairSet = go done pairSet nameSet todo
      | otherwise = do
          r <- fetchCached n v mCacheDir
          threadDelay 1000000
          case r of
            Left e -> do
              hPutStrLn stderr ("resolve: " ++ n ++ "-" ++ v ++ ": " ++ e)
              go done pairSet nameSet todo
            Right content
              | not (any isNameLine (lines content)) -> do
                  hPutStrLn stderr ("resolve: " ++ n ++ "-" ++ v ++ ": truncated cabal content")
                  go done pairSet nameSet todo
              | otherwise ->
                  case parseCabalFile defaultTargetProfile Map.empty content n of
                Left e -> do
                  hPutStrLn stderr ("resolve parse: " ++ n ++ ": " ++ e)
                  go done pairSet nameSet todo
                Right cf
                  | not (any (\s -> rsKind s `elem` ["library", "executable", "test-suite", "benchmark"]) (cfStanzas cf)) -> do
                      hPutStrLn stderr ("resolve: " ++ n ++ "-" ++ v ++ ": no stanzas parsed")
                      go done pairSet nameSet todo
                  | otherwise -> do
                  let -- Every closure member contributes library AND
                      -- test-suite dependencies (Wave 3): suites of
                      -- HUnit\/QuickCheck\/tasty\/Diff consumers resolve
                      -- their real upstream test suites topologically
                      -- instead of reporting @missing-deps@. Library
                      -- waves still order on library edges alone
                      -- ('pkgLibEdges'); test edges only gate suite
                      -- readiness ('pkgTestEdges').
                      wantDs = closureDepNames cf
                      newDeps =
                        [ (d, pickVer d)
                        | d <- wantDs
                        , Set.notMember d bootOracleSet
                        , Set.notMember d nameSet
                        , Map.member d vmap
                        ]
                  go ((n, v, content, cf) : done) (Set.insert (n, v) pairSet) (Set.insert n nameSet) (todo ++ newDeps)

-- | Fetch with on-disk cache; paces requests to stay under rate limits.
fetchCached :: String -> String -> Maybe FilePath -> IO (Either String String)
fetchCached n v mDir = case (mDir >>= (\d -> Just (d </> (n ++ "-" ++ v ++ ".cabal")))) of
  Just p -> do
    e <- doesFileExist p
    if e
      then fmap Right (readFile p)
      else do
        r <- fetchCabal n v
        case r of
          Right c -> do
            createDirectoryIfMissing True (takeDirectory p)
            writeFile p c
            return (Right c)
          Left err -> return (Left err)
  Nothing -> fetchCabal n v

-- | @probe-pkg@: print parsed name, stanza kinds, library/test dep names
-- and computed wave edges for one cached .cabal file (build diagnostics).
cmdProbePkg :: Map.Map String String -> IO ()
cmdProbePkg m = do
  let n = opt m "pkg" ""
      v = opt m "ver" ""
      dir = opt m "cabal-dir" "cabals"
  content <- readFile (dir </> (n ++ "-" ++ v ++ ".cabal"))
  case parseCabalFile defaultTargetProfile Map.empty content n of
    Left e -> putStrLn ("parse-error: " ++ e)
    Right cf -> do
      let libDs = nubOrd [d | s <- cfStanzas cf, rsKind s == "library", d <- stanzaDepNames s]
          tstDs = nubOrd [d | s <- cfStanzas cf, rsKind s == "test-suite", d <- stanzaDepNames s]
      putStrLn ("cfName=" ++ show (cfName cf))
      putStrLn ("stanzas=" ++ show [(rsKind s, rsName s) | s <- cfStanzas cf])
      putStrLn ("libDeps=" ++ show libDs)
      putStrLn ("testDeps=" ++ show tstDs)

-- | Abort unless every build seed resolved (a missing seed would silently
-- shrink the campaign).
requireSeeds :: [String] -> [(String, String, String, CabalFile)] -> IO ()
requireSeeds seeds closure = do
  let have = map (\(a, b, _, _) -> (a, b)) closure
      missing =
        [ k
        | k <- seeds
        , let (n, v) = splitPkgId k
        , not (any (\(a, b) -> (a == n && (v == "0" || b == v)) || (a ++ "-" ++ b) == k) have)
        ]
  if null missing
    then return ()
    else do
      hPutStrLn stderr ("missing seeds: " ++ unwords missing)
      exitFailure

-- | @prefetch-list@: print @name ver url@ lines for the build closure.
cmdPrefetchList :: Map.Map String String -> IO ()
cmdPrefetchList m = do
  snap <- loadSnapshot (opt m "snapshot" "stackage-914-snapshot.json")
  let seeds = tierKeys m
  closure <- resolveClosure snap seeds (cacheOpt m)
  let out = opt m "out" ""
      ls =
        [ n ++ " " ++ v ++ " https://hackage.haskell.org/package/" ++ n ++ "-" ++ v
            ++ "/" ++ n ++ "-" ++ v ++ ".tar.gz"
        | (n, v, _, _) <- closure
        ]
  if null out
    then mapM_ putStrLn ls
    else writeFile out (unlines ls)
  hPutStrLn stderr ("prefetch-list: " ++ show (length ls) ++ " packages")


-- | Library build edges: @library@ stanza deps inside the closure.
-- These alone fix the build-wave order.
-- Self-edges are excluded: they are satisfied by the package's own build.
pkgLibEdges :: CabalFile -> Set.Set String -> [String]
pkgLibEdges cf closureSet =
  sort
    (nubOrd
       [ d
       | s <- cfStanzas cf
       , rsKind s == "library"
       , d <- stanzaDepNames s
       , Set.member d closureSet
       , d /= cfName cf
       ])

-- | Test-scheduling edges: @test-suite@ stanza deps inside the closure.
-- Used only for suite readiness ('wpTestReady'), never for build waves.
pkgTestEdges :: CabalFile -> Set.Set String -> [String]
pkgTestEdges cf closureSet =
  sort
    (nubOrd
       [ d
       | s <- cfStanzas cf
       , rsKind s == "test-suite"
       , d <- stanzaDepNames s
       , Set.member d closureSet
       , d /= cfName cf
       ])

-- | OS-exclusion marker for the planner: packages whose profile is
-- OS-excluded are pruned with upstream-blocker attribution.
osExcluded :: String -> CabalFile -> Maybe String
osExcluded n cf = case classifyPackage n (cfStanzas cf) of
  (ProfileOsExcluded why, _) -> Just why
  _ -> Nothing

-- | @plan@: waves over the resolved closure with profiles and CAS keys.
cmdPlan :: Map.Map String String -> IO ()
cmdPlan m = do
  snap <- loadSnapshot (opt m "snapshot" "stackage-914-snapshot.json")
  let seeds = tierKeys m
  closure <- resolveClosure snap seeds (cacheOpt m)
  let closureNames = map (\(a, _, _, _) -> a) closure
      closureSet = Set.fromList closureNames
      nodes =
        [ DepNode
            { dnName = n
            , dnVersion = v
            , dnDeps = pkgLibEdges cf closureSet
            , dnTestDeps = pkgTestEdges cf closureSet
            , dnExcluded = osExcluded n cf
            , dnEdgesUnknown = False
            }
        | (n, v, _, cf) <- closure
        ]
      plan = planWaves nodes
      out = opt m "out" ""
      txt =
        unlines
          ( ("waves: " ++ show (length (wpWaves plan)))
            : concatMap waveLines (zip [0 :: Int ..] (wpWaves plan))
              ++ ("test-ready:" : readyLines)
          )
      waveLines (i, w) = [("Wave " ++ show i ++ ": " ++ intercalate ", " w)]
      readyLines =
        ["TestReady " ++ p ++ ": wave " ++ show w | (p, w) <- wpTestReady plan]
  if null out
    then putStr txt
    else writeFile out txt
  hPutStrLn stderr ("plan: " ++ show (length nodes) ++ " nodes")
  mapM_ (hPutStrLn stderr . ("blocked: " ++) . show) (take 5 (wpBlocked plan))

-- ------------------------------------------------------- receipts

receiptDir :: FilePath -> FilePath
receiptDir work = work </> "receipts"

receiptPath :: FilePath -> String -> FilePath
receiptPath work pkg = receiptDir work </> (pkg ++ ".receipt")

-- | Receipts stay single-line per key: newlines in suite details are
-- flattened on write (the reader takes the line verbatim).
flatNL :: Char -> Char
flatNL '\n' = ' '
flatNL c = c

writeReceipt :: FilePath -> PackageRecord -> [FilePath] -> [FilePath] -> IO ()
writeReceipt work p srcDirs objs = do
  createDirectoryIfMissing True (receiptDir work)
  let ls =
        [ "package=" ++ prName p
        , "version=" ++ prVersion p
        , "profile=" ++ prProfile p
        , "reasons=" ++ intercalate ";" (prProfileReasons p)
        , "wave=" ++ show (prWave p)
        , "buildKey=" ++ prBuildKey p
        , "buildStatus=" ++ prBuildStatus p
        , "suites=" ++ show (length (prSuites p))
        , "receiptSrcDirs=" ++ intercalate ";" srcDirs
        , "receiptObjects=" ++ intercalate ";" objs
        ]
        ++ concatMap suiteLines (zip [0 :: Int ..] (prSuites p))
      suiteLines (i, s) =
        [ "suite." ++ show i ++ ".name=" ++ srSuite s
        , "suite." ++ show i ++ ".origin=" ++ srOrigin s
        , "suite." ++ show i ++ ".type=" ++ srSuiteType s
        , "suite." ++ show i ++ ".profile=" ++ srProfile s
        , "suite." ++ show i ++ ".nativeExit=" ++ maybe "none" show (srNativeExit s)
        , "suite." ++ show i ++ ".targetExit=" ++ maybe "none" show (srTargetExit s)
        , "suite." ++ show i ++ ".verdict=" ++ srVerdict s
        , "suite." ++ show i ++ ".detail=" ++ map flatNL (srDetail s)
        , "suite." ++ show i ++ ".graalExit=" ++ maybe "none" show (srGraalExit s)
        , "suite." ++ show i ++ ".graalVerdict=" ++ srGraalVerdict s
        , "suite." ++ show i ++ ".graalDetail=" ++ map flatNL (srGraalDetail s)
        , "suite." ++ show i ++ ".repro=" ++ map flatNL (srRepro s)
        , "suite." ++ show i ++ ".testKey=" ++ srTestKey s
        ]
  writeFile (receiptPath work (prName p ++ "-" ++ prVersion p)) (unlines ls)

readReceipt :: FilePath -> String -> IO (Maybe (PackageRecord, [FilePath], [FilePath]))
readReceipt work pkg = do
  let p = receiptPath work pkg
  e <- doesFileExist p
  if not e
    then return Nothing
    else do
      content <- readFile p
      let kv =
            Map.fromList
              [ (k, v)
              | l <- lines content
              , (k, '=':v) <- [break (== '=') l]
              ]
          get k = Map.findWithDefault "" k kv
          nSuites = case reads (get "suites") of
            [(n, _)] -> n :: Int
            _ -> 0
          suites =
            [ SuiteRecord
                { srPackage = get "package"
                , srSuite = get ("suite." ++ show i ++ ".name")
                , srOrigin = get ("suite." ++ show i ++ ".origin")
                , srSuiteType = get ("suite." ++ show i ++ ".type")
                , srProfile = get ("suite." ++ show i ++ ".profile")
                , srNativeExit = parseExit (get ("suite." ++ show i ++ ".nativeExit"))
                , srTargetExit = parseExit (get ("suite." ++ show i ++ ".targetExit"))
                , srVerdict = get ("suite." ++ show i ++ ".verdict")
                , srDetail = get ("suite." ++ show i ++ ".detail")
                , srGraalExit = parseExit (get ("suite." ++ show i ++ ".graalExit"))
                , srGraalVerdict = get ("suite." ++ show i ++ ".graalVerdict")
                , srGraalDetail = get ("suite." ++ show i ++ ".graalDetail")
                , srRepro = get ("suite." ++ show i ++ ".repro")
                , srBuildKey = get "buildKey"
                , srTestKey = get ("suite." ++ show i ++ ".testKey")
                }
            | i <- [0 .. nSuites - 1]
            ]
      return
        (Just
           ( PackageRecord
               { prName = get "package"
               , prVersion = get "version"
               , prProfile = get "profile"
               , prProfileReasons = splitSemi (get "reasons")
               , prWave = case reads (get "wave") of
                   [(n, _)] -> n
                   _ -> 0
               , prBuildKey = get "buildKey"
               , prBuildStatus = get "buildStatus"
               , prSuites = suites
               }
           , splitSemi (get "receiptSrcDirs")
           , splitSemi (get "receiptObjects")
           ))
  where
    parseExit "none" = Nothing
    parseExit s = case reads s of
      [(n, _)] -> Just n
      _ -> Nothing
    splitSemi s = case break (== ';') s of
      (a, ';':b) -> a : splitSemi b
      (a, _) -> [a | not (null a)]

-- ------------------------------------------------------- run-all

data BuiltLib = BuiltLib
  { blName :: String
  , blVersion :: String
  , blSrcDirs :: [FilePath]
  , blObjects :: [FilePath]
  , blArchive :: Maybe FilePath
  , blBuildDir :: FilePath
  , blIncDirs :: [FilePath]
  , blLinkOpts :: [String]
  , blKey :: String
  } deriving (Eq, Show)

-- | Find the sdist tarball for a package in the sdists dir.
findTarball :: FilePath -> String -> String -> IO (Maybe FilePath)
findTarball dir name ver = do
  let direct = dir </> (name ++ "-" ++ ver ++ ".tar.gz")
  e <- doesFileExist direct
  if e
    then return (Just direct)
    else do
      entries <- getDirectoryContents dir
      let cands =
            [ dir </> x
            | x <- entries
            , (name ++ "-" ++ ver) `isPrefixOf` x
            , ".tar.gz" `isSuffixOf'` x
            ]
      return (firstJust cands)
  where
    isSuffixOf' suf s = drop (length s - length suf) s == suf
    firstJust [] = Nothing
    firstJust (x:_) = Just x

cmdRunAll :: Map.Map String String -> IO ()
cmdRunAll m = do
  -- Absolute campaign roots: library/suite/driver compiles run with
  -- per-package build dirs as cwd, so every invocation-relative path
  -- (package DB, -outputdir, -i dirs, .hsc inputs, C sources, archives,
  -- receipts) must already be absolute. A relative --work otherwise
  -- resolves under each package's own source dir and fails the whole
  -- from-source wave with a missing package DB. 'makeAbsolute' is pure
  -- (no existence requirement), so missing dirs still absolutize.
  snapPath <- makeAbsolute (opt m "snapshot" "stackage-914-snapshot.json")
  sdists <- makeAbsolute (opt m "sdists" "sdists")
  work <- makeAbsolute (opt m "work" "work")
  reportDir <-
    makeAbsolute (opt m "report-dir" (opt m "work" "work" </> "reports"))
  mCacheDir <- mapM makeAbsolute (cacheOpt m)
  snap <- loadSnapshot snapPath
  let seeds = tierKeys m
      resume = Map.member "resume" m
      seedCfg = "seed-42"
      -- v4: suite\/driver links consume one @libpkg.a@ static archive
      -- per built library instead of the raw @.o@ list (WO71g: GHC's
      -- @cc@ spawn died with @posix_spawnp: resource exhausted@ past
      -- @ARG_MAX@ once 47+ libraries' objects accumulated; archives
      -- also stop @ld@ pulling unreferenced objects with unused FFI
      -- symbols). v3: boot libraries resolve to the oracle global-DB
      -- units and suite\/driver compiles run under cwd isolation.
      -- v5: suite records now carry BOTH JVM legs (Temurin 25 verdict
      -- plus GraalVM 25 graalVerdict) and receipts persist them, so the
      -- receipt\/build-key domain changed and every Wave-1 receipt
      -- misses by key (forced honest rebuild, never a stale reuse).
      -- v6: every from-source built library registers as a wave
      -- package-DB unit (stamped @-this-unit-id@), so downstream units
      -- resolve installed @.hi@ files instead of recompiling unpacked
      -- sources; v5 @.hi@ files lack unit stamps, hence a forced
      -- honest rebuild (never a stale reuse).
      artifactAbi = "artifact-abi-v6"
      targetId = "native-oracle-9.14+jvm-temurin-25+jvm-graalvm-25"
  createDirectoryIfMissing True work
  tc <- detectToolchain
  putStrLn ("toolchain ghc: " ++ tcGhc tc)
  -- v6: every from-source built library registers as a wave package-DB
  -- unit (@work\/pkgdb@, stamped @-this-unit-id@), so downstream
  -- libraries, suites and drivers resolve single-instance units through
  -- installed @.hi@ files instead of recompiling unpacked sources. The
  -- ABI bump forces an honest rebuild: v5 @.hi@ files lack unit stamps
  -- and would otherwise poison downstream unit resolution.
  pkgInit <- initPkgDb tc (wavePkgDb work)
  case pkgInit of
    Left err -> do
      hPutStrLn stderr ("run-all: " ++ err)
      exitFailure
    Right () -> return ()
  probed <- probeJvmTarget
  -- Hermetic pin for regression tests: `--target-ghc none` forces the
  -- JVM legs to the explicit `target-backend-unavailable` bucket even
  -- when an installed backend is visible under `.build/` (e.g. a local
  -- `jvm-unknown-java25-ghc` build). The campaign verdicts then pin the
  -- unavailable backend explicitly instead of depending on ambient
  -- build artifacts.
  let jvmProbe = case map toLower (opt m "target-ghc" "") of
        v | v `elem` ["none", "unavailable", "off", "disabled"] ->
              TargetUnavailable ("pinned: --target-ghc " ++ v)
        _ -> probed
  case jvmProbe of
    TargetAvailable {} -> putStrLn "jvm target: available"
    TargetUnavailable why -> putStrLn ("jvm target: UNAVAILABLE (" ++ take 120 why ++ ")")
  closure <- resolveClosure snap seeds mCacheDir
  requireSeeds seeds closure
  let entryMap =
        Map.fromList [(entryKey e, e) | e <- snapPackages snap]
      closureNames = map (\(a, _, _, _) -> a) closure
      closureSet = Set.fromList closureNames
      nodes =
        [ DepNode
            { dnName = n
            , dnVersion = v
            , dnDeps = pkgLibEdges cf closureSet
            , dnTestDeps = pkgTestEdges cf closureSet
            , dnExcluded = osExcluded n cf
            , dnEdgesUnknown = False
            }
        | (n, v, _, cf) <- closure
        ]
      plan = planWaves nodes
      cfMap = Map.fromList [((n ++ "-" ++ v), (raw, cf)) | (n, v, raw, cf) <- closure]
      verMap = Map.fromList [(n, v) | (n, v, _, _) <- closure]
  putStrLn ("waves: " ++ show (length (wpWaves plan)))
  (built, (cacheHits, cacheMisses)) <-
    buildWaves jvmProbe tc snap entryMap cfMap plan work sdists seeds seedCfg artifactAbi targetId resume verMap
  writeFile (work </> "cache-counts") ("hits=" ++ show cacheHits ++ " misses=" ++ show cacheMisses ++ "\n")
  let pkgs =
        sortBy
          (comparing prName)
          (map snd (Map.toList built))
      report =
        (emptyReport :: CampaignReport)
          { crUpstream = snapUpstream snap
          , crCompiler = snapCompiler snap
          , crArtifactAbi = artifactAbi
          -- The header names the LIVE probe outcome, never a hardcoded
          -- blocked message.
          , crTargetStatus = targetProbeStatus jvmProbe
          , crGraalStatus = graalProbeStatus jvmProbe
          , crCacheHits = cacheHits
          , crCacheMisses = cacheMisses
          , crPackages = pkgs
          }
  createDirectoryIfMissing True reportDir
  writeFile (reportDir </> "stackage-914-conformance.json") (emitReportJson report)
  writeFile (reportDir </> "STACKAGE-914-CONFORMANCE.md") (emitReportMarkdown report)
  writeFile (reportDir </> "pixel-matrix.json") (emitPixelJson report)
  B.writeFile (reportDir </> "pixel-matrix.png") (B.pack (emitPixelPng report))
  writeFile (work </> "campaign-state.json") (emitReportJson report)
  putStrLn
    ("run-all: " ++ show (length pkgs) ++ " packages, "
       ++ show (length (concatMap prSuites pkgs)) ++ " suites")

buildWaves
  :: TargetProbe
  -> Toolchain
  -> Snapshot
  -> Map.Map String PackageEntry
  -> Map.Map String (String, CabalFile)
  -> WavePlan
  -> FilePath
  -> FilePath
  -> [String]
  -> String
  -> String
  -> String
  -> Bool
  -> Map.Map String String
  -> IO (Map.Map String PackageRecord, (Int, Int))
-- | Rooted library source dirs of every unpacked closure package (built
-- or not): the from-source fallback for drivers whose dependencies did
-- not build.
unpackedSrcMap
  :: Map.Map String (String, CabalFile) -> FilePath
  -> IO (Map.Map String [FilePath])
unpackedSrcMap cfMap work = do
  pairs <- mapM one (Map.toList cfMap)
  return (Map.fromList [(n, ds) | (n, ds) <- pairs, not (null ds)])
  where
    one (key, (_, cf)) = do
      let (n, _) = splitPkgId key
          ud = work </> "unpacked" </> key
      e <- doesDirectoryExist ud
      if not e
        then return (n, [])
        else do
          let libs = [s | s <- cfStanzas cf, rsKind s == "library"]
              dirs = case libs of (l:_) -> map (ud </>) (libSrcDirsOf l); [] -> []
          return (n, dirs)

-- | A package's own rooted library source dirs (for driver compiles when
-- the package's own library did not build).
ownLibSrcDirs :: CabalFile -> FilePath -> [FilePath]
ownLibSrcDirs cf srcDir =
  nubOrd
    (concatMap
       (\s -> map (srcDir </>) (libSrcDirsOf s))
       [s | s <- cfStanzas cf, rsKind s == "library"])

-- | Dependency versions for @cabal_macros.h@: boot packages first, then
-- every closure package version (the snapshot-selected version, whether or
-- not the dependency built), then every built library. A macro for an
-- UNBUILT dependency (e.g. @MIN_VERSION_QuickCheck@ in a package whose
-- QuickCheck did not build) must still expand to the selected version:
-- restricting the table to built libraries breaks every downstream
-- @#if@ guard with @function-like macro is not defined@.
depVersions :: [(String, String)] -> Map.Map String BuiltLib -> [(String, String)] -> [(String, String)]
depVersions bootVers bl cloVers =
  nubOrd (bootVers ++ cloVers ++ [(blName b, blVersion b) | b <- Map.elems bl])

-- | Boot dependencies of one compile unit (suite or driver), drawn from
-- the package's own name plus its stanza dependencies: exactly these
-- installed boot libraries are exposed via @-package@, so their imports
-- resolve to the oracle global DB and their unpacked sources are never
-- ingested as home modules.
bootDepPkgs :: String -> [String] -> [String]
bootDepPkgs own deps = nubOrd [d | d <- own : deps, Set.member d bootOracleSet]

-- | Whether a package's own unpacked sources stay out of the JVM leg.
-- Units with pre-emitted docs resolve to installed units, exactly like
-- the native leg. @pretty@\/@parsec@ are installed boot units WITHOUT
-- pre-emitted docs, so the JVM leg emits their unpacked wave sources as
-- home modules instead. Every other boot unit keeps its current
-- resolution (e.g. @xhtml@ passes today via installed unit plus closure
-- docs and must not be rerouted).
isJvmBootUnit :: String -> Bool
isJvmBootUnit n =
  n `elem` jvmPreemittedBootLibs
    || (Set.member n bootOracleSet && Set.notMember n jvmFromSourceSet)

-- | JVM-leg split of installed-boot dependencies: pre-emitted units stay
-- exposed via @-package@; from-source units (@pretty@\/@parsec@, devoid
-- of pre-emitted docs) are hidden so the frontend emits their unpacked
-- wave sources as home modules instead of resolving to the installed DB
-- (which the link would refuse as @not in the program@). Returns the
-- exposed subset plus extra frontend args: @-hide-package@ flags plus
-- @-XCPP@ (their sources use CPP) whenever anything emits from source.
jvmBootSplit :: [String] -> ([String], [String])
jvmBootSplit boots =
  let src = filter (`Set.member` jvmFromSourceSet) boots
      exposed = filter (`Set.notMember` jvmFromSourceSet) boots
      extra = (if null src then [] else ["-XCPP"])
        ++ concatMap (\p -> ["-hide-package", p]) src
   in (exposed, extra)

-- | Link environment over all built libraries: @.hi@ build dirs for
-- typechecking, one static archive per built library for linking (never
-- the raw @.o@ list, so link lines stay far below @ARG_MAX@),
-- transitive link options, @-package@ exposure for the given installed
-- boot dependencies, and @-package@ exposure for every registered wave
-- unit (see 'waveUnitFlags').
allBuiltLinkEnv :: [(String, String)] -> Map.Map String BuiltLib -> [(String, String)] -> [String] -> Maybe FilePath -> LinkEnv
allBuiltLinkEnv bootVers bl cloVers boots mPkgDb =
  LinkEnv
    { leHiDirs = [blBuildDir b | b <- Map.elems bl]
    , leFallbackSrcs = []
    , leArchives = [a | Just a <- map blArchive (Map.elems bl)]
    , leLinkOpts = nubOrd (concatMap blLinkOpts (Map.elems bl))
    , leDepVersions = depVersions bootVers bl cloVers
    , lePackages = boots
    , lePkgDb = mPkgDb
    , leWaveUnits = waveUnitsOf bl
    , leLinkBoots = installedBootLibs bootVers
    }

-- | Registered wave unit ids (@name-ver@) for compile-time @-package@
-- exposure: built libraries that produced an archive (registration is
-- skipped exactly when no objects exist, so archived units are the
-- registered ones). Boot libraries never appear here (they are never
-- inserted into the built map), so no boot\/wave unit can collide.
waveUnitsOf :: Map.Map String BuiltLib -> [String]
waveUnitsOf bl =
  nubOrd [blName b ++ "-" ++ blVersion b | b <- Map.elems bl, hasArchive b]
  where
    hasArchive b = case blArchive b of Just _ -> True; Nothing -> False

-- | Link environment for a bundled driver: as above, plus the unpacked
-- source dirs of still-unbuilt library dependencies (compiled from source
-- into the disposable driver objdir) and the package's own stanza link
-- options.
driverLinkEnv
  :: [(String, String)] -> Map.Map String BuiltLib -> [(String, String)] -> Map.Map String [FilePath] -> CabalFile
  -> Maybe FilePath
  -> LinkEnv
driverLinkEnv bootVers bl cloVers fbMap cf mPkgDb =
  LinkEnv
    { leHiDirs = [blBuildDir b | b <- Map.elems bl]
    , leFallbackSrcs =
        nubOrd (concatMap (\d -> Map.findWithDefault [] d fbMap) unbuiltDeps)
    , leArchives = [a | Just a <- map blArchive (Map.elems bl)]
    , leLinkOpts = nubOrd (ownLinkOpts ++ concatMap blLinkOpts (Map.elems bl))
    , leDepVersions = depVersions bootVers bl cloVers
    , lePackages = bootDepPkgs (cfName cf) libDeps
    , lePkgDb = mPkgDb
    , leWaveUnits = waveUnitsOf bl
    , leLinkBoots = installedBootLibs bootVers
    }
  where
    libDeps =
      nubOrd [d | s <- cfStanzas cf, rsKind s == "library", d <- stanzaDepNames s]
    -- Boot libraries resolve via the global package DB (same rule as the
    -- suite missing-deps check); compiling their unpacked sources from
    -- scratch would shadow the installed build with a partial one.
    unbuiltDeps =
      [ d
      | d <- libDeps
      , not (Map.member d bl)
      , Set.notMember d bootOracleSet
      ]
    ownLinkOpts =
      concatMap stanzaLinkOpts [s | s <- cfStanzas cf, rsKind s == "library"]

buildWaves jvmProbe tc snap entryMap cfMap plan work sdists _seeds seedCfg artifactAbi targetId resume verMap = do
  fallbackMap <- unpackedSrcMap cfMap work
  bootVers <- bootPackageVersions tc
  -- Exact installed boot unit ids for wave @depends:@ fields (see Note
  -- [Wave depends name exact installed unit ids] in StackageBuilder):
  -- the macro version table above stays plain versions for
  -- @cabal_macros.h@, while registration needs full unit ids.
  bootUnits <- bootUnitIds tc
  -- Incremental CAS cache accounting: a receipt HIT means the stored
  -- receipt buildKey (an ArtifactABI+MstgCasHasher content key) matched
  -- the recomputed key, so the library was reused without rebuilding.
  hitsRef <- newIORef (0 :: Int)
  (builtLibs, libRecs, ctxs, allCtxs) <-
    buildLibWaves hitsRef bootVers bootUnits Map.empty Map.empty Map.empty Map.empty (zip [0 :: Int ..] (wpWaves plan))
  -- Phase B: run every built package's suites in test-ready order with
  -- the complete library map, so a suite always links already-built
  -- upstream libraries (test edges delay suites, never libraries).
  -- Drivers additionally see unpacked sources of unbuilt dependencies.
  let readyOrder = sortBy (comparing snd) (wpTestReady plan)
      -- Snapshot-selected version of every closure package, for
      -- @cabal_macros.h@ headers of suites and drivers (macros must
      -- expand for unbuilt dependencies too, not just built ones).
      cloVers = Map.toList verMap
  recsB <- runSuitePhase builtLibs libRecs ctxs fallbackMap bootVers cloVers readyOrder
  -- Phase C: bundled drivers for packages whose library did not build
  -- (their upstream suites never ran). Records already carrying a
  -- driver-origin suite are left untouched.
  finalRecs <- runDriverPhase builtLibs recsB allCtxs fallbackMap bootVers cloVers readyOrder
  -- Every wave package yields exactly one record, so misses (fresh
  -- unpack+compile) are total records minus receipt-key hits.
  hits <- readIORef hitsRef
  let misses = Map.size finalRecs - hits
  return (finalRecs, (hits, misses))
  where
    buildLibWaves _ _bv _bu bl rec ctx actx [] = return (bl, rec, ctx, actx)
    buildLibWaves hits bv bu bl rec ctx actx ((wi, wave):rest) = do
      putStrLn ("Wave " ++ show wi ++ " (libs): " ++ intercalate ", " wave)
      (bl2, rec2, ctx2, all2) <- foldLib hits bv bu bl rec ctx actx wave
      buildLibWaves hits bv bu bl2 rec2 ctx2 all2 rest
    foldLib _ _bv _bu bl rec ctx actx [] = return (bl, rec, ctx, actx)
    foldLib hits bv bu bl rec ctx actx (pkg:pkgs) = do
      let ver = Map.findWithDefault "0" pkg verMap
      (bl2, r, mc, mp) <- buildLibOne tc snap entryMap cfMap work sdists bl bv bu seedCfg artifactAbi targetId resume pkg ver (waveNum pkg) hits
      let ctx2 = case mc of
            Nothing -> ctx
            Just c -> Map.insert pkg c ctx
          all2 = case mp of
            Nothing -> actx
            Just c -> Map.insert pkg c actx
      foldLib hits bv bu bl2 (Map.insert pkg r rec) ctx2 all2 pkgs
    runSuitePhase _bl recs _ctx _fb _bv _cv [] = return recs
    runSuitePhase bl recs ctx fb bv cv ((pkg, tw):rest) = do
      recs2 <- case (Map.lookup pkg recs, Map.lookup pkg ctx) of
        (Just r, Just (cf, srcDir, buildDir, bKey, name, ver))
          | prBuildStatus r == "built" -> do
              putStrLn ("Suites " ++ pkg ++ " (test-ready wave " ++ show tw ++ ")")
              suites <- buildSuites jvmProbe tc cf srcDir buildDir bl fb bv cv seedCfg work name ver bKey
              let r2 = r {prSuites = suites}
                  -- The receipt keeps THIS package's own sources\/objects:
                  -- storing the global concat here once poisoned every
                  -- resume with all libraries' objects (quadratic argv
                  -- growth into @ARG_MAX@ at link time).
                  (ownSrcs, ownObjs) = case Map.lookup pkg bl of
                    Just b -> (blSrcDirs b, blObjects b)
                    Nothing -> ([], [])
              writeReceipt work r2 ownSrcs ownObjs
              return (Map.insert pkg r2 recs)
        _ -> return recs
      runSuitePhase bl recs2 ctx fb bv cv rest
    runDriverPhase _bl recs _actx _fb _bv _cv [] = return recs
    runDriverPhase bl recs actx fb bv cv ((pkg, _):rest) = do
      recs2 <- case (Map.lookup pkg recs, Map.lookup pkg actx) of
        (Just r, Just (cf, srcDir, buildDir, bKey, name, ver))
          | prBuildStatus r /= "built"
          , not (any ((== "driver") . srOrigin) (prSuites r))
          , Just src <- driverFor name -> do
              putStrLn ("Driver " ++ pkg ++ " (unbuilt-lib fallback)")
              let allSuiteDirs =
                    nubOrd (concatMap suiteSrcDirsOf [s | s <- cfStanzas cf, rsKind s == "test-suite"])
              libFiles <- libSourceFiles cf srcDir allSuiteDirs
              d <-
                runDriverSuite jvmProbe tc cf srcDir buildDir bl fb bv cv work name ver
                  "driver" "exitcode-stdio-1.0" (testKey bKey "driver" seedCfg) bKey src libFiles
              let r2 = r {prSuites = prSuites r ++ [d]}
                  -- Unbuilt library: no own objects; never the global
                  -- concat (see the resume-poisoning note above).
                  (ownSrcs, ownObjs) = case Map.lookup pkg bl of
                    Just b -> (blSrcDirs b, blObjects b)
                    Nothing -> ([], [])
              writeReceipt work r2 ownSrcs ownObjs
              return (Map.insert pkg r2 recs)
        _ -> return recs
      runDriverPhase bl recs2 actx fb bv cv rest
    waveNum pkg = Map.findWithDefault 0 pkg waveIndex
    waveIndex = Map.fromList [(p, i) | (i, w) <- zip [0 :: Int ..] (wpWaves plan), p <- w]

-- | Ensure the package archive exists, (re)creating it from the given
-- objects when an older receipt predates archives. Links consume the
-- archive, never the raw object list. An @ar@ failure degrades to
-- @Nothing@ (the link then fails honestly) rather than aborting the
-- whole wave.
ensurePkgArchive :: FilePath -> [FilePath] -> IO (Maybe FilePath)
ensurePkgArchive buildDir objs = do
  let arch = pkgArchivePath buildDir
  e <- doesFileExist arch
  if e
    then return (Just arch)
    else case objs of
      [] -> return Nothing
      _ -> do
        ae <- archiveObjects buildDir objs
        case ae of
          Right ma -> return ma
          Left err -> do
            putStrLn ("archive warning (" ++ buildDir ++ "): " ++ err)
            return Nothing

-- | Register one built library as a wave package-DB unit so downstream
-- libraries, suites and drivers resolve its modules through installed
-- @.hi@ files (single instance, no from-source recompilation). The @abi@
-- carries the campaign content build key, so a stale @pkgdb@ entry can
-- never masquerade as a fresh unit.
registerBuilt :: Toolchain -> FilePath -> CabalFile -> FilePath -> String -> [(String, String)] -> IO (Either String ())
registerBuilt tc work realCf buildDir bKey depVers = do
  mGlobal <- ghcGlobalDb tc
  case mGlobal of
    Nothing -> return (Left "pkgdb-no-global-db: ghc --print-global-package-db failed")
    Just globalDb -> do
      -- Re-export shims and empty libraries produce no objects: there is
      -- nothing to expose, so registration is skipped (not failed).
      -- Downstream dependents then fail honestly with missing-module.
      objs <- collectObjects buildDir
      if null objs
        then return (Right ())
        else do
          let libs = [s | s <- cfStanzas realCf, rsKind s == "library"]
              -- Only @exposed-modules@ (plus Backpack @signatures@) are
              -- registered: @other-modules@ are private implementation
              -- units (tasty vendors Control.Concurrent.Async, hspec-core
              -- vendors async/Diff/DList). Registering them exposed the
              -- same module from two units and killed every downstream
              -- importer with "Ambiguous module name" (live:
              -- typed-process). Compilation still uses stanzaModules
              -- (private sources must build into the unit); registration
              -- exposes only the public face.
              mods = nubOrd [m | s <- libs, m <- stanzaFieldList s "exposed-modules" ++ stanzaFieldList s "signatures"]
              libDeps = nubOrd [d | s <- libs, d <- stanzaDepNames s]
              confPath = buildDir </> (cfName realCf ++ "-wave-unit.conf")
          writeFile confPath
            (unitConfText (cfName realCf) (cfVersion realCf) mods
               (dependsUnitIds depVers libDeps) buildDir bKey)
          registerUnit tc globalDb (wavePkgDb work) (cfName realCf ++ "-" ++ cfVersion realCf) confPath

-- | Build one package's library (Phase A), honoring --resume receipts.
-- Test suites are deferred to Phase B ('runSuitePhase'), which runs them in
-- test-ready order with the complete library map. Returns the updated
-- library map, the package record (suites empty until Phase B), and -- on a
-- fresh successful library build -- the context Phase B needs to run that
-- package's suites. Resume hits and failure records carry no context, so
-- Phase B leaves their (stored or empty) suite lists untouched.
buildLibOne
  :: Toolchain
  -> Snapshot
  -> Map.Map String PackageEntry
  -> Map.Map String (String, CabalFile)
  -> FilePath
  -> FilePath
  -> Map.Map String BuiltLib
  -> [(String, String)]
  -> [(String, String)]
  -> String
  -> String
  -> String
  -> Bool
  -> String
  -> String
  -> Int
  -> IORef Int
  -> IO (Map.Map String BuiltLib, PackageRecord, Maybe (CabalFile, FilePath, FilePath, String, String, String), Maybe (CabalFile, FilePath, FilePath, String, String, String))
buildLibOne tc _snap entryMap cfMap work sdists builtLibs bootVers bootUnits seedCfg artifactAbi targetId resume pkg verWant wave hitsRef = do
  -- Snapshot, cabal-file and receipt maps are keyed by @name-ver@ while
  -- waves carry bare package names; qualify here so every lookup hits.
  -- A closure package missing from the snapshot (never happens for
  -- resolved seeds) falls back to an unverified nightly-style entry so the
  -- sdist path still names the real package version.
  let key = pkg ++ "-" ++ verWant
      entry =
        Map.findWithDefault
          (PackageEntry pkg verWant HashNone "" Nothing SourceSnapshotNightly Nothing)
          key
          entryMap
  goEntry key entry
  where
    goEntry key entry = do
      let name = peName entry
          ver = peVersion entry
      mTar <- findTarball sdists name ver
      case mTar of
        Nothing -> do
          let (prof, reasons) = classifyName key name
          missingRec name ver ("missing-sdist:" ++ profLbl prof reasons)
        Just tar -> do
          verified <- verifyTarball entry tar
          case verified of
            Left err -> do
              let (prof, reasons) = classifyName key name
                  r =
                    mkRec name ver (profileLabel prof) reasons wave "none"
                      ("hash-mismatch:" ++ take 64 err) []
              writeReceipt work r [] []
              return (builtLibs, r, Nothing, Nothing)
            Right () -> do
              let unpackDir = work </> "unpacked"
              ue <- unpackSdist unpackDir (name ++ "-" ++ ver) tar
              case ue of
                Left err -> do
                  let (prof, reasons) = classifyName key name
                      r =
                        mkRec name ver (profileLabel prof) reasons wave "none"
                          ("unpack-failed:" ++ take 120 err) []
                  writeReceipt work r [] []
                  return (builtLibs, r, Nothing, Nothing)
                Right srcDir -> do
                  mCabal <- findCabalFile srcDir
                  case mCabal of
                    Nothing -> do
                      let (prof, reasons) = classifyName key name
                          r = mkRec name ver (profileLabel prof) reasons wave "none" "no-cabal-file" []
                      writeReceipt work r [] []
                      return (builtLibs, r, Nothing, Nothing)
                    Just cabalPath -> do
                      content <- readFile cabalPath
                      case parseCabalFile defaultTargetProfile Map.empty content name of
                        Left err -> do
                          let (prof, reasons) = classifyName key name
                              r =
                                mkRec name ver (profileLabel prof) reasons wave "none"
                                  ("cabal-parse-failed:" ++ take 120 err) []
                          writeReceipt work r [] []
                          return (builtLibs, r, Nothing, Nothing)
                        Right realCf ->
                          buildParsed key entry realCf content srcDir
    classifyName k n = case Map.lookup k cfMap of
      Just (_, cf) -> classifyPackage n (cfStanzas cf)
      Nothing -> classifyPackage n []
    profLbl prof reasons = profileLabel prof ++ ":" ++ intercalate ";" (take 1 reasons)
    mkRec n v p rs w k st ss =
      PackageRecord
        { prName = n
        , prVersion = v
        , prProfile = p
        , prProfileReasons = rs
        , prWave = w
        , prBuildKey = k
        , prBuildStatus = st
        , prSuites = ss
        }
    missingRec n v st = do
      let r = mkRec n v "unknown" ["no snapshot entry or sdist"] wave "none" st []
      writeReceipt work r [] []
      return (builtLibs, r, Nothing, Nothing)
    buildParsed key entry realCf content srcDir = do
      let name = peName entry
          ver = peVersion entry
          cabalSha = hashToHex (hashRaw (BC8.pack content))
          (prof, reasons) = classifyPackage name (cfStanzas realCf)
          profLabel' = profileLabel prof
          libStanzas = [s | s <- cfStanzas realCf, rsKind s == "library"]
          libDepNames =
            nubOrd [d | s <- libStanzas, d <- stanzaDepNames s]
          depLibs =
            [ b
            | d <- libDepNames
            , Just b <- [Map.lookup d builtLibs]
            ]
          ownIncDirs =
            nubOrd (concatMap (stanzaIncludeDirs srcDir) libStanzas)
          ownLinkOpts = concatMap stanzaLinkOpts libStanzas
          bKey =
            buildKey
              (name ++ "-" ++ ver) cabalSha targetId artifactAbi
              (map blKey depLibs) seedCfg
          buildDir = work </> "build" </> (name ++ "-" ++ ver)
          mkBl rSrcs rObjs rArch =
            BuiltLib
              { blName = name
              , blVersion = ver
              , blSrcDirs = rSrcs
              , blObjects = rObjs
              , blArchive = rArch
              , blBuildDir = buildDir
              , blIncDirs =
                  nubOrd (ownIncDirs ++ concatMap blIncDirs depLibs)
              , blLinkOpts =
                  nubOrd (ownLinkOpts ++ concatMap blLinkOpts depLibs)
              , blKey = bKey
              }
          -- Resume rebuilds the library entry from on-disk truth: the
          -- package's own source dirs plus a fresh object glob. Stored
          -- receipt lists are ignored here because older receipts
          -- recorded the GLOBAL concat of every library's objects (the
          -- resume-poisoning that blew link lines past @ARG_MAX@).
          resumeBl = do
            let ownSrcs = ownLibSrcDirs realCf srcDir
            ownObjs <- collectObjects buildDir
            arch <- ensurePkgArchive buildDir ownObjs
            return (mkBl ownSrcs ownObjs arch)
          -- Unit ids for the wave package-DB registration: exact
          -- installed boot unit ids, then built library deps as their
          -- own @name-ver@ unit ids (only units that exist as
          -- installed @.hi@ files may appear in a unit @depends:@
          -- field
          -- (See Note [Wave depends name exact installed unit ids] in StackageBuilder).
          unitDepVers =
            bootUnits
              ++ [(blName b, blName b ++ "-" ++ blVersion b) | b <- depLibs]
          -- Macro versions for @cabal_macros.h@: boot packages, then the
          -- snapshot-selected version of EVERY library dependency, whether
          -- or not it built. An unbuilt dependency (e.g. a failed
          -- QuickCheck under quickcheck-classes-base) must still expand
          -- @MIN_VERSION_@ guards to its selected version.
          verByName =
            Map.fromList
              [(n, v) | k <- Map.keys cfMap, let (n, v) = splitPkgId k]
          macroVers =
            bootVers
              ++ [(d, v) | d <- libDepNames, Just v <- [Map.lookup d verByName]]
          -- Registered unit ids of the already-built library deps, for
          -- compile-time @-package@ exposure of the library itself.
          depUnits = [blName b ++ "-" ++ blVersion b | b <- depLibs]
          -- Parse context for Phase C drivers, whether or not the
          -- library itself built.
          ctx = (realCf, srcDir, buildDir, bKey, name, ver)
      -- Installed boot library: the oracle global DB already provides
      -- the compiled units (recompiling unpacked boot sources over
      -- wired-in unit IDs fails on missing autoconf\/hsc2hs headers), so
      -- the library is marked built without recompiling raw @.hs@. Its
      -- modules resolve to the installed units via @-package@ for every
      -- suite\/driver compile (native and JVM legs). The package is never
      -- inserted into the built map, so downstream @-i@ paths and link
      -- lines see only installed units. The build dir still gets
      -- @Paths_\<pkg\>@ and @cabal_macros.h@ for suites that import them.
      if Set.member name bootOracleSet
        then do
          resumed <- if resume then readReceipt work key else return Nothing
          case resumed of
            Just (r, _, _)
              | prBuildKey r == bKey -> do
                  putStrLn ("resume hit: " ++ key)
                  modifyIORef hitsRef (+ 1)
                  return (builtLibs, r, Nothing, Just ctx)
            _ -> do
              createDirectoryIfMissing True buildDir
              _ <- generatePathsModule name ver srcDir buildDir
              writeCabalMacros buildDir name ver macroVers
              let r =
                    mkRec name ver profLabel' (reasons ++ ["oracle-boot-library"]) wave bKey "built" []
              writeReceipt work r [] []
              return (builtLibs, r, Just ctx, Just ctx)
        else do
          resumed <- if resume then readReceipt work key else return Nothing
          case resumed of
            Just (r, _, _)
              | prBuildKey r == bKey -> do
                  putStrLn ("resume hit: " ++ key)
                  modifyIORef hitsRef (+ 1)
                  bl <- resumeBl
                  -- Re-register the unit: the build tree survived but the
                  -- @pkgdb@ may not have, and downstream units require it.
                  reg <- registerBuilt tc work realCf buildDir bKey unitDepVers
                  case reg of
                    Right () -> return (Map.insert name bl builtLibs, r, Nothing, Just ctx)
                    Left err -> do
                      let r2 = mkRec name ver profLabel' reasons wave bKey ("build-failed:" ++ take 200 err) []
                      writeReceipt work r2 [] []
                      return (builtLibs, r2, Nothing, Just ctx)
            _ -> do
              let hiDirs = [blBuildDir b | b <- depLibs]
                  incDirs = nubOrd (ownIncDirs ++ concatMap blIncDirs depLibs)
              bo <-
                compileLibrary tc defaultTargetProfile realCf srcDir buildDir hiDirs incDirs macroVers depUnits
                  (Just (wavePkgDb work))
              case bo of
                BuildFailed bucket blog -> do
                  let r =
                        mkRec name ver profLabel' reasons wave bKey
                          ("build-failed:" ++ bucket ++ ":" ++ take 200 blog) []
                  writeReceipt work r [] []
                  return (builtLibs, r, Nothing, Just ctx)
                Built arts -> do
                  let bl = mkBl (baSrcDirs arts) (baObjects arts) (baArchive arts)
                  reg <- registerBuilt tc work realCf buildDir bKey unitDepVers
                  case reg of
                    Left err -> do
                      let r =
                            mkRec name ver profLabel' reasons wave bKey
                              ("build-failed:" ++ take 200 err) []
                      writeReceipt work r (baSrcDirs arts) (baObjects arts)
                      return (builtLibs, r, Nothing, Just ctx)
                    Right () -> do
                      let builtLibs2 = Map.insert name bl builtLibs
                          -- Suites run in Phase B with the complete library map.
                          r = mkRec name ver profLabel' reasons wave bKey "built" []
                      writeReceipt work r (baSrcDirs arts) (baObjects arts)
                      return (builtLibs2, r, Just ctx, Just ctx)

-- | Verify a tarball against the snapshot's recorded sdist hash.
verifyTarball :: PackageEntry -> FilePath -> IO (Either String ())
verifyTarball entry tar = case expectedHex entry of
  Nothing -> return (Right ())
  Just want -> do
    got <- fileShaHex tar
    if map toLower got == map toLower want
      then return (Right ())
      else
        return
          (Left
             ("expected " ++ take 16 want ++ ".. got " ++ take 16 got))

-- | Incremental CAS cache counts recorded by @run-all@
-- (@work\/cache-counts@, @hits=N misses=M@); absent on old work dirs.
readCacheCounts :: FilePath -> IO (Int, Int)
readCacheCounts work = do
  let p = work </> "cache-counts"
  e <- doesFileExist p
  if not e
    then return (0, 0)
    else do
      content <- readFile p
      let ws = words (map commaToSpace content)
          val k = case [drop (length k + 1) w | w <- ws, (k ++ "=") `isPrefixOf` w] of
            (v:_) -> case reads v of [(n, _)] -> n :: Int; _ -> 0
            [] -> 0
      return (val "hits", val "misses")
  where
    commaToSpace ',' = ' '
    commaToSpace c = c

-- | @hs-source-dirs@ of a stanza, defaulting to @["."]@.
suiteSrcDirsOf :: RawStanza -> [String]
suiteSrcDirsOf s =
  let ds = stanzaFieldList s "hs-source-dirs"
   in if null ds then ["."] else ds

-- | Library @.hs@\/@.lhs@ sources (absolute) for JVM emission, restricted
-- to the modules the library stanza names and excluding files owned by
-- the given suite source dirs (test mains and helpers are emitted with
-- their own suite, not the library). @.hsc@ files are dropped: the
-- frontend cannot process them (packages needing native code skip the JVM
-- leg via 'nativeCodeSkip').
libSourceFiles :: CabalFile -> FilePath -> [String] -> IO [FilePath]
libSourceFiles cf srcDir excludeDirs = do
  let libs = [s | s <- cfStanzas cf, rsKind s == "library"]
  case libs of
    [] -> return []
    (l:_) -> do
      eFiles <- libModuleSources srcDir l
      let files = either (const []) id eFiles
      return
        [ f
        | f <- files
        , not (".hsc" `isSuffixOf` f)
        , not (ownedBySuite (makeRelative srcDir f))
        ]
  where
    ownedBySuite f =
      any (\d -> d /= "." && (d == f || (d ++ "/") `isPrefixOf` f)) excludeDirs

-- | Main + @other-modules@ files of a suite (absolute), mirroring the
-- 'compileTestMain' lookup.
suiteMainFiles :: RawStanza -> FilePath -> IO (FilePath, [FilePath])
suiteMainFiles suite srcDir = do
  let dirs = suiteSrcDirsOf suite
      mains = stanzaField suite "main-is"
      mainCands = [srcDir </> d </> m | d <- dirs, m <- mains]
  mainFound <- firstExistingFile (mainCands ++ [srcDir </> "Main.hs"])
  let mainAbs = case mainFound of
        Just p -> p
        Nothing -> srcDir </> "Main.hs"
  others <-
    fmap concat
      (mapM
         (\m -> do
            let rel = map dotSlash m
            found <-
              mapM
                (\d -> do
                   let cands = [srcDir </> d </> rel ++ ext | ext <- [".hs", ".lhs"]]
                   existing <- filterM' doesFileExist cands
                   return existing)
                dirs
            return (concat found))
         (stanzaFieldList suite "other-modules"))
  return (mainAbs, others)
  where
    dotSlash '.' = '/'
    dotSlash c = c
    filterM' _ [] = return []
    filterM' p (x:xs) = do
      b <- p x
      rest <- filterM' p xs
      return (if b then x : rest else rest)

-- | Build and run every test-suite stanza (upstream when deps resolve,
-- bundled driver as fallback), then compare native vs JVM legs. A bundled
-- driver is ALWAYS registered alongside the upstream suites when one
-- exists, so every covered package has a live native + JVM differential
-- verdict even when its upstream suites cannot run (missing test-only
-- dependencies are the common case).
buildSuites
  :: TargetProbe
  -> Toolchain
  -> CabalFile
  -> FilePath
  -> FilePath
  -> Map.Map String BuiltLib
  -> Map.Map String [FilePath]
  -> [(String, String)]
  -> [(String, String)]
  -> String
  -> FilePath
  -> String
  -> String
  -> String
  -> IO [SuiteRecord]
buildSuites jvmProbe tc cf srcDir buildDir builtLibs fallbackMap bootVers cloVers seedCfg work name ver bKey = do
  let suites = [s | s <- cfStanzas cf, rsKind s == "test-suite"]
  ups <-
    mapM
      (buildSuite jvmProbe tc cf srcDir buildDir builtLibs fallbackMap bootVers cloVers seedCfg work name ver bKey)
      suites
  let hasDriver = any ((== "driver") . srOrigin) ups
  extra <- case (driverFor name, hasDriver) of
    (Just src, False) -> do
      let allSuiteDirs =
            nubOrd (concatMap suiteSrcDirsOf [s | s <- cfStanzas cf, rsKind s == "test-suite"])
      -- Installed boot libraries resolve through the oracle global DB
      -- via `-package`: recompiling their unpacked sources as home
      -- modules replays Safe/Trustworthy hazards (e.g. containers).
      libFiles <-
        if Set.member name bootOracleSet
          then return []
          else libSourceFiles cf srcDir allSuiteDirs
      r <-
        runDriverSuite jvmProbe tc cf srcDir buildDir builtLibs fallbackMap bootVers cloVers work name ver
          "driver" "exitcode-stdio-1.0" (testKey bKey "driver" seedCfg) bKey src libFiles
      return [r]
    _ -> return []
  return (ups ++ extra)

buildSuite
  :: TargetProbe
  -> Toolchain
  -> CabalFile
  -> FilePath
  -> FilePath
  -> Map.Map String BuiltLib
  -> Map.Map String [FilePath]
  -> [(String, String)]
  -> [(String, String)]
  -> String
  -> FilePath
  -> String
  -> String
  -> String
  -> RawStanza
  -> IO SuiteRecord
buildSuite jvmProbe tc cf srcDir buildDir builtLibs fallbackMap bootVers cloVers seedCfg work name ver bKey suite = do
  let sName = rsName suite
      sType = case testSuiteType suite of
        TExitcodeStdio -> "exitcode-stdio-1.0"
        TDetailed -> "detailed-0.9"
        TUnknownType t -> "unknown:" ++ t
      deps = stanzaDepNames suite
      missing =
        [ d
        | d <- deps
        , d /= name
        , Set.notMember d bootOracleSet
        , not (Map.member d builtLibs)
        ]
      tKey = testKey bKey sName seedCfg
      base =
        SuiteRecord
          { srPackage = name ++ "-" ++ ver
          , srSuite = sName
          , srOrigin = "upstream"
          , srSuiteType = sType
          , srProfile = profileLabel (fst (classifyPackage name [suite]))
          , srNativeExit = Nothing
          , srTargetExit = Nothing
          , srVerdict = "pending"
          , srDetail = ""
          , srGraalExit = Nothing
          , srGraalVerdict = "pending"
          , srGraalDetail = ""
          , srRepro = ""
          , srBuildKey = bKey
          , srTestKey = tKey
          }
  if not (null missing)
    then case driverFor name of
      Just src -> do
        let allSuiteDirs =
              nubOrd (concatMap suiteSrcDirsOf [s | s <- cfStanzas cf, rsKind s == "test-suite"])
        libFiles <-
          if Set.member name bootOracleSet
            then return []
            else libSourceFiles cf srcDir allSuiteDirs
        runDriverSuite jvmProbe tc cf srcDir buildDir builtLibs fallbackMap bootVers cloVers work name ver
          (sName ++ "-driver") sType tKey bKey src libFiles
      Nothing ->
        -- Neither JVM leg could run (same missing test-only inputs), so
        -- both verdict columns carry the identical missing-deps bucket.
        return
          base
            { srOrigin = "unresolved"
            , srVerdict = "compile-failure:missing-deps:" ++ intercalate "," (take 5 missing)
            , srGraalVerdict = "compile-failure:missing-deps:" ++ intercalate "," (take 5 missing)
            }
    else runUpstreamSuite jvmProbe tc cf suite srcDir buildDir builtLibs fallbackMap bootVers cloVers work base

-- | Record a compile failure with a clean taxonomy-slug verdict; the
-- raw compiler output rides in @srDetail@, never appended to the
-- verdict, so @verdict allowed@ gates see only clean
-- @compile-failure@ slug tokens. Only the Temurin column is set: callers
-- whose native leg never ran mirror the bucket into the GraalVM column
-- explicitly (see the native-failure site below), while callers with a
-- completed GraalVM leg must never clobber it here.
withCompileFailure :: SuiteRecord -> String -> SuiteRecord
withCompileFailure base err =
  let (b, d) = splitBucket err
   in base {srVerdict = "compile-failure:" ++ b, srDetail = d}

-- | Driver-compile failures carry their own bucket. The native leg never
-- ran, so neither JVM leg has a comparison basis: both verdict columns
-- carry the identical bucket (never a fake pass, never an empty slot).
withDriverFailure :: SuiteRecord -> String -> SuiteRecord
withDriverFailure base err =
  let (b, d) = splitBucket err
   in base
        { srVerdict = "compile-failure:driver-compile:" ++ b
        , srDetail = d
        , srGraalVerdict = "compile-failure:driver-compile:" ++ b
        , srGraalDetail = d
        }

-- | GraalVM-leg verdict triple @(exit, verdict, detail)@ from the native
-- leg and the GraalVM attempt, mirroring the Temurin-leg rules: a
-- completed leg compares byte-for-byte, a backend-side failure is an
-- explicit compile-failure bucket, and a down probe is
-- @target-backend-unavailable@ (upstream) or the native-exit-preserving
-- driver variant. Never faked, never skipped.
graalLegFields
  :: Bool -> LegResult -> (Maybe LegResult, String) -> TargetProbe
  -> (Maybe Int, String, String)
graalLegFields _ nat (Just g, _) _ =
  (Just (lrExit g), verdictLabel (compareLegs (Just nat) (Just g)), "")
graalLegFields isDriver nat (Nothing, note) probe =
  case probe of
    TargetAvailable {} ->
      let (b, d) = splitBucket note
       in (Nothing, "compile-failure:" ++ b, d)
    TargetUnavailable {}
      | isDriver && lrExit nat /= 0 ->
          ( Nothing
          , "semantic-mismatch:driver-native-exit-" ++ show (lrExit nat)
          , "graal"
          )
      | otherwise ->
          (Nothing, verdictLabel (compareLegs (Just nat) Nothing), "")

-- | Minimal reproducer line for a diverged suite: native executable plus
-- both JVM guest jars with the fixed seed. Empty for non-diverged suites.
mkRepro :: String -> String -> String -> String -> SuiteRecord -> String
mkRepro nativeExe jvmWork graalWork entry s
  | "semantic-mismatch:" `isPfx` srVerdict s
    || "semantic-mismatch:" `isPfx` srGraalVerdict s =
      "native " ++ nativeExe ++ " --quickcheck-seed=42 --seed=42"
        ++ "; jvm-temurin25 " ++ jvmWork ++ "/guest.jar " ++ entry
        ++ "; jvm-graalvm25 " ++ graalWork ++ "/guest.jar " ++ entry
  | otherwise = ""
  where
    isPfx p s2 = take (length p) s2 == p

-- | Compile and run an upstream test-suite main; compare with the JVM leg.
runUpstreamSuite
  :: TargetProbe
  -> Toolchain
  -> CabalFile
  -> RawStanza
  -> FilePath
  -> FilePath
  -> Map.Map String BuiltLib
  -> Map.Map String [FilePath]
  -> [(String, String)]
  -> [(String, String)]
  -> FilePath
  -> SuiteRecord
  -> IO SuiteRecord
runUpstreamSuite jvmProbe tc cf suite srcDir buildDir builtLibs fallbackMap bootVers cloVers work base = do
  let boots = bootDepPkgs (cfName cf) (stanzaDepNames suite)
      lenv = allBuiltLinkEnv bootVers builtLibs cloVers boots (Just (wavePkgDb work))
  ec <- compileTestMain tc cf suite srcDir buildDir lenv
  case ec of
    -- The native leg never compiled, so neither JVM leg has a comparison
    -- basis: the bucket mirrors into both verdict columns (never a fake
    -- pass, never a leftover @"pending"@).
    Left err ->
      let r = withCompileFailure base err
       in return r {srGraalVerdict = srVerdict r, srGraalDetail = srDetail r}
    Right exe -> do
      let env = defaultTestEnv (work </> "run" </> (srPackage base) </> (srSuite base))
      nat <- runLeg env exe []
      -- The JVM legs run only when the full JVM backend (frontend,
      -- compiler/RTS jars, boot docs, Temurin 25) is present; otherwise
      -- each target leg is an explicit compile-failure, never an implicit
      -- skip. Temurin 25 and GraalVM 25 run the same sources with the
      -- same seed into separate work dirs. Honors @--target-ghc none@
      -- pinned in 'main'.
      let probe = jvmProbe
      (tgt, jvmNote, graal, graalNote, jvmWork, graalWork, entry) <-
        attemptSuiteJvms probe
      let (gExit, gVerdict, gDetail) = graalLegFields False nat (graal, graalNote) probe
          withExits =
            base
              { srNativeExit = Just (lrExit nat)
              , srTargetExit = fmap lrExit tgt
              , srGraalExit = gExit
              , srGraalVerdict = gVerdict
              , srGraalDetail = gDetail
              }
          withRepro s = s {srRepro = mkRepro exe jvmWork graalWork entry s}
      return
        ( withRepro
            (case (tgt, probe) of
               (Just _, _) ->
                 withExits {srVerdict = verdictLabel (compareLegs (Just nat) tgt)}
               (Nothing, TargetAvailable {}) ->
                 withCompileFailure withExits jvmNote
               (Nothing, TargetUnavailable {}) ->
                 withExits {srVerdict = verdictLabel (compareLegs (Just nat) Nothing)})
        )
  where
    attemptSuiteJvms probe = case probe of
      TargetUnavailable _ -> return (Nothing, "", Nothing, "", "", "", "")
      TargetAvailable {} -> do
        skip <- nativeCodeSkip cf srcDir
        case skip of
          Just why -> return (Nothing, why, Nothing, why, "", "", "")
          Nothing -> do
            libFiles <- libSourceFiles cf srcDir (suiteSrcDirsOf suite)
            (mainAbs, otherAbs) <- suiteMainFiles suite srcDir
            entry <- suiteMainEntry mainAbs
            -- Boot libraries resolve to the installed oracle units (and
            -- the pre-emitted boot docs at link time): their unpacked
            -- sources stay off the frontend search path and out of the
            -- emission targets, so raw boot sources are never ingested
            -- as home modules. Non-boot libraries still emit from
            -- source (their docs are not prebuilt). The exception is a
            -- from-source boot unit (@pretty@\/@parsec@, devoid of
            -- pre-emitted docs): its unpacked sources stay on the
            -- search path and join the targets, with the installed unit
            -- hidden (see 'jvmBootSplit').
            let isJvmBoot = isJvmBootUnit (cfName cf)
                boots = bootDepPkgs (cfName cf) (stanzaDepNames suite)
                (jvmBoots, jvmFeExtra) = jvmBootSplit boots
                lenv = allBuiltLinkEnv bootVers builtLibs cloVers boots (Just (wavePkgDb work))
                suiteDirs = map (srcDir </>) (suiteSrcDirsOf suite)
                ownBootDirs =
                  if isJvmBoot
                    then ownLibSrcDirs cf srcDir
                    else []
                -- Own unpacked library sources, needed on the search
                -- path exactly when emitting a from-source boot unit
                -- as home modules (its @hs-source-dirs@, e.g. @src@,
                -- is not implied by the unpacked root on @-i@).
                -- Absent for every other package: their search path is
                -- byte-identical to the previous boot-rule behavior.
                ownJvmSrcs =
                  if Set.member (cfName cf) jvmFromSourceSet
                    then ownLibSrcDirs cf srcDir
                    else []
                -- Unpacked sources of from-source boot dependencies
                -- (still-unbuilt tier libraries the suite imports).
                depJvmSrcs =
                  nubOrd
                    (concatMap
                       (\d -> Map.findWithDefault [] d fallbackMap)
                       [ b
                       | b <- boots
                       , Set.member b jvmFromSourceSet
                       , b /= cfName cf
                       , not (Map.member b builtLibs)
                       ])
                -- Built wave libraries' unpacked sources: the source-based
                -- JVM frontend follows imports through @-i@ exactly like
                -- @ghc --make@, so from-source test-framework units
                -- (HUnit, QuickCheck, tasty, ...) resolve here even
                -- though no pre-emitted docs exist for them. Native
                -- @.hi@ dirs stay on the path (harmless to the frontend)
                -- for byte-identical search-path behavior.
                builtJvmSrcs = nubOrd (concatMap blSrcDirs (Map.elems builtLibs))
                idirs =
                  filter (`notElem` ownBootDirs)
                    (suiteDirs ++ [srcDir, buildDir] ++ ownJvmSrcs ++ depJvmSrcs ++ builtJvmSrcs ++ leHiDirs lenv)
                targets =
                  if isJvmBoot
                    then [mainAbs] ++ otherAbs
                    else libFiles ++ [mainAbs] ++ otherAbs
                jvmWork = work </> "jvm" </> srPackage base </> srSuite base
                graalWork = work </> "jvm-graal" </> srPackage base </> srSuite base
            -- RNG seed matches the native leg's 'defaultTestEnv' seed.
            (tgt, jvmNote) <-
              runJvmLeg probe "42" jvmWork entry targets idirs jvmBoots jvmFeExtra
            (graal, graalNote) <-
              runJvmGraalLeg probe "42" graalWork entry targets idirs jvmBoots jvmFeExtra
            return (tgt, jvmNote, graal, graalNote, jvmWork, graalWork, entry)

-- | Compile and run a bundled driver suite (origin=driver).
runDriverSuite
  :: TargetProbe
  -> Toolchain
  -> CabalFile
  -> FilePath
  -> FilePath
  -> Map.Map String BuiltLib
  -> Map.Map String [FilePath]
  -> [(String, String)]
  -> [(String, String)]
  -> FilePath
  -> String
  -> String
  -> String
  -> String
  -> String
  -> String
  -> String
  -> [FilePath]
  -> IO SuiteRecord
runDriverSuite jvmProbe tc cf srcDir buildDir builtLibs fallbackMap bootVers cloVers work name ver fullSuite sType tKey bKey src libFiles = do
  let tag = map toLower (filter (/= ' ') fullSuite)
      drvDir = buildDir ++ "-driver-" ++ tag
      drvMain = drvDir </> "DriverMain.hs"
      drvExe = drvDir </> ("driver-" ++ tag)
      lenv0 = driverLinkEnv bootVers builtLibs cloVers fallbackMap cf (Just (wavePkgDb work))
      -- Own library sources ride along only when the library did NOT
      -- build (nothing else provides its modules) and it is not an
      -- installed boot library (the oracle units provide its modules;
      -- compiling unpacked boot sources over wired-in unit IDs fails).
      -- A built library links its @.hi@\/@.o@ artifacts instead: keeping
      -- its sources on @-i@ would force a stale from-source recompilation
      -- with driver flags.
      ownSrcs =
        if Map.member name builtLibs || Set.member name bootOracleSet
          then []
          else ownLibSrcDirs cf srcDir
      lenv =
        lenv0
          { leFallbackSrcs =
              ownSrcs ++ leFallbackSrcs lenv0
          }
  createDirectoryIfMissing True drvDir
  writeFile drvMain src
  res <- compileDriver tc cf srcDir buildDir lenv name ver libFiles drvMain drvExe tag
  case res of
    Left err ->
      return
        (withDriverFailure
           (SuiteRecord
              { srPackage = name ++ "-" ++ ver
              , srSuite = fullSuite
              , srOrigin = "driver"
              , srSuiteType = sType
              , srProfile = "pure"
              , srNativeExit = Nothing
              , srTargetExit = Nothing
              , srVerdict = ""
              , srDetail = ""
              , srGraalExit = Nothing
              , srGraalVerdict = ""
              , srGraalDetail = ""
              , srRepro = ""
              , srBuildKey = bKey
              , srTestKey = tKey
              })
           err)
    Right exe -> do
      let env = defaultTestEnv (work </> "run" </> (name ++ "-" ++ ver) </> fullSuite)
      nat <- runLeg env exe []
      -- Differential JVM legs for the bundled driver (same sources the
      -- native leg ran); an absent backend stays an explicit
      -- compile-failure. Temurin 25 and GraalVM 25 share seed and
      -- sources, each with its own work dir. Honors @--target-ghc none@
      -- pinned in 'main'.
      let probe = jvmProbe
      (tgt, jvmNote, graal, graalNote, jvmWork, graalWork, entry) <- case probe of
        TargetUnavailable _ -> return (Nothing, "", Nothing, "", "", "", "")
        TargetAvailable {} -> do
          skip <- nativeCodeSkip cf srcDir
          case skip of
            Just why -> return (Nothing, why, Nothing, why, "", "", "")
            Nothing -> do
              entry <- suiteMainEntry drvMain
              -- As for upstream suites: boot libraries resolve to the
              -- installed units, so their unpacked sources stay off the
              -- frontend search path and out of the emission targets.
              -- From-source boot units (@pretty@\/@parsec@) emit from
              -- their unpacked wave sources instead (see 'jvmBootSplit').
              let isJvmBoot = isJvmBootUnit name
                  (jvmBoots, jvmFeExtra) = jvmBootSplit (lePackages lenv)
                  ownBootDirs =
                    if isJvmBoot
                      then ownLibSrcDirs cf srcDir
                      else []
                  ownJvmSrcs =
                    if Set.member name jvmFromSourceSet
                      then ownLibSrcDirs cf srcDir
                      else []
                  depJvmSrcs =
                    nubOrd
                      (concatMap
                         (\d -> Map.findWithDefault [] d fallbackMap)
                         [ b
                         | b <- lePackages lenv
                         , Set.member b jvmFromSourceSet
                         , b /= name
                         , not (Map.member b builtLibs)
                         ])
                  -- Built wave libraries' unpacked sources, mirroring the
                  -- upstream-suite leg: the frontend follows from-source
                  -- test-framework imports through @-i@.
                  builtJvmSrcs = nubOrd (concatMap blSrcDirs (Map.elems builtLibs))
                  idirs =
                    filter (`notElem` ownBootDirs)
                      (srcDir : buildDir : ownJvmSrcs ++ depJvmSrcs ++ builtJvmSrcs ++ leHiDirs lenv ++ leFallbackSrcs lenv)
                  targets =
                    if isJvmBoot
                      then [drvMain]
                      else libFiles ++ [drvMain]
                  jvmWork = work </> "jvm" </> (name ++ "-" ++ ver) </> fullSuite
                  graalWork = work </> "jvm-graal" </> (name ++ "-" ++ ver) </> fullSuite
              (tgt, jvmNote) <-
                runJvmLeg probe "42" jvmWork entry targets idirs jvmBoots jvmFeExtra
              (graal, graalNote) <-
                runJvmGraalLeg probe "42" graalWork entry targets idirs jvmBoots jvmFeExtra
              return (tgt, jvmNote, graal, graalNote, jvmWork, graalWork, entry)
      let (gExit, gVerdict, gDetail) = graalLegFields True nat (graal, graalNote) probe
          withExits =
            SuiteRecord
              { srPackage = name ++ "-" ++ ver
              , srSuite = fullSuite
              , srOrigin = "driver"
              , srSuiteType = sType
              , srProfile = "pure"
              , srNativeExit = Just (lrExit nat)
              , srTargetExit = fmap lrExit tgt
              , srVerdict = ""
              , srDetail = ""
              , srGraalExit = gExit
              , srGraalVerdict = gVerdict
              , srGraalDetail = gDetail
              , srRepro = ""
              , srBuildKey = bKey
              , srTestKey = tKey
              }
          withRepro s = s {srRepro = mkRepro exe jvmWork graalWork entry s}
      return
        ( withRepro
            (case (tgt, probe) of
               (Just _, _) ->
                 withExits {srVerdict = verdictLabel (compareLegs (Just nat) tgt)}
               (Nothing, TargetAvailable {}) ->
                 withCompileFailure withExits jvmNote
               (Nothing, TargetUnavailable {}) ->
                 withExits
                   { srVerdict =
                       if lrExit nat == 0
                         then "compile-failure:target-backend-unavailable"
                         else "semantic-mismatch:driver-native-exit-" ++ show (lrExit nat)
                   })
        )

-- | Compile a driver main against installed boot units (@-package@) or
-- already-built library archives plus stanza link options, in a
-- per-driver objdir with @-main-is@, a @cabal_macros.h@
-- for the driver's version guards and a trailing @-Wwarn@; driver
-- failures carry their own bucket (@\"bucket: detail\"@ with a clean
-- slug). The compile runs with
-- the objdir as cwd (never the unpacked source root): GHC always searches
-- the cwd implicitly, so compiling from the source root would expose
-- colocated library sources as home modules and force their recompilation
-- with driver flags. Unpacked boot sources never ride along on @-i@.
-- Library sources compile in a FIRST invocation under the library
-- stanza's own extensions\/cpp-options (e.g. regex-tdfa's MagicHash);
-- the bundled main compiles in a SECOND invocation under plain driver
-- flags. Linking runs as a third GHC invocation via 'linkTestMain',
-- since the oracle @-pgml@ pin would otherwise redirect the link phase
-- through @unlit@.
compileDriver
  :: Toolchain -> CabalFile -> FilePath -> FilePath -> LinkEnv -> String -> String -> [FilePath] -> FilePath -> FilePath -> String
  -> IO (Either String FilePath)
compileDriver tc cf srcDir buildDir lenv ownName ownVer libFiles drvMain drvExe tag = do
  let objDir = buildDir ++ "-driver-obj-" ++ tag
      -- The unpacked source root stays off @-i@ (its rooted
      -- @hs-source-dirs@ ride along only through 'leFallbackSrcs' for
      -- unbuilt libraries): a source root on @-i@ would expose colocated
      -- library sources of a BUILT library as home modules and force
      -- their recompilation with driver flags. Built units resolve
      -- through the wave package DB (see 'waveUnitFlags' below) and boot
      -- units through the oracle DB via @-package@.
      rootDirs = [buildDir]
      iFlags =
        concatMap (\d -> ["-i" ++ d])
          (rootDirs ++ leHiDirs lenv ++ leFallbackSrcs lenv)
  -- Fresh objdir: the link phase below globs its objects, so stale
  -- outputs from older runs must never leak in.
  haveObj <- doesDirectoryExist objDir
  if haveObj then removeDirectoryRecursive objDir else return ()
  createDirectoryIfMissing True objDir
  unlit <- unlitArgsFor tc ([drvMain] ++ libFiles)
  entry <- suiteMainEntry drvMain
  writeCabalMacros objDir ownName ownVer (nubOrd ((ownName, ownVer) : leDepVersions lenv))
  let pkgFlags = packageFlags (lePackages lenv)
      -- Library sources compile under the LIBRARY stanza's own flags
      -- (extensions such as regex-tdfa's MagicHash, cpp options), while
      -- the bundled driver main keeps plain driver flags: one ghc
      -- invocation cannot serve both, and library flags such as
      -- NoImplicitPrelude would otherwise break the generated main.
      libStanzas = [s | s <- cfStanzas cf, rsKind s == "library"]
      libExts = nubOrd (concatMap stanzaExtensions libStanzas)
      libCpp = nubOrd (concatMap stanzaCppOptions libStanzas)
      libIncDirs = nubOrd (concatMap (stanzaIncludeDirs srcDir) libStanzas)
      libIncFlags = ["-I" ++ d | d <- libIncDirs]
      baseArgs =
        unlit ++ ["--make", "-no-link", "-O1", "-outputdir", objDir
        , "-hidir", objDir, "-odir", objDir]
          ++ ["-I" ++ objDir]
          ++ iFlags
          ++ pkgFlags
          -- Wave package DB plus one @-package@ per registered built
          -- library: the driver main resolves built wave imports
          -- (including the package's own library) through installed
          -- units, fixing @driver-compile:missing-module-dep@ for Diff
          -- and siblings whose sources live under a stanza subdir.
          -- Dependency link flags for the compile-time (GHCi\/TH)
          -- loader, as in suite compiles (see 'ghciLoadOpts').
          ++ waveUnitFlags lenv
          ++ ghciLoadOpts lenv
      libArgs =
        baseArgs
          ++ libIncFlags
          ++ libExts
          ++ map ("-optP" ++) libCpp
          ++ macrosIncludeArgs (objDir </> "cabal_macros.h")
          ++ libFiles
          ++ ["-Wwarn"]
      mainArgs =
        baseArgs
          ++ [drvMain]
          ++ macrosIncludeArgs (objDir </> "cabal_macros.h")
          ++ safeWarningFlags
          ++ ["-main-is", entry, "-Wwarn"]
      runOne args = do
        r <- runBounded 600 (tcGhc tc) args (Just objDir) []
        case prExit r of
          ExitSuccess -> return (Right ())
          _ ->
            return
              (Left
                 (classifyDriverError (prStderr r)
                    ++ ": " ++ take 800 (prStdout r ++ "\n" ++ prStderr r)))
  libRes <- if null libFiles then return (Right ()) else runOne libArgs
  case libRes of
    Left err -> return (Left err)
    Right () -> do
      mainRes <- runOne mainArgs
      case mainRes of
        Left err -> return (Left err)
        Right () ->
          linkTestMain tc objDir drvExe entry (leArchives lenv) (leLinkOpts lenv) (leLinkBoots lenv) (lePkgDb lenv)

classifyDriverError :: String -> String
classifyDriverError msg
  | "Could not find module" `isInfixOf` msg = "missing-module-dep"
  | otherwise = "ghc-compile-failure"
  where

-- ------------------------------------------------------- report

-- | Regenerate reports from receipts + snapshot.
cmdReport :: Map.Map String String -> IO ()
cmdReport m = do
  snap <- loadSnapshot (opt m "snapshot" "stackage-914-snapshot.json")
  let work = opt m "work" "work"
      reportDir = opt m "report-dir" (work </> "reports")
      entryMap = Map.fromList [(entryKey e, e) | e <- snapPackages snap]
  recTriples <- mapM (readReceipt work) (Map.keys entryMap)
  probe <- probeJvmTarget
  (cacheHits, cacheMisses) <- readCacheCounts work
  let recs = [r | Just (r, _, _) <- recTriples]
  let pkgs = sortBy (comparing prName) recs
      report =
        (emptyReport :: CampaignReport)
          { crUpstream = snapUpstream snap
          , crCompiler = snapCompiler snap
          , crArtifactAbi = "artifact-abi-v6"
          , crTargetStatus = targetProbeStatus probe
          , crGraalStatus = graalProbeStatus probe
          , crCacheHits = cacheHits
          , crCacheMisses = cacheMisses
          , crPackages = pkgs
          }
  createDirectoryIfMissing True reportDir
  writeFile (reportDir </> "stackage-914-conformance.json") (emitReportJson report)
  writeFile (reportDir </> "STACKAGE-914-CONFORMANCE.md") (emitReportMarkdown report)
  writeFile (reportDir </> "pixel-matrix.json") (emitPixelJson report)
  B.writeFile (reportDir </> "pixel-matrix.png") (B.pack (emitPixelPng report))
  putStrLn ("report: " ++ show (length pkgs) ++ " packages")
