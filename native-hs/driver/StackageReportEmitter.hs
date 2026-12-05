-- SPDX-License-Identifier: Apache-2.0
-- | Campaign report types: per-package build records, per-suite test
-- records, and canonical JSON + Markdown emission.
--
-- Note [B3 Stackage Driver Perf]
--   Per-wave, per-status-bucket, and leg-count tallies scanned the
--   package/suite lists once per bucket (O(B*N)); each now folds once
--   into a strict 'Map' (O(N log N)). Deduplication uses the
--   order-preserving 'nubOrd' (O(N log N)) instead of the quadratic
--   list duplicates scan, and JSON
--   assembly uses difference-list ('ShowS') builders instead of
--   left-nested '(++)'. Substring probes use 'isInfixOf' over a shared
--   haystack instead of a hand-rolled 'tailsOf'. All renderings are
--   byte-identical. Zero new flags.
module StackageReportEmitter
  ( SuiteRecord (..)
  , PackageRecord (..)
  , CampaignReport (..)
  , emptyReport
  , campaignSummary
  , campaignTargetSummary
  , waveCounts
  , statusBucket
  , statusCounts
  , emitReportJson
  , emitReportMarkdown
  , nubOrd
  , qShowS
  ) where

import Data.List (isInfixOf, sort, sortBy)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Ord (comparing)
import StackageSnapshotModel (jsonEscape)

data SuiteRecord = SuiteRecord
  { srPackage :: String
  , srSuite :: String
  , srOrigin :: String
  , srSuiteType :: String
  , srProfile :: String
  , srNativeExit :: Maybe Int
  , srTargetExit :: Maybe Int
  , srVerdict :: String
  , srDetail :: String
  , srGraalExit :: Maybe Int
  , srGraalVerdict :: String
  , srGraalDetail :: String
  , srRepro :: String
  , srBuildKey :: String
  , srTestKey :: String
  } deriving (Eq, Show)

data PackageRecord = PackageRecord
  { prName :: String
  , prVersion :: String
  , prProfile :: String
  , prProfileReasons :: [String]
  , prWave :: Int
  , prBuildKey :: String
  , prBuildStatus :: String
  , prSuites :: [SuiteRecord]
  } deriving (Eq, Show)

data CampaignReport = CampaignReport
  { crSnapshot :: String
  , crUpstream :: String
  , crCompiler :: String
  , crTargetId :: String
  , crArtifactAbi :: String
  , crSeedConfig :: String
  , crTargetStatus :: String
  , crGraalStatus :: String
  , crCacheHits :: Int
  , crCacheMisses :: Int
  , crPackages :: [PackageRecord]
  } deriving (Eq, Show)

-- | Order-preserving deduplication in O(N log N) via a 'Set' probe
-- (see Note [B3 Stackage Driver Perf]).
nubOrd :: Ord a => [a] -> [a]
nubOrd = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Quoted JSON string as a difference list (see Note [B3 Stackage
-- Driver Perf]): O(1) append, byte-identical rendering.
qShowS :: String -> ShowS
qShowS s = (q s ++)

-- | @(nativePassed, nativeTotal, targetBlocked)@ leg counts.
-- Single-pass strict fold (see Note [B3 Stackage Driver Perf]).
campaignSummary :: CampaignReport -> (Int, Int, Int)
campaignSummary r = foldr count (0, 0, 0) allSuites
  where
    allSuites = concatMap prSuites (crPackages r)
    count s (pass, total, blocked) =
      ( if srNativeExit s == Just 0 then pass + 1 else pass
      , case srNativeExit s of
          Just _ -> total + 1
          Nothing -> total
      , if "target-backend-unavailable" `isInfixOf` srVerdict s
          then blocked + 1
          else blocked
      )

-- | Per-target differential leg counts: @(temurinPass, graalPass, total)@.
-- A leg counts as passed on @pass-exact@ or @pass-normalized@.
-- Single-pass strict fold (see Note [B3 Stackage Driver Perf]).
campaignTargetSummary :: CampaignReport -> (Int, Int, Int)
campaignTargetSummary r = (temurinPass, graalPass, temurinPass + graalPass)
  where
    allSuites = concatMap prSuites (crPackages r)
    (temurinPass, graalPass) = foldr count (0, 0) allSuites
    count s (t, g) =
      ( if srVerdict s `elem` ["pass-exact", "pass-normalized"] then t + 1 else t
      , if srGraalVerdict s `elem` ["pass-exact", "pass-normalized"] then g + 1 else g
      )

-- | Package records per build wave: @[(wave, count)]@ in ascending wave
-- order. Every wave package yields exactly one record, so the counts sum
-- to @packageCount@. Single-pass 'Map' tally (see Note [B3 Stackage
-- Driver Perf]).
waveCounts :: CampaignReport -> [(Int, Int)]
waveCounts r = sort (Map.toList counts)
  where
    counts :: Map.Map Int Int
    counts = foldr (\p -> Map.insertWith (+) (prWave p) 1) Map.empty (crPackages r)

-- | Build-status bucket: the slug before the first colon (@built@,
-- @build-failed@, @missing-sdist@, @hash-mismatch@, @unpack-failed@,
-- @no-cabal-file@, @cabal-parse-failed@). Raw compiler chatter after the
-- first colon never enters the bucket.
statusBucket :: String -> String
statusBucket s = takeWhile (/= ':') s

-- | Package records per build-status bucket: @[(bucket, count)]@ in
-- sorted bucket order. The counts sum to @packageCount@. Single-pass
-- 'Map' tally (see Note [B3 Stackage Driver Perf]).
statusCounts :: CampaignReport -> [(String, Int)]
statusCounts r = sort (Map.toList counts)
  where
    counts :: Map.Map String Int
    counts =
      foldr (\p -> Map.insertWith (+) (statusBucket (prBuildStatus p)) 1)
        Map.empty
        (crPackages r)

emptyReport :: CampaignReport
emptyReport =
  CampaignReport
    { crSnapshot = "stackage-914"
    , crUpstream = ""
    , crCompiler = "ghc-9.14"
    , crTargetId = "native-oracle-9.14+jvm-temurin-25+jvm-graalvm-25"
    , crArtifactAbi = "artifact-abi-v1"
    , crSeedConfig = "seed-42"
    , crTargetStatus = "unknown: probe not run"
    , crGraalStatus = "unknown: probe not run"
    , crCacheHits = 0
    , crCacheMisses = 0
    , crPackages = []
    }

q :: String -> String
q s = "\"" ++ jsonEscape s ++ "\""

emitSuite :: SuiteRecord -> String
emitSuite s = build ""
  where
    build =
      ("{" ++)
        . ("\"package\":" ++)
        . qShowS (srPackage s)
        . (",\"suite\":" ++)
        . qShowS (srSuite s)
        . (",\"origin\":" ++)
        . qShowS (srOrigin s)
        . (",\"suiteType\":" ++)
        . qShowS (srSuiteType s)
        . (",\"profile\":" ++)
        . qShowS (srProfile s)
        . (",\"nativeExit\":" ++)
        . ((maybe "null" show (srNativeExit s)) ++)
        . (",\"targetExit\":" ++)
        . ((maybe "null" show (srTargetExit s)) ++)
        . (",\"verdict\":" ++)
        . qShowS (srVerdict s)
        . (",\"detail\":" ++)
        . qShowS (srDetail s)
        . (",\"graalExit\":" ++)
        . ((maybe "null" show (srGraalExit s)) ++)
        . (",\"graalVerdict\":" ++)
        . qShowS (srGraalVerdict s)
        . (",\"graalDetail\":" ++)
        . qShowS (srGraalDetail s)
        . (",\"repro\":" ++)
        . qShowS (srRepro s)
        . (",\"buildKey\":" ++)
        . qShowS (srBuildKey s)
        . (",\"testKey\":" ++)
        . qShowS (srTestKey s)
        . ("}" ++)

emitPackage :: PackageRecord -> String
emitPackage p = build ""
  where
    build =
      ("{" ++)
        . ("\"name\":" ++)
        . qShowS (prName p)
        . (",\"version\":" ++)
        . qShowS (prVersion p)
        . (",\"profile\":" ++)
        . qShowS (prProfile p)
        . (",\"profileReasons\":[" ++)
        . renderQuotedList (prProfileReasons p)
        . ("],\"wave\":" ++)
        . (show (prWave p) ++)
        . (",\"buildKey\":" ++)
        . qShowS (prBuildKey p)
        . (",\"buildStatus\":" ++)
        . qShowS (prBuildStatus p)
        . (",\"suites\":[" ++)
        . renderSuites (prSuites p)
        . ("]}" ++)

-- | Comma-separated rendering with a single 'ShowS' fold (see Note [B3
-- Stackage Driver Perf]).
renderQuotedList :: [String] -> ShowS
renderQuotedList [] = id
renderQuotedList (x : xs) = qShowS x . renderRest xs
  where
    renderRest [] = id
    renderRest (y : ys) = ("," ++) . qShowS y . renderRest ys

renderSuites :: [SuiteRecord] -> ShowS
renderSuites [] = id
renderSuites (x : xs) = ((emitSuite x ++) . renderRest xs)
  where
    renderRest [] = id
    renderRest (y : ys) = ("," ++) . ((emitSuite y ++) . renderRest ys)

emitReportJson :: CampaignReport -> String
emitReportJson r = build ""
  where
    sorted = sortBy (comparing prName) (crPackages r)
    (nativePass, nativeTotal, targetBlocked) = campaignSummary r
    (temurinPass, graalPass, totalPass) = campaignTargetSummary r
    build =
      ("{" ++)
        . ("\"snapshot\":" ++)
        . qShowS (crSnapshot r)
        . (",\"upstream\":" ++)
        . qShowS (crUpstream r)
        . (",\"compiler\":" ++)
        . qShowS (crCompiler r)
        . (",\"targetId\":" ++)
        . qShowS (crTargetId r)
        . (",\"artifactAbi\":" ++)
        . qShowS (crArtifactAbi r)
        . (",\"seedConfig\":" ++)
        . qShowS (crSeedConfig r)
        . (",\"graalStatus\":" ++)
        . qShowS (crGraalStatus r)
        . (",\"targetStatus\":" ++)
        . qShowS (crTargetStatus r)
        . (",\"cacheHits\":" ++)
        . (show (crCacheHits r) ++)
        . (",\"cacheMisses\":" ++)
        . (show (crCacheMisses r) ++)
        . (",\"packageCount\":" ++)
        . (show (length (crPackages r)) ++)
        . (",\"summary\":" ++)
        . emitSummary
        . (",\"targetSummary\":" ++)
        . emitTargetSummary
        . (",\"waveCounts\":" ++)
        . emitIntPairs (waveCounts r)
        . (",\"statusCounts\":" ++)
        . emitStrPairs (statusCounts r)
        . (",\"packages\":[" ++)
        . renderPackages sorted
        . ("]}" ++)
    emitSummary =
      ("{\"nativePassed\":" ++)
        . (show nativePass ++)
        . (",\"nativeTotal\":" ++)
        . (show nativeTotal ++)
        . (",\"targetBlocked\":" ++)
        . (show targetBlocked ++)
        . ("}" ++)
    emitTargetSummary =
      ("{\"temurinPassed\":" ++)
        . (show temurinPass ++)
        . (",\"graalPassed\":" ++)
        . (show graalPass ++)
        . (",\"totalPassed\":" ++)
        . (show totalPass ++)
        . ("}" ++)
    emitIntPairs ps = renderObj [(show w, n) | (w, n) <- ps]
    emitStrPairs ps = renderObj [(jsonEscape b, n) | (b, n) <- ps]
    renderObj [] = ("{}" ++)
    renderObj ps =
      ("{" ++)
        . foldr (.) id (punctuate ("," ++) (map renderPair ps))
        . ("}" ++)
    renderPair (k, n) = (("\"" ++ k ++ "\":" ++ show n) ++)
    punctuate _ [] = []
    punctuate _ [x] = [x]
    punctuate sep (x : xs) = x : sep : punctuate sep xs
    renderPackages [] = id
    renderPackages (x : xs) = ((emitPackage x ++) . renderRest xs)
    renderRest [] = id
    renderRest (y : ys) = ("," ++) . ((emitPackage y ++) . renderRest ys)

emitReportMarkdown :: CampaignReport -> String
emitReportMarkdown r =
  unlines
    ( [ "# Stackage 9.14 Conformance Campaign"
      , ""
      , "Snapshot: " ++ crSnapshot r ++ " (" ++ crUpstream r ++ ")"
      , "Compiler: " ++ crCompiler r ++ " native oracle; target " ++ crTargetId r
      , "Artifact ABI: " ++ crArtifactAbi r ++ "; seeds " ++ crSeedConfig r
      , "Native legs passed: " ++ show nativePass ++ "/" ++ show nativeTotal
        ++ " (target JVM legs: " ++ crTargetStatus r ++ ")"
      , "Temurin 25 legs passed: " ++ show temurinPass
        ++ " (GraalVM 25 legs: " ++ crGraalStatus r ++ ")"
      , "GraalVM 25 legs passed: " ++ show graalPass ++ "/" ++ show suiteTotal
      , "CAS cache: " ++ show (crCacheHits r) ++ " hits / "
        ++ show (crCacheMisses r) ++ " misses (ArtifactABI "
        ++ crArtifactAbi r ++ " + MstgCasHasher build/test keys)"
      , ""
      , "## Verdict taxonomy"
      , ""
      , "pass-exact, pass-normalized, test-failure-parity, compile-failure:<bucket>,"
      , "semantic-mismatch:<detail>, timeout. Upstream suites are always preferred;"
      , "DriverSuite rows are bundled standalone drivers (origin=driver)."
      , ""
      , "## Per-package results"
      , ""
      , "| package | version | profile | wave | build | suite | origin | verdict |"
      , "| --- | --- | --- | --- | --- | --- | --- | --- |"
      ]
       ++ concatMap pkgRows (crPackages r)
       ++ [ ""
          , "## Per-target differential legs"
          , ""
          , "| package | suite | native | jvm-temurin25 | jvm-graalvm25 |"
          , "| --- | --- | --- | --- | --- |"
          ]
       ++ concatMap targetRows (crPackages r)
       ++ reproSection
       ++ [ "", "## Reproduction", ""
          , "Re-run the campaign with the same seeds and CAS receipts:"
          , ""
          , "```"
          , "ghc-stackage-conformance run-all --snapshot nix/stackage-914-snapshot.json --work /private/tmp/wo71-stackage"
          , "```"
          ]
    )
  where
    (nativePass, nativeTotal, _) = campaignSummary r
    (temurinPass, graalPass, _) = campaignTargetSummary r
    suiteTotal = sum (map (length . prSuites) (crPackages r))
    pkgRows p =
      let suites = prSuites p
          row s =
            "| " ++ prName p ++ " | " ++ prVersion p ++ " | " ++ prProfile p
              ++ " | " ++ show (prWave p) ++ " | " ++ prBuildStatus p
              ++ " | " ++ srSuite s ++ " | " ++ srOrigin s ++ " | " ++ srVerdict s ++ " |"
       in if null suites
            then
              [ "| " ++ prName p ++ " | " ++ prVersion p ++ " | " ++ prProfile p
                  ++ " | " ++ show (prWave p) ++ " | " ++ prBuildStatus p
                  ++ " | - | - | - |"
              ]
            else map row suites
    targetRows p =
      let suites = prSuites p
          row s =
            "| " ++ prName p ++ " | " ++ srSuite s ++ " | " ++ exitLabel (srNativeExit s)
              ++ " | " ++ srVerdict s ++ " | " ++ srGraalVerdict s ++ " |"
       in if null suites
            then
              [ "| " ++ prName p ++ " | - | " ++ prBuildStatus p ++ " | - | - |" ]
            else map row suites
    exitLabel Nothing = "not-built"
    exitLabel (Just 0) = "pass"
    exitLabel (Just n) = "exit-" ++ show n
    -- Minimal reproducers for genuine divergences: one command-like line
    -- per diverged suite (Temurin or GraalVM), never for passing legs.
    reproSection =
      let bad =
            [ s
            | p <- crPackages r
            , s <- prSuites p
            , "semantic-mismatch:" `isPrefixOf'` srVerdict s
              || "semantic-mismatch:" `isPrefixOf'` srGraalVerdict s
            ]
          isPrefixOf' pfx s2 = take (length pfx) s2 == pfx
          row s =
            "- " ++ srPackage s ++ " " ++ srSuite s ++ ": " ++ srRepro s
       in ["", "## Divergence reproducers", ""]
            ++ (if null bad then ["None."] else map row bad)
