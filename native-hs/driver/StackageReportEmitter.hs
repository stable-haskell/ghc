-- SPDX-License-Identifier: Apache-2.0
-- | Campaign report types: per-package build records, per-suite test
-- records, and canonical JSON + Markdown emission.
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
  ) where

import Data.List (intercalate, nub, sort, sortBy)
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

-- | @(nativePassed, nativeTotal, targetBlocked)@ leg counts.
campaignSummary :: CampaignReport -> (Int, Int, Int)
campaignSummary r = (nativePass, nativeTotal, targetBlocked)
  where
    allSuites = concatMap prSuites (crPackages r)
    nativePass = length [s | s <- allSuites, srNativeExit s == Just 0]
    nativeTotal = length [s | s <- allSuites, srNativeExit s /= Nothing]
    targetBlocked =
      length [s | s <- allSuites, contains "target-backend-unavailable" (srVerdict s)]
    contains p s = any (p `isPfx`) (tailsOf s)
    isPfx p s2 = take (length p) s2 == p
    tailsOf [] = []
    tailsOf x@(_:xs) = x : tailsOf xs

-- | Per-target differential leg counts: @(temurinPass, graalPass, total)@.
-- A leg counts as passed on @pass-exact@ or @pass-normalized@.
campaignTargetSummary :: CampaignReport -> (Int, Int, Int)
campaignTargetSummary r = (temurinPass, graalPass, temurinPass + graalPass)
  where
    allSuites = concatMap prSuites (crPackages r)
    temurinPass =
      length [s | s <- allSuites, srVerdict s `elem` ["pass-exact", "pass-normalized"]]
    graalPass =
      length [s | s <- allSuites, srGraalVerdict s `elem` ["pass-exact", "pass-normalized"]]

-- | Package records per build wave: @[(wave, count)]@ in ascending wave
-- order. Every wave package yields exactly one record, so the counts sum
-- to @packageCount@.
waveCounts :: CampaignReport -> [(Int, Int)]
waveCounts r =
  [(w, length [p | p <- crPackages r, prWave p == w]) | w <- waves]
  where
    waves = nub (sort (map prWave (crPackages r)))

-- | Build-status bucket: the slug before the first colon (@built@,
-- @build-failed@, @missing-sdist@, @hash-mismatch@, @unpack-failed@,
-- @no-cabal-file@, @cabal-parse-failed@). Raw compiler chatter after the
-- first colon never enters the bucket.
statusBucket :: String -> String
statusBucket s = takeWhile (/= ':') s

-- | Package records per build-status bucket: @[(bucket, count)]@ in
-- sorted bucket order. The counts sum to @packageCount@.
statusCounts :: CampaignReport -> [(String, Int)]
statusCounts r =
  [(b, length [p | p <- crPackages r, statusBucket (prBuildStatus p) == b]) | b <- buckets]
  where
    buckets = nub (sort (map (statusBucket . prBuildStatus) (crPackages r)))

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
emitSuite s =
  "{"
    ++ "\"package\":" ++ q (srPackage s)
    ++ ",\"suite\":" ++ q (srSuite s)
    ++ ",\"origin\":" ++ q (srOrigin s)
    ++ ",\"suiteType\":" ++ q (srSuiteType s)
    ++ ",\"profile\":" ++ q (srProfile s)
    ++ ",\"nativeExit\":" ++ maybe "null" show (srNativeExit s)
    ++ ",\"targetExit\":" ++ maybe "null" show (srTargetExit s)
    ++ ",\"verdict\":" ++ q (srVerdict s)
    ++ ",\"detail\":" ++ q (srDetail s)
    ++ ",\"graalExit\":" ++ maybe "null" show (srGraalExit s)
    ++ ",\"graalVerdict\":" ++ q (srGraalVerdict s)
    ++ ",\"graalDetail\":" ++ q (srGraalDetail s)
    ++ ",\"repro\":" ++ q (srRepro s)
    ++ ",\"buildKey\":" ++ q (srBuildKey s)
    ++ ",\"testKey\":" ++ q (srTestKey s)
    ++ "}"

emitPackage :: PackageRecord -> String
emitPackage p =
  "{"
    ++ "\"name\":" ++ q (prName p)
    ++ ",\"version\":" ++ q (prVersion p)
    ++ ",\"profile\":" ++ q (prProfile p)
    ++ ",\"profileReasons\":[" ++ intercalate "," (map q (prProfileReasons p)) ++ "]"
    ++ ",\"wave\":" ++ show (prWave p)
    ++ ",\"buildKey\":" ++ q (prBuildKey p)
    ++ ",\"buildStatus\":" ++ q (prBuildStatus p)
    ++ ",\"suites\":[" ++ intercalate "," (map emitSuite (prSuites p)) ++ "]"
    ++ "}"

emitReportJson :: CampaignReport -> String
emitReportJson r =
  "{"
    ++ "\"snapshot\":" ++ q (crSnapshot r)
    ++ ",\"upstream\":" ++ q (crUpstream r)
    ++ ",\"compiler\":" ++ q (crCompiler r)
    ++ ",\"targetId\":" ++ q (crTargetId r)
    ++ ",\"artifactAbi\":" ++ q (crArtifactAbi r)
    ++ ",\"seedConfig\":" ++ q (crSeedConfig r)
    ++ ",\"graalStatus\":" ++ q (crGraalStatus r)
    ++ ",\"targetStatus\":" ++ q (crTargetStatus r)
    ++ ",\"cacheHits\":" ++ show (crCacheHits r)
    ++ ",\"cacheMisses\":" ++ show (crCacheMisses r)
    ++ ",\"packageCount\":" ++ show (length (crPackages r))
    ++ ",\"summary\":" ++ emitSummary r
    ++ ",\"targetSummary\":" ++ emitTargetSummary r
    ++ ",\"waveCounts\":" ++ emitIntPairs (waveCounts r)
    ++ ",\"statusCounts\":" ++ emitStrPairs (statusCounts r)
    ++ ",\"packages\":["
    ++ intercalate "," (map emitPackage sorted)
    ++ "]}"
  where
    sorted = sortBy (comparing prName) (crPackages r)
    (nativePass, nativeTotal, targetBlocked) = campaignSummary r
    (temurinPass, graalPass, totalPass) = campaignTargetSummary r
    emitSummary _ =
      "{\"nativePassed\":" ++ show nativePass
        ++ ",\"nativeTotal\":" ++ show nativeTotal
        ++ ",\"targetBlocked\":" ++ show targetBlocked ++ "}"
    emitTargetSummary _ =
      "{\"temurinPassed\":" ++ show temurinPass
        ++ ",\"graalPassed\":" ++ show graalPass
        ++ ",\"totalPassed\":" ++ show totalPass ++ "}"
    emitIntPairs ps =
      "{"
        ++ intercalate
             ","
             ["\"" ++ show w ++ "\":" ++ show n | (w, n) <- ps]
        ++ "}"
    emitStrPairs ps =
      "{"
        ++ intercalate
             ","
             ["\"" ++ jsonEscape b ++ "\":" ++ show n | (b, n) <- ps]
        ++ "}"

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
            , "semantic-mismatch:" `isPfx` srVerdict s
              || "semantic-mismatch:" `isPfx` srGraalVerdict s
            ]
          isPfx p s2 = take (length p) s2 == p
          row s =
            "- " ++ srPackage s ++ " " ++ srSuite s ++ ": " ++ srRepro s
       in ["", "## Divergence reproducers", ""]
            ++ (if null bad then ["None."] else map row bad)
