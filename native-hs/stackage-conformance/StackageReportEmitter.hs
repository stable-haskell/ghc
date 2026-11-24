-- SPDX-License-Identifier: Apache-2.0
-- | Campaign report types: per-package build records, per-suite test
-- records, and canonical JSON + Markdown emission.
module StackageReportEmitter
  ( SuiteRecord (..)
  , PackageRecord (..)
  , CampaignReport (..)
  , emptyReport
  , emitReportJson
  , emitReportMarkdown
  ) where

import Data.List (intercalate, sortBy)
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

emptyReport :: CampaignReport
emptyReport =
  CampaignReport
    { crSnapshot = "stackage-914"
    , crUpstream = ""
    , crCompiler = "ghc-9.14"
    , crTargetId = "native-oracle-9.14+jvm-temurin-25"
    , crArtifactAbi = "artifact-abi-v1"
    , crSeedConfig = "seed-42"
    , crTargetStatus = "unknown: probe not run"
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
    ++ ",\"packageCount\":" ++ show (length (crPackages r))
    ++ ",\"packages\":["
    ++ intercalate "," (map emitPackage sorted)
    ++ "]}"
  where
    sorted = sortBy (comparing prName) (crPackages r)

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
