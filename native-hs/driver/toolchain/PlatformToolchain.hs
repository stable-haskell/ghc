-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Declarative platform-toolchain plan mirror (alpha.1).
--
-- This module is the Haskell mirror of @scripts\/alpha1_toolchain_plan.py@:
-- each supported cross target maps to a fixed tool row, so downstream
-- code resolves CC\/LD\/AR\/NM\/RANLIB, readelf, merge-objs behaviour, and
-- C++ runtime link words without invoking any external prober and without
-- a fake package unit for the C++ runtime.
--
-- Note [Declarative platform toolchain plan]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy configure path probes the C\/C++ toolchain at configure time
-- and smuggles the C++ runtime through the package database as if it were
-- a Haskell unit. Both mechanisms are abolished here: unknown triples are
-- refused ('Left'), never probed or defaulted, and validation rejects the
-- abolished markers outright. 'resolvePlan' and 'validatePlan' are total.
module PlatformToolchain
  ( ToolchainPlan (..)
  , ToolchainFailure (..)
  , supportedTriples
  , resolvePlan
  , validatePlan
  ) where

import Data.List (isInfixOf)

-- | Fixed tool row for one target triple.
data ToolchainPlan = ToolchainPlan
  { planTriple :: !String
  , planCc :: !String
  , planCxx :: !String
  , planLd :: !String
  , planAr :: !String
  , planNm :: !String
  , planRanlib :: !String
  , planReadelf :: !String
  , planMergeObjs :: !String
  , planCxxLibs :: ![String]
  } deriving (Eq, Show)

-- | Deterministic fail-closed refusal.
data ToolchainFailure
  = UnknownTriple String
  | RefusedOverride String
  | InvalidPlan String
  deriving (Eq, Show)

darwinCxx :: [String]
darwinCxx = ["-lc++"]

linuxCxx :: [String]
linuxCxx = ["-lstdc++", "-lm"]

-- | The closed set of supported declarative cross targets.
supportedPlans :: [ToolchainPlan]
supportedPlans =
  [ ToolchainPlan "aarch64-darwin" "clang" "clang++" "ld" "ar" "nm" "ranlib" "llvm-readelf" "NO" darwinCxx
  , ToolchainPlan "x86_64-darwin" "clang" "clang++" "ld" "ar" "nm" "ranlib" "llvm-readelf" "NO" darwinCxx
  , ToolchainPlan "aarch64-linux" "aarch64-linux-gnu-gcc" "aarch64-linux-gnu-g++" "aarch64-linux-gnu-ld" "aarch64-linux-gnu-ar" "aarch64-linux-gnu-nm" "aarch64-linux-gnu-ranlib" "aarch64-linux-gnu-readelf" "YES" linuxCxx
  , ToolchainPlan "x86_64-linux" "gcc" "g++" "ld" "ar" "nm" "ranlib" "readelf" "YES" linuxCxx
  , ToolchainPlan "armv6-linux-gnueabihf" "arm-linux-gnueabihf-gcc" "arm-linux-gnueabihf-g++" "arm-linux-gnueabihf-ld" "arm-linux-gnueabihf-ar" "arm-linux-gnueabihf-nm" "arm-linux-gnueabihf-ranlib" "arm-linux-gnueabihf-readelf" "YES" linuxCxx
  , ToolchainPlan "s390x-linux-gnu" "s390x-linux-gnu-gcc" "s390x-linux-gnu-g++" "s390x-linux-gnu-ld" "s390x-linux-gnu-ar" "s390x-linux-gnu-nm" "s390x-linux-gnu-ranlib" "s390x-linux-gnu-readelf" "YES" linuxCxx
  , ToolchainPlan "ppc64-linux-gnu" "powerpc64-linux-gnu-gcc" "powerpc64-linux-gnu-g++" "powerpc64-linux-gnu-ld" "powerpc64-linux-gnu-ar" "powerpc64-linux-gnu-nm" "powerpc64-linux-gnu-ranlib" "powerpc64-linux-gnu-readelf" "YES" linuxCxx
  ]

-- | Closed C++ runtime link-word vocabulary.
cxxVocab :: [String]
cxxVocab = ["-lc++", "-lstdc++", "-lm", "-lc"]

-- | Abolished legacy markers: the configure-time toolchain prober and the
-- fake C++-runtime package unit must never appear in an emitted plan.
-- This table is the Haskell mirror of @LEGACY_MARKERS@ in
-- @scripts\/alpha1_toolchain_plan.py@; mentioning the markers here is the
-- enforcement mechanism itself, never an emission.
legacyMarkers :: [String]
legacyMarkers = ["system-cxx-std-lib", "ghc-toolchain"]

-- | True when a plan field carries either abolished legacy marker.
carriesLegacy :: String -> Bool
carriesLegacy field = any (`isInfixOf` field) legacyMarkers

-- | All supported target triples, in canonical order.
supportedTriples :: [String]
supportedTriples = map planTriple supportedPlans

-- | Resolve a triple to its plan; unknown triples fail closed.
resolvePlan :: String -> Either ToolchainFailure ToolchainPlan
resolvePlan triple =
  case filter (\p -> planTriple p == triple) supportedPlans of
    [plan] -> Right plan
    _ -> Left (UnknownTriple triple)

-- | Check a plan against the schema invariants (total).
validatePlan :: ToolchainPlan -> Either ToolchainFailure ToolchainPlan
validatePlan plan
  | any null tools = Left (InvalidPlan ("empty tool path in " ++ planTriple plan))
  | planMergeObjs plan /= "YES" && planMergeObjs plan /= "NO" =
      Left (InvalidPlan ("merge-objs must be YES or NO in " ++ planTriple plan))
  | null (planCxxLibs plan) = Left (InvalidPlan ("empty cxx libs in " ++ planTriple plan))
  | any (`notElem` cxxVocab) (planCxxLibs plan) =
      Left (InvalidPlan ("cxx lib outside closed vocabulary in " ++ planTriple plan))
  | any carriesLegacy (planTriple plan : planMergeObjs plan : tools ++ planCxxLibs plan) =
      Left (InvalidPlan ("abolished legacy marker in " ++ planTriple plan))
  | otherwise = Right plan
  where
    tools = [ planCc plan, planCxx plan, planLd plan
            , planAr plan, planNm plan, planRanlib plan
            , planReadelf plan
            ]
