-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic package and test-suite classification into explicit
-- profiles. Every package and every @test-suite@ stanza gets exactly one
-- profile; nothing is ever silently skipped.
--
-- Note [B3 Stackage Driver Perf]
--   O(N^2) list membership ('elem' over growing dependency and
--   extension inventories) is replaced by strict 'Set' probes built
--   once per classification, and per-stanza lowering ('map toLower')
--   is computed in a single pass per stanza. Extension and
--   dependency buckets use 'Set.member' (O(log N)); output strings
--   are assembled with difference lists. No new flags, no
--   benchmark-specific paths, byte-identical labels and reasons.
module StackageClassifier
  ( Profile (..)
  , profileLabel
  , TestSuiteType (..)
  , TestSuiteOrigin (..)
  , classifyPackage
  , classifyTestSuite
  , testSuiteType
  , isOsExcludedName
  , ghcInternalSet
  , systemLibSet
  , ffiExtSet
  , nubOrd
  ) where

import Data.Char (toLower)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import qualified Data.Set as Set
import StackageCabalParser (RawStanza (..), stanzaDepNames, stanzaFieldList)

data Profile
  = ProfilePure
  | ProfilePureTH
  | ProfileCFfi
  | ProfilePosixUnix
  | ProfileSystemCLib
  | ProfileGhcInternal
  | ProfileOsExcluded String
  deriving (Eq, Show)

profileLabel :: Profile -> String
profileLabel ProfilePure = "pure"
profileLabel ProfilePureTH = "pure-th"
profileLabel ProfileCFfi = "c-ffi"
profileLabel ProfilePosixUnix = "posix-unix"
profileLabel ProfileSystemCLib = "system-c-lib"
profileLabel ProfileGhcInternal = "ghc-internal"
profileLabel (ProfileOsExcluded why) = "os-excluded:" ++ why

data TestSuiteType
  = TExitcodeStdio
  | TDetailed
  | TUnknownType String
  deriving (Eq, Show)

data TestSuiteOrigin
  = OriginUpstream
  | OriginDriver
  deriving (Eq, Show)

-- | Order-preserving deduplication in O(N log N) via a 'Set' probe
-- (see Note [B3 Stackage Driver Perf]).
nubOrd :: Ord a => [a] -> [a]
nubOrd = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Packages that only make sense on a foreign OS for our target profile.
isOsExcludedName :: String -> Maybe String
isOsExcludedName n
  | map toLower n == "win32" = Just "Win32-only package"
  | otherwise = Nothing

testSuiteType :: RawStanza -> TestSuiteType
testSuiteType rs = case map (map toLower) (stanzaTypeVals rs) of
  (t : _) | "exitcode-stdio" `isPrefixOf` t -> TExitcodeStdio
  (t : _) | "detailed" `isPrefixOf` t -> TDetailed
  (t : _) -> TUnknownType t
  [] -> TUnknownType "missing"
  where
    stanzaTypeVals r = stanzaFieldList r "type"

-- | Classify a test-suite stanza (type only; origin decided by the builder).
classifyTestSuite :: RawStanza -> TestSuiteType
classifyTestSuite = testSuiteType

ghcInternalDeps :: [String]
ghcInternalDeps =
  ["ghc", "ghc-boot", "ghc-boot-th", "ghci", "ghc-heap", "ghc-compact"
  , "ghc-experimental", "ghc-internal", "haddock-api", "hpc"
  ]

systemLibDeps :: [String]
systemLibDeps = ["unix", "posix"]

-- | Strict probe sets (see Note [B3 Stackage Driver Perf]): built once,
-- queried per dependency in O(log N) instead of linear 'elem' scans.
ghcInternalSet :: Set.Set String
ghcInternalSet = Set.fromList ghcInternalDeps

systemLibSet :: Set.Set String
systemLibSet = Set.fromList systemLibDeps

ffiExtSet :: Set.Set String
ffiExtSet =
  Set.fromList ["foreignfunctioninterface", "capiffi", "unliftedffitypes", "interruptibleffi"]

thExtSet :: Set.Set String
thExtSet = Set.fromList ["templatehaskell", "quasiquotes"]

-- | Classify a whole package from its evaluated stanzas. Returns the profile
-- plus human-readable reasons (used in reports and blocker attribution).
classifyPackage :: String -> [RawStanza] -> (Profile, [String])
classifyPackage pkgName stanzas
  | Just why <- isOsExcludedName pkgName = (ProfileOsExcluded why, [why])
  | any hasWin32Only loweredPerStanza =
      (ProfileOsExcluded "Win32-only conditional content", ["os(windows)-gated"])
  | not (null sysLibs) =
      (ProfileSystemCLib, map ("extra-library: " ++) sysLibs ++ map ("c-source: " ++) cSrcs ++ pkgDeps')
  | not (null posixDeps) =
      (ProfilePosixUnix, map ("depends: " ++) posixDeps)
  | any (`Set.member` ffiExtSet) (concat loweredExts) || anyCStub =
      (ProfileCFfi, cStubReasons)
  | any hasGhcInternal loweredDeps =
      (ProfileGhcInternal, ["depends on GHC internals"])
  | any hasTH loweredExtsDeps =
      (ProfilePureTH, ["uses TemplateHaskell/QuasiQuotes"])
  | otherwise = (ProfilePure, ["pure Haskell"])
  where
    -- Single-pass lowering: each stanza's dependencies and extensions are
    -- lowered once and shared by every predicate below.
    loweredDeps :: [[String]]
    loweredDeps = [map (map toLower) (stanzaDepNames s) | s <- stanzas]
    loweredPerStanza :: [[String]]
    loweredPerStanza = loweredDeps
    loweredExts :: [[String]]
    loweredExts = [exts s | s <- stanzas]
    loweredExtsDeps :: [([String], [String])]
    loweredExtsDeps = zip loweredExts loweredDeps
    allDeps = concatMap stanzaDepNames stanzas
    allDepsLower = map (map toLower) allDeps
    pkgDeps' = ["depends: " ++ d | d <- allDeps, Set.member (map toLower d) ghcInternalSet]
    sysLibs =
      concatMap (`stanzaFieldList` "extra-libraries") stanzas
        ++ concatMap (`stanzaFieldList` "pkgconfig-depends") stanzas
    cSrcs = concatMap (`stanzaFieldList` "c-sources") stanzas
    posixDeps = [d | d <- allDepsLower, Set.member d systemLibSet]
    -- Beyond the extension fields, @ghc-options: -XFoo@ tokens count: the
    -- builder compiles with them (via @sanitizedGhcOptions@), so a stanza
    -- enabling @TemplateHaskell@ that way is @pure-th@, never @pure@.
    exts rs =
      map (map toLower)
        (stanzaFieldList rs "default-extensions" ++ stanzaFieldList rs "other-extensions"
          ++ stanzaFieldList rs "extensions" ++ ghcOptionExts rs)
    hasTH (es, ds) =
      any (`Set.member` thExtSet) es
        || "template-haskell" `elem` ds
    -- Hoisted single-pass file/tool scan shared by every stanza
    -- (see Note [B3 Stackage Driver Perf]). Any @c-sources@ entry
    -- counts, matching the old per-stanza non-emptiness check.
    anyCStub =
      not (null cSrcs)
        || any (".hsc" `isSuffixOf`) (concatMap (`stanzaFieldList` "other-modules") stanzas
        ++ concatMap (`stanzaFieldList` "exposed-modules") stanzas)
        || any (".hsc" `isSuffixOf`) cSrcs
        || any (isInfixOf "hsc2hs") (concatMap (`stanzaFieldList` "build-tools") stanzas
            ++ concatMap (`stanzaFieldList` "build-tool-depends") stanzas)
    cStubReasons =
      ["ForeignFunctionInterface/CApiFFI/c-sources/.hsc present"]
    hasGhcInternal ds =
      any (`Set.member` ghcInternalSet) ds
    hasWin32Only ds =
      any (isInfixOf "win32") ds
    -- | @-X@ extensions enabled via @ghc-options:@ (joined @-XFoo@ spelling
    -- only). A lone @-X@ carries no extension, and @-XNoFoo@ disables @Foo@
    -- so it never matches @foo@.
    ghcOptionExts rs =
      [ drop 2 w
      | line <- stanzaFieldList rs "ghc-options"
      , w <- words line
      , "-X" `isPrefixOf` w
      , length w > 2
      ]
