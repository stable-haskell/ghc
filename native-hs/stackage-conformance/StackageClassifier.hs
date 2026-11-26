-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic package and test-suite classification into explicit
-- profiles. Every package and every @test-suite@ stanza gets exactly one
-- profile; nothing is ever silently skipped.
module StackageClassifier
  ( Profile (..)
  , profileLabel
  , TestSuiteType (..)
  , TestSuiteOrigin (..)
  , classifyPackage
  , classifyTestSuite
  , testSuiteType
  , isOsExcludedName
  ) where

import Data.Char (toLower)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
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

-- | Packages that only make sense on a foreign OS for our target profile.
isOsExcludedName :: String -> Maybe String
isOsExcludedName n
  | map toLower n == "win32" = Just "Win32-only package"
  | otherwise = Nothing

testSuiteType :: RawStanza -> TestSuiteType
testSuiteType rs = case map (map toLower) (stanzaTypeVals rs) of
  (t:_) | "exitcode-stdio" `isPrefixOf'` t -> TExitcodeStdio
  (t:_) | "detailed" `isPrefixOf'` t -> TDetailed
  (t:_) -> TUnknownType t
  [] -> TUnknownType "missing"
  where
    stanzaTypeVals r = stanzaFieldList r "type"
    isPrefixOf' p s = take (length p) s == p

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

-- | Classify a whole package from its evaluated stanzas. Returns the profile
-- plus human-readable reasons (used in reports and blocker attribution).
classifyPackage :: String -> [RawStanza] -> (Profile, [String])
classifyPackage pkgName stanzas
  | Just why <- isOsExcludedName pkgName = (ProfileOsExcluded why, [why])
  | any hasWin32Only stanzas =
      (ProfileOsExcluded "Win32-only conditional content", ["os(windows)-gated"])
  | not (null sysLibs) =
      (ProfileSystemCLib, map ("extra-library: " ++) sysLibs ++ map ("c-source: " ++) cSrcs ++ pkgDeps')
  | not (null posixDeps) =
      (ProfilePosixUnix, map ("depends: " ++) posixDeps)
  | any hasCStub stanzas =
      (ProfileCFfi, cStubReasons)
  | any hasGhcInternal stanzas =
      (ProfileGhcInternal, ["depends on GHC internals"])
  | any hasTH stanzas =
      (ProfilePureTH, ["uses TemplateHaskell/QuasiQuotes"])
  | otherwise = (ProfilePure, ["pure Haskell"])
  where
    allDeps = concatMap stanzaDepNames stanzas
    pkgDeps' = ["depends: " ++ d | d <- allDeps, d `elem` ghcInternalDeps]
    sysLibs =
      concatMap (`stanzaFieldList` "extra-libraries") stanzas
        ++ concatMap (`stanzaFieldList` "pkgconfig-depends") stanzas
    cSrcs = concatMap (`stanzaFieldList` "c-sources") stanzas
    posixDeps = filter (`elem` systemLibDeps) allDeps
    -- Beyond the extension fields, @ghc-options: -XFoo@ tokens count: the
    -- builder compiles with them (via @sanitizedGhcOptions@), so a stanza
    -- enabling @TemplateHaskell@ that way is @pure-th@, never @pure@.
    exts rs =
      map (map toLower)
        (stanzaFieldList rs "default-extensions" ++ stanzaFieldList rs "other-extensions"
          ++ stanzaFieldList rs "extensions" ++ ghcOptionExts rs)
    hasTH rs =
      any (`elem` ["templatehaskell", "quasiquotes"]) (exts rs)
        || "template-haskell" `elem` map (map toLower) (stanzaDepNames rs)
    ffiExts = ["foreignfunctioninterface", "capiffi", "unliftedffitypes", "interruptibleffi"]
    hasCStub rs =
      any (`elem` ffiExts) (exts rs)
        || not (null (stanzaFieldList rs "c-sources"))
        || any (".hsc" `isSuffixOf`)
             (stanzaFieldList rs "other-modules" ++ stanzaFieldList rs "exposed-modules")
        || any (".hsc" `isSuffixOf`) (stanzaFieldList rs "c-sources")
        || any (isInfixOf "hsc2hs")
             (map (map toLower)
                (stanzaFieldList rs "build-tools" ++ stanzaFieldList rs "build-tool-depends"))
    cStubReasons =
      ["ForeignFunctionInterface/CApiFFI/c-sources/.hsc present"]
    hasGhcInternal rs =
      any (`elem` ghcInternalDeps) (map (map toLower) (stanzaDepNames rs))
    hasWin32Only rs =
      any (isInfixOf "win32") (map (map toLower) (stanzaDepNames rs))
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
