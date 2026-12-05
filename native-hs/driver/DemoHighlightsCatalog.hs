-- SPDX-License-Identifier: Apache-2.0
-- | Typed manifest of the seven Demo Highlights applications (WO72).
--
-- Every entry records the exact Hackage dependency closure (read from the
-- real @.cabal@ files in the pinned tarballs), the SHA-256 lock key, the
-- required preprocessors (@hsc2hs@, @alex@, @happy@, @CPP@, @Paths_@),
-- and the C-FFI companion-dylib spec. INV-TEST-002: every driver in this
-- slice is an upstream-library-backed CLI driver, never a relabelled
-- full upstream executable.
module DemoHighlightsCatalog
  ( AppName (..)
  , allApps
  , appLabel
  , AppSource (..)
  , DriverKind (..)
  , Preprocessor (..)
  , AppManifest (..)
  , catalog
  , appManifest
  , bootUnits
  , cabalSrcProvides
  , closureUnits
  , closureTarballs
  , tarballPinned
  , knownPreprocessors
  ) where

import qualified Data.Set as Set

import DemoHighlightsPins (lookupPin)

-- | The seven demo highlight applications.
data AppName
  = AppHscolour
  | AppAlex
  | AppHappy
  | AppShellCheck
  | AppCabalInstall
  | AppGhcup
  | AppPandoc
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Every application in 'AppName' order.
allApps :: [AppName]
allApps = [minBound .. maxBound]

-- | Human label used in reports.
appLabel :: AppName -> String
appLabel AppHscolour = "hscolour"
appLabel AppAlex = "alex"
appLabel AppHappy = "happy"
appLabel AppShellCheck = "ShellCheck"
appLabel AppCabalInstall = "cabal-install"
appLabel AppGhcup = "ghcup"
appLabel AppPandoc = "pandoc"

-- | Where an application's sources come from.
data AppSource
  = HackageTarball
  | CabalSrcRev
  | GhcIntree
  deriving (Eq, Show)

-- | INV-TEST-002 driver classification. This slice ships library-backed
-- drivers; full upstream executables remain future work and are never
-- claimed here.
data DriverKind
  = UpstreamLibraryDriver
  | FullUpstreamExecutable
  deriving (Eq, Show)

-- | Build-time preprocessors an application needs.
data Preprocessor
  = PpHsc2hs
  | PpAlex
  | PpHappy
  | PpCpp
  | PpPaths
  | PpCabalConfigure
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Every preprocessor the catalog knows about.
knownPreprocessors :: [Preprocessor]
knownPreprocessors = [minBound .. maxBound]

-- | One application manifest.
data AppManifest = AppManifest
  { amApp :: AppName
  , amPackage :: String
  , amVersion :: String
  , amTarballs :: [String]
  , amSource :: AppSource
  , amDeps :: [String]
  , amPreprocessors :: [Preprocessor]
  , amCbits :: [String]
  , amEntryPoints :: [String]
  , amDriver :: DriverKind
  , amSlices :: [String]
  , amNote :: String
  } deriving (Show)

-- | GHC 9.14 intree boot libraries (mirrors @bootLibs.units@ in the lock).
bootUnits :: [String]
bootUnits =
  [ "array-0.5.8.0"
  , "bytestring-0.12.2.0"
  , "containers-0.8"
  , "directory-1.3.10.0"
  , "exceptions-0.10.11"
  , "file-io-0.1.5"
  , "filepath-1.5.4.0"
  , "ghc-platform-0.1.0.0"
  , "ghc-toolchain-0.1.0.0"
  , "haddock-library-1.11.0"
  , "mtl-2.3.1"
  , "os-string-2.0.8"
  , "parsec-3.1.18.0"
  , "pretty-1.1.3.6"
  , "process-1.6.29.0"
  , "stm-2.5.3.1"
  , "text-2.1.3"
  , "time-1.15"
  , "transformers-0.6.1.2"
  , "unix-2.8.8.0"
  , "xhtml-3000.2.2.1"
  ]

-- | Units provided by the flake-locked cabal-src checkout (rev
-- @01d053ac@, see @nix/cabal-install-317.nix@; absent from Hackage).
cabalSrcProvides :: [String]
cabalSrcProvides =
  [ "Cabal-syntax-3.17.0.0"
  , "Cabal-3.17.0.1"
  , "cabal-install-solver-3.17.0.0"
  , "cabal-install-3.17.0.0"
  ]

-- | The full manifest table.
catalog :: [AppManifest]
catalog =
  [ AppManifest
      { amApp = AppHscolour
      , amPackage = "hscolour"
      , amVersion = "1.25"
      , amTarballs = ["hscolour-1.25.tar.gz"]
      , amSource = HackageTarball
      , amDeps = ["containers-0.8"]
      , amPreprocessors = [PpCpp]
      , amCbits = []
      , amEntryPoints =
          [ "Language.Haskell.HsColour"
          , "Language.Haskell.HsColour.Classify"
          , "Language.Haskell.HsColour.HTML"
          , "Language.Haskell.HsColour.ANSI"
          , "Language.Haskell.HsColour.LaTeX"
          , "Language.Haskell.HsColour.CSS"
          ]
      , amDriver = UpstreamLibraryDriver
      , amSlices = ["hscolour-html"]
      , amNote = "Library exposes base < 10 + containers only; exe adds CPP -DMAJOR/-DMINOR."
      }
  , AppManifest
      { amApp = AppAlex
      , amPackage = "alex"
      , amVersion = "3.5.4.0"
      , amTarballs = ["alex-3.5.4.0.tar.gz"]
      , amSource = HackageTarball
      , amDeps = ["array-0.5.8.0", "containers-0.8", "directory-1.3.10.0", "process-1.6.29.0"]
      , amPreprocessors = [PpAlex]
      , amCbits = []
      , amEntryPoints = ["AbsSyn", "CharSet", "DFA", "DFAMin", "DFS", "Main"]
      , amDriver = UpstreamLibraryDriver
      , amSlices = ["alex-charset"]
      , amNote = "Exe needs base/array/containers/directory; tests need process + a built alex for .x files."
      }
  , AppManifest
      { amApp = AppHappy
      , amPackage = "happy"
      , amVersion = "2.1.7"
      , amTarballs = ["happy-2.1.7.tar.gz", "happy-lib-2.1.7.tar.gz"]
      , amSource = HackageTarball
      , amDeps = ["array-0.5.8.0", "containers-0.8", "directory-1.3.10.0", "filepath-1.5.4.0", "mtl-2.3.1", "process-1.6.29.0"]
      , amPreprocessors = [PpHappy, PpCpp]
      , amCbits = []
      , amEntryPoints =
          [ "Happy.Frontend"
          , "Happy.Frontend.Parser"
          , "Happy.Backend.LALR"
          , "Happy.Backend.GLR"
          , "Happy.Tabular"
          ]
      , amDriver = UpstreamLibraryDriver
      , amSlices = ["happy-nameset"]
      , amNote = "happy exe pins happy-lib == 2.1.7; Main.lhs needs CPP + MagicHash."
      }
  , AppManifest
      { amApp = AppShellCheck
      , amPackage = "ShellCheck"
      , amVersion = "0.11.0"
      , amTarballs =
          [ "ShellCheck-0.11.0.tar.gz"
          , "aeson-2.2.5.1.tar.gz"
          , "Diff-1.0.2.tar.gz"
          , "fgl-5.8.3.1.tar.gz"
          , "regex-tdfa-1.3.2.7.tar.gz"
          , "QuickCheck-2.16.0.0.tar.gz"
          , "semigroups-0.20.1.tar.gz"
          ]
      , amSource = HackageTarball
      , amDeps =
          [ "aeson-2.2.5.1"
          , "array-0.5.8.0"
          , "bytestring-0.12.2.0"
          , "containers-0.8"
          , "Diff-1.0.2"
          , "fgl-5.8.3.1"
          , "filepath-1.5.4.0"
          , "mtl-2.3.1"
          , "parsec-3.1.18.0"
          , "QuickCheck-2.16.0.0"
          , "regex-tdfa-1.3.2.7"
          , "transformers-0.6.1.2"
          ]
      , amPreprocessors = []
      , amCbits = []
      , amEntryPoints =
          [ "ShellCheck.Parser"
          , "ShellCheck.Analyzer"
          , "ShellCheck.Checker"
          , "ShellCheck.Formatter.JSON"
          , "ShellCheck.Formatter.GCC"
          , "ShellCheck.Formatter.TTY"
          ]
      , amDriver = UpstreamLibraryDriver
      , amSlices = ["shellcheck-ast"]
      , amNote = "Live substrate is the AST token patterns plus the Interface positioned-comment/fix records, the Data shell-builtin tables and the Prelude utilities; the TDFA-backed Regex matcher compiles but stays outside runtime reachability, and JSON/GCC/TTY formatters need aeson + Diff and stay a static audit."
      }
  , AppManifest
      { amApp = AppCabalInstall
      , amPackage = "cabal-install"
      , amVersion = "3.17.0.0"
      , amTarballs =
          [ "hackage-security-0.6.3.1.tar.gz"
          , "tar-0.7.2.0.tar.gz"
          , "zlib-0.7.1.1.tar.gz"
          , "HTTP-4000.4.1.tar.gz"
          , "async-2.2.5.tar.gz"
          , "cryptohash-sha256-0.11.102.1.tar.gz"
          , "base16-bytestring-1.0.2.0.tar.gz"
          , "base64-bytestring-1.2.1.0.tar.gz"
          , "ed25519-0.0.5.0.tar.gz"
          , "lukko-0.1.1.2.tar.gz"
          , "echo-0.1.4.tar.gz"
          , "edit-distance-0.2.2.1.tar.gz"
          , "resolv-0.2.0.2.tar.gz"
          , "network-uri-2.6.4.2.tar.gz"
          , "directory-ospath-streaming-0.2.2.tar.gz"
          , "Cabal-syntax-3.8.1.0.tar.gz"
          , "Cabal-3.8.1.0.tar.gz"
          , "cabal-install-solver-3.8.1.0.tar.gz"
          ]
      , amSource = CabalSrcRev
      , amDeps =
          [ "Cabal-syntax-3.17.0.0"
          , "Cabal-3.17.0.1"
          , "cabal-install-solver-3.17.0.0"
          , "cabal-install-3.17.0.0"
          , "Cabal-syntax-3.8.1.0"
          , "directory-ospath-streaming-0.2.2"
          , "tar-0.7.2.0"
          , "zlib-0.7.1.1"
          , "network-uri-2.6.4.2"
          , "edit-distance-0.2.2.1"
          , "async-2.2.5"
          ]
      , amPreprocessors = [PpHsc2hs, PpCabalConfigure, PpPaths]
      , amCbits = ["zlib-0.7.1.1/cbits-extra/hs-zlib.c", "ed25519-0.0.5.0/src/cbits/ref10"]
      , amEntryPoints =
          [ "Distribution.Version"
          , "Distribution.Types.VersionRange"
          , "Distribution.Client.Version"
          , "Distribution.Solver.Types.PackageConstraint"
          ]
      , amDriver = UpstreamLibraryDriver
      , amSlices = ["cabal-version"]
      , amNote = "Core units ship via cabal-src rev 01d053ac; tar pack needs directory-ospath-streaming on -i; Cabal-syntax-3.17.0.0 (cabal-src) is the live differential substrate."
      }
  , AppManifest
      { amApp = AppGhcup
      , amPackage = "ghcup"
      , amVersion = "0.2.6.2"
      , amTarballs =
          [ "ghcup-0.2.6.2.tar.gz"
          , "tar-0.7.2.0.tar.gz"
          , "zlib-0.7.1.1.tar.gz"
          , "directory-ospath-streaming-0.2.2.tar.gz"
          , "atomic-counter-0.1.2.3.tar.gz"
          ]
      , amSource = HackageTarball
      , amDeps =
          [ "tar-0.7.2.0"
          , "zlib-0.7.1.1"
          , "directory-ospath-streaming-0.2.2"
          , "atomic-counter-0.1.2.3"
          , "directory-1.3.10.0"
          , "filepath-1.5.4.0"
          , "process-1.6.29.0"
          , "unix-2.8.8.0"
          , "time-1.15"
          , "ghc-platform-0.1.0.0"
          , "ghc-toolchain-0.1.0.0"
          ]
      , amPreprocessors = [PpHsc2hs, PpCpp, PpPaths]
      , amCbits = ["ghcup-0.2.6.2/cbits/dirutils.c", "zlib-0.7.1.1/cbits-extra/hs-zlib.c"]
      , amEntryPoints = ["GHCup.OptParse.List", "GHCup.OptParse.Install", "GHCup.OptParse.Rm"]
      , amDriver = UpstreamLibraryDriver
      , amSlices = ["tar-roundtrip"]
      , amNote = "cbits/dirutils.c ships in-tree; full TUI/optparse fringe stays a static audit."
      }
  , AppManifest
      { amApp = AppPandoc
      , amPackage = "pandoc"
      , amVersion = "3.7.0.2"
      , amTarballs =
          [ "pandoc-3.7.0.2.tar.gz"
          , "pandoc-types-1.23.1.2.tar.gz"
          , "commonmark-0.2.6.1.tar.gz"
          , "commonmark-extensions-0.2.8.tar.gz"
          , "commonmark-pandoc-0.2.3.tar.gz"
          , "doctemplates-0.11.1.tar.gz"
          , "doclayout-0.5.0.3.tar.gz"
          , "texmath-0.12.10.3.tar.gz"
          , "skylighting-0.14.7.tar.gz"
          , "skylighting-core-0.14.7.tar.gz"
          , "citeproc-0.9.0.1.tar.gz"
          , "jira-wiki-markup-1.5.1.tar.gz"
          , "ipynb-0.2.tar.gz"
          , "gridtables-0.1.1.1.tar.gz"
          , "typst-0.8.1.tar.gz"
          , "emojis-0.1.6.tar.gz"
          , "syb-0.7.4.tar.gz"
          , "aeson-2.2.5.1.tar.gz"
          , "QuickCheck-2.16.0.0.tar.gz"
          ]
      , amSource = HackageTarball
      , amDeps =
          [ "pandoc-types-1.23.1.2"
          , "commonmark-0.2.6.1"
          , "commonmark-extensions-0.2.8"
          , "commonmark-pandoc-0.2.3"
          , "doctemplates-0.11.1"
          , "doclayout-0.5.0.3"
          , "texmath-0.12.10.3"
          , "haddock-library-1.11.0"
          , "parsec-3.1.18.0"
          , "pretty-1.1.3.6"
          , "xhtml-3000.2.2.1"
          ]
      , amPreprocessors = [PpHsc2hs]
      , amCbits = []
      , amEntryPoints =
          [ "Text.Pandoc.Definition"
          , "Text.Pandoc.Readers.CommonMark"
          , "Text.Pandoc.Writers.HTML5"
          , "Text.Pandoc.Writers.LaTeX"
          ]
      , amDriver = UpstreamLibraryDriver
      , amSlices = ["pretty-doc", "parsec-arith", "xhtml-page", "haddock-doc"]
      , amNote = "Reader/writer versions honour pandoc.cabal bounds; heavy native deps stay a static audit."
      }
  ]

-- | Look up one application manifest.
appManifest :: AppName -> AppManifest
appManifest a = go catalog
  where
    -- B3: single-pass short-circuit recursion instead of 'filter'
    -- (which traverses the whole catalog and retains a filtered copy
    -- before the single-match case split).
    -- See Note [B3 Native Driver Remaining Perf].
    go [] = error "DemoHighlightsCatalog.appManifest: catalog must hold every app once"
    go (m : ms)
      | amApp m == a = case filter (\n -> amApp n == a) ms of
          [] -> m
          _ -> error "DemoHighlightsCatalog.appManifest: catalog must hold every app once"
      | otherwise = go ms

-- | Every unit id in every closure, sorted and deduplicated.
--
-- B3: one strict set insertion per dep instead of quadratic 'nub'
-- over the concatenated list. See Note [B3 Native Driver Remaining Perf].
closureUnits :: [String]
closureUnits = Set.toAscList (Set.fromList (concatMap amDeps catalog))

-- | Every tarball file key in every manifest, sorted and deduplicated.
--
-- B3: one strict set insertion per key instead of quadratic 'nub'
-- over the concatenated list. See Note [B3 Native Driver Remaining Perf].
closureTarballs :: [String]
closureTarballs = Set.toAscList (Set.fromList (concatMap amTarballs catalog))

-- | Check that a tarball file key carries a lock pin.
tarballPinned :: String -> Bool
tarballPinned f = case lookupPin f of
  Just _ -> True
  Nothing -> False
