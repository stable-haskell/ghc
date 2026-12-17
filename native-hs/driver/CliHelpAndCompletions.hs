-- SPDX-License-Identifier: Apache-2.0
-- | Shared declarative CLI help and shell-completion table for the
-- @jvm-unknown-java25-ghc@ driver ('PureCompilerMain') and the unified
-- multi-target driver ('UnifiedMstgDriverMain').
--
-- One vocabulary backs both binaries: the structured default @--help@
-- text (task-oriented sections), topic drill-down (@--help TOPIC@ and
-- @--help=all@), Levenshtein @"did you mean ...?"@ hints on unknown
-- flags, and first-class @bash@/@zsh@/@fish@ completion scripts plus
-- fast dynamic completion callbacks (@--complete-word@ and
-- @--complete-context@).
--
-- The module is pure Haskell (@base@ only) with no I/O except
-- 'resolveUseColor', so both drivers and the check executable share it
-- with zero Python (INV-COMP-006). Flag acceptance itself stays in
-- each driver's parser; this module only describes, suggests, and
-- completes.
module CliHelpAndCompletions
  ( DriverKind (..)
  , CompletionRequest (..)
  , helpEscape
  , parseHelpEscape
  , separateHelpTopic
  , renderDefaultHelp
  , renderTopicHelp
  , renderCompletion
  , bashCompletionScript
  , zshCompletionScript
  , fishCompletionScript
  , completeWord
  , completeContext
  , suggestUnknownFlag
  , levenshtein
  , helpTopicNames
  , allKnownSpellings
  , knownExtensionNames
  , knownWarningNames
  , knownInputExtensions
  , completionEscape
  , parseCompletionEscape
  , classifyCompletion
  , completionError
  , resolveUseColor
  ) where

import Data.Char (isAlphaNum, toLower)
import Data.List (intercalate, isInfixOf, isPrefixOf, sortBy)

import Data.Ord (comparing)
import qualified Data.Set as Set
import System.Environment (lookupEnv)
import System.IO (hIsTerminalDevice, stdout)

-- | Which driver renders the text. The shared sections stay identical;
-- each kind appends its own flags (JVM daemon\/Cabal surface versus
-- unified @--info@\/@--ghc-settings@\/FFI capabilities).
data DriverKind = DriverJvm | DriverUnified
  deriving (Eq, Show)

-- | A dynamic completion or script request decoded from @argv@.
data CompletionRequest
  = CompletionsFor String
  -- ^ @--completions SHELL@: print the script for @bash@, @zsh@ or @fish@.
  | BashScript
  -- ^ @--bash-completion-script@ alias.
  | ZshScript
  -- ^ @--zsh-completion-script@ alias.
  | FishScript
  -- ^ @--fish-completion-script@ alias.
  | CompleteWord String
  -- ^ @--complete-word [PREFIX]@: one candidate per line.
  | CompleteContext [String] String
  -- ^ @--complete-context WORD... -- PREFIX@: prior words plus prefix.
  deriving (Eq, Show, Read)

-- Note [B3 Driver Sub-B3 Help Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The remaining input-size-dependent loops in this module are linearized
-- without changing a single emitted byte, refusal, or suggestion:
--
-- * 'helpEscape' rejects @:@ and newline bytes in one left-to-right
--   pass instead of two nested 'filter' traversals.
-- * 'separateHelpTopic' probes one 'Set' of topic names
--   ('helpTopicSet') instead of a per-query 'elem' scan over the
--   whole topic list.
-- * The per-kind full-listing tables ('searchSectionsJvm' and
--   'searchSectionsUnified') are built once as top-level constants
--   instead of rebuilt by 'concatMap' on every topic\/entry\/pattern
--   query; 'matchSections' additionally hoists the lowered topic probe
--   out of its per-section predicate.
-- * 'renderTopicHelp' reuses the shared 'extensionSpellings' and
--   'warnSpellingsShared' pools instead of rebuilding the same
--   spellings on every topic query.
-- * 'trimTopic' strips both ends with two one-sided passes and no
--   'reverse' allocation; 'completeExtensionPath' locates the last dot
--   with one left-to-right index scan and no 'reverse' copies.
-- * The Levenshtein row walk stays an explicit strict recursion;
--   'trimTopic' reuses the same strict-recursion shape instead of
--   growing a new dependency.
-- * 'suggestUnknownFlag' and 'suggestTopic' intentionally stay
--   per-query sorts: they run only on the unknown-flag\/unknown-topic
--   refusal paths, never on a successful render or completion.
--
-- No flag, no toggle, no benchmark-name rule: every rule is keyed on
-- list\/set shapes and literal spellings only.

-- | Encode a help escape for the legacy @Either String@ parsers:
-- @"__help__"@ for the bare form, @"__help:TOPIC"@ for drill-down.
-- See Note [B3 Driver Sub-B3 Help Perf].
helpEscape :: Maybe String -> String
helpEscape Nothing = "__help__"
helpEscape (Just topic) = "__help:" ++ stripTopic topic
  where
    -- Single left-to-right pass rejecting both bytes; byte-identical to
    -- the old nested 'filter' pair. See Note [B3 Driver Sub-B3 Help Perf].
    stripTopic [] = []
    stripTopic (c : cs)
      | c == '\n' || c == ':' = stripTopic cs
      | otherwise = c : stripTopic cs

-- | Decode a help escape. 'Nothing' means the string is not a help
-- escape; @Just Nothing@ is the bare form.
parseHelpEscape :: String -> Maybe (Maybe String)
parseHelpEscape "__help__" = Just Nothing
parseHelpEscape s
  | "__help:" `isPrefixOf` s = Just (Just (drop (length "__help:") s))
  | otherwise = Nothing

-- | The @--help TOPIC@ separate-argument rule: the word after @--help@
-- (or @-help@\/@-h@\/@-?@) is a topic query only when it is explicit
-- (@--help=TOPIC@ is always a query), names a known topic, starts with
-- @-@ (a flag query such as @-ddump@), is @all@, or names a known
-- extension\/warning. Anything else (for example a source file) keeps
-- the legacy behaviour: the extra argument is ignored and the default
-- help renders.
separateHelpTopic :: [String] -> Maybe String
separateHelpTopic [] = Nothing
separateHelpTopic (next : _)
  | map toLower next == "all" = Just "all"
  | "-" `isPrefixOf` next = Just next
  | map toLower next `Set.member` helpTopicSet = Just next
  | isKnownExtensionQuery next = Just next
  | isKnownWarningQuery next = Just next
  | otherwise = Nothing

-- ------------------------------------------------------------ entries

-- | One documented flag: atomic match spellings, display syntax, a
-- one-line description, and an optional default\/negation note.
data FlagEntry = FlagEntry
  { feNames :: [String]
  , feSyntax :: String
  , feDesc :: String
  , feNote :: Maybe String
  } deriving (Eq, Show)

-- | One help section: title, topic aliases, and its flags.
data HelpSection = HelpSection
  { hsTitle :: String
  , hsAliases :: [String]
  , hsFlags :: [FlagEntry]
  } deriving (Eq, Show)

-- | All topic names accepted by @--help TOPIC@ (lowercase).
helpTopicNames :: [String]
helpTopicNames =
  [ "quickstart", "examples", "start"
  , "modes", "pipeline", "phases"
  , "optimization", "optimisation", "opt"
  , "extensions", "extension"
  , "warnings", "warning"
  , "target", "jvm", "host-vm", "ffi"
  , "packages", "package", "paths", "path", "cabal"
  , "daemon", "cas"
  , "dumps", "dump", "diagnostics", "diagnostic", "ir", "ddump"
  , "completions", "completion", "shell"
  , "all"
  ]

-- | Topic names as a set for the single-membership probe in
-- 'separateHelpTopic'. See Note [B3 Driver Sub-B3 Help Perf].
helpTopicSet :: Set.Set String
helpTopicSet = Set.fromList helpTopicNames

-- | Curated pinned-GHC 9.14 language extensions. These are enabled
-- with @{-# LANGUAGE <Extension> #-}@ pragmas in source; the drivers
-- take no @-X@ flags themselves, but the table backs @--help
-- extensions@, typo hints (@-XOverloadedString@), and @-X@
-- completion.
knownExtensionNames :: [String]
knownExtensionNames =
  [ "AllowAmbiguousTypes"
  , "BangPatterns"
  , "BinaryLiterals"
  , "BlockArguments"
  , "ConstrainedClassMethods"
  , "DataKinds"
  , "DefaultSignatures"
  , "DeriveAnyClass"
  , "DeriveFoldable"
  , "DeriveFunctor"
  , "DeriveGeneric"
  , "DeriveTraversable"
  , "DerivingStrategies"
  , "DerivingVia"
  , "DisambiguateRecordFields"
  , "DuplicateRecordFields"
  , "EmptyCase"
  , "ExistentialQuantification"
  , "ExplicitForAll"
  , "FlexibleContexts"
  , "FlexibleInstances"
  , "ForeignFunctionInterface"
  , "FunctionalDependencies"
  , "GADTs"
  , "GADTSyntax"
  , "GeneralizedNewtypeDeriving"
  , "HexFloatLiterals"
  , "ImplicitParams"
  , "ImportQualifiedPost"
  , "InstanceSigs"
  , "KindSignatures"
  , "LambdaCase"
  , "LinearTypes"
  , "MagicHash"
  , "MonadComprehensions"
  , "MultiParamTypeClasses"
  , "MultiWayIf"
  , "NamedFieldPuns"
  , "NamedWildCards"
  , "NegativeLiterals"
  , "NoImplicitPrelude"
  , "NoMonomorphismRestriction"
  , "NumericUnderscores"
  , "OverloadedLabels"
  , "OverloadedRecordDot"
  , "OverloadedStrings"
  , "ParallelListComp"
  , "PartialTypeSignatures"
  , "PatternGuards"
  , "PatternSynonyms"
  , "PolyKinds"
  , "PostfixOperators"
  , "QuasiQuotes"
  , "QuantifiedConstraints"
  , "RankNTypes"
  , "RebindableSyntax"
  , "RecordWildCards"
  , "RelaxedPolyRec"
  , "ScopedTypeVariables"
  , "StandaloneDeriving"
  , "StandaloneKindSignatures"
  , "StaticPointers"
  , "Strict"
  , "StrictData"
  , "TemplateHaskell"
  , "TemplateHaskellQuotes"
  , "TransformListComp"
  , "TupleSections"
  , "TypeApplications"
  , "TypeFamilies"
  , "TypeFamilyDependencies"
  , "TypeOperators"
  , "UnboxedSums"
  , "UnboxedTuples"
  , "UndecidableInstances"
  , "ViewPatterns"
  ]

-- | Curated pinned-GHC 9.14 warnings, without the @-W@ prefix.
knownWarningNames :: [String]
knownWarningNames =
  [ "all"
  , "compat"
  , "deferred-out-of-scope-variables"
  , "deferred-type-errors"
  , "deprecated-flags"
  , "dodgy-foreign-imports"
  , "empty-enumerations"
  , "identities"
  , "implicit-prelude"
  , "incomplete-patterns"
  , "incomplete-record-updates"
  , "incomplete-uni-patterns"
  , "missing-export-lists"
  , "missing-home-modules"
  , "missing-import-lists"
  , "missing-methods"
  , "missing-signatures"
  , "monomorphism-restriction"
  , "name-shadowing"
  , "orphans"
  , "overflowed-literals"
  , "overlapping-patterns"
  , "partial-fields"
  , "tabs"
  , "type-defaults"
  , "typed-holes"
  , "unrecognised-pragmas"
  , "unrecognised-warning-flags"
  , "unticked-promoted-constructors"
  , "unused-binds"
  , "unused-do-bind"
  , "unused-imports"
  , "unused-matches"
  , "unused-pattern-binds"
  , "unused-top-binds"
  , "warnings-deprecations"
  , "wrong-do-bind"
  ]

-- | Input file extensions accepted as positional inputs.
knownInputExtensions :: [String]
knownInputExtensions =
  [ ".hs", ".lhs", ".c", ".h", ".s"
  , ".jstg", ".jstg.json", ".mstg", ".bmstg"
  , ".class", ".jar", ".java", ".cabal"
  ]

-- ------------------------------------------------------------ sections

-- | Examples section (entries carry no match names).
exampleSection :: DriverKind -> String -> HelpSection
exampleSection kind prog = HelpSection
  { hsTitle = "Quick-Start Examples"
  , hsAliases = ["quickstart", "examples", "start"]
  , hsFlags =
      [ FlagEntry [] (prog ++ " Main.hs -o hello.jar")
        "Compile and link one Haskell module to an executable JAR." Nothing
      , FlagEntry [] (prog ++ " -c ModA.hs ModB.hs --mstg-out out")
        "Stop after per-module objects; also write canonical .mstg files." Nothing
      , FlagEntry [] (prog ++ " -E Main.hs > Main.hspp")
        "Preprocess only (byte-passthrough to stdout)." Nothing
      , FlagEntry [] (prog ++ " --help warnings")
        "Drill down: --help <category|pattern|flag>; --help=all lists everything." Nothing
      , FlagEntry [] (prog ++ " --completions bash >> ~/.bash_completion")
        "Install first-class shell completion (bash|zsh|fish)." Nothing
      ]
      ++ daemonExample kind prog
  }
  where
    daemonExample DriverJvm p =
      [ FlagEntry [] (p ++ " --daemon-status")
        "Ask the persistent compiler daemon for its status." Nothing
      ]
    daemonExample DriverUnified p =
      [ FlagEntry [] (p ++ " --daemon --socket /tmp/ghc.sock Main.hs -o a.out")
        "Compile through a target-isolated persistent daemon." Nothing
      ]

-- | Modes and pipeline phases section.
modesSection :: DriverKind -> HelpSection
modesSection kind = HelpSection
  { hsTitle = "Modes & Pipeline Phases"
  , hsAliases = ["modes", "pipeline", "phases"]
  , hsFlags =
      [ FlagEntry ["-E"] "-E"
        "Stop after preprocessing; preprocessed source goes to stdout." Nothing
      , FlagEntry ["-c"] "-c"
        "Stop after per-module objects; no link step." Nothing
      , FlagEntry ["-o FILE", "-o"] "-o FILE"
        "Link the bound target object to FILE." (Just "default: Main.jar / a.out")
      , FlagEntry ["--mstg-out DIR", "--mstg-out"] "--mstg-out DIR"
        "Write per-module canonical .mstg files; links too unless -c." Nothing
      , FlagEntry ["--opt-mstg[=PASSES]", "--opt-mstg"] "--opt-mstg[=PASSES]"
        "Select MstgOpt passes (default: full pipeline)." (Just "default: full pipeline")
      , FlagEntry ["-x LANG", "-x"] "-x LANG"
        ("Force the input language for following positionals (" ++ xLangs kind ++ ").")
        (Just "default: suffix dispatch (none)")
      , FlagEntry ["--help", "-help", "-h", "-?", "--help=TOPIC"]
        "--help [CATEGORY|PATTERN|FLAG]"
        "This text; optional drill-down topic (--help=all lists everything)."
        Nothing
      , FlagEntry ["--version"] "--version"
        "Print the compiler version line." Nothing
      ]
      ++ modeExtras kind
  }
  where
    modeExtras DriverJvm =
      [ FlagEntry ["--jstg-out DIR", "--jstg-out"] "--jstg-out DIR"
        "Backwards-compatible spelling of --mstg-out." Nothing
      , FlagEntry ["--bmstg-out DIR", "--bmstg-out"] "--bmstg-out DIR"
        "Write binary .bmstg objects beside the link." Nothing
      , FlagEntry ["--pure-jvm-backend", "pure-jvm-backend"] "--pure-jvm-backend"
        "Link through the pure-JVM backend without the repository chain." Nothing
      , FlagEntry ["--print-cabal-jvm-sources"] "--print-cabal-jvm-sources FILE"
        "Print the jvm-sources entries of FILE.cabal; needs no inputs." Nothing
      ]
    modeExtras DriverUnified =
      [ FlagEntry ["--info"] "--info"
        "Print the target info association list." Nothing
      , FlagEntry ["--print-libdir"] "--print-libdir"
        "Print the per-target library directory." Nothing
      , FlagEntry ["--ghc-settings FILE", "--ghc-settings"] "--ghc-settings FILE"
        "Read the bindist topdir from FILE." Nothing
      , FlagEntry ["--jstg-out DIR", "--jstg-out"] "--jstg-out DIR"
        "Backwards-compatible spelling of --mstg-out." Nothing
      , FlagEntry ["--rts-abi=ABI", "--rts-abi"] "--rts-abi=bridge|production"
        "JVM runtime ABI: bridge embeds the toy runtime, production targets ghcjvm.rts.*."
        (Just "default: bridge")
      , FlagEntry ["--pure-th=MODE", "--pure-th"] "--pure-th=expand|check-hermetic"
        "In-process PureTH splice mode (zero iserv): expand one unit or run the impurity gate."
        Nothing
      , FlagEntry ["--pure-th-target TRIPLE", "--pure-th-target"] "--pure-th-target TRIPLE"
        "Stamp expanded splices with a compiler triple." (Just "default: jvm target")
      , FlagEntry ["--pure-th-cas-dir DIR", "--pure-th-cas-dir"] "--pure-th-cas-dir DIR"
        "Persist content-addressed splice results under DIR." Nothing
      , FlagEntry ["--entry NAME", "--entry"] "--entry NAME"
        "Entry binder for the linked image." (Just "default: main")
      , FlagEntry ["-C", "-S"] "-C | -S"
        "Refused on every target: no C or assembly product in this slice." Nothing
      , FlagEntry ["-prof"] "-prof"
        "Refused: profiling lives in the separate <triple>-prof-ghc bindist." Nothing
      ]

-- | @-x@ language vocabulary per driver.
xLangs :: DriverKind -> String
xLangs DriverJvm = "hs|lhs|c|jstg|mstg|bmstg|j|class|jar|java|cabal|none"
xLangs DriverUnified = "hs|lhs|c|jstg|mstg|bmstg|class|jar|java"

-- | Optimization section.
optSection :: DriverKind -> HelpSection
optSection kind = HelpSection
  { hsTitle = "Optimization"
  , hsAliases = ["optimization", "optimisation", "opt"]
  , hsFlags =
      [ FlagEntry ["-O0", "-O1", "-O2"] "-O0 | -O1 | -O2"
        "Frontend optimization level." (Just "default: -O1")
      ]
      ++ optExtras kind
  }
  where
    optExtras DriverJvm =
      [ FlagEntry ["--frontend-cotune"] "--frontend-cotune"
        "Force selective frontend co-tuning passes on." (Just "default: on at -O1/-O2")
      , FlagEntry ["--no-frontend-cotune"] "--no-frontend-cotune"
        "Force selective frontend co-tuning passes off." (Just "default: off at -O0")
      ]
    optExtras DriverUnified = []

-- | Intro entry shared by the concise and full extension listings.
extIntro :: FlagEntry
extIntro = FlagEntry [] "pragma: {-# LANGUAGE <Extension> #-}"
  "Enable a pinned-GHC 9.14 extension in source; the driver takes no -X flags."
  Nothing

-- | One extension entry.
extEntry :: String -> FlagEntry
extEntry name = FlagEntry ["-X" ++ name, "-XNo" ++ name] ("-X" ++ name ++ " | -XNo" ++ name)
  ("GHC extension " ++ name ++ " (source pragma; completion reference).") Nothing

-- | Ellipsis entry pointing at the full topic page.
extMore :: FlagEntry
extMore = FlagEntry [] "..."
  ("Plus " ++ show (length knownExtensionNames - 24)
    ++ " more; --help extensions lists all, --complete-word -X<TAB> completes.")
  Nothing

-- | Language extensions reference section (concise in default help).
extensionsSection :: HelpSection
extensionsSection = HelpSection
  { hsTitle = "Language Extensions -X"
  , hsAliases = ["extensions", "extension"]
  , hsFlags = extIntro : map extEntry (take 24 knownExtensionNames) ++ [extMore]
  }

-- | Intro entry shared by the concise and full warning listings.
warnIntro :: FlagEntry
warnIntro = FlagEntry [] "reference only"
  "Pinned-GHC 9.14 warning surface for completion and topic lookup."
  Nothing

-- | One warning entry.
warnEntry :: String -> FlagEntry
warnEntry name = FlagEntry ["-W" ++ name, "-Wno-" ++ name] ("-W" ++ name ++ " | -Wno-" ++ name)
  ("GHC warning " ++ name ++ " (reference; completion reference).") Nothing

-- | Ellipsis entry pointing at the full topic page.
warnMore :: FlagEntry
warnMore = FlagEntry [] "..."
  ("Plus " ++ show (length knownWarningNames - 16)
    ++ " more; --help warnings lists all.")
  Nothing

-- | Warnings reference section (concise in default help).
warningsSection :: HelpSection
warningsSection = HelpSection
  { hsTitle = "Warnings -W"
  , hsAliases = ["warnings", "warning"]
  , hsFlags = warnIntro : map warnEntry (take 16 knownWarningNames) ++ [warnMore]
  }

-- | Full listing for a topic page: drill-down shows every extension
-- and warning, while the default help stays concise.
fullTopicSection :: HelpSection -> HelpSection
fullTopicSection section = case hsTitle section of
  "Language Extensions -X" ->
    section { hsFlags = extIntro : map extEntry knownExtensionNames }
  "Warnings -W" ->
    section { hsFlags = warnIntro : map warnEntry knownWarningNames }
  _ -> section

-- | Per-kind full-listing tables, built once as top-level constants
-- instead of rebuilt by 'concatMap' on every topic\/entry\/pattern
-- query. The original call sites always passed @"prog"@, so these are
-- exactly the old per-query values. See Note [B3 Driver Sub-B3 Help Perf].
searchSectionsJvm :: [HelpSection]
searchSectionsJvm = map fullTopicSection (sectionsFor DriverJvm "prog")

-- | Per-kind full-listing tables, built once as top-level constants
-- instead of rebuilt by 'concatMap' on every topic\/entry\/pattern
-- query. The original call sites always passed @"prog"@, so these are
-- exactly the old per-query values. See Note [B3 Driver Sub-B3 Help Perf].
searchSectionsUnified :: [HelpSection]
searchSectionsUnified = map fullTopicSection (sectionsFor DriverUnified "prog")

-- | Sections as searched and rendered for topic drill-down.
searchSections :: DriverKind -> [HelpSection]
searchSections DriverJvm = searchSectionsJvm
searchSections DriverUnified = searchSectionsUnified

-- | Target, host-VM and FFI section.
targetSection :: DriverKind -> HelpSection
targetSection kind = HelpSection
  { hsTitle = "Target / Host-VM & FFI"
  , hsAliases = ["target", "jvm", "host-vm", "ffi"]
  , hsFlags = targetExtras kind
  }
  where
    targetExtras DriverJvm =
      [ FlagEntry ["-fjvm-target=N", "-fjvm-target"] "-fjvm-target=N"
        "JVM class-file target release." (Just "default: 25 (minimum: 25)")
      , FlagEntry ["-fjvm-cp PATH", "-fjvm-cp"] "-fjvm-cp PATH"
        "Extra JVM classpath entry (repeatable)." Nothing
      , FlagEntry ["-fjvm-launcher"] "-fjvm-launcher"
        "Wrap the JAR in a thin native launcher stub." (Just "default: off")
      , FlagEntry ["-fno-jvm-launcher"] "-fno-jvm-launcher"
        "Never wrap the JAR in a native launcher." (Just "default: off")
      , FlagEntry ["-optjvm ARG", "-optjvm"] "-optjvm ARG"
        "Forward ARG to the java launcher (repeatable)." Nothing
      ]
    targetExtras DriverUnified =
      [ FlagEntry ["-fallow-java-ffi"] "-fallow-java-ffi"
        "Admit Java host calls on jvm-unknown-java25-ghc." (Just "default: closed")
      , FlagEntry ["-fno-allow-java-ffi"] "-fno-allow-java-ffi"
        "Re-close Java host calls (last flag wins)." (Just "default: closed")
      , FlagEntry ["-fallow-clr-ffi"] "-fallow-clr-ffi"
        "Admit CLR host calls on clr-unknown-net10-ghc." (Just "default: closed")
      , FlagEntry ["-fno-allow-clr-ffi"] "-fno-allow-clr-ffi"
        "Re-close CLR host calls (last flag wins)." (Just "default: closed")
      , FlagEntry ["-fallow-js-ffi"] "-fallow-js-ffi"
        "Admit JavaScript host calls on wasm32-wasi-wasmgc-ghc." (Just "default: closed")
      , FlagEntry ["-fno-allow-js-ffi"] "-fno-allow-js-ffi"
        "Re-close JavaScript host calls (last flag wins)." (Just "default: closed")
      ]

-- | Packages and paths section.
packagesSection :: DriverKind -> HelpSection
packagesSection kind = HelpSection
  { hsTitle = "Packages & Paths"
  , hsAliases = ["packages", "package", "paths", "path", "cabal"]
  , hsFlags = packagesExtras kind
  }
  where
    packagesExtras DriverJvm =
      [ FlagEntry ["-iDIR", "-i"] "-iDIR | -i DIR"
        "Add a source import directory." Nothing
      , FlagEntry ["-IDIR", "-I"] "-IDIR | -I DIR"
        "Add an include directory." Nothing
      , FlagEntry ["-odir DIR", "-odir"] "-odir DIR"
        "Object/output directory." Nothing
      , FlagEntry ["-DDEF", "-D"] "-DDEF | -D DEF"
        "Define a CPP macro for preprocessing." Nothing
      , FlagEntry ["-UUND", "-U"] "-UUND | -U UND"
        "Undefine a CPP macro." Nothing
      , FlagEntry ["-optPARG", "-optP"] "-optPARG | -optP ARG"
        "Pass ARG to the preprocessor." Nothing
      , FlagEntry ["-cpp"] "-cpp"
        "Run the C preprocessor over Haskell sources." (Just "default: off")
      , FlagEntry ["--cabal-jvm-sources FILE", "--cabal-jvm-sources"] "--cabal-jvm-sources FILE"
        "Compile the jvm-sources entries of FILE.cabal." Nothing
      , FlagEntry ["--cabal-file FILE", "--cabal-file"] "--cabal-file FILE"
        "Alias of --cabal-jvm-sources." Nothing
      , FlagEntry ["--cabal-flag FLAG", "--cabal-flag"] "--cabal-flag FLAG[=BOOL]"
        "Set a Cabal flag pin (repeatable)." Nothing
      , FlagEntry ["-fFLAG", "-f"] "-fFLAG | -f FLAG"
        "Cabal flag pin (repeatable); -f-FLAG disables." Nothing
      , FlagEntry ["--flags LIST", "--flags"] "--flags LIST"
        "Comma/space-separated Cabal flag list." Nothing
      , FlagEntry ["--make-lib-jar", "-shared"] "--make-lib-jar | -shared"
        "Build a library JAR instead of an executable." (Just "default: executable")
      ]
    packagesExtras DriverUnified =
      [ FlagEntry ["-o FILE", "-o"] "-o FILE"
        "Link the bound target object to FILE." (Just "default: a.out")
      ]

-- | Daemon and CAS section.
daemonSection :: DriverKind -> HelpSection
daemonSection kind = HelpSection
  { hsTitle = "Daemon & CAS"
  , hsAliases = ["daemon", "cas"]
  , hsFlags = daemonExtras kind
  }
  where
    daemonExtras DriverJvm =
      [ FlagEntry ["--daemon"] "--daemon"
        "Compile through the persistent compiler daemon." Nothing
      , FlagEntry ["-daemon"] "-daemon"
        "Serve: run this process as the daemon server." Nothing
      , FlagEntry ["--daemon-serve"] "--daemon-serve"
        "Serve: run this process as the daemon server." Nothing
      , FlagEntry ["--daemon-status"] "--daemon-status"
        "Print daemon status and exit." Nothing
      , FlagEntry ["--daemon-stop", "--stop-daemon"] "--daemon-stop"
        "Stop the running daemon and exit." Nothing
      , FlagEntry ["--no-daemon"] "--no-daemon"
        "Force single-process compilation." Nothing
      , FlagEntry ["--socket PATH", "--socket"] "--socket PATH"
        "Daemon socket path." Nothing
      , FlagEntry ["--daemon-cores N", "--daemon-cores"] "--daemon-cores N"
        "Worker cores inside the daemon pool." Nothing
      , FlagEntry ["--idle-timeout-ms MS", "--idle-timeout-ms"] "--idle-timeout-ms MS"
        "Daemon idle shutdown timeout." (Just "default: 300000 (300s)")
      , FlagEntry ["-jN", "-j", "--jobs", "--jobs=N", "-jsem"] "-j[N] | --jobs[=N] | -jsem NAME"
        "Accepted and ignored: every compilation is single-worker." Nothing
      , FlagEntry ["--eval-cas"] "--eval-cas"
        "Forward to the CAS hot-evaluation worker (reads requests on stdin)." Nothing
      , FlagEntry ["--cas-dir DIR", "--cas-dir"] "--cas-dir DIR"
        "CAS directory for --eval-cas." Nothing
      , FlagEntry ["--repo-root DIR", "--repo-root"] "--repo-root DIR"
        "Repository root override." Nothing
      ]
    daemonExtras DriverUnified =
      [ FlagEntry ["--daemon"] "--daemon"
        "Compile through the target-isolated persistent daemon." Nothing
      , FlagEntry ["--daemon-serve"] "--daemon-serve"
        "Serve: run this process as the daemon server." Nothing
      , FlagEntry ["--daemon-status"] "--daemon-status"
        "Print daemon status and exit." Nothing
      , FlagEntry ["--daemon-stop", "--stop-daemon"] "--daemon-stop"
        "Stop the running daemon and exit." Nothing
      , FlagEntry ["--no-daemon"] "--no-daemon"
        "Force single-process compilation." Nothing
      , FlagEntry ["-fdaemon"] "-fdaemon"
        "Alias of --daemon." Nothing
      , FlagEntry ["--socket PATH", "--socket"] "--socket PATH"
        "Daemon socket path." Nothing
      , FlagEntry ["--reuse-abi"] "--reuse-abi"
        "Reuse warm H_mstg/H_sem CAS entries on digest hit (daemon default, explicit)."
        Nothing
      , FlagEntry ["--regen-codegen"] "--regen-codegen"
        "Bypass the warm cache, re-emit, and refresh the entry." Nothing
      , FlagEntry ["-jN", "-j", "--jobs", "--jobs=N", "-jsem"] "-j[N] | --jobs[=N] | -jsem NAME"
        "Accepted and ignored: every compilation is single-worker." Nothing
      ]

-- | IR dumps and diagnostics section.
dumpsSection :: DriverKind -> HelpSection
dumpsSection kind = HelpSection
  { hsTitle = "IR Dumps & Diagnostics"
  , hsAliases = ["dumps", "dump", "diagnostics", "diagnostic", "ir", "ddump"]
  , hsFlags = dumpsExtras kind
  }
  where
    dumpsExtras DriverJvm =
      [ FlagEntry ["-ddump-jstg"] "-ddump-jstg"
        "Dump JSTG documents." Nothing
      , FlagEntry ["-ddump-mstg"] "-ddump-mstg"
        "Dump the pre-opt normalized module." Nothing
      , FlagEntry ["-ddump-mstg-raw"] "-ddump-mstg-raw"
        "Dump the raw MSTG pipeline input." Nothing
      , FlagEntry ["-ddump-mstg-core"] "-ddump-mstg-core"
        "Dump the post-opt module and continue." Nothing
      , FlagEntry ["-dmstg-lint"] "-dmstg-lint"
        "Fail closed on MSTG lint violations." (Just "default: on")
      , FlagEntry ["-fno-mstg-lint"] "-fno-mstg-lint"
        "Skip the pre/post-pass lint boundary." (Just "default: on")
      , FlagEntry ["--prune"] "--prune"
        "Enable experimental metadata pruning." (Just "default: off")
      ]
    dumpsExtras DriverUnified =
      [ FlagEntry ["-ddump-mstg"] "-ddump-mstg"
        "Dump the pre-opt normalized module (--ddump-jstg: same)." Nothing
      , FlagEntry ["-ddump-jstg"] "-ddump-jstg"
        "Backwards-compatible spelling of -ddump-mstg." Nothing
      , FlagEntry ["-ddump-mstg-core"] "-ddump-mstg-core"
        "Dump the post-opt module and continue." Nothing
      , FlagEntry ["-dmstg-lint"] "-dmstg-lint"
        "Fail closed on lint violations." (Just "default: on")
      , FlagEntry ["-fno-mstg-lint"] "-fno-mstg-lint"
        "Skip the pre/post-pass lint boundary." (Just "default: on")
      ]

-- | Shell completion section.
completionSection :: String -> HelpSection
completionSection prog = HelpSection
  { hsTitle = "Shell Completion"
  , hsAliases = ["completions", "completion", "shell"]
  , hsFlags =
      [ FlagEntry ["--completions SHELL", "--completions"] "--completions bash|zsh|fish"
        "Print the completion script for SHELL." Nothing
      , FlagEntry ["--bash-completion-script"] "--bash-completion-script"
        "Alias: print the bash script." Nothing
      , FlagEntry ["--zsh-completion-script"] "--zsh-completion-script"
        "Alias: print the zsh script." Nothing
      , FlagEntry ["--fish-completion-script"] "--fish-completion-script"
        "Alias: print the fish script." Nothing
      , FlagEntry ["--complete-word PREFIX", "--complete-word"] "--complete-word [PREFIX]"
        "Print candidates for PREFIX, one per line (callback for editors)." Nothing
      , FlagEntry ["--complete-context"] "--complete-context WORD... -- PREFIX"
        "Context-aware callback: words before -- inform the completion." Nothing
      , FlagEntry [] (prog ++ " --completions zsh > _" ++ prog)
        "Example: install the zsh script." Nothing
      ]
  }

-- | Every section for a driver (default help order).
sectionsFor :: DriverKind -> String -> [HelpSection]
sectionsFor kind prog =
  [ exampleSection kind prog
  , modesSection kind
  , optSection kind
  , extensionsSection
  , warningsSection
  , targetSection kind
  , packagesSection kind
  , daemonSection kind
  , dumpsSection kind
  , completionSection prog
  ]

-- ------------------------------------------------------------ rendering

-- | Bold wrapper: ANSI only when color is on, so @NO_COLOR@ and
-- non-TTY output stay pipe-clean (zero escape codes).
bold :: Bool -> String -> String
bold False s = s
bold True s = "\ESC[1m" ++ s ++ "\ESC[0m"

-- | Render one flag entry: two-space indent, syntax column, then the
-- description plus the default\/negation note.
renderEntry :: FlagEntry -> String
renderEntry entry =
  "  " ++ feSyntax entry ++ " -- " ++ feDesc entry ++ noteSuffix
  where
    noteSuffix = case feNote entry of
      Nothing -> ""
      Just note -> " [" ++ note ++ "]"

-- | Render one section: bold title plus entries.
renderSection :: Bool -> HelpSection -> String
renderSection color section =
  bold color (hsTitle section) ++ "\n"
    ++ unlines (map renderEntry (hsFlags section))

-- | Usage line shared by the default help and topic headers.
usageLine :: DriverKind -> String -> String
usageLine DriverJvm prog =
  "usage: " ++ prog
    ++ " [options] <Src1.hs|Src1.lhs|Doc1.jstg.json|Cls1.class|Src.java|Lib.jar|-> [...]"
usageLine DriverUnified prog =
  "usage: " ++ prog ++ " [options] inputs..."

-- | Footer naming every drill-down topic.
helpFooter :: DriverKind -> String -> Bool -> String
helpFooter _ prog color =
  bold color "Help Topics"
    ++ "\n  " ++ prog ++ " --help <category|pattern|flag> | --help=all\n"
    ++ "  Topics: " ++ intercalate ", " (filter (/= "all") helpTopicNames) ++ ", all\n"
    ++ "  Help spellings: --help, -help, -h, -?, --help=TOPIC, --help TOPIC\n"

-- | Structured default @--help@: usage line, every section, footer.
renderDefaultHelp :: DriverKind -> String -> Bool -> String
renderDefaultHelp kind prog color =
  usageLine kind prog ++ "\n\n"
    ++ intercalate "\n" (map (renderSection color) (sectionsFor kind prog))
    ++ "\n" ++ helpFooter kind prog color

-- | Known extension names as a set, hoisted out of the per-query
-- linear scans in 'isKnownExtensionQuery'.
extensionNameSet :: Set.Set String
extensionNameSet = Set.fromList knownExtensionNames

-- | Known warning names as a set, hoisted out of the per-query
-- linear scans in 'isKnownWarningQuery'.
warningNameSet :: Set.Set String
warningNameSet = Set.fromList knownWarningNames

-- | Is this query a known extension (with or without @-X@\/@No@)?
isKnownExtensionQuery :: String -> Bool
isKnownExtensionQuery raw =
  let stripped = stripDashPrefix raw
      noStripped = stripNoPrefix stripped
  in stripped `Set.member` extensionNameSet
    || ("X" ++ stripped) `Set.member` extensionNameSet
    || noStripped `Set.member` extensionNameSet
  where
    stripDashPrefix s = case s of
      ('-' : 'X' : rest) -> rest
      ('-' : rest) -> rest
      _ -> s
    stripNoPrefix s = case s of
      ('N' : 'o' : rest) -> rest
      _ -> s

-- | Is this query a known warning (with or without @-W@)?
isKnownWarningQuery :: String -> Bool
isKnownWarningQuery raw =
  let stripped = case raw of
        ('-' : 'W' : rest) -> rest
        ('-' : rest) -> rest
        _ -> raw
      noStripped = case stripped of
        ('n' : 'o' : '-' : rest) -> rest
        _ -> stripped
  in stripped `Set.member` warningNameSet || noStripped `Set.member` warningNameSet

-- | Order-preserving deduplication: exactly the old 'nub' order
-- (first occurrence wins), decided by one set insertion pass instead
-- of the quadratic 'nub'.
nubOrd :: [String] -> [String]
nubOrd = go Set.empty
  where
    go _ [] = []
    go seen (entry : rest)
      | entry `Set.member` seen = go seen rest
      | otherwise = entry : go (Set.insert entry seen) rest

-- | Shared @-X@\/@-XNo@ extension spellings, built once.
extensionSpellings :: [String]
extensionSpellings =
  map ("-X" ++) knownExtensionNames
    ++ map ("-XNo" ++) knownExtensionNames

-- | Shared @-W@\/@-Wno-@ warning spellings, built once.
warnSpellingsShared :: [String]
warnSpellingsShared = concatMap (\w -> ["-W" ++ w, "-Wno-" ++ w]) knownWarningNames

-- | Atomic section spellings for the fixed @"prog"@ display name, per
-- driver kind. The original call sites always passed @"prog"@ here, so
-- hoisting the two fully built pools is exactly the old vocabulary.
sectionSpellingsFor :: DriverKind -> [String]
sectionSpellingsFor kind =
  concatMap (concatMap feNames . hsFlags) (sectionsFor kind "prog")

-- | Fully built per-kind spelling pools: what the old per-call
-- old quadratic deduplication computed on every suggestion and completion.
spellingsJvmPool :: [String]
spellingsJvmPool = nubOrd
  ( map atomic (sectionSpellingsFor DriverJvm)
      ++ ["--help", "-help", "-h", "-?", "--version"]
      ++ ["--completions", "--bash-completion-script"
         , "--zsh-completion-script", "--fish-completion-script"
         , "--complete-word", "--complete-context"]
      ++ extensionSpellings
      ++ warnSpellingsShared
  )
  where
    atomic = takeWhile (/= ' ')

-- | Fully built per-kind spelling pools: what the old per-call
-- old quadratic deduplication computed on every suggestion and completion.
spellingsUnifiedPool :: [String]
spellingsUnifiedPool = nubOrd
  ( map atomic (sectionSpellingsFor DriverUnified)
      ++ ["--help", "-help", "-h", "-?", "--version"]
      ++ ["--completions", "--bash-completion-script"
         , "--zsh-completion-script", "--fish-completion-script"
         , "--complete-word", "--complete-context"]
      ++ extensionSpellings
      ++ warnSpellingsShared
  )
  where
    atomic = takeWhile (/= ' ')

-- | Per-kind pools as sets for the single-membership probes in
-- 'suggestUnknownFlag'.
spellingsJvmSet :: Set.Set String
spellingsJvmSet = Set.fromList spellingsJvmPool

-- | Per-kind pools as sets for the single-membership probes in
-- 'suggestUnknownFlag'.
spellingsUnifiedSet :: Set.Set String
spellingsUnifiedSet = Set.fromList spellingsUnifiedPool

-- | Long (@--@) flags per kind, filtered once from the shared pool.
longFlagsJvm :: [String]
longFlagsJvm = filter ("--" `isPrefixOf`) spellingsJvmPool

-- | Long (@--@) flags per kind, filtered once from the shared pool.
longFlagsUnified :: [String]
longFlagsUnified = filter ("--" `isPrefixOf`) spellingsUnifiedPool

-- | Short (@-@, non-@--@) flags per kind, filtered once.
dashFlagsJvm :: [String]
dashFlagsJvm =
  [ spelling
  | spelling <- spellingsJvmPool
  , "-" `isPrefixOf` spelling
  , not ("--" `isPrefixOf` spelling)
  ]

-- | Short (@-@, non-@--@) flags per kind, filtered once.
dashFlagsUnified :: [String]
dashFlagsUnified =
  [ spelling
  | spelling <- spellingsUnifiedPool
  , "-" `isPrefixOf` spelling
  , not ("--" `isPrefixOf` spelling)
  ]

-- | Every atomic spelling a driver documents, plus the help and
-- completion entry points: the suggestion and completion vocabulary.
-- Multi-word display names (such as @"-o FILE"@) contribute their
-- atomic head (@"-o"@); duplicates are removed.
allKnownSpellings :: DriverKind -> [String]
allKnownSpellings DriverJvm = spellingsJvmPool
allKnownSpellings DriverUnified = spellingsUnifiedPool

-- | Find sections whose alias matches the topic (case-insensitive).
-- Topic pages render the full extension\/warning listings.
matchSections :: DriverKind -> String -> String -> [HelpSection]
matchSections kind prog topic =
  map fullTopicSection
    (filter (\s -> lowered `elem` hsAliases s) (sectionsFor kind prog))
  where
    -- Lowered once per query instead of once per section.
    -- See Note [B3 Driver Sub-B3 Help Perf].
    lowered = map toLower topic

-- | Find entries whose spelling equals the topic or starts with it
-- (so @-ddump@ lists every dump flag). Searches the full listings.
matchEntries :: DriverKind -> String -> [FlagEntry]
matchEntries kind topic =
  filter matches allEntries
  where
    allEntries = concatMap hsFlags (searchSections kind)
    lowered = map toLower topic
    matches entry = any (\name -> map toLower name == lowered
      || lowered `isPrefixOf` map toLower name) (feNames entry)

-- | Render drill-down help for one topic.
renderTopicHelp :: DriverKind -> String -> Bool -> String -> String
renderTopicHelp kind prog color rawTopic
  | null topic = renderDefaultHelp kind prog color
  | map toLower topic == "all" = renderAllHelp kind prog color
  | not (null sectionHits) =
      usageLine kind prog ++ "\n\n"
        ++ intercalate "\n" (map (renderSection color) sectionHits)
  | topicIsExtension =
      usageLine kind prog ++ "\n\n"
        ++ renderSection color (fullTopicSection extensionsSection)
        ++ "\n  Matches for '" ++ topic ++ "':\n"
        ++ unlines (map ("    " ++) (filter (topicInfix topic) extSpellings))
  | topicIsWarning =
      usageLine kind prog ++ "\n\n"
        ++ renderSection color (fullTopicSection warningsSection)
        ++ "\n  Matches for '" ++ topic ++ "':\n"
        ++ unlines (map ("    " ++) (filter (topicInfix topic) warnSpellings))
  | not (null entryHits) =
      usageLine kind prog ++ "\n\n  Matches for '" ++ topic ++ "':\n"
        ++ unlines (map renderEntry entryHits)
  | not (null patternHits) =
      usageLine kind prog ++ "\n\n  Matches for '" ++ topic ++ "':\n"
        ++ unlines (map renderEntry patternHits)
  | otherwise =
      "unknown help topic '" ++ topic ++ "'" ++ hint ++ "\n\n"
        ++ renderDefaultHelp kind prog color
  where
    topic = trimTopic rawTopic
    sectionHits = matchSections kind prog topic
    entryHits = matchEntries kind topic
    patternHits = matchPattern kind topic
    topicIsExtension = isKnownExtensionQuery topic
    topicIsWarning = isKnownWarningQuery topic
    -- Reuse the shared per-kind pools instead of rebuilding the same
    -- spellings on every topic query; byte-identical by construction.
    -- See Note [B3 Driver Sub-B3 Help Perf].
    extSpellings = extensionSpellings
    warnSpellings = warnSpellingsShared
    hint = case suggestTopic kind topic of
      "" -> ""
      s -> "\n" ++ drop 1 s

-- | Trim surrounding spaces from a topic: two one-sided passes with
-- no 'reverse' allocation. The trailing pass is one explicit strict
-- recursion recording the end of the last non-space run.
-- Byte-identical to the old double-'reverse' shape.
-- See Note [B3 Driver Sub-B3 Help Perf].
trimTopic :: String -> String
trimTopic input = take kept stripped
  where
    stripped = dropWhile (== ' ') input
    kept = fst (go (0 :: Int, 0 :: Int) stripped)
    go :: (Int, Int) -> String -> (Int, Int)
    go acc [] = acc
    go acc (c : rest) =
      let acc' = step acc c
      in acc' `seq` go acc' rest
    step (lastKeep, i) c =
      let i' = i + 1
      in i' `seq` if c == ' ' then (lastKeep, i') else (i', i')

-- | Case-insensitive substring test.
topicInfix :: String -> String -> Bool
topicInfix needle haystack = map toLower needle `isInfixOf` map toLower haystack

-- | Substring search over flag syntax and descriptions.
-- Searches the full listings.
matchPattern :: DriverKind -> String -> [FlagEntry]
matchPattern kind topic =
  filter matches allEntries
  where
    allEntries = concatMap hsFlags (searchSections kind)
    lowered = map toLower topic
    matches entry =
      lowered `isInfixOf` map toLower (feSyntax entry)
        || lowered `isInfixOf` map toLower (feDesc entry)

-- | Suggest the closest topic name for an unknown topic.
suggestTopic :: DriverKind -> String -> String
suggestTopic _ topic = case ranked of
  [] -> ""
  (best : _) -> "\ndid you mean '" ++ best ++ "'?"
  where
    ranked = take 1 (sortBy (comparing levenshteinTo) helpTopicNames)
    levenshteinTo cand = levenshtein (map toLower topic) cand

-- | Render every section in full (the @--help=all@ surface): every
-- extension and warning gets its own entry line.
renderAllHelp :: DriverKind -> String -> Bool -> String
renderAllHelp kind prog color =
  usageLine kind prog ++ " (all topics)\n\n"
    ++ intercalate "\n" (map (renderSection color . fullTopicSection) (sectionsFor kind prog))
    ++ "\n" ++ helpFooter kind prog color

-- ------------------------------------------------------------ levenshtein

-- | Levenshtein edit distance over two strings. Quadratic time and
-- linear space; vocabularies here are small. Total: no partial list
-- operations, so it builds under @-Wx-partial -Werror@. The outer
-- walk is an explicit strict recursion: each row is forced before
-- the next begins instead of piling up thunks over long inputs.
levenshtein :: String -> String -> Int
levenshtein xs ys = case go [0 .. length ys] xs of
  row -> case reverse row of
    (dist : _) -> dist
    [] -> length xs
  where
    go :: [Int] -> String -> [Int]
    go row [] = row
    go row (x : rest) =
      let row' = step row x
      in row' `seq` go row' rest
    step :: [Int] -> Char -> [Int]
    step prev x = case prev of
      [] -> []
      (first : _) -> scanl (cell x) (first + 1) (zip ys (zip prev (drop 1 prev)))
    cell :: Char -> Int -> (Char, (Int, Int)) -> Int
    cell x left (y, (diag, up)) =
      min (left + 1) (min (up + 1) (diag + if x == y then 0 else 1))

-- | Suggest close spellings for an unknown flag. Returns @""@ when
-- nothing is close, else a @"\ndid you mean ...?"@ suffix (leading
-- newline so callers can append it to an error line). A candidate
-- qualifies when @3 * distance <= length of the longer string@, which
-- accepts @--deamon@\/@--daemon@ and @-O3@\/@-O2@ while staying silent
-- on unrelated flags such as @--bogus@.
suggestUnknownFlag :: DriverKind -> String -> String
suggestUnknownFlag kind arg
  | arg `Set.member` poolSet = ""
  | "-X" `isPrefixOf` arg = xNote ++ didYouMean xPool
  | otherwise = didYouMean pool
  where
    pool = allKnownSpellings kind
    poolSet = case kind of
      DriverJvm -> spellingsJvmSet
      DriverUnified -> spellingsUnifiedSet
    xPool = extensionSpellings
    xNote =
      "\nnote: language extensions are enabled with"
        ++ " {-# LANGUAGE <Extension> #-} pragmas in source;"
        ++ " the driver takes no -X flags (see --help extensions)"
    didYouMean candidates = case take 3 ranked of
      [] -> ""
      [one] -> "\ndid you mean '" ++ one ++ "'?"
      several -> "\ndid you mean one of " ++ intercalate ", " (map (\s -> "'" ++ s ++ "'") several) ++ "?"
      where
        ranked = map fst (filter qualifies scored)
        scored =
          sortBy (comparing snd)
            [(cand, levenshtein arg cand) | cand <- candidates, cand /= arg]
        qualifies (cand, dist) =
          dist > 0 && 3 * dist <= max (length arg) (length cand)

-- ------------------------------------------------------------ completion

-- | Flags whose value is a path (or free text): completing after one
-- yields no candidates so the shell falls back to file completion.
valueFlags :: [String]
valueFlags =
  [ "-o", "--socket", "--ghc-settings", "--repo-root"
  , "--mstg-out", "--jstg-out", "--bmstg-out", "--cas-dir", "--sandbox"
  , "--pure-th-target", "--pure-th-cas-dir"
  , "--daemon-cores", "--idle-timeout-ms", "--fuel", "--alloc", "--wall-ms"
  , "--cabal-jvm-sources", "--cabal-file", "--print-cabal-jvm-sources"
  , "-D", "-U", "-optP", "-I", "-i", "-odir", "--entry"
  , "--completions", "--cabal-flag", "--flags", "-f", "-optjvm", "-fjvm-cp"
  ]

-- | Value-flag vocabulary as a set, hoisted out of the per-completion
-- linear probe in 'completeContext'.
valueFlagSet :: Set.Set String
valueFlagSet = Set.fromList valueFlags

-- | Languages accepted by @-x@ per driver.
xLanguages :: DriverKind -> [String]
xLanguages DriverJvm =
  ["hs", "lhs", "c", "jstg", "mstg", "bmstg", "j", "class", "jar", "java", "cabal", "none"]
xLanguages DriverUnified =
  ["hs", "lhs", "c", "jstg", "mstg", "bmstg", "class", "jar", "java"]

-- | Shell names for @--completions@.
completionShells :: [String]
completionShells = ["bash", "zsh", "fish"]

-- | Complete one prefix with no context: flags, extensions, warnings,
-- dump flags, languages for @-x@-style values, and input extensions
-- for bare filenames.
completeWord :: DriverKind -> String -> [String]
completeWord kind prefix
  | prefix == "-X" = map ("-X" ++) knownExtensionNames
  | "-XNo" `isPrefixOf` prefix =
      map ("-XNo" ++) (filter (drop 4 prefix `isPrefixOf`) knownExtensionNames)
  | "-X" `isPrefixOf` prefix =
      map ("-X" ++) (filter (prefixTail `isPrefixOf`) knownExtensionNames)
        ++ map ("-XNo" ++) (filter (noTail `isPrefixOf`) knownExtensionNames)
  | prefix == "-W" || prefix == "-Wno-" = warnBoth ""
  | "-Wno-" `isPrefixOf` prefix = map ("-Wno-" ++) (filter (drop 5 prefix `isPrefixOf`) knownWarningNames)
  | prefix == "-Wno" = map ("-Wno-" ++) knownWarningNames
  | "-W" `isPrefixOf` prefix = warnBoth (drop 2 prefix)
  | "-O" `isPrefixOf` prefix = filter (prefix `isPrefixOf`) ["-O0", "-O1", "-O2"]
  | "--" `isPrefixOf` prefix = filter (prefix `isPrefixOf`) (longFlags kind)
  | "-" `isPrefixOf` prefix && length prefix > 1 =
      filter (prefix `isPrefixOf`) (dashFlags kind)
  | "-" `isPrefixOf` prefix = dashFlags kind
  | otherwise = completeExtensionPath prefix
  where
    prefixTail = drop 2 prefix
    noTail = drop 4 prefix
    warnBoth stem =
      map ("-W" ++) (filter (stem `isPrefixOf`) knownWarningNames)
        ++ map ("-Wno-" ++) (filter (stem `isPrefixOf`) knownWarningNames)

-- | Long (@--@) flags in the vocabulary, shared per kind.
longFlags :: DriverKind -> [String]
longFlags DriverJvm = longFlagsJvm
longFlags DriverUnified = longFlagsUnified

-- | Short (@-@, non-@--@) flags in the vocabulary, shared per kind.
dashFlags :: DriverKind -> [String]
dashFlags DriverJvm = dashFlagsJvm
dashFlags DriverUnified = dashFlagsUnified

-- | Complete a bare filename prefix against known input extensions:
-- @Main.j@ suggests @Main.jar@, @Main.java@, @Main.jstg@ and
-- @Main.jstg.json@. A prefix without a dot yields no candidates so
-- the shell lists files itself. The last dot is located with one
-- left-to-right index scan instead of the old double-'reverse'
-- split. See Note [B3 Driver Sub-B3 Help Perf].
completeExtensionPath :: String -> [String]
completeExtensionPath prefix = case lastDotIndex prefix of
  Nothing -> []
  Just i ->
    let (stem, dotFrag) = splitAt i prefix
        frag = drop 1 dotFrag
    in [stem ++ ext | ext <- knownInputExtensions, ("." ++ frag) `isPrefixOf` ext]
  where
    lastDotIndex = go Nothing (0 :: Int)
    go acc _ [] = acc
    go acc i (c : cs)
      | c == '.' = go (Just i) (i + 1) cs
      | otherwise = go acc (i + 1) cs

-- | Context-aware completion: the words before @--@ inform the
-- candidates for the current prefix. After @-x@, complete languages;
-- after @--completions@, complete shells; after a path-valued flag,
-- yield nothing (shell files win); otherwise fall back to
-- 'completeWord'.
completeContext :: DriverKind -> [String] -> String -> [String]
completeContext kind prevs prefix = case prevs of
  [] -> completeWord kind prefix
  _ -> case lastWord prevs of
    "-x" -> filter (prefix `isPrefixOf`) (xLanguages kind)
    "--completions" -> filter (prefix `isPrefixOf`) completionShells
    "--rts-abi" -> filter (prefix `isPrefixOf`) ["bridge", "production"]
    "--pure-th" -> filter (prefix `isPrefixOf`) ["expand", "check-hermetic"]
    flag | flag `Set.member` valueFlagSet -> []
    _ -> completeWord kind prefix
  where
    -- Total last element; @prevs@ is non-empty here, the empty word
    -- keeps the function total without a partial 'last'.
    -- See Note [B20 Partial Function Elimination].
    lastWord = walk ""
      where
        walk :: String -> [String] -> String
        walk acc [] = acc
        walk _ (w : rest) = walk w rest

-- ------------------------------------------------------------ scripts

-- | Self-contained @bash@ completion script: delegates to
-- @--complete-context@, so candidates always match the binary.
bashCompletionScript :: String -> String
bashCompletionScript prog = unlines
  [ "# " ++ prog ++ " bash completion."
  , "# Install: " ++ prog ++ " --completions bash >> ~/.bash_completion"
  , "# Generated by `" ++ prog ++ " --bash-completion-script`; no bash-completion package needed."
  , "_" ++ sanitize prog ++ "_complete() {"
  , "  local cur words cword"
  , "  words=(\"${COMP_WORDS[@]:1}\")"
  , "  cword=$((COMP_CWORD - 1))"
  , "  cur=\"${COMP_WORDS[COMP_CWORD]}\""
  , "  if [ \"$cword\" -lt 0 ]; then"
  , "    cword=0"
  , "  fi"
  , "  local ctx=(\"${words[@]:0:$cword}\")"
  , "  COMPREPLY=($(COMP_LINE=\"$cur\" " ++ prog ++ " --complete-context \"${ctx[@]}\" -- \"$cur\"))"
  , "  return 0"
  , "}"
  , "complete -o default -F _" ++ sanitize prog ++ "_complete " ++ prog
  ]

-- | Zsh completion script delegating to @--complete-context@.
zshCompletionScript :: String -> String
zshCompletionScript prog = unlines
  [ "#compdef " ++ prog
  , "# " ++ prog ++ " zsh completion."
  , "# Install: " ++ prog ++ " --completions zsh > _" ++ prog ++ " (on $fpath)"
  , "_" ++ sanitize prog ++ "_complete() {"
  , "  local -a ctx"
  , "  local cur"
  , "  ctx=(\"${words[2,CURRENT-1]}\")"
  , "  cur=\"${words[CURRENT]}\""
  , "  local -a completions"
  , "  completions=(${(f)\"$(" ++ prog ++ " --complete-context \"${ctx[@]}\" -- \"$cur\")\"})"
  , "  compadd -a completions"
  , "}"
  , "compdef _" ++ sanitize prog ++ "_complete " ++ prog
  ]

-- | Fish completion script delegating to @--complete-context@.
fishCompletionScript :: String -> String
fishCompletionScript prog = unlines
  [ "# " ++ prog ++ " fish completion."
  , "# Install: " ++ prog ++ " --completions fish > ~/.config/fish/completions/" ++ prog ++ ".fish"
  , "function __" ++ sanitize prog ++ "_complete"
  , "  set -l tokens (commandline -opc)"
  , "  set -l cur (commandline -ct)"
  , "  set -e tokens[1]"
  , "  " ++ prog ++ " --complete-context $tokens -- \"$cur\""
  , "end"
  , "complete -f -c " ++ prog ++ " -a '(__" ++ sanitize prog ++ "_complete)'"
  ]

-- | Keep program names usable as shell function fragments: every
-- character that is not alphanumeric or @'_'@ becomes @'_'@, so a
-- program such as @ghc-9.14@ yields @ghc_9_14@ (a dot or slash in the
-- fragment would not parse as a shell function name).
sanitize :: String -> String
sanitize = map (\c -> if isAlphaNum c || c == '_' then c else '_')

-- | Render a completion request to stdout text (always newline
-- terminated; scripts already carry their trailing newline).
renderCompletion :: DriverKind -> String -> CompletionRequest -> String
renderCompletion kind prog req = case req of
  CompletionsFor shell -> scriptFor shell
  BashScript -> bashCompletionScript prog
  ZshScript -> zshCompletionScript prog
  FishScript -> fishCompletionScript prog
  CompleteWord prefix -> unlines (completeWord kind prefix)
  CompleteContext prevs prefix -> unlines (completeContext kind prevs prefix)
  where
    scriptFor shell = case map toLower shell of
      "bash" -> bashCompletionScript prog
      "zsh" -> zshCompletionScript prog
      "fish" -> fishCompletionScript prog
      _ -> "unknown shell '" ++ shell ++ "' (want bash|zsh|fish)\n"

-- | Decode @--complete-context WORD... -- PREFIX@: words before the
-- first @--@ are context, the word after it is the prefix (missing
-- prefix means empty).
splitContextArgs :: [String] -> ([String], String)
splitContextArgs args = case break (== "--") args of
  (ctx, []) -> (ctx, "")
  (ctx, _ : []) -> (ctx, "")
  (ctx, _ : prefix : _) -> (ctx, prefix)

-- | Classify completion arguments: the head flag plus its operands.
-- Returns the request and the number of @argv@ words consumed.
classifyCompletion :: [String] -> Maybe (CompletionRequest, Int)
classifyCompletion [] = Nothing
classifyCompletion ("--bash-completion-script" : _) = Just (BashScript, 1)
classifyCompletion ("--zsh-completion-script" : _) = Just (ZshScript, 1)
classifyCompletion ("--fish-completion-script" : _) = Just (FishScript, 1)
classifyCompletion ("--completions" : shell : _) = Just (CompletionsFor shell, 2)
classifyCompletion ("--completions" : _) = Just (CompletionsFor "", 1)
classifyCompletion (arg : _)
  | "--completions=" `isPrefixOf` arg =
      Just (CompletionsFor (drop (length "--completions=") arg), 1)
classifyCompletion ("--complete-word" : prefix : _) = Just (CompleteWord prefix, 2)
classifyCompletion ("--complete-word" : _) = Just (CompleteWord "", 1)
classifyCompletion ("--complete-context" : rest) =
  Just (uncurry CompleteContext (splitContextArgs rest), 1 + length rest)
classifyCompletion _ = Nothing

-- | Encode a completion request for the legacy @Either String@
-- parsers. 'Read' round-trips the value, so no manual escaping of
-- context words is needed.
completionEscape :: CompletionRequest -> String
completionEscape req = "__completion__" ++ show req

-- | Decode a completion escape. 'Nothing' means the string is a
-- genuine diagnostics message.
parseCompletionEscape :: String -> Maybe CompletionRequest
parseCompletionEscape s
  | "__completion__" `isPrefixOf` s = case reads (drop (length "__completion__") s) of
      [(req, "")] -> Just req
      _ -> Nothing
  | otherwise = Nothing

-- | A completion request that is itself a usage error (unknown
-- shell): the message for stderr, if any.
completionError :: CompletionRequest -> Maybe String
completionError (CompletionsFor shell)
  | map toLower shell `elem` completionShells = Nothing
  | otherwise = Just ("unknown shell '" ++ shell ++ "' (want bash|zsh|fish)")
completionError _ = Nothing

-- ------------------------------------------------------------ color

-- | Honor @NO_COLOR@ (present and non-empty disables) and non-TTY
-- stdout: color only when stdout is a terminal and @NO_COLOR@ is
-- absent or empty.
resolveUseColor :: IO Bool
resolveUseColor = do
  noColor <- lookupEnv "NO_COLOR"
  isTty <- hIsTerminalDevice stdout
  return (isTty && maybe True null noColor)
