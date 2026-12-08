-- SPDX-License-Identifier: Apache-2.0
-- | Wave 4 differential @test-suite@ stanza runner: deterministic seeded
-- @exitcode-stdio-1.0@ comparison of a native @ghc-9.14@ leg against one
-- target-backend leg.
--
-- Each comparison yields the exact @(native_rc, target_rc, pass_count,
-- fail_count, stdout_hash, classification)@ tuple, an explicit root-cause
-- 'TriageClass' ('INV-TEST-001'..'INV-TEST-003'), and a minimal reproducer
-- line. Pruned or otherwise unsupported stanzas are recorded explicitly
-- ('StanzaPruned'); nothing is ever silently skipped.
module StackageDiffTriage
  ( TriageClass (..)
  , triageLabel
  , DiffComparison (..)
  , compareDiffTriage
  , summaryCounts
  , stdoutHashOf
  , classifyLegs
  , reproducerFor
  , StanzaDisposition (..)
  , dispositionLabel
  , pruneUnsupported
  , emitDiffComparisonJson
  , emitDiffTriageMarkdown
  , emitDispositionJson
  , qShowS
  , maybeRcShowS
  ) where

import Data.Char (toLower)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.ByteString.Char8 as BC8
import MstgCasHasher (hashRaw, hashToHex)
import StackageSnapshotModel (jsonEscape)
import StackageTestRunner
  ( FrameworkSummary (..)
  , LegResult (..)
  , normalizeOutput
  )

-- Note [B3 Stackage Driver Perf]
--   Quadratic string assembly (nested '(++)' over report fields)
--   is replaced by difference-list ('ShowS') builders that produce
--   byte-identical JSON and Markdown, and marker scans share one
--   lowered haystack per leg instead of re-lowering per bucket.
--   Zero new flags, zero benchmark-specific paths.

-- | Root-cause triage taxonomy for a diverged differential leg pair.
-- Every divergence lands in exactly one bucket; agreement is 'TriagePass'.
data TriageClass
  = TriagePass
  | TriageCompileFrontend
  | TriageThImpurity
  | TriageCFfiSymbol
  | TriagePrimopSemantics
  | TriageAsyncRts
  | TriageOutputDiff
  deriving (Eq, Show)

-- | Canonical taxonomy label (used in JSON reports and triage logs).
triageLabel :: TriageClass -> String
triageLabel TriagePass = "pass"
triageLabel TriageCompileFrontend = "compile-frontend"
triageLabel TriageThImpurity = "th-impurity"
triageLabel TriageCFfiSymbol = "c-ffi-symbol"
triageLabel TriagePrimopSemantics = "primop-semantics"
triageLabel TriageAsyncRts = "async-rts"
triageLabel TriageOutputDiff = "output-diff"

-- | The Wave 4 differential tuple plus timeout flag and reproducer line.
-- @(dcNativeRc, dcTargetRc)@ are 'Nothing' when that leg never built;
-- @(dcPassCount, dcFailCount)@ describe the target leg when present, else
-- the native leg, else @(0, 0)@; 'dcStdoutHash' is the SHA-256 of the
-- normalized target stdout when present, else the normalized native
-- stdout, else the empty-input hash.
data DiffComparison = DiffComparison
  { dcNativeRc :: Maybe Int
  , dcTargetRc :: Maybe Int
  , dcPassCount :: Int
  , dcFailCount :: Int
  , dcStdoutHash :: String
  , dcClassification :: TriageClass
  , dcTimedOut :: Bool
  , dcRepro :: String
  } deriving (Eq, Show)

-- | @(passed, failed)@ test counts described by a framework summary.
-- Exit-only legs count one pseudo-test so bare @exitcode-stdio-1.0@
-- binaries still report a non-vacuous @(1, 0)@ \/ @(0, 1)@ pair.
summaryCounts :: FrameworkSummary -> (Int, Int)
summaryCounts (SumQuickCheck n) = (nonNeg n, 0)
summaryCounts (SumTasty n) = (nonNeg n, 0)
summaryCounts (SumHspec total fails) = (nonNeg (total - fails), nonNeg fails)
summaryCounts (SumHUnit _ tried errs) =
  (nonNeg (tried - errs), nonNeg errs)
summaryCounts (SumExitOnly 0) = (1, 0)
summaryCounts (SumExitOnly _) = (0, 1)

nonNeg :: Int -> Int
nonNeg n = if n >= 0 then n else 0

-- | SHA-256 (via 'MstgCasHasher', OS crypto, never hand-rolled) of the
-- normalized stdout. Equal normalized outputs hash equal; one flipped
-- character hashes different.
stdoutHashOf :: String -> String
stdoutHashOf s = hashToHex (hashRaw (BC8.pack (normalizeOutput s)))

-- | Lowercased marker scan: first matching bucket wins. Target-leg text
-- is scanned before native-leg text so target-specific failures (undefined
-- symbols, TH splice rejections) classify against the leg that produced
-- them even when both legs emit diagnostics.
classifyLegs :: Maybe LegResult -> Maybe LegResult -> TriageClass
classifyLegs (Just nat) (Just tgt)
  | not (lrTimedOut nat) && not (lrTimedOut tgt)
  , lrExit nat == 0 && lrExit tgt == 0
  , normalizeOutput (lrStdout nat) == normalizeOutput (lrStdout tgt) =
      TriagePass
  -- Failure parity: identical nonzero exits with identical normalized
  -- output are agreement ('TriagePass'), matching 'compareLegs'
  -- 'DiffTestFailureParity'; the @(pass_count, fail_count)@ tuple still
  -- records the failures. Exits must match: the same stdout with
  -- different exits is still a divergence.
  | not (lrTimedOut nat) && not (lrTimedOut tgt)
  , lrExit nat /= 0
  , lrExit nat == lrExit tgt
  , normalizeOutput (lrStdout nat) == normalizeOutput (lrStdout tgt) =
      TriagePass
classifyLegs Nothing _ = TriageCompileFrontend
classifyLegs _ Nothing = TriageCompileFrontend
classifyLegs (Just nat) (Just tgt)
  | lrTimedOut nat || lrTimedOut tgt = TriageAsyncRts
  | hasAny thMarkers targetText = TriageThImpurity
  | hasAny thMarkers nativeText = TriageThImpurity
  | hasAny ffiMarkers targetText = TriageCFfiSymbol
  | hasAny ffiMarkers nativeText = TriageCFfiSymbol
  | hasAny primopMarkers targetText = TriagePrimopSemantics
  | hasAny primopMarkers nativeText = TriagePrimopSemantics
  | hasAny asyncMarkers targetText = TriageAsyncRts
  | hasAny asyncMarkers nativeText = TriageAsyncRts
  | otherwise = TriageOutputDiff
  where
    targetText = lower (lrStdout tgt ++ "\n" ++ lrStderr tgt)
    nativeText = lower (lrStdout nat ++ "\n" ++ lrStderr nat)

lower :: String -> String
lower = map toLower

hasAny :: [String] -> String -> Bool
hasAny markers text = any (`isInfixOf` text) markers

thMarkers :: [String]
thMarkers =
  [ "template haskell"
  , "templatehaskell"
  , "splice"
  , "reify"
  , "quasiquot"
  , "runio"
  , "qadddependentfile"
  , "qaddforeignfilepath"
  ]

ffiMarkers :: [String]
ffiMarkers =
  [ "undefined symbol"
  , "undefined reference"
  , "dlopen"
  , "dlsym"
  , "hsc2hs"
  , "c-sources"
  , "extra-libraries"
  , "pkgconfig-depends"
  , "foreign import"
  , "capiffi"
  , "cannot find -l"
  ]

primopMarkers :: [String]
primopMarkers =
  [ "primop"
  , "unlifted"
  , "bytearray"
  , "addr#"
  , "primitive operation"
  , "alignment"
  , "endianness"
  ]

asyncMarkers :: [String]
asyncMarkers =
  [ "blocked indefinitely"
  , "deadlock"
  , "async exception"
  , "throwto"
  , "mvar"
  , "tvar"
  , "thread killed"
  , "timeout"
  , "timed out"
  ]

-- | Minimal reproducer line: both legs re-run with the fixed seed. Empty
-- for agreement ('TriagePass'); non-empty for every divergence so the
-- failure can be replayed byte-for-byte.
reproducerFor :: String -> String -> String -> DiffComparison -> String
reproducerFor _ _ _ cmp
  | dcClassification cmp == TriagePass = ""
reproducerFor nativeBin targetBin seed _ =
  "native " ++ nativeBin ++ " --quickcheck-seed=" ++ seed ++ " --seed=" ++ seed
    ++ "; target " ++ targetBin ++ " --quickcheck-seed=" ++ seed
    ++ " --seed=" ++ seed

-- | Full Wave 4 comparison: the @(native_rc, target_rc, pass_count,
-- fail_count, stdout_hash, classification)@ tuple with reproducer.
compareDiffTriage
  :: Maybe LegResult -> Maybe LegResult -> String -> String -> String -> DiffComparison
compareDiffTriage nat tgt nativeBin targetBin seed =
  DiffComparison
    { dcNativeRc = fmap lrExit nat
    , dcTargetRc = fmap lrExit tgt
    , dcPassCount = fst counts
    , dcFailCount = snd counts
    , dcStdoutHash = stdoutHashOf hashInput
    , dcClassification = cls
    , dcTimedOut = timedOut
    , dcRepro = reproducerFor nativeBin targetBin seed cmp0
    }
  where
    cls = classifyLegs nat tgt
    timedOut = case (nat, tgt) of
      (Just n, Just t) -> lrTimedOut n || lrTimedOut t
      _ -> False
    counts = case (tgt, nat) of
      (Just t, _) -> summaryCounts (lrSummary t)
      (Nothing, Just n) -> summaryCounts (lrSummary n)
      (Nothing, Nothing) -> (0, 0)
    hashInput = case (tgt, nat) of
      (Just t, _) -> lrStdout t
      (Nothing, Just n) -> lrStdout n
      (Nothing, Nothing) -> ""
    cmp0 =
      DiffComparison
        { dcNativeRc = Nothing
        , dcTargetRc = Nothing
        , dcPassCount = 0
        , dcFailCount = 0
        , dcStdoutHash = ""
        , dcClassification = cls
        , dcTimedOut = False
        , dcRepro = ""
        }

-- | Explicit stanza disposition: kept suites run differentially; pruned
-- suites are recorded with their reason, never silently skipped.
data StanzaDisposition
  = StanzaKept String
  | StanzaPruned String String
  deriving (Eq, Show)

dispositionLabel :: StanzaDisposition -> String
dispositionLabel (StanzaKept _) = "kept"
dispositionLabel (StanzaPruned _ _) = "pruned"

-- | Only @exitcode-stdio-1.0@ suites run under the seeded differential
-- runner. @detailed-0.9@ (needs the Cabal detailed runner) and unknown
-- types are pruned with an explicit reason; the output length always
-- matches the input length so a skip can never go unrecorded.
pruneUnsupported :: [(String, String)] -> [StanzaDisposition]
pruneUnsupported = map pruneOne
  where
    pruneOne (name, ty)
      | "exitcode-stdio-1.0" `isPrefixOf` lower ty = StanzaKept name
      | "detailed" `isPrefixOf` lower ty =
          StanzaPruned name
            ("unsupported test-suite type for differential comparison: "
              ++ ty ++ " (requires Cabal detailed runner)")
      | otherwise =
          StanzaPruned name
            ("unsupported test-suite type for differential comparison: " ++ ty)

-- | Quoted JSON string as a difference list (see Note [B3 Stackage
-- Driver Perf]): O(1) append, byte-identical rendering.
qShowS :: String -> ShowS
qShowS s = ('"' :) . (jsonEscape s ++) . ('"' :)

maybeRcShowS :: Maybe Int -> ShowS
maybeRcShowS Nothing = ("null" ++)
maybeRcShowS (Just n) = (show n ++)

-- | Deterministic JSON report for one differential comparison.
-- Assembled with a single 'ShowS' fold (see Note [B3 Stackage
-- Driver Perf]); output is byte-identical to the old nested '(++)'.
emitDiffComparisonJson :: String -> String -> DiffComparison -> String
emitDiffComparisonJson pkg suite cmp = build ""
  where
    build =
      ("{" ++)
        . ("\"package\":" ++)
        . qShowS pkg
        . (",\"suite\":" ++)
        . qShowS suite
        . (",\"native_rc\":" ++)
        . maybeRcShowS (dcNativeRc cmp)
        . (",\"target_rc\":" ++)
        . maybeRcShowS (dcTargetRc cmp)
        . (",\"pass_count\":" ++)
        . (show (dcPassCount cmp) ++)
        . (",\"fail_count\":" ++)
        . (show (dcFailCount cmp) ++)
        . (",\"stdout_hash\":" ++)
        . qShowS (dcStdoutHash cmp)
        . (",\"classification\":" ++)
        . qShowS (triageLabel (dcClassification cmp))
        . (",\"timed_out\":" ++)
        . ((if dcTimedOut cmp then "true" else "false") ++)
        . (",\"reproducer\":" ++)
        . qShowS (dcRepro cmp)
        . ("}" ++)

-- | One pruned/kept stanza record. Pruned entries carry their reason so
-- unsupported stanzas stay auditable instead of vanishing.
-- Difference-list assembly (see Note [B3 Stackage Driver Perf]).
-- The suite-name separator starts with @,@, never with a second @"@:
-- 'qShowS' already closes the name quote, so a @\",\"@ continuation
-- would emit a stray @\"\",\"@ pair and malformed JSON.
emitDispositionJson :: StanzaDisposition -> String
emitDispositionJson (StanzaKept name) =
  (("{\"suite\":" ++) . qShowS name . (",\"disposition\":\"kept\",\"reason\":\"\"}" ++)) ""
emitDispositionJson (StanzaPruned name reason) =
  (("{\"suite\":" ++) . qShowS name . (",\"disposition\":\"pruned\",\"reason\":" ++) . qShowS reason . ("}" ++)) ""

-- | Deterministic Markdown report: PASS verdict line, the comparison
-- tuple table, the reproducer (divergences only), and the explicit
-- pruned-stanza ledger.
emitDiffTriageMarkdown
  :: String -> String -> DiffComparison -> [StanzaDisposition] -> String
emitDiffTriageMarkdown pkg suite cmp disps =
  unlines
    ( [ "# Stackage Wave 4 Differential Test-Suite Report"
      , ""
      , "Package: " ++ pkg ++ " Suite: " ++ suite
      , verdictLine
      , ""
      , "| native_rc | target_rc | pass_count | fail_count | stdout_hash | classification |"
      , "| --- | --- | --- | --- | --- | --- |"
      , "| " ++ rcLabel (dcNativeRc cmp)
        ++ " | " ++ rcLabel (dcTargetRc cmp)
        ++ " | " ++ show (dcPassCount cmp)
        ++ " | " ++ show (dcFailCount cmp)
        ++ " | " ++ dcStdoutHash cmp
        ++ " | " ++ triageLabel (dcClassification cmp) ++ " |"
      , ""
      , "## Reproducer"
      , ""
      ]
        ++ [reproLine]
        ++ [ ""
             , "## Stanza dispositions"
             , ""
             ]
        ++ dispLines
    )
  where
    verdictLine
      | dcClassification cmp == TriagePass =
          "Verdict: PASS (native and target agree byte-for-byte up to normalization)"
      | otherwise =
          "Verdict: DIVERGED (" ++ triageLabel (dcClassification cmp) ++ ")"
    reproLine
      | null (dcRepro cmp) = "None (legs agree)."
      | otherwise = dcRepro cmp
    rcLabel Nothing = "not-built"
    rcLabel (Just n) = show n
    dispLines
      | null disps = ["(no stanzas recorded)"]
      | otherwise = map dispLine disps
    dispLine (StanzaKept name) = "- " ++ name ++ ": kept"
    dispLine (StanzaPruned name reason) = "- " ++ name ++ ": pruned (" ++ reason ++ ")"
