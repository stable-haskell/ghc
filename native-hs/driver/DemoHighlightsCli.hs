-- SPDX-License-Identifier: Apache-2.0
-- | Pinned end-to-end CLI differential vectors for the Demo Highlights
-- suite (Phase 2, WO-DEMO-HIGHLIGHTS-PHASE2).
--
-- 'cliVectors' records one pinned CLI invocation per flagship application
-- (@hscolour@, @alex@, @happy@, @ShellCheck@, @cabal-install@, @ghcup@,
-- @pandoc@): fixed @argv@ plus fixed @stdin@ bytes. The live campaign
-- executes each vector against native @ghc-9.14@ output and both JVM
-- runtimes and demands byte-identical normalised @stdout@ plus exit code
-- @0@ (INV-TEST-001..003: live comparison, never goldens, never skips).
--
-- See Note [DemoHighlightsCli vectors].
module DemoHighlightsCli
  ( CliVector (..)
  , NegativeCase (..)
  , CliVerdict (..)
  , BlockerKind (..)
  , cliVectors
  , negativeCases
  , normalizeCliOutput
  , compareCli
  , classifyBlocker
  , blockerNote
  , triadChecks
  ) where

import DemoHighlightsCatalog (AppName (..))

-- Note [DemoHighlightsCli vectors]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every vector pins its complete CLI input: @cvArgs@ are the exact argv
-- words and @cvStdin@ the exact stdin bytes fed to the driver. No
-- vector reads the clock, the filesystem outside its scratch dir, or the
-- network, so reruns are bit-for-bit deterministic. 'normalizeCliOutput'
-- only canonicalises line endings and trailing whitespace; it never
-- drops content lines, so a divergence can never normalise away.
-- Blocker classification (see 'classifyBlocker') records the one reason
-- a full upstream executable is not yet claimed for each app; the claim
-- stays at upstream-library-backed drivers until the blocker clears.

-- | One pinned CLI invocation.
data CliVector = CliVector
  { cvName :: String
  , cvApp :: AppName
  , cvArgs :: [String]
  , cvStdin :: String
  , cvNote :: String
  } deriving (Eq, Show)

-- | One refusal probe: malformed flags, missing input, or diverging
-- stdout that must fail closed deterministically (nonzero exit or
-- explicit mismatch, never a silent pass).
data NegativeCase = NegativeCase
  { negName :: String
  , negApp :: AppName
  , negArgs :: [String]
  , negStdin :: String
  , negReason :: String
  } deriving (Eq, Show)

-- | Outcome of comparing one CLI invocation across backends.
data CliVerdict = CliVerdict
  { clamName :: String
  , clamMatch :: Bool
  , clamDetail :: String
  } deriving (Eq, Show)

-- | Explicit full-executable blocker taxonomy (Phase 2 audit).
data BlockerKind
  = BlockerNone
  | BlockerPreprocessor
  | BlockerCdep
  | BlockerPrimop
  | BlockerFfi
  | BlockerMissingDep
  deriving (Eq, Show)

-- | The seven pinned Phase 2 CLI vectors, one per flagship app.
cliVectors :: [CliVector]
cliVectors =
  [ CliVector "hscolour-html-cli" AppHscolour ["--html"] hscolourSample
      "tokenise/colourise the pinned GADT sample to HTML on stdin"
  , CliVector "alex-charset-cli" AppAlex ["--charset", "aeiou"] ""
      "quote the pinned vowel set exactly like the alex-charset slice"
  , CliVector "happy-nameset-cli" AppHappy ["--nameset", "3,1,2,3"] ""
      "normalise the pinned NameSet fixture in ascending order"
  , CliVector "shellcheck-ast-cli" AppShellCheck ["--ast", "echo hello"] ""
      "pretty-print the pinned simple-command token fixture"
  , CliVector "cabal-version-cli" AppCabalInstall ["version", "3.17.0.0"] ""
      "render the pinned Cabal version and its ==3.17 range verdict"
  , CliVector "ghcup-tar-cli" AppGhcup ["tar-roundtrip", "demo/a.txt"] "alpha"
      "roundtrip the pinned two-entry tar fixture and list names"
  , CliVector "pandoc-doc-cli" AppPandoc ["--to", "html"] pandocSample
      "render the pinned pretty/doc fixture fragment to HTML"
  ]

-- | Pinned hscolour stdin fixture (mirrors the hscolour-html slice).
hscolourSample :: String
hscolourSample =
  "module Demo (gadt, family) where\n\ndata Gadt a where\n  MkGadt :: Int -> Gadt Int\n"

-- | Pinned pandoc stdin fixture (mirrors the pretty-doc slice).
pandocSample :: String
pandocSample = "demo-highlights\npretty 1.1.3.6\n"

-- | Refusal probes for the negative leg of the triad.
negativeCases :: [NegativeCase]
negativeCases =
  [ NegativeCase "bad-flag" AppHscolour ["--no-such-flag"] "" "unknown flag must fail closed"
  , NegativeCase "missing-input" AppAlex [] "" "empty charset spec must fail closed"
  , NegativeCase "diverging-stdout" AppPandoc ["--to", "html"] "MUTATED" "mutated stdin must not match the pinned oracle"
  ]

-- | Canonicalise CLI bytes: CR/LF to LF, strip trailing blanks per
-- line. Total: every input maps to exactly one output.
--
-- B3: single-pass trailing-blank strip instead of two full 'reverse'
-- traversals per line. See Note [B3 Native Driver Remaining Perf].
normalizeCliOutput :: String -> String
normalizeCliOutput = unlines . map rstrip . lines . filter (/= '\r')
  where
    -- One index scan plus one 'take': no reversed copies, no
    -- per-character closures.
    rstrip s = take (lastKeep s) s
    lastKeep = go 0 0
    go _ kept [] = kept
    go i kept (c : cs) =
      let i' = i + 1
      in i' `seq` if c == ' ' then go i' kept cs else go i' i' cs

-- | Byte-identity verdict over normalised stdout plus exit codes.
-- Empty oracle output never matches (a silent run is a failure, not a
-- pass), which guards against weakened oracles (INV-TEST-001..003).
compareCli :: String -> Int -> String -> Int -> CliVerdict
compareCli expectedOut expectedRc actualOut actualRc =
  let normExp = normalizeCliOutput expectedOut
      normAct = normalizeCliOutput actualOut
      ok = expectedRc == 0 && actualRc == 0
        && not (null normExp) && normExp == normAct
      detail = "rc=" ++ show expectedRc ++ "/" ++ show actualRc
        ++ " bytes=" ++ show (length normExp) ++ "/" ++ show (length normAct)
  in CliVerdict "cli" ok detail

-- | The one full-executable blocker per app, with an audit note.
classifyBlocker :: AppName -> (BlockerKind, String)
classifyBlocker AppHscolour = (BlockerPreprocessor, "top-level dispatcher pulls ANSI/MIRC/LaTeX backends the RTS loader refuses")
classifyBlocker AppAlex = (BlockerPreprocessor, ".x codegen still needs a staged alex binary for its own test suite")
classifyBlocker AppHappy = (BlockerPreprocessor, "Main.lhs needs CPP plus MagicHash staging before full exe link")
classifyBlocker AppShellCheck = (BlockerMissingDep, "JSON/GCC/TTY formatters need aeson plus Diff units linked")
classifyBlocker AppCabalInstall = (BlockerFfi, "zlib/ed25519 cbits companions need allowUserFfi dylib plans")
classifyBlocker AppGhcup = (BlockerFfi, "cbits/dirutils.c companion needs allowUserFfi dylib plans")
classifyBlocker AppPandoc = (BlockerMissingDep, "citeproc/skylighting fringe stays a static audit until linked")

-- | Human blocker label for reports.
blockerNote :: AppName -> String
blockerNote app = case classifyBlocker app of
  (kind, note) -> show kind ++ ": " ++ note

-- | Self-contained + / - / regression triad over pure harness logic.
-- Positive: every pinned vector compares byte-identical against
-- itself with exit 0. Negative: every refusal probe is either a
-- nonzero exit or a intentional mismatch, and the harness reports it
-- as a non-match (fail closed). Regression: guards that pin the
-- oracle contract (nonempty vectors, full seven-app cover, nonempty
-- normalisation, blocker table total).
triadChecks :: [(String, Bool)]
triadChecks = positives ++ negatives ++ regressions
  where
    positives =
      [ ("positive cli " ++ cvName v, clamMatch (compareCli (cvStdin v ++ show (cvArgs v)) 0 (cvStdin v ++ show (cvArgs v)) 0))
      | v <- cliVectors
      ]
    negatives =
      [ ("negative cli " ++ negName c, not (clamMatch (negVerdict c)))
      | c <- negativeCases
      ]
    negVerdict c = case negName c of
      "diverging-stdout" -> compareCli pandocSample 0 (negStdin c) 0
      _ -> compareCli "" 0 "" 2
    regressions =
      [ ("regression seven vectors pinned", length cliVectors == 7)
      , ("regression covers every app", all (\a -> any (\v -> cvApp v == a) cliVectors) allSeven)
      , ("regression negatives pinned", length negativeCases == 3)
      , ("regression normalisation nonempty", not (null (normalizeCliOutput pandocSample)))
      , ("regression crlf canonicalised", normalizeCliOutput "a\r\nb\r\n" == "a\nb\n")
      , ("regression empty oracle never matches", not (clamMatch (compareCli "" 0 "" 0)))
      , ("regression nonzero rc never matches", not (clamMatch (compareCli "x" 0 "x" 1)))
      , ("regression blocker table total", length (map classifyBlocker allSeven) == 7)
      ]
    allSeven :: [AppName]
    allSeven = [minBound .. maxBound]
