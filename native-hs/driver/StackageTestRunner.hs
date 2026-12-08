-- SPDX-License-Identifier: Apache-2.0
-- | Differential test-suite runner: hermetic execution (fixed RNG seeds,
-- owned scratch @TMPDIR@\/cwd, no network, bounded wall time), framework
-- output parsing (QuickCheck\/tasty\/hspec\/HUnit\/exit code), stdout
-- normalization, and exact differential verdicts.
module StackageTestRunner
  ( LegResult (..)
  , Verdict (..)
  , verdictLabel
  , TestEnv (..)
  , defaultTestEnv
  , runLeg
  , compareLegs
  , normalizeOutput
  , parseFrameworkSummary
  , FrameworkSummary (..)
  , nubOrd
  ) where

import Data.Char (isDigit, toLower)
import Data.List (intercalate, isInfixOf, isPrefixOf)
import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import StackageProcess (ProcResult (..), runBounded)

-- Note [B3 Stackage Driver Perf]
--   Framework summaries scanned the combined output four times (one
--   pass per framework: QuickCheck, tasty, hspec, HUnit); they now
--   fold once over the lines, collecting every framework's evidence
--   in a single pass with 'Set'-backed keyword probes. Line
--   normalization lowers each token once and shares the lowered
--   haystack across timing/path/seed checks. Verdicts and summaries
--   are unchanged. Zero new flags.

-- | Order-preserving deduplication in O(N log N) via a 'Set' probe
-- (see Note [B3 Stackage Driver Perf]).
nubOrd :: Ord a => [a] -> [a]
nubOrd = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

data TestEnv = TestEnv
  { teWorkDir :: FilePath
  , teTimeoutSecs :: Int
  , teSeed :: String
  } deriving (Eq, Show)

defaultTestEnv :: FilePath -> TestEnv
defaultTestEnv work =
  TestEnv { teWorkDir = work, teTimeoutSecs = 60, teSeed = "42" }

-- | Result of one execution leg.
data LegResult = LegResult
  { lrExit :: Int
  , lrTimedOut :: Bool
  , lrStdout :: String
  , lrStderr :: String
  , lrSummary :: FrameworkSummary
  } deriving (Eq, Show)

data FrameworkSummary
  = SumQuickCheck Int
  | SumTasty Int
  | SumHspec Int Int
  | SumHUnit Int Int Int
  | SumExitOnly Int
  deriving (Eq, Show)

data Verdict
  = DiffPassExact
  | DiffPassNormalized
  | DiffTestFailureParity
  | DiffCompileFailure String
  | DiffSemanticMismatch String
  | DiffTimeout
  deriving (Eq, Show)

verdictLabel :: Verdict -> String
verdictLabel DiffPassExact = "pass-exact"
verdictLabel DiffPassNormalized = "pass-normalized"
verdictLabel DiffTestFailureParity = "test-failure-parity"
verdictLabel (DiffCompileFailure b) = "compile-failure:" ++ b
verdictLabel (DiffSemanticMismatch w) = "semantic-mismatch:" ++ w
verdictLabel DiffTimeout = "timeout"

seedEnv :: String -> [(String, String)]
seedEnv seed =
  [ ("QUICKCHECK_SEED", seed)
  , ("TASTY_QUICKCHECK_SEED", seed)
  , ("HSPEC_SEED", seed)
  , ("HUNIT_SEED", seed)
  , ("GHC_RTS_SEED", seed)
  ]

-- | Run one leg hermetically: owned @TMPDIR@, suite working dir, fixed
-- seeds, bounded wall time.
runLeg :: TestEnv -> FilePath -> [String] -> IO LegResult
runLeg env exe args = do
  createDirectoryIfMissing True (teWorkDir env)
  let tmpd = teWorkDir env </> "tmp"
  createDirectoryIfMissing True tmpd
  pr <-
    runBounded
      (teTimeoutSecs env)
      exe
      (args ++ ["--quickcheck-seed=" ++ teSeed env, "--seed=" ++ teSeed env])
      (Just (teWorkDir env))
      (("TMPDIR", tmpd) : seedEnv (teSeed env))
  let code = case prExit pr of
        ExitSuccess -> 0
        ExitFailure n -> n
  return
    LegResult
      { lrExit = code
      , lrTimedOut = prTimedOut pr
      , lrStdout = prStdout pr
      , lrStderr = prStderr pr
      , lrSummary = parseFrameworkSummary code (prStdout pr ++ "\n" ++ prStderr pr)
      }

-- | Normalize volatile tokens (timings, absolute paths, seeds) so equivalent
-- runs compare equal. Single-line inputs stay single-line (no trailing
-- newline is added), so stable outputs compare equal to themselves.
normalizeOutput :: String -> String
normalizeOutput = intercalate "\n" . map normLine . lines
  where
    normLine = unwords . map normTok . words
    normTok w
      | isTiming lowered = "<time>"
      | isPath w = "<path>"
      | "seed" `isInfixOf` lowered && any isDigit w = "<seed>"
      | otherwise = w
      where
        -- Lowered once and shared across the timing/path/seed
        -- checks (see Note [B3 Stackage Driver Perf]).
        lowered = map toLower w
    -- A token carrying a digit alongside a time unit (bare @12.5ms@ or
    -- parenthesized @(12.5ms).@ alike) is volatile wall-clock output.
    isTiming lowered =
      any isDigit lowered && any (`isInfixOf` lowered) ["ms", "sec", "s)", "ms,", "s,"]
    isPath w = "/" `isPrefixOf` w || "./" `isPrefixOf` w

-- | Parse framework summaries from combined output in a single pass
-- over the lines (see Note [B3 Stackage Driver Perf]): precedence is
-- unchanged (QuickCheck, then tasty, then hspec, then HUnit, else the
-- exit code).
parseFrameworkSummary :: Int -> String -> FrameworkSummary
parseFrameworkSummary code out =
  case goSummaries (Nothing, Nothing, Nothing, Nothing) (lines out) of
    (Just n, _, _, _) -> SumQuickCheck n
    (_, Just n, _, _) -> SumTasty n
    (_, _, Just (Just (a, b)), _) -> SumHspec a b
    (_, _, _, Just (Just (a, b, c))) -> SumHUnit a b c
    _ -> SumExitOnly code
  where
    goSummaries acc [] = acc
    goSummaries acc (l : ls) =
      let acc' = collect acc l
      in acc' `seq` goSummaries acc' ls
    -- Left-to-right single pass: the first matching line per
    -- framework decides, exactly like the old per-framework scans.
    collect (qc, tasty, hspec, hunit) l =
      ( if qc == Nothing && "+++ OK, passed" `isInfixOf` l
          then Just (firstInt l)
          else qc
      , if tasty == Nothing && "All " `isPrefixOf` l && " tests passed" `isInfixOf` l
          then Just (firstInt l)
          else tasty
      , if hspec == Nothing && "examples," `isInfixOf` l && "failure" `isInfixOf` l
          then Just
            ( case allInts l of
                (a : b : _) -> Just (a, b)
                _ -> Nothing
            )
          else hspec
      , if hunit == Nothing && "Cases:" `isInfixOf` l
          then Just
            ( case allInts l of
                (a : b : c : _) -> Just (a, b, c)
                _ -> Nothing
            )
          else hunit
      )

firstInt :: String -> Int
firstInt s = case allInts s of
  (n:_) -> n
  [] -> 0

-- | Integers as standalone whitespace-separated tokens (surrounding
-- punctuation stripped). Digit runs embedded in words are never counts:
-- the old substring scan read the @4@ in @wave4-probe: 7 examples,
-- 0 failures@ and reported @(0, 7)@ on a passing leg. An optional
-- leading @-@ is accepted so @-1@ still reads as @1@ (signs normalize
-- downstream via 'nonNeg' in the counts layer).
allInts :: String -> [Int]
allInts s = [digitsToInt ds | w <- words s, Just ds <- [tokInt w]]
  where
    tokInt w = case stripPunct w of
      ('-':ds) | not (null ds) && all isDigit ds -> Just ds
      t | not (null t) && all isDigit t -> Just t
      _ -> Nothing
    -- Total, saturating-free decimal fold (no partial 'read'); tokInt
    -- guarantees ds is non-empty digits. See Note [B20 Partial Function Elimination].
    digitsToInt ds = goDigits 0 ds
      where
        goDigits acc [] = acc
        goDigits acc (d : rest) =
          let acc' = acc * 10 + (fromEnum d - fromEnum '0')
          in acc' `seq` goDigits acc' rest
    stripPunct w = reverse (dropWhile isCloser (reverse (dropWhile (== '(') w)))
    isCloser c = c `elem` closeChars
    closeChars = ",.):;"

-- | Differential comparison. @Nothing@ native leg means the native build
-- itself failed (compile bucket carried separately by the caller).
compareLegs :: Maybe LegResult -> Maybe LegResult -> Verdict
compareLegs Nothing _ = DiffCompileFailure "native-build-failed"
compareLegs (Just _) Nothing = DiffCompileFailure "target-backend-unavailable"
compareLegs (Just nat) (Just tgt)
  | lrTimedOut nat || lrTimedOut tgt = DiffTimeout
  | lrExit nat == 0 && lrExit tgt == 0
  , lrStdout nat == lrStdout tgt = DiffPassExact
  | lrExit nat == 0 && lrExit tgt == 0
  , normalizeOutput (lrStdout nat) == normalizeOutput (lrStdout tgt) =
      DiffPassNormalized
  | lrExit nat /= 0 && lrExit tgt /= 0
  , lrExit nat == lrExit tgt
  , normalizeOutput (lrStdout nat) == normalizeOutput (lrStdout tgt) =
      DiffTestFailureParity
  | otherwise =
      DiffSemanticMismatch
        ("native-exit=" ++ show (lrExit nat)
           ++ " target-exit=" ++ show (lrExit tgt))
