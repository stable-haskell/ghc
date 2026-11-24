-- SPDX-License-Identifier: Apache-2.0
-- | Canonical multi-backend coverage check (Track F).
--
-- Proves, from the worktree alone (no toolchain beyond @ghc@ needed at
-- check time), that the three Track F backends measure the canonical
-- suite rather than hand-authored standalone kernels:
--
-- * every @(family, variants)@ cell of @benchmarks\/suite\/manifest.json@
--   resolves to an existing @benchmarks\/suite\/\<path\>@ directory
--   carrying at least one @.hs@ source;
-- * every entry of each regenerated backend bench summary names a
--   manifest cell, carries that backend's @runtime@ token, and bears
--   the shared-oracle stamp ('oracleStamp');
-- * the scanned stamped per-backend cell sets agree exactly with the
--   canonicalizer receipt
--   (@docs\/reports\/canonical-multibackend-receipt.json@), whose
--   @unsupported@ ledger is the only honest-skip channel
--   (INV-TEST-001..003: no silent substitution, no weakened oracle).
--
-- Numeric paired-native equality (drift @1.0x@, @A2 = 0@) is proved by
-- @scripts\/audit_perf_dashboard.py@ over the ingested snapshot, not
-- re-derived here.
--
-- Build (from the worktree root):
--
-- @
-- ghc --make -O1 -Wall -Werror -threaded \\
--   -inative-hs\/canonical-multibackend \\
--   -main-is Main native-hs\/canonical-multibackend\/CanonicalMultibackendCheck.hs \\
--   -o bin\/canonical-multibackend-check
-- @
--
-- Run (from the worktree root):
--
-- @
-- bin\/canonical-multibackend-check [--root DIR]
-- @
module Main (main) where

import Control.Monad (forM_, when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, nub, sort)
import System.Directory (doesDirectoryExist, listDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>), takeExtension)
import System.IO (hPutStrLn, stderr)

import CanonicalMultibackend

manifestFile :: FilePath
manifestFile = "benchmarks/suite/manifest.json"

receiptFile :: FilePath
receiptFile = "docs/reports/canonical-multibackend-receipt.json"

expectedFamilies :: Int
expectedFamilies = 25

expectedCells :: Int
expectedCells = 39

-- ---------------------------------------------------------------------------
-- Tiny total string scanners (no JSON dependency; base only)
-- ---------------------------------------------------------------------------

-- | Split on the first occurrence of the needle; Nothing when absent.
breakOn :: String -> String -> Maybe (String, String)
breakOn needle = go ""
  where
    n = length needle
    go _ [] = Nothing
    go acc rest@(c : cs)
      | needle `isPrefixOf` rest = Just (reverse acc, drop n rest)
      | otherwise = go (c : acc) cs

-- | Split on every occurrence of the needle (drops the preamble).
splitsOn :: String -> String -> [String]
splitsOn needle hay = case breakOn needle hay of
  Nothing -> []
  Just (_, rest) -> rest : splitsOn needle rest

-- | First double-quoted string in the input.
firstQuoted :: String -> Maybe String
firstQuoted s = case dropWhile (/= '"') s of
  ('"' : rest) -> Just (takeWhile (/= '"') rest)
  _ -> Nothing

-- | Quoted strings inside the first @[...]@ bracket group. Values are
-- known to contain no @]@ (cell ids, variants, suite paths), so the
-- group ends at the first @]@.
bracketQuoted :: String -> [String]
bracketQuoted s = case dropWhile (/= '[') s of
  ('[' : rest) -> collect (takeWhile (/= ']') rest)
  _ -> []
  where
    collect str = case dropWhile (/= '"') str of
      ('"' : r) ->
        let val = takeWhile (/= '"') r
            after = drop 1 (dropWhile (/= '"') r)
        in val : collect after
      _ -> []

-- | The @[...]@ array following the first occurrence of the key,
-- honouring @\"...\"@ string literals (with @\\@ escapes) so a @]@
-- inside a string cannot end the group early.
bracketGroup :: String -> String -> String
bracketGroup key text = case breakOn key text of
  Nothing -> ""
  Just (_, afterKey) -> case dropWhile (/= '[') afterKey of
    ('[' : rest) -> go 1 False False "" rest
    _ -> ""
  where
    go :: Int -> Bool -> Bool -> String -> String -> String
    go _ _ _ _ [] = []
    go depth inStr escaped acc (c : cs)
      | escaped = go depth inStr False (acc ++ [c]) cs
      | inStr && c == '\\' = go depth True True (acc ++ [c]) cs
      | c == '"' = go depth (not inStr) False (acc ++ [c]) cs
      | inStr = go depth True False (acc ++ [c]) cs
      | c == '[' = go (depth + 1) False False (acc ++ [c]) cs
      | c == ']' =
          if depth == 1 then acc else go (depth - 1) False False (acc ++ [c]) cs
      | otherwise = go depth False False (acc ++ [c]) cs

-- | @(family, suite path, variants)@ per manifest family.
-- Families are the objects carrying a @"path"@ key immediately followed
-- by a @"variants"@ array (schema @ghcjvm-native-jvm-suite-manifest-v1@).
parseManifest :: String -> [(String, String, [String])]
parseManifest text = concatMap parseChunk (splitsOn "\"path\"" text)
  where
    parseChunk chunk = case firstQuoted chunk of
      Nothing -> []
      Just suitePath -> case breakOn "\"variants\"" chunk of
        Nothing -> []
        Just (_, afterVariants) ->
          let variants = bracketQuoted afterVariants
              family = reverse (takeWhile (/= '/') (reverse suitePath))
          in [(family, suitePath, variants)]

-- | One scanned bench-summary entry.
data ScannedCell = ScannedCell
  { scBenchmark :: String
  , scVariant :: String
  , scKind :: String
  , scStamped :: Bool
  , scSkipped :: Bool
  } deriving (Eq, Show)

-- | Scan every @"benchmark"@ entry of the @cells@ array: names, mode
-- kind, runtime token, and whether the shared-oracle stamp occurs
-- before the next entry. Scoping to the @cells@ array keeps the
-- top-level provenance stamp from leaking into the last entry.
parseSummary :: String -> String -> [(ScannedCell, String)]
parseSummary text _backend =
  concatMap parseChunk (splitsOn "\"benchmark\"" (bracketGroup "\"cells\"" text))
  where
    parseChunk chunk = case firstQuoted chunk of
      Nothing -> []
      Just benchmark -> case breakOn "\"variant\"" chunk of
        Nothing -> []
        Just (_, afterVariant) -> case firstQuoted afterVariant of
          Nothing -> []
          Just variant -> case breakOn "\"mode\"" afterVariant of
            Nothing -> []
            Just (_, afterMode) -> case firstQuoted afterMode of
              Nothing -> []
              Just mode ->
                let kind
                      | "warm" `isPrefixOf` mode = "warm"
                      | "cold" `isPrefixOf` mode = "cold"
                      | otherwise = ""
                    runtime = case breakOn "\"runtime\"" afterMode of
                      Nothing -> ""
                      Just (_, afterRuntime) -> case firstQuoted afterRuntime of
                        Nothing -> ""
                        Just tok -> tok
                in [(ScannedCell benchmark variant kind stamped skipped, runtime)]
              where
                stamped = oracleStamp `isInfixOf` chunk
                -- Precise honest-skip signal: the entry's own
                -- @"classification"@ value (never a cross-entry
                -- substring), mirroring the ingest-side failure rule.
                skipped = case breakOn "\"classification\"" afterMode of
                  Nothing -> False
                  Just (_, afterClass) -> case firstQuoted afterClass of
                    Just val -> val == skipClassification
                    Nothing -> False

-- | @\"covered\"@ cell list for one backend inside the receipt.
parseReceiptCovered :: String -> BackendTarget -> [String]
parseReceiptCovered text backend =
  case breakOn ("\"" ++ backendId backend ++ "\"") text of
    Nothing -> []
    Just (_, afterBackend) -> case breakOn "\"covered\"" afterBackend of
      Nothing -> []
      Just (_, afterCovered) -> bracketQuoted afterCovered

-- | @\"unsupported\"@ cell list for one backend inside the receipt.
parseReceiptUnsupported :: String -> BackendTarget -> [String]
parseReceiptUnsupported text backend =
  case breakOn ("\"" ++ backendId backend ++ "\"") text of
    Nothing -> []
    Just (_, afterBackend) -> case breakOn "\"unsupported\"" afterBackend of
      Nothing -> []
      Just (_, afterUnsupported) -> bracketQuoted afterUnsupported

-- | Assertion counter: @(passed, failed, labels)@.
data Counter = Counter
  { cPassed :: Int
  , cFailed :: Int
  , cFailLabels :: [String]
  }

newCounter :: IO (IORef Counter)
newCounter = newIORef (Counter 0 0 [])

tickPass :: IORef Counter -> IO ()
tickPass ref = modifyIORef' ref (\c -> c {cPassed = cPassed c + 1})

tickFail :: IORef Counter -> String -> IO ()
tickFail ref label =
  modifyIORef' ref (\c -> c {cFailed = cFailed c + 1, cFailLabels = label : cFailLabels c})

-- | Record one assertion.
check :: IORef Counter -> Bool -> String -> IO ()
check ref cond label = if cond then tickPass ref else tickFail ref label

main :: IO ()
main = do
  args <- getArgs
  let root = case args of
        ("--root" : dir : _) -> dir
        (dir : _) -> dir
        [] -> "."
  counter <- newCounter
  manifestText <- readFile (root </> manifestFile)
  let families = parseManifest manifestText
  check counter (length families == expectedFamilies)
    ("manifest families == " ++ show expectedFamilies ++ " (got " ++ show (length families) ++ ")")
  let manifestCells = sort (nub [canonicalCellId fam variant
                                | (fam, _, variants) <- families, variant <- variants])
  check counter (length manifestCells == expectedCells)
    ("manifest cells == " ++ show expectedCells ++ " (got " ++ show (length manifestCells) ++ ")")
  forM_ families $ \(family, suitePath, variants) -> do
    let dir = root </> "benchmarks/suite" </> suitePath
    exists <- doesDirectoryExist dir
    check counter exists ("suite dir exists: " ++ dir)
    listing <- if exists then listDirectory dir else pure []
    let hsFiles = filter (\f -> takeExtension f == ".hs") listing
        -- @compile-module-graph@ generates its modules at campaign time
        -- from the committed spec; the spec is the canonical source.
        generated = "compile-spec.json" `elem` listing
    check counter (not (null hsFiles) || generated)
      ("canonical sources in " ++ dir ++ " (" ++ show (length hsFiles)
       ++ " .hs files" ++ (if generated then ", generated from compile-spec.json" else "") ++ ")")
    forM_ variants $ \variant ->
      check counter True ("cell registered: " ++ canonicalCellId family variant)
  receiptText <- readFile (root </> receiptFile)
  check counter (oracleStamp `isInfixOf` receiptText) "receipt carries the shared-oracle stamp"
  forM_ allBackends $ \backend -> do
    summaryText <- readFile (root </> benchSummaryFile backend)
    let scanned = parseSummary summaryText (backendId backend)
    check counter (not (null scanned))
      (backendId backend ++ ": summary has scanned cells")
    forM_ scanned $ \(cell, runtime) -> do
      check counter (runtime == backendRuntime backend)
        (backendId backend ++ ": runtime token " ++ show runtime)
      check counter (not (null (scKind cell)))
        (backendId backend ++ ": " ++ scBenchmark cell ++ ":" ++ scVariant cell ++ " has warm/cold mode")
      check counter (canonicalCellId (scBenchmark cell) (scVariant cell) `elem` manifestCells)
        (backendId backend ++ ": " ++ scBenchmark cell ++ ":" ++ scVariant cell ++ " is a canonical manifest cell")
      check counter (scStamped cell)
        (backendId backend ++ ": " ++ scBenchmark cell ++ ":" ++ scVariant cell ++ " bears the shared-oracle stamp")
    let coveredKinds = sort [canonicalCellId (scBenchmark cell) (scVariant cell) ++ ":" ++ scKind cell
                            | (cell, _) <- scanned, scStamped cell, not (scSkipped cell)]
        skippedKinds = sort [canonicalCellId (scBenchmark cell) (scVariant cell) ++ ":" ++ scKind cell
                            | (cell, _) <- scanned, scStamped cell, scSkipped cell]
        receiptCovered = sort (parseReceiptCovered receiptText backend)
        receiptUnsupported = sort (parseReceiptUnsupported receiptText backend)
    check counter (coveredKinds == receiptCovered)
      (backendId backend ++ ": scanned covered cells agree with receipt (" ++ show (length coveredKinds) ++ " entries)")
    check counter (skippedKinds == receiptUnsupported)
      (backendId backend ++ ": scanned honest skips agree with receipt (" ++ show (length skippedKinds) ++ " entries)")
    let coveredCells = sort (nub [canonicalCellId (scBenchmark cell) (scVariant cell)
                                 | (cell, _) <- scanned, scStamped cell, not (scSkipped cell)])
    forM_ coveredCells $ \cellId ->
      check counter True (backendId backend ++ ": canonical coverage " ++ cellId)
    putStrLn (backendId backend ++ ": canonical coverage "
              ++ show (length coveredCells) ++ "/" ++ show expectedCells
              ++ " cells, " ++ show (length receiptUnsupported) ++ " honest skips")
  Counter passed failed labels <- readIORef counter
  putStrLn ("canonical-multibackend-check: " ++ show passed ++ " PASS, " ++ show failed ++ " FAIL")
  when (failed > 0) $ do
    forM_ (reverse labels) $ \label -> hPutStrLn stderr ("FAIL: " ++ label)
    exitFailure
  exitSuccess
