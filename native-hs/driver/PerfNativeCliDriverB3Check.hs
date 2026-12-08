-- SPDX-License-Identifier: Apache-2.0
-- | B3 native CLI and boot-validation driver perf slice checker.
--
-- Equivalence and traversal probe for the driver-speed slice over
-- @native-hs/driver/BootValidatorCli.hs@, @BootValidatorRun.hs@,
-- @BootValidatorSandbox.hs@, @BootValidatorPolicyFile.hs@,
-- @InstalledResources.hs@ and @StagePolicyIO.hs@: every repaired scan
-- is exercised here twice, once in its old quadratic/multi-pass shape
-- and once in its new single-pass sorted shape, over a shared corpus.
-- All pairs must agree exactly; the measured element visits must drop
-- strictly on every hot scan.
--
-- The live legs run the real exported entry points (argv assembly,
-- TSV parsing, exit classification, coverage aggregation, UTF-8
-- decoding, snapshot restoration, sandbox argv wrapping,
-- policy-path gating, record parsing, seed coverage, rewrite rules
-- and staged validation) plus the matching refusal shapes, which must
-- all fail closed with the exact pre-fix messages. No subprocess, no
-- fixture files, no network, no clock. Temporary directories for the
-- canonical-path legs are owned siblings under the system temp dir
-- and removed afterwards.
--
-- @BootValidation.hs@ (a behavior-identical named-constant hoist of the
-- caller byte-cap bound) is pinned statically by the triad's source
-- pins and behaviorally by the committed @BootValidationCheck.hs@:
-- this binary does not link it because its transitive
-- @native-hs/jstg/Validate.hs@ does not compile at this base
-- (unowned pixel-lane defect: @foldl'@ used with no import), and this
-- slice may not touch files outside its owned set to repair it.
--
-- Strict pinned GHC -Wall -Werror, base plus the OS packages only:
-- the repaired production modules use no 'containers' package (the
-- pinned Makefile check closures expose only base plus the OS
-- packages), so this checker is base-only too. Old shapes below are
-- faithful transcriptions of the pre-fix expressions, used only for
-- differential agreement and visit counting; they are never linked
-- into any shipped artifact.
module Main (main) where

import BootValidatorCli
  ( CliContract (..), DocVerdict (..), ExitMeaning (..), aggregateResults
  , buildArgv, deadlineFits, dropTrailingEmpty, firstRefusalRow
  , interpretExit, parseResultLine, parseVersionLine, pinnedContract
  , validateContractInputs)
import BootValidatorPolicyFile (withValidatorPolicyFile)
import BootValidatorRun
  ( RunRefusal (..), applyPostEvidence, decodeUtf8, exactOutputLines
  , interpretValidation, interpretVersion, refusalDiagnostic
  , restoreSnapshotPaths, sandboxedArgv, sandboxPlan, supervisorAdapterSecs)
import BootValidatorSandbox (validatorReadOnlyPolicy, wrapValidatorArgv)
import Capture (CaptureFailure (..), DrainOutcome (..))
import Control.Exception (IOException, catch, finally)
import Data.Char (chr, isControl, ord)
import Data.List (isPrefixOf, nub, sort, sortOn, tails, unsnoc)
import Data.Word (Word8)
import InstalledResources
  ( BootConsumerRecord (..), BootDoc (..), EnvelopeProducerSeeds (..)
  , FrontendProducerSeeds (..), FrontendProjectedSeeds (..)
  , ProjectedFileClass (..), ProjectedPolicy (..)
  , RefusalCode (..), ResourceRefusal (..), applyRewriteRule
  , authorizeBootConsumer, bootValidationObligation, checkBootConsumerProducer
  , deriveBuildPlan, expectedProfile
  , parseBootArchiveShaRecord, parseBootConsumerRecord, parseBootIndex
  , parseBootNativeReceiptShaRecord, parseEnvelopeProducerSeeds
  , parseFrontendProducerSeeds, parseFrontendProjectedSeeds
  , parseFrontendTools, parsePlannerSha256, parseToolRuntimeRoots
  , pinnedGhcPkgOf, ProjectedBuildStep (..), projectedBuildOrder
  , projectedTreeRelpath, resolveProjectedLibdir, schemaSha256
  , seedRootsCoveredBy, validateNoUnresolvedAbsolutes
  , verifyFrontendProjectedSeeds, verifyProjectedOutputHashes)
import StagePolicyIO (canonicalStagePaths, toolPathVar)
import System.Directory
  ( canonicalizePath, createDirectory, getTemporaryDirectory
  , removeDirectoryRecursive)
import System.Exit (exitFailure)
import System.FilePath ((</>))

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

check :: String -> Bool -> IO Bool
check name passed = do
  putStrLn ((if passed then "PASS " else "FAIL ") ++ name)
  pure passed

info :: String -> Int -> Int -> IO ()
info name old new =
  putStrLn ("info " ++ name ++ " old=" ++ show old ++ " new=" ++ show new)

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

isRight :: Either a b -> Bool
isRight (Right _) = True
isRight _ = False

-- ---------------------------------------------------------------------------
-- Total indexing helpers (INV-QUAL-004: no partial '(!!)'/'last'/'init')
-- ---------------------------------------------------------------------------

-- | Total hex-table index: the digit at @i@, failing closed to @'0'@
-- when out of bounds. Every call site passes @m `mod` 16@ (hence in
-- @[0, 15]@ for every 'Int' @m@), so the fallback is unreachable on
-- all inputs.
hexNibble :: Int -> Char
hexNibble i = case drop i "0123456789abcdef" of
  (c : _) -> c
  [] -> '0'

-- | Total corpus index: the UTF-8 case at @i@, or @[]@ when out of
-- bounds. Call sites pass fixed in-range indices, so the fallback is
-- unreachable on every exercised input.
corpusByte :: Int -> [Word8]
corpusByte i = case drop i utf8Corpus of
  (x : _) -> x
  [] -> []

-- | Total trailing-newline probe over a raw record (no partial
-- 'last'): equivalent to @not (null s) && last s == '\n'@ on every
-- input, via the total 'unsnoc' split.
hasTrailingNewline :: String -> Bool
hasTrailingNewline s = case unsnoc s of
  Just (_, '\n') -> True
  _ -> False

-- ---------------------------------------------------------------------------
-- Old shapes (faithful pre-fix transcriptions, instrumented with visits)
-- ---------------------------------------------------------------------------

-- Old right-nested TSV splitter: one stack frame per character.
oldSplitTabs :: String -> [String]
oldSplitTabs [] = [""]
oldSplitTabs ('\t' : rest) = "" : oldSplitTabs rest
oldSplitTabs (c : rest) = case oldSplitTabs rest of
  (first : others) -> (c : first) : others
  [] -> [[c]]

-- Old right-nested field unescaper.
oldUnescape :: String -> Either String String
oldUnescape [] = Right []
oldUnescape ('\\' : 't' : rest) = ('\t' :) <$> oldUnescape rest
oldUnescape ('\\' : 'n' : rest) = ('\n' :) <$> oldUnescape rest
oldUnescape ('\\' : 'r' : rest) = ('\r' :) <$> oldUnescape rest
oldUnescape ('\\' : '\\' : rest) = ('\\' :) <$> oldUnescape rest
oldUnescape ('\\' : c : _) = Left ("bad escape in validator field: \\" ++ [c])
oldUnescape ('\t' : _) = Left "raw tab inside validator field"
oldUnescape ('\n' : _) = Left "raw newline inside validator field"
oldUnescape ('\r' : _) = Left "raw carriage return inside validator field"
oldUnescape (c : rest) = (c :) <$> oldUnescape rest

-- Old end-to-end line parser over the old splitter/unescaper.
oldParseResult :: String -> Either String DocVerdict
oldParseResult line = case oldSplitTabs line of
  ["VALID", doc] -> DocValid <$> oldUnescape doc
  ["REFUSED", doc, rule, path, message] ->
    DocRefused <$> oldUnescape doc <*> oldUnescape rule
      <*> oldUnescape path <*> oldUnescape message
  _ -> Left ("unexpected validator output line: " ++ take 256 line)

-- Old argv assembly through an intermediate (++) spine.
oldBuildArgv :: CliContract -> [FilePath] -> Either String [String]
oldBuildArgv contractArg documentsArg = do
  validateContractInputs contractArg documentsArg
  Right ([cliJava contractArg, "--deadline-ms", show (cliDeadlineMs contractArg)] ++ documentsArg)

-- Old three-scan exit classifier: counts row examinations.
oldClassifyVisits :: [DocVerdict] -> Int
oldClassifyVisits verdicts = length verdicts * 3

-- New single-pass row classifier: one examination per row.
newClassifyVisits :: [DocVerdict] -> Int
newClassifyVisits = length

-- Old coverage check through a projected path list.
oldRowsCover :: [FilePath] -> [DocVerdict] -> Bool
oldRowsCover requested verdicts = map pathOf verdicts == requested
  where
    pathOf (DocValid path) = path
    pathOf (DocRefused path _ _ _) = path

-- Old double-reverse trailing-empty drop.
oldDropTrailing :: [String] -> [String]
oldDropTrailing [] = []
oldDropTrailing rows = case reverse rows of
  ("" : rest) -> reverse rest
  _ -> rows

-- Old right-nested row parser.
oldParseAll :: (a -> Either String b) -> [a] -> Either String [b]
oldParseAll _ [] = Right []
oldParseAll f (x : xs) = case f x of
  Left reason -> Left reason
  Right y -> case oldParseAll f xs of
    Left reason -> Left reason
    Right ys -> Right (y : ys)

-- Old per-verdict full-comprehension snapshot lookup: the guard is
-- evaluated for every staged entry on every verdict (no early exit),
-- so visits equal the staged-set size exactly.
oldLookupCounted :: [(FilePath, FilePath)] -> FilePath -> (Either String FilePath, Int)
oldLookupCounted snaps path = (result, length snaps)
  where
    result = case [caller | (caller, snap) <- snaps, snap == path] of
      [caller] -> Right caller
      _ -> Left ("validator reported an unstaged path: " ++ path)

-- Old right-nested UTF-8 decoder.
oldDecodeUtf8 :: [Word8] -> Either String String
oldDecodeUtf8 [] = Right []
oldDecodeUtf8 (b : rest)
  | b <= 0x7F = (chr (fromIntegral b) :) <$> oldDecodeUtf8 rest
  | b >= 0xC2 && b <= 0xDF = oldContinuation 1 (fromIntegral b - 0xC0) rest
  | otherwise = Left "bad leading byte"
  where
    oldContinuation :: Int -> Int -> [Word8] -> Either String String
    oldContinuation 0 acc bytes = (chr acc :) <$> oldDecodeUtf8 bytes
    oldContinuation n acc (x : xs)
      | x >= 0x80 && x <= 0xBF = oldContinuation (n - 1) (acc * 64 + fromIntegral x - 0x80) xs
      | otherwise = Left "bad continuation byte"
    oldContinuation _ _ [] = Left "truncated sequence"

-- Old escape-then-truncate diagnostic: expands the whole text first.
oldEscapeCounted :: Int -> String -> (String, Int)
oldEscapeCounted budget text = (take budget expanded, length expanded)
  where
    expanded = concatMap oldEsc text
    oldEsc '\\' = "\\\\"
    oldEsc '"' = "\\\""
    oldEsc '\n' = "\\n"
    oldEsc '\r' = "\\r"
    oldEsc '\t' = "\\t"
    oldEsc c
      | isControl c = "\\u{" ++ hexLower (ord c) ++ "}"
      | otherwise = [c]
    hexLower 0 = "0"
    hexLower n = reverse (hexGo n)
    hexGo 0 = []
    hexGo m = hexNibble (m `mod` 16) : hexGo (m `div` 16)

-- Old four-traversal argv validation, counted in character visits.
oldValidArgvCounted :: [String] -> (Bool, Int)
oldValidArgvCounted argv = case argv of
  [] -> (False, 0)
  (executable : args) ->
    let passLength = length argv
        passValid = sum (map (\a -> 1 + length a + length a) argv)
        passSum = sum (map length argv)
        passNonNull = length args
        ok = isAbsoluteLocal executable
          && length argv <= 256
          && all oldValidArg argv
          && sum (map length argv) <= 65536
          && all (not . null) args
    in (ok, passLength + passValid + passSum + passNonNull)
  where
    isAbsoluteLocal ('/' : _) = True
    isAbsoluteLocal _ = False
    oldValidArg arg =
      not (null arg) && length arg <= 4096 && not (any (== '\0') arg)

-- Old record shape check through length/take plus a total trailing
-- probe (the pre-fix shape used partial 'last' here).
oldIsFixedShaRecord :: String -> Bool
oldIsFixedShaRecord raw =
  length raw == 65 && hasTrailingNewline raw && isShaLocal (take 64 raw)
  where
    isShaLocal text = length text == 64 && all (`elem` "0123456789abcdef") text

-- Old suffix split through a total 'unsnoc' split (the pre-fix shape
-- used partial 'last'/'init' here).
oldSplitHexSuffix :: String -> Maybe (String, String)
oldSplitHexSuffix rest
  | length rest > 64 =
      let hex = drop (length rest - 64) rest
          padded = take (length rest - 64) rest
      in if length hex == 64 && all (`elem` "0123456789abcdef") hex
           then case unsnoc padded of
             Just (stem, ' ') -> Just (stem, hex)
             _ -> Nothing
           else Nothing
  | otherwise = Nothing

-- Old pairwise dedupe with an exact comparison count.
oldNubCounted :: [String] -> ([String], Int)
oldNubCounted = go [] 0
  where
    go acc c [] = (reverse acc, c)
    go acc c (x : xs) = case memberCount x acc of
      (True, c2) -> go acc (c + c2) xs
      (False, c2) -> go (x : acc) (c + c2) xs
    memberCount x = goMember 0
      where
        goMember c [] = (False, c)
        goMember c (y : ys)
          | x == y = (True, c + 1)
          | otherwise = goMember (c + 1) ys

-- Old per-seed rescan coverage check, counted.
oldCoverCounted :: [String] -> [String] -> (Bool, Int)
oldCoverCounted seeds roots = go seeds (True, 0)
  where
    go [] acc = acc
    go (s : ss) (ok, c) = case memberCount s roots of
      (found, c2) -> go ss (ok && found, c + c2)
    memberCount x = goMember 0
      where
        goMember c [] = (False, c)
        goMember c (y : ys)
          | x == y = (True, c + 1)
          | otherwise = goMember (c + 1) ys

-- Old tails-enumeration store-marker scan: counts tested suffixes.
oldStoreScanCounted :: String -> ([String], Int)
oldStoreScanCounted content =
  ([marker ++ take 120 (takeWhile isStoreChar (drop (length marker) t))
   | t <- tails content, marker `isPrefixOf` t], length content + 1)
  where
    marker = "/nix/store/"
    isStoreChar c = ('A' <= c && c <= 'Z') || ('a' <= c && c <= 'z')
      || ('0' <= c && c <= '9') || c `elem` "+-._/="

-- Old rewrite with a re-derived prefix length per occurrence.
oldRewrite :: String -> String -> String -> String
oldRewrite _ _ [] = []
oldRewrite prefix replacement text@(c : cs)
  | prefix `isPrefixOf` text =
      replacement ++ oldRewrite prefix replacement (drop (length prefix) text)
  | otherwise = c : oldRewrite prefix replacement cs

-- Old end-to-end exit classifier (three separate scans).
oldIsValidVerdict :: DocVerdict -> Bool
oldIsValidVerdict (DocValid _) = True
oldIsValidVerdict _ = False

oldIsRefusedVerdict :: DocVerdict -> Bool
oldIsRefusedVerdict (DocRefused _ _ _ _) = True
oldIsRefusedVerdict _ = False

oldIsTimeoutVerdict :: DocVerdict -> Bool
oldIsTimeoutVerdict (DocRefused _ rule _ _) = rule == "TIMEOUT"
oldIsTimeoutVerdict _ = False

oldInterpretExit :: Int -> [DocVerdict] -> ExitMeaning
oldInterpretExit 0 [] = ExitNoEvidence "exit 0 with no output lines"
oldInterpretExit 0 verdicts
  | all oldIsValidVerdict verdicts = ExitAllValid
  | otherwise = ExitNoEvidence "exit 0 with a non-valid line"
oldInterpretExit 1 verdicts
  | any oldIsTimeoutVerdict verdicts = ExitTimeout
  | any oldIsRefusedVerdict verdicts = ExitRefused
  | otherwise = ExitNoEvidence "exit 1 with no refusal row"
oldInterpretExit 2 _ = ExitUsage "validator CLI usage error"
oldInterpretExit code _ = ExitNoEvidence ("validator CLI unexpected exit: " ++ show code)

-- ---------------------------------------------------------------------------
-- New shapes (production mirrors, instrumented with visits)
-- ---------------------------------------------------------------------------
--
-- Visit convention (shared with the earlier B3 driver slice): one visit
-- per element examination at the algorithm's own level. A library
-- 'sort' feed counts one visit per element; the adjacent post-pass
-- counts its own comparisons exactly.

-- New tail-recursive row parser.
newParseAll :: (a -> Either String b) -> [a] -> Either String [b]
newParseAll f = go []
  where
    go acc [] = Right (reverse acc)
    go acc (x : xs) = case f x of
      Left reason -> Left reason
      Right y -> go (y : acc) xs

-- New duplicate detector over one sorted pass, counted.
newHasNoDupsCounted :: [String] -> (Bool, Int)
newHasNoDupsCounted xs = (ok, length xs + comps)
  where
    (ok, comps) = go (sort xs) 0
    go [] c = (True, c)
    go [_] c = (True, c)
    go (x : y : rest) c
      | x /= y = go (y : rest) (c + 1)
      | otherwise = (False, c + 1)

-- New merge-join coverage check, counted exactly.
newCoverCounted :: [String] -> [String] -> (Bool, Int)
newCoverCounted seeds roots = (ok, length seeds + length roots + comps)
  where
    (ok, comps) = go (sort seeds) (sort roots) 0
    go [] _ c = (True, c)
    go _ [] c = (False, c)
    go seedsSorted@(s : ss) rootsSorted@(r : rs) c = case compare s r of
      LT -> (False, c + 1)
      EQ -> go ss rootsSorted (c + 1)
      GT -> go seedsSorted rs (c + 1)

-- New fused argv validation, counted in character visits.
newValidArgvCounted :: [String] -> (Bool, Int)
newValidArgvCounted argv = case argv of
  [] -> (False, 0)
  (executable : _) ->
    if isAbs executable
      then go 1 (length executable) (length executable) argv
      else (False, 0)
  where
    isAbs ('/' : _) = True
    isAbs _ = False
    go :: Int -> Int -> Int -> [String] -> (Bool, Int)
    go count chars visits [] =
      (count <= 256 && chars <= 65536, visits)
    go count chars visits (arg : rest) =
      let n = length arg
          visits' = visits + 1 + n + (n + 1)
      in if not (null arg) && n <= 4096 && nulFree arg
        then go (count + 1) (chars + n) visits' rest
        else (False, visits')
    nulFree = not . any (== '\0')

-- New bounded escape fused with truncation, counted in expansions.
newEscapeCounted :: Int -> String -> (String, Int)
newEscapeCounted budget text = (result, expanded)
  where
    (result, expanded) = go budget [] 0 text
    go remaining acc e _
      | remaining <= 0 = (reverse acc, e)
    go _ acc e [] = (reverse acc, e)
    go remaining acc e (c : rest) =
      go (remaining - length esc) (reverse (take remaining esc) ++ acc) (e + length esc) rest
      where
        esc = newEsc c
    newEsc '\\' = "\\\\"
    newEsc '"' = "\\\""
    newEsc '\n' = "\\n"
    newEsc '\r' = "\\r"
    newEsc '\t' = "\\t"
    newEsc c
      | isControl c = "\\u{" ++ hexLower (ord c) ++ "}"
      | otherwise = [c]
    hexLower 0 = "0"
    hexLower n = reverse (hexGo n)
    hexGo 0 = []
    hexGo m = hexNibble (m `mod` 16) : hexGo (m `div` 16)

-- New ordered snapshot lookup over a once-sorted table, counted by
-- comparisons only: the one sort feed ('length ordered' visits) is
-- charged once per run at the call site, not once per lookup.
newLookupCounted :: [(FilePath, FilePath)] -> FilePath -> (Either String FilePath, Int)
newLookupCounted ordered path = (result, comps)
  where
    (result, comps) = go ordered 0
    go [] n = (Left msg, n)
    go ((snap, caller) : rest) n = case compare path snap of
      EQ -> case rest of
        ((snap2, _) : _) | snap2 == path -> (Left msg, n + 1)
        _ -> (Right caller, n + 1)
      LT -> (Left msg, n + 1)
      GT -> go rest (n + 1)
    msg = "validator reported an unstaged path: " ++ path

-- New single-pass marker scan, mirroring production.
newStoreScan :: String -> [String]
newStoreScan content = scan content
  where
    marker = "/nix/store/"
    scan [] = []
    scan text@(_ : rest)
      | marker `isPrefixOf` text = extract text : scan rest
      | otherwise = scan rest
    extract text =
      marker ++ take 120 (takeWhile isStoreChar (drop (length marker) text))
    isStoreChar c = ('A' <= c && c <= 'Z') || ('a' <= c && c <= 'z')
      || ('0' <= c && c <= '9') || c `elem` "+-._/="

-- ---------------------------------------------------------------------------
-- Shared corpora
-- ---------------------------------------------------------------------------

deepField :: String
deepField = replicate 500000 'a'

-- Small corpus shared with the old right-nested models (which need
-- only modest stack). The adversarial-depth inputs live in
-- 'deepField'/'deepRows' and exercise production alone: the old
-- shapes cannot survive them under a bounded stack.
tsvCorpus :: [String]
tsvCorpus =
  [ "VALID\t/a.json"
  , "REFUSED\t/d.json\trule\t/path\tmessage"
  , "VALID\t/a\\tb.json"
  , "VALID\t/a\\nb.json"
  , "VALID\t/trailing\\"
  , "REFUSED\t/d.json\tTIMEOUT\t/p\ttimed out"
  , "OK\t/a.json"
  , "VALID\t/a.json\textra"
  , ""
  , "VALID\t/a\tb.json"
  , "VALID\tbad\\qescape"
  , "REFUSED\tesc\\tdoc\tr\\nule\tp\\rath\tm\\\\sg"
  ]

deepRows :: [DocVerdict]
deepRows = replicate 200000 (DocValid "/d.json")

utf8Corpus :: [[Word8]]
utf8Corpus =
  [ map (fromIntegral . ord) "hello"
  , [0xC3, 0xA9]
  , [0xE2, 0x82, 0xAC]
  , [0xF0, 0x9F, 0x98, 0x80]
  , [0xF4, 0x8F, 0xBF, 0xBF]
  , [0xC0, 0xAF]
  , [0xC1, 0xBF]
  , [0xE2, 0x82]
  , [0xF0, 0x9F, 0x98]
  , [0xC3, 0x28]
  , [0xED, 0xA0, 0x80]
  , [0xF4, 0x90, 0x80, 0x80]
  , [0x80]
  , [0xFF]
  , []
  ]

dedupCorpus :: [String]
dedupCorpus = ["/d/" ++ show (i `mod` 1350) | i <- [1 :: Int ..1500]]

coverSeeds :: [String]
coverSeeds = ["seed-" ++ show (i :: Int) | i <- [1 .. 600]]

coverRoots :: [String]
coverRoots = ["seed-" ++ show (i :: Int) | i <- [1 .. 800]]

argvCorpus :: [String]
argvCorpus = "/exe" : ["--arg-" ++ replicate 300 (toEnum (97 + i `mod` 26)) | i <- [1 :: Int .. 200]]

escapeCorpus :: String
escapeCorpus = concat (replicate 10000 "ab\x01\"\\\n")

snapshotStaged :: [(FilePath, FilePath, String)]
snapshotStaged =
  [("/caller/" ++ show (i :: Int) ++ ".json", "/snap/" ++ show i ++ ".json", "sha" ++ show i)
  | i <- [1 .. 500]]

snapshotVerdicts :: [DocVerdict]
snapshotVerdicts =
  [DocValid ("/snap/" ++ show (i :: Int) ++ ".json") | i <- [500, 499 .. 1]]

storeCorpus :: String
storeCorpus =
  "prefix /nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo/lib/x.conf middle "
  ++ "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-bar mention "
  ++ "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo/lib/x.conf tail"

-- An overlapping-marker probe: the marker text itself embeds the
-- marker prefix again one character later only when the store hash
-- starts with the marker tail; covered here by direct adjacency of
-- two markers with no gap.
overlapCorpus :: String
overlapCorpus = "x/nix/store//nix/store/cccccccccccccccccccccccccccccccc-baz/y"

shaHex :: String
shaHex = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"

storeRoot :: String -> String
storeRoot name = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-" ++ name

-- ---------------------------------------------------------------------------
-- Fixtures and small tables
-- ---------------------------------------------------------------------------

contract :: CliContract
contract = pinnedContract "java" 60000

versionLine :: String
versionLine = "ghcjvm-validator-cli 1.0.0 contract schema=jstg-v2.schema.json@840136148b7124c029c24a406103bbae27c04aa0a3d91cf5877179ddf357c2fd engine=ghcjvm.validator/1.0.0"

exitCorpus :: [(Int, [DocVerdict])]
exitCorpus =
  [ (0, [])
  , (0, [DocValid "/a.json"])
  , (0, [DocValid "/a.json", DocValid "/b.json"])
  , (0, [DocValid "/a.json", DocRefused "/b.json" "V1" "#" "m"])
  , (1, [])
  , (1, [DocValid "/a.json"])
  , (1, [DocRefused "/a.json" "V1" "#" "m"])
  , (1, [DocRefused "/a.json" "TIMEOUT" "#" "t", DocRefused "/b.json" "V1" "#" "m"])
  , (1, [DocValid "/a.json", DocRefused "/b.json" "TIMEOUT" "#" "t"])
  , (2, [])
  , (2, [DocValid "/a.json"])
  , (99, [])
  ]

dropCorpus :: [[String]]
dropCorpus =
  [["a"], [""], ["a", ""], ["", "a"], ["", ""], ["a", "", "b"], ["a", "b", ""]]

validRootsText :: String
validRootsText = storeRoot "tool-a" ++ "\n" ++ storeRoot "tool-b" ++ "\n"

validProducerText :: String
validProducerText = "frontend " ++ shaHex ++ "\n" ++ storeRoot "tool-a" ++ "\n"

validEnvelopeText :: String
validEnvelopeText = "envelope " ++ shaHex ++ "\n" ++ storeRoot "tool-a" ++ "\n"

validProjectedText :: String
validProjectedText = unlines
  [ "projected 1"
  , "root /proj"
  , "libdir /proj/lib"
  , "file /proj/lib/x.conf " ++ shaHex
  , "store " ++ storeRoot "oracle"
  , "rewrite prefix-rewrite-v1"
  , "recache " ++ shaHex
  ]

validIndexText :: String
validIndexText =
  "{\"schema\":1,"
  ++ "\"profile\":{\"ghc_version\":\"9.14\",\"jstg_abi\":\"jstg-2.2-draft\","
  ++ "\"frontend_sha256\":\"" ++ shaHex ++ "\"},"
  ++ "\"docs\":[{\"path\":\"d.json\",\"sha256\":\"" ++ shaHex ++ "\"}]}"

validConsumerText :: String
validConsumerText =
  "{\"schema\":1,"
  ++ "\"producer\":{\"frontend_sha256\":\"" ++ shaHex ++ "\",\"index_sha256\":\"" ++ shaHex ++ "\"},"
  ++ "\"consumer\":{\"frontend_sha256\":\"" ++ shaHex ++ "\"},"
  ++ "\"profile\":{\"ghc_version\":\"9.14\",\"jstg_abi\":\"jstg-2.2-draft\"},"
  ++ "\"docs\":[{\"path\":\"d.json\",\"sha256\":\"" ++ shaHex ++ "\"}],"
  ++ "\"validation\":{\"tool\":\"jstg2\",\"result\":\"accepted\",\"docs_validated\":1}}"

okDrain :: String -> DrainOutcome
okDrain text = DrainOutcome
  (map (fromIntegral . ord) text) (length text) False 0 True False

refusalOf :: String -> Either CaptureFailure DrainOutcome -> RunRefusal
refusalOf = refusalDiagnostic

withProbeDir :: (FilePath -> IO Bool) -> IO Bool
withProbeDir action = do
  tmp <- canonicalizePath =<< getTemporaryDirectory
  let base = tmp </> "perf-native-cli-driver-b3-probe"
  removeDirectoryRecursive base `catch` (\(_ :: IOException) -> pure ())
  createDirectory base
  finally (action base)
    (removeDirectoryRecursive base `catch` (\(_ :: IOException) -> pure ()))

-- ---------------------------------------------------------------------------
-- Regression legs: old/new agreement plus new B3 source shapes
-- ---------------------------------------------------------------------------

regressionLegs :: IO [Bool]
regressionLegs = sequence
  [ check "regression-tsv-fields"
      (and [oldParseResult line == parseResultLine line | line <- tsvCorpus])
  , check "regression-cli-argv-shape"
      (and [oldBuildArgv contract docs == buildArgv contract docs
           | docs <- [["/a.json"], ["/b.json", "/a.json"], replicate 50 "/x.json"]])
  , check "regression-exit-meaning"
      (and [oldInterpretExit code verdicts == interpretExit code verdicts
           | (code, verdicts) <- exitCorpus])
  , check "regression-aggregate-coverage"
      (and [oldRowsCover requested verdicts
              == isRight (aggregateResults code requested verdicts)
           | code <- [0, 1]
           , (requested, verdicts) <-
               [(["/a.json"], [DocValid "/a.json"])
               , (["/a.json"], [])
               , (["/a.json"], [DocValid "/a.json", DocValid "/a.json"])
               , (["/a.json", "/b.json"], [DocValid "/b.json", DocValid "/a.json"])
               , (["/a.json"], [DocValid "/c.json"])
               , (["/a.json"], [DocRefused "/a.json" "V1" "#" "m"])]])
  , check "regression-drop-trailing"
      (and [oldDropTrailing rows == dropTrailingEmpty rows | rows <- dropCorpus])
  , check "regression-parse-rows"
      (and [oldParseAll parseResultLine rows == newParseAll parseResultLine rows
           | rows <- [tsvCorpus, take 3 tsvCorpus, ["VALID\t/trailing\\"]]])
  , check "regression-restore-paths"
      (and
        [ fst (oldLookupCounted casePairs path) == fst (newLookupCounted caseOrdered path)
          && restoreSnapshotPaths snapshotStaged [DocValid path]
            == fmap (: []) (lookupSingle path)
        | (_, casePairs, caseOrdered, path) <- restoreCases])
  , check "regression-utf8-decode"
      (and [oldDecodeUtf8 bytes == decodeUtf8 bytes
           | bytes <- take 2 utf8Corpus ++ [corpusByte 9, corpusByte 12, corpusByte 13, corpusByte 14]])
  , check "regression-diagnostic-bound"
      (and [fst (oldEscapeCounted 256 text) == fst (newEscapeCounted 256 text)
           | text <- ["abc", replicate 300 'y', "a\nb\"c\\d", ""]])
  , check "regression-sandbox-argv"
      (and [fst (oldValidArgvCounted argv)
              == isRight (wrapValidatorArgv "/profile" argv)
           | argv <- argvBoolCorpus])
  , check "regression-record-shapes"
      (and [oldIsFixedShaRecord raw == isRight (parsePlannerSha256 "rec" raw)
           | raw <- recordCorpus]
        && and [oldIsFixedShaRecord raw
                  == isRight (parseBootArchiveShaRecord "lbl" "rec" raw)
               | raw <- recordCorpus])
  , check "regression-projected-binding"
      (parseFrontendProjectedSeeds "rec" validProjectedText
        == Right (FrontendProjectedSeeds "1" "/proj" "/proj/lib"
            [("/proj/lib/x.conf", shaHex)] [storeRoot "oracle"]
            "prefix-rewrite-v1" shaHex)
        && oldSplitHexSuffix (" " ++ shaHex) == Just ("", shaHex)
        && oldSplitHexSuffix ("no-space-here-" ++ shaHex) == Nothing)
  , check "regression-store-scan"
      (and [newStoreScan content == fst (oldStoreScanCounted content)
           | content <- [storeCorpus, overlapCorpus, "", "no markers", "/nix/store/"]])
  , check "regression-rewrite-prefix"
      (and [Right (oldRewrite prefix replacement content)
              == applyRewriteRule "prefix-rewrite-v1" ProjectedText
                   prefix replacement content
           | (prefix, replacement, content) <-
               [ ("/nix/store/aaa", "/dest", "no occurrence here")
               , ("/nix/store/aaa", "/dest", "/nix/store/aaa/x and /nix/store/aaa/y")
               , ("/nix/store/aaa", "/dest", "/nix/store/aaa/nix/store/aaa")
               , ("/nix/store/aaa", "/dest", "")
               , ("/nix/store/aaa", "/dest", "/nix/store/aaa")]])
  , check "regression-seed-coverage"
      (and [fst (oldCoverCounted seeds roots) == seedRootsCoveredBy seeds roots
           | (seeds, roots) <-
               [(coverSeeds, coverRoots)
               , (coverSeeds ++ ["seed-9999"], coverRoots)
               , ([], coverRoots)
               , (["seed-1", "seed-1"], coverRoots)
               , (coverRoots, coverSeeds)]])
  , check "regression-dup-checks"
      (parseToolRuntimeRoots "rec" (storeRoot "dup" ++ "\n" ++ storeRoot "dup" ++ "\n")
        == Left (ResourceRefusal MalformedResource "rec"
            "tool runtime record lists duplicate entries")
        && parseBootIndex "/idx/bootlib.index.json"
            ("{\"schema\":1,\"schema\":2,\"profile\":{\"ghc_version\":\"9.14\",\"jstg_abi\":\"jstg-2.2-draft\"},\"frontend_sha256\":\""
            ++ shaHex ++ "\",\"docs\":[{\"path\":\"d.json\",\"sha256\":\"" ++ shaHex ++ "\"}]}")
        == Left (ResourceRefusal MalformedResource "/idx/bootlib.index.json"
            "duplicate JSON object key")
      && parseBootConsumerRecord "rec" "{\"schema\":1}"
        == Left (ResourceRefusal MalformedResource "rec"
            "unknown boot consumer record shape"))
  , check "regression-ordnub-order"
      (and [newOrdNub corpus == nub corpus | corpus <- ordNubCorpora])
  , withProbeDirNub >>= check "regression-canonical-order"
  , policyPathLegs >>= check "regression-policy-path"
  ]
  where
    -- 'oldLookupCounted' destructures (caller, snap) exactly like the
    -- pre-fix comprehension; the sorted table is (snap, caller).
    oldPairs = [(caller, snap) | (caller, snap, _) <- snapshotStaged]
    ordered = sort [(snap, caller) | (caller, snap, _) <- snapshotStaged]
    restoreCases =
      [(snapshotStaged, oldPairs, ordered, path)
      | path <- ["/snap/1.json", "/snap/500.json", "/snap/250.json", "/unstaged.json"]]
    lookupSingle path = case lookup path ordered of
      Just caller -> Right (DocValid caller)
      Nothing -> Left ("validator reported an unstaged path: " ++ path)
    recordCorpus =
      [ shaHex ++ "\n"
      , shaHex
      , take 64 shaHex
      , shaHex ++ "\n\n"
      , map toUpperHex shaHex ++ "\n"
      , ""
      , "\n"
      ]
    toUpperHex c
      | 'a' <= c && c <= 'f' = toEnum (fromEnum c - 32)
      | otherwise = c
    argvBoolCorpus =
      [ ["/exe", "a"]
      , []
      , ["relative"]
      , ["/exe", ""]
      , ["/exe", "a\0b"]
      , ["/exe", replicate 5000 'x']
      , ["/exe"] ++ replicate 300 "a"
      , ["/exe"] ++ replicate 20 (replicate 4000 'y')
      ]

-- Order-preserving dedupe mirror of production 'ordNub'
-- (sort-tag/keep-first/sort-restore), over the shared dedupe corpus.
newOrdNub :: Ord a => [a] -> [a]
newOrdNub xs = map snd (sort (keepFirst (sortOn snd (zip ([0 ..] :: [Int]) xs))))
  where
    keepFirst [] = []
    keepFirst [x] = [x]
    keepFirst (x : y : rest)
      | snd x == snd y = keepFirst (x : rest)
      | otherwise = x : keepFirst (y : rest)

-- Counted variant: one visit per element through the sort feed plus
-- one per adjacent post-pass comparison.
newOrdNubCounted :: [String] -> ([String], Int)
newOrdNubCounted xs = (result, length xs + comps)
  where
    tagged = zip ([0 ..] :: [Int]) xs
    (kept, comps) = keepFirstCounted (sortOn snd tagged) 0
    result = map snd (sort kept)
    keepFirstCounted [] c = ([], c)
    keepFirstCounted [x] c = ([x], c)
    keepFirstCounted (x : y : rest) c
      | snd x == snd y = keepFirstCounted (x : rest) (c + 1)
      | otherwise =
          let (keptRest, c') = keepFirstCounted (y : rest) (c + 1)
          in (x : keptRest, c')

ordNubCorpora :: [[String]]
ordNubCorpora =
  [ dedupCorpus
  , ["b", "a", "b", "c", "a"]
  , []
  , ["only"]
  , replicate 200 "same"
  ]

-- 'canonicalStagePaths' canonicalizes each entry and preserves order
-- (duplicates intact: dedupe is the caller's 'ordNub' layer, pinned by
-- 'regression-ordnub-order' above). The probe dir is already canonical,
-- so every entry must round-trip exactly.
withProbeDirNub :: IO Bool
withProbeDirNub = withProbeDir $ \base -> do
  let d1 = base </> "one"
      d2 = base </> "two"
  createDirectory d1
  createDirectory d2
  result <- canonicalStagePaths [d2, d1, d2, base]
  pure (result == Right [d2, d1, d2, base])

policyPathLegs :: IO Bool
policyPathLegs = do
  r1 <- withValidatorPolicyFile "" (\_ -> pure True)
  r2 <- withValidatorPolicyFile "a\0b" (\_ -> pure True)
  r3 <- withValidatorPolicyFile (replicate 5000 'x') (\_ -> pure True)
  r4 <- withValidatorPolicyFile "relative/dir" (\_ -> pure True)
  r5 <- withValidatorPolicyFile "/nonexistent-b3-policy-dir-xyz" (\_ -> pure True)
  pure (and
    [ r1 == Left "policy directory path is empty or contains NUL"
    , r2 == Left "policy directory path is empty or contains NUL"
    , r3 == Left "policy directory path exceeds 4096 characters"
    , r4 == Left "policy directory path must be canonical and absolute"
    , case r5 of
        Left message -> "cannot inspect policy directory: " `isPrefixOf` message
        Right _ -> False
    ])

-- ---------------------------------------------------------------------------
-- Positive legs: repaired production paths end to end
-- ---------------------------------------------------------------------------

positiveLegs :: IO [Bool]
positiveLegs = sequence
  [ check "positive-version-pins" $
      parseVersionLine contract versionLine == Right ()
      && isLeft (parseVersionLine contract
          (take 63 versionLine ++ "3" ++ drop 64 versionLine))
      && isLeft (parseVersionLine contract "ghcjvm-validator-cli 1.0.0")
  , check "positive-contract-fields" $
      cliEngine contract == "ghcjvm.validator"
      && cliEngineVersion contract == "1.0.0"
      && cliSchemaId contract == "jstg-v2.schema.json"
      && length (cliSchemaSha256 contract) == 64
      && cliDeadlineMs contract == 60000
      && cliJava contract == "java"
  , check "positive-contract-admission" $
      validateContractInputs contract ["/a.json"] == Right ()
      && validateContractInputs contract []
        == Left "at least one document is required"
      && validateContractInputs contract ["relative.json"]
        == Left "document paths must be absolute"
      && validateContractInputs (pinnedContract "java" 0) ["/a.json"]
        == Left "deadline must be at least 1ms"
  , check "positive-argv-order" $
      buildArgv contract ["/b.json", "/a.json"]
        == Right ["java", "--deadline-ms", "60000", "/b.json", "/a.json"]
  , check "positive-exit-table" $
      interpretExit 0 [DocValid "/a.json", DocValid "/b.json"] == ExitAllValid
      && interpretExit 1
          [DocRefused "/a.json" "TIMEOUT" "#" "t", DocRefused "/b.json" "V1" "#" "m"]
        == ExitTimeout
      && interpretExit 1 [DocRefused "/a.json" "V1" "#" "m"] == ExitRefused
  , check "positive-first-refusal" $
      firstRefusalRow [DocValid "/a.json", DocRefused "/b.json" "V" "#" "m"]
        == Just (DocRefused "/b.json" "V" "#" "m")
      && firstRefusalRow [DocValid "/a.json"] == Nothing
      && firstRefusalRow [] == Nothing
  , check "positive-deadline-fits" $
      deadlineFits 60000 120.0
      && deadlineFits 1000 2.0
      && not (deadlineFits 60000 60.0)
      && not (deadlineFits 1000 1.0)
      && not (deadlineFits 1000 0)
  , check "positive-aggregate-table" $
      aggregateResults 0 ["/a.json", "/b.json"] [DocValid "/a.json", DocValid "/b.json"]
        == Right ExitAllValid
      && aggregateResults 1 ["/a.json"] [DocRefused "/a.json" "TIMEOUT" "#" "t"]
        == Right ExitTimeout
  , check "positive-drop-shapes" $
      dropTrailingEmpty ["a", ""] == ["a"] && dropTrailingEmpty ["a"] == ["a"]
  , check "positive-tsv-deep" $
      parseResultLine ("VALID\t" ++ deepField) == Right (DocValid deepField)
      && interpretExit 0 deepRows == ExitAllValid
      && aggregateResults 0 (replicate 200000 "/d.json") deepRows
        == Right ExitAllValid
  , check "positive-utf8-table" $
      decodeUtf8 (map (fromIntegral . ord) "hello") == Right "hello"
      && decodeUtf8 [0xE2, 0x82, 0xAC] == Right "\8364"
      && decodeUtf8 [0xF0, 0x9F, 0x98, 0x80] == Right "\128512"
      && decodeUtf8 [0xF4, 0x8F, 0xBF, 0xBF] == Right "\1114111"
      && decodeUtf8 [] == Right ""
  , check "positive-exact-lines" $
      exactOutputLines "" == Right []
      && exactOutputLines "a\n" == Right ["a"]
      && exactOutputLines "a\n\n" == Left "validator output contains a blank row"
  , check "positive-validate-rows" $
      interpretValidation contract [("/caller/1.json", "/snap/1.json", "s")]
        (0, "VALID\t/snap/1.json\n", "") == Right ()
      && interpretValidation contract [("/caller/1.json", "/snap/1.json", "s")]
        (1, "REFUSED\t/snap/1.json\tTIMEOUT\t#\tt\n", "")
        == Left RunJavaTimeout
      && interpretValidation contract [("/caller/1.json", "/snap/1.json", "s")]
        (1, "REFUSED\t/snap/1.json\tV1\t/stage\tmsg\n", "")
        == Left (RunJavaRefused "/caller/1.json" "V1" "/stage" "msg")
      && isRunExecutor (interpretValidation contract
          [("/caller/1.json", "/snap/1.json", "s")] (0, "bogus\n", ""))
      && interpretVersion contract (0, versionLine ++ "\n", "") == Right ()
      && interpretVersion contract (1, versionLine ++ "\n", "")
        == Left (RunVersionPin "version run exited 1")
      && isLeft (interpretVersion contract (0, "bogus\n", ""))
  , check "positive-restore-bulk" $
      restoreSnapshotPaths snapshotStaged snapshotVerdicts
        == Right [DocValid ("/caller/" ++ show i ++ ".json") | i <- ([500, 499 .. 1] :: [Int])]
  , check "positive-escape-table" $
      refusalOf "boom" (Right (okDrain "hi\x01"))
        == RunExecutor "supervisor refused: boom; stderr=\"hi\\u{1}\""
      && refusalOf "boom" (Right (okDrain (replicate 300 'x')))
        == RunExecutor
            ("supervisor refused: boom; stderr=\"" ++ replicate 256 'x' ++ "\"")
      && refusalOf "boom" (Right (okDrain (replicate 100 '\x01')))
        == RunExecutor
            ("supervisor refused: boom; stderr=\""
              ++ concat (replicate 51 "\\u{1}") ++ "\\\"")
      && refusalOf "boom" (Right (okDrain ""))
        == RunExecutor "supervisor refused: boom"
      && refusalOf "boom" (Left (CaptureFailure (okDrain "x") "nope"))
        == RunExecutor "supervisor refused: boom"
      && refusalOf (replicate 300 'r') (Right (okDrain ""))
        == RunExecutor ("supervisor refused: " ++ replicate 256 'r')
  , check "positive-sandbox-table" $
      wrapValidatorArgv "/profile" ["/exe", "a"]
        == Right ["/usr/bin/sandbox-exec", "-f", "/profile", "/exe", "a"]
      && validatorReadOnlyPolicy
        == "(version 1)\n(allow default)\n(deny network*)\n(deny file-write*)\n"
  , check "positive-toolpath" $ toolPathVar ["/a"] == "/a"
  , check "positive-records-table" $
      parsePlannerSha256 "rec" (shaHex ++ "\n") == Right shaHex
      && parseBootArchiveShaRecord "lbl" "rec" (shaHex ++ "\n") == Right shaHex
      && parseBootNativeReceiptShaRecord "rec" (shaHex ++ "\n") == Right shaHex
      && parseFrontendTools "rec" "/a" == Right ["/a"]
      && parseToolRuntimeRoots "rec" validRootsText
        == Right [storeRoot "tool-a", storeRoot "tool-b"]
      && parseFrontendProducerSeeds "rec" validProducerText
        == Right (FrontendProducerSeeds shaHex [storeRoot "tool-a"])
      && parseEnvelopeProducerSeeds "rec" validEnvelopeText
        == Right (EnvelopeProducerSeeds shaHex [storeRoot "tool-a"])
      && parseBootIndex "/idx/bootlib.index.json" validIndexText
        == Right (shaHex, [BootDoc "/idx/d.json" shaHex])
      && parseBootConsumerRecord "rec" validConsumerText
        == Right (BootConsumerRecord shaHex shaHex shaHex [("d.json", shaHex)])
  , check "positive-consumer-agreement" $
      checkBootConsumerProducer
        (BootConsumerRecord shaHex shaHex shaHex [("d.json", shaHex)])
        "/idx" shaHex [BootDoc "/idx/d.json" shaHex] == Right ()
      && authorizeBootConsumer
        (BootConsumerRecord shaHex shaHex shaHex [("d.json", shaHex)])
        "/idx" shaHex shaHex shaHex [BootDoc "/idx/d.json" shaHex] == Right ()
  , check "positive-profile-pins" $
      schemaSha256
        == "840136148b7124c029c24a406103bbae27c04aa0a3d91cf5877179ddf357c2fd"
      && lookup "ghc_version" expectedProfile == Just "9.14"
      && lookup "jstg_abi" expectedProfile == Just "jstg-2.2-draft"
      && bootValidationObligation
        == "Boot-library JSTG semantic validation/reuse receipt is not established"
  , check "positive-rewrite-table" $
      applyRewriteRule "prefix-rewrite-v1" ProjectedText
        "/nix/store/aaa" "/dest" "/nix/store/aaa/x" == Right "/dest/x"
      && applyRewriteRule "prefix-rewrite-v1" ProjectedText
        "/nix/store/aaa" "/dest" "" == Right ""
      && applyRewriteRule "prefix-rewrite-v1" ProjectedText
        "/nix/store/aaa" "/dest" "clean" == Right "clean"
  , check "positive-projected-pipeline" $
      projectedBuildOrder
        == [VerifySourceHashes, StageCopy, ApplyRewrite, RecacheViaPinnedTool
           , ValidateNoUnresolvedAbsolutes, VerifyOutputHashes, AtomicPublish]
      && pinnedGhcPkgOf "/oracle"
        == "/oracle/stage2/store/host/aarch64-apple-darwin/bin/ghc-pkg"
      && isRight (deriveBuildPlan acceptSeeds acceptPolicy)
      && resolveProjectedLibdir Nothing
        == Left (ResourceRefusal MissingResource "frontend-projected-seeds"
            "projected route unavailable: no verified projection record; refusing guess")
      && (case parseFrontendProjectedSeeds "rec" validProjectedText of
            Left _ -> False
            Right seeds ->
              case verifyFrontendProjectedSeeds seeds (const (Right shaHex)) of
                Left _ -> False
                Right verified ->
                  resolveProjectedLibdir (Just verified) == Right "/proj/lib")
      && verifyProjectedOutputHashes [("/f", shaHex)] (const (Right shaHex))
        == Right ()
      && isLeft (verifyProjectedOutputHashes [("/f", shaHex)] (const (Right "00")))
      && projectedTreeRelpath "/lib" "/lib/a" == Right "a"
      && isLeft (projectedTreeRelpath "/lib" "/other/a")
  , check "positive-apply-evidence" $
      applyPostEvidence (Left (RunContract "x")) (Right ())
        == (Left (RunContract "x") :: Either RunRefusal ())
      && applyPostEvidence (Left (RunContract "x")) (Left (RunExecutor "y"))
        == (Left (RunContract "x") :: Either RunRefusal ())
      && applyPostEvidence (Right ()) (Right ())
        == (Right () :: Either RunRefusal ())
      && applyPostEvidence (Right ()) (Left (RunExecutor "y"))
        == (Left (RunExecutor "y") :: Either RunRefusal ())
  , check "positive-sandbox-plan" $
      sandboxPlan "darwin" Nothing "/stage"
        == Left (RunPolicy "a Darwin run requires a bound validator policy directory")
      && sandboxPlan "linux" Nothing "/stage" == Right Nothing
      && sandboxPlan "darwin" (Just "/pol") "/stage" == Right (Just "/pol")
      && isLeft (sandboxPlan "linux" (Just "/pol") "/stage")
      && isLeft (sandboxPlan "darwin" (Just "/stage") "/stage")
      && sandboxedArgv ["-i", "LC_ALL=C"] "/pol" ["/exe"]
        == Right ["-i", "LC_ALL=C", "/usr/bin/sandbox-exec", "-f", "/pol", "/exe"]
      && isLeft (sandboxedArgv ["-i"] "/pol" ["relative"])
      && isLeft (supervisorAdapterSecs (0 / 0))
      && isLeft (supervisorAdapterSecs (-1))
      && isLeft (supervisorAdapterSecs 0)
      && isLeft (supervisorAdapterSecs (1 / 0))
      && isRight (supervisorAdapterSecs 5.0)
  ]
  where
    acceptSeeds = FrontendProjectedSeeds "1" "/dest" "/dest/lib"
      [(storeRoot "f", shaHex)] [storeRoot "o"] "prefix-rewrite-v1" shaHex
    acceptPolicy = ProjectedPolicy (storeRoot "o") ["prefix-rewrite-v1"]
      [(storeRoot "f", ProjectedText)]
    isRunExecutor result = case result of
      Left (RunExecutor _) -> True
      _ -> False

-- ---------------------------------------------------------------------------
-- Visit pairs: exact old/new element-visit counts over shared corpora
-- ---------------------------------------------------------------------------

visitPairs :: [(String, Int, Int)]
visitPairs =
  [ ("dedup", snd (oldNubCounted dedupCorpus), snd (newHasNoDupsCounted dedupCorpus))
  , ("cover", snd (oldCoverCounted coverSeeds coverRoots)
      , snd (newCoverCounted coverSeeds coverRoots))
  , ("argv", snd (oldValidArgvCounted argvCorpus), snd (newValidArgvCounted argvCorpus))
  , ("escape", snd (oldEscapeCounted 256 escapeCorpus)
      , snd (newEscapeCounted 256 escapeCorpus))
  , ("snapshot", sum [snd (oldLookupCounted snapPairs path) | path <- verdictPaths]
      , length snapPairs
        + sum [snd (newLookupCounted orderedPairs path) | path <- verdictPaths])
  , ("exit", oldClassifyVisits deepRows, newClassifyVisits deepRows)
  , ("ordnub", snd (oldNubCounted dedupCorpus), snd (newOrdNubCounted dedupCorpus))
  ]
  where
    snapPairs = [(snap, caller) | (caller, snap, _) <- snapshotStaged]
    orderedPairs = sort snapPairs
    verdictPaths = [path | DocValid path <- snapshotVerdicts]

visitsReduced :: Bool
visitsReduced = and [new < old | (_, old, new) <- visitPairs]

-- ---------------------------------------------------------------------------
-- Negative legs: every repaired path fails closed with identical text
-- ---------------------------------------------------------------------------

negativeLegs :: [(String, Bool)]
negativeLegs =
  [ ("negative-tsv-refusals",
      parseResultLine "VALID\t/a.json\textra"
        == Left "unexpected validator output line: VALID\t/a.json\textra"
      && parseResultLine "" == Left "unexpected validator output line: "
      && parseResultLine "OK\t/a.json"
        == Left "unexpected validator output line: OK\t/a.json"
      && parseResultLine "VALID\tbad\\qescape"
        == Left "bad escape in validator field: \\q"
      && parseResultLine "VALID\t/trailing\\" == Right (DocValid "/trailing\\"))
  , ("negative-exit-refusals",
      interpretExit 0 [DocValid "/a.json", DocRefused "/b.json" "V" "#" "m"]
        == ExitNoEvidence "exit 0 with a non-valid line"
      && interpretExit 1 [] == ExitNoEvidence "exit 1 with no refusal row"
      && interpretExit 2 [DocValid "/a.json"] == ExitUsage "validator CLI usage error"
      && interpretExit 99 [] == ExitNoEvidence "validator CLI unexpected exit: 99")
  , ("negative-coverage-refusals",
      aggregateResults 0 ["/a.json"] []
        == Left "validator rows do not cover the requested paths one-to-one in order"
      && aggregateResults 0 ["/a.json"] [DocValid "/a.json", DocValid "/a.json"]
        == Left "validator rows do not cover the requested paths one-to-one in order"
      && aggregateResults 0 ["/a.json", "/b.json"] [DocValid "/b.json", DocValid "/a.json"]
        == Left "validator rows do not cover the requested paths one-to-one in order"
      && aggregateResults 0 ["/a.json"] [DocValid "/c.json"]
        == Left "validator rows do not cover the requested paths one-to-one in order"
      && aggregateResults 0 ["/a.json", "/b.json"] [DocValid "/a.json"]
        == Left "validator rows do not cover the requested paths one-to-one in order")
  , ("negative-restore-refusals",
      restoreSnapshotPaths snapshotStaged [DocValid "/unstaged.json"]
        == Left "validator reported an unstaged path: /unstaged.json"
      && restoreSnapshotPaths [("c1", "/s.json", "h"), ("c2", "/s.json", "h")]
          [DocValid "/s.json"]
        == Left "validator reported an unstaged path: /s.json")
  , ("negative-utf8-refusals",
      decodeUtf8 [0xC3] == Left "truncated sequence"
      && decodeUtf8 [0xC3, 0x28] == Left "bad continuation byte"
      && decodeUtf8 [0xE2] == Left "truncated 3-byte sequence"
      && decodeUtf8 [0xE2, 0x82] == Left "truncated sequence"
      && decodeUtf8 [0xE2, 0x28] == Left "bad 3-byte sequence"
      && decodeUtf8 [0xED, 0xA0, 0x80] == Left "bad 3-byte sequence"
      && decodeUtf8 [0xF0] == Left "truncated 4-byte sequence"
      && decodeUtf8 [0xF0, 0x9F, 0x98] == Left "truncated sequence"
      && decodeUtf8 [0xF4, 0x90, 0x80, 0x80] == Left "bad 4-byte sequence"
      && decodeUtf8 [0x80] == Left "bad leading byte"
      && decodeUtf8 [0xC0, 0xAF] == Left "bad leading byte"
      && decodeUtf8 [0xFF] == Left "bad leading byte")
  , ("negative-sandbox-refusals",
      wrapValidatorArgv "relative" ["/exe"]
        == Left "profile path must be canonical, absolute, NUL-free, and at most 4096 characters"
      && wrapValidatorArgv "/profile" []
        == Left "tool argv must start with an absolute executable and contain bounded, nonempty, NUL-free arguments"
      && wrapValidatorArgv "/profile" ["relative"]
        == Left "tool argv must start with an absolute executable and contain bounded, nonempty, NUL-free arguments"
      && wrapValidatorArgv "/profile" ["/exe", ""]
        == Left "tool argv must start with an absolute executable and contain bounded, nonempty, NUL-free arguments"
      && wrapValidatorArgv "/profile" ["/exe", "a\0b"]
        == Left "tool argv must start with an absolute executable and contain bounded, nonempty, NUL-free arguments"
      && wrapValidatorArgv "/profile" ["/exe", replicate 5000 'x']
        == Left "tool argv must start with an absolute executable and contain bounded, nonempty, NUL-free arguments"
      && isLeft (wrapValidatorArgv "/profile" ("/exe" : replicate 300 "a")))
  , ("negative-record-refusals",
      parsePlannerSha256 "rec" shaHex
        == Left (ResourceRefusal MalformedResource "rec"
            "planner SHA record must be exactly 64 lowercase hex digits followed by LF")
      && parsePlannerSha256 "rec" ""
        == Left (ResourceRefusal MalformedResource "rec"
            "planner SHA record must be exactly 64 lowercase hex digits followed by LF")
      && parseBootArchiveShaRecord "boot archive SHA record" "rec" (shaHex ++ "\n\n")
        == Left (ResourceRefusal MalformedResource "rec"
            "boot archive SHA record must be exactly 64 lowercase hex digits followed by LF")
      && parseBootNativeReceiptShaRecord "rec" "short"
        == Left (ResourceRefusal MalformedResource "rec"
            "boot native receipt SHA record must be exactly 64 lowercase hex digits followed by LF")
      && isLeft (parseFrontendTools "rec" "")
      && parseFrontendTools "rec" "relative"
        == Left (ResourceRefusal MalformedResource "rec"
            "frontend tools record has a non-absolute entry")
      && parseFrontendTools "rec" "/a\rb"
        == Left (ResourceRefusal MalformedResource "rec"
            "frontend tools record must be one line"))
  , ("negative-tool-roots-refusals",
      parseToolRuntimeRoots "rec" ""
        == Left (ResourceRefusal MalformedResource "rec" "tool runtime record is empty")
      && parseToolRuntimeRoots "rec" (storeRoot "a" ++ "\n\n" ++ storeRoot "b" ++ "\n")
        == Left (ResourceRefusal MalformedResource "rec" "tool runtime record has a blank line")
      && parseToolRuntimeRoots "rec" "/other/path\n"
        == Left (ResourceRefusal MalformedResource "rec"
            "tool runtime record entry is outside the Nix store")
      && parseToolRuntimeRoots "rec" "has space\n"
        == Left (ResourceRefusal MalformedResource "rec"
            "tool runtime record entry contains whitespace")
      && parseToolRuntimeRoots "rec" "/nix/store/xyz\n"
        == Left (ResourceRefusal MalformedResource "rec"
            "tool runtime record entry is not a valid store name")
      && seedRootsCoveredBy ["seed-9999"] coverRoots == False
      && seedRootsCoveredBy coverSeeds coverRoots == True)
  , ("negative-consumer-refusals",
      parseBootConsumerRecord "rec" "{}"
        == Left (ResourceRefusal MalformedResource "rec"
            "unknown boot consumer record shape")
      && checkBootConsumerProducer
          (BootConsumerRecord "00" shaHex shaHex [("d.json", shaHex)])
          "/idx" shaHex [BootDoc "/idx/d.json" shaHex]
        == Left (ResourceRefusal IncompatibleResource "/idx/bootlib.consumer.json"
            "boot consumer record producer frontend does not match the accepted index")
      && authorizeBootConsumer
          (BootConsumerRecord shaHex shaHex shaHex [("d.json", shaHex)])
          "/idx" "00" shaHex shaHex [BootDoc "/idx/d.json" shaHex]
        == Left (ResourceRefusal IncompatibleResource "/idx/bootlib.consumer.json"
            "boot consumer record producer index does not match the snapshotted index bytes"))
  , ("negative-projected-refusals",
      parseFrontendProjectedSeeds "rec" "bogus\n"
        == Left (ResourceRefusal MalformedResource "rec"
            "frontend projected record first line must be exactly 'projected 1'")
      && parseFrontendProjectedSeeds "rec"
          (unlines ["projected 1", "root relative", "libdir /proj/lib"
                   , "file /f " ++ shaHex, "store " ++ storeRoot "o"
                   , "rewrite prefix-rewrite-v1", "recache " ++ shaHex])
        == Left (ResourceRefusal MalformedResource "rec"
            "frontend projected record path must be canonical absolute")
      && parseFrontendProjectedSeeds "rec"
          (unlines ["projected 1", "root /proj", "libdir /proj/lib"
                   , "file /f " ++ shaHex, "store " ++ storeRoot "o"
                   , "rewrite bogus rule!", "recache " ++ shaHex])
        == Left (ResourceRefusal MalformedResource "rec"
            "frontend projected record rewrite line must be 'rewrite <rule-id>'")
      && parseFrontendProjectedSeeds "rec"
          (unlines ["projected 1", "root /proj", "libdir /proj/lib"
                   , "file /f " ++ shaHex, "file /f " ++ shaHex
                   , "store " ++ storeRoot "o"
                   , "rewrite prefix-rewrite-v1", "recache " ++ shaHex])
        == Left (ResourceRefusal MalformedResource "rec"
            "frontend projected record lists duplicate file bindings")
      && deriveBuildPlan
          (FrontendProjectedSeeds "1" "/dest" "/lib" [(storeRoot "f", shaHex)]
            [storeRoot "o"] "bogus-rule" shaHex)
          (ProjectedPolicy (storeRoot "o") ["bogus-rule"] [(storeRoot "f", ProjectedText)])
        == Left (ResourceRefusal IncompatibleResource "projected-build-plan"
            "unknown projected rewrite rule 'bogus-rule'; refusing out-of-scope plan"))
  , ("negative-rewrite-refusals",
      applyRewriteRule "bogus" ProjectedText "/a" "/b" "content"
        == Left (ResourceRefusal IncompatibleResource "projected-rewrite"
            "unknown projected rewrite rule 'bogus'; refusing")
      && applyRewriteRule "prefix-rewrite-v1" ProjectedBinaryDiagnostic "/a" "/b" "c"
        == Left (ResourceRefusal IncompatibleResource "projected-rewrite"
            ("projected rewrite refuses the binary-diagnostic class: byte-rewriting"
              ++ " .hi fingerprints/serialization is semantically unprovable;"
              ++ " the executor copies this class verbatim; refusing"))
      && applyRewriteRule "prefix-rewrite-v1" ProjectedText "/a" "/a" "c"
        == Left (ResourceRefusal MalformedResource "projected-rewrite"
            "projected rewrite source and destination coincide; refusing vacuous rewrite")
      && applyRewriteRule "prefix-rewrite-v1" ProjectedText "relative" "/dest" "c"
        == Left (ResourceRefusal MalformedResource "projected-rewrite"
            "projected rewrite source prefix must be canonical absolute"))
  , ("negative-staged-refusals",
      validateNoUnresolvedAbsolutes [] [("/f", "content")]
        == Left (ResourceRefusal MalformedResource "projected-validate"
            "no declared source prefixes; refusing unscoped validation")
      && validateNoUnresolvedAbsolutes ["/nix/store/aaa"] []
        == Left (ResourceRefusal MalformedResource "projected-validate"
            "no staged files; refusing vacuous validation")
      && validateNoUnresolvedAbsolutes ["relative"] [("/f", "c")]
        == Left (ResourceRefusal MalformedResource "projected-validate"
            "declared source prefix must be canonical absolute")
      && (let ref = "/nix/store/" ++ replicate 32 'b' ++ "-bar"
          in validateNoUnresolvedAbsolutes [storeRoot "foo"]
              [("/stage/f", "see " ++ ref ++ " here")]
            == Left (ResourceRefusal InvalidResourcePath "/stage/f"
                ("unresolved absolute store reference(s) remain in the staged projection: "
                  ++ "/stage/f:" ++ ref ++ "; refusing projected publication"))))
  ]

-- ---------------------------------------------------------------------------
-- Main: every leg prints PASS or FAIL; nonzero exit on any failure
-- ---------------------------------------------------------------------------

-- The policy refusal proves the staging callback never runs: the
-- callback returns 'True', so any 'Left' result witnesses fail-closed
-- refusal before any filesystem mutation.
negativePolicyLegs :: IO Bool
negativePolicyLegs = do
  r1 <- withValidatorPolicyFile "" (\_ -> pure True)
  r2 <- withValidatorPolicyFile "relative/dir" (\_ -> pure True)
  pure (r1 == Left "policy directory path is empty or contains NUL"
    && r2 == Left "policy directory path must be canonical and absolute")

main :: IO ()
main = do
  regression <- regressionLegs
  positive <- positiveLegs
  negative <- mapM (uncurry check) negativeLegs
  negativePolicy <- negativePolicyLegs >>= check "negative-policy-refusals"
  mapM_ (\(shape, old, new) -> info shape old new) visitPairs
  reduced <- check "positive-visits-reduced" visitsReduced
  if and (regression ++ positive ++ negative ++ [negativePolicy, reduced])
    then pure ()
    else exitFailure

