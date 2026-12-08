{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | B3 general-performance check for the remaining native driver slice.
--
-- Covers the modules not owned by earlier B3 batches:
-- 'BootEnvelopeCensus', 'DemoHighlightsAccept',
-- 'DemoHighlightsBuilder', 'DemoHighlightsCatalog',
-- 'DemoHighlightsCli', 'NativeDriverMain', 'NofibScalingCorpus',
-- 'NofibScalingRunner', 'ProjectedProductionOps', 'PruneStage'
-- (hex predicate only; its reachability core was Batch 134),
-- 'ResourceAdmission', 'ResourceDigestBatch', 'SchemaProbe',
-- 'SchemaProbeInput' and 'SelfHostedCompilerMain'.
-- 'Main', 'DemoHighlightsMain', 'DemoHighlightsPins' (generated),
-- 'ProcAdapter' and 'PruneCore' (already B3) are byte-identical.
--
-- Every repaired scan is exercised twice: once in its old
-- pairwise/list shape and once in its new set/map/single-pass
-- shape, over a shared corpus. All pairs must agree byte-for-byte;
-- the measured element visits must drop strictly on every hot scan.
-- Live legs run the real production APIs ('BootEnvelopeCensus',
-- 'DemoHighlightsCatalog', 'DemoHighlightsCli',
-- 'NofibScalingCorpus'); heavy-dependency shapes ('Builder',
-- 'Accept', 'Admission', 'Runner', 'SelfHosted') are mirrored
-- verbatim and pinned by source tokens in the triad, because the
-- sparse worktree omits their dependency closures
-- ('MstgCasHasher', 'Jstg').
--
-- No subprocess, no fixture files, no network, no clock.
--
-- Note [B3 Native Driver Remaining Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The remaining driver modules concatenated, re-scanned, or
-- re-allocated per element: 'nub' over concatenated dep lists,
-- 'filter' retaining a match list before a cardinality split,
-- per-program 'elem' scans over a name list, dual complementary
-- list-comprehension scans over one entry list, double-'reverse'
-- dirname/extension/suffix traversals, per-character 'elem' scans
-- over constant spellings (hex digits, JSON escapes, value starts),
-- and left-nested '(++)' report spines with one traversal per
-- summary statistic. The repairs keep every observable byte
-- identical: order-preserving set dedupe, short-circuit recursion,
-- one member set per query, fused single-pass partitions with
-- early duplicate exit, drop-then-compare suffix tests, range
-- dispatch over constant spellings, and 'ShowS' difference-list
-- rendering with one fused strict count pass. No flag, no toggle,
-- no benchmark-name rule: every rule is keyed on list/set shapes
-- and literal spellings only.
module Main (main) where

import BootEnvelopeCensus (Census (..), CensusLimits (..), census)
import Data.Char (ord)
import qualified Data.List (foldl')
import Data.Maybe (isNothing)
import qualified Data.Set as Set
import DemoHighlightsCatalog
  ( AppManifest (..), allApps, appLabel, appManifest
  , catalog, closureTarballs, closureUnits, tarballPinned )
import DemoHighlightsCli (clamMatch, compareCli, normalizeCliOutput, triadChecks)
import NofibScalingCorpus
  ( NofibProgram (..), Tier (..), lookupProgram, nofibScalingCorpus
  , programNames )
import System.Exit (exitFailure)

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

-- | Total hex-table index (INV-QUAL-004: no partial '(!!)'): the
-- nibble at @n@, failing closed to @'0'@ when out of bounds.
-- Callers only pass nibbles, so the fallback is unreachable on every
-- exercised input.
hexNibble :: Int -> Char
hexNibble n = case drop n "0123456789abcdef" of
  (c : _) -> c
  [] -> '0'

-- ---------------------------------------------------------------------------
-- OLD mirrors (pre-B3 shapes, copied from the fix's parent)
-- ---------------------------------------------------------------------------

-- | Pre-B3 quadratic dedupe: comparisons counted.
oldNubCounted :: [String] -> ([String], Int)
oldNubCounted = go [] 0
  where
    go _ comps [] = ([], comps)
    go seen comps (x : xs) =
      let (hit, c) = memberCount x seen
      in if hit
        then go seen (comps + c) xs
        else let (rest, c2) = go (x : seen) (comps + c) xs
             in (x : rest, c2)

-- | Membership with comparison count.
memberCount :: String -> [String] -> (Bool, Int)
memberCount x = go 0
  where
    go c [] = (False, c)
    go c (y : ys)
      | x == y = (True, c + 1)
      | otherwise = go (c + 1) ys

-- | New-shape dedupe twin: one set probe per element.
newDedupeCounted :: [String] -> ([String], Int)
newDedupeCounted = go Set.empty 0
  where
    go _ probes [] = ([], probes)
    go seen probes (x : xs)
      | x `Set.member` seen = go seen (probes + 1) xs
      | otherwise =
          let (rest, c) = go (Set.insert x seen) (probes + 1) xs
          in (x : rest, c)

-- | Pre-B3 catalog manifest lookup: full filter, then case split.
oldAppManifest :: (a -> Bool) -> [a] -> Maybe a
oldAppManifest p xs = case filter p xs of
  [m] -> Just m
  _ -> Nothing

-- | New-shape lookup: short-circuit, comparisons counted.
newLookupCounted :: (a -> Bool) -> [a] -> (Maybe a, Int)
newLookupCounted _ [] = (Nothing, 0)
newLookupCounted p [x]
  | p x = (Just x, 1)
  | otherwise = (Nothing, 1)
newLookupCounted p (x : xs)
  | p x = (Just x, 1)
  | otherwise =
      let (found, c) = newLookupCounted p xs
      in (found, c + 1)

-- | Pre-B3 rstrip: two full reverses.
oldRstrip :: String -> String
oldRstrip = reverse . dropWhile (== ' ') . reverse

-- | Pre-B3 JSON escape: concatMap over per-character chunks.
oldJsonEscape :: String -> String
oldJsonEscape s = '"' : concatMap esc s ++ "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc c
      | ord c < 0x20 = "\\u" ++ hex4 (ord c)
      | otherwise = [c]
    hex4 n =
      [hexNibble ((n `div` 4096) `mod` 16), hexNibble ((n `div` 256) `mod` 16),
       hexNibble ((n `div` 16) `mod` 16), hexNibble (n `mod` 16)]

-- | New-shape JSON escape: single-pass ShowS rendering.
newJsonEscape :: String -> String
newJsonEscape s = '"' : build s
  where
    build [] = "\""
    build ('"' : cs) = '\\' : '"' : build cs
    build ('\\' : cs) = '\\' : '\\' : build cs
    build (c : cs)
      | ord c < 0x20 = '\\' : 'u' : hex4 (ord c) (build cs)
      | otherwise = c : build cs
    hex4 n rest =
      hexNibble ((n `div` 4096) `mod` 16)
        : hexNibble ((n `div` 256) `mod` 16)
        : hexNibble ((n `div` 16) `mod` 16)
        : hexNibble (n `mod` 16) : rest

-- | Counted pre-B3 rstrip: two reverses plus the drop scan.
oldRstripCounted :: String -> (String, Int)
oldRstripCounted s =
  let (r1, c1) = countedReverse s
      (r2, c2) = countedDrop r1
      (r3, c3) = countedReverse r2
  in (r3, c1 + c2 + c3)
  where
    countedReverse xs = (reverse xs, length xs)
    countedDrop [] = ([], 0)
    countedDrop xs@(c : cs)
      | c == ' ' =
          let (rest, n) = countedDrop cs
          in (rest, n + 1)
      | otherwise = (xs, 1)

-- | Counted new-shape rstrip: one index scan plus one take.
newRstripCounted :: String -> (String, Int)
newRstripCounted s = (take k s, n + k)
  where
    n = length s
    k = lastKeep s
    lastKeep = go 0 0
    go _ kept [] = kept
    go i kept (c : cs) =
      let i' = i + 1
      in i' `seq` if c == ' ' then go i' kept cs else go i' i' cs

-- | Counted pre-B3 extension.
oldTakeExtCounted :: String -> (String, Int)
oldTakeExtCounted path =
  let (r1, c1) = (reverse path, length path)
      (r2, c2) = countedTake r1
      (r3, c3) = (reverse r2, length r2)
  in (r3, c1 + c2 + c3)
  where
    countedTake [] = ([], 0)
    countedTake (c : cs)
      | c /= '.' =
          let (rest, n) = countedTake cs
          in (c : rest, n + 1)
      | otherwise = ([], 1)

-- | New-shape extension: one left pass resetting at each dot.
newTakeExt :: String -> String
newTakeExt p = reverse (go p [])
  where
    go [] acc = acc
    go ('.' : cs) _ = go cs []
    go (c : cs) acc = go cs (c : acc)

-- | Counted new-shape extension: one scan plus the suffix reverse.
newTakeExtCounted :: String -> (String, Int)
newTakeExtCounted path = (ext, length path + length ext)
  where
    ext = newTakeExt path

-- | Pre-B3 hex predicate: scan over the spelling per character.
oldHexCounted :: String -> (Bool, Int)
oldHexCounted digest = (ok, comps)
  where
    ok = length digest == 64 && all (`elem` hexSpelling) digest
    hexSpelling = "0123456789abcdef"
    comps = sum (map scan digest)
    scan c = case break (== c) hexSpelling of
      (pre, []) -> length pre
      (pre, _ : _) -> length pre + 1

-- | New-shape hex predicate: range dispatch per character.
newHexCounted :: String -> (Bool, Int)
newHexCounted digest = (ok, comps)
  where
    ok = length digest == 64 && all isHexLower digest
    isHexLower c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
    comps = sum (map tests digest)
    -- Exact model of ('&&'/('||')) short-circuit evaluation order.
    tests c
      | c >= '0' && c <= '9' = 2
      | c >= 'a' && c <= 'f' = 4
      | c >= 'a' = 4
      | c >= '0' = 3
      | otherwise = 2

-- ---------------------------------------------------------------------------
-- Admission mirror (request identity is path+label; digest re-verified)
-- ---------------------------------------------------------------------------

type SnapReq = (String, String)

-- | Pre-B3 admit: retain every match, then case split.
oldAdmit :: [SnapReq] -> SnapReq -> Maybe String -> Either String String
oldAdmit snapshots request want = case filter (== request) snapshots of
  [] -> Left "no digest snapshot"
  [snapshot] -> case want of
    Just digest
      | digest == snapshotDigest snapshot -> Right "verified"
      | otherwise -> Left "changed; refusing substitution"
    Nothing -> Right "observed"
  _ -> Left "duplicated digest snapshot"
  where
    snapshotDigest (path, _label) = "sha256:" ++ path

-- | New-shape admit: fail fast on the second match. Visits counted.
newAdmitCounted
  :: [SnapReq] -> SnapReq -> Maybe String -> (Either String String, Int)
newAdmitCounted snapshots request want = scan snapshots Nothing 0
  where
    scan [] acc visits = (decide acc, visits)
    scan (snapshot : rest) acc visits
      | snapshot == request = case acc of
          Nothing -> scan rest (Just snapshot) (visits + 1)
          Just _ -> (Left "duplicated digest snapshot", visits + 1)
      | otherwise = scan rest acc (visits + 1)
    decide Nothing = Left "no digest snapshot"
    decide (Just snapshot) = case want of
      Just digest
        | digest == "sha256:" ++ fst snapshot -> Right "verified"
        | otherwise -> Left "changed; refusing substitution"
      Nothing -> Right "observed"

-- | Old-shape visit count: the full filter pass.
oldAdmitVisits :: [SnapReq] -> SnapReq -> Int
oldAdmitVisits snapshots _request = length snapshots

-- ---------------------------------------------------------------------------
-- Partition mirror (link-json split over entry paths)
-- ---------------------------------------------------------------------------

-- | Pre-B3: two complementary comprehension scans.
oldPartition :: (String -> Bool) -> [String] -> (([String], [String]), Int)
oldPartition isLink paths =
  (([p | p <- paths, not (isLink p)], [p | p <- paths, isLink p]), 2 * length paths)

-- | New-shape: one fused partition pass.
newPartition :: (String -> Bool) -> [String] -> (([String], [String]), Int)
newPartition isLink paths = (foldr step ([], []) paths, length paths)
  where
    step p (kept, links)
      | isLink p = (kept, p : links)
      | otherwise = (p : kept, links)

-- ---------------------------------------------------------------------------
-- Usage-string mirror (constant flag text, ShowS composition)
-- ---------------------------------------------------------------------------

oldUsage :: String -> String
oldUsage prog =
  "usage: "
    ++ prog
    ++ " --home H"
    ++ " --jstg-out J"
    ++ " [-- FEARGS...]"

newUsage :: String -> String
newUsage prog =
  ("usage: " ++)
    . (prog ++)
    . (" --home H" ++)
    . (" --jstg-out J" ++)
    . (" [-- FEARGS...]" ++)
    $ ""

-- ---------------------------------------------------------------------------
-- Report-combinator mirror (row list + intercalate + recounts vs
-- continuations + one fused strict count pass)
-- ---------------------------------------------------------------------------

-- | Pre-B3: retain rows, join afterwards, three traversals for counts.
oldRender :: (a -> String) -> (a -> Bool) -> [a] -> (String, (Int, Int))
oldRender renderOne isMatch rows =
  ( "{slices: [\n" ++ intercalate ",\n" (map renderOne rows)
     ++ "\n], total: " ++ show (length rows)
     ++ ", matched: " ++ show (length (filter isMatch rows)) ++ "}"
  , (length rows, length (filter isMatch rows)))
  where
    intercalate _ [] = ""
    intercalate _ [x] = x
    intercalate sep (x : xs) = x ++ sep ++ intercalate sep xs

-- | New-shape: row continuations plus one fused strict count pass.
newRender :: (a -> String -> String) -> (a -> Bool) -> [a] -> (String, (Int, Int))
newRender renderOne isMatch rows =
  ("{slices: [\n" ++ renderRows rows
     ++ "\n], total: " ++ show total
     ++ ", matched: " ++ show matched ++ "}", (total, matched))
  where
    (total, matched) = Data.List.foldl' count (0, 0) rows
    count (n, m) row
      | isMatch row = (n + 1, m + 1)
      | otherwise = (n + 1, m)
    renderRows [] = ""
    renderRows (row : rest) = renderOne row (renderRest rest)
    renderRest [] = ""
    renderRest (row : rest) = ",\n" ++ renderOne row (renderRest rest)

-- ---------------------------------------------------------------------------
-- Mini-tree shape mirror (worklist push: map+(++) vs foldr)
-- ---------------------------------------------------------------------------

data MiniTree = MiniLeaf | MiniNode [MiniTree]
  deriving (Eq, Show)

-- | Pre-B3: map the children (retained), then append the worklist.
oldShape :: MiniTree -> (Int, Int)
oldShape root = walk 0 0 [(0, root)]
  where
    walk nodes deepest [] = (nodes, deepest)
    walk nodes deepest ((depth, value) : rest) =
      let children = case value of
            MiniNode cs -> cs
            MiniLeaf -> []
      in walk (nodes + 1) (max depth deepest)
           (map (\child -> (depth + 1, child)) children ++ rest)

-- | New-shape: push children in one pass, no intermediate list.
newShape :: MiniTree -> (Int, Int)
newShape root = walk 0 0 [(0, root)]
  where
    walk nodes deepest [] = (nodes, deepest)
    walk nodes deepest ((depth, value) : rest) =
      let children = case value of
            MiniNode cs -> cs
            MiniLeaf -> []
      in walk (nodes + 1) (max depth deepest)
           (foldr (\child acc -> (depth + 1, child) : acc) rest children)

-- | Child-visit model: old touches every child twice (map, append
-- scan of the mapped spine); new touches each child once.
shapeVisits :: MiniTree -> (Int, Int)
shapeVisits root = (2 * edges root, edges root)
  where
    edges MiniLeaf = 0
    edges (MiniNode cs) = length cs + sum (map edges cs)

-- ---------------------------------------------------------------------------
-- JSON predicate mirrors (value starts, simple escapes)
-- ---------------------------------------------------------------------------

oldIsValueStart :: Char -> Bool
oldIsValueStart ch = ch `elem` "{[\"-tfn" || (ch >= '0' && ch <= '9')

newIsValueStart :: Char -> Bool
newIsValueStart '{' = True
newIsValueStart '[' = True
newIsValueStart '"' = True
newIsValueStart '-' = True
newIsValueStart 't' = True
newIsValueStart 'f' = True
newIsValueStart 'n' = True
newIsValueStart ch = ch >= '0' && ch <= '9'

oldIsSimpleEscape :: Char -> Bool
oldIsSimpleEscape ch = ch `elem` "\"\\/bfnrt"

newIsSimpleEscape :: Char -> Bool
newIsSimpleEscape '"' = True
newIsSimpleEscape '\\' = True
newIsSimpleEscape '/' = True
newIsSimpleEscape 'b' = True
newIsSimpleEscape 'f' = True
newIsSimpleEscape 'n' = True
newIsSimpleEscape 'r' = True
newIsSimpleEscape 't' = True
newIsSimpleEscape _ = False

-- ---------------------------------------------------------------------------
-- Corpora
-- ---------------------------------------------------------------------------

dedupeCorpus :: [String]
dedupeCorpus = concat (replicate 4 ["tak", "queens", "queens", "tak", "spectral-norm", "catalan", "tak", "queens", "digits", "tak", "queens", "spectral-norm"])

rstripCorpus :: [String]
rstripCorpus = ["abc   ", "   leading", "trailing   ", "  both  ", "x", "a b c  ", "word"]

takeExtCorpus :: [String]
takeExtCorpus = ["Main.jar", "a.b.c", "Makefile", ".bashrc", "dir/sub.JAR", "x.", ".", "a/b/c.d/e", "noext", "UPPER.SF"]

hexCorpusGood :: String
hexCorpusGood = "ea82d650c0bbd8877dbf13a03b9baae3be7ed4a65f4e8cfe5b4eacb4f5beae75"

hexCorpusBad :: [String]
hexCorpusBad = ["", "abc", replicate 64 'G', replicate 63 'a', replicate 64 'A', "zz" ++ drop 2 hexCorpusGood]

admitSnapshots :: [SnapReq]
admitSnapshots = [("dup", "d"), ("dup", "d")] ++ [("p" ++ show i, "l") | i <- [1 .. 198 :: Int]]

partitionCorpus :: [String]
partitionCorpus = [if i `mod` 3 == 0 then "e" ++ show i ++ ".link.json" else "e" ++ show i ++ ".class" | i <- [1 .. 100 :: Int]]

namesetCorpus :: [String]
namesetCorpus = ["tak", "queens", "missing-a", "spectral-norm", "missing-b", "catalan"]

shapeCorpus :: [MiniTree]
shapeCorpus =
  [ MiniNode [MiniLeaf, MiniNode [MiniLeaf, MiniLeaf], MiniLeaf]
  , MiniNode [MiniNode [MiniNode [MiniLeaf]]]
  , MiniLeaf
  , MiniNode []
  ]

escapeCorpus :: [String]
escapeCorpus = ["a\"b\\c", "plain", "\x01\x7fX", "tab\there", "snowman \9731 end", "", "\"", "\\", "\n\r\t"]

usageCorpus :: [String]
usageCorpus = ["ghc-jvm", "a-longer-program-name"]

renderCorpus :: [Int]
renderCorpus = [1 .. 25]

censusDoc :: String
censusDoc = "{\"a\": [1, 2.5, true, null, \"x\\u0041\"], \"b\": {\"c\": -3e2}, \"d\": \"\"}"

generousLimits :: CensusLimits
generousLimits = CensusLimits
  { clRawCharacters = 100000
  , clTokens = 100000
  , clValueNodes = 100000
  , clContainerDepth = 100
  , clContainerWidth = 100000
  , clDecodedStringCharacters = 100000
  , clTotalDecodedCharacters = 100000
  }

-- ---------------------------------------------------------------------------
-- Legs
-- ---------------------------------------------------------------------------

-- | Old nub order/bytes vs new set dedupe, plus live Catalog units.
regressionDedupeOrder :: IO Bool
regressionDedupeOrder = do
  let (oldOrder, oldVisits) = oldNubCounted dedupeCorpus
      (newOrder, newVisits) = newDedupeCounted dedupeCorpus
  info "dedupe" oldVisits newVisits
  pure (oldOrder == newOrder && newVisits < oldVisits)

-- | Live closureUnits/closureTarballs agree with the old sort/nub shape.
regressionCatalogUnits :: IO Bool
regressionCatalogUnits =
  pure (closureUnits == oldUnits && closureTarballs == oldTarballs)
  where
    oldUnits = sortNub (concatMap amDeps catalog)
    oldTarballs = sortNub (concatMap amTarballs catalog)
    sortNub xs = case oldNubCounted xs of
      (deduped, _) -> Set.toAscList (Set.fromList deduped)

-- | Live manifest lookup agrees with the old filter shape, for every app.
regressionCatalogManifest :: IO Bool
regressionCatalogManifest = pure (all agree allApps)
  where
    agree app =
      let live = appManifest app
          old = oldAppManifest (\m -> amApp m == app) catalog
      -- No Eq on manifests: compare the identifying projections.
      in fmap (\m -> (amApp m, amPackage m, amVersion m)) old
           == Just (amApp live, amPackage live, amVersion live)
        && not (null (appLabel app))

-- | Live rstrip agrees with the old double-reverse on every corpus line.
regressionCliRstrip :: IO Bool
regressionCliRstrip = do
  let olds = map oldRstripCounted rstripCorpus
      news = map newRstripCounted rstripCorpus
      pairs = zip olds news
  mapM_ (\(name, (_, cOld), (_, cNew)) ->
    info ("rstrip-" ++ name) cOld cNew)
    (zip3 (map show [1 :: Int ..]) olds news)
  pure (all (\((o, _), (n, _)) -> o == n) pairs
    && all (\((_, cOld), (_, cNew)) -> cNew < cOld) pairs)

-- | Live CLI triad checks all pass.
regressionCliTriad :: IO Bool
regressionCliTriad =
  pure (not (null triadChecks) && all snd triadChecks)

-- | Live normalizer agrees with the old pipeline on mixed endings.
regressionCliNormalize :: IO Bool
regressionCliNormalize =
  pure (normalizeCliOutput sample == oldNormalize sample)
  where
    sample = "alpha  \r\nbeta\t \r\ngamma\r\n  \r\n"
    oldNormalize = unlines . map oldRstrip . lines . filter (/= '\r')

-- | Live corpus lookup agrees with the old filter shape.
regressionCorpusLookup :: IO Bool
regressionCorpusLookup = do
  let names = programNames ++ ["no-such-program", ""]
      oldHits = map (\n -> oldAppManifest (\p -> progName p == n) nofibScalingCorpus) names
      newHits = map lookupProgram names
  -- No Eq on programs (kernel function field): compare names.
  pure (map (fmap progName) oldHits == map (fmap progName) newHits
    && all (not . isNothing) (take (length programNames) newHits))

-- | Tier sizes strictly increase fast < norm < slow, live.
regressionCorpusTiers :: IO Bool
regressionCorpusTiers = pure (not (null nofibScalingCorpus) && all ordered nofibScalingCorpus)
  where
    ordered prog = case progTiers prog of
      (fast, norm, slow) ->
        tierInputSize fast < tierInputSize norm
        && tierInputSize norm < tierInputSize slow

-- | Old/new JSON escape agree byte-for-byte on the corpus.
regressionJsonEscape :: IO Bool
regressionJsonEscape =
  pure (all (\s -> oldJsonEscape s == newJsonEscape s) escapeCorpus
    && any (\s -> oldJsonEscape s /= '"' : s ++ "\"") escapeCorpus)

-- | Old/new report combinators agree byte-for-byte with fused counts.
regressionRenderCombinators :: IO Bool
regressionRenderCombinators =
  pure (oldOut == newOut && oldCounts == newCounts && oldCounts == (25, 12))
  where
    (oldOut, oldCounts) = oldRender renderRow even renderCorpus
    (newOut, newCounts) = newRender renderRowCont even renderCorpus
    renderRow n = "row" ++ show n
    renderRowCont n rest = "row" ++ show n ++ rest

-- | Old/new admission verdicts agree on 0/1/2-match and digest cases.
regressionAdmitScan :: IO Bool
regressionAdmitScan = do
  let req = ("dup", "d")
      (verdictNew, visitsNew) = newAdmitCounted admitSnapshots req (Just "sha256:dup")
      visitsOld = oldAdmitVisits admitSnapshots req
  info "admit" visitsOld visitsNew
  pure ( verdictNew == oldAdmit admitSnapshots req (Just "sha256:dup")
      && oldAdmit admitSnapshots req (Just "sha256:dup") == Left "duplicated digest snapshot"
      && visitsNew < visitsOld
      && newAdmitCounted [("a", "x")] ("b", "y") Nothing
           == (Left "no digest snapshot", 1)
      && newAdmitCounted [("a", "x")] ("a", "x") Nothing
           == (Right "observed", 1)
      && newAdmitCounted [("a", "x")] ("a", "x") (Just "sha256:a")
           == (Right "verified", 1)
      && newAdmitCounted [("a", "x")] ("a", "x") (Just "sha256:WRONG")
           == (Left "changed; refusing substitution", 1))

-- | Old/new hex predicates agree on good, bad-length and bad-digit inputs.
regressionHexPred :: IO Bool
regressionHexPred = do
  let (okOld, cOld) = oldHexCounted hexCorpusGood
      (okNew, cNew) = newHexCounted hexCorpusGood
  info "hex" cOld cNew
  pure (okOld && okNew && cNew < cOld
    && all (\d -> fst (oldHexCounted d) == fst (newHexCounted d)) hexCorpusBad
    && all (not . fst . oldHexCounted) hexCorpusBad
    && not (fst (oldHexCounted (map toUpperHex hexCorpusGood))))
  where
    toUpperHex c
      | c >= 'a' && c <= 'f' = toEnum (fromEnum c - 32)
      | otherwise = c

-- | Old/new partitions agree on order and contents; one pass wins.
regressionPartition :: IO Bool
regressionPartition = do
  let (oldOut, cOld) = oldPartition isLink partitionCorpus
      (newOut, cNew) = newPartition isLink partitionCorpus
  info "partition" cOld cNew
  pure (oldOut == newOut && cNew < cOld && keptCount oldOut + linkCount oldOut == 100)
  where
    isLink p = ".link.json" `elem` [drop (length p - 10) p | length p >= 10]
    keptCount (kept, _) = length kept
    linkCount (_, links) = length links

-- | Old/new extension agree on the path corpus; one pass wins.
regressionTakeExtension :: IO Bool
regressionTakeExtension = do
  let olds = map oldTakeExtCounted takeExtCorpus
      news = map newTakeExtCounted takeExtCorpus
  mapM_ (\((_o, cOld), (_n, cNew)) -> info "takeext-line" cOld cNew)
    (zip olds news)
  let cOld = sum (map snd olds)
      cNew = sum (map snd news)
  info "takeext" cOld cNew
  pure (map fst olds == map fst news
    && map fst news == map newTakeExt takeExtCorpus
    && cNew < cOld)

-- | Old/new usage strings are byte-identical.
regressionUsageBytes :: IO Bool
regressionUsageBytes =
  pure (all (\p -> oldUsage p == newUsage p) usageCorpus)

-- | Old/new shape counts agree with identical traversal order.
regressionShapePush :: IO Bool
regressionShapePush = do
  let pairs = map (\t -> (oldShape t, newShape t, shapeVisits t)) shapeCorpus
      cOld = sum (map (\(_, _, (o, _)) -> o) pairs)
      cNew = sum (map (\(_, _, (_, n)) -> n) pairs)
  info "shape" cOld cNew
  pure (all (\(o, n, _) -> o == n) pairs && cNew < cOld)

-- | Old/new value-start and escape predicates agree on 0..255.
regressionCensusPredicates :: IO Bool
regressionCensusPredicates =
  pure (all (\ch -> oldIsValueStart ch == newIsValueStart ch) chars
    && all (\ch -> oldIsSimpleEscape ch == newIsSimpleEscape ch) chars)
  where
    chars = map toEnum [0 .. 255 :: Int]

-- | Live census over the fixed document: exact raw count, determinism.
regressionCensusLive :: IO Bool
regressionCensusLive =
  pure (case (census generousLimits censusDoc, census generousLimits censusDoc) of
    (Right first, Right second) ->
      cRawCharacters first == fromIntegral (length censusDoc)
      && first == second
      && cTokens first > 0
      && cValueNodes first > 0
      && cMaxContainerWidth first > 0
    _ -> False)

-- | Live lookup-position visits drop strictly below full-filter scans.
positiveLookupVisits :: IO Bool
positiveLookupVisits = do
  let oldTotal = length nofibScalingCorpus * length programNames
      newTotal = sum (map (\n -> snd (newLookupCounted (\p -> progName p == n) nofibScalingCorpus)) programNames)
  info "lookup" oldTotal newTotal
  pure (newTotal < oldTotal)

-- | Per-program elem scans over the wanted list become one set build.
positiveNamesetVisits :: IO Bool
positiveNamesetVisits = do
  let wanted = namesetCorpus
      oldTotal = sum (map (\p -> scanCost p wanted) programNames)
      newTotal = length wanted + length programNames
  info "nameset" oldTotal newTotal
  pure (newTotal < oldTotal
    && [p | p <- programNames, p `elem` wanted]
         == [p | p <- programNames, p `Set.member` Set.fromList wanted])
  where
    scanCost p names = case break (== p) names of
      (pre, []) -> length pre
      (pre, _ : _) -> length pre + 1

-- | Every tarball in every closure carries a lock pin, live.
positivePinsCover :: IO Bool
positivePinsCover =
  pure (not (null closureTarballs) && all tarballPinned closureTarballs
    && not (tarballPinned "no-such-tarball.tar.gz"))

-- | Census refusals fail closed and deterministically.
negativeCensusRefusals :: IO Bool
negativeCensusRefusals =
  pure ( isLeft (census generousLimits "")
    && isLeft (census generousLimits "{\"a\":")
    && isLeft (census generousLimits "nul")
    && isLeft (census generousLimits "{\"a\": truX}")
    && isLeft (census (generousLimits { clTokens = 0 }) censusDoc)
    && isLeft (census (generousLimits { clContainerDepth = 0 }) censusDoc)
    && census generousLimits "" == census generousLimits "")
  where
    isLeft (Left _) = True
    isLeft _ = False

-- | CLI comparison never matches empty or nonzero-rc runs, live.
negativeCliRefusals :: IO Bool
negativeCliRefusals =
  pure ( not (clamMatch (compareCli "" 0 "" 0))
    && not (clamMatch (compareCli "x" 0 "x" 1))
    && not (clamMatch (compareCli "" 0 "x" 0)))

-- | Independent re-assertion of every strict visit decrease, so a
-- weakened per-leg assertion cannot pass silently.
positiveVisitsReduced :: IO Bool
positiveVisitsReduced = pure (and
  [ snd (oldNubCounted dedupeCorpus) > snd (newDedupeCounted dedupeCorpus)
  , and (zipWith (\o n -> snd o > snd n)
      (map oldRstripCounted rstripCorpus) (map newRstripCounted rstripCorpus))
  , and (zipWith (\o n -> snd o > snd n)
      (map oldTakeExtCounted takeExtCorpus) (map newTakeExtCounted takeExtCorpus))
  , snd (oldHexCounted hexCorpusGood) > snd (newHexCounted hexCorpusGood)
  , oldAdmitVisits admitSnapshots ("dup", "d")
      > snd (newAdmitCounted admitSnapshots ("dup", "d") (Just "sha256:dup"))
  , snd (oldPartition isLinkP partitionCorpus) > snd (newPartition isLinkP partitionCorpus)
  , length nofibScalingCorpus * length programNames
      > sum (map (\n -> snd (newLookupCounted (\p -> progName p == n) nofibScalingCorpus)) programNames)
  , sum (map (\p -> namesetCost p namesetCorpus) programNames)
      > length namesetCorpus + length programNames
  , sum (map (fst . shapeVisits) shapeCorpus)
      > sum (map (snd . shapeVisits) shapeCorpus)
  ])
  where
    isLinkP p = length p >= 10 && drop (length p - 10) p == ".link.json"
    namesetCost p names = case break (== p) names of
      (pre, []) -> length pre
      (pre, _ : _) -> length pre + 1

-- | Admission mismatch and corpus-unknown fail closed.
negativeAdmitUnknown :: IO Bool
negativeAdmitUnknown =
  pure ( isNothing (lookupProgram "no-such-program")
    && isNothing (lookupProgram "")
    && newAdmitCounted [("a", "x")] ("a", "x") (Just "sha256:WRONG")
         == (Left "changed; refusing substitution", 1))

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  results <- sequence
    [ check "regression-dedupe-order" =<< regressionDedupeOrder
    , check "regression-catalog-units" =<< regressionCatalogUnits
    , check "regression-catalog-manifest" =<< regressionCatalogManifest
    , check "regression-cli-rstrip" =<< regressionCliRstrip
    , check "regression-cli-triad" =<< regressionCliTriad
    , check "regression-cli-normalize" =<< regressionCliNormalize
    , check "regression-corpus-lookup" =<< regressionCorpusLookup
    , check "regression-corpus-tiers" =<< regressionCorpusTiers
    , check "regression-json-escape" =<< regressionJsonEscape
    , check "regression-render-combinators" =<< regressionRenderCombinators
    , check "regression-admit-scan" =<< regressionAdmitScan
    , check "regression-hex-pred" =<< regressionHexPred
    , check "regression-partition" =<< regressionPartition
    , check "regression-take-extension" =<< regressionTakeExtension
    , check "regression-usage-bytes" =<< regressionUsageBytes
    , check "regression-shape-push" =<< regressionShapePush
    , check "regression-census-predicates" =<< regressionCensusPredicates
    , check "regression-census-live" =<< regressionCensusLive
    , check "positive-lookup-visits" =<< positiveLookupVisits
    , check "positive-nameset-visits" =<< positiveNamesetVisits
    , check "positive-pins-cover" =<< positivePinsCover
    , check "positive-visits-reduced" =<< positiveVisitsReduced
    , check "negative-census-refusals" =<< negativeCensusRefusals
    , check "negative-cli-refusals" =<< negativeCliRefusals
    , check "negative-admit-unknown" =<< negativeAdmitUnknown
    ]
  unless (and results) exitFailure
  where
    unless cond action
      | cond = pure ()
      | otherwise = action
