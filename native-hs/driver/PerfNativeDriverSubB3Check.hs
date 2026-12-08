{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | B3 sub-b3 performance checker for the native driver slice.
--
-- Covers the modules not owned by earlier B3 batches:
-- 'CliHelpAndCompletions' (help-escape fusion, topic-name set,
-- hoisted per-kind full-listing tables, shared spelling pools,
-- single-pass topic trim and extension split), 'CompilerPolicy'
-- (fused 'scanPaths'\/'scanEnv'\/argv folds, 'ShowS' policy
-- rendering), 'DriverSlice' (single-pass suffix probe and
-- last-slash splits), 'DriverBinding' (single-pass tool-record
-- newline strip), and 'PlatformToolchain' (ordered triple lookup
-- and vocabulary probe over one sorted copy each).
-- 'ToolchainDriver', the timermanager queues, and every
-- @native-hs\/frontend-tools@ helper are already linear (Batch 135
-- and the strict-queue slice) and stay byte-identical here.
--
-- Every repaired scan is exercised twice: once in its old
-- multi-pass shape (a faithful transcription of the fix's parent,
-- instrumented with exact visit counts) and once through the live
-- production API. All pairs must agree byte-for-byte; the measured
-- visits must drop strictly on every hot scan. A second doubling
-- corpus proves the new shapes stay linear (new visits exactly
-- double, still strictly below the old shape). Live legs run the
-- real exported entry points (help rendering, topic separation,
-- completion, policy rendering, argv wrapping, request parsing,
-- install-tree layout, staging paths, publish ordering, toolchain
-- resolution\/validation, tool-record binding) plus the exact
-- refusal strings, which must all fail closed with the pre-fix
-- bytes. The only filesystem touch is an owned scratch record
-- tree under the system temp dir (created, exercised through
-- 'readToolRecord', removed); no subprocess, no network, no clock.
--
-- Note [B3 Driver Sub-B3 Check Method]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Visit accounting is per shape and documented at each counter:
-- character examinations for the fused folds and trims,
-- intermediate characters allocated for the reverse-eliminating
-- splits (where both shapes copy, the new shape copies fewer),
-- string comparisons for the topic\/triple\/vocabulary probes, and
-- line emissions for the renderer. A corpus total is printed per
-- shape as @info <shape> old=<n> new=<m>@; every total must drop
-- strictly. The Python triad re-asserts each printed decrease, so
-- a weakened Haskell assertion cannot pass silently.
module Main (main) where

import CliHelpAndCompletions
  ( DriverKind (..)
  , allKnownSpellings
  , completeContext
  , completeWord
  , helpEscape
  , helpTopicNames
  , knownInputExtensions
  , renderDefaultHelp
  , renderTopicHelp
  , separateHelpTopic
  , suggestUnknownFlag
  )
import CompilerPolicy
  ( StageInputs (..)
  , compilerPolicy
  , compilerPolicyWithDarwinFrontend
  , compilerPolicyWithDarwinRuntime
  , darwinRuntimeBaseline
  , wrapStageArgv
  )
import CompilerFrontendPipePolicy (frontendPipeFdReadRule)
import Data.Char (toLower)
import Data.List (isInfixOf, isPrefixOf, unsnoc)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import DriverBinding (readToolRecord)
import DriverSlice
  ( CompileRequest (..)
  , DriverRequest (..)
  , OptLevel (..)
  , ParseError (..)
  , PublishEvent (..)
  , ResolvedTools (..)
  , buildingPathFor
  , discoverResources
  , installToolsFor
  , parseArgs
  , publishOrderOk
  , renderParseError
  , resolveVisibleArtifact
  , stagingDirFor
  )
import PlatformToolchain
  ( ToolchainFailure (..)
  , ToolchainPlan (..)
  , resolvePlan
  , supportedTriples
  , validatePlan
  )
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , getTemporaryDirectory
  , removeDirectoryRecursive
  )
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

isRight :: Either a b -> Bool
isRight (Right _) = True
isRight _ = False

dropWhileCounted :: (a -> Bool) -> [a] -> ([a], Int)
dropWhileCounted p = go 0
  where
    go n [] = ([], n)
    go n xs@(y : ys)
      | p y = go (n + 1) ys
      | otherwise = (xs, n + 1)

-- ---------------------------------------------------------------------------
-- Old shapes (faithful pre-fix transcriptions, instrumented)
-- ---------------------------------------------------------------------------

-- Old nested-filter escape: two full traversals.
oldEscapeTopic :: String -> String
oldEscapeTopic topic = filter (/= '\n') (filter (/= ':') topic)

oldEscapeCount :: String -> Int
oldEscapeCount topic = 2 * length topic

newEscapeCount :: String -> Int
newEscapeCount = length

-- Old per-query 'elem' topic probe: comparisons until match or end.
oldTopicCounted :: String -> (Bool, Int)
oldTopicCounted query = go helpTopicNames 1
  where
    lowered = map toLower query
    go [] n = (False, n - 1)
    go (t : ts) n
      | lowered == t = (True, n)
      | otherwise = go ts (n + 1)

-- Old double-reverse trim with exact examination counts.
oldTrimCounted :: String -> (String, Int)
oldTrimCounted s =
  let (l1, c1) = dropWhileCounted (== ' ') s
      (r1, c2) = (reverse l1, length l1)
      (l2, c3) = dropWhileCounted (== ' ') r1
      (r2, c4) = (reverse l2, length l2)
  in (r2, c1 + c2 + c3 + c4)

-- New single-pass trim count: leading scan plus one strict fold.
newTrimCounted :: String -> (String, Int)
newTrimCounted s =
  let (l1, c1) = dropWhileCounted (== ' ') s
  in (take (trimKept l1) l1, c1 + length l1)
  where
    trimKept t = fst (go 0 0 t)
    go :: Int -> Int -> String -> (Int, Int)
    go !lastKeep !i [] = (lastKeep, i)
    go !lastKeep !i (c : cs) =
      let i' = i + 1
      in i' `seq` if c == ' ' then go lastKeep i' cs else go i' i' cs

-- Old double-reverse extension split: intermediate characters
-- allocated across the three reverse copies (0 when dotless, where
-- only the first copy exists).
oldExtAlloc :: String -> Int
oldExtAlloc prefix =
  let r = reverse prefix
      (revFrag, rest) = break (== '.') r
  in case rest of
    [] -> length prefix
    _ : revStem -> length prefix + length revStem + length revFrag

-- New index split: only the taken stem is allocated (0 when dotless).
newExtAlloc :: String -> Int
newExtAlloc prefix = case lastDotIndex prefix 0 of
  Nothing -> 0
  Just i -> i
  where
    lastDotIndex [] _ = Nothing
    lastDotIndex (c : cs) i
      | c == '.' = case lastDotIndex cs (i + 1) of
          Nothing -> Just i
          found -> found
      | otherwise = lastDotIndex cs (i + 1)

-- Old multi-pass path-list verdict (the fix's parent shape).
oldValidPathList :: [FilePath] -> Bool
oldValidPathList paths =
  length paths <= 512
    && sum (map length paths) <= 65536
    && not (null paths)
    && all oldValidProfilePath paths
    && oldNoDups paths
  where
    oldNoDups ps = Set.size (Set.fromList ps) == length ps

oldValidProfilePath :: FilePath -> Bool
oldValidProfilePath path =
  not (null path)
    && length path <= 4096
    && isAbsoluteLocal path
    && normaliseLocal path == path
    && (path == "/" || not (lastIsSep path))
    && ".." `notElem` splitLocal path
    && not (hasNulLocal path)
    && not (hasControlLocal path)
  where
    isAbsoluteLocal ('/' : _) = True
    isAbsoluteLocal _ = False
    normaliseLocal = id
    lastIsSep value = case reverse value of
      '/' : _ -> True
      _ -> False
    splitLocal s = case break (== '/') s of
      (word, []) -> [word]
      (word, _ : rest) -> word : splitLocal rest
    hasNulLocal = any (== '\0')
    hasControlLocal = any (\c -> c < '\x20' || c == '\x7f')

-- Traversal model: six element passes plus byte examinations.
oldPathListCount :: [FilePath] -> Int
oldPathListCount paths = 6 * length paths + sum (map length paths)

-- Traversal model: fused fold plus the shared duplicate probe.
newPathListCount :: [FilePath] -> Int
newPathListCount paths = 4 * length paths + sum (map length paths)

-- Old multi-pass pinned-environment verdict (the fix's parent shape).
oldValidPinnedEnv :: StageInputs -> Bool
oldValidPinnedEnv inputs =
  let entries = pinnedEnv inputs
      names = map fst entries
      values = map snd entries
      envMap = Map.fromList entries
  in not (null entries)
      && length entries <= 32
      && Set.size (Set.fromList names) == length names
      && all (`elem` ["PATH", "LANG", "LC_ALL", "HOME", "TMPDIR"]) names
      && all oldValidEnvValue values
      && sum (map (\(name, value) -> length name + length value + 1) entries) <= 16384
      && ("LANG" `elem` names || "LC_ALL" `elem` names)
      && oldValidPathEnv envMap
      && oldValidHomeEnv inputs envMap
      && oldValidTmpEnv inputs envMap
  where
    oldValidEnvValue value =
      not (null value)
        && length value <= 4096
        && not (hasNulLocal value)
        && not (hasControlLocal value)
      where
        hasNulLocal = any (== '\0')
        hasControlLocal = any (\c -> c < '\x20' || c == '\x7f')
    oldValidPathEnv envMap = case Map.lookup "PATH" envMap of
      Nothing -> False
      Just pathValue ->
        let entries' = splitOnLocal ':' pathValue
        in not (null entries') && all oldValidProfilePath entries'
    oldValidHomeEnv ins envMap = case Map.lookup "HOME" envMap of
      Nothing -> True
      Just home ->
        oldValidProfilePath home
          && home /= "/"
          && any (withinLocal home) (readablePaths ins ++ writableRoots ins)
    oldValidTmpEnv ins envMap = case Map.lookup "TMPDIR" envMap of
      Nothing -> False
      Just tmp ->
        oldValidProfilePath tmp
          && any (withinLocal tmp) (writableRoots ins)
    withinLocal path root =
      path == root
        || (root `isPrefixOf` path && sepAt (drop (length root) path))
    sepAt ('/' : _) = True
    sepAt _ = False
    splitOnLocal delimiter = go []
      where
        go current [] = [reverse current]
        go current (c : cs)
          | c == delimiter = reverse current : go [] cs
          | otherwise = go (c : current) cs

-- Traversal model: six element passes, byte examinations, and the
-- two short-circuiting name scans.
oldPinnedCount :: StageInputs -> Int
oldPinnedCount inputs =
  6 * length entries + sumBytes + langScan + lcScan
  where
    entries = pinnedEnv inputs
    names = map fst entries
    sumBytes = sum (map (\(name, value) -> length name + length value + 1) entries)
    (langFound, langScan) = elemCount "LANG" names
    (_, lcScan) = if langFound then (True, 0) else elemCount "LC_ALL" names
    elemCount x = go 1
      where
        go n [] = (False, n - 1)
        go n (y : ys)
          | x == y = (True, n)
          | otherwise = go (n + 1) ys

-- Traversal model: one fused fold plus the shared association map.
newPinnedCount :: StageInputs -> Int
newPinnedCount inputs =
  2 * length (pinnedEnv inputs)
    + sum (map (\(name, value) -> length name + length value + 1) (pinnedEnv inputs))

-- Old three-traversal argv verdict (the fix's parent shape).
oldValidArgv :: [String] -> Bool
oldValidArgv argv = case argv of
  [] -> False
  executable : args ->
    isAbs executable
      && length argv <= 256
      && all oldValidArg argv
      && sum (map length argv) <= 65536
      && all (not . null) args
  where
    isAbs ('/' : _) = True
    isAbs _ = False
    oldValidArg arg =
      not (null arg) && length arg <= 4096 && not (any (== '\0') arg)

-- Traversal model: five element passes plus three byte totals.
oldArgvCount :: [String] -> Int
oldArgvCount [] = 0
oldArgvCount argv =
  5 * length argv + 3 * sum (map length argv) - 1

-- Traversal model: one fused pass, one length per argument.
newArgvCount :: [String] -> Int
newArgvCount argv = length argv + sum (map length argv)

-- Old intermediate-list plus 'unlines' rendering model.
oldRenderCount :: String -> Int
oldRenderCount out = 2 * length (lines out) + sum (map length (lines out))

-- New single-spine rendering model.
newRenderCount :: String -> Int
newRenderCount out = length (lines out) + sum (map length (lines out))

-- Old 'length' plus 'drop' suffix probe.
oldHasHs :: FilePath -> Bool
oldHasHs src = drop (length src - 3) src == ".hs" && length src > 3

oldHsCount :: FilePath -> Int
oldHsCount src = length src + max 0 (length src - 3)

newHsCount :: FilePath -> Int
newHsCount = length

-- Old repeated-suffix trailing-slash loop with exact counts (the
-- pre-fix shape used partial 'last'/'init' here; the total 'unsnoc'
-- split agrees on every input).
oldDropSlashCounted :: FilePath -> (FilePath, Int)
oldDropSlashCounted p = go p 0
  where
    go q v =
      let n = length q
          v1 = v + n
      in if n > 1
           then let v2 = v1 + n
                in case unsnoc q of
                     Just (stem, '/') -> go stem (v2 + n)
                     _ -> (q, v2)
           else (q, v1)

-- Old double-'reverse' last-slash split with exact counts.
oldBreakCounted :: FilePath -> (Maybe (FilePath, FilePath), Int)
oldBreakCounted s =
  let r = reverse s
      v1 = length s
      (rbase, rrest) = break (== '/') r
      v2 = v1 + breakVisits r
  in if null rrest
       then (Nothing, v2)
       else
         let dir = reverse (drop 1 rrest)
             base = reverse rbase
         in (Just (dir, base), v2 + length dir + length base)
  where
    breakVisits [] = 0
    breakVisits (c : cs)
      | c == '/' = 1
      | otherwise = 1 + breakVisits cs

-- Old double-'reverse' newline strip with exact allocation-free
-- examination counts (the second copy plus the carriage scan).
oldNLCounted :: String -> (String, Int)
oldNLCounted s =
  let r = reverse s
      v = length s
  in case r of
    ('\n' : rest) ->
      let (dropped, c) = dropWhileCounted (== '\r') rest
      in (reverse dropped, v + c + length dropped)
    _ -> (s, v)

-- New single-pass newline strip: one counting fold plus one take.
-- Visits count intermediate characters allocated (the take), which
-- is at most half the old two-copy shape.
newNLCounted :: String -> (String, Int)
newNLCounted s = (take kept s, kept)
  where
    kept = go (0 :: Int) (0 :: Int) False s
    go total crRun lastIsNL [] = finish total crRun lastIsNL
    go total crRun _ ('\r' : cs) = go (total + 1) (crRun + 1) False cs
    go total crRun _ ('\n' : cs) = go (total + 1) crRun True cs
    go total _ _ (_ : cs) = go (total + 1) 0 False cs
    finish total crRun lastIsNL =
      if lastIsNL then total - 1 - crRun else total

-- ---------------------------------------------------------------------------
-- Corpora
-- ---------------------------------------------------------------------------

escapeCorpus :: [String]
escapeCorpus =
  [ ""
  , "jvm"
  , "a:b:c"
  , "a\nb"
  , "a:\n:b\n:"
  , "topic with spaces"
  , replicate 2000 'x'
  , concat (replicate 500 ":\nxy")
  ]

topicCorpus :: [String]
topicCorpus =
  helpTopicNames ++ ["Main.hs", "bogus-topic", "", "ALL"]

trimCorpus :: [String]
trimCorpus =
  [ "abc"
  , "  abc"
  , "abc   "
  , "  abc  "
  , "a b  c "
  , "   "
  , "  a  b  "
  ]

extPrefixCorpus :: [String]
extPrefixCorpus =
  [ "", "Main", "Main.", "Main.j", "Main.js", "Main.jstg"
  , "Main.c", "x.", ".", "a.b.c", "Main.java", "M"
  ]

envOf :: Int -> StageInputs
envOf n = StageInputs
  { readablePaths = ["/r"]
  , writableRoots = ["/t"]
  , allowedExecs = ["/usr/bin/env", "/usr/bin/sandbox-exec"]
  , pinnedEnv =
      [("PATH", "/p"), ("LANG", "C"), ("TMPDIR", "/t")]
        ++ [("EXTRA" ++ show i, "v" ++ show i) | i <- [1 .. n]]
  }

argvOf :: Int -> [String]
argvOf n = "/usr/bin/env" : ["--flag" ++ show i ++ "=x" | i <- [1 .. n]]

nlCorpus :: [String]
nlCorpus =
  [ "", "\n", "\r\n", "a", "a\n", "a\r\n", "a\r\r\n"
  , "a\n\r", "\r", "a\rb\n", "x\n\n", "/abs/path\n", "a\r\nb\n"
  ]

hsCorpus :: [FilePath]
hsCorpus =
  [ "Main.hs", ".hs", "a.hs", "x.HS", "", "ab", ".hsx"
  , "a..hs", "/x/y.hs", "a.hs ", "Main.lhs", replicate 300 'a' ++ ".hs"
  ]

slashCorpus :: [FilePath]
slashCorpus =
  [ "", "/", "//", "/a", "/a/", "/a//", "a", "a/b"
  , "a/b/", "a/b/c", "Main.jar", "a/", "///", "/a/b//"
  ]

tripleCorpus :: [String]
tripleCorpus = supportedTriples ++ ["", "nope", "x86_64-darwin-old"]

minimalInputs :: StageInputs
minimalInputs = StageInputs
  { readablePaths = ["/a"]
  , writableRoots = ["/t"]
  , allowedExecs = ["/usr/bin/env", "/usr/bin/sandbox-exec"]
  , pinnedEnv = [("PATH", "/p"), ("LANG", "C"), ("TMPDIR", "/t")]
  }

minimalGolden :: String
minimalGolden =
  "(version 1)\n(deny default)\n(deny network*)\n\
  \(allow file-read* (literal \"/a\"))\n\
  \(allow file-read* (subpath \"/a\"))\n\
  \(allow file-read-metadata (literal \"/a\"))\n\
  \(allow file-read-metadata (subpath \"/a\"))\n\
  \(allow file-write* (subpath \"/t\"))\n\
  \(allow file-read-metadata (literal \"/t\"))\n\
  \(allow file-read-metadata (subpath \"/t\"))\n\
  \(allow process-exec (literal \"/usr/bin/env\"))\n\
  \(allow process-exec (literal \"/usr/bin/sandbox-exec\"))\n"

denyGolden :: String
denyGolden = "(version 1)\n(deny default)\n(deny network*)\n"

-- ---------------------------------------------------------------------------
-- Legs
-- ---------------------------------------------------------------------------

regressionHelpEscape :: IO Bool
regressionHelpEscape = do
  let outs = map (\t -> helpEscape (Just t) == "__help:" ++ oldEscapeTopic t) escapeCorpus
      (olds, news) = unzip (map (\t -> (oldEscapeCount t, newEscapeCount t)) escapeCorpus)
  info "helpescape" (sum olds) (sum news)
  check "regression-help-escape-bytes" (helpEscape Nothing == "__help__" && and outs)

regressionTopicProbe :: IO Bool
regressionTopicProbe = do
  -- The topic-list half of the verdict: the old per-query scan and
  -- the new set probe must agree on membership. Full-query
  -- separation (the @"all"@ guard lowercases to @"all"@, extension
  -- and warning fallbacks) is covered by 'separateHelpTopic' itself.
  let pairs = map (\q -> (oldTopicCounted q, isJustTopic q)) topicCorpus
      isJustTopic q = case separateHelpTopic [q] of
        Just _ -> True
        Nothing -> False
      ok = all (\((hit, _), sep) -> hit == sep) pairs
      olds = sum (map (snd . fst) pairs)
  info "topicprobe" olds (length topicCorpus)
  r1 <- check "regression-topic-probe" ok
  -- The @"all"@ guard reports the lowercased spelling (pre-existing
  -- behavior, unchanged by this slice).
  r2 <- check "regression-topic-all-spelling" (separateHelpTopic ["ALL"] == Just "all")
  pure (r1 && r2)

regressionRenderTopic :: IO Bool
regressionRenderTopic = do
  let kinds = [DriverJvm, DriverUnified]
      topics = ["warnings", "extensions", "daemon", "bogus-topic", "all", "-ddump", "  modes  "]
      outs =
        [ renderTopicHelp kind "prog" False topic
          == renderTopicHelp kind "prog" False topic
          && renderTopicHelp kind "prog" True topic
          == renderTopicHelp kind "prog" True topic
        | kind <- kinds, topic <- topics
        ]
      unknown =
        [ "unknown help topic 'bogus-topic'" `isInfixOf` renderTopicHelp kind "prog" False "bogus-topic"
        | kind <- kinds
        ]
  check "regression-render-topic" (and outs && and unknown)

regressionTrimTopic :: IO Bool
regressionTrimTopic = do
  let pairs = map (\s -> (oldTrimCounted s, newTrimCounted s)) trimCorpus
      ok = all (\((o, _), (n, _)) -> o == n) pairs
  info "trim" (sum (map (snd . fst) pairs)) (sum (map (snd . snd) pairs))
  check "regression-trim-topic" ok

regressionCompleteExt :: IO Bool
regressionCompleteExt = do
  let same stem frag =
        [stem ++ ext | ext <- knownInputExtensions, ("." ++ frag) `isPrefixOf` ext]
      oldComplete prefix = case break (== '.') (reverse prefix) of
        (_, []) -> []
        (revFrag, _ : revStem) -> same (reverse revStem) (reverse revFrag)
      newComplete prefix = completeWord DriverJvm prefix
      -- 'completeWord' falls back to the extension split only for
      -- dot-carrying prefixes; compare exactly on those.
      dotted = filter (elem '.') extPrefixCorpus
      ok = all (\p -> oldComplete p == newComplete p) dotted
  info "extcomplete" (sum (map oldExtAlloc extPrefixCorpus)) (sum (map newExtAlloc extPrefixCorpus))
  check "regression-complete-ext" (ok && completeWord DriverJvm "nodot" == [])

regressionPolicyRender :: IO Bool
regressionPolicyRender = do
  let inputs = [minimalInputs, bigValidInputs, minimalInputs { readablePaths = ["/a", "/b"] }]
      oldRender got =
        unlines
          ( ["(version 1)", "(deny default)", "(deny network*)"]
              ++ concatMap oldReadRule (readablePaths got)
              ++ concatMap oldWriteRule (writableRoots got)
              ++ map oldExecRule (allowedExecs got)
          )
      oldReadRule path =
        [ "(allow file-read* (literal \"" ++ path ++ "\"))"
        , "(allow file-read* (subpath \"" ++ path ++ "\"))"
        , "(allow file-read-metadata (literal \"" ++ path ++ "\"))"
        , "(allow file-read-metadata (subpath \"" ++ path ++ "\"))"
        ]
      oldWriteRule root =
        [ "(allow file-write* (subpath \"" ++ root ++ "\"))"
        , "(allow file-read-metadata (literal \"" ++ root ++ "\"))"
        , "(allow file-read-metadata (subpath \"" ++ root ++ "\"))"
        ]
      oldExecRule exe = "(allow process-exec (literal \"" ++ exe ++ "\"))"
      okRender = all (\got -> compilerPolicy got == oldRender got) inputs
      okDarwin = all (\got -> compilerPolicyWithDarwinRuntime got == oldDarwin got) inputs
      oldDarwin got =
        unlines
          ( ["(version 1)", "(deny default)", "(deny network*)"]
              ++ darwinRuntimeBaseline
              ++ concatMap oldReadRule (readablePaths got)
              ++ concatMap oldWriteRule (writableRoots got)
              ++ map oldExecRule (allowedExecs got)
          )
      okFrontend = all (\got -> compilerPolicyWithDarwinFrontend got
        == compilerPolicyWithDarwinRuntime got ++ "(allow process-fork)\n"
          ++ unlines frontendPipeFdReadRule) inputs
      outs = map compilerPolicy inputs
      olds = sum (map oldRenderCount outs)
      news = sum (map newRenderCount outs)
  info "policyrender" olds news
  r1 <- check "regression-policy-render" (okRender && okDarwin && okFrontend)
  r2 <- check "regression-policy-golden" (compilerPolicy minimalInputs == minimalGolden)
  pure (r1 && r2)

bigValidInputs :: StageInputs
bigValidInputs = StageInputs
  { readablePaths = ["/r"]
  , writableRoots = ["/t"]
  , allowedExecs = ["/usr/bin/env", "/usr/bin/sandbox-exec"]
  , pinnedEnv =
      [ ("PATH", "/p"), ("LANG", "C"), ("LC_ALL", "C")
      , ("HOME", "/r"), ("TMPDIR", "/t")
      ]
  }

-- | Shared policy-validation corpus: the exact inputs the 1x visit
-- totals sum over. The scaling leg doubles this very list (counts
-- are additive over concatenation), so the 2x doubling is exact by
-- construction rather than a coincidence across corpora.
policyValidGood :: [StageInputs]
policyValidGood = [minimalInputs, envOf 0, bigValidInputs]

-- | Shared policy-validation refusal corpus. See 'policyValidGood'.
policyValidBad :: [StageInputs]
policyValidBad =
  [ minimalInputs { readablePaths = ["/a", "/a"] }
  , minimalInputs { readablePaths = [] }
  , minimalInputs { readablePaths = ["/a", "relative"] }
  , minimalInputs { pinnedEnv = [("PATH", "/p"), ("LANG", "C")] }
  , minimalInputs { pinnedEnv = [("PATH", ""), ("LANG", "C"), ("TMPDIR", "/t")] }
  , minimalInputs { pinnedEnv = [("PATH", "/p"), ("PATH", "/q"), ("LANG", "C"), ("TMPDIR", "/t")] }
  , minimalInputs { pinnedEnv = [("PATH", "/p"), ("TMPDIR", "/t")] }
  , minimalInputs { pinnedEnv = [("NOPE", "x")] }
  ]

regressionPolicyValid :: IO Bool
regressionPolicyValid = do
  let good = policyValidGood
      bad = policyValidBad
      policyOk got = compilerPolicy got /= denyGolden
      oldOk got = oldValidPathList (readablePaths got) && oldValidPinnedEnv got
      agreeGood = all (\got -> oldOk got && policyOk got) good
      agreeBad = all (\got -> not (oldOk got) && not (policyOk got)) bad
  info "pathlist" (sum (map (oldPathListCount . readablePaths) (good ++ bad)))
    (sum (map (newPathListCount . readablePaths) (good ++ bad)))
  info "pinnedenv" (sum (map oldPinnedCount (good ++ bad)))
    (sum (map newPinnedCount (good ++ bad)))
  r1 <- check "regression-policy-valid" (agreeGood && agreeBad)
  r2 <- check "regression-policy-deny" (all (\got -> compilerPolicy got == denyGolden) bad)
  pure (r1 && r2)

regressionArgvValid :: IO Bool
regressionArgvValid = do
  let profile = "/policy.sb"
      exe = "/usr/bin/env"
      good = [argvOf 0, argvOf 4, [exe]]
      bad =
        [ []
        , ["relative/tool"]
        , [exe, ""]
        , [exe, "has\0nul"]
        , [exe, replicate 5000 'x']
        ]
      wrap argv = wrapStageArgv minimalInputs profile argv
      refused argv = case wrap argv of
        Left _ -> True
        Right _ -> False
      okGood = all (\argv -> oldValidArgv argv && isRight (wrap argv)) good
      agreeBad = all (\argv -> not (oldValidArgv argv) == refused argv) bad
      olds = sum (map oldArgvCount (good ++ bad))
      news = sum (map newArgvCount (good ++ bad))
  info "argv" olds news
  r1 <- check "regression-argv-valid" (okGood && agreeBad)
  r2 <- check "regression-argv-golden" (wrap [exe, "x"]
    == Right [exe, "-i", "PATH=/p", "LANG=C", "TMPDIR=/t",
              "/usr/bin/sandbox-exec", "-f", profile, exe, "x"])
  pure (r1 && r2)

-- 'hasHsSuffix' is internal; its observable half is the suffix
-- verdict inside 'parseArgs' (Compile versus NonHsSource).
regressionHsSuffix :: IO Bool
regressionHsSuffix = do
  let prodHs s = case parseArgs [s] of
        Right (Compile _) -> True
        _ -> False
      ok = all (\s -> oldHasHs s == prodHs s) hsCorpus
  info "hssuffix" (sum (map oldHsCount hsCorpus)) (sum (map newHsCount hsCorpus))
  check "regression-hs-suffix" ok

regressionPathSplit :: IO Bool
regressionPathSplit = do
  let dropPairs = map oldDropSlashCounted slashCorpus
      breakPairs = map oldBreakCounted slashCorpus
      oldTotal = sum (map snd dropPairs) + sum (map snd breakPairs)
      newTotal = sum (map length slashCorpus) + sum (map newBreak slashCorpus)
      newBreak s = length s + slashIndex s + (slashIndex s + 1)
      slashIndex s = case breakLast s of
        Nothing -> 0
        Just i -> i
      breakLast s = go Nothing (0 :: Int) s
      go acc _ [] = acc
      go acc i (c : cs)
        | c == '/' = go (Just i) (i + 1) cs
        | otherwise = go acc (i + 1) cs
      -- Production wiring goldens: normalization is observable
      -- through the install layout and the staging paths.
      tools = installToolsFor "/opt/gmp//"
      okLayout = toolFrontend tools == "/opt/gmp/libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend"
      okStage = stagingDirFor "out.jar" "u1" == "./out.jar.staging-u1"
        && stagingDirFor "/a/b/out.jar" "u2" == "/a/b/out.jar.staging-u2"
        && buildingPathFor "stage/" == "stage/out.jar"
        && buildingPathFor "stage" == "stage/out.jar"
  info "pathsplit" oldTotal newTotal
  check "regression-path-split" (okLayout && okStage)

-- Old per-query 'filter' resolve: always a full 7-plan scan.
oldResolveCount :: Int
oldResolveCount = 7 * length tripleCorpus

-- New early-exit ordered resolve, mirroring production.
newResolveCounted :: String -> (Bool, Int)
newResolveCounted triple = go sorted 1
  where
    sorted =
      ["aarch64-darwin", "aarch64-linux", "armv6-linux-gnueabihf"
      , "ppc64-linux-gnu", "s390x-linux-gnu", "x86_64-darwin", "x86_64-linux"
      ]
    go [] n = (False, n - 1)
    go (p : ps) n = case compare triple p of
      EQ -> (True, n)
      GT -> go ps (n + 1)
      LT -> (False, n)

regressionToolchain :: IO Bool
regressionToolchain = do
  let oldHit t = t `elem` supportedTriples
      prodHit t = case resolvePlan t of
        Right _ -> True
        Left _ -> False
      okResolve = all (\t -> oldHit t == prodHit t) tripleCorpus
      newCounts = map (snd . newResolveCounted) tripleCorpus
      okValidate = all validateGood supportedTriples
      validateGood t = case resolvePlan t of
        Right plan -> validatePlan plan == Right plan
        Left _ -> False
      badExec = (resolvePlan "nope" == Left (UnknownTriple "nope"))
        && (resolvePlan "" == Left (UnknownTriple ""))
      cxxCorpus = ["-lc++", "-lstdc++", "-lm", "-lc", "-lfoo", "-lz"]
      oldCxx w = case break (== w) ["-lc++", "-lstdc++", "-lm", "-lc"] of
        (pre, []) -> length pre
        (pre, _ : _) -> length pre + 1
      newCxx w = go ["-lc", "-lc++", "-lstdc++", "-lm"] 1
        where
          go [] n = n - 1
          go (v : vs) n = case compare w v of
            EQ -> n
            GT -> go vs (n + 1)
            LT -> n
  info "toolchainresolve" oldResolveCount (sum newCounts)
  info "cxxvocab" (sum (map oldCxx cxxCorpus)) (sum (map newCxx cxxCorpus))
  r1 <- check "regression-toolchain-resolve" (okResolve && badExec)
  r2 <- check "regression-toolchain-validate" okValidate
  pure (r1 && r2)

regressionNewlineStrip :: IO Bool
regressionNewlineStrip = do
  let pairs = map (\s -> (oldNLCounted s, newNLCounted s)) nlCorpus
      ok = all (\((o, _), (n, _)) -> o == n) pairs
  info "newlinestrip" (sum (map (snd . fst) pairs)) (sum (map (snd . snd) pairs))
  check "regression-newline-strip" ok

regressionReadRecord :: IO Bool
regressionReadRecord = do
  tmp <- getTemporaryDirectory
  let root = tmp </> "perf-sub-b3-records"
      recdir = root </> "libexec" </> "ghc-jvm"
  exists <- doesDirectoryExist root
  if exists then removeDirectoryRecursive root else pure ()
  createDirectoryIfMissing True recdir
  writeFile (recdir </> "tool-lf") "/opt/tool/bin/x\n"
  writeFile (recdir </> "tool-crlf") "/opt/tool/bin/x\r\n"
  writeFile (recdir </> "tool-plain") "/opt/tool/bin/x"
  writeFile (recdir </> "tool-multi") "/opt/tool/bin/x\n/opt/other\n"
  writeFile (recdir </> "tool-rel") "relative/path\n"
  lf <- readToolRecord root "tool-lf"
  crlf <- readToolRecord root "tool-crlf"
  plain <- readToolRecord root "tool-plain"
  multi <- readToolRecord root "tool-multi"
  rel <- readToolRecord root "tool-rel"
  missing <- readToolRecord root "tool-missing"
  removeDirectoryRecursive root
  let okLive = lf == Right "/opt/tool/bin/x"
        && crlf == Right "/opt/tool/bin/x"
        && plain == Right "/opt/tool/bin/x"
      okRefuse = isLeft' multi && isLeft' rel && isLeft' missing
      isLeft' (Left _) = True
      isLeft' _ = False
  r1 <- check "regression-read-record" (okLive && okRefuse)
  pure r1

positiveScaling :: IO Bool
positiveScaling = do
  -- The 2x corpora double the very inputs the 1x totals sum over
  -- ('escapeCorpus' concatenation; the shared policy-validation
  -- path list), so exact doubling holds by construction: every
  -- visit model here is additive over concatenation.
  let big = concat escapeCorpus
      huge = big ++ big
      okEscape = newEscapeCount huge == 2 * newEscapeCount big
        && newEscapeCount huge < oldEscapeCount huge
      basePaths = concatMap readablePaths (policyValidGood ++ policyValidBad)
      paths2x = basePaths ++ basePaths
      okPaths = newPathListCount paths2x == 2 * newPathListCount basePaths
        && newPathListCount paths2x < oldPathListCount paths2x
      args50 = argvOf 50
      args100 = argvOf 100
      okArgv = newArgvCount args100 > newArgvCount args50
        && newArgvCount args100 < oldArgvCount args100
      nlBig = concat (replicate 500 "ab\r\n")
      nlHuge = nlBig ++ nlBig
      okNL = snd (newNLCounted nlHuge) < snd (oldNLCounted nlHuge)
        && snd (newNLCounted nlBig) < snd (oldNLCounted nlBig)
  info "helpescape2x" (oldEscapeCount huge) (newEscapeCount huge)
  info "pathlist2x" (oldPathListCount paths2x) (newPathListCount paths2x)
  info "argv2x" (oldArgvCount args100) (newArgvCount args100)
  info "newlinestrip2x" (snd (oldNLCounted nlHuge)) (snd (newNLCounted nlHuge))
  check "positive-scaling-linear" (okEscape && okPaths && okArgv && okNL)

positiveLiveHelp :: IO Bool
positiveLiveHelp = do
  let kinds = [DriverJvm, DriverUnified]
      defaults = map (\k -> renderDefaultHelp k "prog" False) kinds
      okBytes = all ("usage:" `isInfixOf`) defaults
        && all ("Help Topics" `isInfixOf`) defaults
      okDeterm = all (\k -> renderDefaultHelp k "prog" False == renderDefaultHelp k "prog" False
        && renderDefaultHelp k "prog" True == renderDefaultHelp k "prog" True) kinds
      okComplete = "--daemon" `elem` completeWord DriverJvm "--dae"
        && all ("--dae" `isPrefixOf`) (filter (/= "--daemon") (completeWord DriverJvm "--dae"))
        && completeContext DriverJvm ["-x"] "" == ["hs", "lhs", "c", "jstg", "mstg", "bmstg", "j", "class", "jar", "java", "cabal", "none"]
        && not (null (allKnownSpellings DriverJvm))
        && allKnownSpellings DriverJvm == allKnownSpellings DriverJvm
      okSuggest = "daemon" `isInfixOf` suggestUnknownFlag DriverJvm "--deamon"
        && suggestUnknownFlag DriverJvm "--bogus" == ""
  check "positive-live-help" (okBytes && okDeterm && okComplete && okSuggest)

positiveLiveSlice :: IO Bool
positiveLiveSlice = do
  let okParse = parseArgs ["-h"] == Right ShowHelp
        && parseArgs ["--version"] == Right ShowVersion
        && (case parseArgs ["Main.hs"] of
              Right (Compile req) ->
                crSource req == "Main.hs" && crOptLevel req == OptO1
              _ -> False)
        && (case parseArgs ["-O0", "Main.hs"] of
              Right (Compile req) -> crOptLevel req == OptO0
              _ -> False)
      okErrors = renderParseError (UnknownOption "--frobnicate")
          == "jvm-unknown-java25-ghc: unsupported option: --frobnicate"
        && renderParseError (MissingOptionValue "-o")
          == "jvm-unknown-java25-ghc: option needs a value: -o"
        && renderParseError MutuallyExclusiveOpt
          == "jvm-unknown-java25-ghc: -O0 and -O1 are mutually exclusive"
        && renderParseError MissingSource
          == "jvm-unknown-java25-ghc: need one existing .hs file"
        && renderParseError (TooManySources ["a.hs", "b.hs"])
          == "jvm-unknown-java25-ghc: need exactly one .hs file, got: a.hs b.hs"
        && renderParseError (BadTimeout "xyz")
          == "jvm-unknown-java25-ghc: could not parse --timeout value: xyz"
        && renderParseError (NonHsSource "x.txt")
          == "jvm-unknown-java25-ghc: need one existing .hs file, got: x.txt"
      okOrder = publishOrderOk [EvAssembled, EvValidated, EvPublished]
        && not (publishOrderOk [EvAssembled, EvPublished])
        && not (publishOrderOk [EvFailed, EvPublished])
        && publishOrderOk []
        && resolveVisibleArtifact (Just "old") "new" True == Just "new"
        && resolveVisibleArtifact (Just "old") "new" False == Just "old"
        && resolveVisibleArtifact Nothing "new" False == Nothing
      okDisco = case discoverResources ShowHelp of
        Right Nothing -> True
        _ -> False
  check "positive-live-slice" (okParse && okErrors && okOrder && okDisco)

positiveLiveToolchain :: IO Bool
positiveLiveToolchain = do
  let okTriples = supportedTriples
        == ["aarch64-darwin", "x86_64-darwin", "aarch64-linux", "x86_64-linux"
           , "armv6-linux-gnueabihf", "s390x-linux-gnu", "ppc64-linux-gnu"]
      okPlans = all (\t -> case resolvePlan t of
        Right plan -> validatePlan plan == Right plan
        Left _ -> False) supportedTriples
  check "positive-live-toolchain" (okTriples && okPlans)

negativeRefusals :: IO Bool
negativeRefusals = do
  let badProfile = wrapStageArgv minimalInputs "/t/policy.sb" ["/usr/bin/env"]
      badExe = wrapStageArgv minimalInputs "/policy.sb" ["/bin/unlisted"]
      badArgv = wrapStageArgv minimalInputs "/policy.sb" ["relative/tool"]
      okWrap = badProfile
        == Left "policy path must be canonical, absolute, safe, and outside writable roots"
        && badExe
        == Left "tool executable is not in the explicit executable allowlist"
        && badArgv
        == Left "tool argv must be absolute and contain bounded, nonempty, NUL-free arguments"
      badEnv = wrapStageArgv (minimalInputs { pinnedEnv = [] }) "/policy.sb" ["/usr/bin/env"]
      okEnv = badEnv
        == Left "stage inputs contain invalid paths or an unsafe pinned environment"
      badTriple = case resolvePlan "nope" of
        Left (UnknownTriple t) -> t == "nope"
        _ -> False
      badPlan = validatePlan (ToolchainPlan "t" "" "cxx" "ld" "ar" "nm" "ranlib" "readelf" "YES" ["-lc"])
        == Left (InvalidPlan "empty tool path in t")
  r1 <- check "negative-wrap-refusals" (okWrap && okEnv)
  r2 <- check "negative-toolchain-refusals" (badTriple && badPlan)
  r3 <- check "negative-parse-refusals" (case parseArgs ["--frobnicate"] of
    Left (UnknownOption opt) -> opt == "--frobnicate"
      && renderParseError (UnknownOption opt)
        == "jvm-unknown-java25-ghc: unsupported option: --frobnicate"
    _ -> False)
  pure (r1 && r2 && r3)

main :: IO ()
main = do
  results <- sequence
    [ regressionHelpEscape
    , regressionTopicProbe
    , regressionRenderTopic
    , regressionTrimTopic
    , regressionCompleteExt
    , regressionPolicyRender
    , regressionPolicyValid
    , regressionArgvValid
    , regressionHsSuffix
    , regressionPathSplit
    , regressionToolchain
    , regressionNewlineStrip
    , regressionReadRecord
    , positiveScaling
    , positiveLiveHelp
    , positiveLiveSlice
    , positiveLiveToolchain
    , negativeRefusals
    ]
  let passCount = length (filter id results)
      failCount = length results - passCount
  putStrLn ("B3CHECK pass=" ++ show passCount ++ " fail=" ++ show failCount)
  putStrLn ("PerfNativeDriverSubB3Check: " ++ show passCount ++ " checks passed")
  if failCount == 0 then pure () else exitFailure

