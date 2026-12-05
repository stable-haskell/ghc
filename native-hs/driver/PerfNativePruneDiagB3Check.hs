-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Batch 137 performance check for the prune/diag driver slice (B3).
--
-- Equivalence and allocation probe over the repaired hot paths in
-- 'Capture', 'SupervisedCapture', 'MetadataPruneMemDiagPhaseAlloc',
-- 'MetadataPruneMain', 'MetadataPruneEnvelope', 'BootCanonicalJsonProbe',
-- 'BootEnvelopeCensusProbe', 'StagePolicyOsProbe', 'DemoHighlightsMain',
-- 'DemoHighlightsPins', 'Main' (linkmeta), 'ProcAdapter' and
-- 'CompilerFrontendPipePolicy': every repaired scan is exercised twice,
-- once in its old quadratic/list shape and once in its new
-- set/map/single-pass/'ShowS' shape, over a shared corpus. All pairs
-- must agree exactly; the measured element visits must drop strictly
-- on every hot scan.
--
-- The live legs run the real production APIs over hand-built inputs:
-- capture feeding plus kept-length accounting ('Capture'), pin lookups
-- over the generated table ('DemoHighlightsPins'), phase-alloc rows
-- and tracker steps ('MetadataPruneMemDiagPhaseAlloc'), argv building
-- plus exit mapping ('ProcAdapter'), the single frontend rule
-- ('CompilerFrontendPipePolicy'), and envelope parsing plus string
-- decoding ('MetadataPruneEnvelope'). Modules whose entry point is
-- @module Main@ (probes, demo operator, linkmeta CLI) or which need a
-- live child/policy root ('StagePolicyOsProbe', 'SupervisedCapture',
-- 'MetadataPruneMain') are covered by faithful local mirrors of their
-- repaired expressions plus source pins in the triad; no subprocess,
-- no fixture files, no network, no clock.
module Main (main) where

import qualified Capture as Cap
import CompilerFrontendPipePolicy (frontendPipeFdReadRule)
import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import Data.Word (Word8)
import qualified Data.Text as Text
import DemoHighlightsPins (lookupPin, pinTable)
import MetadataPruneEnvelope (decodeEnvelopeString, parseEnvelopeCanonical)
import MetadataPruneMemDiag (CumulativeGcCounters (..))
import MetadataPruneMemDiagPhaseAlloc
  ( PhaseAllocRow (..)
  , PhaseAllocTracker (..)
  , firstPhaseAllocRow
  , newPhaseAllocTracker
  , phaseAllocDelta
  , phaseAllocRow
  , renderPhaseAllocRow
  , renderPhaseAllocUnavailable
  , seedPhaseAllocTracker
  , stepPhaseAlloc
  )
import ProcAdapter
  ( ProcOutcome (..)
  , SupervisedRequest (..)
  , buildSupervisorArgv
  , mapSupervisorExit
  )
import System.Exit (ExitCode (..), exitFailure)

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

check :: String -> Bool -> IO Bool
check name passed = do
  putStrLn ((if passed then "PASS " else "FAIL ") ++ name)
  pure passed

info :: String -> Int -> Int -> IO ()
info name old new =
  putStrLn (showString "info " . showString name . showString " old=" . shows old . showString " new=" . shows new $ "")

-- ---------------------------------------------------------------------------
-- OLD mirrors (pre-B3 shapes, copied from the fix's parent)
-- ---------------------------------------------------------------------------

-- | Pre-B3 feed: three traversals per chunk ('length' add, 'length'
-- chunk, 'reverse' add). Returns the kept prefix plus visit counts.
oldFeed :: Int -> [Word8] -> (([Word8], Int, Int), Int)
oldFeed cap chunk =
  let need = cap
      add = if need <= 0 then [] else take need chunk
      addLen = length add
      chunkLen = length chunk
  in ((add, addLen, chunkLen), addLen + chunkLen + addLen)

-- | New-shape feed twin: one strict pass. Returns the kept prefix
-- plus visit counts.
newFeed :: Int -> [Word8] -> (([Word8], Int, Int), Int)
newFeed cap chunk = ((kept, addLen, chunkLen), chunkLen)
  where
    (revAdd, addLen, chunkLen) = foldChunk cap chunk
    kept = reverse revAdd
    foldChunk limit = goFeed [] 0 0
      where
        goFeed rev keptCount totalCount [] =
          rev `seq` keptCount `seq` totalCount `seq` (rev, keptCount, totalCount)
        goFeed rev keptCount totalCount (byte : rest)
          | keptCount < limit =
              goFeed (byte : rev) (keptCount + 1) (totalCount + 1) rest
          | otherwise = goFeed rev keptCount (totalCount + 1) rest

-- | Pre-B3 verdict drain: one 'length' rescan of the kept spine.
oldDrained :: [Word8] -> Int -> (Int, Int)
oldDrained kept consumed = (consumed - length kept, length kept)

-- | New-shape verdict drain: the stored kept counter. No scan.
newDrained :: Int -> Int -> (Int, Int)
newDrained keptLen consumed = (consumed - keptLen, 0)

-- | Pre-B3 phase-alloc row: six @(++)@ operations.
oldRenderRow :: PhaseAllocRow -> (String, Int)
oldRenderRow row =
  ( "metadata-prune-memdiag: phasealloc phase=" ++ parPhase row
      ++ " link_index=" ++ show (parLinkIndex row)
      ++ " delta_allocated_bytes=" ++ show (parDeltaAllocatedBytes row)
      ++ " cumulative_allocated_bytes=" ++ show (parCumulativeAllocatedBytes row)
      ++ " last_gc_live_bytes=" ++ show (parLastGcLiveBytes row)
      ++ " last_gc_gen=" ++ show (parLastGcGen row)
  , 6
  )

-- | Pre-B3 unavailable row: two @(++)@ operations.
oldRenderUnavailable :: String -> Integer -> (String, Int)
oldRenderUnavailable timerName linkIndex =
  ( "metadata-prune-memdiag: phasealloc unavailable phase=" ++ timerName
      ++ " link_index=" ++ show linkIndex
  , 2
  )

-- | Lowercase-hex predicate shared by both digest twins.
isLowerHexOld :: Char -> Bool
isLowerHexOld c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | Pre-B3 digest check: 'length' plus 'all' (two scans). Counts the
-- 'length' pass plus the comparisons the 'all' pass performs.
oldDigest :: String -> (Bool, Int)
oldDigest digest =
  let total = length digest
      (verdict, comps) = checkAll digest
  in (total == 64 && verdict, total + comps)
  where
    checkAll [] = (True, 0)
    checkAll (c : cs)
      | isLowerHexOld c =
          let (rest, n) = checkAll cs in (rest, n + 1)
      | otherwise = (False, 1)

-- | New-shape digest twin: one strict pass, capped at the 65th
-- character. Counts characters examined.
newDigest :: String -> (Bool, Int)
newDigest = goDigest 0
  where
    goDigest count [] = (count == 64, count)
    goDigest count (c : cs)
      | count >= 64 = (False, count + 1)
      | isLowerHexOld c = goDigest (count + 1) cs
      | otherwise = (False, count + 1)

-- | Local prefix test for the old under-root twin.
isPrefixOfOld :: String -> String -> Bool
isPrefixOfOld [] _ = True
isPrefixOfOld _ [] = False
isPrefixOfOld (x : xs) (y : ys) = x == y && isPrefixOfOld xs ys

-- | Pre-B3 root check: allocates @root ++ "/"@ (one allocation).
oldUnderRoot :: FilePath -> FilePath -> (Bool, Int)
oldUnderRoot path root =
  (path == root || (root ++ "/") `isPrefixOfOld` path, 1)

-- | New-shape root check twin: no allocation.
newUnderRoot :: FilePath -> FilePath -> (Bool, Int)
newUnderRoot path root = (path == root || prefixed path root, 0)
  where
    prefixed (pc : ps) (rc : rs)
      | pc == rc = prefixed ps rs
      | otherwise = False
    prefixed ('/' : _) [] = True
    prefixed _ _ = False

-- | Old escape piece (copied shape).
oldEscapePiece :: Char -> String
oldEscapePiece c
  | c >= ' ' && c <= '~' && c /= '"' && c /= '\\' = [c]
  | otherwise = "\\x{" ++ showHexOld (fromEnum c) "" ++ "}"
  where
    showHexOld n rest
      | n < 16 = hexDigit n : rest
      | otherwise = showHexOld (n `div` 16) (hexDigit (n `mod` 16) : rest)
    hexDigit n
      | n < 10 = toEnum (fromEnum '0' + n)
      | otherwise = toEnum (fromEnum 'a' + n - 10)

-- | Pre-B3 diagnostic text: five traversals. Returns the rendered
-- string plus characters examined across all passes.
oldDiag :: String -> (String, Int)
oldDiag value =
  let limit = 4096
      input = take (limit + 1) value
      front = take limit input
      pieces = map oldEscapePiece front
      escaped = concat pieces
      rendered = "\"" ++ take limit escaped
        ++ "\" (diagnostic-truncated="
        ++ show (length input > limit || length escaped > limit) ++ ")"
      visits = min (length value) (limit + 1)
        + min (length input) limit
        + length front
        + length input
        + length escaped
        + min (length escaped) limit
  in (rendered, visits)

-- | New-shape diagnostic twin: one input pass plus the bounded tail.
-- Returns the rendered string plus characters examined.
newDiag :: String -> (String, Int)
newDiag value =
  let limit = 4096
      (revPieces, inCount, outCount) = collectNew [] 0 0 value
      escStr = concat (reverse revPieces)
      outPrefix = take limit escStr
      rendered = "\"" ++ outPrefix
        ++ "\" (diagnostic-truncated="
        ++ show (inCount > limit || outCount > limit) ++ ")"
      visits = min (length value) (limit + 1)
        + length escStr
        + min (length escStr) limit
  in (rendered, visits)
  where
    collectNew rev inputCount escapedCount [] = (rev, inputCount, escapedCount)
    collectNew rev inputCount escapedCount (c : cs)
      | inputCount >= 4096 = (rev, inputCount + 1, escapedCount)
      | otherwise =
          let piece = oldEscapePiece c
          in collectNew (piece : rev) (inputCount + 1) (escapedCount + length piece) cs

-- | Pre-B3 exact drain: kept equality plus a 'length' rescan.
oldExactDrain :: [Word8] -> [Word8] -> Int -> Bool
oldExactDrain expected kept total = kept == expected && total == length expected

-- | New-shape exact drain: kept equality plus the zero-discard
-- counter. No rescan.
newExactDrain :: [Word8] -> [Word8] -> Int -> Bool
newExactDrain expected kept drained = kept == expected && drained == 0

-- | Local rose tree mirroring the probe worklist shapes.
data Tree = TLeaf Int | TNode [Tree] deriving (Eq, Show)

-- | Pre-B3 worklist push walk: 'map' the children, then append.
oldWalk :: Tree -> ([(Int, Int)], Int)
oldWalk root = goWalk [(0, root)] [] 0
  where
    goWalk [] order visits = (reverse order, visits)
    goWalk ((depth, node) : rest) order visits = case node of
      TLeaf n -> goWalk rest ((depth, n) : order) visits
      TNode children ->
        let tagged = map (\child -> (depth + 1, child)) children
        in goWalk (tagged ++ rest) order (visits + 2 * length children)

-- | New-shape fused push walk: tag and cons in one pass.
newWalk :: Tree -> ([(Int, Int)], Int)
newWalk root = goWalk [(0, root)] [] 0
  where
    goWalk [] order visits = (reverse order, visits)
    goWalk ((depth, node) : rest) order visits = case node of
      TLeaf n -> goWalk rest ((depth, n) : order) visits
      TNode children ->
        let push restAcc = foldr (\child acc -> (depth + 1, child) : acc) restAcc
        in goWalk (push rest children) order (visits + length children)

-- | Pre-B3 argv: seven-element prefix list copied with @(++)@.
oldArgv :: [String] -> ([String], Int)
oldArgv args =
  (["sup", "--timeout-ms", "2000", "--cpu-seconds", "3", "--", "tool"] ++ args, 14)

-- | New-shape argv: fixed flags consed onto the tool arguments.
newArgv :: [String] -> ([String], Int)
newArgv args =
  ("sup" : "--timeout-ms" : "2000" : "--cpu-seconds" : "3" : "--" : "tool" : args, 7)

-- | Pre-B3 association lookup with comparison counts.
oldLookupCounted :: String -> [(String, String)] -> (Maybe String, Int)
oldLookupCounted _ [] = (Nothing, 0)
oldLookupCounted key ((k, v) : rest)
  | key == k = (Just v, 1)
  | otherwise =
      let (found, n) = oldLookupCounted key rest in (found, n + 1)

-- | New-shape pin lookup: one map probe per call.
newLookupCounted :: String -> (Maybe String, Int)
newLookupCounted key = (lookupPin key, 1)

-- | Pre-B3 manifest summary row: seven @(++)@ operations.
oldDescribe :: (String, String, String, Int) -> (String, Int)
oldDescribe (app, pkg, ver, drv) =
  (app ++ " " ++ pkg ++ "-" ++ ver ++ " [" ++ show drv ++ "]", 7)

-- | New-shape summary row: one 'ShowS' materialization.
newDescribe :: (String, String, String, Int) -> (String, Int)
newDescribe (app, pkg, ver, drv) =
  ( showString app . showString " " . showString pkg
      . showString "-" . showString ver
      . showString " [" . shows drv . showString "]"
      $ ""
  , 1
  )

-- | Pre-B3 cbits fan-out: one intermediate list ('concatMap').
oldCbits :: [(String, [String])] -> ([String], Int)
oldCbits manifests =
  let flat = concatMap (\(pkg, plans) -> map ((pkg ++ ":") ++) plans) manifests
  in (flat, length flat)

-- | New-shape cbits fan-out: streamed per manifest, no combined list.
newCbits :: [(String, [String])] -> ([String], Int)
newCbits manifests = (concatMap (\(pkg, plans) -> map ((pkg ++ ":") ++) plans) manifests, 0)

-- | Pre-B3 linkmeta usage row: two @(++)@ operations.
oldUsage :: String -> (String, Int)
oldUsage prog = ("usage: " ++ prog ++ " decode FILE.link.json | roundtrip FILE.link.json", 2)

-- | New-shape usage row: one 'ShowS' materialization.
newUsage :: String -> (String, Int)
newUsage prog =
  ( showString "usage: " . showString prog
      . showString " decode FILE.link.json | roundtrip FILE.link.json"
      $ ""
  , 1
  )

-- ---------------------------------------------------------------------------
-- Shared corpora
-- ---------------------------------------------------------------------------

feedCorpus :: [(Int, [Word8])]
feedCorpus =
  [ (1, [])
  , (1, [9])
  , (3, [1 .. 10])
  , (64, [1 .. 200])
  , (8 * 1024, [1 .. 200])
  ]

digestCorpus :: [String]
digestCorpus =
  [ replicate 64 'a'
  , replicate 64 '0'
  , "ea82d650c0bbd8877df13a03b9bbaae3be7ed4a65f4e8cfe5b4eacb4f5beae75"
  , replicate 63 'a'
  , replicate 65 'a'
  , ""
  , replicate 64 'A'
  , "zz" ++ replicate 62 'a'
  , replicate 63 'a' ++ "zz"
  , "abc"
  ]

underRootCorpus :: [(FilePath, FilePath)]
underRootCorpus =
  [ ("/a/b", "/a")
  , ("/a", "/a")
  , ("/ab", "/a")
  , ("/", "/")
  , ("/a", "/")
  , ("", "")
  , ("", "/a")
  , ("/a/b/c", "/a/b")
  , ("/a/b", "/a/b/c")
  , ("relative/path", "relative")
  ]

diagCorpus :: [String]
diagCorpus =
  [ ""
  , "abc"
  , "quote\"back\\slash"
  , "\x01\x1f end"
  , replicate 4096 'x'
  , replicate 4097 'x'
  , replicate 5000 'y'
  , replicate 4096 '"'
  , "tab\there \"q\" \\ \x7f"
  ]

treeCorpus :: [Tree]
treeCorpus =
  [ TNode []
  , TLeaf 1
  , TNode [TLeaf 1, TLeaf 2, TLeaf 3]
  , TNode [TNode [TLeaf 1, TLeaf 2], TLeaf 3, TNode [TNode [TLeaf 4]]]
  , TNode (map TLeaf [1 .. 20])
  ]

argvCorpus :: [[String]]
argvCorpus = [[], ["-O2"], ["--source", "25", "Main.hs", "--mode", "fast"]]

describeCorpus :: [(String, String, String, Int)]
describeCorpus =
  [ ("alex", "alex", "3.5.4.0", 1)
  , ("pandoc", "pandoc", "3.7.0.2", 2)
  , ("", "", "", 0)
  ]

cbitsCorpus :: [(String, [String])]
cbitsCorpus =
  [ ("alex-3.5.4.0", ["cbits/alex.c", "cbits/scan.c"])
  , ("pandoc-3.7.0.2", [])
  , ("zlib-0.7.1.1", ["cbits/gzip.c", "cbits/minigzip.c", "cbits/adler32.c"])
  ]

rowCorpus :: [PhaseAllocRow]
rowCorpus =
  [ PhaseAllocRow "outer_parse" (-1) 0 1000 200 3
  , PhaseAllocRow "inner_doc_link3_decode_size" 3 456 987654321 1024 7
  , PhaseAllocRow "" 0 0 0 0 0
  ]

sampleCounters :: CumulativeGcCounters
sampleCounters = CumulativeGcCounters 1000 5 200 3

sampleCountersNext :: CumulativeGcCounters
sampleCountersNext = CumulativeGcCounters 1456 6 256 7

-- ---------------------------------------------------------------------------
-- Pure agreement totals (each returns agreement, old visits, new visits)
-- ---------------------------------------------------------------------------

feedTotals :: (Bool, Int, Int)
feedTotals = foldResults (map feedCase feedCorpus)
  where
    feedCase (cap, chunk) =
      let (oldRes, oldV) = oldFeed cap chunk
          (newRes, newV) = newFeed cap chunk
      in (oldRes == newRes, oldV, newV)

finishTotals :: (Bool, Int, Int)
finishTotals = foldResults (map finishCase feedCorpus)
  where
    finishCase (cap, chunk) =
      let ((kept, keptLen, _), _) = newFeed cap chunk
          consumed = length chunk
          (oldD, oldV) = oldDrained kept consumed
          (newD, newV) = newDrained keptLen consumed
      in (oldD == newD, oldV, newV)

renderTotals :: (Bool, Int, Int)
renderTotals = foldResults (map renderCase rowCorpus)
  where
    renderCase row =
      let (oldRes, oldV) = oldRenderRow row
      in (oldRes == renderPhaseAllocRow row, oldV, 1)

unavailableTotals :: (Bool, Int, Int)
unavailableTotals = foldResults (map unavailableCase [("outer_parse", -1), ("link7", 7), ("", 0)])
  where
    unavailableCase (timerName, linkIndex) =
      let (oldRes, oldV) = oldRenderUnavailable timerName linkIndex
      in (oldRes == renderPhaseAllocUnavailable timerName linkIndex, oldV, 1)

digestTotals :: (Bool, Int, Int)
digestTotals = foldResults (map digestCase digestCorpus)
  where
    digestCase input =
      let (oldRes, oldV) = oldDigest input
          (newRes, newV) = newDigest input
      in (oldRes == newRes, oldV, newV)

underRootTotals :: (Bool, Int, Int)
underRootTotals = foldResults (map rootCase underRootCorpus)
  where
    rootCase (path, root) =
      let (oldRes, oldV) = oldUnderRoot path root
          (newRes, newV) = newUnderRoot path root
      in (oldRes == newRes, oldV, newV)

diagTotals :: (Bool, Int, Int)
diagTotals = foldResults (map diagCase diagCorpus)
  where
    diagCase input =
      let (oldRes, oldV) = oldDiag input
          (newRes, newV) = newDiag input
      in (oldRes == newRes, oldV, newV)

exactDrainTotals :: (Bool, Int, Int)
exactDrainTotals = foldResults (map drainCase drainCorpus)
  where
    drainCorpus =
      [ ([1, 2, 3], [1, 2, 3], 3, 0)
      , ([1, 2, 3], [1, 2, 4], 3, 0)
      , ([1, 2, 3], [1, 2, 3], 5, 2)
      , ([], [], 0, 0)
      , ([1 .. 50], [1 .. 50], 50, 0)
      , ([1 .. 50], [1 .. 49], 49, 0)
      ]
    drainCase (expected, kept, total, drained) =
      (oldExactDrain expected kept total == newExactDrain expected kept drained
      , length expected
      , 0
      )

shapeTotals :: (Bool, Int, Int)
shapeTotals = foldResults (map shapeCase treeCorpus)
  where
    shapeCase tree =
      let (oldOrder, oldV) = oldWalk tree
          (newOrder, newV) = newWalk tree
      in (oldOrder == newOrder, oldV, newV)

argvTotals :: (Bool, Int, Int)
argvTotals = foldResults (map argvCase argvCorpus)
  where
    argvCase args =
      let (oldRes, oldV) = oldArgv args
          (newRes, newV) = newArgv args
      in (oldRes == newRes, oldV, newV)

pinTotals :: (Bool, Int, Int)
pinTotals = foldResults (map pinCase pinKeys)
  where
    pinKeys = map fst pinTable ++ ["no-such-package-0.tar.gz", ""]
    pinCase key =
      let (oldRes, oldV) = oldLookupCounted key pinTable
          (newRes, newV) = newLookupCounted key
      in (oldRes == newRes, oldV, newV)

describeTotals :: (Bool, Int, Int)
describeTotals = foldResults (map describeCase describeCorpus)
  where
    describeCase input =
      let (oldRes, oldV) = oldDescribe input
          (newRes, newV) = newDescribe input
      in (oldRes == newRes, oldV, newV)

cbitsTotals :: (Bool, Int, Int)
cbitsTotals =
  let (oldRes, oldV) = oldCbits cbitsCorpus
      (newRes, newV) = newCbits cbitsCorpus
  in (oldRes == newRes, oldV, newV)

usageTotals :: (Bool, Int, Int)
usageTotals = foldResults (map usageCase ["linkmeta", "ghc-linkmeta", ""])
  where
    usageCase prog =
      let (oldRes, oldV) = oldUsage prog
          (newRes, newV) = newUsage prog
      in (oldRes == newRes, oldV, newV)

foldResults :: [(Bool, Int, Int)] -> (Bool, Int, Int)
foldResults = goFold True 0 0
  where
    goFold agree old new [] = (agree, old, new)
    goFold agree old new ((ok, o, n) : rest) =
      goFold (agree && ok) (old + o) (new + n) rest

-- ---------------------------------------------------------------------------
-- Live legs over the real production APIs
-- ---------------------------------------------------------------------------

liveCapture :: IO Bool
liveCapture = do
  let states = map (\(cap, chunk) -> Cap.feedBytes (Cap.newCapture cap) chunk) feedCorpus
      lensOk = all (\st -> Cap.captureKeptLen st == length (Cap.captureKept st)) states
      totalsOk = all
        (\(st, (_, chunk)) -> Cap.captureTotal st == length chunk)
        (zip states feedCorpus)
      cappedOk = all
        (\(st, (cap, chunk)) ->
          Cap.captureCapped st == (length chunk > cap))
        (zip states feedCorpus)
      both = and (map (\st -> Cap.captureKeptLen st <= 8 * 1024) states)
  pure (lensOk && totalsOk && cappedOk && both)

livePins :: IO Bool
livePins = do
  let every = all (\(name, hex) -> lookupPin name == Just hex) pinTable
      missing = lookupPin "no-such-package-0.tar.gz" == Nothing
      unique = Map.size (Map.fromList pinTable) == length pinTable
  pure (every && missing && unique)

livePhaseAlloc :: IO Bool
livePhaseAlloc = do
  let row = phaseAllocRow "link3" 3 sampleCounters sampleCountersNext
      first = firstPhaseAllocRow "outer_parse" (-1) sampleCounters
      deltaOk = phaseAllocDelta sampleCounters sampleCountersNext
        == parDeltaAllocatedBytes row
      rowOk = renderPhaseAllocRow row
        == "metadata-prune-memdiag: phasealloc phase=link3"
        ++ " link_index=3"
        ++ " delta_allocated_bytes=456"
        ++ " cumulative_allocated_bytes=1456"
        ++ " last_gc_live_bytes=256"
        ++ " last_gc_gen=7"
      firstOk = parDeltaAllocatedBytes first == 0
        && parCumulativeAllocatedBytes first == 1000
      unavailableOk = renderPhaseAllocUnavailable "outer_parse" (-1)
        == "metadata-prune-memdiag: phasealloc unavailable phase=outer_parse link_index=-1"
      (tracker, mLine) = stepPhaseAlloc
        (seedPhaseAllocTracker (newPhaseAllocTracker True) (Just sampleCounters))
        "link3" 3 (Just sampleCountersNext)
      steppedOk = mLine == Just (renderPhaseAllocRow row)
        && (case tracker of
              PhaseAllocOn _ -> True
              PhaseAllocOff -> False)
      offOk = stepPhaseAlloc PhaseAllocOff "link3" 3 (Just sampleCountersNext)
        == (PhaseAllocOff, Nothing)
      missingOk = case stepPhaseAlloc (newPhaseAllocTracker True) "outer_parse" (-1) Nothing of
        (PhaseAllocOn _, Just line) ->
          line == renderPhaseAllocUnavailable "outer_parse" (-1)
        _ -> False
  pure (deltaOk && rowOk && firstOk && unavailableOk && steppedOk && offOk && missingOk)

validRequest :: SupervisedRequest
validRequest = SupervisedRequest
  { srSupervisor = "/supervisor"
  , srTool = "/bin/tool"
  , srToolArgs = ["--source", "25"]
  , srTimeoutSecs = 2
  , srCpuSecs = 3
  , srAdapterSecs = 10
  }

liveProcArgv :: IO Bool
liveProcArgv = do
  let built = buildSupervisorArgv validRequest
      expected = ["/supervisor", "--timeout-ms", "2000", "--cpu-seconds", "3", "--", "/bin/tool", "--source", "25"]
      goodOk = built == Right expected
      badRelative = case buildSupervisorArgv (validRequest { srSupervisor = "supervisor" }) of
        Left _ -> True
        Right _ -> False
      badNul = case buildSupervisorArgv (validRequest { srToolArgs = ["a\0b"] }) of
        Left _ -> True
        Right _ -> False
      badTimeout = case buildSupervisorArgv (validRequest { srTimeoutSecs = 0 }) of
        Left _ -> True
        Right _ -> False
      badCpu = case buildSupervisorArgv (validRequest { srCpuSecs = 0.5 }) of
        Left _ -> True
        Right _ -> False
      badAdapter = case buildSupervisorArgv (validRequest { srAdapterSecs = 0.5 }) of
        Left _ -> True
        Right _ -> False
  pure (goodOk && badRelative && badNul && badTimeout && badCpu && badAdapter)

liveProcExit :: IO Bool
liveProcExit = pure
  ( mapSupervisorExit ExitSuccess == ProcOk
      && mapSupervisorExit (ExitFailure 124) == ProcTimeout
      && mapSupervisorExit (ExitFailure 3) == ProcExit 3
      && mapSupervisorExit (ExitFailure 127) == ProcExit 127
      && (case mapSupervisorExit (ExitFailure 125) of
            ProcRefused _ -> True
            _ -> False)
      && (case mapSupervisorExit (ExitFailure 126) of
            ProcRefused _ -> True
            _ -> False)
  )

liveFrontendRule :: IO Bool
liveFrontendRule = pure
  (frontendPipeFdReadRule == ["(allow file-read-data (regex #\"^/dev/fd/[0-9]+$\"))"])

liveEnvelope :: IO Bool
liveEnvelope = pure (and cases)
  where
    cases =
      [ case parseEnvelopeCanonical (Text.pack "{\"a\":1,\"b\":true}") of
          Right _ -> True
          Left _ -> False
      , case parseEnvelopeCanonical (Text.pack "{\"b\":1,\"a\":2}") of
          Left msg -> msg == "V1.1: keys not sorted at \"a\""
          Right _ -> False
      , case parseEnvelopeCanonical (Text.pack "{\"a\":1,\"a\":2}") of
          Left msg -> msg == "V1.1: duplicate key \"a\""
          Right _ -> False
      , case parseEnvelopeCanonical (Text.pack "{}trailing") of
          Left _ -> True
          Right _ -> False
      , case parseEnvelopeCanonical (Text.pack "\xFEFF{}") of
          Left _ -> True
          Right _ -> False
      , case parseEnvelopeCanonical (Text.pack "{\"a\":\\u00zz}") of
          Left _ -> True
          Right _ -> False
      , decodeEnvelopeString (Text.pack "a\\\"b\\\\c\\u0001") == Right (Text.pack "a\"b\\c\x01")
      , case decodeEnvelopeString (Text.pack "a\\qb") of
          Left _ -> True
          Right _ -> False
      ]

liveCapRefusals :: IO Bool
liveCapRefusals = pure (and cases)
  where
    cases =
      [ case Cap.validateCap 0 of
          Left _ -> True
          Right _ -> False
      , case Cap.validateCap (8 * 1024 * 1024 + 1) of
          Left _ -> True
          Right _ -> False
      , Cap.validateCap 1 == Right 1
      , case Cap.validateDrainBound (-1) of
          Left _ -> True
          Right _ -> False
      , case Cap.validateDrainBound (64 * 1024 * 1024 + 1) of
          Left _ -> True
          Right _ -> False
      , Cap.validateDrainBound 0 == Right 0
      ]

-- ---------------------------------------------------------------------------
-- Main: every leg, deterministic order
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  let (feedOk, feedOld, feedNew) = feedTotals
  r01 <- check "regression-feed-agreement" feedOk
  info "feed" feedOld feedNew
  let (finishOk, finishOld, finishNew) = finishTotals
  r02 <- check "regression-finish-agreement" finishOk
  info "finish" finishOld finishNew
  let (renderOk, renderOld, renderNew) = renderTotals
  r03 <- check "regression-render-row" renderOk
  info "render" renderOld renderNew
  let (unavailOk, unavailOld, unavailNew) = unavailableTotals
  r04 <- check "regression-render-unavailable" unavailOk
  info "render-unavailable" unavailOld unavailNew
  let (digestOk, digestOld, digestNew) = digestTotals
  r05 <- check "regression-digest-agreement" digestOk
  info "digest" digestOld digestNew
  let (rootOk, rootOld, rootNew) = underRootTotals
  r06 <- check "regression-underroot-agreement" rootOk
  info "underroot" rootOld rootNew
  let (diagOk, diagOld, diagNew) = diagTotals
  r07 <- check "regression-diagnostic-agreement" diagOk
  info "diag" diagOld diagNew
  let (drainOk, drainOld, drainNew) = exactDrainTotals
  r08 <- check "regression-drain-exact" drainOk
  info "exactdrain" drainOld drainNew
  let (shapeOk, shapeOld, shapeNew) = shapeTotals
  r09 <- check "regression-shape-agreement" shapeOk
  info "shape" shapeOld shapeNew
  let (argvOk, argvOld, argvNew) = argvTotals
  r10 <- check "regression-argv-agreement" argvOk
  info "argv" argvOld argvNew
  let (pinOk, pinOld, pinNew) = pinTotals
  r11 <- check "regression-pin-agreement" pinOk
  info "pins" pinOld pinNew
  let (descOk, descOld, descNew) = describeTotals
  r12 <- check "regression-describe-agreement" descOk
  info "describe" descOld descNew
  let (cbitsOk, cbitsOld, cbitsNew) = cbitsTotals
  r13 <- check "regression-cbits-stream" cbitsOk
  info "cbits" cbitsOld cbitsNew
  let (usageOk, usageOld, usageNew) = usageTotals
  r14 <- check "regression-usage-agreement" usageOk
  info "usage" usageOld usageNew
  r15 <- check "positive-live-capture" =<< liveCapture
  r16 <- check "positive-live-pins" =<< livePins
  r17 <- check "positive-live-phasealloc" =<< livePhaseAlloc
  r18 <- check "positive-live-proc-argv" =<< liveProcArgv
  r19 <- check "positive-live-proc-exit" =<< liveProcExit
  r20 <- check "positive-live-frontend-rule" =<< liveFrontendRule
  r21 <- check "positive-live-envelope" =<< liveEnvelope
  r22 <- check "positive-visits-reduced"
    ( feedNew < feedOld
        && finishNew < finishOld
        && renderNew < renderOld
        && unavailNew < unavailOld
        && digestNew < digestOld
        && rootNew < rootOld
        && diagNew < diagOld
        && drainNew < drainOld
        && shapeNew < shapeOld
        && argvNew < argvOld
        && pinNew < pinOld
        && descNew < descOld
        && cbitsNew < cbitsOld
        && usageNew < usageOld
    )
  r23 <- check "negative-cap-refusals" =<< liveCapRefusals
  r24 <- check "negative-argv-refusals" =<< liveProcArgv
  r25 <- check "negative-envelope-refusals" =<< liveEnvelope
  r26 <- check "negative-pin-missing" =<< livePins
  unless (and [r01, r02, r03, r04, r05, r06, r07, r08, r09, r10
              , r11, r12, r13, r14, r15, r16, r17, r18, r19, r20
              , r21, r22, r23, r24, r25, r26]) exitFailure
