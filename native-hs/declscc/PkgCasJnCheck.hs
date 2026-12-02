-- SPDX-License-Identifier: Apache-2.0
-- | Verification suite for deterministic @.pkg-cas@ bundle emission
-- and parallel cache writes under reproducible @-jN@ builds.
--
-- Coverage: canonical entry ordering ('PkgCasBundle.renderBundle'
-- sorts every input order to identical bytes), deterministic archive
-- metadata (zeroed @mode:0@\/@uid:0@\/@gid:0@\/@mtime:0@ lines parsed
-- back only as zero), parallel @-jN@ cache write barriers
-- ('DeclSccCachePar.writeCachePar' seals bit-for-bit identical bytes
-- and digests to the sequential reference on every worker count), and
-- the end-to-end wiring (@DeclSccToMstg.compileDeclUnit@ on @-j1@
-- versus @-j8@ seals identical bundle archives, manifests, and cache
-- receipts over the real @.hs@ pipeline).
--
-- See Note [Deterministic PkgCas -jN Bundle] in 'PkgCasBundle' and
-- See Note [Deterministic DeclScc Parallel Cache] in 'DeclSccCachePar'.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.List (isInfixOf, sort)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BSC
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import DeclSccToMstg
import PkgCasBundle
import DeclSccCachePar
import qualified MstgCasHasher as Cas

-- ------------------------------------------------------------ harness

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(passed, failed) -> if ok then (passed + 1, failed) else (passed, failed + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq ref name want got = do
  check ref name (want == got)
  if want == got
    then return ()
    else hPutStrLn stderr ("  want: " ++ show want ++ "\n  got:  " ++ show got)

mustCompileJn :: Counter -> String -> Int -> [(String, String)] -> IO (Maybe DeclUnit)
mustCompileJn ref name jobs files = do
  result <- compileDeclUnit jobs files
  case result of
    Left err -> do
      check ref name False
      hPutStrLn stderr ("  " ++ err)
      return Nothing
    Right du -> do
      check ref name True
      return (Just du)

mustFailJn :: Counter -> String -> IO (Either String a) -> (String -> Bool) -> IO ()
mustFailJn ref name action isExpected = do
  result <- action
  case result of
    Left err ->
      if isExpected err
        then check ref name True
        else do
          check ref name False
          hPutStrLn stderr ("  wrong error: " ++ err)
    Right _value -> check ref name False

-- ------------------------------------------------------------ wiring

-- | Schedule-blind content key of one lowered SCC work item: the
-- label plus both content hashes under a fixed tag. Worker identity
-- never feeds the key, so @-j1@ and @-jN@ address identical entries.
-- See Note [Deterministic PkgCas -jN Bundle] in 'PkgCasBundle'.
jnKeyOf :: SccWork -> String
jnKeyOf work =
  Cas.hashToHex
    (Cas.hashRaw
      (BSC.pack
        ("pkgcas-jn:v1:" ++ swKey work ++ ":" ++ swHsem work ++ ":" ++ swHmstg work)))

-- | Bundle entries of one compiled unit, wired from the real
-- @.hs -> MSTG@ pipeline products.
-- See Note [Deterministic PkgCas -jN Bundle] in 'PkgCasBundle'.
unitEntries :: DeclUnit -> Either String [BundleEntry]
unitEntries du = mapM entryOne (duSccWork du)
  where
    entryOne work =
      mkBundleEntry (swKey work) (jnKeyOf work)
        (BSC.pack (swHsem work ++ "\n" ++ swHmstg work))

-- | Cache tasks of one compiled unit: one task per SCC keyed by the
-- schedule-blind content pair.
-- See Note [Deterministic DeclScc Parallel Cache] in 'DeclSccCachePar'.
unitCacheTasks :: DeclUnit -> [CacheTask]
unitCacheTasks du =
  [CacheTask (swKey work) (swHsem work ++ ":" ++ swHmstg work)
  | work <- duSccWork du
  ]

-- | Canonical @.pkg-cas@ manifest digest of one compiled unit.
-- See Note [Deterministic PkgCas -jN Bundle] in 'PkgCasBundle'.
unitManifestDigest :: DeclUnit -> Either String String
unitManifestDigest du = do
  entries <- unitEntries du
  manifestDigestOf [(beLabel entry, beKey entry) | entry <- entries]

-- | Bundle archive bytes of one compiled unit.
-- See Note [Deterministic PkgCas -jN Bundle] in 'PkgCasBundle'.
unitBundleBytes :: DeclUnit -> Either String B.ByteString
unitBundleBytes du = fmap renderBundle (unitEntries du)

-- ------------------------------------------------------------ fixtures

wideFixture :: Int -> String
wideFixture n = unlines $
  ("module Wide (" ++ commas ["f" ++ show i | i <- [1 .. n]] ++ ") where")
  : ["f" ++ show i ++ " :: Int\nf" ++ show i ++ " = " ++ show i | i <- [1 .. n]]
  where
    commas [] = ""
    commas [only] = only
    commas (first : rest) = first ++ ", " ++ commas rest

chainFixture :: Int -> String
chainFixture n = unlines $
  ("module Chain (" ++ commas ["c" ++ show i | i <- [0 .. n]] ++ ") where")
  : ("c0 = 0")
  : ["c" ++ show i ++ " = c" ++ show (i - 1) ++ " + 1" | i <- [1 .. n]]
  where
    commas [] = ""
    commas [only] = only
    commas (first : rest) = first ++ ", " ++ commas rest

fixtureDiamondA :: String
fixtureDiamondA = unlines
  [ "module A (a) where"
  , "import B (b)"
  , "a :: Int -> Bool"
  , "a n = b (n - 1)"
  ]

fixtureDiamondB :: String
fixtureDiamondB = unlines
  [ "module B (b) where"
  , "import A (a)"
  , "b :: Int -> Bool"
  , "b n = a (n - 1)"
  ]

-- ------------------------------------------------------------ synthetic entries

-- | Synthetic bundle entry over a closed-form key and payload, for
-- order and tamper probes without pipeline input.
-- See Note [Deterministic PkgCas -jN Bundle] in 'PkgCasBundle'.
synEntry :: String -> Either String BundleEntry
synEntry label =
  mkBundleEntry label
    (Cas.hashToHex (Cas.hashRaw (BSC.pack ("pkgcas-jn-syn:v1:" ++ label))))
    (BSC.pack ("payload-of:" ++ label))

-- | Synthetic cache task over a closed-form payload.
-- See Note [Deterministic DeclScc Parallel Cache] in 'DeclSccCachePar'.
synTask :: String -> CacheTask
synTask label = CacheTask label ("payload-of:" ++ label)

-- | N synthetic labels in reverse canonical order, so every probe
-- starts from a hostile input order.
synLabels :: Int -> [String]
synLabels n = ["scc:k" ++ pad i | i <- reverse [1 .. n]]
  where
    pad i = case i < 10 of
      True -> "0" ++ show i
      False -> show i

-- | N synthetic bundle entries (fails the leg when synthesis fails).
synEntries :: Counter -> Int -> IO [BundleEntry]
synEntries ref n = case mapM synEntry (synLabels n) of
  Left err -> do
    check ref "synthetic entries synthesize" False
    hPutStrLn stderr ("  " ++ err)
    return []
  Right entries -> do
    check ref "synthetic entries synthesize" True
    return entries

-- ------------------------------------------------------------ regression

-- | The committed failing-first oracle: a naive arrival-order merge
-- (frames concatenated in worker-completion order) is
-- schedule-sensitive and drifts, while the canonical merge stays
-- fixed. The pre-fix @.pkg-cas@ emission had no canonical order, so
-- this hazard was unguarded; the fix seals the canonical merge on the
-- real pipeline.
testRegressionArrivalDrift :: Counter -> IO ()
testRegressionArrivalDrift ref = do
  entries <- synEntries ref 12
  case entries of
    [] -> return ()
    _present : _rest -> do
      let canon = renderBundle entries
          canonDigest = bundleDigestOf canon
          reversed = renderBundle (reverse entries)
      checkEq ref "regression: canonical merge ignores input order"
        canon reversed
      checkEq ref "regression: canonical digest ignores input order"
        canonDigest (bundleDigestOf reversed)
      let naiveCanon = B.concat (map renderEntryFrame entries)
          naiveReversed = B.concat (map renderEntryFrame (reverse entries))
      check ref "regression: arrival-order merge drifts the digest"
        (Cas.hashToHex (Cas.hashRaw naiveCanon)
          /= Cas.hashToHex (Cas.hashRaw naiveReversed))

-- | One threaded arrival-order merge: every entry renders on its own
-- thread with a scheduling jitter, and a single shared slot collects
-- frames in worker-completion order. The live merge must carry
-- exactly the canonical content (never a dropped or doubled entry),
-- even though its order is scheduler-chosen.
arrivalFrames :: [BundleEntry] -> IO [B.ByteString]
arrivalFrames entries = do
  slot <- newEmptyMVar
  let spawn (pos, entry) = forkIO $ do
        threadDelay (pos `mod` 7)
        putMVar slot (renderEntryFrame entry)
  mapM_ spawn (zip [0 :: Int ..] entries)
  mapM (const (takeMVar slot)) entries

testRegressionThreadedArrival :: Counter -> IO ()
testRegressionThreadedArrival ref = do
  entries <- synEntries ref 16
  case entries of
    [] -> return ()
    _present : _rest -> do
      arrived <- arrivalFrames entries
      let canonFrames = map renderEntryFrame (sortBundleEntries entries)
      checkEq ref "regression: arrival merge carries canonical content"
        (sort (map BSC.unpack arrived)) (sort (map BSC.unpack canonFrames))

-- | @-jN@ engages real parallel cache lanes (the dropped-barrier
-- regression), and @-j1@ versus @-jN@ seal identical cache receipts.
testRegressionLanesHonored :: Counter -> IO ()
testRegressionLanesHonored ref = do
  let tasks = map synTask (synLabels 24)
  receiptPar <- writeCachePar 8 tasks
  case (writeCacheSeq tasks, receiptPar) of
    (Right expected, Right got) -> do
      check ref "regression: -j8 parallel cache write succeeds" True
      checkEq ref "regression: -j1 vs -j8 seal identical cache digests"
        (crDigest expected) (crDigest got)
      checkEq ref "regression: -j1 vs -j8 seal identical cache bytes"
        (crBytes expected) (crBytes got)
      check ref "regression: -j8 engages parallel cache lanes"
        (crWorkersUsed got > 1)
      receiptOne <- writeCachePar 1 tasks
      case receiptOne of
        Right gotOne -> do
          checkEq ref "regression: -j1 parallel uses exactly one lane"
            1 (crWorkersUsed gotOne)
          checkEq ref "regression: -j1 parallel equals sequential"
            (crDigest expected) (crDigest gotOne)
        Left err -> do
          check ref "regression: -j1 parallel cache write succeeds" False
          hPutStrLn stderr ("  " ++ err)
    (Left err, _par) -> do
      check ref "regression: sequential cache reference seals" False
      hPutStrLn stderr ("  " ++ err)
    (_seq, Left err) -> do
      check ref "regression: -j8 parallel cache write succeeds" False
      hPutStrLn stderr ("  " ++ err)

-- | Shuffled input-file order keeps every canonical digest on the
-- real pipeline.
testRegressionShuffledInputs :: Counter -> IO ()
testRegressionShuffledInputs ref = do
  resultAB <- compileDeclUnit 8 [("A.hs", fixtureDiamondA), ("B.hs", fixtureDiamondB)]
  resultBA <- compileDeclUnit 8 [("B.hs", fixtureDiamondB), ("A.hs", fixtureDiamondA)]
  case (resultAB, resultBA) of
    (Right duAB, Right duBA) -> do
      check ref "regression: shuffled pipeline inputs compile" True
      checkEq ref "regression: shuffled inputs keep bundle bytes"
        (unitBundleBytes duAB) (unitBundleBytes duBA)
      checkEq ref "regression: shuffled inputs keep manifest digest"
        (unitManifestDigest duAB) (unitManifestDigest duBA)
    _otherwise -> check ref "regression: shuffled pipeline inputs compile" False

-- ------------------------------------------------------------ positive

-- | End-to-end wiring probe: compile one corpus on @-j1@, @-j2@,
-- @-j4@, and @-j8@, then require identical bundle archives,
-- manifests, and cache receipts across every worker count.
testPositiveCorpus :: Counter -> String -> [(String, String)] -> IO ()
testPositiveCorpus ref tag files = do
  u1 <- mustCompileJn ref ("positive: " ++ tag ++ " compiles on -j1") 1 files
  u2 <- mustCompileJn ref ("positive: " ++ tag ++ " compiles on -j2") 2 files
  u4 <- mustCompileJn ref ("positive: " ++ tag ++ " compiles on -j4") 4 files
  u8 <- mustCompileJn ref ("positive: " ++ tag ++ " compiles on -j8") 8 files
  case (u1, u2, u4, u8) of
    (Just du1, Just du2, Just du4, Just du8) -> do
      checkEq ref ("positive: " ++ tag ++ " -j1 vs -j2 bundle bytes")
        (unitBundleBytes du1) (unitBundleBytes du2)
      checkEq ref ("positive: " ++ tag ++ " -j1 vs -j4 bundle bytes")
        (unitBundleBytes du1) (unitBundleBytes du4)
      checkEq ref ("positive: " ++ tag ++ " -j1 vs -j8 bundle bytes")
        (unitBundleBytes du1) (unitBundleBytes du8)
      checkEq ref ("positive: " ++ tag ++ " -j1 vs -j8 bundle digest")
        (fmap bundleDigestOf (unitBundleBytes du1))
        (fmap bundleDigestOf (unitBundleBytes du8))
      checkEq ref ("positive: " ++ tag ++ " -j1 vs -j8 manifest digest")
        (unitManifestDigest du1) (unitManifestDigest du8)
      let tasks = unitCacheTasks du8
      rSeq <- case writeCacheSeq tasks of
        Left err -> do
          check ref ("positive: " ++ tag ++ " sequential cache seals") False
          hPutStrLn stderr ("  " ++ err)
          return Nothing
        Right receipt -> do
          check ref ("positive: " ++ tag ++ " sequential cache seals") True
          return (Just receipt)
      rPar <- writeCachePar 8 tasks
      case (rSeq, rPar) of
        (Just expected, Right got) -> do
          checkEq ref ("positive: " ++ tag ++ " -j1 vs -j8 cache digests")
            (crDigest expected) (crDigest got)
          checkEq ref ("positive: " ++ tag ++ " -j1 vs -j8 cache bytes")
            (crBytes expected) (crBytes got)
        _missing -> check ref ("positive: " ++ tag ++ " cache seals on -j8") False
    _missing -> return ()

-- | Diamond corpus: one cross-file mutual-recursion SCC keeps one
-- bundle entry with identical digests on every worker count.
testPositiveDiamond :: Counter -> IO ()
testPositiveDiamond ref = do
  testPositiveCorpus ref "diamond"
    [("A.hs", fixtureDiamondA), ("B.hs", fixtureDiamondB)]
  result <- compileDeclUnit 8 [("A.hs", fixtureDiamondA), ("B.hs", fixtureDiamondB)]
  case result of
    Left _err -> check ref "positive: diamond bundle has one entry" False
    Right du -> case unitEntries du of
      Left _err -> check ref "positive: diamond bundle has one entry" False
      Right entries ->
        checkEq ref "positive: diamond bundle has one entry" 1 (length entries)

-- | Wide corpus: 24 independent declarations shard into 24 entries
-- with pairwise-distinct keys; repeated @-j8@ runs agree bit-for-bit.
testPositiveWide :: Counter -> IO ()
testPositiveWide ref = do
  testPositiveCorpus ref "wide" [("Wide.hs", wideFixture 24)]
  first <- mustCompileJn ref "positive: wide compiles on -j8" 8
    [("Wide.hs", wideFixture 24)]
  case first of
    Nothing -> return ()
    Just du1 -> case unitEntries du1 of
      Left _err -> check ref "positive: wide bundle has 24 entries" False
      Right entries -> do
        checkEq ref "positive: wide bundle has 24 entries" 24 (length entries)
        let keys = sort [beKey entry | entry <- entries]
        check ref "positive: wide bundle keys are pairwise distinct"
          (keys == sortUniq keys)
        check ref "positive: wide bundle digests are 64 hex digits"
          (all (== 64) (map (length . beKey) entries))
        again <- mustCompileJn ref "positive: wide recompiles on -j8" 8
          [("Wide.hs", wideFixture 24)]
        case again of
          Nothing -> return ()
          Just du2 ->
            checkEq ref "positive: repeated -j8 seals identical bundles"
              (unitBundleBytes du1) (unitBundleBytes du2)
  where
    sortUniq items = case sort items of
      [] -> []
      [only] -> [only]
      (first : second : rest) -> case first == second of
        True -> sortUniq (second : rest)
        False -> first : sortUniq (second : rest)

-- | Chain corpus: 8 deep waves keep cut order behind one barrier per
-- wave, identical on @-j1@ and @-j8@.
testPositiveChain :: Counter -> IO ()
testPositiveChain ref =
  testPositiveCorpus ref "chain" [("Chain.hs", chainFixture 8)]

-- | Boundary: the empty bundle seals a header-only archive that
-- verifies back to no entries with a stable digest.
testPositiveBoundary :: Counter -> IO ()
testPositiveBoundary ref = do
  let bytes = renderBundle []
  checkEq ref "positive: empty bundle verifies to no entries"
    (verifyBundle bytes) (Right [])
  checkEq ref "positive: empty bundle digest is stable"
    (bundleDigestOf bytes) (bundleDigestOf (renderBundle []))
  case verifyBundle bytes of
    Left _err -> check ref "positive: empty cache seals nothing" False
    Right _entries -> case writeCacheSeq [] of
      Left _err -> check ref "positive: empty cache seals nothing" False
      Right receipt -> do
        checkEq ref "positive: empty cache seals nothing" 0 (crCount receipt)
        checkEq ref "positive: empty cache uses no lanes" 0 (crWorkersUsed receipt)
        checkEq ref "positive: empty bundle digest is 64 hex digits"
          64 (length (bundleDigestOf bytes))

-- | Boundary: a single entry round-trips through render and verify
-- with its payload intact.
testPositiveSingle :: Counter -> IO ()
testPositiveSingle ref = case synEntry "scc:only" of
  Left _err -> check ref "positive: single entry round-trips" False
  Right entry -> case verifyBundle (renderBundle [entry]) of
    Left _err -> check ref "positive: single entry round-trips" False
    Right [got] -> do
      checkEq ref "positive: single entry round-trips"
        (beLabel entry) (beLabel got)
      checkEq ref "positive: single entry keeps its payload"
        (bePayload entry) (bePayload got)
    Right _many -> check ref "positive: single entry round-trips" False

-- | The manifest sorts pairs before rendering: a shuffled pair order
-- seals the same digest.
testPositiveManifestOrder :: Counter -> IO ()
testPositiveManifestOrder ref = do
  entries <- synEntries ref 8
  case entries of
    [] -> return ()
    _present : _rest -> do
      let pairs = [(beLabel entry, beKey entry) | entry <- entries]
          digestFwd = manifestDigestOf pairs
          digestRev = manifestDigestOf (reverse pairs)
      checkEq ref "positive: manifest digest ignores pair order"
        digestFwd digestRev
      case digestFwd of
        Left _err -> check ref "positive: manifest seals 64 hex digits" False
        Right digest ->
          checkEq ref "positive: manifest seals 64 hex digits" 64 (length digest)

-- | The intact bundle verifies back to its canonical entries.
testPositiveVerifyRoundTrip :: Counter -> IO ()
testPositiveVerifyRoundTrip ref = do
  entries <- synEntries ref 10
  case entries of
    [] -> return ()
    _present : _rest ->
      checkEq ref "positive: bundle verifies to canonical entries"
        (verifyBundle (renderBundle entries))
        (Right (sortBundleEntries entries))

-- ------------------------------------------------------------ negative

-- | Replace the first occurrence of one needle (needles here are
-- non-empty by construction).
replaceFirst :: String -> String -> String -> String
replaceFirst needle replacement input = case needle of
  [] -> input
  _wanted : _more -> go input
  where
    go remaining =
      let (prefix, after) = splitAt (length needle) remaining
      in case prefix == needle of
        True -> replacement ++ after
        False -> case remaining of
          [] -> []
          (c : rest) -> c : go rest

-- | Flip the first bundle key character into non-hex territory, so
-- the seal must fail closed on integrity rather than drift.
spoilFirstKey :: String -> String
spoilFirstKey input = go input
  where
    go remaining =
      let (prefix, after) = splitAt 4 remaining
      in case prefix == "key:" of
        True -> case after of
          [] -> remaining
          (_c : rest) -> prefix ++ "Z" ++ rest
        False -> case remaining of
          [] -> []
          (c : rest) -> c : go rest

testNegativeKeysAndLabels :: Counter -> IO ()
testNegativeKeysAndLabels ref = do
  mustFailJn ref "negative: short key refused"
    (return (mkBundleEntry "scc:a" "abc" (BSC.pack "p")))
    ("wrong length" `isInfixOf`)
  mustFailJn ref "negative: uppercase key refused"
    (return (mkBundleEntry "scc:a" (replicate 64 'A') (BSC.pack "p")))
    ("lowercase" `isInfixOf`)
  mustFailJn ref "negative: empty label refused"
    (return (mkBundleEntry "" (replicate 64 'a') (BSC.pack "p")))
    ("empty" `isInfixOf`)
  mustFailJn ref "negative: absolute-path label refused"
    (return (mkBundleEntry "/tmp/evil" (replicate 64 'a') (BSC.pack "p")))
    ("unsafe" `isInfixOf`)
  mustFailJn ref "negative: dotdot label refused"
    (return (mkBundleEntry "scc:a..b" (replicate 64 'a') (BSC.pack "p")))
    (".." `isInfixOf`)

testNegativeDuplicates :: Counter -> IO ()
testNegativeDuplicates ref = do
  let tasks = [synTask "scc:dup", synTask "scc:dup"]
  mustFailJn ref "negative: duplicate cache label refused (seq)"
    (return (writeCacheSeq tasks))
    ("duplicate" `isInfixOf`)
  dupPar <- writeCachePar 8 tasks
  case dupPar of
    Left err -> check ref "negative: duplicate cache label refused (par)"
      ("duplicate" `isInfixOf` err)
    Right _receipt -> check ref "negative: duplicate cache label refused (par)" False

testNegativeBundleTamper :: Counter -> IO ()
testNegativeBundleTamper ref = do
  entries <- synEntries ref 6
  case entries of
    [] -> return ()
    first : rest -> case rest of
      [] -> check ref "negative: tamper corpus has two entries" False
      second : _more -> do
        let bytes = renderBundle entries
            text = BSC.unpack bytes
        -- An unsorted archive (descending frames behind a kept
        -- count) is refused loudly instead of linking out of order.
        -- The synthetic labels arrive descending, so the first two
        -- entries are already out of canonical order.
        let unsorted =
              BSC.pack "pkgcas-bundle:v1\ncount:2\n"
                `B.append` renderEntryFrame first
                `B.append` renderEntryFrame second
        mustFailJn ref "negative: unsorted bundle refused"
          (return (verifyBundle unsorted))
          ("canonical order" `isInfixOf`)
        -- A truncated archive never addresses a prefix: the first
        -- 40 bytes cut the opening frame mid-header.
        mustFailJn ref "negative: truncated bundle refused"
          (return (verifyBundle (B.take 40 bytes)))
          ("truncat" `isInfixOf`)
        -- Non-zero builder metadata is refused, never linked.
        mustFailJn ref "negative: non-zero mode metadata refused"
          (return (verifyBundle (BSC.pack (replaceFirst "mode:0" "mode:7" text))))
          ("mode" `isInfixOf`)
        mustFailJn ref "negative: non-zero mtime metadata refused"
          (return (verifyBundle (BSC.pack (replaceFirst "mtime:0" "mtime:9" text))))
          ("mtime" `isInfixOf`)
        -- A declared size that disagrees with the payload is refused.
        let sizeTag = "size:" ++ show (B.length (bePayload first))
            wrongTag = "size:" ++ show (B.length (bePayload first) + 1)
        mustFailJn ref "negative: size mismatch refused"
          (return (verifyBundle (BSC.pack (replaceFirst sizeTag wrongTag text))))
          ("end-entry" `isInfixOf`)
        -- Trailing bytes after the last frame are refused.
        mustFailJn ref "negative: trailing bytes refused"
          (return (verifyBundle (bytes `B.append` BSC.pack "EXTRA")))
          ("trailing" `isInfixOf`)
        -- A tampered content key fails closed on integrity.
        mustFailJn ref "negative: tampered bundle key refused"
          (return (verifyBundle (BSC.pack (spoilFirstKey text))))
          ("lowercase" `isInfixOf`)
        -- A bad archive tag is refused before any frame is read.
        mustFailJn ref "negative: bad frame tag refused"
          (return (verifyBundle (BSC.pack (replaceFirst "pkgcas-bundle:v1" "pkgcas-BUNDLE:v1" text))))
          ("tag" `isInfixOf`)

testNegativeManifestAndCache :: Counter -> IO ()
testNegativeManifestAndCache ref = do
  entries <- synEntries ref 4
  case entries of
    [] -> return ()
    first : _rest -> do
      let pairs = [(beLabel entry, beKey entry) | entry <- entries]
          tampered =
            [(beLabel first, 'Z' : drop 1 (beKey first))]
              ++ [(beLabel entry, beKey entry) | entry <- drop 1 entries]
      mustFailJn ref "negative: tampered manifest key refused"
        (return (manifestDigestOf tampered))
        ("lowercase" `isInfixOf`)
      case manifestDigestOf pairs of
        Left _err -> check ref "negative: intact manifest seals" False
        Right _digest -> check ref "negative: intact manifest seals" True
  mustFailJn ref "negative: cache payload newline refused"
    (return (renderCacheFrame (CacheTask "scc:nl" "bad\npayload")))
    ("newline" `isInfixOf`)
  let tasks = map synTask (synLabels 8)
  case writeCacheSeq tasks of
    Left _err -> check ref "negative: drifted cache receipt refused" False
    Right receipt -> case verifyCacheReceipt receipt (drop 1 tasks) of
      Left _err -> check ref "negative: drifted cache receipt refused" True
      Right () -> check ref "negative: drifted cache receipt refused" False

testNegativeRefusals :: Counter -> IO ()
testNegativeRefusals ref = do
  mustFailJn ref "negative: ill-typed body refused"
    (compileDeclUnit 8 [("Bad.hs", "module Bad (f) where\nf :: Int\nf = True\n")])
    ("typecheck" `isInfixOf`)
  mustFailJn ref "negative: duplicate occurrence refused"
    (compileDeclUnit 8
      [ ("A.hs", "module A (f) where\nf :: Int\nf = 1\n")
      , ("B.hs", "module B (f) where\nf :: Int\nf = 2\n")
      ])
    ("duplicate" `isInfixOf`)
  mustFailJn ref "negative: empty source refused"
    (compileDeclUnit 8 [("Empty.hs", "")])
    ("parse" `isInfixOf`)

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  testRegressionArrivalDrift ref
  testRegressionThreadedArrival ref
  testRegressionLanesHonored ref
  testRegressionShuffledInputs ref
  testPositiveDiamond ref
  testPositiveWide ref
  testPositiveChain ref
  testPositiveBoundary ref
  testPositiveSingle ref
  testPositiveManifestOrder ref
  testPositiveVerifyRoundTrip ref
  testNegativeKeysAndLabels ref
  testNegativeDuplicates ref
  testNegativeBundleTamper ref
  testNegativeManifestAndCache ref
  testNegativeRefusals ref
  (passed, failed) <- readIORef ref
  let total = passed + failed
  putStrLn ("passed " ++ show passed ++ "/" ++ show total ++ " checks")
  case failed of
    0 -> exitSuccess
    _otherwise -> exitFailure
