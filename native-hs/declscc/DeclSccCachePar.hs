-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic parallel @.pkg-cas@ cache write barrier for
-- reproducible @-jN@ builds.
--
-- 'writeCachePar' writes every cache task on a round-robin @forkIO@
-- pool behind a single barrier and merges the rendered frames back in
-- canonical task order, so @-j1@ ('writeCacheSeq', the exact
-- sequential reference) and @-jN@ seal bit-for-bit identical cache
-- bytes and SHA-256 digests regardless of thread scheduling order.
-- Task content keys ('cacheKeyOf') derive only from the schedule-blind
-- label plus payload content, never from worker identity or arrival
-- order, so there is no @-j1@ versus @-jN@ key mismatch; per-task
-- worker evidence is reporting-only and never feeds a digest.
--
-- Only @base@ and @containers@ are used (INV-COMP-006): hashing goes
-- only through 'MstgCasHasher' (OS crypto), never hand-written
-- cryptography.
--
-- See Note [Deterministic DeclScc Parallel Cache].
--
-- Note [Deterministic DeclScc Parallel Cache]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Cache reproducibility rests on three barrier facts. First, tasks are
-- schedule-blind: every key hashes only its label plus payload under a
-- fixed tag, worker sharding is a pure function of canonical task
-- position (@i `mod` n@, never of thread timing), and every frame
-- carries only zeroed metadata (@mode:0@, @uid:0@, @gid:0@,
-- @mtime:0@), so a task's bytes cannot observe sibling scheduling.
-- Second, the merge is canonical: tasks return through per-task slots
-- in task order and frames concatenate in that order, so arrival order
-- is unobservable; the first failure in canonical task order wins on
-- every worker count. Third, evidence is reporting-only: the
-- per-task worker assignment proves the parallel lanes engaged, but
-- no digest, frame, or emitted byte reads it.
module DeclSccCachePar
  ( CacheTask (..)
  , CacheReceipt (..)
  , cacheKeyOf
  , renderCacheFrame
  , writeCacheSeq
  , writeCachePar
  , verifyCacheReceipt
  ) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Data.List (sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC

import qualified MstgCasHasher as Cas
import PkgCasBundle (checkKey, checkLabel)

-- | One cache write task: the SCC label plus its canonical payload
-- text. Labels name occurrences only; payloads carry no newlines so
-- frame delimiters stay unambiguous.
-- See Note [Deterministic DeclScc Parallel Cache].
data CacheTask = CacheTask
  { ctLabel :: String
  , ctPayload :: String
  } deriving (Eq, Show)

-- | Accepted cache write evidence: the sealed digest, the exact cache
-- bytes, the entry count, and the reporting-only worker lane count.
-- See Note [Deterministic DeclScc Parallel Cache].
data CacheReceipt = CacheReceipt
  { crDigest :: String
  , crBytes :: String
  , crCount :: Int
  , crWorkersUsed :: Int
  } deriving (Eq, Show)

-- | Schedule-blind content key of one cache task: the label plus the
-- payload hashed once through 'MstgCasHasher' (OS crypto) under a
-- fixed tag. Worker identity never feeds the key, so @-j1@ and @-jN@
-- address the identical entry.
-- See Note [Deterministic DeclScc Parallel Cache].
cacheKeyOf :: String -> String -> String
cacheKeyOf label payload =
  Cas.hashToHex (Cas.hashRaw (BSC.pack ("pkgcas-cache-key:v1:" ++ label ++ ":" ++ payload)))

-- | Require one payload to be frame-safe: no newline characters, so a
-- payload can never mimic a frame delimiter. Empty payloads are
-- accepted (they render as an empty field).
-- See Note [Deterministic DeclScc Parallel Cache].
checkPayload :: String -> Either String ()
checkPayload payload = case any (== '\n') payload of
  True -> Left "declscc cache: task payload carries a newline"
  False -> Right ()

-- | Render one cache frame: fixed zeroed metadata lines plus the
-- schedule-blind content key. Rendering never observes worker
-- identity or arrival order.
-- See Note [Deterministic DeclScc Parallel Cache].
renderCacheFrame :: CacheTask -> Either String String
renderCacheFrame task = do
  checkLabel (ctLabel task)
  checkPayload (ctPayload task)
  let key = cacheKeyOf (ctLabel task) (ctPayload task)
  checkKey key
  Right
    ( "cache-entry:v1\n"
      ++ "label=" ++ ctLabel task ++ "\n"
      ++ "key=" ++ key ++ "\n"
      ++ "mode:0\nuid:0\ngid:0\nmtime:0\n"
      ++ "payload=" ++ ctPayload task ++ "\n"
    )

-- | Canonical task order: strictly ascending by label.
-- See Note [Deterministic DeclScc Parallel Cache].
sortCacheTasks :: [CacheTask] -> [CacheTask]
sortCacheTasks = sortBy (comparing ctLabel)

-- | Require canonical tasks to carry pairwise-distinct labels: a
-- duplicate label fails closed loudly before any byte is written.
-- See Note [Deterministic DeclScc Parallel Cache].
checkDistinctLabels :: [CacheTask] -> Either String ()
checkDistinctLabels tasks = case tasks of
  [] -> Right ()
  [_single] -> Right ()
  (first : second : rest) -> case ctLabel first == ctLabel second of
    True ->
      Left ("declscc cache: duplicate cache task label: "
        ++ show (ctLabel first))
    False -> checkDistinctLabels (second : rest)

-- | Seal one receipt over canonical frames: the digest is one
-- OS-crypto SHA-256 over the exact concatenated bytes.
-- See Note [Deterministic DeclScc Parallel Cache].
sealReceipt :: [String] -> Int -> CacheReceipt
sealReceipt frames workers =
  CacheReceipt
    { crDigest = Cas.hashToHex (Cas.hashRaw (BSC.pack (concat frames)))
    , crBytes = concat frames
    , crCount = length frames
    , crWorkersUsed = workers
    }

-- | Sequential reference: sort canonically, refuse duplicates, render
-- every frame in order. The first failure in canonical order wins.
-- See Note [Deterministic DeclScc Parallel Cache].
writeCacheSeq :: [CacheTask] -> Either String CacheReceipt
writeCacheSeq tasks = do
  let ordered = sortCacheTasks tasks
  checkDistinctLabels ordered
  frames <- mapM renderCacheFrame ordered
  case frames of
    [] -> Right (sealReceipt [] 0)
    _nonEmpty : _rest -> Right (sealReceipt frames 1)

-- | First cache error in canonical task order, if any.
-- See Note [Deterministic DeclScc Parallel Cache].
firstCacheFailure :: [(Either String String, Int)] -> Maybe String
firstCacheFailure remaining = case remaining of
  [] -> Nothing
  ((Left cacheErr, _wid) : _rest) -> Just cacheErr
  ((Right _frame, _wid) : rest) -> firstCacheFailure rest

-- | Deterministic parallel cache writer over @N@ workers (@N < 1@
-- means one worker). Tasks shard round-robin over canonical task
-- position, render on the shared pool behind a single barrier, and
-- merge back in canonical task order, so the sealed bytes and digest
-- agree bit-for-bit with 'writeCacheSeq' on every worker count. The
-- first failure in canonical task order wins, exactly like the
-- sequential reference.
-- See Note [Deterministic DeclScc Parallel Cache].
writeCachePar :: Int -> [CacheTask] -> IO (Either String CacheReceipt)
writeCachePar nWorkers tasks =
  case sortCacheTasks tasks of
    [] -> return (Right (sealReceipt [] 0))
    ordered -> case checkDistinctLabels ordered of
      Left cacheErr -> return (Left cacheErr)
      Right () -> do
        results <- runCacheTasks nWorkers ordered
        case firstCacheFailure results of
          Just cacheErr -> return (Left cacheErr)
          Nothing -> do
            let frames =
                  [frame | (Right frame, _wid) <- results]
                used = countCacheWorkers results
            return (Right (sealReceipt frames used))

-- | Count distinct worker lanes that rendered at least one task.
-- Reporting-only: the count never feeds a digest or frame.
-- See Note [Deterministic DeclScc Parallel Cache].
countCacheWorkers :: [(Either String String, Int)] -> Int
countCacheWorkers results =
  Set.size (Set.fromList [wid | (_result, wid) <- results])

-- | Render one wave of cache tasks on a pool of @N@ workers. Worker
-- assignment is a pure function of canonical task position, and
-- results return in task order, so scheduling is deterministic.
-- See Note [Deterministic DeclScc Parallel Cache].
runCacheTasks :: Int
              -> [CacheTask]
              -> IO [(Either String String, Int)]
runCacheTasks nWorkers ordered = do
  slots <- mapM (const newEmptyMVar) ordered
  let pairs = zip ordered slots
      n = min (max 1 nWorkers) (length pairs)
      -- See Note [B3 DeclSCC Perf] in 'DeclSccGraph': lane shares
      -- come from one range partition (each pair visits one bucket),
      -- not one full scan per lane; per-lane lists are reversed back
      -- to canonical order.
      byWorkerMap = Map.fromListWith (++)
        [(pos `mod` n, [(task, slot)])
        | (pos, (task, slot)) <- zip [0 :: Int ..] pairs]
      byWorker wid =
        reverse (Map.findWithDefault [] wid byWorkerMap)
  mapM_ (\wid -> forkIO (mapM_ (runCacheTask wid) (byWorker wid))) [0 .. n - 1]
  mapM takeMVar slots
  where
    runCacheTask wid (task, slot) =
      putMVar slot (renderCacheFrame task, wid)

-- | Recompute the sequential receipt and require bit-for-bit
-- agreement: any schedule drift between the parallel receipt and the
-- reference fails closed loudly.
-- See Note [Deterministic DeclScc Parallel Cache].
verifyCacheReceipt :: CacheReceipt -> [CacheTask] -> Either String ()
verifyCacheReceipt receipt tasks = do
  expected <- writeCacheSeq tasks
  case crDigest receipt == crDigest expected of
    False -> Left "declscc cache: parallel receipt drifted from sequential"
    True -> Right ()
  case crBytes receipt == crBytes expected of
    False -> Left "declscc cache: parallel bytes drifted from sequential"
    True -> Right ()
  case crCount receipt == crCount expected of
    False -> Left "declscc cache: parallel count drifted from sequential"
    True -> Right ()
