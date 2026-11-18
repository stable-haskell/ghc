{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family 6: stm-orderbook-p99 (Layer 1).
-- Concurrent limit-order book over STM: per-worker TQueues plus one
-- contended TVar submission counter feed worker fibers; the main thread
-- drains the queues round-robin and matches deterministically, so the
-- functional checksum is stable across runs while submission paths still
-- exercise real STM contention. Per-operation latencies accumulate in an
-- IORef and are flushed to --latency-out with p50/p99/p99.9 percentiles
-- after the benchmark returns (outside the timed region).
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (TQueue, TVar, atomically, isEmptyTQueue, modifyTVar', newTQueueIO, newTVarIO, readTQueue, readTVarIO, writeTQueue)
import Control.Exception (evaluate)
import Control.Monad (forM, forM_, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.IntMap.Strict as IM
import Data.List (sort)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.IO (hPutStrLn, stderr)

data Side = Bid | Ask deriving (Eq, Show)

data Order = Order
  { oSide :: !Side
  , oPrice :: !Int
  , oQty :: !Int
  } deriving (Show)

data Level = Level
  { lQty :: !Int
  , lCount :: !Int
  } deriving (Show)

combineLevel :: Level -> Level -> Level
combineLevel (Level q1 c1) (Level q2 c2) = Level (q1 + q2) (c1 + c2)

-- Deterministic order stream per (seed, worker).
genOrder :: Int -> Int -> Int -> Order
genOrder seed wid i =
  let h = (seed * 2654435761 + wid * 40503 + i * 65599) `mod` 100000
      side = if h `mod` 2 == 0 then Bid else Ask
      price = 90 + (h `mod` 21)
      qty = 1 + ((h `div` 21) `mod` 10)
   in Order side price qty

data Books = Books
  { bBids :: !(IM.IntMap Level)
  , bAsks :: !(IM.IntMap Level)
  , bMatched :: !Int
  }

emptyBooks :: Books
emptyBooks = Books IM.empty IM.empty 0

insertLevel :: Int -> Int -> IM.IntMap Level -> IM.IntMap Level
insertLevel price qty = IM.insertWith combineLevel price (Level qty 1)

matchOrder :: Books -> Order -> Books
matchOrder books (Order side price qty) = go books qty
  where
    go b q
      | q <= 0 = b
      | otherwise =
          case side of
            Bid ->
              case IM.lookupMin (bAsks b) of
                Just (ap, Level aq ac)
                  | ap <= price ->
                      let take_ = min q aq
                          asks1 = if aq == take_ then IM.deleteMin (bAsks b) else IM.insert ap (Level (aq - take_) ac) (bAsks b)
                       in go (b { bAsks = asks1, bMatched = bMatched b + take_ }) (q - take_)
                _ -> b { bBids = insertLevel price q (bBids b) }
            Ask ->
              case IM.lookupMax (bBids b) of
                Just (bp, Level bq bc)
                  | bp >= price ->
                      let take_ = min q bq
                          bids1 = if bq == take_ then IM.deleteMax (bBids b) else IM.insert bp (Level (bq - take_) bc) (bBids b)
                       in go (b { bBids = bids1, bMatched = bMatched b + take_ }) (q - take_)
                _ -> b { bAsks = insertLevel price q (bAsks b) }

-- Deterministic drain: every worker queue is known to hold exactly the
-- orders its worker submitted, so reading them back in worker order is
-- stable across runs regardless of thread scheduling.
drainQueues :: [TQueue Order] -> IO [Order]
drainQueues queues = go [] queues
  where
    go acc [] = pure (reverse acc)
    go acc (q : qs) = do
      mx <- atomically (tryRead q)
      case mx of
        Nothing -> go acc qs
        Just o -> go (o : acc) (qs ++ [q])
    tryRead q = do
      empty <- isEmptyTQueue q
      if empty then pure Nothing else Just <$> readTQueue q

-- Worker: submit deterministically generated orders through its own
-- queue, bump the shared contended counter, record latencies locally.
worker :: Int -> Int -> Int -> TQueue Order -> TVar Int -> IO [Word64]
worker seed workerId n queue counter = go 0 []
  where
    go i acc
      | i >= n = pure (reverse acc)
      | otherwise = do
          let !o = genOrder seed workerId i
          t0 <- getMonotonicTimeNSec
          atomically $ do
            writeTQueue queue o
            modifyTVar' counter (+ 1)
          t1 <- getMonotonicTimeNSec
          go (i + 1) ((t1 - t0) : acc)

kernel :: IORef [Word64] -> Int -> Int -> Int -> IO Int
kernel latRef workers n seed = do
  queues <- forM [0 .. workers - 1] (\_ -> newTQueueIO)
  counter <- newTVarIO (0 :: Int)
  doneVars <- forM [0 .. workers - 1] (\_ -> newEmptyMVar)
  forM_ (zip3 [0 ..] queues doneVars) $ \(wid, q, done) ->
    forkIO $ do
      lats <- worker seed wid n q counter
      atomicModifyIORef' latRef (\xs -> (lats ++ xs, ()))
      putMVar done ()
  forM_ doneVars takeMVar
  orders <- drainQueues queues
  submitted <- readTVarIO counter
  let books = foldl' matchOrder emptyBooks orders
      bidPlaced = sum [oQty o | o <- orders, oSide o == Bid]
      askPlaced = sum [oQty o | o <- orders, oSide o == Ask]
      bidResident = sum [lQty l | l <- IM.elems (bBids books)]
      askResident = sum [lQty l | l <- IM.elems (bAsks books)]
      matched = bMatched books
  _ <- evaluate (bidPlaced + askPlaced + bidResident + askResident + matched)
  let allQtys = map lQty (IM.elems (bBids books)) ++ map lQty (IM.elems (bAsks books))
  when (submitted /= workers * n) (error "stm-orderbook-p99: submitted count mismatch")
  when (bidPlaced /= matched + bidResident) (error "stm-orderbook-p99: bid conservation violated")
  when (askPlaced /= matched + askResident) (error "stm-orderbook-p99: ask conservation violated")
  when (any (< 0) allQtys) (error "stm-orderbook-p99: negative level")
  pure (fromIntegral (maskResult (mix (fromIntegral matched) (fromIntegral (submitted * 1000 + bidResident + askResident)))))

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> read v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

latencyOut :: [String] -> Maybe FilePath
latencyOut [] = Nothing
latencyOut ("--latency-out" : f : _) = Just f
latencyOut (_ : rest) = latencyOut rest

percentile :: [Word64] -> Double -> Word64
percentile [] _ = 0
percentile xs q =
  let sorted = sort xs
      idx = min (length sorted - 1) (floor (q * fromIntegral (length sorted - 1)))
   in sorted !! idx

prepare :: IORef [Word64] -> Params -> IO (Int -> IO Int)
prepare latRef params = do
  let workers = getParam params "workers" 4 4
      n = getParam params "orders_per_worker" 2000 50
      !_ = (workers, n)
  pure (\seed -> kernel latRef workers n seed)

main :: IO ()
main = do
  args <- getArgs
  let mLat = latencyOut args
  latRef <- newIORef []
  runBenchmark "stm-orderbook-p99" (prepare latRef)
  case mLat of
    Nothing -> pure ()
    Just fp -> do
      lats <- readIORef latRef
      let p50 = percentile lats 0.50
          p99 = percentile lats 0.99
          p999 = percentile lats 0.999
      writeFile fp (unlines ["p50 " ++ show p50, "p99 " ++ show p99, "p99.9 " ++ show p999, "samples " ++ show (length lats)])
      hPutStrLn stderr ("stm-orderbook-p99: wrote latency sidecar (" ++ show (length lats) ++ " samples)")
