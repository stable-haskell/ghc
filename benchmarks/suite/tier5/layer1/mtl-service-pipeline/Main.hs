{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family 4: mtl-service-pipeline (Layer 1) driver.
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import qualified Control.Monad.Catch as C
import Types (Env (..), Metrics (..), Request (..), Response (..))
import qualified Store
import Service (runApp, runBatch)

genRequests :: Int -> Int -> [Request]
genRequests n seed = go 0 []
  where
    go i acc
      | i >= n = reverse acc
      | otherwise =
          let payload
                | i `mod` 10 == 9 = []
                | otherwise = [i * 3 + j | j <- [0 .. (i `mod` 8)]]
              key
                | i `mod` 17 == 16 = -(i + 1)
                | otherwise = i `mod` 1024
           in go (i + 1) (Request (seed * 100000 + i) key payload : acc)

respDigest :: Response -> Int
respDigest (Ok i s) = i * 31 + s
respDigest (Recovered i t) = i * 31 + t - 1000000

kernel :: Int -> Int -> IO Int
kernel n seed = do
  store <- Store.newStore
  let env = Env store 64
      reqs = genRequests n seed
  C.bracket_ (pure ()) (pure ()) $ do
    res <- runApp env (Metrics 0 0) (runBatch reqs)
    case res of
      Left e -> error ("mtl-service-pipeline: uncaught: " ++ show e)
      Right (responses, metrics) -> do
        snaps <- Store.snapshot env
        let digest = foldl' (\a r -> mix a (respDigest r)) 0 responses
            total = mProcessed metrics + mRecovered metrics
        if total /= n
          then error "mtl-service-pipeline: processed + recovered /= total"
          else
            if length snaps /= n
              then error "mtl-service-pipeline: store size mismatch"
              else pure (fromIntegral (maskResult (mix digest (fromIntegral (mProcessed metrics * 1000 + mRecovered metrics)))))

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> read v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = getParam params "requests" 20000 200
      !_ = n
  pure (\seed -> kernel n seed)

main :: IO ()
main = runBenchmark "mtl-service-pipeline" prepare
