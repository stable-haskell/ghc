-- SPDX-License-Identifier: Apache-2.0
-- Corrected DEAD-002 probe: fork BOTH fibers so the cycle exists, THEN observe.
module Main (main) where
import Control.Concurrent
import Control.Exception
import System.Timeout (timeout)

classify :: IO () -> IO String
classify act = do
  r <- try act
  pure $ case r of
    Right ()                            -> "completed"
    Left e | Just BlockedIndefinitelyOnMVar <- fromException e -> "BLOCKED"
           | otherwise                                          -> "other"

main :: IO ()
main = do
  mvA <- newEmptyMVar :: IO (MVar ())
  mvB <- newEmptyMVar :: IO (MVar ())
  boxA <- newEmptyMVar; boxB <- newEmptyMVar
  -- fork BOTH first: the cycle must exist before either is observed
  _ <- forkIO (classify (takeMVar mvB >>= putMVar mvA) >>= putMVar boxA)
  _ <- forkIO (classify (takeMVar mvA >>= putMVar mvB) >>= putMVar boxB)
  a <- timeout 5000000 (takeMVar boxA)
  b <- timeout 5000000 (takeMVar boxB)
  let cnt = length (filter (== Just "BLOCKED") [a, b])
  print ("S2FIXED", a, b, "classifiedCount=" ++ show cnt)
