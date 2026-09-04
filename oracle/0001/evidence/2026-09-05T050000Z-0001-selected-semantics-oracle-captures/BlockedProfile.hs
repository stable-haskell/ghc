-- SPDX-License-Identifier: Apache-2.0
-- Probe: GHC's actual blocked-indefinitely classification.
module Main (main) where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import System.Timeout (timeout)

classify :: IO () -> IO String
classify act = do
  r <- try act
  pure $ case r of
    Right ()                            -> "completed"
    Left e | Just BlockedIndefinitelyOnMVar <- fromException e -> "BlockedIndefinitelyOnMVar"
           | Just BlockedIndefinitelyOnSTM  <- fromException e -> "BlockedIndefinitelyOnSTM"
           | otherwise                                          -> "other"

-- run an action in its own fiber; report its classification or a timeout
inFiber :: IO () -> IO String
inFiber act = do
  box <- newEmptyMVar
  _ <- forkIO (classify act >>= putMVar box)
  r <- timeout 3000000 (takeMVar box)
  pure (maybe "TIMEOUT-no-classification" id r)

-- DEAD-002: closed mutual MVar cycle, no external writer.
dead002 :: IO String
dead002 = do
  mvA <- newEmptyMVar :: IO (MVar ())
  mvB <- newEmptyMVar :: IO (MVar ())
  a <- inFiber (takeMVar mvB >>= putMVar mvA)
  b <- inFiber (takeMVar mvA >>= putMVar mvB)
  pure ("A=" ++ a ++ ",B=" ++ b)

-- DEAD-004: a live ThreadId is held while the resource is otherwise dead.
dead004 :: IO String
dead004 = do
  mv <- newEmptyMVar :: IO (MVar ())
  box <- newEmptyMVar
  tid <- forkIO (classify (takeMVar mv) >>= putMVar box)
  r <- timeout 3000000 (takeMVar box)
  n <- evaluate (length (show tid))   -- ThreadId demonstrably still live here
  pure ("tidLive=" ++ show (n > 0) ++ ",blocked=" ++ maybe "TIMEOUT" id r)

-- DEAD-005: retry on a TVar nobody can ever write.
dead005 :: IO String
dead005 = do
  tv <- newTVarIO (0 :: Int)
  inFiber (atomically (do v <- readTVar tv; if v > 0 then pure () else retry))

main :: IO ()
main = do
  a <- dead002
  b <- dead004
  c <- dead005
  print ("BLOCKPROFILE", a, b, c)
