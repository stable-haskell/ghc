-- SPDX-License-Identifier: Apache-2.0
-- | Native oracle for MVarBlockCont: block+resume after take, read, and put
-- (forkIO barriers). Fingerprint matches jvm_entry (105106085).
module Main (main) where
import Control.Concurrent
import GHC.Conc (ThreadStatus(..), BlockReason(..), threadStatus)

waitBlocked :: ThreadId -> IO ()
waitBlocked tid = do
  st <- threadStatus tid
  case st of
    ThreadBlocked BlockedOnMVar -> return ()
    _ -> do
      yield
      waitBlocked tid

main :: IO ()
main = do
  -- take: park until putter fills; resume continues with (+100).
  mTake <- newEmptyMVar :: IO (MVar Int)
  _ <- forkIO $ putMVar mTake 5
  t <- takeMVar mTake
  let takeR = t + 100

  -- read: park until putter fills; resume continues with (+100).
  mRead <- newEmptyMVar :: IO (MVar Int)
  _ <- forkIO $ putMVar mRead 5
  r <- readMVar mRead
  let readR = r + 100

  -- put: fill, park a putter, take wakes it; putter continuation (+1000).
  mPut <- newEmptyMVar :: IO (MVar Int)
  putMVar mPut (0 :: Int)
  putDone <- newEmptyMVar :: IO (MVar Int)
  putter <- forkIO $ do
    putMVar mPut (85 :: Int)
    putMVar putDone (85 + 1000)
  waitBlocked putter
  _ <- takeMVar mPut
  putR <- takeMVar putDone

  print (takeR * 1000000 + readR * 1000 + putR)
