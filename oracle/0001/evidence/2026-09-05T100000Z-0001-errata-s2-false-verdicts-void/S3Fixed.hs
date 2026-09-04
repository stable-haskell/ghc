-- SPDX-License-Identifier: Apache-2.0
-- Corrected DEAD-004 probe. The original kept main's reference to the MVar
-- alive, so GHC could never declare blocked-indefinitely regardless of the
-- ThreadId. Here the MVar is reachable ONLY from the blocked fiber, and we
-- compare holding vs not holding the ThreadId.
module Main (main) where
import Control.Concurrent
import Control.Exception
import System.Timeout (timeout)
import System.Mem (performGC)

classify :: IO () -> IO String
classify act = do
  r <- try act
  pure $ case r of
    Right ()                            -> "completed"
    Left e | Just BlockedIndefinitelyOnMVar <- fromException e -> "BLOCKED"
           | otherwise                                          -> "other"

-- MVar created INSIDE the fiber: main never holds it.
runCase :: Bool -> IO String
runCase keepTid = do
  box <- newEmptyMVar
  tid <- forkIO $ do
           mv <- newEmptyMVar :: IO (MVar ())
           classify (takeMVar mv) >>= putMVar box
  performGC
  r <- timeout 4000000 (takeMVar box)
  if keepTid
    then do n <- evaluate (length (show tid)); pure (maybe "TIMEOUT" id r ++ ",tidForced=" ++ show (n>0))
    else pure (maybe "TIMEOUT" id r ++ ",tidDropped")

main :: IO ()
main = do
  held    <- runCase True
  dropped <- runCase False
  print ("S3FIXED", "withLiveThreadId=" ++ held, "withoutIt=" ++ dropped)
