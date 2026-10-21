-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import GHC.Internal.Conc.Sync
  ( atomically, newTVarIO, orElse, readTVar, retry, writeTVar )

check :: String -> Bool -> IO ()
check label ok =
  if ok then putStrLn ("ok " ++ label) else error ("FAIL " ++ label)

parentWriteVisible :: IO ()
parentWriteVisible = do
  value <- newTVarIO (0 :: Int)
  observed <- atomically $ do
    writeTVar value 1
    direct <- orElse (readTVar value) (pure (-1))
    -- The inner branch is two child logs below the enclosing transaction;
    -- no intermediate write shadows the grandparent's pending value.
    nested <- orElse (orElse (readTVar value) (pure (-2))) (pure (-3))
    final <- readTVar value
    pure (direct, nested, final)
  check "orElse reads enclosing and grandparent writes" (observed == (1, 1, 1))

nearestNestedWrite :: IO ()
nearestNestedWrite = do
  value <- newTVarIO (0 :: Int)
  observed <- atomically $ do
    writeTVar value 1
    nested <- orElse
      (do
        writeTVar value 2
        orElse (readTVar value) (pure (-1)))
      (pure (-2))
    final <- readTVar value
    pure (nested, final)
  check "nested orElse reads nearest pending write" (observed == (2, 2))

retryDiscardsChildWrite :: IO ()
retryDiscardsChildWrite = do
  value <- newTVarIO (0 :: Int)
  observed <- atomically $ do
    writeTVar value 5
    selected <- orElse
      (writeTVar value 99 >> retry)
      (readTVar value)
    final <- readTVar value
    pure (selected, final)
  check "retry discards branch write and keeps enclosing write"
    (observed == (5, 5))

main :: IO ()
main = do
  parentWriteVisible
  nearestNestedWrite
  retryDiscardsChildWrite
