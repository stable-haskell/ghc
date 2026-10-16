-- SPDX-License-Identifier: Apache-2.0
module Main where

import GHC.Internal.Conc.Sync (atomically, newTVarIO, orElse, readTVar, retry, writeTVar)

-- Deterministic STM demo: single-threaded, no timing, no blocking. Each
-- case runs fixed transactions and prints its marker only when every
-- predicate holds; a failed predicate raises its distinct error label
-- (no marker, nonzero exit). The test asserts the exact 52 stdout bytes
-- below, rc 0, empty stderr.
--
-- stm:commit: one transaction writes 41 then reads it back; a second
-- transaction reads the committed value.
-- stm:orelse: the left alternative writes 111 then retries (its effects
-- roll back); the right alternative writes 222 and reads it back; a
-- post-commit read observes 222, never 111.
-- stm:nested: nested orElse resolves to the first non-retrying branch
-- (7); the unchosen branch (9) never runs; a post-commit read observes 7.
main :: IO ()
main = do
  putStrLn "stm:start"
  caseCommit
  caseOrElse
  caseNested
  putStrLn "stm:done"

caseCommit :: IO ()
caseCommit = do
  v <- newTVarIO (0 :: Int)
  x <- atomically $ do
    writeTVar v 41
    readTVar v
  y <- atomically (readTVar v)
  if x /= 41
    then error "stm:commit-value"
    else if y /= 41
      then error "stm:commit-readback"
      else putStrLn "stm:commit"

caseOrElse :: IO ()
caseOrElse = do
  v <- newTVarIO (0 :: Int)
  (p, x) <- atomically $
    (do writeTVar v 111
        retry)
    `orElse`
    (do p <- readTVar v
        writeTVar v 222
        x <- readTVar v
        pure (p, x))
  y <- atomically (readTVar v)
  if p /= 0
    then error "stm:orelse-pristine"
    else if x /= 222
      then error "stm:orelse-value"
      else if y /= 222
        then error "stm:orelse-rollback"
        else putStrLn "stm:orelse"

caseNested :: IO ()
caseNested = do
  v <- newTVarIO (0 :: Int)
  let inner = retry `orElse` do
        writeTVar v 7
        readTVar v
      outer = inner `orElse` do
        writeTVar v 9
        readTVar v
  x <- atomically outer
  y <- atomically (readTVar v)
  if x /= 7
    then error "stm:nested-choice"
    else if y /= 7
      then error "stm:nested-commit"
      else putStrLn "stm:nested"
