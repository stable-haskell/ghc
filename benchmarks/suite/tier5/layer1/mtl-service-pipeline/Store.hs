{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- TVar-backed store for the Tier 5 service pipeline.
module Store
  ( newStore
  , commit
  , snapshot
  ) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar)
import Types (Env (..))

newStore :: IO (TVar [(Int, Int)])
newStore = newTVarIO []

commit :: Env -> Int -> Int -> IO ()
commit env k v =
  atomically (modifyTVar' (envStore env) ((k, v) :))

snapshot :: Env -> IO [(Int, Int)]
snapshot env = atomically (readTVar (envStore env))
