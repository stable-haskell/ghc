{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Service layer: ReaderT Env (StateT Metrics (ExceptT AppError IO))
-- request processing with synchronous ExceptT recovery and TVar commits.
module Service
  ( AppM
  , runApp
  , handleRequest
  , runBatch
  ) where

import Control.Monad.Except (ExceptT, catchError, runExceptT, throwError)
import Control.Monad.State (StateT, get, put, runStateT)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Reader (ReaderT, ask, runReaderT)
import Types (AppError (..), Env (..), Metrics (..), Request (..), Response (..))
import qualified Store
import Validation (validate)

type AppM = ReaderT Env (StateT Metrics (ExceptT AppError IO))

runApp :: Env -> Metrics -> AppM a -> IO (Either AppError (a, Metrics))
runApp env metrics action = runExceptT (runStateT (runReaderT action env) metrics)

bumpProcessed :: AppM ()
bumpProcessed = do
  m <- lift get
  lift (put (m { mProcessed = mProcessed m + 1 }))

bumpRecovered :: AppM ()
bumpRecovered = do
  m <- lift get
  lift (put (m { mRecovered = mRecovered m + 1 }))

score :: [Int] -> Int
score = foldl' (\a x -> a * 31 + x) 0

handleRequest :: Request -> AppM Response
handleRequest req =
  (do
    env <- ask
    valid <- case validate (envLimit env) req of
      Left e -> throwError e
      Right v -> pure v
    let s = score (reqPayload valid)
    lift (lift (lift (Store.commit env (reqKey valid) s)))
    bumpProcessed
    pure (Ok (reqId valid) s))
  `catchError` \e -> do
    env <- ask
    let tombstone = case e of
          EmptyPayload i -> -i - 1
          NegativeKey i -> -i - 2
          OversizePayload i _ -> -i - 3
    lift (lift (lift (Store.commit env (reqId req) tombstone)))
    bumpRecovered
    pure (Recovered (reqId req) tombstone)

runBatch :: [Request] -> AppM [Response]
runBatch = mapM handleRequest
