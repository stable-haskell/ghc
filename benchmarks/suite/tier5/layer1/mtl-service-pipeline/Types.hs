{-# LANGUAGE DerivingStrategies #-}
-- SPDX-License-Identifier: Apache-2.0
-- Shared request/response types for the Tier 5 service pipeline.
module Types
  ( AppError (..)
  , Env (..)
  , Metrics (..)
  , Request (..)
  , Response (..)
  ) where

import Control.Concurrent.STM (TVar)

data AppError
  = EmptyPayload !Int
  | NegativeKey !Int
  | OversizePayload !Int !Int
  deriving stock (Eq, Show)

data Env = Env
  { envStore :: !(TVar [(Int, Int)])
  , envLimit :: !Int
  }

data Metrics = Metrics
  { mProcessed :: !Int
  , mRecovered :: !Int
  } deriving stock (Eq, Show)

data Request = Request
  { reqId :: !Int
  , reqKey :: !Int
  , reqPayload :: ![Int]
  } deriving stock (Eq, Show)

data Response
  = Ok !Int !Int
  | Recovered !Int !Int
  deriving stock (Eq, Show)
