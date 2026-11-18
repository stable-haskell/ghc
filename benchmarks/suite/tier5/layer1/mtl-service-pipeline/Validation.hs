-- SPDX-License-Identifier: Apache-2.0
-- Request validation for the Tier 5 service pipeline.
module Validation
  ( validate
  ) where

import Types (AppError (..), Request (..))

validate :: Int -> Request -> Either AppError Request
validate limit req
  | null (reqPayload req) = Left (EmptyPayload (reqId req))
  | reqKey req < 0 = Left (NegativeKey (reqId req))
  | length (reqPayload req) > limit = Left (OversizePayload (reqId req) (length (reqPayload req)))
  | otherwise = Right req
