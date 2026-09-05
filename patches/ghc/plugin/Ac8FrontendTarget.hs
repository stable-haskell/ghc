-- SPDX-License-Identifier: Apache-2.0
-- Target used with --frontend. Without --frontend this module compiles
-- and emits adapter STG. With --frontend Ac8Frontend, the pipeline is
-- replaced and adapter STG is not produced.
module Ac8FrontendTarget (n) where

n :: Int
n = 1
