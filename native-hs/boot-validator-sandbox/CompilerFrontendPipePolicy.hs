-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Frontend-only pipe-FD read grant for the staged macOS frontend profile.
--
-- Scope: numeric pipe FDs only (@/dev/fd/N@), read-data only (writes
-- still denied), no wholesale @/dev@ grant, no subpath or root grant,
-- and no exec or network change. Consumed only by
-- 'compilerPolicyWithDarwinFrontend'; the generic, Darwin-runtime,
-- and deny-only renderings carry no such grant.
module CompilerFrontendPipePolicy
  ( frontendPipeFdReadRule
  ) where

-- | Exactly one sandbox rule line: read-data access to numeric pipe
-- FDs. Nothing else.
frontendPipeFdReadRule :: [String]
frontendPipeFdReadRule =
  [ "(allow file-read-data (regex #\"^/dev/fd/[0-9]+$\"))"
  ]
