-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Frontend-only numeric-FD read grant for the staged macOS frontend profile.
--
-- Scope: read-data on inherited numeric @/dev/fd/N@ descriptors only
-- (typically inherited pipes such as bash process substitution, but the
-- rule does NOT prove descriptor type). Writes are still denied, there
-- is no wholesale @/dev@ grant, no subpath or root grant, and no exec
-- or network change. The rule creates no descriptors itself; existing
-- descriptor hygiene is preserved. Consumed only by
-- 'compilerPolicyWithDarwinFrontend'; the generic, Darwin-runtime,
-- and deny-only renderings carry no such grant.
module CompilerFrontendPipePolicy
  ( frontendPipeFdReadRule
  ) where

-- | Exactly one sandbox rule line: read-data access on inherited numeric
-- file descriptors. Nothing else.
frontendPipeFdReadRule :: [String]
frontendPipeFdReadRule =
  [ "(allow file-read-data (regex #\"^/dev/fd/[0-9]+$\"))"
  ]
