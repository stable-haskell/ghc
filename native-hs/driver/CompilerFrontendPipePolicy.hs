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
  , minFrontendPipeFd
  , maxFrontendPipeFd
  , validFrontendPipeFd
  , frontendPipeFdReadRuleFor
  , matchesFrontendPipeFdPath
  ) where

import Data.Char (isDigit)

-- Note [B3 Prune Diag Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- This policy is a single constant rule line: there is no traversal,
-- no concatenation and no per-call allocation to linearize, so the
-- B3 slice intentionally leaves the value byte-identical. The note
-- itself is the audit receipt that the module was inspected.
--
-- | Exactly one sandbox rule line: read-data access on inherited numeric
-- file descriptors. Nothing else.
frontendPipeFdReadRule :: [String]
frontendPipeFdReadRule =
  [ "(allow file-read-data (regex #\"^/dev/fd/[0-9]+$\"))"
  ]

-- | Lowest inheritable descriptor this composable pipe stage will name.
-- 0, 1 and 2 are the standard streams and are never granted by the
-- numeric rule, however the descriptor was inherited.
minFrontendPipeFd :: Int
minFrontendPipeFd = 3

-- | Highest descriptor number this stage will name. Four decimal digits
-- cap keeps the rendered regex and any path spelling it must match
-- bounded; descriptors above this refuse fail-closed ('Nothing').
maxFrontendPipeFd :: Int
maxFrontendPipeFd = 4095

validFrontendPipeFd :: Int -> Bool
validFrontendPipeFd fd = fd >= minFrontendPipeFd && fd <= maxFrontendPipeFd

-- | Single numeric-FD read rule for one validated descriptor, or
-- 'Nothing' outside 'minFrontendPipeFd'..'maxFrontendPipeFd'. The
-- generic 'frontendPipeFdReadRule' above is byte-unchanged.
frontendPipeFdReadRuleFor :: Int -> Maybe [String]
frontendPipeFdReadRuleFor fd
  | validFrontendPipeFd fd =
      Just ["(allow file-read-data (regex #\"^/dev/fd/" ++ show fd ++ "$\"))"]
  | otherwise = Nothing

-- | Total matcher for the exact canonical spelling a numeric rule
-- names: @/dev/fd/@ followed by the decimal descriptor with no sign, no
-- leading zero, no suffix, and a value inside the validated range.
matchesFrontendPipeFdPath :: String -> Bool
matchesFrontendPipeFdPath path = case stripPrefix "/dev/fd/" path of
  Nothing -> False
  Just digits -> validDigits digits
  where
    validDigits ds =
      not (null ds)
        && length ds <= 4
        && all isDigit ds
        && not (isLeadingZero ds)
        && validFrontendPipeFd (digitsValue ds)
    isLeadingZero ('0' : _ : _) = True
    isLeadingZero _ = False
    digitsValue = go 0
      where
        go acc [] = acc
        go acc (c : rest) = go (acc * 10 + digitValue c) rest
    digitValue :: Char -> Int
    digitValue c = fromEnum c - fromEnum '0'
    stripPrefix prefix value
      | prefix `isPrefix` value = Just (drop (length prefix) value)
      | otherwise = Nothing
    isPrefix [] _ = True
    isPrefix (_ : _) [] = False
    isPrefix (p : ps) (v : vs) = p == v && isPrefix ps vs
