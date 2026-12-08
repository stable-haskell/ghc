-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Opaque, bounded two-method transport (ADR 0026 additive collection).
-- This checks plans and encoding, not source eligibility or recorded targets.
-- The caller must reconcile the full document/record before construction.
module PlanCollection
  ( PlanPair, makePlanPair, pairPlans, encodePlanPair
  , quoteBuilder, lastTwoIsReturn2
  ) where

import Control.Monad (unless)
import Data.Char (intToDigit, ord)
import PlanModel

-- Note [B3 Collection Single-Pass Encoding]
-- The pair wrapper used to check the terminal @RETURN2@ suffix with
-- a double @reverse@ scan and escape the embedded plans with nested
-- per-character @(++)@ appends. 'lastTwoIsReturn2' reads the last
-- two ops directly and 'quoteBuilder' threads one @ShowS@
-- difference list, so encoding is a single linear pass
-- (See Note [B3 Native Plan Core Perf] in PlanModel).

-- Store the exact canonical wrapper after its complete UTF-8 preflight.
-- Neither access nor encoding can introduce a late profile/budget failure.
data PlanPair = PlanPair Plan Plan String deriving (Eq, Show)

pairPlans :: PlanPair -> [Plan]
pairPlans (PlanPair first second _) = [first, second]

encodePlanPair :: PlanPair -> Either String String
encodePlanPair (PlanPair _ _ text) = Right text

makePlanPair :: [Plan] -> Either String PlanPair
makePlanPair [first, second] = do
  firstLabel <- member first
  secondLabel <- member second
  unless (pDocHash first == pDocHash second && pSrcHash first == pSrcHash second)
    (Left "collection member hashes differ")
  unless (mOwner (pMethod first) == mOwner (pMethod second))
    (Left "collection method owners differ")
  unless (firstLabel /= secondLabel) (Left "collection method target is duplicated")
  unless (pWorker first /= pWorker second) (Left "collection worker projection is duplicated")
  let (left, right) = if firstLabel < secondLabel then (first, second) else (second, first)
      wrapper = "{\"method_plan_collection_schema\":1,\"plans\":["
        ++ quote (encodePlan left) ++ "," ++ quote (encodePlan right) ++ "]}"
  utf8Budget 0 wrapper
  Right (PlanPair left right wrapper)
makePlanPair _ = Left "collection requires exactly two plans"

member :: Plan -> Either String Integer
member plan = do
  validatePlan plan
  -- Match the existing Java PlanVerify method envelope. This is plan
  -- validity, never a derivation of the separately recorded class_entry.
  let worker = pWorker plan
      owner = "hs/" ++ wUnit worker ++ "/" ++ map moduleChar (wModule worker)
  unless (mOwner (pMethod plan) == owner)
    (Left "collection method owner does not match its worker unit/module")
  unless (aGate (pAdmission plan) `elem`
      [planGate, planGateV11, planGateV12, planGateV13, planGateV14, planGateV16, planGateV17, planGateV18, planGateV19, planGateV110])
    (Left "collection member is not in a return-only gate")
  unless (lastTwoIsReturn2 (pCode plan)
      && not (any tailOp (pCode plan))) (Left "collection member is not RETURN2")
  case mName (pMethod plan) of
    'b' : digits
      | canonicalLabel digits -> Right (parseLabel digits)
    _ -> Left "collection method is not a canonical bounded b<label>"
  where
    moduleChar '.' = '/'
    moduleChar c = c
    digit total c = total * 10 + toInteger (ord c - ord '0')
    -- Total: explicit strict recursion over the label digits (no lazy 'foldl').
    parseLabel = go 0
      where
        go acc [] = acc
        go acc (c : rest) =
          let acc' = digit acc c
          in acc' `seq` go acc' rest
    tailOp (OGetOwnInfo _) = True
    tailOp OPutNext = True
    tailOp _ = False

canonicalLabel :: String -> Bool
canonicalLabel "0" = True
canonicalLabel digits@(first : _) = first >= '1' && first <= '9'
  && length digits <= 10 && all (\c -> c >= '0' && c <= '9') digits
  && (length digits < 10 || digits <= "2147483647")
canonicalLabel [] = False

-- The outer string escapes the original encodePlan text, never its parsed
-- object. Raw slash/noncontrol Unicode and minimal control escapes match it.
quote :: String -> String
quote text = quoteBuilder text ""

-- | Single-pass @ShowS@ escaper: each input character emitted once,
-- no per-character @(++)@ (See Note [B3 Collection Single-Pass Encoding]).
quoteBuilder :: String -> ShowS
quoteBuilder text = ('"' :) . go text . ('"' :)
  where
    go [] = id
    go (c : rest) = escapeCharB c . go rest
    escapeCharB '"' = ("\\\"" ++)
    escapeCharB '\\' = ("\\\\" ++)
    escapeCharB '\b' = ("\\b" ++)
    escapeCharB '\f' = ("\\f" ++)
    escapeCharB '\n' = ("\\n" ++)
    escapeCharB '\r' = ("\\r" ++)
    escapeCharB '\t' = ("\\t" ++)
    escapeCharB c
      | ord c < 32 = ("\\u00" ++) . ([hex (ord c `div` 16), hex (ord c `mod` 16)] ++)
      | otherwise = (c :)
    hex = intToDigit

-- | Direct suffix probe: the same verdict as the old double
-- @reverse@ scan in one backward step
-- (See Note [B3 Collection Single-Pass Encoding]).
lastTwoIsReturn2 :: [Op] -> Bool
lastTwoIsReturn2 ops = case reverseStrict ops of
  -- Reversed suffix: the terminal pair reads back-to-front, so the
  -- old @reverse (take 2 (reverse ...))@ match is preserved exactly.
  (OIReturn : OLdcInt 2 : _) -> True
  _ -> False
  where
    -- Total: explicit strict recursion over the operations (no lazy 'foldl').
    reverseStrict = go []
      where
        go acc [] = acc
        go acc (op : rest) =
          let acc' = op : acc
          in acc' `seq` go acc' rest

-- Count encoded bytes, rejecting non-scalar Haskell Chars before a PlanPair
-- exists. Stop at the TOTAL wrapper cap; no per-member or character shortcut.
utf8Budget :: Int -> String -> Either String ()
utf8Budget _ [] = Right ()
utf8Budget used (c : rest)
  | value >= 0xd800 && value <= 0xdfff = Left "collection contains a surrogate Char"
  | next > 1048576 = Left "collection exceeds 1MiB UTF-8 wrapper budget"
  | otherwise = utf8Budget next rest
  where
    value = ord c
    width | value <= 0x7f = 1
          | value <= 0x7ff = 2
          | value <= 0xffff = 3
          | otherwise = 4
    next = used + width
