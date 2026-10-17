-- SPDX-License-Identifier: Apache-2.0
-- | T1 text producer for the frozen IR v0 worker transport
-- (ADR 0025 Amendment T1 AS COMMITTED).
--
-- 'renderT1' renders an 'IrNode' list under a T1 name into EXACTLY one
-- line of the frozen @(irv0 0 NAME node...)@ form: single spaces, no
-- tabs or newlines, at most 4096 bytes. The name grammar and the byte
-- cap are enforced with refusal strings; a refusal emits NOTHING.
-- Acceptance is NEVER decided here: only a gate pass (see
-- 'Lowerer.lowerPlusOneWorker') authorizes rendering.
module T1Encoder
  ( renderT1
  , validT1Name
  , maxT1Bytes
  , maxT1Nodes
  ) where

import Lowerer (IrNode (..))

-- | Frozen transport cap: total line length at most 4096 bytes.
maxT1Bytes :: Int
maxT1Bytes = 4096

-- | Frozen node cap: at most 64 nodes.
maxT1Nodes :: Int
maxT1Nodes = 64

-- | T1 name grammar: @[A-Za-z_$][A-Za-z0-9_$]*@, 1 to 64 chars.
validT1Name :: String -> Bool
validT1Name [] = False
validT1Name name@(first : rest) =
  length name <= 64 && isFirst first && all isRest rest
  where
    isFirst c =
      (c >= 'A' && c <= 'Z')
        || (c >= 'a' && c <= 'z')
        || c == '_'
        || c == '$'
    isRest c = isFirst c || (c >= '0' && c <= '9')

-- | Render one T1 line. @Left@ carries the refusal reason and emits
-- nothing; @Right@ is exactly one line with no trailing newline.
renderT1 :: String -> [IrNode] -> Either String String
renderT1 name nodes
  | not (validT1Name name) = Left ("T1 refused: bad name: " ++ name)
  | null nodes = Left "T1 refused: empty node list"
  | length nodes > maxT1Nodes = Left "T1 refused: more than 64 nodes"
  | otherwise =
      case mapM renderNode nodes of
        Left why -> Left why
        Right parts ->
          let line = "(irv0 0 " ++ name ++ concatMap (' ' :) parts ++ ")"
           in if length line > maxT1Bytes
                then Left "T1 refused: over 4096 bytes"
                else Right line

-- | Render one node; operands and literals must fit the frozen
-- @uint@ (0..63) and @int64@ ranges.
renderNode :: IrNode -> Either String String
renderNode (Param p)
  | p < 0 || p > 63 = Left ("T1 refused: bad uint: " ++ show p)
  | otherwise = Right ("(param " ++ show p ++ ")")
renderNode (ConstI64 c)
  | c < -9223372036854775808 || c > 9223372036854775807 =
      Left ("T1 refused: int64 out of range: " ++ show c)
  | otherwise = Right ("(const " ++ show c ++ ")")
renderNode (PrimAddInt l r)
  | l < 0 || l > 63 || r < 0 || r > 63 =
      Left ("T1 refused: bad uint in add: " ++ show l ++ " " ++ show r)
  | otherwise = Right ("(add " ++ show l ++ " " ++ show r ++ ")")
