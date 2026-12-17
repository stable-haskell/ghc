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
  , selectTopWorker
  ) where

import Data.Char (ord)
import Jstg.Json (JVal (..))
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
           in if utf8Bytes line > maxT1Bytes
                then Left "T1 refused: over 4096 bytes"
                else Right line

-- | Production worker selector: exact qualified identity over the
-- document TOP-LEVEL @bindings@ array only (no recursive descent).
-- Takes the wanted @unit@, @module@, @name@ and @ns@ and matches them
-- against each top-level binding entry's @binder.id@ (@unit@,
-- @module@, @name@, @ns@). A top-level entry is either a direct
-- @{binder, rhs}@ object or a @{"kind": "bind", "binds": [...]}@
-- group whose elements are @{binder, rhs}@ objects; anything nested
-- deeper (for example a same-name binding inside a body) is ignored.
-- Requires EXACTLY ONE four-field-equal match: zero matches refuse as
-- missing, more than one refuse as ambiguous. Never guesses.
selectTopWorker :: String -> String -> String -> String -> JVal -> Either String JVal
selectTopWorker wantUnit wantModule wantName wantNs doc = do
  top <- asObj doc
  bindsVal <- field "bindings" top >>= asArr
  let cands = concatMap topEntries bindsVal
      matches = filter isWanted cands
  case matches of
    [] -> Left ("selectTopWorker refused: no binding "
                ++ wantUnit ++ ":" ++ wantModule ++ ":" ++ wantName ++ ":" ++ wantNs)
    [one] -> Right one
    _ -> Left ("selectTopWorker refused: ambiguous binding "
               ++ wantUnit ++ ":" ++ wantModule ++ ":" ++ wantName ++ ":" ++ wantNs
               ++ ": " ++ show (length matches) ++ " matches")
  where
    isWanted entry =
      case entry of
        JObj kvs ->
          case (lookup "binder" kvs, lookup "rhs" kvs) of
            (Just (JObj bkvs), Just _) ->
              case lookup "id" bkvs of
                Just (JObj ikvs) ->
                  optField "unit" ikvs == Just wantUnit
                    && optField "module" ikvs == Just wantModule
                    && optField "name" ikvs == Just wantName
                    && optField "ns" ikvs == Just wantNs
                _ -> False
            _ -> False
        _ -> False
    optField fieldName kvs =
      case lookup fieldName kvs of
        Just (JStr t) -> Just t
        _ -> Nothing

-- | Top-level entries only: a direct @{binder, rhs}@ object yields
-- itself, a @bind@ group yields its @{binder, rhs}@ elements, and
-- anything else (including bodies that may nest decoy bindings)
-- yields nothing. No recursion into entry contents.
topEntries :: JVal -> [JVal]
topEntries (JObj kvs) =
  case (lookup "binder" kvs, lookup "rhs" kvs) of
    (Just (JObj _), Just _) -> [JObj kvs]
    _ ->
      case lookup "binds" kvs of
        Just (JArr vs) -> filter isBinding vs
        _ -> []
topEntries _ = []

-- | True for direct @{binder, rhs}@ binding objects.
isBinding :: JVal -> Bool
isBinding (JObj kvs) =
  case (lookup "binder" kvs, lookup "rhs" kvs) of
    (Just (JObj _), Just _) -> True
    _ -> False
isBinding _ = False

asObj :: JVal -> Either String [(String, JVal)]
asObj (JObj kvs) = Right kvs
asObj _ = Left "selectTopWorker refused: document is not an object"

asArr :: JVal -> Either String [JVal]
asArr (JArr vs) = Right vs
asArr _ = Left "selectTopWorker refused: bindings is not an array"

field :: String -> [(String, JVal)] -> Either String JVal
field name kvs =
  case lookup name kvs of
    Just v -> Right v
    Nothing -> Left ("selectTopWorker refused: missing field: " ++ name)

-- | UTF-8 byte count of a rendered line. The frozen cap is in bytes;
-- counting 'length' (characters) would silently admit up to 4x the
-- cap on non-ASCII text. Valid T1 lines are ASCII today (the name
-- grammar and node renderings admit nothing else), so byte and
-- character counts agree on every currently renderable line; the
-- byte count keeps the stated contract literal if either widens.
utf8Bytes :: String -> Int
utf8Bytes = sum . map charBytes
  where
    charBytes :: Char -> Int
    charBytes c
      | ord c < 0x80 = 1
      | ord c < 0x800 = 2
      | ord c < 0x10000 = 3
      | otherwise = 4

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
