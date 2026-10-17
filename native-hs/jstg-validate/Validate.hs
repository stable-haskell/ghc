-- SPDX-License-Identifier: Apache-2.0
-- | Structural JSTG validation over 'JVal' (second checker, never the oracle).
--
-- Toolchain: @/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc@
-- (sha256 @4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483@),
-- @ghc --make -Wall@, base-only (base-4.22.0.0); no cabal, no extra
-- packages, no handwritten FFI. The JSON layer is the committed
-- 'Jstg.Json' module (imported read-only; this slice owns no parser
-- fork: the delivered standalone copy was proven code-identical and
-- removed at intake).
--
-- Implemented rules, each citing @schemas/jstg-v2.schema.json@ (frozen,
-- read-only):
--
-- * R-TOP (schema root @required@ + @properties@): the 13 required
--   top-level fields are present with the expected JSON types; @format@
--   is @"jstg"@ and @version@ is a known draft (schema @version@ enum).
-- * R-BIND (schema @$defs\/bindItem@, @stringItem@, @topBinder@): every
--   @bindings@ element is kind @bind@ (non-empty @binds@, boolean @rec@,
--   each entry an object with @binder@ and @rhs@ objects) or kind
--   @string@ (@binder@ plus @bytes@); binders carry @exported@, @id@
--   and @reps@.
-- * R-REPS (schema @$defs\/rep@, @reps@): every @reps@ entry is a
--   vocabulary member, including the @vec:N:T@ family.
--
-- Duplicate top-level binding names are explicitly NOT a rule: the
-- schema's @uniqueItems@ covers only @opt_flags@ and @requires@, so a
-- duplicate name yields 'Uncovered' (no contract verdict), never a
-- pass or a fail from this slice.
--
-- Anything else outside this rule set (unknown item kinds, unknown
-- @rhs@ kinds, or any deeper shape this slice does not own) yields
-- 'Uncovered', never a pass.
module Validate
  ( Verdict (..)
  , validateDoc
  , validateJson
  ) where

import Jstg.Json (JVal (..), parseJson)

data Verdict
  = Pass
  | Fail String
  | Uncovered String
  deriving (Eq, Show)

-- | Parse then validate; a JSON syntax error is a 'Fail'.
validateJson :: String -> Verdict
validateJson input =
  case parseJson input of
    Left err -> Fail ("json syntax: " ++ err)
    Right val -> validateDoc val

-- | Structural envelope check. Order: R-TOP, R-BIND (+R-REPS inline),
-- R-DUP, then the coverage boundary.
validateDoc :: JVal -> Verdict
validateDoc (JObj top) = doTop top
validateDoc _ = Fail "R-TOP: document is not a JSON object"

doTop :: [(String, JVal)] -> Verdict
doTop top =
  require "R-TOP" top "bindings" isArr
    (require "R-TOP" top "constructors" isArr
      (require "R-TOP" top "externals" isArr
        (require "R-TOP" top "format" isStr
          (require "R-TOP" top "interface" isObj
            (require "R-TOP" top "module" isObj
              (require "R-TOP" top "opt" isStr
                (require "R-TOP" top "opt_flags" isArr
                  (require "R-TOP" top "producer" isObj
                    (require "R-TOP" top "profile" isObj
                      (require "R-TOP" top "requires" isArr
                        (require "R-TOP" top "tycons" isArr
                          (require "R-TOP" top "version" isStr
                            (checkConst top "format" "jstg"
                              (checkVersion top (checkBindings top)))))))))))))))
  where
    checkBindings t =
      case lookup "bindings" t of
        Just (JArr items) ->
          case checkItems items of
            Left v -> v
            Right names -> checkNames names
        _ -> Fail "R-TOP: bindings is not an array"

require :: String -> [(String, JVal)] -> String -> (JVal -> Bool) -> Verdict -> Verdict
require rule top name ok next
  | name `notElem` map fst top = Fail (rule ++ ": missing field: " ++ name)
  | otherwise =
      case lookup name top of
        Just v | ok v -> next
        _ -> Fail (rule ++ ": wrong type for field: " ++ name)

isArr, isObj, isStr :: JVal -> Bool
isArr (JArr _) = True
isArr _ = False
isObj (JObj _) = True
isObj _ = False
isStr (JStr _) = True
isStr _ = False

checkConst :: [(String, JVal)] -> String -> String -> Verdict -> Verdict
checkConst top name want next =
  case lookup name top of
    Just (JStr got) | got == want -> next
    _ -> Fail ("R-TOP: wrong value for field: " ++ name)

checkVersion :: [(String, JVal)] -> Verdict -> Verdict
checkVersion top next =
  case lookup "version" top of
    Just (JStr v) | v `elem` ["2.0-draft", "2.1-draft", "2.2-draft"] -> next
    _ -> Fail "R-TOP: wrong value for field: version"

-- | A rule refusal ('Bad') versus a shape outside the implemented
-- rule set ('Out', reported as 'Uncovered', never a pass).
data Issue = Bad String | Out String
  deriving (Eq, Show)

-- | R-BIND: check every @bindings@ element; returns the collected
-- top-level binder names. Unknown item or @rhs@ kinds are outside the
-- rule set: 'Uncovered', never a pass.
checkItems :: [JVal] -> Either Verdict [String]
checkItems = go []
  where
    go acc [] = Right (reverse acc)
    go acc (v : vs) =
      case itemNames v of
        Left (Out u) -> Left (Uncovered u)
        Left (Bad err) -> Left (Fail err)
        Right names -> go (names ++ acc) vs

itemNames :: JVal -> Either Issue [String]
itemNames (JObj kvs) =
  case lookup "kind" kvs of
    Just (JStr "bind") -> bindNames kvs
    Just (JStr "string") -> stringName kvs
    Just (JStr k) -> Left (Out ("outside rule set: bindings item kind: " ++ k))
    _ -> Left (Bad "R-BIND: bindings item has no string kind")
itemNames _ = Left (Bad "R-BIND: bindings item is not an object")

bindNames :: [(String, JVal)] -> Either Issue [String]
bindNames kvs =
  case (lookup "binds" kvs, lookup "rec" kvs) of
    (Just (JArr binds), Just (JBool _))
      | not (null binds) -> mapM bindEntryName binds
      | otherwise -> Left (Bad "R-BIND: bind item has empty binds")
    (Just (JArr _), _) -> Left (Bad "R-BIND: bind item rec is not boolean")
    _ -> Left (Bad "R-BIND: bind item needs binds array and rec")

bindEntryName :: JVal -> Either Issue String
bindEntryName (JObj kvs) =
  case (lookup "binder" kvs, lookup "rhs" kvs) of
    (Just (JObj binder), Just (JObj rhs)) ->
      case (topBinderName binder, checkRhsKind rhs) of
        (Left err, _) -> Left (Bad err)
        (_, Left issue) -> Left issue
        (Right name, Right ()) -> Right name
    _ -> Left (Bad "R-BIND: bind entry needs binder and rhs objects")
bindEntryName _ = Left (Bad "R-BIND: bind entry is not an object")

stringName :: [(String, JVal)] -> Either Issue [String]
stringName kvs =
  case (lookup "binder" kvs, lookup "bytes" kvs) of
    (Just (JObj binder), Just (JStr _)) ->
      case topBinderName binder of
        Left err -> Left (Bad err)
        Right name -> Right [name]
    _ -> Left (Bad "R-BIND: string item needs binder object and bytes string")

-- | R-BIND binder shape + R-REPS check of its @reps@.
topBinderName :: [(String, JVal)] -> Either String String
topBinderName binder =
  case (lookup "exported" binder, lookup "id" binder, lookup "reps" binder) of
    (Just (JBool _), Just (JObj ident), Just (JArr reps)) -> do
      name <- binderIdName ident
      mapM_ checkRep reps
      Right name
    _ -> Left "R-BIND: binder needs exported boolean, id object, reps array"

binderIdName :: [(String, JVal)] -> Either String String
binderIdName ident =
  case lookup "name" ident of
    Just (JStr n) | not (null n) -> Right n
    _ -> Left "R-BIND: binder id needs a non-empty name string"

checkRhsKind :: [(String, JVal)] -> Either Issue ()
checkRhsKind rhs =
  case lookup "kind" rhs of
    Just (JStr k) | k == "closure" || k == "con" -> Right ()
    Just (JStr k) -> Left (Out ("outside rule set: rhs kind: " ++ k))
    _ -> Left (Bad "R-BIND: rhs has no string kind")

-- | R-REPS vocabulary membership (schema @$defs\/rep@ pattern,
-- including @vec:N:T@).
checkRep :: JVal -> Either String ()
checkRep (JStr r) | validRep r = Right ()
checkRep (JStr r) = Left ("R-REPS: bad rep: " ++ r)
checkRep _ = Left "R-REPS: rep is not a string"

validRep :: String -> Bool
validRep r | r `elem` baseReps = True
validRep ('v' : 'e' : 'c' : ':' : rest) = validVec rest
validRep _ = False

baseReps :: [String]
baseReps =
  [ "lifted", "unlifted", "boxed"
  , "int", "int8", "int16", "int32", "int64"
  , "word", "word8", "word16", "word32", "word64"
  , "addr", "float", "double"
  ]

validVec :: String -> Bool
validVec s =
  case break (== ':') s of
    (n, ':' : t) -> validNat n && t `elem` vecTypes
    _ -> False

vecTypes :: [String]
vecTypes =
  [ "int8", "int16", "int32", "int64"
  , "word8", "word16", "word32", "word64"
  , "float", "double"
  ]

-- | Canonical non-negative decimal: @0@ or @[1-9][0-9]*@.
validNat :: String -> Bool
validNat "0" = True
validNat (c : cs) = c >= '1' && c <= '9' && all (`elem` "0123456789") cs
validNat _ = False

-- | Duplicate top-level binding names: NO contract rule (the schema's
-- @uniqueItems@ covers only @opt_flags@ and @requires@), so this is
-- 'Uncovered', never a pass or a slice-level fail. Name-identity
-- admission stays with the production pipeline.
checkNames :: [String] -> Verdict
checkNames names =
  case findDup names of
    Just d -> Uncovered ("duplicate top-level binding name (no schema rule): " ++ d)
    Nothing -> Pass

findDup :: [String] -> Maybe String
findDup = go []
  where
    go _ [] = Nothing
    go seen (n : ns)
      | n `elem` seen = Just n
      | otherwise = go (n : seen) ns
