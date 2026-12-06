-- SPDX-License-Identifier: Apache-2.0
-- | Minimal JSTG v2.2 document model over the generic 'JVal' tree.
--
-- Covers the v2.2 contract surface needed by the scalar @plusOne@
-- documents: header fields (format, version, module, producer, opt,
-- profile), top-level @bindings@ items (@bind@ and @string@), closure
-- RHS shape (args, body tag) and transitively referenced primop names.
-- Full contract validation (canonical bytes, ordinals, scope, table
-- agreement) stays with @jstg2/@; this reader only extracts shape.
module Jstg.Model
  ( Doc (..)
  , Bind (..)
  , readDoc
  , docWorkerShapes
  ) where

import qualified Data.Set as Set
import Jstg.Json (JVal (..))

data Bind = Bind
  { bindName :: String
  , bindReps :: [String]
  , bindExported :: Bool
  , bindRhsKind :: String
  , bindNArgs :: Int
  , bindArgReps :: [[String]]
  , bindBodyTag :: Maybe String
  , bindPrimops :: [String]
  }
  deriving (Eq, Show)

data Doc = Doc
  { docFormat :: String
  , docVersion :: String
  , docModuleName :: String
  , docModuleUnit :: String
  , docOpt :: String
  , docBinds :: [Bind]
  , docStrings :: [String]
  }
  deriving (Eq, Show)

asObj :: JVal -> Either String [(String, JVal)]
asObj (JObj kvs) = Right kvs
asObj _ = Left "expected object"

asArr :: JVal -> Either String [JVal]
asArr (JArr vs) = Right vs
asArr _ = Left "expected array"

asStr :: JVal -> Either String String
asStr (JStr t) = Right t
asStr _ = Left "expected string"

field :: String -> [(String, JVal)] -> Either String JVal
field name kvs =
  case lookup name kvs of
    Just v -> Right v
    Nothing -> Left ("missing field: " ++ name)

strField :: String -> [(String, JVal)] -> Either String String
strField name kvs = field name kvs >>= asStr

readDoc :: JVal -> Either String Doc
readDoc val = do
  top <- asObj val
  fmt <- strField "format" top
  ver <- strField "version" top
  modVal <- field "module" top >>= asObj
  modName <- strField "name" modVal
  modUnit <- strField "unit" modVal
  opt <- strField "opt" top
  bindsVal <- field "bindings" top >>= asArr
  (binds, strings) <- readItems bindsVal
  Right
    ( Doc
        { docFormat = fmt
        , docVersion = ver
        , docModuleName = modName
        , docModuleUnit = modUnit
        , docOpt = opt
        , docBinds = binds
        , docStrings = strings
        }
    )

readItems :: [JVal] -> Either String ([Bind], [String])
readItems = go [] []
  where
    go bs ss [] = Right (reverse bs, reverse ss)
    go bs ss (v : vs) = do
      item <- asObj v
      kind <- strField "kind" item
      case kind of
        "bind" -> do
          bindsVal <- field "binds" item >>= asArr
          newBinds <- mapM readBind bindsVal
          go (reverse newBinds ++ bs) ss vs
        "string" -> do
          binder <- field "binder" item >>= asObj
          ident <- field "id" binder >>= asObj
          name <- strField "name" ident
          go bs (name : ss) vs
        _ -> Left ("unknown bindings item kind: " ++ kind)

readBind :: JVal -> Either String Bind
readBind val = do
  entry <- asObj val
  binder <- field "binder" entry >>= asObj
  exported <- field "exported" binder >>= asBool
  ident <- field "id" binder >>= asObj
  name <- strField "name" ident
  reps <- field "reps" binder >>= asArr >>= mapM asStr
  rhs <- field "rhs" entry >>= asObj
  rhsKind <- strField "kind" rhs
  case rhsKind of
    "closure" -> do
      args <- field "args" rhs >>= asArr
      argReps <- mapM readArgReps args
      body <- field "body" rhs >>= asObj
      bodyTag <- strField "e" body
      primops <- collectPrimops val
      Right
        ( Bind
            { bindName = name
            , bindReps = reps
            , bindExported = exported
            , bindRhsKind = rhsKind
            , bindNArgs = length args
            , bindArgReps = argReps
            , bindBodyTag = Just bodyTag
            , bindPrimops = primops
            }
        )
    "con" -> do
      primops <- collectPrimops val
      Right
        ( Bind
            { bindName = name
            , bindReps = reps
            , bindExported = exported
            , bindRhsKind = rhsKind
            , bindNArgs = 0
            , bindArgReps = []
            , bindBodyTag = Nothing
            , bindPrimops = primops
            }
        )
    _ -> Left ("unknown rhs kind: " ++ rhsKind)

asBool :: JVal -> Either String Bool
asBool (JBool b) = Right b
asBool _ = Left "expected boolean"

readArgReps :: JVal -> Either String [String]
readArgReps val = do
  arg <- asObj val
  field "reps" arg >>= asArr >>= mapM asStr

-- | Names of every @{"k": "primop"}@ operator reachable from a value.
collectPrimops :: JVal -> Either String [String]
collectPrimops val = Right (ordNubStrings (go val))
  where
    go (JObj kvs) = fromNode kvs ++ concatMap (go . snd) kvs
    go (JArr vs) = concatMap go vs
    go _ = []
    fromNode kvs =
      case (lookup "e" kvs, lookup "op" kvs) of
        (Just (JStr "op"), Just (JObj opKvs)) ->
          case (lookup "k" opKvs, lookup "name" opKvs) of
            (Just (JStr "primop"), Just (JStr name)) -> [name]
            _ -> []
        _ -> []

-- | One printable line per top-level value binding describing the
-- worker shape: name, result reps, arity, arg reps, body tag and
-- reachable primops.
docWorkerShapes :: Doc -> [String]
docWorkerShapes doc = map shape (docBinds doc)
  where
    shape b =
      bindName b
        ++ " reps=" ++ show (bindReps b)
        ++ " nargs=" ++ show (bindNArgs b)
        ++ " argreps=" ++ show (bindArgReps b)
        ++ " rhs=" ++ bindRhsKind b
        ++ " body=" ++ maybe "-" id (bindBodyTag b)
        ++ " primops=" ++ show (bindPrimops b)

-- Note [W179 primop collection scale]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'collectPrimops' deduplicated with 'Data.List.nub' (O(n * distinct)).
-- 'ordNubStrings' keeps first occurrences in traversal order through a
-- 'Set' (O(n log n)); the resulting list is identical, so 'bindPrimops'
-- and the worker-shape lines are unchanged.

-- | Order-preserving de-duplication; see Note [W179 primop collection scale].
ordNubStrings :: [String] -> [String]
ordNubStrings = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs
