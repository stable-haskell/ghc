-- SPDX-License-Identifier: Apache-2.0
-- | V4.2 only: closure captured-free-list legality.
--
-- PRECONDITION: full schema and header validation by the caller. 'Pass'
-- means only: every top-level closure has empty free; each nested free
-- identity is local, in scope at DEFINITION time, and not duplicated.
-- The reference does NOT require free to equal the body's used variables:
-- neither missing captures nor unused captures are V4.2 violations.
-- This is not V4.1 use resolution, V3 binder/ordinal validation, or full
-- production validation. Walk-critical malformed/unknown input is
-- 'Uncovered', never speculative acceptance.
--
-- Reference: docs/spec/JSTG-V2.md V4.2 and protected jstg2/validate.py
-- _Semantics.rhs/enter/leave/expr/case/let. Full canonical identity keys
-- include entity/name/ns/ord/parent and global unit/module; JSON object
-- key order alone is ignored. Persistent scopes implement lexical entry
-- and exit, including duplicate outer/inner identities, without leaks.
-- Only base-4.22.0.0, existing Jstg.Json and Validate.Verdict are used.
module FreeValidate (validateFree, strictLeft) where

import Data.List (sort, sortOn)
import Jstg.Json (JVal (..))
import Validate (Verdict (..), hasDuplicateKeys)

type Check a = Either Verdict a
type Ident = JVal
type Scope = [Ident]

validateFree :: JVal -> Verdict
validateFree value = either id (const Pass) $ do
  doc <- object "#" value
  keys "#" ["bindings", "constructors", "externals", "format", "interface",
             "module", "opt", "opt_flags", "producer", "profile", "requires",
             "tycons", "version"] [] doc
  format <- field "#" "format" doc >>= text "#/format"
  version <- field "#" "version" doc >>= text "#/version"
  ensure (format == "jstg" && version `elem` ["2.0-draft", "2.1-draft", "2.2-draft", "2.3-draft"])
    "#: schema/header prerequisite not met"
  items <- field "#" "bindings" doc >>= array "#/bindings"
  indexed_ topItem "#/bindings" items

topItem :: String -> JVal -> Check ()
topItem path value = do
  item <- object path value
  kind <- field path "kind" item >>= text (path ++ "/kind")
  case kind of
    "string" -> do
      keys path ["kind", "binder", "bytes"] [] item
      _ <- field path "binder" item >>= binder True (path ++ "/binder")
      pure ()
    "bind" -> do
      keys path ["kind", "binds", "rec"] [] item
      _ <- field path "rec" item >>= boolean (path ++ "/rec")
      binds <- field path "binds" item >>= array (path ++ "/binds")
      ensure (not (null binds)) (path ++ ": empty bind group")
      entries <- indexedM (bindEntry True) (path ++ "/binds") binds
      mapM_ (\(_, here, body) -> rhs True [] here body) entries
    _ -> uncovered (path ++ ": unknown top-level kind " ++ kind)

bindEntry :: Bool -> String -> JVal -> Check (Ident, String, JVal)
bindEntry top path value = do
  entry <- object path value
  keys path ["binder", "rhs"] ["tag_sig", "one_shot", "strictness", "cpr"] entry
  ident <- field path "binder" entry >>= binder top (path ++ "/binder")
  body <- field path "rhs" entry
  pure (ident, path ++ "/rhs", body)

rhs :: Bool -> Scope -> String -> JVal -> Check ()
rhs top scope path value = do
  node <- object path value
  kind <- field path "kind" node >>= text (path ++ "/kind")
  case kind of
    "con" -> do
      keys path ["kind", "args", "ccs", "con"] ["ticks"] node
      _ <- field path "args" node >>= array (path ++ "/args")
      pure () -- Constructor arguments contain no nested closures.
    "closure" -> do
      keys path ["kind", "args", "free", "body", "ccs", "update"] ["type_reps", "dead_end"] node
      free <- field path "free" node >>= array (path ++ "/free")
      identities <- indexedM identity (path ++ "/free") free
      checkFree top (markCaptures scope identities)
      args <- field path "args" node >>= array (path ++ "/args")
      ids <- indexedM (binder False) (path ++ "/args") args
      -- Free entries are checked BEFORE entering this closure's arguments.
      field path "body" node >>= expr (ids ++ scope) (path ++ "/body")
    _ -> uncovered (path ++ ": unknown rhs kind " ++ kind)
  where
    checkFree _ [] = pure ()
    checkFree isTop ((i, ident, duplicate, available) : rest) = do
      let here = path ++ "/free/" ++ show i
      violation (not isTop) here "top-level closure free must be empty"
      violation (not (isGlobal ident)) here "free holds only local identities"
      violation available here "capture is not in scope at closure definition"
      violation (not duplicate) here "duplicate captured identity"
      checkFree isTop rest

-- Note [W174 captured-identity scale]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Each capture used to be tested with @ident `elem` scope@ and
-- @ident `notElem` seen@: O(f * (s + f)) for f captures of one closure
-- under s visible binders, i.e. a minutes-long hang for tens of
-- thousands of in-contract captures.  'markCaptures' keeps the same
-- per-capture verdicts and violation order but computes both facts in
-- bulk: captures are tagged with their index and the canonical
-- identity rendering ('show' of the sorted-key 'JObj'), stably sorted
-- by that rendering, flagged duplicate when equal to the predecessor
-- (exactly the second and later occurrences, the set the seen-list
-- flagged), matched against the sorted scope renderings by one merge
-- walk, and restored to index order.  O((s + f) log (s + f)) per
-- closure; short free lists (the common case) keep the direct walk.
-- Likewise 'hasDuplicateKeys' (Validate) replaces the local quadratic
-- key probe.  See Note [W169 strict key-scan scale] in Validate.
markCaptures :: Scope -> [Ident] -> [(Int, Ident, Bool, Bool)]
markCaptures scope identities
  | length (take smallFree identities) < smallFree =
      go [] (zip [0 :: Int ..] identities)
  | otherwise =
      sortOn (\(i, _, _, _) -> i)
        (flag Nothing (merge (sort (map show scope)) (sortOn (\(_, key, _) -> key) indexed)))
  where
    smallFree = 16 :: Int
    indexed = [(i, show ident, ident) | (i, ident) <- zip [0 :: Int ..] identities]
    go _ [] = []
    go seen ((i, ident) : rest) =
      (i, ident, ident `elem` seen, ident `elem` scope) : go (ident : seen) rest
    -- Pair each sorted capture with scope membership.
    merge :: [String] -> [(Int, String, Ident)] -> [(Int, String, Ident, Bool)]
    merge _ [] = []
    merge [] ((i, key, ident) : more) = (i, key, ident, False) : merge [] more
    merge scoped@(s : ss) caps@((i, key, ident) : more) = case compare s key of
      LT -> merge ss caps
      EQ -> (i, key, ident, True) : merge scoped more
      GT -> (i, key, ident, False) : merge scoped more
    flag :: Maybe String -> [(Int, String, Ident, Bool)] -> [(Int, Ident, Bool, Bool)]
    flag _ [] = []
    flag prev ((i, key, ident, inScope) : more) =
      (i, ident, prev == Just key, inScope) : flag (Just key) more

expr :: Scope -> String -> JVal -> Check ()
expr scope path value = do
  node <- object path value
  tag <- field path "e" node >>= text (path ++ "/e")
  case tag of
    "app" -> leaf ["e", "fun", "args"] [] node
    "lit" -> leaf ["e", "lit"] [] node
    "con" -> leaf ["e", "con", "args", "arg_reps"] [] node
    "op" -> leaf ["e", "op", "args", "result_reps"] ["result_tycon"] node
    "tick" -> do
      keys path ["e", "tick", "body"] [] node
      field path "body" node >>= expr scope (path ++ "/body")
    "case" -> do
      keys path ["e", "scrut", "binder", "alt_type", "alts"] [] node
      field path "scrut" node >>= expr scope (path ++ "/scrut")
      ident <- field path "binder" node >>= binder False (path ++ "/binder")
      alts <- field path "alts" node >>= array (path ++ "/alts")
      indexed_ (alternative (ident : scope)) (path ++ "/alts") alts
    "let" -> letExpr scope path node
    "let-no-escape" -> letExpr scope path node
    _ -> uncovered (path ++ ": unknown expression kind " ++ tag)
  where
    leaf required optional node = keys path required optional node

alternative :: Scope -> String -> JVal -> Check ()
alternative scope path value = do
  alt <- object path value
  keys path ["con", "binders", "rhs"] [] alt
  binders <- field path "binders" alt >>= array (path ++ "/binders")
  ids <- indexedM (binder False) (path ++ "/binders") binders
  field path "rhs" alt >>= expr (ids ++ scope) (path ++ "/rhs")

letExpr :: Scope -> String -> [(String, JVal)] -> Check ()
letExpr scope path node = do
  keys path ["e", "rec", "binds", "body"] [] node
  recursive <- field path "rec" node >>= boolean (path ++ "/rec")
  binds <- field path "binds" node >>= array (path ++ "/binds")
  ensure (not (null binds)) (path ++ ": empty let group")
  entries <- indexedM (bindEntry False) (path ++ "/binds") binds
  let inner = [ident | (ident, _, _) <- entries] ++ scope
  mapM_ (\(_, here, body) -> rhs False (if recursive then inner else scope) here body) entries
  field path "body" node >>= expr inner (path ++ "/body")

-- Full, closed binding identities. Malformed identities have not met the
-- schema prerequisite; they do not become semantic V4.2 failures here.
identity :: String -> JVal -> Check Ident
identity path value = do
  fields <- object path value
  let global = "unit" `elem` map fst fields
  keys path (["entity", "name", "ns"] ++ if global then ["unit", "module"] else ["ord"])
    (["parent"] ++ if global then ["ord"] else []) fields
  entity <- field path "entity" fields >>= text path
  name <- field path "name" fields >>= text path
  ns <- field path "ns" fields >>= text path
  ensure (entity == "binding" && not (null name) && ns `elem` ["v", "d", "t", "tv", "f"])
    (path ++ ": malformed binding identity")
  case lookup "parent" fields of
    Just (JStr _) -> ensure (ns == "f") (path ++ ": parent requires ns f")
    Nothing -> ensure (ns /= "f") (path ++ ": ns f requires parent")
    _ -> uncovered (path ++ ": malformed parent")
  case lookup "ord" fields of
    Nothing -> pure ()
    Just (JNum raw) -> ensure (natural raw) (path ++ ": malformed ordinal")
    _ -> uncovered (path ++ ": malformed ordinal")
  if global then mapM_ (nonempty fields) ["unit", "module"] else pure ()
  pure (JObj (sortOn fst fields))
  where
    nonempty fields key = do
      valueText <- field path key fields >>= text path
      ensure (not (null valueText)) (path ++ ": empty global identity component")

binder :: Bool -> String -> JVal -> Check Ident
binder top path value = do
  fields <- object path value
  keys path (["id", "reps"] ++ if top then ["exported"] else []) [] fields
  if top
    then do _ <- field path "exported" fields >>= boolean (path ++ "/exported"); pure ()
    else pure ()
  ident <- field path "id" fields >>= identity (path ++ "/id")
  ensure (isGlobal ident == top) (path ++ ": wrong local/global binder shape")
  _ <- field path "reps" fields >>= array (path ++ "/reps")
  pure ident

isGlobal :: Ident -> Bool
isGlobal (JObj fields) = "unit" `elem` map fst fields
isGlobal _ = False

natural :: String -> Bool
natural "0" = True
natural raw@(first : rest) = length raw <= 10 && first `elem` ['1' .. '9']
  && all (`elem` ['0' .. '9']) rest
  && strictLeft (\n c -> n * 10 + toInteger (fromEnum c - fromEnum '0')) 0 raw <= 2147483647
natural [] = False

-- | Total strict left fold (replaces the former bare qualified strict fold).
-- Explicit strict recursion with complete '[]' / '(:)' patterns;
-- values are byte-identical on every input.
strictLeft :: (b -> a -> b) -> b -> [a] -> b
strictLeft f = go
  where
    go acc [] = acc
    go acc (x : rest) =
      let acc' = f acc x
      in acc' `seq` go acc' rest

object :: String -> JVal -> Check [(String, JVal)]
object path (JObj fields) = do
  ensure (not (hasDuplicateKeys (map fst fields))) (path ++ ": duplicate object keys")
  pure fields
object path _ = uncovered (path ++ ": expected object")

keys :: String -> [String] -> [String] -> [(String, JVal)] -> Check ()
keys path required optional fields =
  let names = map fst fields
  in ensure
    (all (`elem` names) required && all (`elem` (required ++ optional)) names)
    (path ++ ": schema prerequisite: missing or unknown keys")

field :: String -> String -> [(String, JVal)] -> Check JVal
field path key fields = maybe (uncovered (path ++ ": missing " ++ key)) pure (lookup key fields)

array :: String -> JVal -> Check [JVal]
array _ (JArr values) = pure values
array path _ = uncovered (path ++ ": expected array")

text :: String -> JVal -> Check String
text _ (JStr value) = pure value
text path _ = uncovered (path ++ ": expected string")

boolean :: String -> JVal -> Check Bool
boolean _ (JBool value) = pure value
boolean path _ = uncovered (path ++ ": expected boolean")

indexedM :: (String -> JVal -> Check a) -> String -> [JVal] -> Check [a]
indexedM action path values = sequence [action (path ++ "/" ++ show i) value
                                     | (i, value) <- zip [0 :: Int ..] values]

indexed_ :: (String -> JVal -> Check ()) -> String -> [JVal] -> Check ()
indexed_ action path values = indexedM action path values >> pure ()

violation :: Bool -> String -> String -> Check ()
violation True _ _ = pure ()
violation False path message = Left (Fail ("V4.2: " ++ path ++ ": " ++ message))

ensure :: Bool -> String -> Check ()
ensure True _ = pure ()
ensure False message = uncovered message

uncovered :: String -> Check a
uncovered = Left . Uncovered . ("V4.2 prerequisite/coverage: " ++)
