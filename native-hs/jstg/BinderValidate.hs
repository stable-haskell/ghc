-- SPDX-License-Identifier: Apache-2.0
-- | V3.2/V3.3/V3.4 only, following protected jstg2/validate.py
-- top_binders/local_ordinals/_local_binders/_expr_binders/_root_main.
--
-- PRECONDITION: full schema and header validation by the caller. This is
-- not a schema, reference-resolution, free-list, feature or table checker.
-- Malformed walk-critical shapes and unknown forms return 'Uncovered'.
-- A 'Pass' establishes only binder ownership, uniqueness and ordinal order.
-- Full identity equality preserves every field while ignoring object-key
-- order. Counters use (ns,parent,name), reset for EACH top-level RHS;
-- global identities without ord do not consume an internal ordinal.
module BinderValidate (validateBinders, strictLeft) where

import Data.Char (ord)
import Data.List (sort, sortOn)
import Jstg.Json (JVal (..))
import Validate (Verdict (..))

type Check a = Either Verdict a
type Key = (String, Maybe String, String)
data Binder = Binder JVal String Key (Maybe Integer) (Maybe (String, String))

validateBinders :: JVal -> Verdict
validateBinders value = either id (const Pass) $ do
  doc <- object "#" value
  keys "#" ["bindings", "constructors", "externals", "format", "interface",
             "module", "opt", "opt_flags", "producer", "profile", "requires",
             "tycons", "version"] [] doc
  format <- field "#" "format" doc >>= text "#/format"
  version <- field "#" "version" doc >>= text "#/version"
  ensure (format == "jstg" && version `elem` ["2.0-draft", "2.1-draft", "2.2-draft", "2.3-draft"])
    "#: schema/header validation prerequisite not met"
  home <- field "#" "module" doc >>= modulePair "#/module"
  items <- field "#" "bindings" doc >>= array "#/bindings"
  groups <- indexedM topItem "#/bindings" items
  let tops = concatMap fst groups
  mapM_ (ownership home) tops
  ordered "V3.2" "V3.3" tops
  mapM_ (ordered "V3.4" "V3.4") (concatMap snd groups)

ownership :: (String, String) -> Binder -> Check ()
ownership home (Binder ident path _ _ origin)
  | origin == Just home || rootMain home ident = pure ()
  | otherwise = violation "V3.2" path "top-level binder is not in the document module"

-- Exact exception: no ord or parent, entity binding, module :Main,
-- name main, namespace v, and the identity unit equals the
-- document's own (non-empty) unit -- never a fixed @main@, so a
-- @-this-unit-id@ build's qualified @:Main.main@ passes only in its
-- own declaring document and another unit's root never does. Whole
-- -object equality keeps every other field exact.
rootMain :: (String, String) -> JVal -> Bool
rootMain home ident =
  not (null (fst home)) && ident == JObj (sortOn fst
    [("entity", JStr "binding"), ("unit", JStr (fst home)), ("module", JStr ":Main"),
     ("name", JStr "main"), ("ns", JStr "v")])

-- | Structural digest for duplicate pre-filtering ONLY. Equal documents
-- always hash equal, so an Int mismatch proves inequality and skips the
-- full structural compare; a match still runs the exact '(==)' decider,
-- so the first duplicate (and its reporting path) is bit identical with
-- or without the filter. Only CPU time changes.
hashJVal :: JVal -> Int
hashJVal JNull = 1
hashJVal (JBool False) = 2
hashJVal (JBool True) = 3
hashJVal (JNum s) = 4 * 33 + hashJValString s
hashJVal (JStr s) = 5 * 33 + hashJValString s
hashJVal (JArr xs) = hashJValList 6 xs
hashJVal (JObj pairs) = hashJValPairs 7 pairs

hashJValList :: Int -> [JVal] -> Int
hashJValList h [] = h
hashJValList h (x : xs) =
  let h' = h * 33 + hashJVal x in h' `seq` hashJValList h' xs

hashJValPairs :: Int -> [(String, JVal)] -> Int
hashJValPairs h [] = h
hashJValPairs h ((k, v) : rest) =
  let h' = (h * 33 + hashJValString k) * 33 + hashJVal v
  in h' `seq` hashJValPairs h' rest

hashJValString :: String -> Int
hashJValString = hashJValChars 0

hashJValChars :: Int -> String -> Int
hashJValChars h [] = h
hashJValChars h (c : rest) =
  let h' = h * 33 + ord c in h' `seq` hashJValChars h' rest

-- Note [B3 JSTG Frontend Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The old 'ordered' probed every binder against an association 'seen'
-- list (linear digest\/identity scan per binder) and every ordinal
-- against an association counter list (linear key scan per binder):
-- quadratic in the group size.  The rewrite precomputes both answers
-- in batch and then scans once in traversal order, so the FIRST
-- failure (duplicate before ordinal at each binder, leftmost binder
-- wins) is bit-identical:
--
-- * 'firstDups': binder indices stable-sorted by structural digest
--   (O(N log N)); only digest-equal candidates run the exact '(==)'
--   decider, in traversal order, yielding each binder's first-bound
--   path exactly as the incremental scan did.
-- * 'expectedOrdinals': @Just@-ordinal binders stable-sorted by
--   counter key (O(N log N)) with ranks assigned per equal-key run,
--   matching the incremental counter (only @Just@ ordinals consume).
--
-- 'hasDupKeys' drops the quadratic 'nub'\/'elem' probe for a
-- sort-plus-adjacent check (O(N log N)).  See Note [B3 JSTG Frontend
-- Perf] in 'NativeUnlit' for the slice-wide linearization contract.
ordered :: String -> String -> [Binder] -> Check ()
ordered duplicateRule ordinalRule binders =
  scan (zip3 binders (firstDups binders) (expectedOrdinals binders))
  where
    scan [] = pure ()
    scan ((Binder _ path _ ordinal _, dup, expected) : rest) = case dup of
      Just first -> violation duplicateRule path
        ("duplicate full identity; first bound at " ++ first)
      Nothing -> case (ordinal, expected) of
        (Just actual, Just want) ->
          if actual == want then scan rest
          else violation ordinalRule (path ++ "/ord")
            ("ordinal " ++ show actual ++ "; traversal order requires " ++ show want)
        _ -> scan rest

-- | For each binder in traversal order, the path where its identical
-- full identity was first bound ('Nothing' when it is new).
-- See Note [B3 JSTG Frontend Perf].
firstDups :: [Binder] -> [Maybe String]
firstDups binders = map snd (sortOn fst (concatMap markGroup (runs sorted)))
  where
    tagged =
      [ (hashJVal ident, idx, ident, path)
      | (idx, Binder ident path _ _ _) <- zip ([0 ..] :: [Int]) binders
      ]
    sorted = sortOn fst4 tagged
    fst4 (d, _, _, _) = d
    runs [] = []
    runs ((d, i, ident, path) : xs) =
      let (same, rest) = span ((== d) . fst4) xs
          group = (i, ident, path)
            : map (\(_, j, ident2, path2) -> (j, ident2, path2)) same
      in group : runs rest
    markGroup members = go [] (sortOn fst3 members)
      where
        fst3 (j, _, _) = j
        go _ [] = []
        go seen ((j, ident, path) : js) =
          case [p | (ident', p) <- seen, ident' == ident] of
            (first : _) -> (j, Just first) : go seen js
            [] -> (j, Nothing) : go ((ident, path) : seen) js

-- | For each binder in traversal order, the ordinal the traversal
-- counter requires ('Nothing' for binders without @ord@, which consume
-- no counter).  Ranks come from stable key order, matching the
-- incremental @(key, next)@ association scan.
-- See Note [B3 JSTG Frontend Perf].
expectedOrdinals :: [Binder] -> [Maybe Integer]
expectedOrdinals binders = fill 0 ranked
  where
    n = length binders
    justs =
      [ (key, idx)
      | (idx, Binder _ _ key (Just _) _) <- zip ([0 ..] :: [Int]) binders
      ]
    ranked = sortOn fst (assignRank (sortOn fst justs))
    assignRank [] = []
    assignRank ((key, idx) : rest) = (idx, 0) : walkRank key 1 rest
    walkRank _ _ [] = []
    walkRank prev rank ((key, idx) : rest)
      | key == prev = (idx, rank) : walkRank prev (rank + 1) rest
      | otherwise = (idx, 0) : walkRank key 1 rest
    fill i pairs
      | i >= n = []
      | otherwise = case pairs of
          (j, e) : rest | j == i -> Just e : fill (i + 1) rest
          _ -> Nothing : fill (i + 1) pairs

-- Return top binders plus a separate local pre-order for EACH RHS. Strings
-- contribute top binders (including internal ordinals), but no local walk.
topItem :: String -> JVal -> Check ([Binder], [[Binder]])
topItem path value = do
  item <- object path value
  kind <- field path "kind" item >>= text (path ++ "/kind")
  case kind of
    "string" -> do
      keys path ["kind", "binder", "bytes"] [] item
      top <- field path "binder" item >>= binder True (path ++ "/binder")
      pure ([top], [])
    "bind" -> do
      keys path ["kind", "binds", "rec"] [] item
      _ <- field path "rec" item >>= boolean (path ++ "/rec")
      binds <- field path "binds" item >>= array (path ++ "/binds")
      ensure (not (null binds)) (path ++ ": empty bind group")
      entries <- indexedM (bindEntry True) (path ++ "/binds") binds
      locals <- mapM (uncurry localBinders . snd) entries
      pure (map fst entries, locals)
    _ -> uncovered (path ++ ": unknown top-level item kind " ++ kind)

bindEntry :: Bool -> String -> JVal -> Check (Binder, (String, JVal))
bindEntry top path value = do
  entry <- object path value
  -- Revision 4 (W22A): the 2.3-draft opt_facts keys ride a binds[] entry
  -- next to binder/rhs. This checker owns binder identity only; the V-opt
  -- version gate and value rules live in jstg2 and Reader.java.
  keys path ["binder", "rhs"] ["tag_sig", "one_shot", "strictness", "cpr"] entry
  bound <- field path "binder" entry >>= binder top (path ++ "/binder")
  rhs <- field path "rhs" entry
  pure (bound, (path ++ "/rhs", rhs))

localBinders :: String -> JVal -> Check [Binder]
localBinders path value = do
  rhs <- object path value
  kind <- field path "kind" rhs >>= text (path ++ "/kind")
  case kind of
    "con" -> keys path ["kind", "con", "args", "ccs"] ["ticks"] rhs >> pure []
    "closure" -> do
      keys path ["kind", "args", "free", "body", "ccs", "update"] ["type_reps", "dead_end"] rhs
      args <- field path "args" rhs >>= array (path ++ "/args")
      formals <- indexedM (binder False) (path ++ "/args") args
      body <- field path "body" rhs >>= exprBinders (path ++ "/body")
      pure (formals ++ body)
    _ -> uncovered (path ++ ": unknown rhs kind " ++ kind)

exprBinders :: String -> JVal -> Check [Binder]
exprBinders path value = do
  expr <- object path value
  tag <- field path "e" expr >>= text (path ++ "/e")
  case tag of
    "case" -> do
      keys path ["e", "scrut", "binder", "alt_type", "alts"] [] expr
      scrut <- field path "scrut" expr >>= exprBinders (path ++ "/scrut")
      bound <- field path "binder" expr >>= binder False (path ++ "/binder")
      alts <- field path "alts" expr >>= array (path ++ "/alts")
      alternatives <- indexedM altBinders (path ++ "/alts") alts
      pure (scrut ++ [bound] ++ concat alternatives)
    "let" -> letBinders path expr
    "let-no-escape" -> letBinders path expr
    "tick" -> do
      keys path ["e", "tick", "body"] [] expr
      field path "body" expr >>= exprBinders (path ++ "/body")
    "app" -> leaf ["e", "fun", "args"] [] expr
    "lit" -> leaf ["e", "lit"] [] expr
    "con" -> leaf ["e", "con", "args", "arg_reps"] [] expr
    "op" -> leaf ["e", "op", "args", "result_reps"] ["result_tycon"] expr
    _ -> uncovered (path ++ ": unknown expression kind " ++ tag)
  where
    leaf required optional expr = keys path required optional expr >> pure []

altBinders :: String -> JVal -> Check [Binder]
altBinders path value = do
  alt <- object path value
  keys path ["con", "binders", "rhs"] [] alt
  binders <- field path "binders" alt >>= array (path ++ "/binders")
  bound <- indexedM (binder False) (path ++ "/binders") binders
  rhs <- field path "rhs" alt >>= exprBinders (path ++ "/rhs")
  pure (bound ++ rhs)

letBinders :: String -> [(String, JVal)] -> Check [Binder]
letBinders path expr = do
  keys path ["e", "rec", "binds", "body"] [] expr
  _ <- field path "rec" expr >>= boolean (path ++ "/rec")
  binds <- field path "binds" expr >>= array (path ++ "/binds")
  ensure (not (null binds)) (path ++ ": empty let group")
  entries <- indexedM (bindEntry False) (path ++ "/binds") binds
  nested <- mapM (uncurry localBinders . snd) entries
  body <- field path "body" expr >>= exprBinders (path ++ "/body")
  pure (map fst entries ++ concat nested ++ body)

binder :: Bool -> String -> JVal -> Check Binder
binder top path value = do
  fields <- object path value
  keys path (["id", "reps"] ++ if top then ["exported"] else []) [] fields
  _ <- field path "reps" fields >>= array (path ++ "/reps")
  if top
    then do _ <- field path "exported" fields >>= boolean (path ++ "/exported"); pure ()
    else pure ()
  raw <- field path "id" fields
  ident <- object (path ++ "/id") raw
  keys path (["entity", "name", "ns"] ++ if top then ["unit", "module"] else ["ord"])
    (["parent"] ++ if top then ["ord"] else []) ident
  entity <- field path "entity" ident >>= text path
  name <- field path "name" ident >>= text path
  ns <- field path "ns" ident >>= text path
  ensure (entity == "binding" && not (null name) && ns `elem` ["v", "d", "t", "tv", "f"])
    (path ++ ": malformed binding identity")
  parent <- case lookup "parent" ident of
    Just (JStr p) | ns == "f" -> pure (Just p)
    Nothing | ns /= "f" -> pure Nothing
    _ -> uncovered (path ++ ": parent must occur exactly for namespace f")
  ordinal <- case lookup "ord" ident of
    Just number -> Just <$> natural path number
    Nothing -> pure Nothing
  origin <- if top
    then Just <$> modulePair path (JObj [(if k == "module" then "name" else k, v)
                                      | (k, v) <- ident, k `elem` ["unit", "module"]])
    else pure Nothing
  pure (Binder (JObj (sortOn fst ident)) (path ++ "/id") (ns, parent, name) ordinal origin)

natural :: String -> JVal -> Check Integer
natural _ (JNum raw)
  | valid raw = pure (strictLeft (\n c -> n * 10 + toInteger (fromEnum c - fromEnum '0')) 0 raw)
  where
    valid "0" = True
    valid s@(first : rest) = length s <= 10 && first `elem` ['1' .. '9']
      && all (`elem` ['0' .. '9']) rest && (length s < 10 || s <= "2147483647")
    valid [] = False
natural path _ = uncovered (path ++ ": malformed ordinal")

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

modulePair :: String -> JVal -> Check (String, String)
modulePair path value = do
  fields <- object path value
  keys path ["unit", "name"] [] fields
  unit <- field path "unit" fields >>= text path
  name <- field path "name" fields >>= text path
  ensure (not (null unit) && not (null name)) (path ++ ": empty module identity")
  pure (unit, name)

object :: String -> JVal -> Check [(String, JVal)]
object path (JObj fields) = do
  ensure (not (hasDupKeys (map fst fields))) (path ++ ": duplicate object keys")
  pure fields
object path _ = uncovered (path ++ ": expected object")

-- | Duplicate-key probe: sort once (O(N log N)) and report adjacent
-- equality in one linear pass.  Same verdict as the old quadratic
-- 'elem' scan.  See Note [B3 JSTG Frontend Perf].
hasDupKeys :: [String] -> Bool
hasDupKeys names = any adjacentEqual (zip sorted (drop 1 sorted))
  where
    sorted = sort names
    adjacentEqual (a, b) = a == b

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

ensure :: Bool -> String -> Check ()
ensure True _ = pure ()
ensure False message = uncovered message

uncovered :: String -> Check a
uncovered = Left . Uncovered . ("V3 prerequisite/coverage: " ++)

violation :: String -> String -> String -> Check a
violation rule path message = Left (Fail (rule ++ ": " ++ path ++ ": " ++ message))
