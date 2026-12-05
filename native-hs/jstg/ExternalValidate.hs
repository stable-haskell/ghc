-- SPDX-License-Identifier: Apache-2.0
-- | V4.3 only, following protected jstg2/validate.py _Semantics.use,
-- rhs/expr/args/case/let/externals and sorted_ids.
--
-- PRECONDITION: full schema/header validation by the caller. Walk-critical
-- malformed or unknown shapes return 'Uncovered'. 'Pass' says only that
-- externals are sorted, unique, nonhome and actually resolved through the
-- table. It does NOT prove V4.1 resolution, V4.2 free lists or other rules.
-- An unlisted global use is V4.1-owned, not an invented V4.3 failure.
-- Top-level IDs take precedence over externals; constructor/type positions
-- never count as value references. No root-main exception exists in V4.3.
module ExternalValidate (validateExternals) where

import Data.Char (ord)
import Data.List (intercalate, sort, sortOn)
import Jstg.Json (JVal (..))
import Numeric (showHex)
import Validate (Verdict (..))

type Check a = Either Verdict a
type Home = (String, String)
-- Canonical rendering retains EVERY identity field, not a short-name key.
type Ident = (String, Maybe Home)

validateExternals :: JVal -> Verdict
validateExternals value = either id (const Pass) $ do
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
  collected <- indexedM topItem "#/bindings" items
  entries <- field "#" "externals" doc >>= array "#/externals"
  external <- indexedM externalId "#/externals" entries
  sortedUnique external
  let tops = concatMap fst collected
      uses = concatMap snd collected
      extKeys = map (fst . snd) external
      resolved = resolveKeys home tops uses extKeys
      marks = usedMarks resolved extKeys
  mapM_ (uncurry (checkExternal home)) (zip marks external)

-- Note [B3 JSTG Frontend Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The old shape probed every use against the top-level and externals
-- key lists ('notElem'\/'elem' per use) and every external against a
-- growing 'seen' list plus the resolved list: quadratic in the number
-- of bindings and uses.  The rewrite sorts each key list once
-- (O(N log N)) and finishes with linear merges: 'resolveKeys' keeps
-- non-home global uses minus top-level keys intersected with table
-- keys; 'usedMarks' aligns one reachability bit per table entry in
-- table order; 'sortedUnique' reports the first duplicate\/order
-- violation in traversal order from batch precomputes.  Verdicts and
-- messages are unchanged.  See Note [B3 JSTG Frontend Perf] in
-- 'NativeUnlit' for the slice-wide linearization contract.
--
-- | Externals-table reachability keys, sorted: non-home global uses
-- that are neither top-level nor outside the externals table.
-- Membership-identical to the old per-use scan.
-- See Note [B3 JSTG Frontend Perf].
resolveKeys :: Home -> [String] -> [Ident] -> [String] -> [String]
resolveKeys home tops uses extKeys =
  mergeIntersect (mergeDiff useKeys (sort tops)) (sort extKeys)
  where
    useKeys = sort [key | (key, Just origin) <- uses, origin /= home]

-- | Linear merge difference of ascending lists (duplicates kept when
-- still unmatched, so membership matches the unsorted scan).
mergeDiff :: Ord a => [a] -> [a] -> [a]
mergeDiff [] _ = []
mergeDiff xs [] = xs
mergeDiff (x : xs) (y : ys) = case compare x y of
  LT -> x : mergeDiff xs (y : ys)
  EQ -> mergeDiff xs ys
  GT -> mergeDiff (x : xs) ys

-- | Linear merge intersection of ascending lists (membership only;
-- duplicates never affect the reachability verdicts).
mergeIntersect :: Ord a => [a] -> [a] -> [a]
mergeIntersect [] _ = []
mergeIntersect _ [] = []
mergeIntersect (x : xs) (y : ys) = case compare x y of
  LT -> mergeIntersect xs (y : ys)
  EQ -> x : mergeIntersect xs ys
  GT -> mergeIntersect (x : xs) ys

-- | Per-entry reachability marks aligned with the externals table
-- order: one linear merge of the key-sorted table against the sorted
-- resolved keys replaces the per-entry 'notElem' scan.
-- See Note [B3 JSTG Frontend Perf].
usedMarks :: [String] -> [String] -> [Bool]
usedMarks resolved extKeys =
  map snd (sortOn fst (markAll sortedKeys resolved))
  where
    sortedKeys = sortOn fst (zip extKeys ([0 ..] :: [Int]))
    markAll [] _ = []
    markAll ((key, idx) : rest) avail = case dropWhile (< key) avail of
      (top : _) | top == key -> (idx, True) : markAll rest avail
      _ -> (idx, False) : markAll rest avail

-- | First-violation scan in traversal order: a duplicate reports
-- before an order violation at the same entry, and the leftmost bad
-- entry wins, exactly as the incremental scan did.
-- See Note [B3 JSTG Frontend Perf].
sortedUnique :: [(String, Ident)] -> Check ()
sortedUnique entries = scan (zip3 entries (firstSeen entries) (orderBad entries))
  where
    scan [] = pure ()
    scan (((path, _), dup, bad) : rest) = case dup of
      Just _ -> violation path "duplicate external identity"
      Nothing
        | bad -> violation path "external identities are not in canonical rendering order"
        | otherwise -> scan rest

-- | For each table entry in traversal order, the first-bound path of
-- its key ('Nothing' when new): indices stable-sorted by key
-- (O(N log N)) with traversal-order marks per equal-key run.
-- See Note [B3 JSTG Frontend Perf].
firstSeen :: [(String, Ident)] -> [Maybe String]
firstSeen entries = map snd (sortOn fst (concatMap markGroup (runs sorted)))
  where
    tagged = [(key, idx, path) | (idx, (path, (key, _))) <- zip ([0 ..] :: [Int]) entries]
    sorted = sortOn fst3 tagged
    fst3 (key, _, _) = key
    runs [] = []
    runs ((key, idx, path) : rest) =
      let (same, others) = span ((== key) . fst3) rest
          group = (idx, path) : map (\(_, j, p) -> (j, p)) same
      in group : runs others
    markGroup members = go Nothing (sortOn fst members)
      where
        go _ [] = []
        go first ((j, path) : js) = case first of
          Just firstPath -> (j, Just firstPath) : go first js
          Nothing -> (j, Nothing) : go (Just path) js

-- | For each table entry, whether its key sorts strictly below its
-- predecessor's (one linear pass).  See Note [B3 JSTG Frontend Perf].
orderBad :: [(String, Ident)] -> [Bool]
orderBad entries = go Nothing allKeys
  where
    allKeys = [key | (_, (key, _)) <- entries]
    go _ [] = []
    go prev (key : rest) = maybe False (key <) prev : go (Just key) rest

checkExternal :: Home -> Bool -> (String, Ident) -> Check ()
checkExternal home used (path, (_, origin))
  | origin == Just home = violation path "external identity belongs to this document's module"
  | not used = violation path "external identity is not used through this table"
  | otherwise = pure ()

externalId :: String -> JVal -> Check (String, Ident)
externalId path value = do
  entry <- object path value
  keys path ["id", "arity", "details", "lf"] ["reps", "dead_end"] entry
  ident <- field path "id" entry
  fields <- object (path ++ "/id") ident
  ensure ("unit" `elem` map fst fields && "ord" `notElem` map fst fields)
    (path ++ ": external id must be global, without ord")
  parsed <- identity (path ++ "/id") ident
  pure (path ++ "/id", parsed)

topItem :: String -> JVal -> Check ([String], [Ident])
topItem path value = do
  item <- object path value
  kind <- field path "kind" item >>= text (path ++ "/kind")
  case kind of
    "string" -> do
      keys path ["kind", "binder", "bytes"] [] item
      ident <- field path "binder" item >>= binder True (path ++ "/binder")
      pure ([fst ident], [])
    "bind" -> do
      keys path ["kind", "binds", "rec"] [] item
      _ <- field path "rec" item >>= boolean (path ++ "/rec")
      binds <- field path "binds" item >>= array (path ++ "/binds")
      ensure (not (null binds)) (path ++ ": empty bind group")
      parsed <- indexedM (bindEntry True) (path ++ "/binds") binds
      pure (map (fst . fst) parsed, concatMap snd parsed)
    _ -> uncovered (path ++ ": unknown top-level kind " ++ kind)

bindEntry :: Bool -> String -> JVal -> Check (Ident, [Ident])
bindEntry top path value = do
  entry <- object path value
  -- Revision 4 (W22A): the 2.3-draft opt_facts keys ride a binds[] entry
  -- next to binder/rhs. This checker owns use-reachability only; the V-opt
  -- version gate and value rules live in jstg2 and Reader.java.
  keys path ["binder", "rhs"] ["tag_sig", "one_shot", "strictness", "cpr"] entry
  ident <- field path "binder" entry >>= binder top (path ++ "/binder")
  uses <- field path "rhs" entry >>= rhsUses (path ++ "/rhs")
  pure (ident, uses)

rhsUses :: String -> JVal -> Check [Ident]
rhsUses path value = do
  rhs <- object path value
  kind <- field path "kind" rhs >>= text (path ++ "/kind")
  case kind of
    "con" -> do
      keys path ["kind", "args", "ccs", "con"] ["ticks"] rhs
      arguments path rhs
    "closure" -> do
      keys path ["kind", "args", "free", "body", "ccs", "update"] ["type_reps", "dead_end"] rhs
      free <- field path "free" rhs >>= array (path ++ "/free")
      captured <- indexedM identity (path ++ "/free") free
      args <- field path "args" rhs >>= array (path ++ "/args")
      _ <- indexedM (binder False) (path ++ "/args") args
      body <- field path "body" rhs >>= exprUses (path ++ "/body")
      pure (captured ++ body)
    _ -> uncovered (path ++ ": unknown rhs kind " ++ kind)

exprUses :: String -> JVal -> Check [Ident]
exprUses path value = do
  expr <- object path value
  tag <- field path "e" expr >>= text (path ++ "/e")
  case tag of
    "app" -> do
      keys path ["e", "fun", "args"] [] expr
      fun <- field path "fun" expr >>= identity (path ++ "/fun")
      args <- arguments path expr
      pure (fun : args)
    "lit" -> do
      keys path ["e", "lit"] [] expr
      _ <- field path "lit" expr >>= object (path ++ "/lit")
      pure []
    "con" -> keys path ["e", "con", "args", "arg_reps"] [] expr >> arguments path expr
    "op" -> keys path ["e", "op", "args", "result_reps"] ["result_tycon"] expr >> arguments path expr
    "tick" -> do
      keys path ["e", "tick", "body"] [] expr
      field path "body" expr >>= exprUses (path ++ "/body")
    "case" -> do
      keys path ["e", "scrut", "binder", "alt_type", "alts"] [] expr
      scrut <- field path "scrut" expr >>= exprUses (path ++ "/scrut")
      _ <- field path "binder" expr >>= binder False (path ++ "/binder")
      alts <- field path "alts" expr >>= array (path ++ "/alts")
      uses <- indexedM altUses (path ++ "/alts") alts
      pure (scrut ++ concat uses)
    "let" -> letUses path expr
    "let-no-escape" -> letUses path expr
    _ -> uncovered (path ++ ": unknown expression kind " ++ tag)

altUses :: String -> JVal -> Check [Ident]
altUses path value = do
  alt <- object path value
  keys path ["con", "binders", "rhs"] [] alt
  binders <- field path "binders" alt >>= array (path ++ "/binders")
  _ <- indexedM (binder False) (path ++ "/binders") binders
  field path "rhs" alt >>= exprUses (path ++ "/rhs")

letUses :: String -> [(String, JVal)] -> Check [Ident]
letUses path expr = do
  keys path ["e", "rec", "binds", "body"] [] expr
  _ <- field path "rec" expr >>= boolean (path ++ "/rec")
  binds <- field path "binds" expr >>= array (path ++ "/binds")
  ensure (not (null binds)) (path ++ ": empty let group")
  parsed <- indexedM (bindEntry False) (path ++ "/binds") binds
  body <- field path "body" expr >>= exprUses (path ++ "/body")
  pure (concatMap snd parsed ++ body)

arguments :: String -> [(String, JVal)] -> Check [Ident]
arguments path expr = do
  args <- field path "args" expr >>= array (path ++ "/args")
  concat <$> indexedM arg (path ++ "/args") args
  where
    arg here value = do
      fields <- object here value
      case fields of
        [("var", ident)] -> (: []) <$> identity (here ++ "/var") ident
        [("lit", lit)] -> object (here ++ "/lit") lit >> pure []
        _ -> uncovered (here ++ ": argument must have exactly var or lit")

binder :: Bool -> String -> JVal -> Check Ident
binder top path value = do
  fields <- object path value
  keys path (["id", "reps"] ++ if top then ["exported"] else []) [] fields
  ident <- field path "id" fields >>= identity (path ++ "/id")
  ensure ((snd ident /= Nothing) == top) (path ++ ": wrong local/global binder shape")
  pure ident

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
  atoms <- mapM atom (sortOn fst fields)
  origin <- if global
    then Just <$> modulePair path (JObj [(if k == "module" then "name" else k, v)
                                      | (k, v) <- fields, k `elem` ["unit", "module"]])
    else pure Nothing
  pure ("{" ++ intercalate "," atoms ++ "}", origin)
  where
    atom ("ord", JNum raw) | natural raw = pure (quote "ord" ++ ":" ++ raw)
    atom ("ord", _) = uncovered (path ++ ": malformed ordinal")
    atom (key, JStr stringValue) = do
      _ <- text path (JStr stringValue)
      pure (quote key ++ ":" ++ quote stringValue)
    atom _ = uncovered (path ++ ": malformed identity field")

-- Identity-only canonical string rendering, exactly canonical._render_string:
-- quote/backslash escapes, lower-case four-hex control escapes, other Unicode
-- scalar characters unchanged. This is not a second JSON parser or writer.
quote :: String -> String
quote value = '"' : concatMap escape value ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape ch | ord ch < 32 = let hex = showHex (ord ch) "" in "\\u" ++ replicate (4 - length hex) '0' ++ hex
    escape ch = [ch]

natural :: String -> Bool
natural "0" = True
natural raw@(first : rest) = length raw <= 10 && first `elem` ['1' .. '9']
  && all (`elem` ['0' .. '9']) rest && (length raw < 10 || raw <= "2147483647")
natural [] = False

modulePair :: String -> JVal -> Check Home
modulePair path value = do
  fields <- object path value
  keys path ["unit", "name"] [] fields
  unit <- field path "unit" fields >>= text path
  name <- field path "name" fields >>= text path
  ensure (not (null unit) && not (null name)) (path ++ ": empty module identity")
  pure (unit, name)

object :: String -> JVal -> Check [(String, JVal)]
object path (JObj fields) = do
  ensure (not (hasDuplicateKeys (map fst fields))) (path ++ ": duplicate object keys")
  pure fields
object path _ = uncovered (path ++ ": expected object")

-- | Duplicate-key probe: sort once (O(N log N)) and report adjacent
-- equality in one linear pass.  See Note [B3 JSTG Frontend Perf].
hasDuplicateKeys :: [String] -> Bool
hasDuplicateKeys names = any adjacentEqual (zip sorted (drop 1 sorted))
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
text path (JStr value) = do
  ensure (all (\ch -> ord ch < 0xd800 || ord ch > 0xdfff) value) (path ++ ": non-scalar Unicode string")
  pure value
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
uncovered = Left . Uncovered . ("V4.3 prerequisite/coverage: " ++)

violation :: String -> String -> Check a
violation path message = Left (Fail ("V4.3: " ++ path ++ ": " ++ message))
