-- SPDX-License-Identifier: Apache-2.0
-- | V9.1/V9.2/V9.3 only, over an already schema/header-admitted document.
--
-- Checks sorted unique table IDs, used constructor/tycon coverage, 1..n
-- listing tags and cross-table agreement. Uses come from every top/local
-- RHS, constructor expression, data alternative, algebraic case type and
-- op result_tycon. Tycon lists alone do NOT use constructors, EXCEPT a
-- result_tycon-named list requires every constructor entry (Revision 2).
-- A result_tycon on a wrong op still creates V9 obligations: its separate
-- V6.6 violation is outside this slice. Unused table entries are permitted.
-- Duplicate IDs within a tycon's listing are not independently forbidden:
-- the protected reference checks 1..n tags and any matching agreement tag.
--
-- Reference: protected jstg2/validate.py _Semantics.tables/sorted_ids/
-- use_constructor/op_result_tycon/expr/case/rhs/let. Full closed identities
-- are compared by their canonical JSON renderings, including JSON escaping
-- and string termination; raw name/tuple sorting is NOT equivalent.
-- Malformed walk/table prerequisites yield Uncovered. Pass is never full
-- schema, V5, V6.6, feature, representation or production admission.
-- Only base and existing read-only Jstg.Json/Validate.Verdict dependencies.
module TableValidate (validateTables, strictLeft) where

import Data.Char (ord)
import Data.List (intercalate, sortBy)
import Jstg.Json (JVal (..))
import Numeric (showHex)
import Validate (Verdict (..), hasDuplicateKeys)

type Check a = Either Verdict a
type Key = String
type Site = (Key, String)
data Constructor = Constructor Key Integer Key String
data Tycon = Tycon Key [(Key, Integer)] String
data Uses = Uses [Site] [Site] [Site]

-- See Note [W166 scope/table scale] in ScopeValidate.
--
-- The constructor/tycon tables below had the same document-scale
-- quadratic shape: 'sorted' compared every table ID against every
-- earlier ID ('key `notElem` seen'), each used constructor/tycon site
-- scanned the whole key list ('key `elem` conKeys'), and 'agreement'
-- plus 'resultObligation' re-scanned the tycon list per site
-- ('findType'). An 8000-entry table document took ~121 s in V9 alone.
-- The replacement stores each key list once in a balanced search tree
-- ('buildMap', one-time O(n log n)) and answers every membership query
-- in O(log n). 'sorted' additionally keeps the exact traversal-order
-- first-failure report: the first duplicate index (same traversal-first
-- rule as 'findDup' in Validate, see Note [W163 duplicate-binder
-- scale]) is compared against the first order-violation index, and the
-- earlier one is reported (a duplicate wins a tie, exactly as the old
-- walk checked duplication before order at each position). Every
-- reported path and message is therefore identical on all inputs; only
-- CPU time changes. Per-tycon listing scans ('matches', per-entry
-- equality) stay linear: listings are entry-scale, never table-scale.
data TreeMap k v = TreeTip | TreeBin k v (TreeMap k v) (TreeMap k v)

-- | Sort stably by key (equal keys keep traversal order), keep the
-- first occurrence of each key -- exactly the old 'findType'
-- setdefault-keeps-first semantics on every input, including tables
-- that later fail 'sorted' -- then build a balanced tree by halving.
buildMap :: Ord k => [(k, v)] -> TreeMap k v
buildMap = build . dedupFirst . sortBy (\a b -> compare (fst a) (fst b))
  where
    dedupFirst [] = []
    dedupFirst ((key, value) : rest) =
      (key, value) : dedupFirst (dropWhile ((== key) . fst) rest)
    build [] = TreeTip
    build entries = case splitAt (length entries `div` 2) entries of
      (left, (key, value) : right) -> TreeBin key value (build left) (build right)
      _ -> TreeTip

lookupMap :: Ord k => k -> TreeMap k v -> Maybe v
lookupMap _ TreeTip = Nothing
lookupMap key (TreeBin keyNode value left right) = case compare key keyNode of
  LT -> lookupMap key left
  GT -> lookupMap key right
  EQ -> Just value

memberMap :: Ord k => k -> TreeMap k v -> Bool
memberMap key set = case lookupMap key set of
  Just _ -> True
  Nothing -> False

-- | Traversal-first duplicate index: the duplicated key whose SECOND
-- occurrence index is smallest is exactly the first duplicate the old
-- seen-list walk reported. Same rule as 'findDup' in Validate.
firstDupIndex :: Ord k => [k] -> Maybe Int
firstDupIndex keyList =
  bestSecond Nothing (sortBy (\a b -> compare (fst a) (fst b)) (zip keyList [(0 :: Int) ..]))
  where
    bestSecond best [] = best
    bestSecond best ((key, _) : tagged) =
      let (second, rest) = secondInRun key tagged
      in bestSecond (tighter best second) rest
    secondInRun key tagged =
      case span ((== key) . fst) tagged of
        ([], rest) -> (Nothing, rest)
        ((_, second) : _, rest) -> (Just second, rest)
    tighter best Nothing = best
    tighter Nothing (Just second) = Just second
    tighter (Just first) (Just second)
      | second < first = Just second
      | otherwise = Just first

empty :: Uses
empty = Uses [] [] []

combine :: Uses -> Uses -> Uses
combine (Uses a b c) (Uses x y z) = Uses (a ++ x) (b ++ y) (c ++ z)

validateTables :: JVal -> Verdict
validateTables value = either id (const Pass) $ do
  doc <- object "#" value
  keys "#" ["bindings", "constructors", "externals", "format", "interface",
             "module", "opt", "opt_flags", "producer", "profile", "requires",
             "tycons", "version"] [] doc
  format <- field "#" "format" doc >>= text "#/format"
  version <- field "#" "version" doc >>= text "#/version"
  ensure (format == "jstg" && version `elem` ["2.0-draft", "2.1-draft", "2.2-draft", "2.3-draft"])
    "#: schema/header prerequisite not met"
  cons <- field "#" "constructors" doc >>= array "#/constructors" >>= indexedM constructor "#/constructors"
  types <- field "#" "tycons" doc >>= array "#/tycons" >>= indexedM tycon "#/tycons"
  uses <- field "#" "bindings" doc >>= array "#/bindings" >>= collect topItem "#/bindings"
  -- Complete walk-critical shape checks before reporting semantic failures.
  tables cons types uses

tables :: [Constructor] -> [Tycon] -> Uses -> Check ()
tables cons types (Uses usedCons usedTypes results) = do
  sorted "V9.1" [(key, path ++ "/id") | Constructor key _ _ path <- cons]
  mapM_ (\(key, path) -> violation "V9.1" (memberMap key conSet) path "used constructor has no table entry") usedCons
  mapM_ resultObligation results
  sorted "V9.2" [(key, path ++ "/id") | Tycon key _ path <- types]
  mapM_ tags types
  mapM_ (\(key, path) -> violation "V9.2" (memberMap key typeSet) path "used tycon has no table entry")
    (usedTypes ++ [(key, path ++ "/tycon") | Constructor _ _ key path <- cons])
  mapM_ agreement cons
  where
    conSet = buildMap [(key, ()) | Constructor key _ _ _ <- cons]
    typeSet = buildMap [(key, ()) | Tycon key _ _ <- types]
    typeMap = buildMap [(key, entries) | Tycon key entries _ <- types]
    findType key = lookupMap key typeMap
    resultObligation (key, site) = case findType key of
      Nothing -> pure () -- Missing type entry belongs to V9.2.
      Just entries -> mapM_ (\(con, _) -> violation "V9.1" (memberMap con conSet) site
        "result_tycon lists a constructor without a table entry") entries
    tags (Tycon _ entries path) = mapM_ (\(i, (_, tag)) -> violation "V9.2" (tag == i + 1)
      (path ++ "/constructors/" ++ show i ++ "/tag") "tycon tags must run 1..n in order")
      (zip [0 :: Integer ..] entries)
    agreement (Constructor key tag typeKey path) = case findType typeKey of
      Nothing -> pure () -- V9.2 owns this absence.
      Just entries -> do
        let matches = [listedTag | (listed, listedTag) <- entries, listed == key]
        violation "V9.3" (not (null matches)) (path ++ "/tycon") "tycon does not list this constructor"
        violation "V9.3" (tag `elem` matches) (path ++ "/tag") "constructor tag disagrees with tycon listing"

-- | Order-preserving first-failure duplicate/order check. The reported
-- (path, message) pair is exactly what the old seen-list walk reported:
-- the old walk stopped at the first index failing either leg (checking
-- duplication before order at each position), so comparing the first
-- duplicate index against the first order-violation index -- with the
-- duplicate winning a tie -- selects the identical site and message.
sorted :: String -> [Site] -> Check ()
sorted rule sites = case pick (firstDupIndex keyList) (firstOrderIndex keyList) of
  Nothing -> pure ()
  Just (index, isDup) -> case drop index sites of
    (_, path) : _ -> violation rule False path
      (if isDup then "duplicate table identity" else "table IDs are not in canonical JSON order")
    [] -> pure () -- Unreachable: a reported index always selects a site.
  where
    keyList = map fst sites
    pick Nothing Nothing = Nothing
    pick (Just dup) Nothing = Just (dup, True)
    pick Nothing (Just order) = Just (order, False)
    pick (Just dup) (Just order)
      | dup <= order = Just (dup, True)
      | otherwise = Just (order, False)

-- | First index whose key is smaller than its predecessor: the exact old
-- order leg as a linear scan with early exit.
firstOrderIndex :: Ord k => [k] -> Maybe Int
firstOrderIndex keyList = go (0 :: Int) Nothing keyList
  where
    go _ _ [] = Nothing
    go index previous (key : rest)
      | maybe False (key <) previous = Just index
      | otherwise = go (index + 1) (Just key) rest

constructor :: String -> JVal -> Check Constructor
constructor path value = do
  row <- object path value
  keys path ["id", "rep_arity", "tag", "tycon"] ["field_reps", "unboxed"] row
  ensure (("field_reps" `elem` map fst row) /= ("unboxed" `elem` map fst row))
    (path ++ ": exactly one of field_reps/unboxed is required")
  case lookup "field_reps" row of
    Just reps -> do
      values <- array (path ++ "/field_reps") reps
      _ <- mapM (text (path ++ "/field_reps")) values
      pure ()
    Nothing -> do
      unboxed <- field path "unboxed" row >>= text path
      ensure (unboxed `elem` ["tuple", "sum"]) (path ++ ": unknown unboxed kind")
  _ <- field path "rep_arity" row >>= natural path 0
  key <- field path "id" row >>= identity "constructor" "d" (path ++ "/id")
  tag <- field path "tag" row >>= natural (path ++ "/tag") 1
  typeKey <- field path "tycon" row >>= identity "tycon" "t" (path ++ "/tycon")
  pure (Constructor key tag typeKey path)

tycon :: String -> JVal -> Check Tycon
tycon path value = do
  row <- object path value
  keys path ["id", "constructors"] [] row
  key <- field path "id" row >>= identity "tycon" "t" (path ++ "/id")
  entries <- field path "constructors" row >>= array (path ++ "/constructors")
    >>= indexedM listing (path ++ "/constructors")
  pure (Tycon key entries path)
  where
    listing here valueEntry = do
      row <- object here valueEntry
      keys here ["id", "tag"] [] row
      key <- field here "id" row >>= identity "constructor" "d" (here ++ "/id")
      tag <- field here "tag" row >>= natural (here ++ "/tag") 1
      pure (key, tag)

topItem :: String -> JVal -> Check Uses
topItem path value = do
  row <- object path value
  kind <- field path "kind" row >>= text path
  case kind of
    "string" -> keys path ["kind", "binder", "bytes"] [] row >> pure empty
    "bind" -> do
      keys path ["kind", "rec", "binds"] [] row
      field path "binds" row >>= array path >>= collect binding (path ++ "/binds")
    _ -> uncovered (path ++ ": unknown top-level kind")

binding :: String -> JVal -> Check Uses
binding path value = do
  row <- object path value
  keys path ["binder", "rhs"] ["tag_sig", "one_shot", "strictness", "cpr"] row
  field path "rhs" row >>= rhs (path ++ "/rhs")

rhs :: String -> JVal -> Check Uses
rhs path value = do
  row <- object path value
  kind <- field path "kind" row >>= text path
  case kind of
    "con" -> do
      keys path ["kind", "args", "ccs", "con"] ["ticks"] row
      constructorUse path row
    "closure" -> do
      keys path ["kind", "args", "free", "body", "ccs", "update"] ["type_reps", "dead_end"] row
      field path "body" row >>= expr (path ++ "/body")
    _ -> uncovered (path ++ ": unknown RHS kind")

expr :: String -> JVal -> Check Uses
expr path value = do
  row <- object path value
  tag <- field path "e" row >>= text path
  case tag of
    "app" -> keys path ["e", "fun", "args"] [] row >> pure empty
    "lit" -> keys path ["e", "lit"] [] row >> pure empty
    "con" -> keys path ["e", "con", "args", "arg_reps"] [] row >> constructorUse path row
    "op" -> do
      keys path ["e", "op", "args", "result_reps"] ["result_tycon"] row
      case lookup "result_tycon" row of
        Nothing -> pure empty -- Missing tagToEnum# field is solely V6.6.
        Just ident -> do
          let here = path ++ "/result_tycon"
          key <- identity "tycon" "t" here ident
          pure (Uses [] [(key, here)] [(key, here)])
    "tick" -> do
      keys path ["e", "tick", "body"] [] row
      field path "body" row >>= expr (path ++ "/body")
    "case" -> do
      keys path ["e", "scrut", "binder", "alt_type", "alts"] [] row
      scrut <- field path "scrut" row >>= expr (path ++ "/scrut")
      typeUses <- field path "alt_type" row >>= altType (path ++ "/alt_type")
      alts <- field path "alts" row >>= array path >>= collect alternative (path ++ "/alts")
      pure (scrut `combine` typeUses `combine` alts)
    "let" -> letExpr path row
    "let-no-escape" -> letExpr path row
    _ -> uncovered (path ++ ": unknown expression kind")

letExpr :: String -> [(String, JVal)] -> Check Uses
letExpr path row = do
  keys path ["e", "rec", "binds", "body"] [] row
  binds <- field path "binds" row >>= array path >>= collect binding (path ++ "/binds")
  body <- field path "body" row >>= expr (path ++ "/body")
  pure (binds `combine` body)

constructorUse :: String -> [(String, JVal)] -> Check Uses
constructorUse path row = do
  let here = path ++ "/con"
  case lookup "args" row of
    Just args -> array (path ++ "/args") args >> pure ()
    Nothing -> pure ()
  key <- field path "con" row >>= identity "constructor" "d" here
  pure (Uses [(key, here)] [] [])

altType :: String -> JVal -> Check Uses
altType path value = do
  row <- object path value
  tag <- field path "t" row >>= text path
  case tag of
    "alg" -> do
      keys path ["t", "tycon"] [] row
      key <- field path "tycon" row >>= identity "tycon" "t" (path ++ "/tycon")
      pure (Uses [] [(key, path ++ "/tycon")] [])
    "poly" -> keys path ["t"] [] row >> pure empty
    "multi" -> keys path ["t", "arity"] [] row >> pure empty
    "prim" -> keys path ["t", "rep"] [] row >> pure empty
    _ -> uncovered (path ++ ": unknown alternative type")

alternative :: String -> JVal -> Check Uses
alternative path value = do
  row <- object path value
  keys path ["con", "binders", "rhs"] [] row
  con <- field path "con" row >>= object (path ++ "/con")
  tag <- field path "c" con >>= text path
  used <- case tag of
    "data" -> keys path ["c", "con"] [] con >> constructorUse (path ++ "/con") con
    "default" -> keys path ["c"] [] con >> pure empty
    "lit" -> keys path ["c", "lit"] [] con >> pure empty
    _ -> uncovered (path ++ ": unknown alternative constructor")
  body <- field path "rhs" row >>= expr (path ++ "/rhs")
  pure (used `combine` body)

-- Fixed closed five-string identity key, not a general JSON renderer.
identity :: String -> String -> String -> JVal -> Check Key
identity entity ns path value = do
  row <- object path value
  let names = ["entity", "module", "name", "ns", "unit"]
  keys path names [] row
  values <- mapM (\key -> field path key row >>= text path) names
  ensure (all (not . null) values && lookup "entity" row == Just (JStr entity)
    && lookup "ns" row == Just (JStr ns)) (path ++ ": malformed identity")
  pure ("{" ++ intercalate "," [quoted key ++ ":" ++ quoted val | (key, val) <- zip names values] ++ "}")

quoted :: String -> String
quoted value = '"' : concatMap escape value ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape c | ord c < 32 = let hex = showHex (ord c) "" in "\\u" ++ replicate (4 - length hex) '0' ++ hex
             | otherwise = [c]

natural :: String -> Integer -> JVal -> Check Integer
natural path minimumValue (JNum raw) = do
  ensure (raw == "0" || case raw of
    first : rest -> first `elem` ['1' .. '9'] && all (`elem` ['0' .. '9']) rest
    [] -> False) (path ++ ": malformed natural")
  ensure (length raw <= 10) (path ++ ": natural out of range")
  let n = strictLeft (\a c -> a * 10 + toInteger (ord c - ord '0')) 0 raw
  ensure (n >= minimumValue && n <= 2147483647) (path ++ ": natural out of range")
  pure n
natural path _ _ = uncovered (path ++ ": expected natural")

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

-- See Note [W169 strict key-scan scale] in Validate.
object :: String -> JVal -> Check [(String, JVal)]
object path (JObj row) = ensure (not (hasDuplicateKeys (map fst row)))
  (path ++ ": duplicate object keys") >> pure row
object path _ = uncovered (path ++ ": expected object")

keys :: String -> [String] -> [String] -> [(String, JVal)] -> Check ()
keys path required optional row = ensure (all (`elem` map fst row) required
  && all (`elem` (required ++ optional)) (map fst row)) (path ++ ": schema prerequisite: missing/unknown keys")

field :: String -> String -> [(String, JVal)] -> Check JVal
field path key row = maybe (uncovered (path ++ ": missing " ++ key)) pure (lookup key row)

text :: String -> JVal -> Check String
text _ (JStr value) = pure value
text path _ = uncovered (path ++ ": expected string")

array :: String -> JVal -> Check [JVal]
array _ (JArr values) = pure values
array path _ = uncovered (path ++ ": expected array")

indexedM :: (String -> JVal -> Check a) -> String -> [JVal] -> Check [a]
indexedM action path values = sequence [action (path ++ "/" ++ show i) value | (i, value) <- zip [0 :: Int ..] values]

collect :: (String -> JVal -> Check Uses) -> String -> [JVal] -> Check Uses
collect action path values = foldr combine empty <$> indexedM action path values

violation :: String -> Bool -> String -> String -> Check ()
violation _ True _ _ = pure ()
violation rule False path message = Left (Fail (rule ++ ": " ++ path ++ ": " ++ message))

ensure :: Bool -> String -> Check ()
ensure True _ = pure ()
ensure False message = uncovered message

uncovered :: String -> Check a
uncovered = Left . Uncovered . ("V9 prerequisite/coverage: " ++)
