-- SPDX-License-Identifier: Apache-2.0
-- | V4.1 only: lexical and global binding-reference resolution.
--
-- PRECONDITION: the caller has validated the document's full schema and
-- header. A 'Pass' here means only that every binding reference walked by
-- V4.1 resolves; it is not schema admission, ordinal validation, free-list
-- completeness (V4.2), external-table exactness (V4.3), or a constructor,
-- type, feature, representation or other semantic verdict. Walk-critical
-- malformed/unknown shapes yield 'Uncovered', never speculative acceptance.
--
-- Reference: protected jstg2/validate.py _Semantics.use/enter/leave/rhs/
-- expr/case/let. Identity equality includes EVERY field, including parent
-- and ord; sorting object keys removes only JSON object ordering. Persistent
-- lexical environments implement enter/leave without leaking sibling scopes
-- and preserve an outer binding when the same identity is nested again.
--
-- Note [W160 join-point scoping]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Join points are ordinary local binders at V4.1: let-no-escape shares
-- letExpr with let, so the rec-aware scope threading (right-hand sides
-- in the inner scope exactly when rec) matches _Semantics.let for
-- recursive join groups, while update, type_reps and dead_end values
-- stay unchecked here by design (later rules own them). Unknown
-- expression and rhs kinds stay Uncovered, never admitted.
-- See Note [W160 real-STG shape audit] in SchemaValidate.
module ScopeValidate (validateScope, strictLeft) where

import Data.Char (ord)
import Data.List (sortBy, sortOn)
import Jstg.Json (JVal (..))
import Validate (Verdict (..), hasDuplicateKeys)

type Check a = Either Verdict a
type Ident = JVal
type Scope = [Ident]
data Context = Context (String, String) IdentSet IdentSet

-- Note [W166 scope/table scale]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'use' used to resolve every global reference with a linear walk over
-- ALL top-level binders ('memberDigest' over 'tops') plus a linear walk
-- over ALL externals, so a document with T top-level binders and U global
-- uses cost O(T x U) full-identity comparisons: 8000 bindings took ~3 s
-- and 16000 took ~11 s in V4.1 alone (a 32k-binding document would take
-- ~45 s), far below any input byte cap. The replacement sorts the binder
-- identities once and stores them in a balanced search tree keyed by the
-- existing structural digest ('hashJVal') refined by a total structural
-- order ('cmpIdent', whose 'EQ' coincides exactly with '(==)'), so each
-- lookup costs O(log T) comparisons and the whole resolution pass costs
-- O((T + U) log T). Membership answers are booleans, so the control flow
-- and every verdict message are identical on all inputs; only CPU time
-- changes. The local 'scope' walk stays a linear list: scope depth is
-- lexical nesting depth (never document scale). Per-object key walks
-- ('hasDupKeys', 'keys') stay linear lists: object key counts are
-- schema-bounded, never document scale.
-- 'TableValidate' applies the same balanced-tree pattern to its
-- constructor/tycon tables (its 'sorted' check additionally keeps the
-- traversal-order first-failure report); see 'See Note [W166
-- scope/table scale] in ScopeValidate' in TableValidate.
data IdentSet = Tip | Bin !Int Ident IdentSet IdentSet
-- Bin digest key left right: the digest orders first (cheap Int compare),
-- the structural order decides ties, exactly matching sort order.

-- | Total structural order refining '(==)': 'cmpIdent a b == EQ' holds
-- exactly when 'a == b', so tree lookup agrees with list membership.
cmpIdent :: Ident -> Ident -> Ordering
cmpIdent JNull JNull = EQ
cmpIdent (JBool a) (JBool b) = compare a b
cmpIdent (JNum a) (JNum b) = compare a b
cmpIdent (JStr a) (JStr b) = compare a b
cmpIdent (JArr a) (JArr b) = cmpList a b
cmpIdent (JObj a) (JObj b) = cmpPairs a b
cmpIdent a b = compare (tagRank a) (tagRank b)

tagRank :: JVal -> Int
tagRank JNull = 0
tagRank (JBool _) = 1
tagRank (JNum _) = 2
tagRank (JStr _) = 3
tagRank (JArr _) = 4
tagRank (JObj _) = 5

cmpList :: [JVal] -> [JVal] -> Ordering
cmpList [] [] = EQ
cmpList [] (_ : _) = LT
cmpList (_ : _) [] = GT
cmpList (a : as) (b : bs) = case cmpIdent a b of
  EQ -> cmpList as bs
  other -> other

cmpPairs :: [(String, JVal)] -> [(String, JVal)] -> Ordering
cmpPairs [] [] = EQ
cmpPairs [] (_ : _) = LT
cmpPairs (_ : _) [] = GT
cmpPairs ((k1, v1) : rest1) ((k2, v2) : rest2) = case compare k1 k2 of
  EQ -> case cmpIdent v1 v2 of
    EQ -> cmpPairs rest1 rest2
    other -> other
  other -> other

-- | Sort once by (digest, identity), then build a balanced tree by
-- halving. One-time O(T log T); every later lookup is O(log T).
buildIdentSet :: [Ident] -> IdentSet
buildIdentSet idents = build (sortBy cmpKey [(hashJVal ident, ident) | ident <- idents])
  where
    cmpKey (d1, i1) (d2, i2) = case compare d1 d2 of
      EQ -> cmpIdent i1 i2
      other -> other
    build [] = Tip
    build entries = case splitAt (length entries `div` 2) entries of
      (left, (digest, key) : right) -> Bin digest key (build left) (build right)
      _ -> Tip

-- | Tree lookup with the same (digest, identity) order as the build, so
-- the answer agrees with the old linear 'memberDigest' walk on every input.
memberIdentSet :: Ident -> IdentSet -> Bool
memberIdentSet ident set = go (hashJVal ident) ident set
  where
    go _ _ Tip = False
    go digest key (Bin digestNode keyNode left right) = case compare digest digestNode of
      LT -> go digest key left
      GT -> go digest key right
      EQ -> case cmpIdent key keyNode of
        LT -> go digest key left
        GT -> go digest key right
        EQ -> True

-- | Structural digest ordering the 'IdentSet' tree. Equal idents
-- always hash equal, so an Int mismatch proves absence and skips the
-- full structural compare; a match still runs the exact 'cmpIdent'
-- decider, so scope/top-level/external verdicts are bit identical with
-- or without the digest. Only CPU time changes.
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

validateScope :: JVal -> Verdict
validateScope value = either id (const Pass) $ do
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
  external <- field "#" "externals" doc >>= array "#/externals"
  extIds <- indexedM externalId "#/externals" external
  let tops = concatMap fst collected
      ctx = Context home (buildIdentSet tops) (buildIdentSet extIds)
  mapM_ (uncurry (rhs ctx [])) (concatMap snd collected)

-- Top-level visibility is document-wide, including strings and all groups,
-- independently of group rec flags, exactly as _Semantics.top_binders.
topItem :: String -> JVal -> Check ([Ident], [(String, JVal)])
topItem path value = do
  item <- object path value
  kind <- field path "kind" item >>= text (path ++ "/kind")
  case kind of
    "string" -> do
      keys path ["kind", "binder", "bytes"] [] item
      ident <- field path "binder" item >>= binder True (path ++ "/binder")
      pure ([ident], [])
    "bind" -> do
      keys path ["kind", "binds", "rec"] [] item
      _ <- field path "rec" item >>= boolean (path ++ "/rec")
      binds <- field path "binds" item >>= array (path ++ "/binds")
      ensure (not (null binds)) (path ++ ": empty bind group")
      entries <- indexedM (bindEntry True) (path ++ "/binds") binds
      pure (map fst entries, map snd entries)
    _ -> uncovered (path ++ ": unknown top-level kind " ++ kind)

bindEntry :: Bool -> String -> JVal -> Check (Ident, (String, JVal))
bindEntry top path value = do
  entry <- object path value
  keys path ["binder", "rhs"] ["tag_sig", "one_shot", "strictness", "cpr"] entry
  ident <- field path "binder" entry >>= binder top (path ++ "/binder")
  body <- field path "rhs" entry
  pure (ident, (path ++ "/rhs", body))

externalId :: String -> JVal -> Check Ident
externalId path value = do
  entry <- object path value
  ident <- field path "id" entry >>= identity (path ++ "/id")
  ensure (isGlobal ident && not (has "ord" ident)) (path ++ ": external id is not global")
  pure ident

rhs :: Context -> Scope -> String -> JVal -> Check ()
rhs ctx scope path value = do
  node <- object path value
  kind <- field path "kind" node >>= text (path ++ "/kind")
  case kind of
    "con" -> do
      keys path ["kind", "args", "ccs", "con"] ["ticks"] node
      arguments ctx scope path node
    "closure" -> do
      keys path ["kind", "args", "free", "body", "ccs", "update"] ["type_reps", "dead_end"] node
      free <- field path "free" node >>= array (path ++ "/free")
      _ <- indexedM (use ctx scope) (path ++ "/free") free
      args <- field path "args" node >>= array (path ++ "/args")
      ids <- indexedM (binder False) (path ++ "/args") args
      field path "body" node >>= expr ctx (ids ++ scope) (path ++ "/body")
    _ -> uncovered (path ++ ": unknown rhs kind " ++ kind)

expr :: Context -> Scope -> String -> JVal -> Check ()
expr ctx scope path value = do
  node <- object path value
  tag <- field path "e" node >>= text (path ++ "/e")
  case tag of
    "app" -> do
      keys path ["e", "fun", "args"] [] node
      field path "fun" node >>= use ctx scope (path ++ "/fun")
      arguments ctx scope path node
    "lit" -> do
      keys path ["e", "lit"] [] node
      _ <- field path "lit" node >>= object (path ++ "/lit")
      pure ()
    "con" -> do
      keys path ["e", "con", "args", "arg_reps"] [] node
      arguments ctx scope path node
    "op" -> do
      keys path ["e", "op", "args", "result_reps"] ["result_tycon"] node
      arguments ctx scope path node
    "tick" -> do
      keys path ["e", "tick", "body"] [] node
      field path "body" node >>= expr ctx scope (path ++ "/body")
    "case" -> do
      keys path ["e", "scrut", "binder", "alt_type", "alts"] [] node
      field path "scrut" node >>= expr ctx scope (path ++ "/scrut")
      ident <- field path "binder" node >>= binder False (path ++ "/binder")
      alts <- field path "alts" node >>= array (path ++ "/alts")
      _ <- indexedM (alternative ctx (ident : scope)) (path ++ "/alts") alts
      pure ()
    "let" -> letExpr ctx scope path node
    "let-no-escape" -> letExpr ctx scope path node
    _ -> uncovered (path ++ ": unknown expression kind " ++ tag)

alternative :: Context -> Scope -> String -> JVal -> Check ()
alternative ctx scope path value = do
  alt <- object path value
  keys path ["con", "binders", "rhs"] [] alt
  binders <- field path "binders" alt >>= array (path ++ "/binders")
  ids <- indexedM (binder False) (path ++ "/binders") binders
  field path "rhs" alt >>= expr ctx (ids ++ scope) (path ++ "/rhs")

letExpr :: Context -> Scope -> String -> [(String, JVal)] -> Check ()
letExpr ctx scope path node = do
  keys path ["e", "rec", "binds", "body"] [] node
  recursive <- field path "rec" node >>= boolean (path ++ "/rec")
  binds <- field path "binds" node >>= array (path ++ "/binds")
  ensure (not (null binds)) (path ++ ": empty let group")
  entries <- indexedM (bindEntry False) (path ++ "/binds") binds
  let inner = map fst entries ++ scope
  mapM_ (uncurry (rhs ctx (if recursive then inner else scope))) (map snd entries)
  field path "body" node >>= expr ctx inner (path ++ "/body")

arguments :: Context -> Scope -> String -> [(String, JVal)] -> Check ()
arguments ctx scope path node = do
  args <- field path "args" node >>= array (path ++ "/args")
  _ <- indexedM arg (path ++ "/args") args
  pure ()
  where
    arg here value = do
      fields <- object here value
      case fields of
        [("var", ident)] -> use ctx scope (here ++ "/var") ident
        [("lit", lit)] -> object (here ++ "/lit") lit >> pure ()
        _ -> uncovered (here ++ ": argument must have exactly var or lit")

use :: Context -> Scope -> String -> JVal -> Check ()
use (Context home topSet extSet) scope path value = do
  ident <- identity path value
  if not (isGlobal ident)
    then resolved (ident `elem` scope) "local identity is not in scope"
    else if memberIdentSet ident topSet
      then pure ()
      else if memberIdentSet ident extSet
        then do
          pair <- modulePair path (renameModule ident)
          resolved (pair /= home) "home-module external is not a top-level binder"
        else resolved False "global identity is neither a top-level binder nor listed external"
  where
    resolved True _ = pure ()
    resolved False message = Left (Fail ("V4.1: " ++ path ++ ": " ++ message ++ ": " ++ show value))

-- Keep the full closed binding identity; never reduce it to a short name.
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
  if global then modulePair path (renameModule value) >> pure () else pure ()
  pure (JObj (sortOn fst fields))

binder :: Bool -> String -> JVal -> Check Ident
binder top path value = do
  fields <- object path value
  keys path (["id", "reps"] ++ if top then ["exported"] else []) [] fields
  _ <- field path "reps" fields >>= array (path ++ "/reps")
  if top
    then do _ <- field path "exported" fields >>= boolean (path ++ "/exported"); pure ()
    else pure ()
  ident <- field path "id" fields >>= identity (path ++ "/id")
  ensure (isGlobal ident == top) (path ++ ": wrong local/global binder shape")
  pure ident

renameModule :: JVal -> JVal
renameModule (JObj fields) = JObj [(if k == "module" then "name" else k, v)
                                | (k, v) <- fields, k `elem` ["unit", "module"]]
renameModule value = value

modulePair :: String -> JVal -> Check (String, String)
modulePair path value = do
  fields <- object path value
  keys path ["unit", "name"] [] fields
  unit <- field path "unit" fields >>= text path
  name <- field path "name" fields >>= text path
  ensure (not (null unit) && not (null name)) (path ++ ": empty module identity")
  pure (unit, name)

isGlobal :: Ident -> Bool
isGlobal = has "unit"

has :: String -> JVal -> Bool
has key (JObj fields) = key `elem` map fst fields
has _ _ = False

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

ensure :: Bool -> String -> Check ()
ensure True _ = pure ()
ensure False message = uncovered message

uncovered :: String -> Check a
uncovered = Left . Uncovered . ("V4.1 prerequisite/coverage: " ++)
