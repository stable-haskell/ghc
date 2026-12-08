-- SPDX-License-Identifier: Apache-2.0
-- | V2.5 only: exact feature declarations, not full document validation.
--
-- PRECONDITION: the caller has validated the complete schema and header.
-- A Pass means only V2.5. Walk-critical malformed/unknown syntax yields
-- Uncovered; only a known declaration/construct mismatch yields Fail.
--
-- Port of protected jstg2/validate.py _Semantics.exact_features and every
-- feature()/rep()/reps() call in run, lit, ccs, rhs, expr, case, let,
-- tables and externals. Do not replace this grammar walk by a JSON search:
-- names, bytes, details=foreign, and primop names do not imply features.
-- The explicit work list preserves the reference's first-use order without
-- making expression nesting recursive in this module. There are at most
-- seven accumulated first-use entries, with no guest/global state.
module FeatureValidate (validateFeatures) where

import Data.List (intercalate, isPrefixOf, sort, sortOn)
import Jstg.Json (JVal (..))
import Validate (Verdict (..))

type Check a = Either Verdict a
type Fields = [(String, JVal)]
type Hit = (String, String)
data Kind = Item | Bind | Binder | Rhs | Expr | Arg | Lit | Reps | Rep
          | AltType | Alt | Constructor | External

type Task = (Kind, String, JVal)

features :: [String]
features = ["bignat", "ffi", "prim-call", "profiling", "rubbish", "ticks", "vec"]

validateFeatures :: JVal -> Verdict
validateFeatures value = either id id $ do
  doc <- node "#" ["bindings", "constructors", "externals", "format", "interface",
                    "module", "opt", "opt_flags", "producer", "profile", "requires",
                    "tycons", "version"] [] value
  format <- stringField "#" "format" doc
  version <- stringField "#" "version" doc
  ensure (format == "jstg" && version `elem` ["2.0-draft", "2.1-draft", "2.2-draft", "2.3-draft"])
    "#: schema/header prerequisite not met"
  declared <- field "#" "requires" doc >>= array "#/requires" >>= mapM (string "#/requires")
  ensure (all (`elem` features) declared && sortedUnique declared)
    "#/requires: schema/header prerequisite not met (known, sorted, unique names)"
  items <- children Item "#" "bindings" doc
  cons <- children Constructor "#" "constructors" doc
  exts <- children External "#" "externals" doc
  _ <- field "#" "tycons" doc >>= array "#/tycons"
  found <- walk [] (items ++ cons ++ exts)
  let missing = [path ++ ": construct needs feature " ++ show name |
                  (name, path) <- sortOn fst found, name `notElem` declared]
      extra = ["#/requires/" ++ show i ++ ": feature " ++ show name ++ " has no construct" |
                (i, name) <- zip [0 :: Int ..] declared, name `notElem` map fst found]
  pure $ if null (missing ++ extra) then Pass
         else Fail ("V2.5: " ++ intercalate "; " (missing ++ extra))

walk :: [Hit] -> [Task] -> Check [Hit]
walk found [] = Right found
walk found (task : rest) = do
  (hits, more) <- inspect task
  let seen = addHits found hits
  seen `seq` walk seen (more ++ rest)
  where
    first seen hit@(name, _)
      | name `elem` map fst seen = seen
      | otherwise = seen ++ [hit]
    -- | Total strict left fold over first-use hits (replaces 'foldl first').
    -- Explicit '[]' / '(:)' recursion with identical dedup values.
    addHits :: [Hit] -> [Hit] -> [Hit]
    addHits seen [] = seen
    addHits seen (hit : moreHits) =
      let seen' = first seen hit
      in seen' `seq` addHits seen' moreHits

inspect :: Task -> Check ([Hit], [Task])
inspect (Item, path, value) = do
  obj <- object path value
  tag <- stringField path "kind" obj
  case tag of
    "string" -> do
      keys path ["kind", "binder", "bytes"] [] obj
      b <- child Binder path "binder" obj
      pure ([], [b])
    "bind" -> do
      keys path ["kind", "rec", "binds"] [] obj
      booleanField path "rec" obj
      bs <- children Bind path "binds" obj
      ensure (not (null bs)) (path ++ ": empty bindings group")
      pure ([], bs)
    _ -> uncovered (path ++ ": unknown item kind " ++ tag)
inspect (Bind, path, value) = do
  obj <- node path ["binder", "rhs"] ["tag_sig", "one_shot", "strictness", "cpr"] value
  b <- child Binder path "binder" obj
  r <- child Rhs path "rhs" obj
  pure ([], [b, r])
inspect (Binder, path, value) = do
  obj <- node path ["id", "reps"] ["exported"] value
  r <- child Reps path "reps" obj
  pure ([], [r])
inspect (Rhs, path, value) = do
  obj <- object path value
  tag <- stringField path "kind" obj
  ccs <- stringField path "ccs" obj
  ensure (ccs `elem` ["current", "dont-care", "caf", "singleton"]) (path ++ "/ccs: unknown ccs")
  let prof = [("profiling", path ++ "/ccs") | ccs == "singleton"]
  case tag of
    "con" -> do
      keys path ["kind", "args", "ccs", "con"] ["ticks"] obj
      tick <- case lookup "ticks" obj of
        Nothing -> pure []
        Just val -> do
          ts <- array (path ++ "/ticks") val >>= mapM (string (path ++ "/ticks"))
          ensure (not (null ts) && all (`elem` tickKinds) ts) (path ++ "/ticks: invalid tick kinds")
          pure [("ticks", path ++ "/ticks")]
      args <- children Arg path "args" obj
      pure (prof ++ tick, args)
    "closure" -> do
      keys path ["kind", "ccs", "update", "free", "args", "body"] ["type_reps", "dead_end"] obj
      update <- stringField path "update" obj
      ensure (update `elem` ["reentrant", "updatable", "single-entry", "jumped-to"])
        (path ++ "/update: unknown update")
      _ <- field path "free" obj >>= array (path ++ "/free")
      let types = optional Reps path "type_reps" obj
      args <- children Binder path "args" obj
      body <- child Expr path "body" obj
      pure (prof, types ++ args ++ [body])
    _ -> uncovered (path ++ ": unknown rhs kind " ++ tag)
inspect (Expr, path, value) = do
  obj <- object path value
  tag <- stringField path "e" obj
  case tag of
    "app" -> do
      keys path ["e", "fun", "args"] [] obj
      args <- children Arg path "args" obj
      pure ([], args)
    "lit" -> do
      keys path ["e", "lit"] [] obj
      l <- child Lit path "lit" obj
      pure ([], [l])
    "con" -> do
      keys path ["e", "con", "args", "arg_reps"] [] obj
      args <- children Arg path "args" obj
      reps <- children Reps path "arg_reps" obj
      pure ([], args ++ reps)
    "op" -> do
      keys path ["e", "op", "args", "result_reps"] ["result_tycon"] obj
      op <- field path "op" obj >>= object (path ++ "/op")
      hit <- operation (path ++ "/op") op
      args <- children Arg path "args" obj
      reps <- child Reps path "result_reps" obj
      pure (hit, args ++ [reps])
    "case" -> do
      keys path ["e", "scrut", "binder", "alt_type", "alts"] [] obj
      scrut <- child Expr path "scrut" obj
      b <- child Binder path "binder" obj
      a <- child AltType path "alt_type" obj
      alts <- children Alt path "alts" obj
      pure ([], [scrut, b, a] ++ alts)
    "let" -> letTasks path obj
    "let-no-escape" -> letTasks path obj
    "tick" -> do
      keys path ["e", "tick", "body"] [] obj
      tick <- stringField path "tick" obj
      ensure (tick `elem` tickKinds) (path ++ "/tick: unknown tick kind")
      body <- child Expr path "body" obj
      pure ([("ticks", path)], [body])
    _ -> uncovered (path ++ ": unknown expression kind " ++ tag)
inspect (Arg, path, value) = do
  obj <- object path value
  case obj of
    [("var", ident)] -> object (path ++ "/var") ident >> pure ([], [])
    [("lit", val)] -> pure ([], [(Lit, path ++ "/lit", val)])
    _ -> uncovered (path ++ ": argument must have exactly var or lit")
inspect (Lit, path, value) = do
  obj <- object path value
  tag <- stringField path "l" obj
  case tag of
    "number" -> do
      keys path ["l", "type", "value"] [] obj
      ty <- stringField path "type" obj
      _ <- stringField path "value" obj
      ensure (ty `elem` ["int", "int8", "int16", "int32", "int64", "word", "word8", "word16", "word32", "word64", "bignat"])
        (path ++ "/type: unknown number type")
      pure ([("bignat", path) | ty == "bignat"], [])
    "rubbish" -> do
      keys path ["l", "reps"] [] obj
      r <- child Reps path "reps" obj
      pure ([("rubbish", path)], [r])
    "label" -> do
      keys path ["l", "name", "what"] [] obj
      _ <- stringField path "name" obj
      what <- stringField path "what" obj
      ensure (what `elem` ["function", "data"]) (path ++ "/what: unknown label kind")
      pure ([("ffi", path)], [])
    "null-addr" -> plainLiteral path ["l"] [] obj
    "char" -> plainLiteral path ["l", "value"] ["value"] obj
    "string" -> plainLiteral path ["l", "bytes"] ["bytes"] obj
    "float" -> plainLiteral path ["l", "bits"] ["bits"] obj
    "double" -> plainLiteral path ["l", "bits"] ["bits"] obj
    _ -> uncovered (path ++ ": unknown literal kind " ++ tag)
inspect (Reps, path, value) = do
  rs <- array path value
  pure ([], indexed Rep path rs)
inspect (Rep, path, value) = do
  r <- string path value
  ensure (validRep r) (path ++ ": unknown representation " ++ r)
  pure ([("vec", path) | "vec:" `isPrefixOf` r], [])
inspect (AltType, path, value) = do
  obj <- object path value
  tag <- stringField path "t" obj
  case tag of
    "poly" -> keys path ["t"] [] obj >> pure ([], [])
    "multi" -> keys path ["t", "arity"] [] obj >> pure ([], [])
    "alg" -> keys path ["t", "tycon"] [] obj >> pure ([], [])
    "prim" -> do
      keys path ["t", "rep"] [] obj
      r <- child Rep path "rep" obj
      pure ([], [r])
    _ -> uncovered (path ++ ": unknown alternative type " ++ tag)
inspect (Alt, path, value) = do
  obj <- node path ["con", "binders", "rhs"] [] value
  con <- field path "con" obj >>= object (path ++ "/con")
  tag <- stringField (path ++ "/con") "c" con
  lits <- case tag of
    "default" -> keys (path ++ "/con") ["c"] [] con >> pure []
    "data" -> keys (path ++ "/con") ["c", "con"] [] con >> pure []
    "lit" -> do
      keys (path ++ "/con") ["c", "lit"] [] con
      l <- child Lit (path ++ "/con") "lit" con
      pure [l]
    _ -> uncovered (path ++ "/con: unknown alternative constructor " ++ tag)
  bs <- children Binder path "binders" obj
  body <- child Expr path "rhs" obj
  pure ([], lits ++ bs ++ [body])
inspect (Constructor, path, value) = do
  obj <- node path ["id", "rep_arity", "tag", "tycon"] ["field_reps", "unboxed"] value
  case (lookup "field_reps" obj, lookup "unboxed" obj) of
    (Just val, Nothing) -> pure ([], [(Reps, path ++ "/field_reps", val)])
    (Nothing, Just (JStr k)) | k `elem` ["tuple", "sum"] -> pure ([], [])
    _ -> uncovered (path ++ ": constructor needs exactly field_reps or unboxed")
inspect (External, path, value) = do
  obj <- node path ["id", "arity", "details", "lf"] ["reps", "dead_end"] value
  pure ([], optional Reps path "reps" obj)

-- let() visits ALL binder reps before ANY rhs, including recursive groups.
letTasks :: String -> Fields -> Check ([Hit], [Task])
letTasks path obj = do
  keys path ["e", "rec", "binds", "body"] [] obj
  booleanField path "rec" obj
  binds <- field path "binds" obj >>= array (path ++ "/binds")
  ensure (not (null binds)) (path ++ ": empty let bindings")
  entries <- mapM entry (zip [0 :: Int ..] binds)
  body <- child Expr path "body" obj
  pure ([], map fst entries ++ map snd entries ++ [body])
  where
    entry (i, val) = do
      let here = path ++ "/binds/" ++ show i
      bind <- node here ["binder", "rhs"] ["tag_sig", "one_shot", "strictness", "cpr"] val
      b <- child Binder here "binder" bind
      r <- child Rhs here "rhs" bind
      pure (b, r)

-- Operation tags, not foreign-looking names, determine the feature.
operation :: String -> Fields -> Check [Hit]
operation path obj = do
  kind <- stringField path "k" obj
  case kind of
    "primop" -> do
      keys path ["k", "name"] [] obj
      name <- stringField path "name" obj
      ensure (not (null name)) (path ++ "/name: empty primop name")
      pure []
    "primcall" -> do
      keys path ["k", "label", "unit"] [] obj
      _ <- stringField path "label" obj
      _ <- stringField path "unit" obj
      pure [("prim-call", path)]
    "foreign" -> do
      target <- stringField path "target" obj
      case target of
        "dynamic" -> keys path ["k", "conv", "safety", "target"] [] obj
        "static" -> do
          keys path ["k", "conv", "safety", "target", "label", "is_function"] [] obj
          _ <- stringField path "label" obj
          booleanField path "is_function" obj
        _ -> uncovered (path ++ "/target: unknown foreign target")
      conv <- stringField path "conv" obj
      safety <- stringField path "safety" obj
      ensure (conv `elem` ["ccall", "capi", "stdcall", "prim", "javascript"])
        (path ++ "/conv: unknown convention")
      ensure (safety `elem` ["safe", "interruptible", "unsafe"])
        (path ++ "/safety: unknown safety")
      pure [("ffi", path)]
    _ -> uncovered (path ++ ": unknown operation kind " ++ kind)

plainLiteral :: String -> [String] -> [String] -> Fields -> Check ([Hit], [Task])
plainLiteral path required texts obj = do
  keys path required [] obj
  mapM_ (\key -> stringField path key obj >> pure ()) texts
  pure ([], [])

tickKinds :: [String]
tickKinds = ["prof", "hpc", "breakpoint", "source"]

validRep :: String -> Bool
validRep rep
  | rep `elem` ["lifted", "unlifted", "boxed", "int", "int8", "int16", "int32", "int64",
                "word", "word8", "word16", "word32", "word64", "addr", "float", "double"] = True
  | "vec:" `isPrefixOf` rep = case break (== ':') (drop 4 rep) of
      (n, ':' : ty) -> natural n && ty `elem` ["int8", "int16", "int32", "int64", "word8", "word16", "word32", "word64", "float", "double"]
      _ -> False
  | otherwise = False
  where
    natural "0" = True
    natural (c : cs) = c `elem` ['1' .. '9'] && all (`elem` ['0' .. '9']) cs
    natural [] = False

uncovered :: String -> Check a
uncovered = Left . Uncovered

ensure :: Bool -> String -> Check ()
ensure True _ = Right ()
ensure False message = uncovered message

-- Note [B3 JSTG Frontend Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The old shape deduplicated every object key list with 'nub'
-- (quadratic 'elem' scan per key, on every document node) and checked
-- the @requires@ table with 'sort (nub declared)'.  Both are now one
-- sort (O(N log N)) plus one linear adjacent pass ('hasDuplicateKeys',
-- 'sortedUnique'); the per-node 'keys' probe binds the name list once
-- instead of rebuilding it per conjunct.  Verdicts are unchanged.
-- See Note [B3 JSTG Frontend Perf] in 'NativeUnlit' for the
-- slice-wide linearization contract.
--
-- | Strictly ascending (sorted and duplicate-free), via one sort and
-- one adjacent pass.  See Note [B3 JSTG Frontend Perf].
sortedUnique :: Ord a => [a] -> Bool
sortedUnique items = items == sorted && adjacentDistinct sorted
  where
    sorted = sort items
    adjacentDistinct xs = all adjacentLess (zip xs (drop 1 xs))
    adjacentLess (a, b) = a < b

-- | Duplicate-key probe: sort once (O(N log N)) and report adjacent
-- equality in one linear pass.  See Note [B3 JSTG Frontend Perf].
hasDuplicateKeys :: [String] -> Bool
hasDuplicateKeys names = any adjacentEqual (zip sorted (drop 1 sorted))
  where
    sorted = sort names
    adjacentEqual (a, b) = a == b

object :: String -> JVal -> Check Fields
object path (JObj obj) = do
  ensure (not (hasDuplicateKeys (map fst obj))) (path ++ ": duplicate object keys")
  pure obj
object path _ = uncovered (path ++ ": expected object")

keys :: String -> [String] -> [String] -> Fields -> Check ()
keys path required optionalKeys obj =
  let names = map fst obj
  in ensure (all (`elem` names) required && all (`elem` (required ++ optionalKeys)) names)
    (path ++ ": missing or unknown keys")

node :: String -> [String] -> [String] -> JVal -> Check Fields
node path required optionalKeys value = do
  obj <- object path value
  keys path required optionalKeys obj
  pure obj

field :: String -> String -> Fields -> Check JVal
field path key obj = maybe (uncovered (path ++ "/" ++ key ++ ": missing field")) Right (lookup key obj)

string :: String -> JVal -> Check String
string _ (JStr s) = Right s
string path _ = uncovered (path ++ ": expected string")

stringField :: String -> String -> Fields -> Check String
stringField path key obj = field path key obj >>= string (path ++ "/" ++ key)

booleanField :: String -> String -> Fields -> Check ()
booleanField path key obj = do
  value <- field path key obj
  case value of
    JBool _ -> pure ()
    _ -> uncovered (path ++ "/" ++ key ++ ": expected boolean")

array :: String -> JVal -> Check [JVal]
array _ (JArr xs) = Right xs
array path _ = uncovered (path ++ ": expected array")

indexed :: Kind -> String -> [JVal] -> [Task]
indexed kind path xs = [(kind, path ++ "/" ++ show i, val) | (i, val) <- zip [0 :: Int ..] xs]

children :: Kind -> String -> String -> Fields -> Check [Task]
children kind path key obj = do
  xs <- field path key obj >>= array (path ++ "/" ++ key)
  pure (indexed kind (path ++ "/" ++ key) xs)

child :: Kind -> String -> String -> Fields -> Check Task
child kind path key obj = do
  value <- field path key obj
  pure (kind, path ++ "/" ++ key, value)

optional :: Kind -> String -> String -> Fields -> [Task]
optional kind path key obj = maybe [] (\value -> [(kind, path ++ "/" ++ key, value)]) (lookup key obj)
