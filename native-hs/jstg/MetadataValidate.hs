-- SPDX-License-Identifier: Apache-2.0
-- | ONLY dead_end DECLARATION metadata (part of V6.4), plus V6.6.
--
-- PRECONDITION: full schema/header validation. This is NOT the case or
-- empty-alternative V6.4 checker, V9 table coverage, or full admission.
-- Walk-critical malformed/unsupported prerequisites yield Uncovered.
-- A Pass must be composed with all remaining validation families.
--
-- Protected reference: jstg2/validate.py _Semantics.rhs (dead_end block),
-- externals (dead_end block), op_result_tycon, and its recursive walk.
-- Closure declarations require 2.2, top level, reentrant, nonempty formals;
-- external declarations require 2.2 and lf function. This checks declared
-- facts, never whether execution actually diverges. V6.6's closed op list
-- contains exactly primop tagToEnum#, on ALL supported document versions.
-- Every found constructor must have rep_arity 0 AND explicit field_reps [].
-- Missing types/constructors are V9 obligations and do not become V6.6
-- failures. First matching table entries win, as in Python setdefault.
-- Full flat identity equality includes every field, ignoring object order.
-- Literal tag ranges, feature flags, tables and other semantics are separate.
-- Only base plus existing read-only Jstg.Json/Validate.Verdict dependencies.
module MetadataValidate (validateMetadata) where

import Data.Char (ord)
import Data.List (sortOn)
import Jstg.Json (JVal (..))
import Validate (Verdict (..), hasDuplicateKeys)

type Check a = Either Verdict a
type Key = JVal
data Context = Context String [(Key, [Key])] [(Key, (Integer, Maybe [JVal]))]

validateMetadata :: JVal -> Verdict
validateMetadata value = either id (const Pass) $ do
  doc <- object "#" value
  keys "#" ["bindings", "constructors", "externals", "format", "interface",
             "module", "opt", "opt_flags", "producer", "profile", "requires",
             "tycons", "version"] [] doc
  format <- field "#" "format" doc >>= text "#/format"
  version <- field "#" "version" doc >>= text "#/version"
  ensure (format == "jstg" && version `elem` ["2.0-draft", "2.1-draft", "2.2-draft", "2.3-draft"])
    "#: schema/header prerequisite not met"
  types <- field "#" "tycons" doc >>= array "#/tycons" >>= indexedM tycon "#/tycons"
  cons <- field "#" "constructors" doc >>= array "#/constructors" >>= indexedM constructor "#/constructors"
  let ctx = Context version types cons
  field "#" "bindings" doc >>= array "#/bindings" >>= indexed_ (topItem ctx) "#/bindings"
  field "#" "externals" doc >>= array "#/externals" >>= indexed_ (external version) "#/externals"

tycon :: String -> JVal -> Check (Key, [Key])
tycon path value = do
  row <- object path value
  keys path ["id", "constructors"] [] row
  key <- field path "id" row >>= identity "tycon" "t" (path ++ "/id")
  entries <- field path "constructors" row >>= array path >>= indexedM listing (path ++ "/constructors")
  pure (key, entries)
  where
    listing here valueEntry = do
      row <- object here valueEntry
      keys here ["id", "tag"] [] row
      _ <- field here "tag" row >>= natural here 1
      field here "id" row >>= identity "constructor" "d" (here ++ "/id")

constructor :: String -> JVal -> Check (Key, (Integer, Maybe [JVal]))
constructor path value = do
  row <- object path value
  keys path ["id", "rep_arity", "tag", "tycon"] ["field_reps", "unboxed"] row
  ensure (("field_reps" `elem` map fst row) /= ("unboxed" `elem` map fst row))
    (path ++ ": exactly one of field_reps/unboxed required")
  reps <- case lookup "field_reps" row of
    Just valueReps -> do
      values <- array path valueReps
      _ <- mapM (text path) values
      pure (Just values)
    Nothing -> do
      kind <- field path "unboxed" row >>= text path
      ensure (kind `elem` ["tuple", "sum"]) (path ++ ": unknown unboxed kind")
      pure Nothing
  arity <- field path "rep_arity" row >>= natural path 0
  _ <- field path "tag" row >>= natural path 1
  _ <- field path "tycon" row >>= identity "tycon" "t" (path ++ "/tycon")
  key <- field path "id" row >>= identity "constructor" "d" (path ++ "/id")
  pure (key, (arity, reps))

topItem :: Context -> String -> JVal -> Check ()
topItem ctx path value = do
  row <- object path value
  kind <- field path "kind" row >>= text path
  case kind of
    "string" -> keys path ["kind", "binder", "bytes"] [] row
    "bind" -> do
      keys path ["kind", "rec", "binds"] [] row
      field path "binds" row >>= array path >>= indexed_ (binding ctx True) (path ++ "/binds")
    _ -> uncovered (path ++ ": unknown top-level kind")

binding :: Context -> Bool -> String -> JVal -> Check ()
binding ctx top path value = do
  row <- object path value
  keys path ["binder", "rhs"] ["tag_sig", "one_shot", "strictness", "cpr"] row
  field path "rhs" row >>= rhs ctx top (path ++ "/rhs")

rhs :: Context -> Bool -> String -> JVal -> Check ()
rhs ctx@(Context version _ _) top path value = do
  row <- object path value
  kind <- field path "kind" row >>= text path
  case kind of
    "con" -> do
      keys path ["kind", "args", "ccs", "con"] ["ticks"] row
      field path "args" row >>= array (path ++ "/args") >> pure ()
    "closure" -> do
      keys path ["kind", "args", "free", "body", "ccs", "update"] ["type_reps", "dead_end"] row
      args <- field path "args" row >>= array (path ++ "/args")
      update <- field path "update" row >>= text path
      ensure (update `elem` ["reentrant", "updatable", "single-entry", "jumped-to"])
        (path ++ ": unknown closure update kind")
      marked <- declaration path row
      if marked
        then do
          versionGate version path
          violation "V6.4" (top && update == "reentrant" && not (null args)) (path ++ "/dead_end")
            "declaration requires top-level reentrant closure with nonempty formals"
        else pure ()
      field path "body" row >>= expr ctx (path ++ "/body")
    _ -> uncovered (path ++ ": unknown RHS kind")

external :: String -> String -> JVal -> Check ()
external version path value = do
  row <- object path value
  keys path ["arity", "details", "id", "lf"] ["reps", "dead_end"] row
  lf <- field path "lf" row >>= text path
  ensure (lf `elem` ["function", "thunk", "constructor", "unknown", "unlifted", "let-no-escape", "absent"])
    (path ++ ": unknown external LF kind")
  marked <- declaration path row
  if marked
    then do
      versionGate version path
      violation "V6.4" (lf == "function") (path ++ "/dead_end") "external declaration requires lf function"
    else pure ()

declaration :: String -> [(String, JVal)] -> Check Bool
declaration path row = case lookup "dead_end" row of
  Nothing -> pure False
  Just (JBool True) -> pure True
  _ -> uncovered (path ++ ": dead_end must be true under schema prerequisite")

versionGate :: String -> String -> Check ()
versionGate version path = violation "V6.4" (version == "2.2-draft" || version == "2.3-draft") (path ++ "/dead_end")
  "dead_end declaration requires version 2.2-draft or 2.3-draft"

expr :: Context -> String -> JVal -> Check ()
expr ctx path value = do
  row <- object path value
  tag <- field path "e" row >>= text path
  case tag of
    "app" -> keys path ["e", "fun", "args"] [] row
    "lit" -> keys path ["e", "lit"] [] row
    "con" -> keys path ["e", "con", "args", "arg_reps"] [] row
    "op" -> opMetadata ctx path row
    "tick" -> do
      keys path ["e", "tick", "body"] [] row
      field path "body" row >>= expr ctx (path ++ "/body")
    "case" -> do
      -- Descend only. No case/empty-alternative semantic verdict here.
      keys path ["e", "scrut", "binder", "alt_type", "alts"] [] row
      field path "scrut" row >>= expr ctx (path ++ "/scrut")
      field path "alts" row >>= array path >>= indexed_ alternative (path ++ "/alts")
    "let" -> letExpr row
    "let-no-escape" -> letExpr row
    _ -> uncovered (path ++ ": unknown expression kind")
  where
    alternative here valueAlt = do
      alt <- object here valueAlt
      keys here ["con", "binders", "rhs"] [] alt
      field here "rhs" alt >>= expr ctx (here ++ "/rhs")
    letExpr row = do
      keys path ["e", "rec", "binds", "body"] [] row
      field path "binds" row >>= array path >>= indexed_ (binding ctx False) (path ++ "/binds")
      field path "body" row >>= expr ctx (path ++ "/body")

opMetadata :: Context -> String -> [(String, JVal)] -> Check ()
opMetadata (Context _ types cons) path row = do
  keys path ["e", "op", "args", "result_reps"] ["result_tycon"] row
  op <- field path "op" row >>= object (path ++ "/op")
  kind <- field path "k" op >>= text path
  tagToEnum <- case kind of
    "primop" -> do
      keys path ["k", "name"] [] op
      name <- field path "name" op >>= text path
      pure (name == "tagToEnum#")
    "primcall" -> keys path ["k", "label", "unit"] [] op >> pure False
    "foreign" -> do
      target <- field path "target" op >>= text path
      case target of
        "dynamic" -> keys path ["k", "conv", "safety", "target"] [] op >> pure False
        "static" -> keys path ["k", "conv", "safety", "target", "label", "is_function"] [] op >> pure False
        _ -> uncovered (path ++ ": unknown foreign target")
    _ -> uncovered (path ++ ": unknown op kind")
  args <- field path "args" row >>= array (path ++ "/args")
  reps <- field path "result_reps" row >>= array (path ++ "/result_reps")
  _ <- mapM (text path) reps
  case lookup "result_tycon" row of
    Nothing -> violation "V6.6" (not tagToEnum) path "tagToEnum# requires result_tycon"
    Just ident -> do
      key <- identity "tycon" "t" (path ++ "/result_tycon") ident
      violation "V6.6" tagToEnum (path ++ "/result_tycon") "result_tycon is exclusive to primop tagToEnum#"
      violation "V6.6" (length args == 1) (path ++ "/args") "tagToEnum# requires exactly one argument"
      violation "V6.6" (reps == [JStr "lifted"]) (path ++ "/result_reps") "tagToEnum# requires result_reps [lifted]"
      case lookup key types of
        Nothing -> pure () -- Missing type is exclusively V9.2.
        Just listed -> do
          violation "V6.6" (not (null listed)) (path ++ "/result_tycon") "enumeration must list at least one constructor"
          mapM_ checkFound listed
  where
    checkFound key = case lookup key cons of
      Nothing -> pure () -- Missing constructor is exclusively V9.1.
      Just (arity, reps) -> violation "V6.6" (arity == 0 && reps == Just []) (path ++ "/result_tycon")
        "enumeration constructor requires rep_arity 0 and explicit field_reps []"

identity :: String -> String -> String -> JVal -> Check Key
identity entity ns path value = do
  row <- object path value
  keys path ["entity", "module", "name", "ns", "unit"] [] row
  values <- mapM (\key -> field path key row >>= text path) ["entity", "module", "name", "ns", "unit"]
  ensure (all (not . null) values && lookup "entity" row == Just (JStr entity)
    && lookup "ns" row == Just (JStr ns)) (path ++ ": malformed identity")
  pure (JObj (sortOn fst row))

natural :: String -> Integer -> JVal -> Check Integer
natural path minimumValue (JNum raw) = do
  ensure (raw == "0" || case raw of
    first : rest -> first `elem` ['1' .. '9'] && all (`elem` ['0' .. '9']) rest
    [] -> False) (path ++ ": malformed natural")
  ensure (length raw <= 10) (path ++ ": natural out of range")
  let n = strictDec 0 raw
  ensure (n >= minimumValue && n <= 2147483647) (path ++ ": natural out of range")
  pure n
natural path _ _ = uncovered (path ++ ": expected natural")

-- | Total strict decimal value (replaces 'foldl' digit accumulation).
-- Explicit '[]' / '(:)' recursion with identical values on every input.
strictDec :: Integer -> String -> Integer
strictDec acc [] = acc
strictDec acc (c : cs) =
  let acc' = acc * 10 + toInteger (ord c - ord '0')
  in acc' `seq` strictDec acc' cs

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

indexed_ :: (String -> JVal -> Check ()) -> String -> [JVal] -> Check ()
indexed_ action path values = indexedM action path values >> pure ()

violation :: String -> Bool -> String -> String -> Check ()
violation _ True _ _ = pure ()
violation rule False path message = Left (Fail (rule ++ ": " ++ path ++ ": " ++ message))

ensure :: Bool -> String -> Check ()
ensure True _ = pure ()
ensure False message = uncovered message

uncovered :: String -> Check a
uncovered = Left . Uncovered . ("Metadata prerequisite/coverage: " ++)
