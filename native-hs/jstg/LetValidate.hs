-- SPDX-License-Identifier: Apache-2.0
-- | Bounded let\/let-no-escape slice over 'JVal' (second checker, never the oracle).
--
-- Covers the schema-derived let envelope, its binders, and the shallow
-- right-hand-side containers as pure function @JVal -> Verdict@, reusing
-- the 'Validate.Verdict' constructors (this slice owns no verdict fork:
-- @Validate@ is imported read-only and never edited). This slice takes
-- no dependency on 'ExprValidate' or 'CaseValidate' internals: every
-- helper it needs (closed-object discipline, local bindings, the rep
-- vocabulary, constructor identities) is replicated locally, importing
-- only the stable 'Jstg.Json.JVal' and 'Validate.Verdict' seam.
--
-- Implemented rules, each citing @schemas/jstg-v2.schema.json@ (frozen,
-- read-only):
--
-- * R-LET (schema @$defs\/letExpr@): the closed @binds@\/@body@\/@e@\/
--   @rec@ envelope; @e@ is @let@ or @let-no-escape@, @rec@ is a
--   boolean, @binds@ carries @minItems: 1@ closed @binder@\/@rhs@
--   pairs, and @body@ is an object (the body expression's inner shape
--   belongs to the expression slice, so only its container is admitted
--   here, mirroring the oracle's shallow closure legs).
-- * R-LET-BINDER (schema @$defs\/binder@, @$defs\/localBinding@,
--   @$defs\/parentRule@): every bound @binder@ is a closed @id@\/@reps@
--   pair whose @id@ is a local binding (@parent@ required exactly when
--   @ns@ is @f@); @reps@ members follow the R-REPS vocabulary
--   including the @vec:N:T@ family. A non-local @id@ is a 'Fail',
--   never Uncovered.
-- * R-LET-RHS (schema @$defs\/closure@, @$defs\/conRhs@, shallow
--   container legs mirroring R-CLOSURE\/R-CONRHS): a @closure@ is a
--   closed envelope with required @args@\/@body@\/@ccs@\/@free@\/
--   @kind@\/@update@ (optional @type_reps@, optional @dead_end@ const
--   true), the @update@ and @ccs@ enums, array @args@\/@free@ and
--   object @body@ containers; a @con@ right-hand side is a closed
--   envelope with required @args@\/@ccs@\/@con@\/@kind@ (optional
--   @ticks@ with @minItems: 1@ over the tick-kind enum), array @args@
--   and object @con@ containers. Nested @arg@\/identity leaves,
--   closure\/con bodies, and the inner expression shapes belong to
--   later rules, so only their container shapes are admitted here.
--
-- Anything outside this slice (a missing or unknown @e@
-- discriminator, or any non-let @e@ such as @app@\/@case@\/@op@) yields
-- 'Uncovered', never a pass. Wrong shapes of in-slice forms yield
-- 'Fail', never a pass. The @rhs@ union is closed (@closure@, @con@),
-- so an unknown @rhs@ kind is a 'Fail', never Uncovered.
module LetValidate
  ( validateLet
  , strictLeft
  ) where

import Data.List (sortOn)
import Jstg.Json (JVal (..))
import Validate (Verdict (..))

-- | Closed-object key discipline (schema @additionalProperties: false@
-- plus @required@): every required key present, no other key admitted.
closedKeys :: [String] -> [String] -> [(String, JVal)] -> Either String ()
closedKeys required optional kvs = do
  mapM_ (requireKey kvs) required
  case filter (`notElem` (required ++ optional)) (map fst kvs) of
    (k : _) -> Left ("unexpected key: " ++ k)
    [] -> Right ()

requireKey :: [(String, JVal)] -> String -> Either String ()
requireKey kvs k
  | k `elem` map fst kvs = Right ()
  | otherwise = Left ("missing key: " ++ k)

getKey :: String -> [(String, JVal)] -> Either String JVal
getKey k kvs =
  case lookup k kvs of
    Just v -> Right v
    Nothing -> Left ("missing key: " ++ k)

-- | Schema @$defs\/name@ (@minLength: 1@).
checkName :: JVal -> Either String ()
checkName (JStr s) | not (null s) = Right ()
checkName _ = Left "expected a non-empty string"

-- | Schema @$defs\/nat@ (@integer@, 0..2147483647) over raw JSON
-- number text: canonical digits only, so @1.0@\/@1e2@\/@-0@ fail.
checkNat :: JVal -> Either String ()
checkNat (JNum raw) | isNatText raw && length raw <= 10 && natValue raw <= 2147483647 = Right ()
checkNat _ = Left "expected a nat (integer 0..2147483647)"

isNatText :: String -> Bool
isNatText "0" = True
isNatText (c : cs) = c >= '1' && c <= '9' && all (`elem` "0123456789") cs
isNatText _ = False

natValue :: String -> Integer
natValue = strictLeft (\acc c -> acc * 10 + toInteger (fromEnum c - fromEnum '0')) 0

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

-- | Schema @$defs\/ns@.
checkNs :: JVal -> Either String ()
checkNs (JStr n) | n `elem` ["v", "d", "t", "tv", "f"] = Right ()
checkNs _ = Left "expected an ns member (v/d/t/tv/f)"

-- | R-LET-BINDER parent half (schema @$defs\/parentRule@): @parent@ is
-- required exactly when @ns@ is @f@.
checkParentRule :: [(String, JVal)] -> Either String ()
checkParentRule kvs =
  case lookup "ns" kvs of
    Just (JStr "f") ->
      case lookup "parent" kvs of
        Just (JStr _) -> Right ()
        Just _ -> Left "parent is not a string"
        Nothing -> Left "ns f requires parent"
    _ ->
      case lookup "parent" kvs of
        Just _ -> Left "parent requires ns f"
        Nothing -> Right ()

-- | Schema @$defs\/localBinding@ (closed; @parent@ optional).
checkLocalBinding :: [(String, JVal)] -> Either String ()
checkLocalBinding kvs = do
  closedKeys ["entity", "name", "ns", "ord"] ["parent"] kvs
  case lookup "entity" kvs of
    Just (JStr "binding") -> Right ()
    _ -> Left "wrong entity const"
  getKey "name" kvs >>= checkName
  getKey "ns" kvs >>= checkNs
  getKey "ord" kvs >>= checkNat
  checkParentRule kvs

-- | Schema @$defs\/constructorIdentity@ (@entity@ constructor, @ns@ d).
checkConstructorIdentity :: JVal -> Either String ()
checkConstructorIdentity (JObj kvs) = do
  closedKeys ["entity", "module", "name", "ns", "unit"] [] kvs
  case lookup "entity" kvs of
    Just (JStr "constructor") -> Right ()
    _ -> Left "wrong entity const"
  getKey "module" kvs >>= checkName
  getKey "name" kvs >>= checkName
  getKey "unit" kvs >>= checkName
  case lookup "ns" kvs of
    Just (JStr "d") -> Right ()
    _ -> Left "constructor ns is not d"
checkConstructorIdentity _ = Left "expected a constructor identity object"

-- | Schema @$defs\/rep@ pattern, including @vec:N:T@
-- (mirrors the R-REPS vocabulary of the parent slice).
checkRep :: JVal -> Either String ()
checkRep (JStr r) | validRep r = Right ()
checkRep (JStr r) = Left ("bad rep: " ++ r)
checkRep _ = Left "rep is not a string"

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
    (n, ':' : t) -> validVecNat n && t `elem` vecTypes
    _ -> False

vecTypes :: [String]
vecTypes =
  [ "int8", "int16", "int32", "int64"
  , "word8", "word16", "word32", "word64"
  , "float", "double"
  ]

-- | Canonical non-negative decimal: @0@ or @[1-9][0-9]*@.
validVecNat :: String -> Bool
validVecNat "0" = True
validVecNat (c : cs) = c >= '1' && c <= '9' && all (`elem` "0123456789") cs
validVecNat _ = False

-- | Schema @$defs\/reps@ container (members via the rep vocabulary).
checkRepsArray :: JVal -> Either String ()
checkRepsArray (JArr xs) = mapM_ checkRep xs
checkRepsArray _ = Left "reps is not an array"

-- | Schema @$defs\/ccs@.
checkCcs :: JVal -> Either String ()
checkCcs (JStr c) | c `elem` ["current", "dont-care", "caf", "singleton"] = Right ()
checkCcs _ = Left "unknown ccs"

-- | Schema @$defs\/closure@ @update@ enum.
checkUpdate :: JVal -> Either String ()
checkUpdate (JStr u) | u `elem` ["reentrant", "updatable", "single-entry", "jumped-to"] = Right ()
checkUpdate _ = Left "unknown closure update"

-- | Schema @$defs\/tickKind@.
checkTickKind :: JVal -> Either String ()
checkTickKind (JStr t) | t `elem` ["prof", "hpc", "breakpoint", "source"] = Right ()
checkTickKind _ = Left "unknown tick kind"

-- | R-LET-BINDER (schema @$defs\/binder@): a let @binds@ element
-- binder. The @id@ must be a local binding (any other identity kind
-- is a 'Fail', never Uncovered).
binderErr :: [(String, JVal)] -> Either String ()
binderErr kvs = do
  closedKeys ["id", "reps"] [] kvs
  ident <- getKey "id" kvs
  case ident of
    JObj ikvs -> checkLocalBinding ikvs
    _ -> Left "binder id is not an object"
  getKey "reps" kvs >>= checkRepsArray

-- | R-LET-RHS closure leg (schema @$defs\/closure@, shallow
-- containers only): required keys, @kind@ const, @update@\/@ccs@
-- enums, array @args@\/@free@, object @body@, optional @type_reps@
-- and @dead_end@ const true.
closureErr :: [(String, JVal)] -> Either String ()
closureErr kvs = do
  closedKeys ["args", "body", "ccs", "free", "kind", "update"] ["type_reps", "dead_end"] kvs
  case lookup "kind" kvs of
    Just (JStr "closure") -> Right ()
    _ -> Left "closure kind is not closure"
  getKey "update" kvs >>= checkUpdate
  getKey "ccs" kvs >>= checkCcs
  args <- getKey "args" kvs
  case args of
    JArr items -> do
      mapM_ checkClosureArg items
      if hasDup [k | Just k <- map argKey items]
        then Left "duplicate closure argument binder"
        else Right ()
    _ -> Left "closure args is not an array"
  free <- getKey "free" kvs
  case free of
    JArr items -> mapM_ checkFreeIdent items
    _ -> Left "closure free is not an array"
  body <- getKey "body" kvs
  case body of
    JObj _ -> Right ()
    _ -> Left "closure body is not an object"
  case lookup "type_reps" kvs of
    Just v -> checkRepsArray v
    Nothing -> Right ()
  case lookup "dead_end" kvs of
    Just (JBool True) -> Right ()
    Just _ -> Left "dead_end is not const true"
    Nothing -> Right ()

-- | Closure @args@ elements are binders (fully owned by
-- R-LET-BINDER); the container check admits only objects here.
checkClosureArg :: JVal -> Either String ()
checkClosureArg (JObj akvs) = binderErr akvs
checkClosureArg _ = Left "closure arg is not an object"

-- | Closure @free@ elements are binding identities; only the object
-- container is admitted here (identity detail belongs to later rules).
checkFreeIdent :: JVal -> Either String ()
checkFreeIdent (JObj _) = Right ()
checkFreeIdent _ = Left "closure free entry is not an object"

-- | R-LET-RHS @con@ leg (schema @$defs\/conRhs@, shallow containers
-- only): required keys, @kind@ const @con@, @ccs@ enum, array @args@
-- of object containers, object @con@ constructor identity, optional
-- @ticks@ with @minItems: 1@.
conRhsErr :: [(String, JVal)] -> Either String ()
conRhsErr kvs = do
  closedKeys ["args", "ccs", "con", "kind"] ["ticks"] kvs
  case lookup "kind" kvs of
    Just (JStr "con") -> Right ()
    _ -> Left "con rhs kind is not con"
  getKey "ccs" kvs >>= checkCcs
  getKey "con" kvs >>= checkConstructorIdentity
  args <- getKey "args" kvs
  case args of
    JArr items -> mapM_ checkConArg items
    _ -> Left "con rhs args is not an array"
  case lookup "ticks" kvs of
    Just (JArr ticks) | not (null ticks) -> mapM_ checkTickKind ticks
    Just _ -> Left "con rhs ticks needs minItems 1"
    Nothing -> Right ()

-- | Con @args@ elements are @arg@s; only the object container is
-- admitted here (argument detail belongs to the expression slice).
checkConArg :: JVal -> Either String ()
checkConArg (JObj _) = Right ()
checkConArg _ = Left "con rhs arg is not an object"

-- | R-LET-RHS dispatch (schema @$defs\/rhs@: closed @oneOf@ of
-- @closure@, @conRhs@). Dispatch is on the @kind@ const; an unknown
-- @kind@ is a 'Fail': the @rhs@ union is closed.
rhsErr :: JVal -> Either String ()
rhsErr (JObj kvs) =
  case lookup "kind" kvs of
    Just (JStr "closure") -> closureErr kvs
    Just (JStr "con") -> conRhsErr kvs
    Just (JStr k) -> Left ("unknown rhs kind: " ++ k)
    _ -> Left "rhs has no string kind"
rhsErr _ = Left "rhs is not an object"

-- | One @binds@ element (schema @$defs\/letExpr@ @binds@ items):
-- closed @binder@\/@rhs@ pair.
bindErr :: JVal -> Either String ()
bindErr (JObj kvs) = do
  closedKeys ["binder", "rhs"] ["tag_sig", "one_shot", "strictness", "cpr"] kvs
  binder <- getKey "binder" kvs
  case binder of
    JObj bkvs -> binderErr bkvs
    _ -> Left "binder is not an object"
  getKey "rhs" kvs >>= rhsErr
bindErr _ = Left "binds entry is not an object"

-- | R-LET (schema @$defs\/letExpr@): the closed envelope with @e@
-- @let@\/@let-no-escape@, boolean @rec@, @minItems: 1@ @binds@, and
-- object @body@. The @body@ expression's inner shape belongs to the
-- expression slice, so only its object container is admitted here.
-- | Canonical identity key: fields sorted by name, so object key order
-- never distinguishes two copies of the same identity (mirrors
-- 'BinderValidate' full-identity duplicate discipline).
canonicalId :: JVal -> JVal
canonicalId (JObj fields) = JObj (sortOn fst fields)
canonicalId value = value

hasDup :: [JVal] -> Bool
hasDup [] = False
hasDup (x : xs) = x `elem` xs || hasDup xs

-- | The bound identity of one @binds@ entry, when present as an object.
binderKey :: JVal -> Maybe JVal
binderKey (JObj kvs) = case lookup "binder" kvs of
  Just (JObj bkvs) -> case lookup "id" bkvs of
    Just ident@(JObj _) -> Just (canonicalId ident)
    _ -> Nothing
  _ -> Nothing
binderKey _ = Nothing

-- | The bound identity of one closure @args@ binder, when present.
argKey :: JVal -> Maybe JVal
argKey (JObj kvs) = case lookup "id" kvs of
  Just ident@(JObj _) -> Just (canonicalId ident)
  _ -> Nothing
argKey _ = Nothing

-- | Captured identities of a @binds@ entry's closure RHS @free@ list.
freeKeys :: JVal -> [JVal]
freeKeys (JObj kvs) = case lookup "rhs" kvs of
  Just (JObj rkvs) -> case (lookup "kind" rkvs, lookup "free" rkvs) of
    (Just (JStr "closure"), Just (JArr items)) ->
      [canonicalId item | item@(JObj _) <- items]
    _ -> []
  _ -> []
freeKeys _ = []

letErr :: [(String, JVal)] -> Either String ()
letErr kvs = do
  closedKeys ["binds", "body", "e", "rec"] [] kvs
  rec <- getKey "rec" kvs
  recursive <- case rec of
    JBool flag -> Right flag
    _ -> Left "rec is not a boolean"
  binds <- getKey "binds" kvs
  case binds of
    JArr items | not (null items) -> do
      mapM_ bindErr items
      let ids = [k | Just k <- map binderKey items]
      if hasDup ids
        then Left "duplicate binder identity in let group"
        else if recursive
          then Right ()
          else if any (`elem` ids) (concatMap freeKeys items)
            then Left "non-recursive let binder captured in its own rhs free list"
            else Right ()
    JArr _ -> Left "binds is empty (minItems 1)"
    _ -> Left "binds is not an array"
  body <- getKey "body" kvs
  case body of
    JObj _ -> Right ()
    _ -> Left "body is not an object"

-- | R-LET entry point. The recursive @body@, closure @body@, and
-- @arg@\/identity leaves belong to other slices, but only their
-- containers cross this boundary, so this slice never defers: a
-- @let@\/@let-no-escape@ node is 'Pass' or 'Fail'. Any other @e@
-- (including a missing @e@) is outside the slice: 'Uncovered'.
validateLet :: JVal -> Verdict
validateLet (JObj kvs) =
  case lookup "e" kvs of
    Just (JStr e) | e == "let" || e == "let-no-escape" ->
      case letErr kvs of
        Left err -> Fail ("R-LET: " ++ err)
        Right () -> Pass
    Just (JStr e) -> Uncovered ("outside let slice: expression kind: " ++ e)
    _ -> Uncovered "outside let slice: let has no string e"
validateLet _ = Fail "R-LET: let is not an object"
