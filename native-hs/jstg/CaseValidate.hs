-- SPDX-License-Identifier: Apache-2.0
-- | Bounded case/scrutinee-alt envelope slice over 'JVal'
-- (second checker, never the oracle).
--
-- Covers the schema-derived @case@ envelope plus the scrutinee alt
-- shapes as functions reusing the 'Validate.Verdict' constructors
-- (this slice owns no verdict fork: @Validate@ is imported read-only
-- and never edited). Nested @scrut@\/@rhs@ expressions recurse
-- through the caller-supplied callback, which the parent wires later
-- to the expression slice; this module never imports expression
-- internals (no dependency on @ExprValidate@).
--
-- Implemented rules, each citing @schemas/jstg-v2.schema.json@ (frozen,
-- read-only):
--
-- * R-CASE (schema @$defs\/caseExpr@): a closed @alt_type@\/@alts@\/
--   @binder@\/@e@\/@scrut@ envelope with @e@ const @"case"@; @alts@
--   is an array (@minItems: 0@, so empty is admitted); @binder@ is a
--   closed @id@\/@reps@ pair whose @id@ is a local binding; @scrut@
--   and every alt @rhs@ are objects delegated to the callback.
-- * R-ALT (schema @$defs\/alt@): a closed @binders@\/@con@\/@rhs@
--   envelope; @binders@ elements are R-CASE binders.
-- * R-ALTCON (schema @$defs\/altCon@, closed @oneOf@ of three forms):
--   @default@ (@c@ only), @data@ (@c@ plus a constructor identity),
--   @lit@ (@c@ plus a literal). Dispatch is on the @c@ const.
-- * R-ALTTYPE (schema @$defs\/altType@, closed @oneOf@ of four forms):
--   @poly@ (@t@ only), @multi@ (@t@ plus a nat @arity@), @alg@ (@t@
--   plus a tycon identity), @prim@ (@t@ plus a single @rep@ string).
--   Dispatch is on the @t@ const.
--
-- Anything outside this slice (a @scrut@\/@rhs@ the callback reports
-- as out-of-slice) yields 'Uncovered', never a pass. Wrong shapes of
-- in-slice forms yield 'Fail', never a pass.
module CaseValidate
  ( Recurse
  , validateCase
  , validateAlt
  , validateAltCon
  , validateAltType
  , strictLeft
  ) where

import Jstg.Json (JVal (..))
import Validate (Verdict (..), hasDuplicateKeys)

-- | Callback checking one nested expression (@scrut@ or an alt @rhs@).
-- The parent wires the expression slice here later; this slice only
-- lifts its verdict (a nested 'Fail' refuses, a nested 'Uncovered'
-- stays uncovered, never a pass).
type Recurse = JVal -> Verdict

-- | Closed-object key discipline (schema @additionalProperties: false@
-- plus @required@): every required key present, no other key admitted.
-- Duplicate object keys are refused first (fail closed, as in the
-- sibling Binder\/Scope\/Literal slices): a repeated key would make
-- 'lookup'-based dispatch ambiguous.
closedKeys :: [String] -> [String] -> [(String, JVal)] -> Either String ()
closedKeys required optional kvs = do
  if hasDuplicateKeys (map fst kvs)
    then Left "duplicate object keys"
    else Right ()
  let names = map fst kvs
  mapM_ (requireName names) required
  case filter (`notElem` (required ++ optional)) names of
    (k : _) -> Left ("unexpected key: " ++ k)
    [] -> Right ()

-- | Required-key probe over one key-name pass: the names are computed
-- once by 'closedKeys' instead of once per required key.
requireName :: [String] -> String -> Either String ()
requireName names k
  | k `elem` names = Right ()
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
checkNat (JNum raw)
  | isNatText raw && length raw <= 10 && natValue raw <= 2147483647 = Right ()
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

-- | Schema @$defs\/rep@ pattern, including @vec:N:T@ (mirrors the
-- R-REPS vocabulary of the envelope slice).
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

-- | Schema @$defs\/ns@.
checkNs :: JVal -> Either String ()
checkNs (JStr n) | n `elem` ["v", "d", "t", "tv", "f"] = Right ()
checkNs _ = Left "expected an ns member (v/d/t/tv/f)"

-- | R-CASE binder parent half (schema @$defs\/parentRule@): @parent@
-- is required exactly when @ns@ is @f@.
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

-- | Schema @$defs\/localBinding@ (closed; @parent@ optional). A case
-- binder @id@ must be local; any other identity kind is a 'Fail',
-- never Uncovered.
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

-- | Schema @$defs\/binder@: a case @binder@ or alt @binders@ element.
checkBinderFields :: JVal -> Either String ()
checkBinderFields (JObj kvs) = do
  closedKeys ["id", "reps"] [] kvs
  ident <- getKey "id" kvs
  case ident of
    JObj ikvs -> checkLocalBinding ikvs
    _ -> Left "binder id is not an object"
  getKey "reps" kvs >>= checkRepsArray
checkBinderFields _ = Left "binder is not an object"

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

-- | Schema @$defs\/tyconIdentity@ (@entity@ tycon, @ns@ t).
checkTyconIdentity :: JVal -> Either String ()
checkTyconIdentity (JObj kvs) = do
  closedKeys ["entity", "module", "name", "ns", "unit"] [] kvs
  case lookup "entity" kvs of
    Just (JStr "tycon") -> Right ()
    _ -> Left "wrong entity const"
  getKey "module" kvs >>= checkName
  getKey "name" kvs >>= checkName
  getKey "unit" kvs >>= checkName
  case lookup "ns" kvs of
    Just (JStr "t") -> Right ()
    _ -> Left "tycon ns is not t"
checkTyconIdentity _ = Left "expected a tycon identity object"

-- | Schema @$defs\/lit@ number @value@ (@pattern: ^(0|-?[1-9][0-9]*)$@).
checkNumberValue :: JVal -> Either String ()
checkNumberValue (JStr v) | validNumberValue v = Right ()
checkNumberValue _ = Left "number value is not ^(0|-?[1-9][0-9]*)$"

validNumberValue :: String -> Bool
validNumberValue "0" = True
validNumberValue ('-' : c : cs) = c >= '1' && c <= '9' && all (`elem` "0123456789") cs
validNumberValue (c : cs) = c >= '1' && c <= '9' && all (`elem` "0123456789") cs
validNumberValue _ = False

-- | Schema @$defs\/lit@ char @value@ (@pattern: ^(0|[1-9][0-9]*)$@).
checkCharValue :: JVal -> Either String ()
checkCharValue (JStr v) | validCharValue v = Right ()
checkCharValue _ = Left "char value is not ^(0|[1-9][0-9]*)$"

validCharValue :: String -> Bool
validCharValue "0" = True
validCharValue (c : cs) = c >= '1' && c <= '9' && all (`elem` "0123456789") cs
validCharValue _ = False

-- | Signed\/unsigned bit-width bounds for @number@ literals, mirroring
-- the protected V7.2 @RANGES@ table (see 'LiteralValidate'):
-- @signed n@ is @[-2^n, 2^n-1]@, @unsigned n@ is @[0, 2^n-1]@ on the
-- 64-bit machine model; @bignat@ is unbounded. Grammar is checked
-- separately before this runs, so conversion here is total.
litRanges :: [(String, (Integer, Integer))]
litRanges = [("int", signed 63), ("int64", signed 63), ("int8", signed 7),
             ("int16", signed 15), ("int32", signed 31), ("word", unsigned 64),
             ("word64", unsigned 64), ("word8", unsigned 8),
             ("word16", unsigned 16), ("word32", unsigned 32)]
  where
    signed, unsigned :: Int -> (Integer, Integer)
    signed n = (negate (2 ^ n), 2 ^ n - 1)
    unsigned n = (0, 2 ^ n - 1)

decimalValue :: String -> Maybe Integer
decimalValue ('-' : ds) = negate <$> decimalValue ds
decimalValue ds
  | not (null ds) && all (`elem` "0123456789") ds =
      Just (strictLeft (\acc d -> acc * 10 + toInteger (fromEnum d - fromEnum '0')) 0 ds)
  | otherwise = Nothing

-- | Range-check a grammar-valid @number@ value against its type width.
-- More than 20 digits (sign excluded) exceeds every non-bignat width
-- and is refused before conversion, keeping the conversion bounded.
checkNumberRange :: String -> String -> Either String ()
checkNumberRange "bignat" _ = Right ()
checkNumberRange ty val =
  case lookup ty litRanges of
    Nothing -> Right ()
    Just (lo, hi)
      | length (dropWhile (== '-') val) > 20 -> Left "number value out of range for type"
      | inRange -> Right ()
      | otherwise -> Left "number value out of range for type"
      where
        inRange = maybe False (\n -> n >= lo && n <= hi) (decimalValue val)

-- | Char values are Unicode code points: at most 7 digits, at most
-- @0x10FFFF@ (surrogates admitted, as in the protected reference).
checkCharRange :: String -> Either String ()
checkCharRange val
  | length val > 7 = Left "char value is not a code point"
  | maybe False (<= 0x10ffff) (decimalValue val) = Right ()
  | otherwise = Left "char value is not a code point"

-- Note [B3 JSTG Frontend Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Length-plus-content probes ('checkBits', 'checkHex') used to walk
-- their strings twice ('length' then 'all').  Each is now a single
-- fused pass ('validBits', 'validHex', linear) with identical
-- verdicts; every other envelope check here is already input-linear
-- (one 'lookup' per key over constant-size closed objects, one
-- 'mapM_' per array).  See Note [B3 JSTG Frontend Perf] in
-- 'NativeUnlit' for the slice-wide linearization contract.
--
-- | Fixed-length lowercase hex (@float@ 8, @double@ 16 nibbles).
-- Single pass over length and content.  See Note [B3 JSTG Frontend Perf].
checkBits :: Int -> JVal -> Either String ()
checkBits n (JStr s)
  | validBits n s = Right ()
checkBits n _ = Left ("bits is not " ++ show n ++ " lowercase hex nibbles")

-- | Exactly @n@ lowercase hex nibbles, checked in one pass.
validBits :: Int -> String -> Bool
validBits 0 [] = True
validBits k (c : cs) = k > 0 && c `elem` "0123456789abcdef" && validBits (k - 1) cs
validBits _ _ = False

-- | Schema @$defs\/lit@ number @type@ enum.
litNumberTypes :: [String]
litNumberTypes =
  [ "int", "int8", "int16", "int32", "int64"
  , "word", "word8", "word16", "word32", "word64"
  , "bignat"
  ]

-- | Schema @$defs\/hex@ (@pattern: ^([0-9a-f]{2})*$@): even-length
-- lowercase hex, empty admitted.  Parity and content checked in one
-- pass.  See Note [B3 JSTG Frontend Perf].
checkHex :: JVal -> Either String ()
checkHex (JStr s) | validHex s = Right ()
checkHex _ = Left "expected even-length lowercase hex"

-- | Even-length lowercase hex in a single pass.
validHex :: String -> Bool
validHex [] = True
validHex [_] = False
validHex (a : b : rest) =
  a `elem` "0123456789abcdef" && b `elem` "0123456789abcdef" && validHex rest

-- | Membership in a closed string vocabulary.
checkEnum :: String -> [String] -> JVal -> Either String ()
checkEnum _ vocab (JStr s) | s `elem` vocab = Right ()
checkEnum msg _ _ = Left msg

-- | Schema @$defs\/lit@, closed @oneOf@ of eight forms, for @lit@
-- alt heads. Dispatch is on the @l@ const; an unknown @l@ or any wrong
-- shape is a refusal: the literal union is closed, so literals are
-- never Uncovered.
checkLitFields :: JVal -> Either String ()
checkLitFields (JObj kvs) =
  case lookup "l" kvs of
    Just (JStr "number") -> do
      closedKeys ["l", "type", "value"] [] kvs
      getKey "type" kvs >>= checkEnum "unknown number type" litNumberTypes
      ty <- getKey "type" kvs
      val <- getKey "value" kvs
      checkNumberValue val
      case (ty, val) of
        (JStr t, JStr v) -> checkNumberRange t v
        _ -> Left "number type/value is not a string"
    Just (JStr "char") -> do
      closedKeys ["l", "value"] [] kvs
      getKey "value" kvs >>= checkCharValue
      case getKey "value" kvs of
        Right (JStr v) -> checkCharRange v
        _ -> Left "char value is not a string"
    Just (JStr "string") -> do
      closedKeys ["bytes", "l"] [] kvs
      getKey "bytes" kvs >>= checkHex
    Just (JStr "null-addr") -> closedKeys ["l"] [] kvs
    Just (JStr "float") -> do
      closedKeys ["bits", "l"] [] kvs
      getKey "bits" kvs >>= checkBits 8
    Just (JStr "double") -> do
      closedKeys ["bits", "l"] [] kvs
      getKey "bits" kvs >>= checkBits 16
    Just (JStr "rubbish") -> do
      closedKeys ["l", "reps"] [] kvs
      getKey "reps" kvs >>= checkRepsArray
    Just (JStr "label") -> do
      closedKeys ["l", "name", "what"] [] kvs
      getKey "name" kvs >>= checkName
      getKey "what" kvs >>= checkEnum "unknown label what" ["function", "data"]
    Just (JStr l) -> Left ("unknown literal kind: " ++ l)
    _ -> Left "literal has no string l"
checkLitFields _ = Left "literal is not an object"

-- | Lower a same-slice refusal into the recursive domain without
-- changing its meaning (the inner message already names its rule).
exceptRecurse :: Either String a -> Either (Bool, String) a
exceptRecurse = either (Left . (,) False) Right

-- | Lift a nested callback verdict: a nested 'Fail' refuses, a nested
-- 'Uncovered' stays uncovered, never a pass from this slice alone.
liftRecurse :: Verdict -> Either (Bool, String) ()
liftRecurse Pass = Right ()
liftRecurse (Fail err) = Left (False, err)
liftRecurse (Uncovered u) = Left (True, u)

-- | Delegate one nested expression (@scrut@ or an alt @rhs@) to the
-- callback. A non-object is a wrong in-slice shape ('Fail'); a
-- callback 'Uncovered' propagates unchanged.
checkNested :: Recurse -> String -> JVal -> Either (Bool, String) ()
checkNested rec _ (JObj kvs) = liftRecurse (rec (JObj kvs))
checkNested _ what _ = Left (False, what ++ " is not an object")

-- | R-CASE (schema @$defs\/caseExpr@). The frozen recursion seam: the
-- parent wires the expression checker as the callback later.
validateCase :: Recurse -> JVal -> Verdict
validateCase rec (JObj kvs) =
  case caseErr rec kvs of
    Left (False, err) -> Fail ("R-CASE: " ++ err)
    Left (True, u) -> Uncovered u
    Right () -> Pass
validateCase _ _ = Fail "R-CASE: case is not an object"

caseErr :: Recurse -> [(String, JVal)] -> Either (Bool, String) ()
caseErr rec kvs = do
  exceptRecurse (closedKeys ["alt_type", "alts", "binder", "e", "scrut"] [] kvs)
  case lookup "e" kvs of
    Just (JStr "case") -> Right ()
    _ -> Left (False, "case e is not \"case\"")
  binder <- exceptRecurse (getKey "binder" kvs)
  exceptRecurse (checkBinderFields binder)
  altType <- exceptRecurse (getKey "alt_type" kvs)
  exceptRecurse (checkAltTypeFields altType)
  alts <- exceptRecurse (getKey "alts" kvs)
  case alts of
    JArr items -> mapM_ (validateAltWith rec) items
    _ -> Left (False, "case alts is not an array")
  scrut <- exceptRecurse (getKey "scrut" kvs)
  checkNested rec "case scrut" scrut

-- | Check one @alts@ element through R-ALT.
validateAltWith :: Recurse -> JVal -> Either (Bool, String) ()
validateAltWith rec (JObj kvs) = altErr rec kvs
validateAltWith _ _ = Left (False, "case alt is not an object")

-- | R-ALT (schema @$defs\/alt@).
validateAlt :: Recurse -> JVal -> Verdict
validateAlt rec (JObj kvs) =
  case altErr rec kvs of
    Left (False, err) -> Fail ("R-ALT: " ++ err)
    Left (True, u) -> Uncovered u
    Right () -> Pass
validateAlt _ _ = Fail "R-ALT: alt is not an object"

altErr :: Recurse -> [(String, JVal)] -> Either (Bool, String) ()
altErr rec kvs = do
  exceptRecurse (closedKeys ["binders", "con", "rhs"] [] kvs)
  binders <- exceptRecurse (getKey "binders" kvs)
  case binders of
    JArr items -> mapM_ (exceptRecurse . checkBinderFields) items
    _ -> Left (False, "alt binders is not an array")
  con <- exceptRecurse (getKey "con" kvs)
  exceptRecurse (checkAltConFields con)
  rhs <- exceptRecurse (getKey "rhs" kvs)
  checkNested rec "alt rhs" rhs

-- | R-ALTCON (schema @$defs\/altCon@, closed @oneOf@). Dispatch is on
-- the @c@ const; an unknown @c@ or any wrong shape is a 'Fail': the
-- alt-head union is closed, so alt heads are never Uncovered.
validateAltCon :: JVal -> Verdict
validateAltCon (JObj kvs) =
  case checkAltConFields (JObj kvs) of
    Left err -> Fail ("R-ALTCON: " ++ err)
    Right () -> Pass
validateAltCon _ = Fail "R-ALTCON: alt head is not an object"

checkAltConFields :: JVal -> Either String ()
checkAltConFields (JObj kvs) =
  case lookup "c" kvs of
    Just (JStr "default") -> closedKeys ["c"] [] kvs
    Just (JStr "data") -> do
      closedKeys ["c", "con"] [] kvs
      getKey "con" kvs >>= checkConstructorIdentity
    Just (JStr "lit") -> do
      closedKeys ["c", "lit"] [] kvs
      getKey "lit" kvs >>= checkLitFields
    Just (JStr c) -> Left ("unknown alt head kind: " ++ c)
    _ -> Left "alt head has no string c"
checkAltConFields _ = Left "alt head is not an object"

-- | R-ALTTYPE (schema @$defs\/altType@, closed @oneOf@). Dispatch is
-- on the @t@ const; an unknown @t@ or any wrong shape is a 'Fail':
-- the alt-type union is closed, so alt types are never Uncovered.
validateAltType :: JVal -> Verdict
validateAltType (JObj kvs) =
  case checkAltTypeFields (JObj kvs) of
    Left err -> Fail ("R-ALTTYPE: " ++ err)
    Right () -> Pass
validateAltType _ = Fail "R-ALTTYPE: alt type is not an object"

checkAltTypeFields :: JVal -> Either String ()
checkAltTypeFields (JObj kvs) =
  case lookup "t" kvs of
    Just (JStr "poly") -> closedKeys ["t"] [] kvs
    Just (JStr "multi") -> do
      closedKeys ["arity", "t"] [] kvs
      getKey "arity" kvs >>= checkNat
    Just (JStr "alg") -> do
      closedKeys ["t", "tycon"] [] kvs
      getKey "tycon" kvs >>= checkTyconIdentity
    Just (JStr "prim") -> do
      closedKeys ["rep", "t"] [] kvs
      getKey "rep" kvs >>= checkRep
    Just (JStr t) -> Left ("unknown alt type kind: " ++ t)
    _ -> Left "alt type has no string t"
checkAltTypeFields _ = Left "alt type is not an object"
