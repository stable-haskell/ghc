-- SPDX-License-Identifier: Apache-2.0
-- | Bounded expression slice over 'JVal' (second checker, never the oracle).
--
-- Covers the schema-derived literal\/var\/arg\/op\/application shapes as
-- pure functions @JVal -> Verdict@, reusing the 'Validate.Verdict'
-- constructors (this slice owns no verdict fork: @Validate@ is imported
-- read-only and never edited).
--
-- Implemented rules, each citing @schemas/jstg-v2.schema.json@ (frozen,
-- read-only):
--
-- * R-IDENT (schema @$defs\/bindingIdentity@, @$defs\/globalBinding@,
--   @$defs\/internalBinding@, @$defs\/localBinding@, @$defs\/parentRule@):
--   a @var@ identity is exactly one closed identity shape; @parent@ is
--   required exactly when @ns@ is @f@.
-- * R-BINDER (schema @$defs\/binder@): a closure @args@ element is a
--   closed @id@\/@reps@ pair whose @id@ is a local binding.
-- * R-LIT (schema @$defs\/lit@): the eight closed literal forms with
--   their @l@ const, enum, and pattern discipline, plus the signed\/
--   unsigned bit-width bounds for @number@ values and the code-point
--   bound for @char@ values (the protected V7.2 ranges, mirrored from
--   'LiteralValidate'); duplicate object keys fail closed.
-- * R-ARG (schema @$defs\/arg@): exactly one of @var@ (R-IDENT) or
--   @lit@ (R-LIT).
-- * R-OP (schema @$defs\/op@, @$defs\/conv@, @$defs\/safety@): the four
--   closed operator forms (@primop@, @primcall@, foreign @dynamic@,
--   foreign @static@).
-- * R-EXPR (schema @$defs\/expr@, @$defs\/appExpr@, @$defs\/litExpr@,
--   @$defs\/conExpr@, @$defs\/opExpr@): the in-slice application forms
--   (@lit@, @app@, @con@, @op@) with their closed envelopes; nested
--   @fun@\/@con@ identities, @args@ elements, @arg_reps@ and
--   @result_reps@\/@result_tycon@ go through R-IDENT\/R-ARG\/R-LIT\/
--   R-BINDER vocabulary.
--
-- Anything outside this slice (the recursive @case@\/@let@\/
-- @let-no-escape@\/@tick@ shapes, a missing or unknown @e@
-- discriminator, or any deeper shape this slice does not own) yields
-- 'Uncovered', never a pass. Wrong shapes of in-slice forms yield
-- 'Fail', never a pass.
module ExprValidate
  ( validateExpr
  , validateArg
  , validateLit
  , validateOp
  , validateIdentity
  , validateLocalBinder
  , strictLeft
  ) where

import Jstg.Json (JVal (..))
import Validate (Verdict (..), hasDuplicateKeys)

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

-- | Plain string (schema @type: string@, no minimum).
checkPlainString :: JVal -> Either String ()
checkPlainString (JStr _) = Right ()
checkPlainString _ = Left "expected a string"

-- | Membership in a closed string vocabulary.
checkEnum :: String -> [String] -> JVal -> Either String ()
checkEnum _ vocab (JStr s) | s `elem` vocab = Right ()
checkEnum msg _ _ = Left msg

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

-- | Schema @$defs\/ns@.
checkNs :: JVal -> Either String ()
checkNs (JStr n) | n `elem` ["v", "d", "t", "tv", "f"] = Right ()
checkNs _ = Left "expected an ns member (v/d/t/tv/f)"

-- | R-IDENT parent half (schema @$defs\/parentRule@): @parent@ is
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

-- | R-IDENT (schema @$defs\/bindingIdentity@ and its three member
-- shapes). Dispatch mirrors the oracle's closest-identity rule: a node
-- carrying @unit@\/@module@ with @ord@ is internal, without @ord@ is
-- global, otherwise local. Any other shape is a 'Fail': the identity
-- union is closed, so there is no out-of-slice identity.
validateIdentity :: JVal -> Verdict
validateIdentity (JObj kvs) =
  case identErr kvs of
    Left err -> Fail ("R-IDENT: " ++ err)
    Right () -> Pass
validateIdentity _ = Fail "R-IDENT: identity is not an object"

identErr :: [(String, JVal)] -> Either String ()
identErr kvs
  | hasUnitOrModule && hasOrd = checkInternalBinding kvs
  | hasUnitOrModule = checkGlobalBinding kvs
  | otherwise = checkLocalBinding kvs
  where
    names = map fst kvs
    hasUnitOrModule = "unit" `elem` names || "module" `elem` names
    hasOrd = "ord" `elem` names

-- | Schema @$defs\/globalBinding@ (closed; @parent@ optional).
checkGlobalBinding :: [(String, JVal)] -> Either String ()
checkGlobalBinding kvs = do
  closedKeys ["entity", "module", "name", "ns", "unit"] ["parent"] kvs
  checkEntityConst "binding" kvs
  getKey "module" kvs >>= checkName
  getKey "name" kvs >>= checkName
  getKey "unit" kvs >>= checkName
  getKey "ns" kvs >>= checkNs
  checkParentRule kvs

-- | Schema @$defs\/internalBinding@ (closed; @parent@ optional).
checkInternalBinding :: [(String, JVal)] -> Either String ()
checkInternalBinding kvs = do
  closedKeys ["entity", "module", "name", "ns", "ord", "unit"] ["parent"] kvs
  checkEntityConst "binding" kvs
  getKey "module" kvs >>= checkName
  getKey "name" kvs >>= checkName
  getKey "unit" kvs >>= checkName
  getKey "ns" kvs >>= checkNs
  getKey "ord" kvs >>= checkNat
  checkParentRule kvs

-- | Schema @$defs\/localBinding@ (closed; @parent@ optional).
checkLocalBinding :: [(String, JVal)] -> Either String ()
checkLocalBinding kvs = do
  closedKeys ["entity", "name", "ns", "ord"] ["parent"] kvs
  checkEntityConst "binding" kvs
  getKey "name" kvs >>= checkName
  getKey "ns" kvs >>= checkNs
  getKey "ord" kvs >>= checkNat
  checkParentRule kvs

checkEntityConst :: String -> [(String, JVal)] -> Either String ()
checkEntityConst want kvs =
  case lookup "entity" kvs of
    Just (JStr got) | got == want -> Right ()
    _ -> Left "wrong entity const"

-- | Schema @$defs\/constructorIdentity@ (@entity@ constructor, @ns@ d).
checkConstructorIdentity :: JVal -> Either String ()
checkConstructorIdentity (JObj kvs) = do
  closedKeys ["entity", "module", "name", "ns", "unit"] [] kvs
  checkEntityConst "constructor" kvs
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
  checkEntityConst "tycon" kvs
  getKey "module" kvs >>= checkName
  getKey "name" kvs >>= checkName
  getKey "unit" kvs >>= checkName
  case lookup "ns" kvs of
    Just (JStr "t") -> Right ()
    _ -> Left "tycon ns is not t"
checkTyconIdentity _ = Left "expected a tycon identity object"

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

-- | R-BINDER (schema @$defs\/binder@): a closure @args@ element. The
-- @id@ must be a local binding (any other identity kind is a 'Fail',
-- mirroring the oracle's V3.4 wrong-identity error, never Uncovered).
validateLocalBinder :: JVal -> Verdict
validateLocalBinder (JObj kvs) =
  case binderErr kvs of
    Left err -> Fail ("R-BINDER: " ++ err)
    Right () -> Pass
validateLocalBinder _ = Fail "R-BINDER: binder is not an object"

binderErr :: [(String, JVal)] -> Either String ()
binderErr kvs = do
  closedKeys ["id", "reps"] [] kvs
  ident <- getKey "id" kvs
  case ident of
    JObj ikvs -> checkLocalBinding ikvs
    _ -> Left "binder id is not an object"
  getKey "reps" kvs >>= checkRepsArray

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
-- the protected V7.2 @RANGES@ table (see 'LiteralValidate'): @signed n@
-- is @[-2^n, 2^n-1]@ on the 64-bit machine model, @unsigned n@ is
-- @[0, 2^n-1]@. @bignat@ is unbounded. Grammar is checked separately
-- before this runs, so conversion here is total on canonical digits.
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

-- | Char values are Unicode code points: at most 7 digits and at most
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

-- | R-LIT (schema @$defs\/lit@, closed @oneOf@ of eight forms).
-- Dispatch is on the @l@ const; an unknown @l@ or any wrong shape is
-- a 'Fail': the literal union is closed, so literals are never
-- Uncovered.
validateLit :: JVal -> Verdict
validateLit (JObj kvs) =
  case litErr kvs of
    Left err -> Fail ("R-LIT: " ++ err)
    Right () -> Pass
validateLit _ = Fail "R-LIT: literal is not an object"

litErr :: [(String, JVal)] -> Either String ()
litErr kvs =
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

-- | R-ARG (schema @$defs\/arg@, closed @oneOf@): exactly one of @var@
-- (R-IDENT) or @lit@ (R-LIT). Both present, neither present, or an
-- extra key is a 'Fail'.
validateArg :: JVal -> Verdict
validateArg (JObj kvs) =
  case argErr kvs of
    Left (False, err) -> Fail ("R-ARG: " ++ err)
    Left (True, u) -> Uncovered u
    Right () -> Pass
validateArg _ = Fail "R-ARG: argument is not an object"

-- | The flag marks the out-of-slice channel: 'False' refuses (Fail),
-- 'True' defers (Uncovered). The identity\/literal leaves never
-- defer, so R-ARG itself never yields Uncovered.
argErr :: [(String, JVal)] -> Either (Bool, String) ()
argErr kvs =
  case (lookup "var" kvs, lookup "lit" kvs) of
    (Just v, Nothing) | map fst kvs == ["var"] -> liftVerdict (validateIdentity v)
    (Nothing, Just l) | map fst kvs == ["lit"] -> liftVerdict (validateLit l)
    _ -> Left (False, "argument needs exactly one of var, lit")

-- | Lift a nested slice verdict: a nested 'Fail' refuses, a nested
-- 'Uncovered' (only possible from expression recursion, never from
-- the identity\/literal leaves) stays uncovered.
liftVerdict :: Verdict -> Either (Bool, String) ()
liftVerdict Pass = Right ()
liftVerdict (Fail err) = Left (False, err)
liftVerdict (Uncovered u) = Left (True, u)

-- | Schema @$defs\/conv@.
checkConv :: JVal -> Either String ()
checkConv = checkEnum "unknown calling convention" ["ccall", "capi", "stdcall", "prim", "javascript"]

-- | Schema @$defs\/safety@.
checkSafety :: JVal -> Either String ()
checkSafety = checkEnum "unknown safety" ["safe", "interruptible", "unsafe"]

-- | R-OP (schema @$defs\/op@, closed @oneOf@ of four forms). Dispatch
-- is on the @k@ const; an unknown @k@ or any wrong shape is a 'Fail':
-- the operator union is closed, so operators are never Uncovered.
validateOp :: JVal -> Verdict
validateOp (JObj kvs) =
  case opErr kvs of
    Left err -> Fail ("R-OP: " ++ err)
    Right () -> Pass
validateOp _ = Fail "R-OP: operator is not an object"

opErr :: [(String, JVal)] -> Either String ()
opErr kvs =
  case lookup "k" kvs of
    Just (JStr "primop") -> do
      closedKeys ["k", "name"] [] kvs
      getKey "name" kvs >>= checkName
    Just (JStr "primcall") -> do
      closedKeys ["k", "label", "unit"] [] kvs
      getKey "label" kvs >>= checkPlainString
      getKey "unit" kvs >>= checkPlainString
    Just (JStr "foreign") ->
      case lookup "target" kvs of
        Just (JStr "dynamic") -> do
          closedKeys ["conv", "k", "safety", "target"] [] kvs
          getKey "conv" kvs >>= checkConv
          getKey "safety" kvs >>= checkSafety
        Just (JStr "static") -> do
          closedKeys ["conv", "is_function", "k", "label", "safety", "target"] [] kvs
          getKey "conv" kvs >>= checkConv
          getKey "safety" kvs >>= checkSafety
          getKey "label" kvs >>= checkPlainString
          isFun <- getKey "is_function" kvs
          case isFun of
            JBool _ -> Right ()
            _ -> Left "is_function is not a boolean"
        _ -> Left "foreign target is not dynamic or static"
    Just (JStr k) -> Left ("unknown operator kind: " ++ k)
    _ -> Left "operator has no string k"

-- | Check every @args@ element through R-ARG, refusing on the first
-- failure.
checkArgs :: [JVal] -> Either (Bool, String) ()
checkArgs = mapM_ (liftVerdict . validateArg)

-- | R-EXPR (schema @$defs\/expr@ restricted to the in-slice forms
-- @$defs\/litExpr@, @$defs\/appExpr@, @$defs\/conExpr@,
-- @$defs\/opExpr@). The recursive @case@\/@let@\/@let-no-escape@\/
-- @tick@ shapes, a missing @e@, and an unknown @e@ are outside the
-- slice: 'Uncovered', never a pass.
validateExpr :: JVal -> Verdict
validateExpr (JObj kvs) =
  case exprErr kvs of
    Left (False, err) -> Fail ("R-EXPR: " ++ err)
    Left (True, u) -> Uncovered u
    Right () -> Pass
validateExpr _ = Fail "R-EXPR: expression is not an object"

exprErr :: [(String, JVal)] -> Either (Bool, String) ()
exprErr kvs =
  case lookup "e" kvs of
    Just (JStr "lit") -> do
      exceptUncovered (closedKeys ["e", "lit"] [] kvs)
      lit <- exceptUncovered (getKey "lit" kvs)
      liftVerdict (validateLit lit)
    Just (JStr "app") -> do
      exceptUncovered (closedKeys ["args", "e", "fun"] [] kvs)
      fun <- exceptUncovered (getKey "fun" kvs)
      liftVerdict (validateIdentity fun)
      args <- exceptUncovered (getKey "args" kvs)
      case args of
        JArr items -> checkArgs items
        _ -> Left (False, "app args is not an array")
    Just (JStr "con") -> do
      exceptUncovered (closedKeys ["arg_reps", "args", "con", "e"] [] kvs)
      con <- exceptUncovered (getKey "con" kvs)
      exceptUncovered (checkConstructorIdentity con)
      args <- exceptUncovered (getKey "args" kvs)
      case args of
        JArr items -> checkArgs items
        _ -> Left (False, "con args is not an array")
      argReps <- exceptUncovered (getKey "arg_reps" kvs)
      case argReps of
        JArr repSets -> mapM_ (exceptUncovered . checkRepsArray) repSets
        _ -> Left (False, "con arg_reps is not an array")
    Just (JStr "op") -> do
      exceptUncovered (closedKeys ["args", "e", "op", "result_reps"] ["result_tycon"] kvs)
      op <- exceptUncovered (getKey "op" kvs)
      liftVerdict (validateOp op)
      args <- exceptUncovered (getKey "args" kvs)
      case args of
        JArr items -> checkArgs items
        _ -> Left (False, "op args is not an array")
      resultReps <- exceptUncovered (getKey "result_reps" kvs)
      exceptUncovered (checkRepsArray resultReps)
      case lookup "result_tycon" kvs of
        Just tycon -> exceptUncovered (checkTyconIdentity tycon)
        Nothing -> Right ()
    Just (JStr e) | e `elem` ["case", "let", "let-no-escape", "tick"] ->
      Left (True, "outside expression slice: recursive shape: " ++ e)
    Just (JStr e) -> Left (True, "outside expression slice: expression kind: " ++ e)
    _ -> Left (True, "outside expression slice: expression has no string e")

-- | Lower a same-slice refusal into the out-of-slice channel without
-- changing its meaning (the inner message already names its rule).
exceptUncovered :: Either String a -> Either (Bool, String) a
exceptUncovered = either (Left . (,) False) Right
