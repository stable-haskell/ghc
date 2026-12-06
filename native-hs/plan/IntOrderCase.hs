-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Narrow native projection of ORIGINAL <=#/>=# and /=# case workers.
-- Caller prerequisites: full pinned canonical/schema/header/semantic document
-- validation, strict UTF-8 and input caps. Hashes are unchanged caller-provider
-- assertions, not cryptographic or semantic proofs. This is not a validator.
--
-- Order: LE(x,y) T/E becomes LT(y,x) E/T; GE becomes LT(x,y) E/T.
-- Neq: NE(x,y) T/E becomes EQ(x,y) E/T. Never subtract to compare:
-- signed Int64 endpoints must not overflow the comparison. MvpSpec carries
-- no opcode tag, so the caller MUST pair each API with its documented lowerer.
-- Original documents and all existing projector/lowerer accept sets stay intact.
-- Closed reentrant two-Int# formals, leaf conditions, exactly 1#/DEFAULT arms,
-- total +#/-#/*# arithmetic and strict sats follow the existing MVP contract.
-- Unsupported shapes refuse without emission. The original comparison case
-- binder cannot be used as arithmetic; supported sat binders resolve lexically.
module IntOrderCase (projectOrderCasePlan, projectNeqCasePlan, hasNoDupsOn, SatEnv, satEnvEmpty, satEnvInsert, satEnvLookup, satEnvMember) where

import qualified LowerAddLiteral as Lal (checkLitInt64)
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import PlanLower (Arg (..), Arith (..), MvpSpec (..), Operand (..), lowerMvpWorker, lowerEqualWorker)
import PlanModel (MethodRef (..), WorkerIdent (..))
import T1Encoder (selectTopWorker)

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
-- See Note [B3 Native Plan Int64 Perf] in Int64Arithmetic.
hasNoDupsOn :: Ord a => [a] -> Bool
hasNoDupsOn = go Set.empty
  where
    go _ [] = True
    go seen (x : xs)
      | x `Set.member` seen = False
      | otherwise = let seen' = Set.insert x seen in seen' `seq` go seen' xs

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
type SatEnv = Map.Map String Arith

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
satEnvEmpty :: SatEnv
satEnvEmpty = Map.empty

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
satEnvInsert :: Ident -> Arith -> SatEnv -> SatEnv
satEnvInsert ident arith env = Map.insert (show ident) arith env

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
satEnvLookup :: Ident -> SatEnv -> Maybe Arith
satEnvLookup ident env = Map.lookup (show ident) env

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
satEnvMember :: Ident -> SatEnv -> Bool
satEnvMember ident env = Map.member (show ident) env

-- ------------------------------------------------------------------
-- Small JVal accessors (targeted lookups: extras ignored, Gate precedent)
-- ------------------------------------------------------------------

atObj :: String -> JVal -> Either String [(String, JVal)]
atObj ctx (JObj kvs)
  | hasNoDupsOn (map fst kvs) = Right kvs
  | otherwise = Left ("duplicate object key at " ++ ctx)
atObj ctx _ = Left ("expected object at " ++ ctx)

atKey :: String -> [(String, JVal)] -> Either String JVal
atKey name kvs =
  case lookup name kvs of
    Just v -> Right v
    Nothing -> Left ("missing field: " ++ name)

atStr :: String -> [(String, JVal)] -> Either String String
atStr name kvs = do
  v <- atKey name kvs
  case v of
    JStr t -> Right t
    _ -> Left ("expected string at " ++ name)

atBool :: String -> [(String, JVal)] -> Either String Bool
atBool name kvs = do
  v <- atKey name kvs
  case v of
    JBool b -> Right b
    _ -> Left ("expected boolean at " ++ name)

atArr :: String -> [(String, JVal)] -> Either String [JVal]
atArr name kvs = do
  v <- atKey name kvs
  case v of
    JArr vs -> Right vs
    _ -> Left ("expected array at " ++ name)

atObjKey :: String -> [(String, JVal)] -> Either String [(String, JVal)]
atObjKey name kvs = atKey name kvs >>= atObj name

strList :: String -> [JVal] -> Either String [String]
strList ctx = mapM go
  where
    go (JStr t) = Right t
    go _ = Left ("expected string in " ++ ctx)

-- Only value binding identities belong in this arithmetic profile.
-- Reject malformed/extra fields before Gate's intentionally shallow reader,
-- so different ordinals cannot alias and parent fields are never discarded.
gateIdent :: String -> JVal -> Either String Ident
gateIdent ctx val = do
  kvs <- atObj ctx val
  entity <- atStr "entity" kvs
  ns <- atStr "ns" kvs
  name <- atStr "name" kvs
  if entity == "binding" && ns == "v" && not (null name)
    then Right ()
    else Left ("identity is not a named value binding at " ++ ctx)
  let global = lookup "unit" kvs /= Nothing || lookup "module" kvs /= Nothing
      allowed = if global then ["entity", "module", "name", "ns", "ord", "unit"]
                          else ["entity", "name", "ns", "ord"]
      allowedSet = Set.fromList allowed
  if all (`Set.member` allowedSet) (map fst kvs)
    then Right ()
    else Left ("unsupported identity field at " ++ ctx)
  if global
    then do
      u <- atStr "unit" kvs
      m <- atStr "module" kvs
      if null u || null m then Left ("empty qualified identity at " ++ ctx) else Right ()
    else case lookup "ord" kvs of
      Nothing -> Left ("local identity has no ord at " ++ ctx)
      Just _ -> Right ()
  case lookup "ord" kvs of
    Nothing -> Right ()
    Just (JNum n) | canonicalNat n -> Right ()
    _ -> Left ("identity ord is not a canonical nat at " ++ ctx)
  case readIdent ctx val of
    Left why -> Left ("identity refused at " ++ ctx ++ ": " ++ why)
    Right ident -> Right ident
  where
    canonicalNat "0" = True
    canonicalNat n@(c : _) =
      c >= '1' && c <= '9' && length n <= 10
      && all (\d -> d >= '0' && d <= '9') n
      && (length n < 10 || n <= "2147483647")
    canonicalNat [] = False

localIdent :: String -> JVal -> Either String Ident
localIdent ctx val = do
  ident <- gateIdent ctx val
  if identUnit ident == Nothing && identModule ident == Nothing
    then Right ident
    else Left ("identity is not local at " ++ ctx)

-- Bound the selected binding before recursive expression projection. This
-- is a profile refusal, not whole-document schema/resource validation.
checkSize :: JVal -> Either String ()
checkSize root = walk (0 :: Int) [(0 :: Int, root)]
  where
    walk _ [] = Right ()
    walk count ((depth, value) : rest)
      | count >= 16384 = Left "selected worker exceeds 16384 JSON nodes"
      | depth > 64 = Left "selected worker exceeds JSON depth 64"
      | otherwise = case value of
          JObj kvs -> walk (count + 1) ([(depth + 1, v) | (_, v) <- kvs] ++ rest)
          JArr vs -> walk (count + 1) ([(depth + 1, v) | v <- vs] ++ rest)
          _ -> walk (count + 1) rest

-- Saturation substitution can duplicate trees. Bound each constructed tree
-- rather than materializing an unbounded expansion before PlanLower's gate.
checkArith :: Arith -> Either String Arith
checkArith root = walk (0 :: Int) [root] >> Right root
  where
    walk _ [] = Right ()
    walk count (value : rest)
      | count >= 128 = Left "projected arithmetic exceeds 128 nodes"
      | otherwise = case value of
          ALeaf _ -> walk (count + 1) rest
          AAdd a b -> walk (count + 1) (a : b : rest)
          ASub a b -> walk (count + 1) (a : b : rest)
          AMul a b -> walk (count + 1) (a : b : rest)

checkHash :: String -> String -> Either String ()
checkHash ctx text =
  if length text == 64 && all isHexChar text
    then Right ()
    else Left (ctx ++ " is not 64-hex")
  where
    isHexChar c =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

-- ------------------------------------------------------------------
-- Worker gate: selection, fullIdent, closed, reentrant, 2xINT -> INT
-- ------------------------------------------------------------------

-- | Admit the wanted worker from the document and project it to
-- 'MvpSpec'. @docHash@\/@srcHash@ are the hex bindings of the input
-- JSTG document bytes and the compiled source file bytes.
data Family = OrderCase | NeqCase deriving (Eq)

-- | Pair ONLY with lowerMvpWorker. The condition is the complement of the
-- source predicate, so the source DEFAULT arm becomes the plan's taken arm.
projectOrderCasePlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String MvpSpec
projectOrderCasePlan = project OrderCase

-- | Pair ONLY with lowerEqualWorker; equality takes the source DEFAULT arm.
projectNeqCasePlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String MvpSpec
projectNeqCasePlan = project NeqCase

project :: Family -> WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String MvpSpec
project family want method docHash srcHash doc = do
  if msBankX method == 0 && msBankY method == 1
    then Right () else Left "two-Int# argument banks must be exactly (0,1)"
  case msName method of
    'b' : digits | not (null digits) && all (\c -> c >= '0' && c <= '9') digits -> Right ()
    _ -> Left "method name is not b<label>"
  _ <- atObj "document" doc
  checkHash "doc_sha256" docHash
  checkHash "source_sha256" srcHash
  entry <-
    case selectTopWorker (wwUnit want) (wwModule want) (wwName want) (wwNs want) doc of
      Left why -> Left ("worker selection refused: " ++ why)
      Right found -> Right found
  checkSize entry
  entryKvs <- atObj "binding" entry
  binderKvs <- atObjKey "binder" entryKvs
  identVal <- atKey "id" binderKvs
  ident <- gateIdent "binder.id" identVal
  checkFullIdent want ident
  topReps <- atArr "reps" binderKvs
  if topReps == [JStr "lifted"] then Right () else Left "top binder reps is not [lifted]"
  rhsVal <- atKey "rhs" entryKvs
  rhsKvs <- atObj "rhs" rhsVal
  kind <- atStr "kind" rhsKvs
  if kind /= "closure"
    then Left ("rhs.kind is not closure: " ++ kind)
    else Right ()
  case checkUpdateReentrant rhsVal of
    Left why -> Left ("update refused: " ++ why)
    Right () -> Right ()
  freeVal <- atArr "free" rhsKvs
  if null freeVal
    then Right ()
    else Left "rhs.free is not empty: worker is not closed"
  argsVal <- atArr "args" rhsKvs
  formals <- case argsVal of
    [a0, a1] -> do
      f0 <- readFormal 0 a0
      f1 <- readFormal 1 a1
      if f0 == f1 then Left "worker formals have duplicate identities" else Right [f0, f1]
    _ -> Left ("rhs.args arity is not 2: " ++ show (length argsVal))
  typeRepsVal <- atArr "type_reps" rhsKvs >>= strList "rhs.type_reps"
  if typeRepsVal /= ["int"]
    then Left "rhs.type_reps is not [int]: result is not a single Int#"
    else Right ()
  bodyVal <- atKey "body" rhsKvs
  (cond, armThen, armElse) <- projectBody family formals bodyVal
  let spec = MvpSpec
        { specWorker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
        , specMethod = MethodRef (msOwner method) (msName method)
        , specDocHash = docHash
        , specSrcHash = srcHash
        , specBankX = msBankX method
        , specBankY = msBankY method
        , specCond = cond
        , specThen = armThen
        , specElse = armElse
        }
  -- The unchanged lowerer checks target geometry and the physical 16-slot /
  -- 64-instruction limits now, before returning an admitted MvpSpec.
  _ <- (if family == OrderCase then lowerMvpWorker else lowerEqualWorker) spec
  Right spec

-- | The binder identity must be a @binding@ entity with every
-- unit\/module\/name\/ns field present and exactly equal to the wanted
-- worker: a decoy that adds, drops, or changes any field refuses.
checkFullIdent :: WantedWorker -> Ident -> Either String ()
checkFullIdent want ident = do
  if identEntity ident /= Just "binding"
    then Left ("binder entity is not binding: " ++ show (identEntity ident))
    else Right ()
  mapM_ checkOne pairs
  where
    pairs =
      [ ("unit", identUnit ident, wwUnit want)
      , ("module", identModule ident, wwModule want)
      , ("name", identName ident, wwName want)
      , ("ns", identNs ident, wwNs want)
      ]
    checkOne (fieldName, got, wanted) =
      if got /= Just wanted
        then Left ("binder fullIdent mismatch at " ++ fieldName ++ ": " ++ show got)
        else Right ()

-- | Read one formal: @int@ rep plus a well-formed identity (the identity
-- itself is compared at every use site; see 'identPosition').
readFormal :: Int -> JVal -> Either String Ident
readFormal idx val = do
  kvs <- atObj ctx val
  repsVal <- atArr "reps" kvs >>= strList (ctx ++ ".reps")
  if repsVal /= ["int"]
    then Left (ctx ++ ".reps is not [int]")
    else Right ()
  identVal <- atKey "id" kvs
  localIdent (ctx ++ ".id") identVal
  where
    ctx = "rhs.args[" ++ show idx ++ "]"

-- | Position of an operand identity among the two formals.
identPosition :: [Ident] -> Ident -> Maybe Arg
identPosition [f0, f1] ident
  | ident == f0 = Just ArgX
  | ident == f1 = Just ArgY
  | otherwise = Nothing
identPosition _ _ = Nothing

-- ------------------------------------------------------------------
-- Body projection: ORIGINAL <=#/>=# or /=# with 1#/DEFAULT arms
-- ------------------------------------------------------------------

-- | Inspect the original primop without rewriting the document. Conditions
-- contain only formal/literal leaves; a comparison case binder is deliberately
-- not an arithmetic operand. Its exact identity must be fresh and well formed.
projectBody :: Family -> [Ident] -> JVal -> Either String ((Operand, Operand), Arith, Arith)
projectBody family formals body = do
  kvs <- atObj "rhs.body" body
  tag <- atStr "e" kvs
  if tag /= "case"
    then Left ("rhs.body.e is not case: " ++ tag)
    else Right ()
  scrutVal <- atKey "scrut" kvs
  scrutKvs <- atObj "rhs.body.scrut" scrutVal
  stag <- atStr "e" scrutKvs
  if stag /= "op"
    then Left ("scrutinee is not an op: " ++ stag)
    else Right ()
  opVal <- atKey "op" scrutKvs
  opKvs <- atObj "rhs.body.scrut.op" opVal
  opK <- atStr "k" opKvs
  opName <- atStr "name" opKvs
  swap <- case (family, opK, opName) of
    (OrderCase, "primop", "<=#") -> Right True
    (OrderCase, "primop", ">=#") -> Right False
    (NeqCase, "primop", "/=#") -> Right False
    _ -> Left ("scrutinee is not an original order/neq case primop for this lane: " ++ opK ++ " " ++ opName)
  scrutArgs <- atArr "args" scrutKvs
  condOps <- case scrutArgs of
    [c0, c1] -> do
      o0 <- condOperand formals c0
      o1 <- condOperand formals c1
      Right (if swap then (o1, o0) else (o0, o1))
    _ -> Left ("scrutinee arity is not 2: " ++ show (length scrutArgs))
  scrutReps <- atArr "result_reps" scrutKvs >>= strList "rhs.body.scrut.result_reps"
  if scrutReps /= ["int"]
    then Left "scrutinee result_reps is not [int]"
    else Right ()
  binderKvs <- atObjKey "binder" kvs
  binderReps <- atArr "reps" binderKvs >>= strList "rhs.body.binder.reps"
  if binderReps /= ["int"]
    then Left "case binder reps is not [int]"
    else Right ()
  caseId <- atKey "id" binderKvs >>= localIdent "rhs.body.binder.id"
  if caseId `elem` formals then Left "case binder duplicates a formal" else Right ()
  altTypeKvs <- atObjKey "alt_type" kvs
  requirePrimInt altTypeKvs
  altsVal <- atArr "alts" kvs
  (thenRhs, elseRhs) <- splitAlts altsVal
  armThen <- resolveArm formals satEnvEmpty thenRhs
  armElse <- resolveArm formals satEnvEmpty elseRhs
  Right (condOps, armElse, armThen)

-- | A case @alt_type@ must be the primitive @Int#@ alternative.
requirePrimInt :: [(String, JVal)] -> Either String ()
requirePrimInt kvs = do
  altT <- atStr "t" kvs
  altRep <- atStr "rep" kvs
  if altT /= "prim" || altRep /= "int"
    then Left "case alt_type is not prim Int#"
    else Right ()

-- | Split the alternative list into the @1#@ (THEN) and @__DEFAULT@
-- (ELSE) right-hand sides. Exactly one of each is required.
splitAlts :: [JVal] -> Either String (JVal, JVal)
splitAlts alts = do
  tagged <- mapM tagAlt alts
  let thens = [rhs | (isThen, rhs) <- tagged, isThen]
      elses = [rhs | (isThen, rhs) <- tagged, not isThen]
  case (thens, elses) of
    ([thenRhs], [elseRhs]) -> Right (thenRhs, elseRhs)
    _ -> Left "case alts are not exactly one 1# arm and the DEFAULT arm"

-- | Tag one alternative: @True@ for the @1#@ literal arm, @False@ for
-- @__DEFAULT@. Data-constructor and other literal tags refuse.
tagAlt :: JVal -> Either String (Bool, JVal)
tagAlt val = do
  kvs <- atObj "rhs.body.alts[]" val
  conVal <- atKey "con" kvs
  conKvs <- atObj "rhs.body.alts[].con" conVal
  conTag <- atStr "c" conKvs
  bindersVal <- atArr "binders" kvs
  if null bindersVal
    then Right ()
    else Left "alt binds variables: not admitted"
  rhsVal <- atKey "rhs" kvs
  case conTag of
    "lit" -> do
      litVal <- atKey "lit" conKvs
      litKvs <- atObj "rhs.body.alts[].con.lit" litVal
      ltag <- atStr "l" litKvs
      ltype <- atStr "type" litKvs
      lvalue <- atStr "value" litKvs
      if ltag == "number" && ltype == "int" && lvalue == "1"
        then Right (True, rhsVal)
        else Left ("alt tag is not int literal 1: " ++ ltag ++ "/" ++ ltype ++ "/" ++ lvalue)
    "default" -> Right (False, rhsVal)
    _ -> Left ("alt con is not lit/default: " ++ conTag)

-- | Resolve one scrutinee operand: a formal, or a validated canonical
-- @int@ literal.
condOperand :: [Ident] -> JVal -> Either String Operand
condOperand formals val = do
  kvs <- atObj "rhs.body.scrut.args[]" val
  if length kvs == 1 then Right () else Left "condition operand is not exactly var or lit"
  case (lookup "var" kvs, lookup "lit" kvs) of
    (Just varVal, Nothing) -> do
      ident <- gateIdent "rhs.body.scrut.args[].var" varVal
      case identPosition formals ident of
        Just ArgX -> Right (OArg ArgX)
        Just ArgY -> Right (OArg ArgY)
        Nothing -> Left "scrutinee operand is not a formal"
    (Nothing, Just _) -> OLit <$> literalOperand val
    _ -> Left "scrutinee operand is neither var nor lit"

-- | Read the decimal text of an @int number@ literal operand, validated
-- through the frozen LowerAddLiteral canonical-int64 gate (same
-- vocabulary the lowering re-checks).
literalOperand :: JVal -> Either String String
literalOperand val = do
  kvs <- atObj "operand" val
  litVal <- atKey "lit" kvs
  litKvs <- atObj "operand.lit" litVal
  ltag <- atStr "l" litKvs
  ltype <- atStr "type" litKvs
  lvalue <- atStr "value" litKvs
  if ltag /= "number" || ltype /= "int"
    then Left ("operand lit is not an int number literal: " ++ ltag ++ "/" ++ ltype)
    else Right ()
  if length lvalue <= 20 && all (\c -> (c >= '0' && c <= '9') || c == '-') lvalue
    then Right () else Left "operand literal exceeds canonical int64 text bounds"
  case Lal.checkLitInt64 val of
    Left why -> Left ("operand literal refused: " ++ why)
    Right _ -> Right lvalue

-- ------------------------------------------------------------------
-- Arm resolution: admitted ops, strict sats, variables, literals
-- ------------------------------------------------------------------

-- | Resolve one arm expression to arithmetic. Admitted: an @+#@\/@-#@\/
-- @*#@ op over operands; a strict sat (single-@DEFAULT@ @case@ over an
-- admitted op, or a non-recursive @let@ of nullary closures), whose
-- bound name extends the environment; a bare variable (a formal, or an
-- in-scope sat, inlined); a bare @int@ literal. Calls, constructor
-- applications, ticks, @let-no-escape@, and any other shape refuse.
resolveArm :: [Ident] -> SatEnv -> JVal -> Either String Arith
resolveArm formals env val = do
  kvs <- atObj "arm" val
  tag <- atStr "e" kvs
  case tag of
    "op" -> opArith formals env kvs
    "case" -> resolveSatCase formals env kvs
    "let" -> resolveSatLet formals env kvs
    "app" -> do
      funVal <- atKey "fun" kvs
      argVals <- atArr "args" kvs
      if null argVals
        then Right ()
        else Left "arm calls a function: not admitted"
      ident <- gateIdent "arm.fun" funVal
      varArith formals env ident
    "lit" -> ALeaf . OLit <$> literalOperand val
    _ -> Left ("arm shape not admitted: " ++ tag)

-- | Resolve a variable: a formal leaf, or an in-scope sat (inlined).
varArith :: [Ident] -> SatEnv -> Ident -> Either String Arith
varArith formals env ident =
  case identPosition formals ident of
    Just ArgX -> Right (ALeaf (OArg ArgX))
    Just ArgY -> Right (ALeaf (OArg ArgY))
    Nothing ->
      case satEnvLookup ident env of
        Just arith -> Right arith
        Nothing -> Left "arm variable is neither a formal nor an admitted sat"

-- | Resolve an admitted binary primop application to arithmetic.
opArith :: [Ident] -> SatEnv -> [(String, JVal)] -> Either String Arith
opArith formals env kvs = do
  opVal <- atKey "op" kvs
  opKvs <- atObj "arm.op" opVal
  opK <- atStr "k" opKvs
  opName <- atStr "name" opKvs
  combine <- case (opK, opName) of
    ("primop", "+#") -> Right AAdd
    ("primop", "-#") -> Right ASub
    ("primop", "*#") -> Right AMul
    _ -> Left ("arm op is not +#/-#/*#: " ++ opK ++ " " ++ opName)
  argVals <- atArr "args" kvs
  (left, right) <- case argVals of
    [a0, a1] -> do
      l <- arithOperand formals env a0
      r <- arithOperand formals env a1
      Right (l, r)
    _ -> Left ("arm op arity is not 2: " ++ show (length argVals))
  repsVal <- atArr "result_reps" kvs >>= strList "arm.op.result_reps"
  if repsVal /= ["int"]
    then Left "arm op result_reps is not [int]"
    else Right ()
  checkArith (combine left right)

-- | Resolve one op operand: a formal, an in-scope sat (inlined), or a
-- validated literal.
arithOperand :: [Ident] -> SatEnv -> JVal -> Either String Arith
arithOperand formals env val = do
  kvs <- atObj "arm.op.args[]" val
  if length kvs == 1 then Right () else Left "arm operand is not exactly var or lit"
  case (lookup "var" kvs, lookup "lit" kvs) of
    (Just varVal, Nothing) ->
      gateIdent "arm.op.args[].var" varVal >>= varArith formals env
    (Nothing, Just _) -> ALeaf . OLit <$> literalOperand val
    _ -> Left "arm operand is neither var nor lit"

-- | Resolve a strict sat @case OP of sat { __DEFAULT -> inner }@: the
-- scrutinee must be an admitted op, the alternative list exactly one
-- @DEFAULT@ binding nothing, and the binder a well-formed local sat.
resolveSatCase :: [Ident] -> SatEnv -> [(String, JVal)] -> Either String Arith
resolveSatCase formals env kvs = do
  scrutVal <- atKey "scrut" kvs
  scrutKvs <- atObj "arm.scrut" scrutVal
  stag <- atStr "e" scrutKvs
  if stag /= "op"
    then Left ("sat scrutinee is not an op: " ++ stag)
    else Right ()
  satArith <- opArith formals env scrutKvs
  binderKvs <- atObjKey "binder" kvs
  satIdent <- satBinder binderKvs
  if satIdent `elem` formals || satEnvMember satIdent env
    then Left "sat binder duplicates an in-scope identity"
    else Right ()
  altTypeKvs <- atObjKey "alt_type" kvs
  requirePrimInt altTypeKvs
  altsVal <- atArr "alts" kvs
  inner <- case altsVal of
    [only] -> do
      akvs <- atObj "arm.alts[]" only
      conVal <- atKey "con" akvs
      conKvs <- atObj "arm.alts[].con" conVal
      conTag <- atStr "c" conKvs
      if conTag /= "default"
        then Left "sat case alt is not DEFAULT"
        else Right ()
      bindersVal <- atArr "binders" akvs
      if null bindersVal
        then Right ()
        else Left "sat case alt binds variables"
      atKey "rhs" akvs
    _ -> Left "sat case does not have exactly one alt"
  resolveArm formals (satEnvInsert satIdent satArith env) inner

-- | Resolve a non-recursive @let@ of nullary closures: each bound name
-- extends the environment for the later binds and the body. Every free
-- reference of a bound right-hand side must already be a formal or an
-- earlier sat; anything else (including recursion) refuses.
resolveSatLet :: [Ident] -> SatEnv -> [(String, JVal)] -> Either String Arith
resolveSatLet formals env kvs = do
  recVal <- atBool "rec" kvs
  if recVal
    then Left "recursive let is not admitted"
    else Right ()
  bindsVal <- atArr "binds" kvs
  envAfter <- extendLets formals env bindsVal
  bodyVal <- atKey "body" kvs
  resolveArm formals envAfter bodyVal

extendLets :: [Ident] -> SatEnv -> [JVal] -> Either String SatEnv
extendLets _ env [] = Right env
extendLets formals env (bind : rest) = do
  (ident, arith) <- satBind formals env bind
  extendLets formals (satEnvInsert ident arith env) rest

satBind :: [Ident] -> SatEnv -> JVal -> Either String (Ident, Arith)
satBind formals env val = do
  kvs <- atObj "arm.binds[]" val
  binderKvs <- atObjKey "binder" kvs
  satIdent <- satBinder binderKvs
  if satIdent `elem` formals || satEnvMember satIdent env
    then Left "sat binder duplicates an in-scope identity"
    else Right ()
  rhsVal <- atKey "rhs" kvs
  rhsKvs <- atObj "arm.binds[].rhs" rhsVal
  kind <- atStr "kind" rhsKvs
  if kind /= "closure"
    then Left "let-bound rhs kind is not closure"
    else Right ()
  argsVal <- atArr "args" rhsKvs
  if null argsVal
    then Right ()
    else Left "let-bound closure takes args"
  freeVal <- atArr "free" rhsKvs
  mapM_ (checkFree formals env) freeVal
  bodyVal <- atKey "body" rhsKvs
  arith <- resolveArm formals env bodyVal
  Right (satIdent, arith)

-- | One free reference of a let-bound right-hand side: a bare identity
-- object that must already be a formal or an earlier sat.
checkFree :: [Ident] -> SatEnv -> JVal -> Either String ()
checkFree formals env val = do
  ident <- gateIdent "arm.binds[].rhs.free[]" val
  if ident `elem` formals || satEnvMember ident env
    then Right ()
    else Left ("let-bound rhs references out-of-scope variable: " ++ show ident)

-- | A sat binder is a well-formed LOCAL @Int#@ name: @binding@ entity,
-- @v@ namespace, no module\/unit, a present ordinal.
satBinder :: [(String, JVal)] -> Either String Ident
satBinder kvs = do
  identVal <- atKey "id" kvs
  ident <- localIdent "sat.binder.id" identVal
  if identEntity ident /= Just "binding"
    then Left "sat binder entity is not binding"
    else Right ()
  if identNs ident /= Just "v"
    then Left "sat binder ns is not v"
    else Right ()
  case (identModule ident, identUnit ident) of
    (Nothing, Nothing) -> Right ()
    _ -> Left "sat binder is not local"
  case identOrd ident of
    Just _ -> Right ()
    Nothing -> Left "sat binder has no ord"
  repsVal <- atArr "reps" kvs >>= strList "sat.binder.reps"
  if repsVal /= ["int"]
    then Left "sat binder reps is not [int]"
    else Right ()
  Right ident
