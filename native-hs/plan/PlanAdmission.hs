-- SPDX-License-Identifier: Apache-2.0
-- | Native production admission and projection for whole-method plan v1.
--
-- 'projectMvpWorker' consumes an ACTUAL pinned JSTG document (parsed with
-- the committed 'Jstg.Json' parser, never built by hand): it selects the
-- unique top-level binding with the wanted full qualified identity
-- (reusing 'T1Encoder.selectTopWorker', so short names never select and
-- missing\/ambiguous bindings refuse), enforces the MVP worker gate
-- (binding entity, closed, reentrant, exactly two @int@ formals, @int@
-- result), and projects the surviving @case@-on-@<#@\/@let@\/strict-@case@
-- arithmetic into 'PlanLower.MvpSpec' with caller-supplied source\/doc
-- hash bindings. The hashes are explicit producer assertions carried
-- from established providers (never computed here: this module owns
-- no cryptographic code); downstream selection re-checks the doc
-- digest against the exact input bytes. Anything outside the
-- admitted shape refuses LOUDLY with the offending construct named;
-- a refusal emits NOTHING.
--
-- Admitted worker (the FIRST plan instance of the general literal): one
-- actual closed reentrant two-raw-@Int#@ worker whose body is a @case@ on
-- primop @<#@ (or @>#@, with the condition operands swapped into the
-- same @iflt@ lowering) over the two formals with exactly one @1#@ arm
-- (THEN) and the @__DEFAULT@ arm (ELSE); each arm is @+#@\/@-#@\/@*#@
-- arithmetic over
-- formals, canonical @int@ literals, and strict sats (a @let@-bound
-- nullary closure, or a single-@DEFAULT@-@case@ over an admitted op, both
-- with out-of-scope references refused). Sats are admitted only over the
-- total @+#@\/@-#@\/@*#@ operators on @Int#@, so eager plan evaluation
-- coincides with STG demand evaluation. 'PlanLower.lowerMvpWorker'
-- re-validates the projected spec before any emission.
module PlanAdmission
  ( WantedWorker (..)
  , MethodSpec (..)
  , projectMvpWorker
  , SatEnv
  , satKey
  , emptySatEnv
  , extendSatEnv
  , lookupSatEnv
  ) where

import qualified Data.Map.Strict as Map
import qualified LowerAddLiteral as Lal (checkLitInt64)
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanLower (Arg (..), Arith (..), MvpSpec (..), Operand (..))
import PlanModel (MethodRef (..), WorkerIdent (..))
import T1Encoder (selectTopWorker)

-- Note [B3 Admission Map Environment]
-- Sat environments used to be association lists with a linear
-- 'lookup' per variable occurrence and a linear association scan
-- per free-variable check: @O(depth^2)@ on deep sat nests.
-- 'SatEnv' keys every sat by its identity rendering ('satKey',
-- injective on the derived 'Show' spelling) in a strict 'Map', so
-- both variable resolution and scope checks are @O(log N)@ per
-- occurrence with identical refusal verdicts
-- (See Note [B3 Native Plan Core Perf] in PlanModel).

-- | Sat environment keyed by identity rendering.
type SatEnv = Map.Map String Arith

-- | Injective identity key: the derived 'Show' spelling carries
-- every 'Ident' field, so distinct identities never alias.
satKey :: Ident -> String
satKey = show

emptySatEnv :: SatEnv
emptySatEnv = Map.empty

extendSatEnv :: Ident -> Arith -> SatEnv -> SatEnv
extendSatEnv ident arith env = Map.insert (satKey ident) arith env

lookupSatEnv :: Ident -> SatEnv -> Maybe Arith
lookupSatEnv ident env = Map.lookup (satKey ident) env

-- | Wanted full qualified worker identity (unit\/module\/name\/ns).
data WantedWorker = WantedWorker
  { wwUnit :: String
  , wwModule :: String
  , wwName :: String
  , wwNs :: String
  } deriving (Eq, Show)

-- | Haskell-chosen emission parameters: the emitted method binding and
-- the word-bank indices carrying the first\/second formal (@w[0]@ is the
-- result word by contract).
data MethodSpec = MethodSpec
  { msOwner :: String
  , msName :: String
  , msBankX :: Integer
  , msBankY :: Integer
  } deriving (Eq, Show)

-- ------------------------------------------------------------------
-- Small JVal accessors (targeted lookups: extras ignored, Gate precedent)
-- ------------------------------------------------------------------

atObj :: String -> JVal -> Either String [(String, JVal)]
atObj _ (JObj kvs) = Right kvs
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

gateIdent :: String -> JVal -> Either String Ident
gateIdent ctx val =
  case readIdent ctx val of
    Left why -> Left ("identity refused at " ++ ctx ++ ": " ++ why)
    Right ident -> Right ident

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
projectMvpWorker :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String MvpSpec
projectMvpWorker want method docHash srcHash doc = do
  checkHash "doc_sha256" docHash
  checkHash "source_sha256" srcHash
  entry <-
    case selectTopWorker (wwUnit want) (wwModule want) (wwName want) (wwNs want) doc of
      Left why -> Left ("worker selection refused: " ++ why)
      Right found -> Right found
  entryKvs <- atObj "binding" entry
  binderKvs <- atObjKey "binder" entryKvs
  identVal <- atKey "id" binderKvs
  ident <- gateIdent "binder.id" identVal
  checkFullIdent want ident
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
      Right [f0, f1]
    _ -> Left ("rhs.args arity is not 2: " ++ show (length argsVal))
  typeRepsVal <- atArr "type_reps" rhsKvs >>= strList "rhs.type_reps"
  if typeRepsVal /= ["int"]
    then Left "rhs.type_reps is not [int]: result is not a single Int#"
    else Right ()
  bodyVal <- atKey "body" rhsKvs
  (cond, armThen, armElse) <- projectBody formals bodyVal
  Right
    (MvpSpec
      { specWorker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
      , specMethod = MethodRef (msOwner method) (msName method)
      , specDocHash = docHash
      , specSrcHash = srcHash
      , specBankX = msBankX method
      , specBankY = msBankY method
      , specCond = cond
      , specThen = armThen
      , specElse = armElse
      })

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
  gateIdent (ctx ++ ".id") identVal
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
-- Body projection: case-on-<# with 1#/DEFAULT arms
-- ------------------------------------------------------------------

-- | Project the worker body: a @case@ on primop @<#@ (or @>#@, whose
-- operands swap so the taken-branch still means @1#@) over two
-- operands with exactly one @1#@ arm (THEN) and the @__DEFAULT@ arm
-- (ELSE), in either order. The condition operands are formals or
-- validated literals (no sat is in scope at the scrutinee); sats
-- cannot appear in the condition because 'MvpSpec' conditions are
-- leaf operands only.
projectBody :: [Ident] -> JVal -> Either String ((Operand, Operand), Arith, Arith)
projectBody formals body = do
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
  swapCond <- case (opK, opName) of
    ("primop", "<#") -> Right False
    -- @>#@ over @(x, y)@ means exactly what @<#@ over @(y, x)@
    -- means: swap the condition operands into the existing @iflt@
    -- lowering (taken iff first \< second). No new physical op, no
    -- second pipeline; anything else refuses.
    ("primop", ">#") -> Right True
    _ -> Left ("scrutinee is not primop <# or ># : " ++ opK ++ " " ++ opName)
  scrutArgs <- atArr "args" scrutKvs
  condOps <- case scrutArgs of
    [c0, c1] -> do
      o0 <- condOperand formals c0
      o1 <- condOperand formals c1
      Right (if swapCond then (o1, o0) else (o0, o1))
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
  _ <- atKey "id" binderKvs >>= atObj "rhs.body.binder.id"
  altTypeKvs <- atObjKey "alt_type" kvs
  requirePrimInt altTypeKvs
  altsVal <- atArr "alts" kvs
  (thenRhs, elseRhs) <- splitAlts altsVal
  armThen <- resolveArm formals emptySatEnv thenRhs
  armElse <- resolveArm formals emptySatEnv elseRhs
  Right (condOps, armThen, armElse)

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
      case lookupSatEnv ident env of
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
  Right (combine left right)

-- | Resolve one op operand: a formal, an in-scope sat (inlined), or a
-- validated literal.
arithOperand :: [Ident] -> SatEnv -> JVal -> Either String Arith
arithOperand formals env val = do
  kvs <- atObj "arm.op.args[]" val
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
  resolveArm formals (extendSatEnv satIdent satArith env) inner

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
  extendLets formals (extendSatEnv ident arith env) rest

satBind :: [Ident] -> SatEnv -> JVal -> Either String (Ident, Arith)
satBind formals env val = do
  kvs <- atObj "arm.binds[]" val
  binderKvs <- atObjKey "binder" kvs
  satIdent <- satBinder binderKvs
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
  if ident `elem` formals || Map.member (satKey ident) env
    then Right ()
    else Left ("let-bound rhs references out-of-scope variable: " ++ show ident)

-- | A sat binder is a well-formed LOCAL @Int#@ name: @binding@ entity,
-- @v@ namespace, no module\/unit, a present ordinal.
satBinder :: [(String, JVal)] -> Either String Ident
satBinder kvs = do
  identVal <- atKey "id" kvs
  ident <- gateIdent "sat.binder.id" identVal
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
