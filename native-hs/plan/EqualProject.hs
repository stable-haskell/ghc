-- SPDX-License-Identifier: Apache-2.0
-- | Equality-only projection for the existing two-Int# whole-method plan.
--
-- Caller prerequisites: pinned JSTG v2 canonical/schema/header/semantic
-- validation, strict UTF-8 decoding and input byte caps. This is a narrow
-- worker admission gate, not a replacement document validator. Unrelated
-- bindings are not interpreted. Exact qualified selection and the existing
-- WantedWorker/MethodSpec/MvpSpec contract are reused unchanged.
--
-- Unlike the signed-less-than lane, this module requires the ORIGINAL
-- selected body's primop to be ==#. It never rewrites JSTG or routes an
-- equality document through the less-than projector. Pair a successful
-- result ONLY with PlanLower.lowerEqualWorker: MvpSpec itself deliberately
-- has no comparison tag. The literal-1 branch is equality, DEFAULT is
-- inequality; condition operand order is preserved.
--
-- The closed/reentrant two-raw-int gate and total +#/-#/*# arithmetic/sat
-- projection follow PlanAdmission's existing MVP shape. This local port
-- leaves that protected lane byte-for-byte unchanged. Consumed objects and
-- value identities also reject duplicate/malformed fields. Selected worker
-- depth/node and substituted arithmetic bounds refuse loudly.
--
-- Hashes are unmodified explicit producer assertions, not independently
-- verified here. No cryptography, receipt flag or IrNode conversion occurs.
module EqualProject (projectEqualWorker) where

import qualified LowerAddLiteral as Lal (checkLitInt64)
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import Data.List (partition)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import PlanLower (Arg (..), Arith (..), MvpSpec (..), Operand (..))
import PlanModel (MethodRef (..), WorkerIdent (..))
import T1Encoder (selectTopWorker)

-- ------------------------------------------------------------------
-- Small JVal accessors (targeted lookups: extras ignored, Gate precedent)
-- ------------------------------------------------------------------

atObj :: String -> JVal -> Either String [(String, JVal)]
atObj ctx (JObj kvs)
  | noDupKeys kvs = Right kvs
  | otherwise = Left ("duplicate object key at " ++ ctx)
atObj ctx _ = Left ("expected object at " ++ ctx)

-- | Duplicate-key probe in one strict pass over the pairs: no @map fst@
-- intermediate, no @nub@ allocation and no second @length@ traversal.
-- 'atObj' is the regression anchor for the old @length (nub ...)@ idiom
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
noDupKeys :: [(String, JVal)] -> Bool
noDupKeys = go Set.empty
  where
    go _ [] = True
    go seen ((key, _) : rest)
      | key `Set.member` seen = False
      | otherwise = let seen' = Set.insert key seen in seen' `seq` go seen' rest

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

-- | Saturation environment keyed by full identity rendering: one 'Map'
-- lookup per variable use instead of a linear association scan per use.
-- 'show' is injective on the full 'Ident's carried here; duplicate
-- binders refuse at bind time, so newest-wins equals first-match exactly
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
type SatEnv = Map.Map String Arith

-- | Saturation environment key: the full identity rendering.
satKey :: Ident -> String
satKey = show

-- | Closed global/local identity attribute sets: one 'Set' membership
-- probe per key instead of a per-key @(==)@ chain over a rebuilt list
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
globalIdentKeys, localIdentKeys :: Set.Set String
globalIdentKeys = Set.fromList ["entity", "module", "name", "ns", "ord", "unit"]
localIdentKeys = Set.fromList ["entity", "name", "ns", "ord"]

-- | Single-pass gate cell extraction: one traversal collects the two
-- closed-key verdicts plus every cell the validators below read, replacing
-- the old @map fst@\/@all elem@ probe and the repeated 'lookup' scans.
-- Validation order and every diagnostic match the old scans exactly: keys
-- are unique after 'atObj', so first-wins equals the old 'lookup'
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
collectGateCells
  :: [(String, JVal)]
  -> (Bool, Bool, Maybe JVal, Maybe JVal, Maybe JVal, Maybe JVal, Maybe JVal, Maybe JVal)
collectGateCells = go True True Nothing Nothing Nothing Nothing Nothing Nothing
  where
    go okGlobal okLocal entity ns name ord unit modul [] =
      (okGlobal, okLocal, entity, ns, name, ord, unit, modul)
    go okGlobal okLocal entity ns name ord unit modul ((key, val) : rest) =
      let okGlobal' = okGlobal && key `Set.member` globalIdentKeys
          okLocal' = okLocal && key `Set.member` localIdentKeys
      in case key of
        "entity" -> go okGlobal' okLocal' (Just val) ns name ord unit modul rest
        "ns" -> go okGlobal' okLocal' entity (Just val) name ord unit modul rest
        "name" -> go okGlobal' okLocal' entity ns (Just val) ord unit modul rest
        "ord" -> go okGlobal' okLocal' entity ns name (Just val) unit modul rest
        "unit" -> go okGlobal' okLocal' entity ns name ord (Just val) modul rest
        "module" -> go okGlobal' okLocal' entity ns name ord unit (Just val) rest
        _ -> go okGlobal' okLocal' entity ns name ord unit modul rest

-- | Read one collected gate cell with the old 'atStr' diagnostics.
cellStr :: String -> Maybe JVal -> Either String String
cellStr name Nothing = Left ("missing field: " ++ name)
cellStr _ (Just (JStr t)) = Right t
cellStr name _ = Left ("expected string at " ++ name)

-- | Canonical bounded-nat spelling in one strict pass: at most eleven
-- characters are examined, with the same verdicts as the old
-- @length@\/@all@/lexicographic multi-pass
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
canonicalNat :: String -> Bool
canonicalNat "0" = True
canonicalNat digits@(first : rest)
  | first < '1' || first > '9' = False
  | otherwise = go 1 rest
  where
    go :: Int -> String -> Bool
    go count [] = count <= 10 && (count < 10 || digits <= "2147483647")
    go count (c : cs)
      | c < '0' || c > '9' = False
      | count + 1 > 10 = False
      | otherwise = go (count + 1) cs
canonicalNat [] = False

-- Only value binding identities belong in this arithmetic profile.
-- Reject malformed/extra fields before Gate's intentionally shallow reader,
-- so different ordinals cannot alias and parent fields are never discarded.
gateIdent :: String -> JVal -> Either String Ident
gateIdent ctx val = do
  kvs <- atObj ctx val
  let (okGlobal, okLocal, entityCell, nsCell, nameCell, ordCell, unitCell, moduleCell) =
        collectGateCells kvs
  entity <- cellStr "entity" entityCell
  ns <- cellStr "ns" nsCell
  name <- cellStr "name" nameCell
  if entity == "binding" && ns == "v" && not (null name)
    then Right ()
    else Left ("identity is not a named value binding at " ++ ctx)
  let global = unitCell /= Nothing || moduleCell /= Nothing
  if (if global then okGlobal else okLocal)
    then Right ()
    else Left ("unsupported identity field at " ++ ctx)
  if global
    then do
      u <- cellStr "unit" unitCell
      m <- cellStr "module" moduleCell
      if null u || null m then Left ("empty qualified identity at " ++ ctx) else Right ()
    else case ordCell of
      Nothing -> Left ("local identity has no ord at " ++ ctx)
      Just _ -> Right ()
  case ordCell of
    Nothing -> Right ()
    Just (JNum n) | canonicalNat n -> Right ()
    _ -> Left ("identity ord is not a canonical nat at " ++ ctx)
  case readIdent ctx val of
    Left why -> Left ("identity refused at " ++ ctx ++ ": " ++ why)
    Right ident -> Right ident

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

-- Same byte-identical 64-hex rule in one strict pass instead of the old
-- @length@ plus @all@ scans (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
checkHash :: String -> String -> Either String ()
checkHash ctx text =
  if go 0 text
    then Right ()
    else Left (ctx ++ " is not 64-hex")
  where
    go :: Int -> String -> Bool
    go 64 [] = True
    go count (c : cs)
      | isHexChar c = go (count + 1) cs
      | otherwise = False
    go _ _ = False
    isHexChar c =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

-- ------------------------------------------------------------------
-- Worker gate: selection, fullIdent, closed, reentrant, 2xINT -> INT
-- ------------------------------------------------------------------

-- | Admit the wanted worker from the document and project it to
-- 'MvpSpec'. @docHash@\/@srcHash@ are the hex bindings of the input
-- JSTG document bytes and the compiled source file bytes.
projectEqualWorker :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String MvpSpec
projectEqualWorker want method docHash srcHash doc = do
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
-- Body projection: actual case-on-==# with 1#/DEFAULT arms
-- ------------------------------------------------------------------

-- | Equality remains the original actual primop. The 1# arm is the
-- taken equality branch; DEFAULT is the unequal branch. Formals and
-- validated int literals are the only condition operands. This function
-- never rewrites the document and never invokes the less-than projector.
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
  if (opK, opName) == ("primop", "==#")
    then Right ()
    else Left ("scrutinee is not primop ==#: " ++ opK ++ " " ++ opName)
  scrutArgs <- atArr "args" scrutKvs
  condOps <- case scrutArgs of
    [c0, c1] -> do
      o0 <- condOperand formals c0
      o1 <- condOperand formals c1
      Right (o0, o1)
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
  armThen <- resolveArm formals Map.empty thenRhs
  armElse <- resolveArm formals Map.empty elseRhs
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
  -- One 'partition' pass instead of two comprehensions; tagging still
  -- reports the first bad alternative before any shape refusal, exactly
  -- as the old two-pass split did
  -- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
  case partition fst tagged of
    ([(True, thenRhs)], [(False, elseRhs)]) -> Right (thenRhs, elseRhs)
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
      case Map.lookup (satKey ident) env of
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
  if satIdent `elem` formals || Map.member (satKey satIdent) env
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
  resolveArm formals (Map.insert (satKey satIdent) satArith env) inner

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
  extendLets formals (Map.insert (satKey ident) arith env) rest

satBind :: [Ident] -> SatEnv -> JVal -> Either String (Ident, Arith)
satBind formals env val = do
  kvs <- atObj "arm.binds[]" val
  binderKvs <- atObjKey "binder" kvs
  satIdent <- satBinder binderKvs
  if satIdent `elem` formals || Map.member (satKey satIdent) env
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
  if ident `elem` formals || Map.member (satKey ident) env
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
