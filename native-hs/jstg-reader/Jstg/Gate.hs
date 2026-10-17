-- SPDX-License-Identifier: Apache-2.0
-- | Strict structural gate for the raw-@Int#@ @+#-1@ worker.
--
-- Operates on the ORIGINAL 'JVal' body (never on 'Jstg.Model' shape
-- summaries): the lowerer must consume typed bodies, operand IDs and
-- literals through this gate. Name\/primop\/arity matching alone never
-- authorizes emission: every structural check below must hold, else
-- the worker is refused (refuse-not-widen).
--
-- Reference shape: the captured O1 @$wplusOne@ binding of the scalar
-- @plusOne@ fixture (see @GateCheck@ for the bound path). An @REF@-typed
-- input model is out of scope: @Param@ inputs are raw unboxed @I64@.
--
-- Identity discipline: variable identity is the FULL six-field ident
-- record (entity, module, name, ns, unit, ord). Comparing only the
-- short name and ordinal is NOT sufficient: a same-short-name
-- different-module (or otherwise different-field) decoy must refuse.
module Jstg.Gate
  ( Ident (..)
  , readIdent
  , requirePlusOneWorker
  , checkVarRef
  , checkUpdateReentrant
  ) where

import Jstg.Json (JVal (..))

type Refusal = String

-- | Full variable identity record. Every field is optional at the
-- JSON level (argument and operand ids in the captured fixture carry
-- no @module@\/@unit@): a missing field is 'Nothing', and equality
-- requires ALL SIX fields to agree, so a decoy that adds, drops, or
-- changes any field refuses.
data Ident = Ident
  { identEntity :: Maybe String
  , identModule :: Maybe String
  , identName :: Maybe String
  , identNs :: Maybe String
  , identUnit :: Maybe String
  , identOrd :: Maybe String
  }
  deriving (Eq, Show)

-- | Read the six identity fields of an @id@ (or @var@) object.
-- Missing fields become 'Nothing'. @ord@ accepts a JSON number
-- (kept as raw text) or a string.
readIdent :: String -> JVal -> Either Refusal Ident
readIdent where_ val = do
  kvs <- asObjAt where_ val
  entity <- optStr "entity" kvs
  modul <- optStr "module" kvs
  name <- optStr "name" kvs
  ns <- optStr "ns" kvs
  unit <- optStr "unit" kvs
  ord <- optOrd "ord" kvs
  Right (Ident entity modul name ns unit ord)
  where
    optStr field flds =
      case lookup field flds of
        Nothing -> Right Nothing
        Just (JStr t) -> Right (Just t)
        Just _ -> Left ("expected string at " ++ where_ ++ "." ++ field)
    optOrd field flds =
      case lookup field flds of
        Nothing -> Right Nothing
        Just (JNum t) -> Right (Just t)
        Just (JStr t) -> Right (Just t)
        Just _ -> Left ("expected number at " ++ where_ ++ "." ++ field)

-- | Strictly match one @$wplusOne@-shaped binding value: a @closure@
-- RHS taking exactly one @int@ argument and returning @int@, whose body
-- is exactly @op primop +#@ applied to the argument variable and the
-- @int@ literal @1@, with no free variables and a @reentrant@ update
-- mode.
requirePlusOneWorker :: JVal -> Either Refusal ()
requirePlusOneWorker val = do
  entry <- asObj val "binding"
  binder <- key "binder" entry >>= asObjAt "binder"
  ident <- key "id" binder >>= asObjAt "binder.id"
  _name <- key "name" ident >>= asStrAt "binder.id.name"
  rhs <- key "rhs" entry >>= asObjAt "rhs"
  kind <- key "kind" rhs >>= asStrAt "rhs.kind"
  if kind /= "closure"
    then Left ("rhs.kind is not closure: " ++ kind)
    else Right ()
  checkUpdateReentrant (JObj rhs)
  args <- key "args" rhs >>= asArrAt "rhs.args"
  argIdent <- case args of
    [only] -> do
      arg <- asObjAt "rhs.args[0]" only
      reps <- key "reps" arg >>= asArrAt "rhs.args[0].reps"
      repStrs <- mapM asStr reps
      if repStrs /= ["int"]
        then Left "rhs.args[0].reps is not [int]"
        else Right ()
      aid <- key "id" arg
      readIdent "rhs.args[0].id" aid
    _ -> Left ("rhs.args arity is not 1: " ++ show (length args))
  typeReps <- key "type_reps" rhs >>= asArrAt "rhs.type_reps"
  typeRepStrs <- mapM asStr typeReps
  if typeRepStrs /= ["int"]
    then Left "rhs.type_reps is not [int]"
    else Right ()
  free <- key "free" rhs >>= asArrAt "rhs.free"
  if null free
    then Right ()
    else Left "rhs.free is not empty"
  body <- key "body" rhs >>= asObjAt "rhs.body"
  etag <- key "e" body >>= asStrAt "rhs.body.e"
  if etag /= "op"
    then Left ("rhs.body.e is not op: " ++ etag)
    else Right ()
  op <- key "op" body >>= asObjAt "rhs.body.op"
  opK <- key "k" op >>= asStrAt "rhs.body.op.k"
  opName <- key "name" op >>= asStrAt "rhs.body.op.name"
  if opK /= "primop" || opName /= "+#"
    then Left ("rhs.body.op is not primop +#: " ++ opK ++ " " ++ opName)
    else Right ()
  bargs <- key "args" body >>= asArrAt "rhs.body.args"
  case bargs of
    [vArg, lArg] -> do
      checkVarRef vArg argIdent
      checkLitOne lArg
    _ -> Left ("rhs.body.args arity is not 2: " ++ show (length bargs))
  resultReps <- key "result_reps" body >>= asArrAt "rhs.body.result_reps"
  resultRepStrs <- mapM asStr resultReps
  if resultRepStrs /= ["int"]
    then Left "rhs.body.result_reps is not [int]"
    else Right ()

-- | The operand must be the argument variable itself: the full
-- six-field ident records of the operand @var@ and the argument @id@
-- must agree exactly. @x+x@, a wrong reference, a constant in this
-- slot, or a same-short-name decoy carrying a different module (or
-- any other differing field) refuses.
checkVarRef :: JVal -> Ident -> Either Refusal ()
checkVarRef val argIdent = do
  vo <- asObjAt "rhs.body.args[0]" val
  varVal <- key "var" vo
  varIdent <- readIdent "rhs.body.args[0].var" varVal
  if varIdent == argIdent
    then Right ()
    else Left ("rhs.body.args[0] is not the argument variable: "
               ++ show varIdent ++ " /= " ++ show argIdent)

-- | The RHS update mode must be exactly @reentrant@: @single-shot@,
-- @updatable@, a missing mode, or any other value refuses.
checkUpdateReentrant :: JVal -> Either Refusal ()
checkUpdateReentrant val = do
  kvs <- asObjAt "rhs" val
  upd <- key "update" kvs
  case upd of
    JStr mode
      | mode == "reentrant" -> Right ()
      | otherwise -> Left ("rhs.update is not reentrant: " ++ mode)
    _ -> Left "rhs.update is not a string"

-- | The second operand must be exactly the @int@ literal @1@: @x-1@
-- (different op, caught above), @x+2@, or a non-number refuses.
checkLitOne :: JVal -> Either Refusal ()
checkLitOne val = do
  lo <- asObjAt "rhs.body.args[1]" val
  lit <- key "lit" lo >>= asObjAt "rhs.body.args[1].lit"
  ltag <- key "l" lit >>= asStrAt "rhs.body.args[1].lit.l"
  ltype <- key "type" lit >>= asStrAt "rhs.body.args[1].lit.type"
  lvalue <- key "value" lit >>= asStrAt "rhs.body.args[1].lit.value"
  if ltag == "number" && ltype == "int" && lvalue == "1"
    then Right ()
    else Left ("rhs.body.args[1] is not int literal 1: "
               ++ ltag ++ "/" ++ ltype ++ "/" ++ lvalue)

asObj :: JVal -> String -> Either Refusal [(String, JVal)]
asObj (JObj kvs) _ = Right kvs
asObj _ where_ = Left ("expected object at " ++ where_)

asObjAt :: String -> JVal -> Either Refusal [(String, JVal)]
asObjAt = flip asObj

asArrAt :: String -> JVal -> Either Refusal [JVal]
asArrAt _ (JArr vs) = Right vs
asArrAt where_ _ = Left ("expected array at " ++ where_)

asStrAt :: String -> JVal -> Either Refusal String
asStrAt _ (JStr t) = Right t
asStrAt where_ _ = Left ("expected string at " ++ where_)

asStr :: JVal -> Either Refusal String
asStr (JStr t) = Right t
asStr _ = Left "expected string"

key :: String -> [(String, JVal)] -> Either Refusal JVal
key name kvs =
  case lookup name kvs of
    Just v -> Right v
    Nothing -> Left ("missing field: " ++ name)
