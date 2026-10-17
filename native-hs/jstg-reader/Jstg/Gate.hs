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
module Jstg.Gate
  ( requirePlusOneWorker
  ) where

import Jstg.Json (JVal (..))

type Refusal = String

-- | Strictly match one @$wplusOne@-shaped binding value: a @closure@
-- RHS taking exactly one @int@ argument and returning @int@, whose body
-- is exactly @op primop +#@ applied to the argument variable and the
-- @int@ literal @1@, with no free variables.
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
  args <- key "args" rhs >>= asArrAt "rhs.args"
  (argName, argOrd) <- case args of
    [only] -> do
      arg <- asObjAt "rhs.args[0]" only
      reps <- key "reps" arg >>= asArrAt "rhs.args[0].reps"
      repStrs <- mapM asStr reps
      if repStrs /= ["int"]
        then Left "rhs.args[0].reps is not [int]"
        else Right ()
      aid <- key "id" arg >>= asObjAt "rhs.args[0].id"
      aname <- key "name" aid >>= asStrAt "rhs.args[0].id.name"
      aord <- key "ord" aid >>= asNumAt "rhs.args[0].id.ord"
      Right (aname, aord)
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
      checkVarRef vArg argName argOrd
      checkLitOne lArg
    _ -> Left ("rhs.body.args arity is not 2: " ++ show (length bargs))
  resultReps <- key "result_reps" body >>= asArrAt "rhs.body.result_reps"
  resultRepStrs <- mapM asStr resultReps
  if resultRepStrs /= ["int"]
    then Left "rhs.body.result_reps is not [int]"
    else Right ()

-- | The operand must be the argument variable itself (same name and
-- ordinal): @x+x@, a wrong reference, or a constant in this slot
-- refuses.
checkVarRef :: JVal -> String -> String -> Either Refusal ()
checkVarRef val argName argOrd = do
  vo <- asObjAt "rhs.body.args[0]" val
  var <- key "var" vo >>= asObjAt "rhs.body.args[0].var"
  vname <- key "name" var >>= asStrAt "rhs.body.args[0].var.name"
  vord <- key "ord" var >>= asNumAt "rhs.body.args[0].var.ord"
  if vname == argName && vord == argOrd
    then Right ()
    else Left ("rhs.body.args[0] is not the argument variable: "
               ++ vname ++ " ord " ++ vord)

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
asObjAt where_ = flip asObj where_

asArrAt :: String -> JVal -> Either Refusal [JVal]
asArrAt where_ (JArr vs) = Right vs
asArrAt where_ _ = Left ("expected array at " ++ where_)

asStrAt :: String -> JVal -> Either Refusal String
asStrAt where_ (JStr t) = Right t
asStrAt where_ _ = Left ("expected string at " ++ where_)

asStr :: JVal -> Either Refusal String
asStr (JStr t) = Right t
asStr _ = Left "expected string"

asNumAt :: String -> JVal -> Either Refusal String
asNumAt where_ (JNum t) = Right t
asNumAt where_ _ = Left ("expected number at " ++ where_)

key :: String -> [(String, JVal)] -> Either Refusal JVal
key name kvs =
  case lookup name kvs of
    Just v -> Right v
    Nothing -> Left ("missing field: " ++ name)
