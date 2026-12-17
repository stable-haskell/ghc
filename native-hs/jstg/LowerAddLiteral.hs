-- SPDX-License-Identifier: Apache-2.0
-- | Raw-@Int#@ worker lowerer for a general in-range literal operand.
--
-- Takes a worker @JVal@ binding value, runs a strict structural gate
-- (mirroring 'Jstg.Gate.requirePlusOneWorker' guard-for-guard: closure
-- RHS, @reentrant@ update, closed, exactly one raw-@int@ formal whose
-- full six-field ident the first operand must equal, bare
-- @primop +#@ body returning @int@) FIRST, and ONLY on success emits
-- the worker in exactly the frozen IrV0 node vocabulary
-- (@Param 0@, @ConstI64 n@, @PrimAddInt(0,1)@), where @n@ is the
-- accepted literal carried into @ConstI64@.
--
-- Any gate failure returns the refusal string and emits NOTHING.
-- Refusal classes carry distinct messages: literal-shape/range
-- failures name @rhs.body.args[1].lit@, operand-identity failures
-- name @rhs.body.args[0]@, and worker-shape failures name the
-- offending @rhs@ site. The strict @+#-1@ path, oracles, and shared
-- files are untouched: this module only reads through the exported
-- 'Jstg.Gate' guards and the existing 'Lowerer' node vocabulary.
module LowerAddLiteral
  ( lowerAddLiteralWorker
  , requireAddLiteralWorker
  , checkLitInt64
  , int64Min
  , int64Max
  ) where

import Data.Char (isDigit)
import Jstg.Gate (checkUpdateReentrant, checkVarRef, readIdent)
import Jstg.Json (JVal (..))
import Lowerer (IrNode (..))

-- | Smallest @int64@ value a @ConstI64@ immediate may carry.
int64Min :: Integer
int64Min = -9223372036854775808

-- | Largest @int64@ value a @ConstI64@ immediate may carry.
int64Max :: Integer
int64Max = 9223372036854775807

-- | Gate first, emit only on success. @Left@ carries the refusal
-- reason and emits nothing; @Right@ is always exactly the three-node
-- @x +# n@ worker with the accepted literal in @ConstI64@.
lowerAddLiteralWorker :: JVal -> Either String [IrNode]
lowerAddLiteralWorker val =
  case requireAddLiteralWorker val of
    Left why -> Left why
    Right n -> Right [Param 0, ConstI64 n, PrimAddInt 0 1]

-- | Strictly match one raw-@Int#@ @+#-literal@ binding value: a
-- @closure@ RHS taking exactly one @int@ argument and returning
-- @int@, whose body is exactly @op primop +#@ applied to the argument
-- variable and one canonical in-range @int@ literal, with no free
-- variables and a @reentrant@ update mode. @Right@ carries the
-- accepted literal value.
requireAddLiteralWorker :: JVal -> Either String Integer
requireAddLiteralWorker val = do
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
  n <- case bargs of
    [vArg, lArg] -> checkVarRef vArg argIdent >> checkLitInt64 lArg
    _ -> Left ("rhs.body.args arity is not 2: " ++ show (length bargs))
  resultReps <- key "result_reps" body >>= asArrAt "rhs.body.result_reps"
  resultRepStrs <- mapM asStr resultReps
  if resultRepStrs /= ["int"]
    then Left "rhs.body.result_reps is not [int]"
    else Right n

-- | The second operand must be one canonical in-range @int@ literal:
-- @l@ is @number@, @type@ is @int@, and @value@ is canonical decimal
-- @int64@ text (optional single leading @-@, no @+@, no leading
-- zeros, no whitespace or fraction/exponent, @-0@ rejected) denoting
-- a value in [@int64Min@, @int64Max@]. Out-of-range, non-canonical,
-- mistyped, or misshapen literals refuse with distinct messages.
checkLitInt64 :: JVal -> Either String Integer
checkLitInt64 val = do
  lo <- asObjAt "rhs.body.args[1]" val
  lit <- key "lit" lo >>= asObjAt "rhs.body.args[1].lit"
  ltag <- key "l" lit >>= asStrAt "rhs.body.args[1].lit.l"
  ltype <- key "type" lit >>= asStrAt "rhs.body.args[1].lit.type"
  if ltag /= "number" || ltype /= "int"
    then Left ("rhs.body.args[1].lit is not an int number literal: "
               ++ ltag ++ "/" ++ ltype)
    else Right ()
  lvalue <- key "value" lit >>= asStrAt "rhs.body.args[1].lit.value"
  parseCanonicalInt64 lvalue

-- | Parse canonical decimal @int64@ text. Anything else refuses:
-- empty text, a bare sign, @+@, leading zeros, non-digits, @-0@,
-- and values outside [@int64Min@, @int64Max@] each refuse.
parseCanonicalInt64 :: String -> Either String Integer
parseCanonicalInt64 text =
  let (neg, digs) = case text of
        ('-' : rest) -> (True, rest)
        _ -> (False, text)
  in if null digs || any (not . isDigit) digs
       then Left ("rhs.body.args[1].lit.value is not canonical int64 text: "
                  ++ text)
       else case digs of
         -- Total guarded-head: two-or-more chars starting in '0'.
         -- Same accept set as the length/head form, no partial use.
         '0' : _ : _ ->
           Left ("rhs.body.args[1].lit.value has leading zeros: " ++ text)
         _ | length digs > 19 ->
           -- Canonical magnitude with >19 digits exceeds every int64
           -- magnitude (max 9223372036854775808); refuse before folding
           -- an unbounded digit string into a huge 'Integer'.
           Left ("rhs.body.args[1].lit.value out of int64 range: " ++ text)
         _ ->
          let mag = parseMag 0 digs
              val = if neg then negate mag else mag
          in if neg && mag == 0
               then Left ("rhs.body.args[1].lit.value is not canonical int64 text: "
                          ++ text)
               else if val < int64Min || val > int64Max
                 then Left ("rhs.body.args[1].lit.value out of int64 range: "
                            ++ text)
                 else Right val

-- | Total strict decimal magnitude (replaces 'foldl' digit accumulation).
-- Explicit '[]' / '(:)' recursion with identical values on every input.
parseMag :: Integer -> String -> Integer
parseMag acc [] = acc
parseMag acc (c : cs) =
  let acc' = acc * 10 + toInteger (fromEnum c - fromEnum '0')
  in acc' `seq` parseMag acc' cs

asObj :: JVal -> String -> Either String [(String, JVal)]
asObj (JObj kvs) _ = Right kvs
asObj _ where_ = Left ("expected object at " ++ where_)

asObjAt :: String -> JVal -> Either String [(String, JVal)]
asObjAt = flip asObj

asArrAt :: String -> JVal -> Either String [JVal]
asArrAt _ (JArr vs) = Right vs
asArrAt where_ _ = Left ("expected array at " ++ where_)

asStrAt :: String -> JVal -> Either String String
asStrAt _ (JStr t) = Right t
asStrAt where_ _ = Left ("expected string at " ++ where_)

asStr :: JVal -> Either String String
asStr (JStr t) = Right t
asStr _ = Left "expected string"

key :: String -> [(String, JVal)] -> Either String JVal
key name kvs =
  case lookup name kvs of
    Just v -> Right v
    Nothing -> Left ("missing field: " ++ name)
