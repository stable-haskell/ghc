-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Typed, bounded control-flow lowering for one sized width, not another
-- JSON reader or admission validator. The caller supplies the SAME fully
-- validated/raw-byte-bound AST and document/source digests used for record
-- classification. Hashes are assertions, not semantic proofs. Public AST
-- constructors are checked here.
--
-- Two original sized formals, nested eq/ne/lt/le/gt/ge comparison cases and
-- direct plus/sub/times leaves followed by signed narrowing. Every case has
-- exactly 1#/DEFAULT, no alternative binders, and an unused fresh local Int#
-- case identity. There must be a nested comparison. No application,
-- allocation, call, suspension, or safe point is emitted.
--
-- FACT: primops/vendor/primops.txt.pp:321-326,431-436,541-546 declares the
-- eighteen eq/ne/lt/le/gt/ge Int8#/Int16#/Int32# comparisons as
-- IntN# -> IntN# -> Int#, and lines 288/292/294 (plus the Int16#/Int32#
-- rows) declare plus/sub/times IntN# as IntN# -> IntN# -> IntN#. Existing
-- sized bank values are sign-extended longs; the frozen signed-comparison
-- ABI is lcmp plus ifeq/iflt, and the frozen signed-narrow ABI is the v1.2
-- literal shift pair (x << k) >> k with k = 56/48/32. Each source comparison
-- is normalized only by operand order and arm selection into that frozen
-- vocabulary. No plan opcode, gate, carrier, bank, or Java lowering is added.
--
-- One tree carries exactly one width: the two formals, every comparison, every
-- leaf and the closure result must agree on [int8], [int16] or [int32]. The
-- comparison result, every case binder and every case alt_type stay [int].
-- Operands must be the exact original formals in order; sized literals (which
-- only arrive wrapped in narrow/variable conversions) are outside this slice.
module SizedIntCaseTree (projectSizedIntCaseTreePlan) where

import Control.Monad (unless)
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV12)
import PlanModel

-- A checked tree contains only already-resolved physical operand loads.
-- Literal text and identities cannot change between checking and emission.
data Tree = Leaf [Op] | Branch Bool [Op] Int Tree Tree

-- One width of the sized family. The narrow amount is the v1.2 literal shift
-- count that sign-extends the low 8/16/32 bits of the LONG carrier.
data Width = Width
  { widthRep :: String
  , widthSuffix :: String
  , widthNarrow :: Integer
  }

widths :: [Width]
widths =
  [ Width "int8" "Int8#" 56
  , Width "int16" "Int16#" 48
  , Width "int32" "Int32#" 32
  ]

-- Each source comparison normalizes to the frozen lcmp/iflt/ifeq vocabulary
-- by operand order and arm selection only. eq branches on equality; ne is eq
-- with swapped arms; lt branches on lcmp negativity; ge is lt with swapped
-- arms; gt swaps the operand order; le swaps both order and arms.
data Norm = Norm
  { normSwapLoads :: Bool
  , normUseEq :: Bool
  , normSwapArms :: Bool
  }

comparisonRow :: Width -> String -> Either String Norm
comparisonRow width name =
  maybe (Left "comparison is not an original width eq/ne/lt/le/gt/ge") Right (lookup name table)
  where
    suffix = widthSuffix width
    table =
      [ ("eq" ++ suffix, Norm False True False)
      , ("ne" ++ suffix, Norm False True True)
      , ("lt" ++ suffix, Norm False False False)
      , ("ge" ++ suffix, Norm False False True)
      , ("gt" ++ suffix, Norm True False False)
      , ("le" ++ suffix, Norm True False True)
      ]

leafRow :: Width -> String -> Either String Op
leafRow width name =
  maybe (Left "leaf is not an original width plus/sub/times") Right (lookup name table)
  where
    suffix = widthSuffix width
    table = [("plus" ++ suffix, OLAdd), ("sub" ++ suffix, OLSub), ("times" ++ suffix, OLMul)]

data Progress = Progress
  { nextCase :: Int, seenLocals :: [AstIdent], hasNested :: Bool }

boundedNonempty :: String -> Bool
boundedNonempty [] = False
boundedNonempty value = within 1048576 value
  where
    within :: Int -> [a] -> Bool
    within _ [] = True
    within n (_ : rest) = n > 0 && within (n - 1) rest

ordinal :: Maybe Integer -> Bool
ordinal Nothing = True
ordinal (Just n) = n >= 0 && n <= 2147483647

valueIdent :: Bool -> AstIdent -> Either String ()
valueIdent top ident = do
  unless (identEntity ident == BindingEntity && identNamespace ident == "v"
      && identParent ident == Nothing && boundedNonempty (identName ident)
      && ordinal (identOrdinal ident)) (Left "invalid full value identity")
  if top
    then case (identUnit ident, identModule ident) of
      (Just unit, Just modul) | boundedNonempty unit && boundedNonempty modul -> Right ()
      _ -> Left "top identity is not fully qualified"
    else unless (identUnit ident == Nothing && identModule ident == Nothing
        && identOrdinal ident /= Nothing) (Left "local identity is not ordinal-bearing and unqualified")

localBinder :: [AstRep] -> AstBinder -> Either String AstIdent
localBinder expected binder = do
  valueIdent False (binderIdent binder)
  unless (binderReps binder == expected && binderExported binder == Nothing)
    (Left "local binder must have exactly the expected reps and no exported field")
  Right (binderIdent binder)

widthFromReps :: [AstRep] -> Either String Width
widthFromReps [AstRep rep] = maybe
  (Left "formal reps are not exactly one sized [int8/int16/int32]") Right
  (lookup rep [(widthRep width, width) | width <- widths])
widthFromReps _ = Left "formal reps are not exactly one sized [int8/int16/int32]"

-- Select every possible matching TOP identity, including strings. Do not
-- silently drop a second match or infer an emitted b<label>. This finite
-- selection budget is no narrower than the caller's <=65537 raw-node bound;
-- both each top item and each group binding consume a unit. Exhaustion
-- refuses instead of accepting a prefix, even if a worker was already found.
selectWorker :: WantedWorker -> AstDoc -> Either String (AstBinder, AstRhs)
selectWorker wanted doc = do
  (_, found) <- items 65537 Nothing (astItems doc)
  maybe (Left "wanted worker is absent") Right found
  where
    matches binder = let ident = binderIdent binder in
      identUnit ident == Just (wwUnit wanted) && identModule ident == Just (wwModule wanted)
      && identName ident == wwName wanted && identNamespace ident == wwNs wanted
    add found binder rhs
      | not (matches binder) = Right found
      | otherwise = case (found, rhs) of
          (Nothing, Just body) -> Right (Just (binder, body))
          (Nothing, Nothing) -> Left "wanted top binding is a string, not a closure"
          _ -> Left "wanted full qualified worker is not unique"
    items :: Int -> Maybe (AstBinder, AstRhs) -> [AstItem]
      -> Either String (Int, Maybe (AstBinder, AstRhs))
    items fuel found [] = Right (fuel, found)
    items fuel found (item : rest)
      | fuel <= 0 = Left "typed document selection bound exceeded"
      | otherwise = do
          (remaining, selected) <- case item of
            AstString binder _ -> do
              chosen <- add found binder Nothing
              Right (fuel - 1, chosen)
            AstBindGroup recursive binds -> do
              case (recursive, binds) of
                (_, []) -> Left "empty top binding group"
                (False, [_]) -> Right ()
                (False, _) -> Left "nonrecursive group has more than one binding"
                (True, _) -> Right ()
              bindings (fuel - 1) found binds
          items remaining selected rest
    bindings :: Int -> Maybe (AstBinder, AstRhs) -> [AstBind]
      -> Either String (Int, Maybe (AstBinder, AstRhs))
    bindings fuel found [] = Right (fuel, found)
    bindings fuel found (AstBind binder rhs : rest)
      | fuel <= 0 = Left "typed document selection bound exceeded"
      | otherwise = do
          chosen <- add found binder (Just rhs)
          bindings (fuel - 1) chosen rest

operand :: [AstIdent] -> AstArg -> Either String [Op]
operand formals (AstVar ident) = do
  valueIdent False ident
  case formals of
    [first, second]
      | ident == first -> Right [OLLoad 2]
      | ident == second -> Right [OLLoad 4]
    _ -> Left "operand is not an exact original formal identity"
operand _ _ = Left "operand must be an original formal variable"

binary :: [AstRep] -> [AstIdent] -> AstExpr -> Either String (String, [Op], [Op])
binary expected formals (AstOp (PrimOp name) args reps Nothing) = do
  unless (reps == expected) (Left "operation result reps differ from the expected width")
  (left, right) <- case args of
    [first, second] -> Right (first, second)
    _ -> Left "operation arity is not exactly two"
  firstLoad <- operand formals left
  secondLoad <- operand formals right
  Right (name, firstLoad, secondLoad)
binary _ _ _ = Left "expected a direct primitive operation without result_tycon"

splitAlts :: [AstAlt] -> Either String (AstExpr, AstExpr)
splitAlts [AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes, AstAlt DefaultAlt [] no] = Right (yes, no)
splitAlts [AstAlt DefaultAlt [] no, AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes] = Right (yes, no)
splitAlts _ = Left "case needs exactly an int 1# arm and DEFAULT, with no alternative binders"

-- Each recursive call either finishes a leaf or allocates two labels. The
-- existing 16-label ceiling permits at most seven comparisons, so checking
-- visits at most fifteen tree nodes; malformed/deeper input refuses, never
-- truncates. Case IDs are tracked across BOTH arms, not just the active scope.
checkTree :: Width -> [AstIdent] -> Bool -> Progress -> AstExpr -> Either String (Tree, Progress)
checkTree width formals nested progress (AstCase scrut binder (PrimAlt (AstRep "int")) alternatives) = do
  let index = nextCase progress
  unless (1 + 2 * (index + 1) <= limitMaxLabels) (Left "case-tree label/traversal cap exceeded")
  identity <- localBinder [AstRep "int"] binder
  unless (identity `notElem` seenLocals progress) (Left "case binder collides with an existing full local identity")
  (name, firstLoad, secondLoad) <- binary [AstRep "int"] formals scrut
  normalization <- comparisonRow width name
  let loads = if normSwapLoads normalization then secondLoad ++ firstLoad else firstLoad ++ secondLoad
  (yes, no) <- splitAlts alternatives
  let opened = Progress (index + 1) (identity : seenLocals progress) (nested || hasNested progress)
  (fallTree, afterFall) <- checkTree width formals True opened no
  (takenTree, afterTaken) <- checkTree width formals True afterFall yes
  let (taken, fall) = if normSwapArms normalization then (fallTree, takenTree) else (takenTree, fallTree)
  Right (Branch (normUseEq normalization) loads index taken fall, afterTaken)
checkTree _ _ _ _ (AstCase _ _ _ _) = Left "case alt_type must be primitive int"
checkTree width formals _ progress expression = do
  (name, firstLoad, secondLoad) <- binary [AstRep (widthRep width)] formals expression
  physical <- leafRow width name
  let narrow = widthNarrow width
  Right (Leaf (firstLoad ++ secondLoad ++ [physical, OLdcInt narrow, OLShl, OLdcInt narrow, OLShr, OLStore 6]), progress)

emitTree :: Tree -> [Op]
emitTree (Leaf code) = code
emitTree (Branch equality loads index yes no) =
  let taken = "case_taken_" ++ show index
      join = "case_join_" ++ show index
      branch = if equality then OIfeq else OIflt
  in loads ++ [OLCmp, branch taken]
     ++ emitTree no ++ [OGoto join, OLabel taken [0, 1, 2, 4]]
     ++ emitTree yes ++ [OLabel join [0, 1, 2, 4, 6]]

-- | Existing v1 block ABI only. No hash computation, target discovery,
-- source rewriting, schema admission, recursion or runtime fallback lives here.
projectSizedIntCaseTreePlan :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectSizedIntCaseTreePlan wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admission <- emitAdmissionV12 worker docHash sourceHash
  unless (wwNs wanted == "v") (Left "wanted namespace is not v")
  unless (astVersion doc == "2.2-draft" && boundedNonempty (astUnit doc)
      && boundedNonempty (astModule doc)) (Left "typed document header is not current complete 2.2")
  unless (msBankX method == 0 && msBankY method == 1) (Left "argument banks must be exactly (0,1)")
  case msName method of
    'b' : digits | not (null digits) && length (take 11 digits) <= 10
      && all (\c -> c >= '0' && c <= '9') digits
      && (digits == "0" || take 1 digits /= "0")
      && (length digits < 10 || digits <= "2147483647") -> Right ()
    _ -> Left "method name must be canonical b<label>"
  (top, rhs) <- selectWorker wanted doc
  valueIdent True (binderIdent top)
  unless (binderReps top == [AstRep "lifted"] && binderExported top /= Nothing)
    (Left "top closure binder must be exported-present with [lifted] reps")
  (width, formals, body) <- case rhs of
    AstClosure "reentrant" ccs [] args expression (Just resultReps) Nothing
      | ccs `elem` ["current", "dont-care", "caf", "singleton"] -> do
          (found, identities) <- case args of
            [first, second] -> do
              firstWidth <- widthFromReps (binderReps first)
              secondWidth <- widthFromReps (binderReps second)
              unless (widthRep firstWidth == widthRep secondWidth) (Left "formal widths differ")
              left <- localBinder [AstRep (widthRep firstWidth)] first
              right <- localBinder [AstRep (widthRep firstWidth)] second
              unless (left /= right) (Left "formal identities are not distinct")
              Right (firstWidth, [left, right])
            _ -> Left "worker needs exactly two original sized formals"
          unless (resultReps == [AstRep (widthRep found)])
            (Left "closure result reps must match the formal width")
          Right (found, identities, expression)
    _ -> Left "worker must be a closed reentrant sized closure with no dead_end"
  (tree, progress) <- checkTree width formals False (Progress 0 formals False) body
  unless (hasNested progress) (Left "case tree has no nested comparison; old lanes remain disjoint")
  let readBank bank slot = [OALoad 1, OGetField, OLdcInt bank, OLALoad, OLStore slot]
      code = [OLabel "entry" [0, 1]] ++ readBank 0 2 ++ readBank 1 4 ++ emitTree tree
        ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
  unless (length code <= limitMaxInstructions) (Left "case-tree instruction cap exceeded")
  let plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash exactReserved
        [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong] code admission
  validatePlan plan
  Right plan
