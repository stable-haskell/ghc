-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Typed, bounded lowering of unsigned nested sized-word bit case trees over
-- the existing v1.1 ABI. Bit-only companion of the accepted sized-word
-- ARITHMETIC lane (SizedWordCaseTree): leaves here are direct bitwise
-- operations only, never plus/sub/times. The arithmetic lane and its v1.1
-- gate are unchanged.
--
-- The caller supplies the same fully validated, raw-byte-bound AstDoc and
-- source/document digests used by record classification. Hash arguments are
-- caller assertions, not validation or semantic proofs. No JSON decoder, raw
-- object traversal, second admission pipeline, Java emitter decision, runtime
-- call, or fallback lives in this projector.
--
-- Pinned primops.txt.pp rows 363/366/369, 473/476/479 and 583/586/589 declare
-- and/or/xorWord8#/Word16#/Word32# as narrow-to-narrow operations, and rows
-- 380/384, 490/494 and 600/604 declare eq/ltWord8#/Word16#/Word32# with two
-- narrow arguments and an Int# result. There are no andWord64#-style names
-- (Word64 uses and64#/or64#/xor64#) and no same-named Int# bit primops, so
-- only the nine sized names above are admitted. The frozen SizedFamily ABI
-- carries zero-extended LONG values in [0,255]/[0,65535]/[0,4294967295]:
-- ordinary signed lcmp implements their unsigned order directly, so
-- comparisons load unbiased. Bitwise AND/OR/XOR of in-range operands stays
-- in range; the existing v1.1 OLAnd mask still narrows each leaf explicitly,
-- restoring the unsigned range after the LONG operation.
--
-- Admit one closed reentrant lifted top-level worker with two distinct
-- ordinal-bearing local formals sharing one narrow width, in original order,
-- and a nested tree of direct ltWordN#/eqWordN# tests over exactly those
-- formals (closure and scrutinee result reps [int]). Each case has exactly the
-- int 1# and DEFAULT arms in either order, no binders, a primitive-int
-- alt_type, and a globally fresh Int# case identity. Leaves are direct
-- and/or/xorWordN# over the exact ordered formals with [wordN] results.
-- Literals, conversions, captures, permutations, repeated operands, mixed
-- widths, arithmetic leaves, ordered/gt-style comparisons and non-case bodies
-- refuse. The complete bounded forward-only v1.1 method explicitly owns
-- word-bank traffic, long locals, branch arms, empty joins and RETURN2. No
-- Java-side lowering decision, new opcode/gate/carrier or runtime operation
-- is added.
module SizedWordBitCaseTree (projectSizedWordBitCaseTreePlan) where

import Control.Monad (unless)
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV11)
import PlanModel

-- A checked tree contains only already-resolved physical operand code.
data Tree = Leaf [Op] | Branch Bool [Op] Int Tree Tree

data Progress = Progress
  { nextCase :: Int
  , seenLocals :: [AstIdent]
  , caseBinders :: [AstIdent]
  , hasNested :: Bool
  }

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
      && ordinal (identOrdinal ident)) (Left "invalid value identity")
  if top
    then case (identUnit ident, identModule ident) of
      (Just unit, Just modul) | boundedNonempty unit && boundedNonempty modul -> Right ()
      _ -> Left "top identity is not fully qualified"
    else unless (identUnit ident == Nothing && identModule ident == Nothing
        && identOrdinal ident /= Nothing) (Left "local identity is not ordinal-bearing and unqualified")

localBinder :: String -> AstBinder -> Either String AstIdent
localBinder rep binder = do
  valueIdent False (binderIdent binder)
  unless (binderReps binder == [AstRep rep] && binderExported binder == Nothing)
    (Left ("local binder must have exactly [" ++ rep ++ "] reps and no exported field"))
  Right (binderIdent binder)

-- Count every item and bind, including matching strings. A wanted string,
-- duplicate worker, or exhausted bounded traversal refuses instead of
-- silently choosing the first matching closure.
selectWorker :: WantedWorker -> AstDoc -> Either String (AstBinder, AstRhs)
selectWorker wanted doc = do
  (_, found) <- items 65537 Nothing (astItems doc)
  maybe (Left "wanted worker is absent") Right found
  where
    matches binder = let ident = binderIdent binder in
      identUnit ident == Just (wwUnit wanted)
      && identModule ident == Just (wwModule wanted)
      && identName ident == wwName wanted
      && identNamespace ident == wwNs wanted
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

-- One narrow width per worker: both formals share it, and every admitted
-- operation below must belong to its row. Mixing widths refuses.
widthMask :: String -> Maybe Integer
widthMask rep = lookup rep [("word8", 255), ("word16", 65535), ("word32", 4294967295)]

-- Admitted scrutinee comparisons: unsigned lt/eq per width. Ordered gt-style
-- and ne comparisons are deliberately NOT admitted here.
comparisonOp :: String -> String -> Maybe Bool
comparisonOp rep name = lookup (rep, name)
  [ (("word8", "ltWord8#"), False)
  , (("word8", "eqWord8#"), True)
  , (("word16", "ltWord16#"), False)
  , (("word16", "eqWord16#"), True)
  , (("word32", "ltWord32#"), False)
  , (("word32", "eqWord32#"), True)
  ]

-- Admitted bitwise leaves: AND/OR/XOR of in-range narrow operands stays in
-- range; the v1.1 mask then narrows explicitly. Arithmetic plus/sub/times,
-- Word# and#/or#/xor#, and crossed-width names are NOT admitted here, so the
-- arithmetic lane stays disjoint.
leafOp :: String -> String -> Maybe Op
leafOp rep name = lookup (rep, name)
  [ (("word8", "andWord8#"), OLAnd)
  , (("word8", "orWord8#"), OLOr)
  , (("word8", "xorWord8#"), OLXor)
  , (("word16", "andWord16#"), OLAnd)
  , (("word16", "orWord16#"), OLOr)
  , (("word16", "xorWord16#"), OLXor)
  , (("word32", "andWord32#"), OLAnd)
  , (("word32", "orWord32#"), OLOr)
  , (("word32", "xorWord32#"), OLXor)
  ]

-- Operands are the exact ordered formals in position: the first argument is
-- the first formal and the second argument is the second formal. Swaps,
-- repeats, literals, and Int# case binders refuse here, never coerce.
orderedLoads :: (AstIdent, AstIdent) -> [AstIdent] -> [AstArg] -> Either String [Op]
orderedLoads (first, second) binders args = case args of
  [AstVar left, AstVar right] -> do
    valueIdent False left
    valueIdent False right
    unless (left `notElem` binders)
      (Left "operand uses an Int# case binder as a narrow operand")
    unless (right `notElem` binders)
      (Left "operand uses an Int# case binder as a narrow operand")
    unless (left == first && right == second)
      (Left "operands are not the exact ordered formals")
    Right [OLLoad 2, OLLoad 4]
  _ -> Left "operation arity is not exactly two ordered formal vars"

-- Project one unsigned scrutinee to direct unbiased condition loads plus
-- whether the source 1# arm is the branch-taken arm: OIflt for lt, OIfeq
-- for eq. Zero-extended carriers need no Word64-style bias.
comparison :: String -> (AstIdent, AstIdent) -> [AstIdent] -> AstExpr -> Either String (Bool, [Op])
comparison rep formals binders (AstOp (PrimOp name) args reps Nothing) = do
  unless (reps == [AstRep "int"]) (Left "comparison result reps must be [int]")
  equality <- maybe
    (Left ("scrutinee is not an admitted comparison of this width: " ++ name))
    Right (comparisonOp rep name)
  loads <- orderedLoads formals binders args
  Right (equality, loads)
comparison _ _ _ _ = Left "expected a direct comparison primop without result_tycon"

-- Project one direct narrow bitwise leaf over the exact ordered formals,
-- narrowed explicitly to the unsigned range. The Int# case binder is refused
-- as an operand here, never coerced.
leaf :: String -> Integer -> (AstIdent, AstIdent) -> [AstIdent] -> AstExpr -> Either String [Op]
leaf rep mask formals binders (AstOp (PrimOp name) args reps Nothing) = do
  unless (reps == [AstRep rep]) (Left "leaf result reps must be exactly the narrow width")
  physical <- maybe
    (Left ("leaf is not an admitted bitwise op of this width: " ++ name))
    Right (leafOp rep name)
  loads <- orderedLoads formals binders args
  Right (loads ++ [physical, OLdcLong mask, OLAnd, OLStore 6])
leaf _ _ _ _ _ = Left "case arm must be a direct narrow bitwise operation"

-- Split the alternative list into the int 1# (taken) and DEFAULT (fall)
-- right-hand sides. Exactly one of each is required, in either order.
splitAlts :: [AstAlt] -> Either String (AstExpr, AstExpr)
splitAlts [AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes, AstAlt DefaultAlt [] no] = Right (yes, no)
splitAlts [AstAlt DefaultAlt [] no, AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes] = Right (yes, no)
splitAlts _ = Left "case needs exactly an int 1# arm and DEFAULT, with no alternative binders"

checkTree :: String -> Integer -> (AstIdent, AstIdent) -> Bool -> Progress -> AstExpr -> Either String (Tree, Progress)
checkTree rep mask formals nested progress (AstCase scrut binder (PrimAlt (AstRep "int")) alternatives) = do
  let index = nextCase progress
  unless (1 + 2 * (index + 1) <= limitMaxLabels)
    (Left "case-tree label/traversal cap exceeded")
  identity <- localBinder "int" binder
  unless (identity `notElem` seenLocals progress)
    (Left "case binder collides with an existing full local identity")
  (equality, loads) <- comparison rep formals (caseBinders progress) scrut
  (yes, no) <- splitAlts alternatives
  let opened = Progress (index + 1) (identity : seenLocals progress)
        (identity : caseBinders progress) (nested || hasNested progress)
  (fallTree, afterFall) <- checkTree rep mask formals True opened no
  (takenTree, afterTaken) <- checkTree rep mask formals True afterFall yes
  Right (Branch equality loads index takenTree fallTree, afterTaken)
checkTree _ _ _ _ _ (AstCase _ _ _ _) = Left "case alt_type must be primitive int"
checkTree rep mask formals _ progress expression = do
  code <- leaf rep mask formals (caseBinders progress) expression
  Right (Leaf code, progress)

emitTree :: Tree -> [Op]
emitTree (Leaf code) = code
emitTree (Branch equality loads index yes no) =
  let taken = "case_taken_" ++ show index
      join = "case_join_" ++ show index
      branch = if equality then OIfeq else OIflt
  in loads ++ [OLCmp, branch taken]
     ++ emitTree no ++ [OGoto join, OLabel taken [0, 1, 2, 4]]
     ++ emitTree yes ++ [OLabel join [0, 1, 2, 4, 6]]

canonicalMethodName :: String -> Bool
canonicalMethodName ('b' : digits) = not (null digits) && length (take 11 digits) <= 10
  && all (\c -> c >= '0' && c <= '9') digits
  && (digits == "0" || take 1 digits /= "0")
  && (length digits < 10 || digits <= "2147483647")
canonicalMethodName _ = False

-- | Pure source admission and whole-method emission. Validation/hash binding
-- remain caller responsibilities; the unchanged PlanModel validates the ABI.
projectSizedWordBitCaseTreePlan :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectSizedWordBitCaseTreePlan wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admission <- emitAdmissionV11 worker docHash sourceHash
  unless (wwNs wanted == "v") (Left "wanted namespace is not v")
  unless (astVersion doc == "2.2-draft" && boundedNonempty (astUnit doc)
      && boundedNonempty (astModule doc)) (Left "typed document header is not current complete 2.2")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "two narrow-word argument banks must be exactly (0,1)")
  unless (canonicalMethodName (msName method)) (Left "method name must be canonical b<label>")
  (top, rhs) <- selectWorker wanted doc
  valueIdent True (binderIdent top)
  unless (binderReps top == [AstRep "lifted"] && binderExported top /= Nothing)
    (Left "top closure binder must be exported-present with [lifted] reps")
  (formals, rep, mask, body) <- case rhs of
    AstClosure "reentrant" ccs [] args expression (Just [AstRep rep]) Nothing
      | ccs `elem` ["current", "dont-care", "caf", "singleton"] -> do
          width <- maybe (Left ("worker formal rep is not a narrow word: " ++ rep))
            Right (widthMask rep)
          identities <- case args of
            [first, second] -> do
              left <- localBinder rep first
              right <- localBinder rep second
              unless (left /= right) (Left "formal identities are not distinct")
              Right (left, right)
            _ -> Left "worker needs exactly two original narrow-word formals"
          Right (identities, rep, width, expression)
    _ -> Left "worker must be a closed reentrant narrow-word closure with no dead_end"
  (tree, progress) <- checkTree rep mask formals False
    (Progress 0 [fst formals, snd formals] [] False) body
  unless (hasNested progress) (Left "case tree must contain a nested comparison")
  let readBank bank slot = [OALoad 1, OGetField, OLdcInt bank, OLALoad, OLStore slot]
      code = [OLabel "entry" [0, 1]] ++ readBank 0 2 ++ readBank 1 4
        ++ emitTree tree
        ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
  unless (length code <= limitMaxInstructions) (Left "case-tree instruction cap exceeded")
  let plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code admission
  validatePlan plan
  Right plan
