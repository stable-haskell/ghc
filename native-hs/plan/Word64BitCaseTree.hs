-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Typed, bounded control-flow lowering, not another JSON reader or admission
-- validator. The caller supplies the SAME fully validated/raw-byte-bound AST
-- and document/source digests used for record classification. Hashes are
-- assertions, not semantic proofs. Public AST constructors are checked here.
--
-- Two original Word64# formals, ltWord64#/eqWord64# case trees and direct
-- and64#/or64#/xor64# leaves. Every case has exactly 1#/DEFAULT,
-- no alternative binders, and an unused fresh local Int# case identity. There
-- must be a nested comparison. No application, allocation, call, suspension,
-- or safe point is emitted.
--
-- Pin: GHC primops declare the binary Word64# bit operations
-- and64#/or64#/xor64#. The selected profile has 64-bit Word64#
-- carried unchanged in LONG locals/Fiber.w. Every leaf must be bitwise:
-- all-arithmetic and mixed trees refuse. The existing arithmetic
-- Word64CaseTree lane and its v1 gate are unchanged. Unsigned less-than
-- biases both operands by XOR with signed minBound before lcmp, exactly as
-- the WordBitCaseTree precedent does; equality uses unbiased lcmp. Canonical
-- word64 literals/original formal operands retain exact source order. Fresh
-- capture/native/JAR acceptance is still owed, never inferred here.
module Word64BitCaseTree (projectWord64BitCaseTreePlan, assemble, seenKey) where

import Control.Monad (unless)
import Data.Char (ord)
import qualified Data.Set as Set
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV11)
import PlanModel

-- A checked tree contains only already-resolved physical operand loads.
-- Literal text and identities cannot change between checking and emission.
data Tree = Leaf [Op] | Branch Bool [Op] Int Tree Tree

-- Note [B3 Plan Word Arith Perf]
-- Batch 135 linearizes the Ast-typed Word#/Word64# case-tree projectors
-- with single-pass @O(N log N)@ builders: operand leaves combine with
-- 'assemble' instead of per-node @(++)@, 'emitTreeD' emits through a
-- difference list, bias staging is one 'map'/'mapM' pass under 'assemble',
-- case binders are tracked in a strict 'Set' of identity keys instead of a
-- linear 'notElem' scan, closed control tags match with direct equality
-- instead of @`elem`@ filters, and literals fold strictly.
-- Outputs and refusal verdicts are byte-identical.
-- | Single-pass fragment assembly: each element is consed once,
-- left-to-right, with no repeated @(++)@ left-spine copy
-- (See Note [B3 Plan Word Arith Perf]).
assemble :: [[Op]] -> [Op]
assemble frags = foldr (\frag rest -> foldr (:) rest frag) [] frags

-- | Identity key for the case-binder 'Set': 'AstIdent' has no 'Ord'
-- instance, so the derived 'Show' rendering (injective) serves as the
-- @O(N log N)@ probe key (See Note [B3 Plan Word Arith Perf]).
seenKey :: AstIdent -> String
seenKey = show

-- | Total strict decimal accumulation via explicit recursion replacing
-- 'Data.List.foldl'' with a strict accumulator; identical values.
-- (See Note [B3 Plan Word Arith Perf]).
strictDecimal :: Integer -> String -> Integer
strictDecimal acc [] = acc
strictDecimal acc (c : rest) =
  let acc' = acc * 10 + toInteger (ord c - ord '0')
  in acc' `seq` strictDecimal acc' rest

data Progress = Progress
  { nextCase :: Int, seenKeys :: Set.Set String, hasNested :: Bool }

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

localBinder :: AstBinder -> Either String AstIdent
localBinder binder = do
  valueIdent False (binderIdent binder)
  unless (binderReps binder == [AstRep "word64"] && binderExported binder == Nothing)
    (Left "local binder must have exactly [word64] reps and no exported field")
  Right (binderIdent binder)

caseBinder :: AstBinder -> Either String AstIdent
caseBinder binder = do
  valueIdent False (binderIdent binder)
  unless (binderReps binder == [AstRep "int"] && binderExported binder == Nothing)
    (Left "case binder must have exactly [int] reps and no exported field")
  Right (binderIdent binder)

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
    matches :: AstBinder -> Bool
    matches binder = let ident = binderIdent binder in
      identUnit ident == Just (wwUnit wanted) && identModule ident == Just (wwModule wanted)
      && identName ident == wwName wanted && identNamespace ident == wwNs wanted
    add :: Maybe (AstBinder, AstRhs) -> AstBinder -> Maybe AstRhs -> Either String (Maybe (AstBinder, AstRhs))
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

parseWord64 :: String -> Either String Integer
parseWord64 digits = do
  unless (length digits <= 20 && canonical digits)
    (Left "Word64# literal is not bounded canonical unsigned ASCII decimal")
  let number = strictDecimal 0 digits
  unless (number <= 18446744073709551615) (Left "Word64# literal exceeds 2^64-1")
  Right (if number <= 9223372036854775807
    then number else number - 18446744073709551616)
  where
    canonical :: String -> Bool
    canonical "0" = True
    canonical (first : rest) = first >= '1' && first <= '9'
      && all (\c -> c >= '0' && c <= '9') rest
    canonical [] = False

operand :: [AstIdent] -> AstArg -> Either String [Op]
operand formals (AstVar ident) = do
  valueIdent False ident
  case formals of
    [first, second]
      | ident == first -> Right [OLLoad 2]
      | ident == second -> Right [OLLoad 4]
    _ -> Left "operand is not an exact original formal identity"
operand _ (AstLitArg (NumberLiteral "word64" digits)) = do
  value <- parseWord64 digits
  Right [OLdcLong value]
operand _ _ = Left "operand must be an original formal or canonical word64 literal"

comparison :: [AstIdent] -> AstExpr -> Either String (Bool, [Op])
comparison formals (AstOp (PrimOp name) args reps Nothing) = do
  unless (reps == [AstRep "int"]) (Left "comparison result reps must be [int]")
  equality <- case name of
    "ltWord64#" -> Right False
    "eqWord64#" -> Right True
    _ -> Left "comparison is not original ltWord64# or eqWord64#"
  raw <- case args of
    [left, right] -> assemble <$> sequence [operand formals left, operand formals right]
    _ -> Left "comparison arity must be exactly two"
  normalized <- if equality then Right raw else assemble <$> mapM biasArgument raw
  Right (equality, normalized)
  where
    biasArgument :: Op -> Either String [Op]
    biasArgument (OLLoad slot) = Right [OLLoad slot, OLdcLong (-9223372036854775808), OLXor]
    biasArgument (OLdcLong literal) =
      Right [OLdcLong literal, OLdcLong (-9223372036854775808), OLXor]
    biasArgument _ = Left "unsigned less-than operand is not a Word64# long value"
comparison _ _ = Left "expected a direct comparison primop without result_tycon"

splitAlts :: [AstAlt] -> Either String (AstExpr, AstExpr)
splitAlts [AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes, AstAlt DefaultAlt [] no] = Right (yes, no)
splitAlts [AstAlt DefaultAlt [] no, AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes] = Right (yes, no)
splitAlts _ = Left "case needs exactly an int 1# arm and DEFAULT, with no alternative binders"

-- Each recursive call either finishes a leaf or allocates two labels. The
-- existing 16-label ceiling permits at most seven comparisons, so checking
-- visits at most fifteen tree nodes; malformed/deeper input refuses, never
-- truncates. Case IDs are tracked across BOTH arms, not just the active scope.
checkTree :: [AstIdent] -> Bool -> Progress -> AstExpr -> Either String (Tree, Progress)
checkTree formals nested progress (AstCase scrut binder (PrimAlt (AstRep "int")) alternatives) = do
  let index = nextCase progress
  unless (1 + 2 * (index + 1) <= limitMaxLabels) (Left "case-tree label/traversal cap exceeded")
  identity <- caseBinder binder
  unless (not (Set.member (seenKey identity) (seenKeys progress))) (Left "case binder collides with an existing full local identity")
  (equality, loads) <- comparison formals scrut
  (yes, no) <- splitAlts alternatives
  let opened = Progress (index + 1) (Set.insert (seenKey identity) (seenKeys progress)) (nested || hasNested progress)
  (fallTree, afterFall) <- checkTree formals True opened no
  (takenTree, afterTaken) <- checkTree formals True afterFall yes
  Right (Branch equality loads index takenTree fallTree, afterTaken)
checkTree _ _ _ (AstCase _ _ _ _) = Left "case alt_type must be primitive int"
checkTree formals _ progress expression = do
  (name, loads) <- leafLoads formals expression
  physical <- case name of
    "and64#" -> Right OLAnd
    "or64#" -> Right OLOr
    "xor64#" -> Right OLXor
    _ -> Left "leaf is not original and64#/or64#/xor64#"
  Right (Leaf (assemble [loads, [physical, OLStore 6]]), progress)

leafLoads :: [AstIdent] -> AstExpr -> Either String (String, [Op])
leafLoads formals (AstOp (PrimOp name) args reps Nothing) = do
  unless (reps == [AstRep "word64"]) (Left "Word64# leaf result reps must be [word64]")
  loads <- case args of
    [left, right] -> assemble <$> sequence [operand formals left, operand formals right]
    _ -> Left "Word64# leaf arity must be exactly two"
  Right (name, loads)
leafLoads _ _ = Left "case arm must be a direct Word64# bitwise operation"

emitTree :: Tree -> [Op]
emitTree tree = emitTreeD tree []

-- | Single-pass tree emission through a difference list: each fragment is
-- consed once, with no repeated @(++)@ left-spine copy
-- (See Note [B3 Plan Word Arith Perf]).
emitTreeD :: Tree -> [Op] -> [Op]
emitTreeD (Leaf code) rest = foldr (:) rest code
emitTreeD (Branch equality loads index yes no) rest =
  let taken = "case_taken_" ++ show index
      join = "case_join_" ++ show index
      branch = if equality then OIfeq else OIflt
  in foldr (:) (OLCmp : branch taken : emitTreeD no (OGoto join : OLabel taken [0, 1, 2, 4] : emitTreeD yes (OLabel join [0, 1, 2, 4, 6] : rest))) loads

canonicalMethodName :: String -> Bool
canonicalMethodName ('b' : digits) = not (null digits) && length digits <= 10
  && all (\c -> c >= '0' && c <= '9') digits
  && (digits == "0" || take 1 digits /= "0")
  && (length digits < 10 || digits <= "2147483647")
canonicalMethodName _ = False

-- | Existing v1.1 bitwise block ABI only. No hash computation, target discovery,
-- source rewriting, schema admission, recursion or runtime fallback lives here.
projectWord64BitCaseTreePlan :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectWord64BitCaseTreePlan wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admission <- emitAdmissionV11 worker docHash sourceHash
  unless (wwNs wanted == "v") (Left "wanted namespace is not v")
  unless (astVersion doc == "2.2-draft" && boundedNonempty (astUnit doc)
      && boundedNonempty (astModule doc)) (Left "typed document header is not current complete 2.2")
  unless (msBankX method == 0 && msBankY method == 1) (Left "argument banks must be exactly (0,1)")
  unless (canonicalMethodName (msName method)) (Left "method name must be canonical b<label>")
  (top, rhs) <- selectWorker wanted doc
  valueIdent True (binderIdent top)
  unless (binderReps top == [AstRep "lifted"] && binderExported top /= Nothing)
    (Left "top closure binder must be exported-present with [lifted] reps")
  (formals, body) <- case rhs of
    AstClosure "reentrant" ccs [] args expression (Just [AstRep "word64"]) Nothing
      | ccs == "current" || ccs == "dont-care" || ccs == "caf" || ccs == "singleton" -> do
          identities <- case args of
            [first, second] -> do
              left <- localBinder first
              right <- localBinder second
              unless (left /= right) (Left "formal identities are not distinct")
              Right [left, right]
            _ -> Left "worker needs exactly two original Word64# formals"
          Right (identities, expression)
    _ -> Left "worker must be a closed reentrant Word64# closure with no dead_end"
  (tree, progress) <- checkTree formals False (Progress 0 (Set.fromList (map seenKey formals)) False) body
  unless (hasNested progress) (Left "case tree has no nested comparison; old lanes remain disjoint")
  let readBank bank slot = [OALoad 1, OGetField, OLdcInt bank, OLALoad, OLStore slot]
      code = assemble
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , readBank 1 4
        , emitTree tree
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
        ]
  unless (length code <= limitMaxInstructions) (Left "case-tree instruction cap exceeded")
  let plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash exactReserved
        [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong] code admission
  validatePlan plan
  Right plan
