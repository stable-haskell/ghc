-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Typed, bounded Word# nested case-tree lowering over the existing v1 ABI.
--
-- The caller supplies the same fully validated, raw-byte-bound AstDoc and
-- source/document digests used by record classification. Hash arguments are
-- caller assertions, not validation or semantic proofs. No JSON decoder,
-- frontend selection, Java emitter decision, runtime call, or fallback lives
-- in this projector.
--
-- Admit one closed reentrant top-level Word# worker with two ordered
-- ordinal-local formals and a nested tree of ltWord#/eqWord# tests. Each case
-- has exactly the 1# and DEFAULT arms, no binders, and a globally fresh unused
-- Int# case identity. Leaves are direct plusWord#/minusWord#/timesWord# over
-- original formals or canonical Word# literals. The existing explicit stack
-- and long-bank v1 carrier remain unchanged; XOR uses the established v1.1 gate.
-- Unsigned less-than biases both
-- operands by XOR with signed minBound before lcmp; equality uses unbiased
-- lcmp. Word arithmetic uses JVM long wraparound and is not truncated.
module WordCaseTree (projectWordCaseTreePlan, assemble, seenKey) where

import Control.Monad (unless)
import Data.Char (ord)
import qualified Data.Set as Set
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV11)
import PlanModel

-- A checked tree contains only already-resolved physical operand code.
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

data Progress = Progress
  { nextCase :: Int
  , seenKeys :: Set.Set String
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

localBinder :: [AstRep] -> AstBinder -> Either String AstIdent
localBinder expected binder = do
  valueIdent False (binderIdent binder)
  unless (binderReps binder == expected && binderExported binder == Nothing)
    (Left "local binder has unsupported reps or exported field")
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

-- | Total: explicit strict recursion over already-validated canonical
-- decimal digits. The accumulator is 'seq'-forced at every step, so no
-- lazy thunk chain and no partial Prelude fold remain.
decimalValue :: String -> Integer
decimalValue = go 0
  where
    go :: Integer -> String -> Integer
    go n [] = n
    go n (c : rest) = let n' = n * 10 + toInteger (ord c - ord '0') in n' `seq` go n' rest

parseWord :: String -> Either String Integer
parseWord digits = do
  unless (length digits <= 20 && canonical digits)
    (Left "Word# literal is not bounded canonical unsigned ASCII decimal")
  let number = decimalValue digits
  unless (number <= 18446744073709551615) (Left "Word# literal exceeds 2^64-1")
  Right (if number <= 9223372036854775807
    then number else number - 18446744073709551616)
  where
    canonical "0" = True
    canonical (first : rest) = first >= '1' && first <= '9'
      && all (\c -> c >= '0' && c <= '9') rest
    canonical [] = False

wordArgument :: [AstIdent] -> AstArg -> Either String [Op]
wordArgument formals (AstVar ident) = do
  valueIdent False ident
  case formals of
    [first, second]
      | ident == first -> Right [OLLoad 2]
      | ident == second -> Right [OLLoad 4]
    _ -> Left "Word# operand is not an exact original formal identity"
wordArgument _ (AstLitArg (NumberLiteral "word" digits)) = do
  value <- parseWord digits
  Right [OLdcLong value]
wordArgument _ _ = Left "Word# operand must be an original formal or canonical word literal"

comparison :: [AstIdent] -> AstExpr -> Either String (Bool, [Op])
comparison formals (AstOp (PrimOp name) args reps Nothing) = do
  unless (reps == [AstRep "int"]) (Left "comparison result reps must be [int]")
  operation <- case name of
    "ltWord#" -> Right False
    "eqWord#" -> Right True
    _ -> Left "comparison is not original ltWord# or eqWord#"
  raw <- case args of
    [left, right] -> assemble <$> sequence [wordArgument formals left, wordArgument formals right]
    _ -> Left "comparison arity must be exactly two"
  normalized <- if operation then Right raw else assemble <$> mapM biasArgument raw
  Right (operation, normalized)
  where
    biasArgument (OLLoad slot) = Right [OLLoad slot, OLdcLong (-9223372036854775808), OLXor]
    biasArgument (OLdcLong literal) =
      Right [OLdcLong literal, OLdcLong (-9223372036854775808), OLXor]
    biasArgument _ = Left "unsigned less-than operand is not a Word# long value"
comparison _ _ = Left "expected a direct comparison primop without result_tycon"

splitAlts :: [AstAlt] -> Either String (AstExpr, AstExpr)
splitAlts [AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes, AstAlt DefaultAlt [] no] = Right (yes, no)
splitAlts [AstAlt DefaultAlt [] no, AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes] = Right (yes, no)
splitAlts _ = Left "case needs exactly int 1# and DEFAULT arms with no alternative binders"

leaf :: [AstIdent] -> AstExpr -> Either String [Op]
leaf formals (AstOp (PrimOp name) args reps Nothing) = do
  unless (reps == [AstRep "word"]) (Left "Word# leaf result reps must be [word]")
  physical <- case name of
    "plusWord#" -> Right OLAdd
    "minusWord#" -> Right OLSub
    "timesWord#" -> Right OLMul
    _ -> Left "leaf is not original plusWord#/minusWord#/timesWord#"
  loads <- case args of
    [left, right] -> assemble <$> sequence [wordArgument formals left, wordArgument formals right]
    _ -> Left "Word# leaf arity must be exactly two"
  Right (assemble [loads, [physical, OLStore 6]])
leaf _ _ = Left "case arm must be a direct Word# arithmetic operation"

checkTree :: [AstIdent] -> Bool -> Progress -> AstExpr -> Either String (Tree, Progress)
checkTree formals nested progress (AstCase scrut binder (PrimAlt (AstRep "int")) alternatives) = do
  let index = nextCase progress
  unless (1 + 2 * (index + 1) <= limitMaxLabels)
    (Left "case-tree label/traversal cap exceeded")
  identity <- localBinder [AstRep "int"] binder
  unless (not (Set.member (seenKey identity) (seenKeys progress)))
    (Left "case binder collides with an existing full local identity")
  (equality, loads) <- comparison formals scrut
  (yesExpr, noExpr) <- splitAlts alternatives
  let opened = Progress (index + 1) (Set.insert (seenKey identity) (seenKeys progress))
        (nested || hasNested progress)
  (noTree, afterNo) <- checkTree formals True opened noExpr
  (yesTree, afterYes) <- checkTree formals True afterNo yesExpr
  Right (Branch equality loads index yesTree noTree, afterYes)
checkTree _ _ _ (AstCase _ _ _ _) = Left "case alt_type must be primitive int"
checkTree formals _ progress expression = do
  code <- leaf formals expression
  Right (Leaf code, progress)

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

-- | Pure source admission and whole-method emission. Validation/hash binding
-- remain caller responsibilities; the unchanged PlanModel validates the ABI.
projectWordCaseTreePlan :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectWordCaseTreePlan wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admission <- emitAdmissionV11 worker docHash sourceHash
  unless (wwNs wanted == "v") (Left "wanted namespace must be v")
  unless (astVersion doc == "2.2-draft" && boundedNonempty (astUnit doc)
      && boundedNonempty (astModule doc)) (Left "typed document header is not current complete 2.2")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "Word# argument banks must be exactly (0,1)")
  unless (canonicalMethodName (msName method)) (Left "method name must be canonical b<label>")
  (top, rhs) <- selectWorker wanted doc
  valueIdent True (binderIdent top)
  unless (binderReps top == [AstRep "lifted"] && binderExported top /= Nothing)
    (Left "top closure binder must be exported-present with [lifted] reps")
  (formals, body) <- case rhs of
    AstClosure "reentrant" ccs [] args expression (Just [AstRep "word"]) Nothing
      | ccs == "current" || ccs == "dont-care" || ccs == "caf" || ccs == "singleton" -> do
          identities <- case args of
            [first, second] -> do
              left <- localBinder [AstRep "word"] first
              right <- localBinder [AstRep "word"] second
              unless (left /= right) (Left "formal identities are not distinct")
              Right [left, right]
            _ -> Left "worker needs exactly two original Word# formals"
          Right (identities, expression)
    _ -> Left "worker must be a closed reentrant Word# closure with no dead_end"
  (tree, progress) <- checkTree formals False (Progress 0 (Set.fromList (map seenKey formals)) False) body
  unless (hasNested progress) (Left "case tree must contain a nested comparison")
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
