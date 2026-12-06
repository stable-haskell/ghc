-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Typed, bounded control-flow lowering, not another JSON reader or admission
-- validator. The caller supplies the SAME fully validated/raw-byte-bound AST
-- and document/source digests used for record classification. Hashes are
-- assertions, not semantic proofs. Public AST constructors are checked here.
--
-- Two original Int64# formals, ltInt64#/eqInt64# comparison trees and direct
-- plusInt64#/subInt64#/timesInt64# leaves. Comparisons/case binders have int
-- reps; arithmetic, original formals and the closure result have int64 reps.
-- Every case has exactly 1#/DEFAULT, no alternative binders, and an unused
-- fresh local Int# case identity. There must be a nested comparison. No
-- application, allocation, call, suspension, or safe point is emitted.
--
-- Pin: GHC 2c2ebfa8 primops.txt.pp rows 619/623/625 and 646/650.
-- Prim.hs maps these to W64 add/sub/mul and signed/equality comparisons.
-- Fixed-width arithmetic retains low 64 bits; no machine-int rep relabeling.
-- Fresh capture/native/JAR evidence remains a separate acceptance condition.
module Int64CaseTree (projectInt64CaseTreePlan, Tree (..), checkTree, emptyProgress, emitTree, emitTreeD, isReentrantCcs, assemblePlan) where

import Control.Monad (unless)
import qualified Data.Set as Set
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
assemblePlan :: [[Op]] -> [Op]
assemblePlan = concat

isReentrantCcs :: String -> Bool
isReentrantCcs "current" = True
isReentrantCcs "dont-care" = True
isReentrantCcs "caf" = True
isReentrantCcs "singleton" = True
isReentrantCcs _ = False

-- A checked tree contains only already-resolved physical operand loads.
-- Literal text and identities cannot change between checking and emission.
data Tree = Leaf [Op] | Branch Bool [Op] Int Tree Tree

data Progress = Progress
  { nextCase :: Int, seenLocals :: Set.Set String, hasNested :: Bool }

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
emptyProgress :: [AstIdent] -> Progress
emptyProgress formals = Progress 0 (Set.fromList (map show formals)) False

boundedNonempty :: String -> Bool
boundedNonempty [] = False
boundedNonempty value = within 1048576 value
  where
    within :: Int -> [a] -> Bool
    within _ [] = True
    within n (_ : rest) = n > 0 && within (n - 1) rest

-- See Note [B3 Native Plan Int64 Perf] in Int64Arithmetic.
-- Single strict pass fusing the old bounded @length . take 11@ +
-- @all@ + @length@ method-label checks: counts ASCII digits,
-- saturating above 10, keeping the @"0"@, leading-zero and
-- @"2147483647"@ verdicts byte-identical.
canonicalLabel :: String -> Bool
canonicalLabel "0" = True
canonicalLabel digits@(first : _) =
  first >= '1' && first <= '9' && withinBounds (countDigits 0 digits)
  where
    countDigits :: Int -> String -> Int
    countDigits n [] = n
    countDigits n (c : rest)
      | n > 10 = n
      | c < '0' || c > '9' = 11
      | otherwise = let n' = n + 1 in n' `seq` countDigits n' rest
    withinBounds :: Int -> Bool
    withinBounds n = n <= 10 && (n < 10 || digits <= "2147483647")
canonicalLabel [] = False

-- See Note [B3 Native Plan Int64 Perf] in Int64Arithmetic.
-- Single strict pass fusing the old @not . null@ + bounded-length +
-- @all@ literal-text gate: 1 to 20 ASCII digits with at most one
-- leading sign, refusing early past 20 characters.
int64LiteralBounds :: String -> Bool
int64LiteralBounds = go (0 :: Int)
  where
    go n [] = n >= 1 && n <= 20
    go n (c : rest)
      | n >= 20 = False
      | c == '-' || (c >= '0' && c <= '9') =
          let n' = n + 1 in n' `seq` go n' rest
      | otherwise = False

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

localBinder :: String -> AstBinder -> Either String AstIdent
localBinder rep binder = do
  valueIdent False (binderIdent binder)
  unless (binderReps binder == [AstRep rep] && binderExported binder == Nothing)
    (Left ("local binder must have exactly [" ++ rep ++ "] reps and no exported field"))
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
operand _ (AstLitArg (NumberLiteral "int64" text)) = do
  -- Bound before the existing numeric checker; do not admit Unicode digits,
  -- host floats, -0, noncanonical decimal or values outside signed 64 bits.
  unless (int64LiteralBounds text)
    (Left "literal exceeds canonical Int64 text bounds")
  number <- checkCanonicalInt64 text
  Right [OLdcLong number]
operand _ _ = Left "operand must be an original formal or canonical int64 literal"

binary :: String -> [AstIdent] -> AstExpr -> Either String (String, [Op])
binary expected formals (AstOp (PrimOp name) args reps Nothing) = do
  unless (reps == [AstRep expected]) (Left ("operation result reps must be [" ++ expected ++ "]"))
  loads <- case args of
    [left, right] -> (++) <$> operand formals left <*> operand formals right
    _ -> Left "operation arity is not exactly two"
  Right (name, loads)
binary _ _ _ = Left "expected a direct primitive operation without result_tycon"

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
  identity <- localBinder "int" binder
  unless (Set.notMember (show identity) (seenLocals progress)) (Left "case binder collides with an existing full local identity")
  (name, loads) <- binary "int" formals scrut
  equality <- case name of
    "ltInt64#" -> Right False
    "eqInt64#" -> Right True
    _ -> Left "comparison is not original ltInt64# or eqInt64#"
  (yes, no) <- splitAlts alternatives
  let opened = Progress (index + 1) (Set.insert (show identity) (seenLocals progress)) (nested || hasNested progress)
  (fallTree, afterFall) <- checkTree formals True opened no
  (takenTree, afterTaken) <- checkTree formals True afterFall yes
  Right (Branch equality loads index takenTree fallTree, afterTaken)
checkTree _ _ _ (AstCase _ _ _ _) = Left "case alt_type must be primitive int"
checkTree formals _ progress expression = do
  (name, loads) <- binary "int64" formals expression
  physical <- case name of
    "plusInt64#" -> Right OLAdd
    "subInt64#" -> Right OLSub
    "timesInt64#" -> Right OLMul
    _ -> Left "leaf is not original plusInt64#/subInt64#/timesInt64#"
  Right (Leaf (loads ++ [physical, OLStore 6]), progress)

emitTree :: Tree -> [Op]
emitTree tree = emitTreeD tree []

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
emitTreeD :: Tree -> [Op] -> [Op]
emitTreeD (Leaf code) rest = code ++ rest
emitTreeD (Branch equality loads index yes no) rest =
  let taken = "case_taken_" ++ show index
      join = "case_join_" ++ show index
      branch = if equality then OIfeq else OIflt
  in loads ++ (OLCmp : branch taken : emitTreeD no (OGoto join : OLabel taken [0, 1, 2, 4] : emitTreeD yes (OLabel join [0, 1, 2, 4, 6] : rest)))

-- | Existing v1 block ABI only. No hash computation, target discovery,
-- source rewriting, schema admission, recursion or runtime fallback lives here.
projectInt64CaseTreePlan :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectInt64CaseTreePlan wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs wanted == "v") (Left "wanted namespace is not v")
  unless (astVersion doc == "2.2-draft" && boundedNonempty (astUnit doc)
      && boundedNonempty (astModule doc)) (Left "typed document header is not current complete 2.2")
  unless (msBankX method == 0 && msBankY method == 1) (Left "argument banks must be exactly (0,1)")
  case msName method of
    'b' : digits | canonicalLabel digits -> Right ()
    _ -> Left "method name must be canonical b<label>"
  (top, rhs) <- selectWorker wanted doc
  valueIdent True (binderIdent top)
  unless (binderReps top == [AstRep "lifted"] && binderExported top /= Nothing)
    (Left "top closure binder must be exported-present with [lifted] reps")
  (formals, body) <- case rhs of
    AstClosure "reentrant" ccs [] args expression (Just [AstRep "int64"]) Nothing
      | isReentrantCcs ccs -> do
          identities <- case args of
            [first, second] -> do
              left <- localBinder "int64" first
              right <- localBinder "int64" second
              unless (left /= right) (Left "formal identities are not distinct")
              Right [left, right]
            _ -> Left "worker needs exactly two original Int64# formals"
          Right (identities, expression)
    _ -> Left "worker must be a closed reentrant Int64# closure with no dead_end"
  (tree, progress) <- checkTree formals False (emptyProgress formals) body
  unless (hasNested progress) (Left "case tree has no nested comparison; old lanes remain disjoint")
  let readBank bank slot = [OALoad 1, OGetField, OLdcInt bank, OLALoad, OLStore slot]
      code = assemblePlan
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
