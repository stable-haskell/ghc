-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native FinishedOp emission for the pinned-lifecycle family, plus the
-- source-proved let-no-escape fingerprint tail.
--
-- Caller prerequisites: the chain levels come from
-- 'ByteArrayLifecycleChain.classifyLifecycleChain' (per-primop signature,
-- full constructor/state-token identities and alternative layout already
-- proved) and the tail input is the recognized 'FingerprintJoinBlocked'
-- join RHS. This module proves the tail shape and spells exact
-- 'FinishedMethod'/'FinishedOp' operations reusing the existing carrier;
-- it invents no new IR, ABI, carrier version, runtime behavior, quota
-- semantics or normalizer. The mechanical Java writer replays the returned
-- ops; heap/fence triples stay blocked until Root admits the writer
-- extension named in 'ByteArrayLifecycleChain.chainHeapCalls'.
--
-- Word semantics reuse existing native fragments only: @word8ToWord#@ is
-- the @word8@-to-@word@ zero-extension (@FLdcLong 255@/@FLAnd@, the
-- 'SizedWordCast' mask-255 contract); @word2Int#@ is identity bits (no
-- ops). Integer @+#@/@*#@ reuse the existing long add/mul operations
-- (@FLAdd@/@FLMul@, the 'FinishedBodyAdapter' @OLAdd@/@OLMul@ mapping).
-- Allocation names the charged guest-accounting wrapper
-- @AllocationCharge.newAlignedPinnedByteArrayCharged@ (Fiber is the
-- implicit slot-1 receiver; the wrapper allocates THEN debits once after
-- success); @touch#@ names the RTS fence helper @Thunk.touch@. No
-- uncharged allocation, no omitted fence, no new quota.
module ByteArrayLifecycleEmit
  ( emitHeapOp
  , emissionOps
  , FingerprintStep (..)
  , maxFingerprintLevels
  , classifyFingerprintTail
  , fingerprintTerminalOp
  , LifecycleMethodInput (..)
  , lowerLifecycleEntry
  , lifecycleAdmittedTriples
  , lifecycleMethodTriples
  ) where

import ByteArrayLifecycleChain
  ( ArgShape (..)
  , ChainAlt (..)
  , ChainLevel (..)
  , HeapCall (..)
  , LevelEmission (..)
  , PrimSig (..)
  , WordFragment (..)
  , lifecycleEmission
  )
import Control.Monad (unless)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import FinishedMethod (FinishedMethod (..), FinishedOp (..), InfoKind (Function), MethodInfo (..))
import qualified LinkMetadata as LM
import PlanModel (planDescriptor)
import Jstg.Ast

-- | Longest linear fingerprint tail admitted. The retained join carries 37
-- levels; the bound is slack for that shape while refusing absurd inputs
-- with a named diagnostic instead of looping.
maxFingerprintLevels :: Int
maxFingerprintLevels = 64

-- | Exact helper call for one proved heap/fence triple. The single
-- 'FInvokeStatic' names the closed allowlist entry; operand loads, locals
-- and frame budgets ride the existing mechanical consumer path.
emitHeapOp :: HeapCall -> FinishedOp
emitHeapOp hc = FInvokeStatic (hcOwner hc) (hcName hc) (hcDesc hc)

-- | Exact 'FinishedOp' fragment for one proved level emission. Word levels
-- replay existing word ops only; heap/fence levels name their exact triple.
-- An unknown word mask refuses loudly here instead of silently emitting
-- nothing: the closed rows admit only the 255 zero-extension and the
-- unmasked identity, so anything else is a malformed program.
emissionOps :: LevelEmission -> Either String [FinishedOp]
emissionOps (EmitWordFragment wf) = case wfMask wf of
  Just 255 -> Right [FLdcLong 255, FLAnd]
  Nothing -> Right []
  Just mask -> Left ("lifecycle word mask outside the admitted zero-extension: " ++ show mask)
emissionOps (EmitHeapCall hc) = Right [emitHeapOp hc]
emissionOps EmitKeepAlive = Right []

-- | One proved fingerprint-tail level: the primop with its argument shapes
-- (replayed downstream, never interpreted here), result reps and case
-- binder. Only the closed integer/word set admits.
data FingerprintStep = FingerprintStep
  { fpPrim :: String
  , fpArgs :: [AstArg]
  , fpReps :: [String]
  , fpBinder :: AstBinder
  } deriving (Eq, Show)

-- | Admitted fingerprint primops in first-appearance order.
admittedFingerprintPrimops :: [String]
admittedFingerprintPrimops = ["*#", "word8ToWord#", "word2Int#", "+#"]

-- | Admitted fingerprint primops as one shared set: one 'Set' membership
-- probe per scrutinee level instead of a linear 'elem' scan
-- (See Note [B3 Lifecycle Single-Pass] in 'ByteArrayLifecycleChain').
admittedFingerprintPrimopSet :: Set.Set String
admittedFingerprintPrimopSet = Set.fromList admittedFingerprintPrimops

-- | Peel the join-RHS linear tail: single-alternative @default@ primop
-- cases whose value rides the case binder, ending in the terminal @+#@
-- operation. Proves per-level result reps, @PrimAlt@ layout, @DefaultAlt@
-- with no binders, and case-binder agreement. The terminal is never
-- classified beyond the proved @+#@ operation shape.
classifyFingerprintTail :: AstExpr -> Either String ([FingerprintStep], AstExpr)
classifyFingerprintTail = go 1
  where
    go :: Int -> AstExpr -> Either String ([FingerprintStep], AstExpr)
    go depth expr
      | depth > maxFingerprintLevels + 1 =
          Left "fingerprint tail exceeds 64 linear levels"
      | otherwise = case expr of
          AstCase scrut caseBinder (PrimAlt rep) [AstAlt DefaultAlt [] rhs] -> do
            (name, args, reps) <- tailScrutinee depth scrut
            unlessEq depth name (map repSpelling reps) [repSpelling rep]
              "result disagrees with the admitted fingerprint signature"
            unlessEq depth name (map repSpelling (binderReps caseBinder)) [repSpelling rep]
              "case binder disagrees with the admitted fingerprint signature"
            checkTailRow depth name args reps
            (rest, terminal) <- go (depth + 1) rhs
            Right (FingerprintStep name args (map repSpelling reps) caseBinder : rest, terminal)
          AstCase _ _ _ _ ->
            Left ("fingerprint tail level " ++ show depth ++ " is not a single-default primop case")
          _ | depth == 1 -> Left "fingerprint tail is not a primop case chain"
            | otherwise -> Right ([], expr)

    tailScrutinee :: Int -> AstExpr -> Either String (String, [AstArg], [AstRep])
    tailScrutinee depth scrut = case scrut of
      AstOp (PrimOp name) args reps _
        | name `Set.member` admittedFingerprintPrimopSet -> Right (name, args, reps)
        | otherwise ->
            Left ("fingerprint tail level " ++ show depth
              ++ " uses a primop outside the admitted fingerprint set: " ++ name)
      AstOp _ _ _ _ ->
        Left ("fingerprint tail level " ++ show depth
          ++ " scrutinee is a primcall or foreign operation")
      _ ->
        Left ("fingerprint tail level " ++ show depth ++ " scrutinee is not a primop")

    checkTailRow :: Int -> String -> [AstArg] -> [AstRep] -> Either String ()
    checkTailRow depth name args reps = case name of
      "*#" -> checkArity depth name 2 args >> checkReps depth name ["int"] reps >> checkVarsOrIntLit depth name args
      "+#" -> checkArity depth name 2 args >> checkReps depth name ["int"] reps >> checkVarsOrIntLit depth name args
      "word8ToWord#" -> checkArity depth name 1 args >> checkReps depth name ["word"] reps >> checkVar depth name args
      "word2Int#" -> checkArity depth name 1 args >> checkReps depth name ["int"] reps >> checkVar depth name args
      _ -> Left ("fingerprint tail level " ++ show depth ++ " unexpected primop: " ++ name)

    checkArity :: Int -> String -> Int -> [AstArg] -> Either String ()
    checkArity depth name want args =
      if length args == want then Right ()
      else Left ("fingerprint tail level " ++ show depth ++ " primop " ++ name
        ++ " expects " ++ show want ++ " arguments, found " ++ show (length args))

    checkReps :: Int -> String -> [String] -> [AstRep] -> Either String ()
    checkReps depth name want reps =
      if map repSpelling reps == want then Right ()
      else Left ("fingerprint tail level " ++ show depth ++ " primop " ++ name
        ++ " result disagrees with the admitted fingerprint signature")

    checkVar :: Int -> String -> [AstArg] -> Either String ()
    checkVar _ _ [AstVar _] = Right ()
    checkVar depth name _ =
      Left ("fingerprint tail level " ++ show depth ++ " primop " ++ name
        ++ " operand disagrees with the admitted fingerprint signature")

    checkVarsOrIntLit :: Int -> String -> [AstArg] -> Either String ()
    checkVarsOrIntLit depth name args =
      if all isVarOrIntLit args then Right ()
      else Left ("fingerprint tail level " ++ show depth ++ " primop " ++ name
        ++ " operand disagrees with the admitted fingerprint signature")
      where
        isVarOrIntLit (AstVar _) = True
        isVarOrIntLit (AstLitArg (NumberLiteral typ _)) = typ == "int"
        isVarOrIntLit _ = False

    unlessEq :: Int -> String -> [String] -> [String] -> String -> Either String ()
    unlessEq depth name got want why =
      if got == want then Right ()
      else Left ("fingerprint tail level " ++ show depth ++ " primop " ++ name ++ " " ++ why)

-- | Prove the fingerprint terminal is the closing @+#@ operation over two
-- operands with an @int@ result. Returns its name, arguments and result
-- reps for the mechanical consumer. Never synthesizes a literal.
fingerprintTerminalOp :: AstExpr -> Either String (String, [AstArg], [String])
fingerprintTerminalOp (AstOp (PrimOp "+#") args reps _) =
  if length args == 2 && map repSpelling reps == ["int"] then Right ("+#", args, ["int"])
  else Left "fingerprint terminal is not the admitted +# operation shape"
fingerprintTerminalOp _ = Left "fingerprint terminal is not the admitted +# operation shape"

-- ---------------------------------- entry method ---------------------------

-- | Whole-worker lowering input: everything the entry method is built
-- from, each proved by the caller ('ModuleCandidateRequest') against
-- the validated document before this module mints a single op. The
-- binding/owner/label/hashes ride the request row they must agree
-- with; the formals, levels and terminal are the classified worker
-- body, never re-derived here beyond the agreement checks below.
data LifecycleMethodInput = LifecycleMethodInput
  { lmiBinding :: LM.Identity
  , lmiOwner :: String
  , lmiLabel :: Integer
  , lmiDocHash :: String
  , lmiSrcHash :: String
  , lmiFormals :: [AstBinder]
  , lmiLevels :: [ChainLevel]
  , lmiTerminal :: AstExpr
  } deriving (Eq, Show)

-- | Local lane: word values ride JVM long locals, lifted values ride
-- reference locals. State tokens never materialize and take no lane.
data Lane = W | R deriving (Eq, Show)

-- | One scoped value: its local slot and lane.
data Local = Local { localSlot :: Int, localLane :: Lane } deriving (Eq, Show)

-- | Scope keys are full identities, never projected names: two
-- binders agree only when unit, module, namespace, name, ordinal
-- and parent all agree, so a same-named local from another scope
-- can never resolve through projection. The association list used to be
-- scanned per operand; 'Scope' is a 'Map' keyed by 'show', which is
-- injective on the full identities carried here, and 'Map.insert'
-- (newest wins) agrees with the old cons-plus-'lookup' exactly
-- (See Note [B3 Lifecycle Single-Pass] in 'ByteArrayLifecycleChain').
type Scope = Map.Map String Local

-- | Scope key: the full identity rendering, injective on 'AstIdent'.
scopeKey :: AstIdent -> String
scopeKey = show

-- | Physical slot supply. Words start on even slots and occupy their
-- pair; refs take the next free slot. Words therefore always start
-- even and ref slots never collide with a long second half.
newtype Slots = Slots { nextSlot :: Int } deriving (Eq, Show)

allocWord :: Slots -> (Int, Slots)
allocWord (Slots n) = let s = if even n then n else n + 1 in (s, Slots (s + 2))

allocRef :: Slots -> (Int, Slots)
allocRef (Slots n) = (n, Slots (n + 1))

-- | The exact static triples a lowered lifecycle method may name: the
-- eight admitted runtime entries, in first-use order. The Java
-- mechanical replay admits exactly these alongside its existing
-- allowlist; the Haskell envelope validators admit them through the
-- same extension. Nothing else is emitted here.
lifecycleAdmittedTriples :: [(String, String, String)]
lifecycleAdmittedTriples =
  [ ("ghcjvm.rts.AllocationCharge", "newAlignedPinnedByteArrayCharged", "(Lghcjvm/rts/Fiber;JJ)Lghcjvm/rts/ByteArray;")
  , ("ghcjvm.rts.ByteArrayOps", "writeWord8", "(Ljava/lang/Object;JJ)V")
  , ("ghcjvm.rts.ByteArrayOps", "copy", "(Ljava/lang/Object;JLjava/lang/Object;JJ)V")
  , ("ghcjvm.rts.ByteArrayOps", "freeze", "(Ljava/lang/Object;)Lghcjvm/rts/ByteArray;")
  , ("ghcjvm.rts.ByteArrayOps", "indexWord8", "(Ljava/lang/Object;J)J")
  , ("ghcjvm.rts.ByteArrayOps", "resize", "(Ljava/lang/Object;J)Lghcjvm/rts/ByteArray;")
  , ("ghcjvm.rts.ByteArrayOps", "sizeof", "(Ljava/lang/Object;)J")
  , ("ghcjvm.rts.Thunk", "touch", "(Ljava/lang/Object;)V")
  ]

-- | The admitted eight as one shared set: one 'Set' membership probe per
-- static call instead of a linear 'elem' scan over the list above
-- (See Note [B3 Lifecycle Single-Pass] in 'ByteArrayLifecycleChain').
lifecycleAdmittedTripleSet :: Set.Set (String, String, String)
lifecycleAdmittedTripleSet = Set.fromList lifecycleAdmittedTriples

-- | The exact static triples named by a lowered method, in emission
-- order. The focused check agrees this set against the eight
-- admitted triples above: same set, no invented target.
lifecycleMethodTriples :: FinishedMethod -> [(String, String, String)]
lifecycleMethodTriples m =
  [(o, n, d) | FInvokeStatic o n d <- fmCode m]

-- | Lower the whole retained worker to its single entry
-- @FUNCTION(Fiber)I@ method. The method reads its one @int@ formal
-- from the word bank, replays all 46 levels straight-line through
-- explicit locals, lowers the let-no-escape fingerprint join with
-- its two call sites, stores the fingerprint word back to the bank
-- and returns @Abi.RETURN@. Operand values, literal spellings and
-- binder names all come from the classified body; the only pinned
-- facts are the closed primop set, the eight runtime triples and
-- the carrier conventions this backend owns.
lowerLifecycleEntry :: LifecycleMethodInput -> Either String FinishedMethod
lowerLifecycleEntry input = do
  case lmiFormals input of
    [formal]
      | map repSpelling (binderReps formal) == ["int"] -> Right ()
      | otherwise -> Left "lifecycle entry formal is not the single int worker argument"
    _ -> Left "lifecycle entry formal is not the single int worker argument"
  let label = lmiLabel input
      entryName = "b" ++ show label
  unless (label >= 0 && label <= 2147483647)
    (Left "lifecycle entry label out of int range")
  let (formalLocal, slots0) = allocWord (Slots 2)
      scope0 = Map.fromList
        [(scopeKey (binderIdent binder), Local formalLocal W) | binder <- lmiFormals input]
      loadFormal =
        [ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0
        , FArrayLoadLong, FStoreWord formalLocal
        ]
  (levelOps, slots1, scope1) <- lowerLevels (lmiLevels input) slots0 scope0
  (termCode, termSlot, slots2) <- lowerTerminal (lmiTerminal input) slots1 scope1 label
  let code = concat
        [ [FLabel entryName]
        , loadFormal
        , levelOps
        , termCode
        , [ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0
          , FLoadWord termSlot, FArrayStoreLong
          , FLdcInt 2, FIReturn
          ]
        ]
      maxLocals = nextSlot slots2
      info = MethodInfo (fromInteger label) Function entryName 1 1 0 0 0 False
      method = FinishedMethod (lmiBinding input) (lmiOwner input) entryName
        planDescriptor (lmiDocHash input) (lmiSrcHash input) maxLocals [info] code
  unless (maxLocals >= 2) (Left "lifecycle method locals below receiver+fiber")
  mapM_ (checkSlotBound maxLocals) code
  mapM_ (checkAdmittedTriple method) (lifecycleMethodTriples method)
  Right method

-- | Every load/store slot fits the declared frame: slots are
-- allocated, never invented, so this is the structural backstop.
checkSlotBound :: Int -> FinishedOp -> Either String ()
checkSlotBound maxLocals op = case op of
  FLoadWord slot -> wordOk slot
  FLoadRef slot -> slotOk slot
  FLoadInt slot -> slotOk slot
  FStoreWord slot -> wordOk slot
  FStoreRef slot -> slotOk slot
  FStoreInt slot -> slotOk slot
  _ -> Right ()
  where
    slotOk slot =
      unless (0 <= slot && slot < maxLocals)
        (Left "lifecycle method slot outside max_locals")
    -- Long locals occupy their pair: the second slot must fit too.
    wordOk slot =
      unless (0 <= slot && slot + 1 < maxLocals)
        (Left "lifecycle method long slot outside max_locals")

-- | Every static call names the admitted eight, never an invented
-- target. Heap/fence triples ride the proved row, never raw SkPrim.
checkAdmittedTriple :: FinishedMethod -> (String, String, String) -> Either String ()
checkAdmittedTriple _ triple =
  unless (triple `Set.member` lifecycleAdmittedTripleSet)
    (Left "lifecycle method names a static call outside the admitted eight")

-- | Resolve one operand to its load fragment: scoped variables load
-- their proved slot and lane; int/word8 literals push their exact
-- program value. Anything else refuses with its position named.
loadOperand :: Scope -> AstArg -> Either String [FinishedOp]
loadOperand scope (AstVar ident) = case Map.lookup (scopeKey ident) scope of
  Just (Local slot W) -> Right [FLoadWord slot]
  Just (Local slot R) -> Right [FLoadRef slot]
  Nothing -> Left "lifecycle operand names a value outside the threaded scope"
loadOperand _ (AstLitArg (NumberLiteral typ text))
  | typ == "int" || typ == "word8" = case reads text of
      [(n, "")] | -9223372036854775808 <= (n :: Integer) && n <= 9223372036854775807 ->
        Right [FLdcLong n]
      _ -> Left "lifecycle literal operand is outside the int64 machine model"
  | otherwise = Left "lifecycle literal operand is outside the int/word8 operand contract"
loadOperand _ _ = Left "lifecycle operand is outside the variable/literal contract"

-- | Value positions replay; state positions are erased and skipped.
isValueShape :: ArgShape -> Bool
isValueShape (ArgState _) = False
isValueShape ArgStateAny = False
isValueShape _ = True

-- | The implicit slot-1 Fiber receiver leads exactly those static
-- triples whose descriptor takes it first.
receiverOps :: LevelEmission -> [FinishedOp]
receiverOps (EmitHeapCall hc)
  | "(Lghcjvm/rts/Fiber;" `isPrefixOf` hcDesc hc = [FLoadRef 1]
receiverOps _ = []

-- | Word-lane agreement: a variable operand of a word/integer
-- fragment must resolve to a word local. Anything else is a
-- malformed program, never a silent mistranslation.
requireWordLane :: Scope -> AstArg -> Either String ()
requireWordLane scope (AstVar ident) = case Map.lookup (scopeKey ident) scope of
  Just (Local _ W) -> Right ()
  _ -> Left "lifecycle word operand rides a non-word local"
requireWordLane _ _ = Right ()

-- | Lower one classified chain level: push its operands in source
-- order, replay its exact emission, and bind its produced value (if
-- any) to a fresh local both the case binder and the alternative
-- binder name. The stack is empty at every level boundary.
lowerLevel :: ChainLevel -> Slots -> Scope -> Either String ([FinishedOp], Slots, Scope)
lowerLevel level slots scope = do
  -- State positions are erased: only value positions replay. The
  -- row's shapes name each position, so skipping is positional,
  -- never name-based.
  -- Positional value-operand walk: no intermediate 'zip' list and no
  -- 'length' passes; leftover row shapes are skipped exactly as the old
  -- @length paired == length args@ guard did, and a short argument list
  -- refuses with the same diagnostic
  -- (See Note [B3 Lifecycle Single-Pass] in 'ByteArrayLifecycleChain').
  valueArgs <- walkValueArgs (psArgs (clSig level)) (clArgs level)
  argOps <- concat <$> mapM (loadOperand scope) valueArgs
  -- A static triple taking the implicit Fiber receiver first (the
  -- charged allocation, which allocates then debits the current
  -- fiber once after success) loads slot 1 ahead of its operands;
  -- every other triple takes replayed operands only. An unknown word
  -- mask refuses here instead of emitting a silent no-op.
  let emission = lifecycleEmission level
  fragOps <- emissionOps emission
  -- Word/integer fragments replay exact machine words: a variable
  -- operand must ride a word local, never a lifted reference.
  -- Literals push longs by construction.
  _ <- case emission of
    EmitHeapCall _ -> Right ()
    _ -> mapM_ (requireWordLane scope) valueArgs
  let callOps = concat [receiverOps emission, argOps, fragOps]
  (storeOps, slots', scope') <- bindResult (clPrim level) (clAlt level) (clResultReps level)
    (clCaseBinder level) (clBinders level) slots scope
  Right (concat [callOps, storeOps], slots', scope')
  where
    -- The produced value rides locals both binders name: a Solo
    -- level binds its value through the single alternative binder,
    -- a default level through the case binder alone (its
    -- alternatives bind nothing), and a Unit level binds nothing.
    -- Anything else is a malformed layout, never a silent drop.
    bindResult prim alt reps caseBinder binders slotsNow scopeNow = case reps of
      [] -> case binders of
        [] -> Right ([], slotsNow, scopeNow)
        _ -> Left ("lifecycle level binds a value for a void primop: " ++ prim)
      [rep] -> do
        (slot, lane, slotsAfter) <- case rep of
          "unlifted" -> let (s, rest) = allocRef slotsNow in Right (s, R, rest)
          "word8" -> let (s, rest) = allocWord slotsNow in Right (s, W, rest)
          "word" -> let (s, rest) = allocWord slotsNow in Right (s, W, rest)
          "int" -> let (s, rest) = allocWord slotsNow in Right (s, W, rest)
          _ -> Left ("lifecycle level result is outside the word/ref contract: " ++ prim)
        let store = case lane of
              W -> FStoreWord slot
              R -> FStoreRef slot
            found = Local slot lane
        case (alt, binders) of
          (AltSolo, [binder])
            | map repSpelling (binderReps binder) == [rep] ->
                Right ([store], slotsAfter, Map.insert (scopeKey (binderIdent caseBinder)) found
                  (Map.insert (scopeKey (binderIdent binder)) found scopeNow))
          (AltSolo, _) ->
            Left ("lifecycle level binder layout disagrees with its case binder: " ++ prim)
          (_, []) ->
            Right ([store], slotsAfter, Map.insert (scopeKey (binderIdent caseBinder)) found scopeNow)
          (_, _) ->
            Left ("lifecycle level binder layout disagrees with its case binder: " ++ prim)
      _ -> Left ("lifecycle level result is outside the single-value contract: " ++ prim)
    walkValueArgs :: [ArgShape] -> [AstArg] -> Either String [AstArg]
    walkValueArgs (shape : shapes) (arg : args) = do
      rest <- walkValueArgs shapes args
      Right (if isValueShape shape then arg : rest else rest)
    walkValueArgs _ [] = Right []
    walkValueArgs [] (_ : _) =
      Left ("lifecycle level arguments disagree with its admitted row: " ++ clPrim level)

lowerLevels :: [ChainLevel] -> Slots -> Scope -> Either String ([FinishedOp], Slots, Scope)
lowerLevels [] slots scope = Right ([], slots, scope)
lowerLevels (level : rest) slots scope = do
  (ops, slots', scope') <- lowerLevel level slots scope
  (more, slots'', scope'') <- lowerLevels rest slots' scope'
  Right (ops ++ more, slots'', scope'')

-- | Lower the recognized let-no-escape fingerprint join: prove the
-- two call sites (default and @10@) with their int literal join
-- arguments, branch on the scrutinee, and replay the 37-level
-- integer/word tail plus the closing @+#@. The join formal rides
-- one word local; the stack is empty at the join boundary.
lowerTerminal :: AstExpr -> Slots -> Scope -> Integer -> Either String ([FinishedOp], Int, Slots)
lowerTerminal terminal slots scope label = case terminal of
  AstLetNoEscape _ [AstBind joinBinder joinRhs] body -> do
    (joinIdent, joinFormal, tailBody) <- case joinRhs of
      AstClosure _ _ _ [formal] joinBody _ _
        | map repSpelling (binderReps joinBinder) == ["lifted"]
        , map repSpelling (binderReps formal) == ["int"] ->
            Right (binderIdent joinBinder, formal, joinBody)
      _ -> Left "lifecycle join is not the recognized single-int-formal join point"
    -- The dispatch scrutinee is a nullary application of the
    -- discriminant variable: JSTG has no bare variable expression,
    -- so 'case n of' reads as 'AstApp n []'.
    (scrutOps, defaultLit, litLit) <- case body of
      AstCase (AstApp scrutIdent []) _ (PrimAlt rep) [AstAlt DefaultAlt [] defaultRhs, AstAlt (LitAlt (NumberLiteral "int" "10")) [] litRhs]
        | repSpelling rep == "int" -> dispatch scope joinIdent scrutIdent defaultRhs litRhs
      AstCase (AstApp scrutIdent []) _ (PrimAlt rep) [AstAlt (LitAlt (NumberLiteral "int" "10")) [] litRhs, AstAlt DefaultAlt [] defaultRhs]
        | repSpelling rep == "int" -> dispatch scope joinIdent scrutIdent defaultRhs litRhs
      _ -> Left "lifecycle terminal body is not the recognized default/10 join dispatch"
    let (joinSlot, slots') = allocWord slots
        scope' = Map.insert (scopeKey (binderIdent joinFormal)) (Local joinSlot W) scope
        eqLabel = "lc_eq10_" ++ show label
        joinLabel = "lc_join_" ++ show label
    (tailOps, resultSlot, slots'') <- lowerFingerprintTail tailBody scope' slots'
    Right ( concat
      [ scrutOps
      , [FLdcLong 10, FLCmp, FIfEq eqLabel]
      , [FLdcLong defaultLit, FStoreWord joinSlot, FGoto joinLabel]
      , [FLabel eqLabel, FLdcLong litLit, FStoreWord joinSlot]
      , [FLabel joinLabel]
      , tailOps
      ]
      , resultSlot, slots'')
  _ -> Left "lifecycle terminal is not the recognized let-no-escape fingerprint join"

dispatch :: Scope -> AstIdent -> AstIdent -> AstExpr -> AstExpr -> Either String ([FinishedOp], Integer, Integer)
dispatch scope joinIdent scrutIdent defaultRhs litRhs = do
  scrut <- loadOperand scope (AstVar scrutIdent)
  first <- case defaultRhs of
    AstApp fun [AstLitArg (NumberLiteral "int" v0)]
      | fun == joinIdent -> readLit "lifecycle join default argument" v0
    _ -> Left "lifecycle join default site is not the recognized $j call"
  second <- case litRhs of
    AstApp fun [AstLitArg (NumberLiteral "int" v1)]
      | fun == joinIdent -> readLit "lifecycle join lit-10 argument" v1
    _ -> Left "lifecycle join lit-10 site is not the recognized $j call"
  Right (scrut, first, second)
  where
    readLit ctx text = case reads text of
      [(n, "")] | -9223372036854775808 <= (n :: Integer) && n <= 9223372036854775807 -> Right n
      _ -> Left (ctx ++ " is outside the int64 machine model")

-- | Replay the proved fingerprint tail: each default level loads its
-- operands, applies its integer/word operation and binds its value;
-- the closing @+#@ stores the fingerprint word. Tail binders extend
-- the scope exactly like chain levels.
lowerFingerprintTail :: AstExpr -> Scope -> Slots -> Either String ([FinishedOp], Int, Slots)
lowerFingerprintTail tailBody scope slots = do
  (steps, tailEnd) <- classifyFingerprintTail tailBody
  (stepOps, slots', scope') <- lowerTailSteps steps slots scope
  (prim, args, _) <- fingerprintTerminalOp tailEnd
  unless (prim == "+#") (Left "lifecycle fingerprint terminal is not the closing +#")
  argOps <- concat <$> mapM (loadOperand scope') args
  let (resultSlot, slots'') = allocWord slots'
  Right (concat [stepOps, argOps, [FLAdd, FStoreWord resultSlot]], resultSlot, slots'')

lowerTailSteps :: [FingerprintStep] -> Slots -> Scope -> Either String ([FinishedOp], Slots, Scope)
lowerTailSteps [] slots scope = Right ([], slots, scope)
lowerTailSteps (step : rest) slots scope = do
  mapM_ (requireWordLane scope) (fpArgs step)
  argOps <- concat <$> mapM (loadOperand scope) (fpArgs step)
  let (slot, slots') = allocWord slots
  frag <- case fpPrim step of
    "*#" -> Right [FLMul]
    "+#" -> Right [FLAdd]
    "word8ToWord#" -> Right [FLdcLong 255, FLAnd]
    "word2Int#" -> Right []
    prim -> Left ("lifecycle fingerprint step is outside the admitted word/integer set: " ++ prim)
  unless (fpReps step == ["int"] || fpReps step == ["word"])
    (Left ("lifecycle fingerprint step result is outside the int/word contract: " ++ fpPrim step))
  let scope' = Map.insert (scopeKey (binderIdent (fpBinder step))) (Local slot W) scope
  (more, slots'', scope'') <- lowerTailSteps rest slots' scope'
  Right (concat [argOps, frag, [FStoreWord slot], more], slots'', scope'')
