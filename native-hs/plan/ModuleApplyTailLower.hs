-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-derived application of a lifted binding value. No callable arity
-- or imported argument representations are inferred from an absent LF.
--
-- This bounded lane admits closed tail spines with static lifted operands,
-- signed machine-word literals and erased void#. It emits one Apply helper
-- call, with surplus actuals represented by explicit APPLY frames in reverse
-- order. Static tables keep every reference rooted across reserve; the failure
-- edge returns reserveFailed immediately, so it never resumes this expression.
module ModuleApplyTailLower
  ( staticWordLiteral
  , applyValueCallee
  , lowerApplyTailMethod
  ) where

import Control.Monad (unless)
import Text.Read (readMaybe)
import qualified Data.Map.Strict as Map
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleRefTailLower

-- | A unique, non-dead-ending external lifted binding is a value proof, not
-- a FUNCTION/THUNK proof. Generic external lookup requires an unnumbered
-- identity; ordinal owned binders and typed CAF operands remain independent. A declared function at its exact arity stays on
-- the old direct-call path. All other application arities use its value.
-- A unique owned non-recursive lifted CAF uses its existing cell as a value;
-- Apply enters that cell before applying the actuals to its result.
applyValueCallee :: AstDoc -> AstIdent -> Int -> Bool
applyValueCallee doc callee actuals = callee /= voidPrimIdentity && (ownedCaf || externalValue)
  where
  ownedCaf = actuals > 0 && case
    [(rec,b,r) | AstBindGroup rec binds <- astItems doc, AstBind b r <- binds, binderIdent b == callee] of
    [(False, AstBinder _ [AstRep "lifted"] _, AstClosure "updatable" "caf" [] [] _ (Just [AstRep "lifted"]) Nothing)] ->
      case topKey callee of
        Just key -> LM.identUnit key == astUnit doc && LM.identModule key == astModule doc
          && null [() | AstExternal target _ _ _ _ _ <- astExternals doc, target == callee]
        _ -> False
    _ -> False
  externalValue = case
    [ (arity, lf, reps, dead)
    | AstExternal ident arity lf _ reps dead <- astExternals doc, ident == callee ] of
    [(arity, lf, Just [AstRep "lifted"], dead)] ->
      maybe False ((== Nothing) . LM.identOrd) (topKey callee) && dead /= Just True
        && not (lf == "function" && arity == toInteger actuals)
    _ -> False

topKey :: AstIdent -> Maybe LM.Identity
topKey (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
  | not (null unit), not (null modul), not (null name)
  , maybe True (\n -> n >= 0 && n <= 2147483647) ordinal =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
topKey _ = Nothing

data Actual = Ref Int | Word Integer | Void deriving (Eq, Show)

-- | Re-derive the whole method from the bound AST and authoritative context.
-- The common REF alternative supplies placement only; this function owns the
-- distinct value-application semantics and never calls the saturated lowerer.
lowerApplyTailMethod :: RefContext -> String -> String -> AstDoc -> AstItem -> Either String FinishedMethod
lowerApplyTailMethod ctx docHash srcHash doc item = do
  validateRefContext doc ctx
  owner <- refOwner doc
  (binder, rhs) <- case item of
    AstBindGroup False [AstBind b r] -> Right (b, r)
    _ -> Left "apply tail needs one non-recursive binding"
  ident <- maybe (Left "apply tail caller is not a top-level binding") Right (topKey (binderIdent binder))
  unless (LM.identUnit ident == astUnit doc && binderReps binder == [AstRep "lifted"]
      && binderExported binder /= Nothing)
    (Left "apply tail caller binder is not an owned lifted binding")
  (kind, formals, callee, args) <- case rhs of
    AstClosure update _ free formals (AstApp callee args) (Just [AstRep "lifted"]) Nothing
      | null free, update == "updatable", null formals -> Right (Thunk, formals, callee, args)
      | null free, update == "reentrant", not (null formals), all voidFormal formals ->
          Right (Function, formals, callee, args)
    _ -> Left "apply tail closure is outside the closed tail shape"
  unless (not (null args) && applyValueCallee doc callee (length args))
    (Left "apply tail callee lacks a generic lifted value proof")
  caller <- case Map.lookup (LM.identityKey ident) declsMap of
    Just d | ridKind d == kind, ridArity d == length formals -> Right d
    _ -> Left "apply tail caller declaration disagrees with the AST"
  target <- staticOf callee
  -- The additive owned-CAF route must retain its source-derived cell and
  -- THUNK declaration; a generic closure slot is not a CAF lifecycle proof.
  case topKey callee of
    Just key | LM.identUnit key == astUnit doc && LM.identModule key == astModule doc -> do
      unless (Map.lookup (LM.identityKey key) kindsMap == Just RefCafCell)
        (Left "apply tail owned CAF needs its proven CAF cell")
      case Map.lookup (LM.identityKey key) declsMap of
        Just d | ridKind d == Thunk, ridArity d == 0 -> pure ()
        _ -> Left "apply tail owned CAF needs its unique THUNK declaration"
    _ -> pure ()
  actuals <- mapM actualOf args
  (first, surplus) <- case actuals of
    a : rest -> Right (a, rest)
    [] -> Left "apply tail requires a nonempty actual spine"
  let code = reserveFrames surplus
        ++ concatMap (pushActual owner) (reverse surplus)
        ++ [FLoadRef 1] ++ loadStatic owner target ++ applyFirst owner first
      info = MethodInfo (ridInfoIndex caller) kind refEntryLabel (length formals) 0 0 0 0 False
  pure (FinishedMethod ident owner (ridLabel caller) refDescriptor docHash srcHash 2 [info]
    (FLabel refEntryLabel : code))
  where
    voidFormal (AstBinder ident reps exported) =
      ident == AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)
        && null reps && exported == Nothing
    -- Prebuilt per-method table indexes: per-operand slot and kind
    -- probes are @O(log N)@ instead of linear scans. The context is
    -- validated before any lowering, so each key maps to its unique
    -- row (See Note [B3 Plan Fp Mod Perf]).
    staticsMap = Map.fromList [(LM.identityKey k, n) | (n, k) <- zip [0 :: Int ..] (rcStatics ctx)]
    kindsMap = Map.fromList [(LM.identityKey k, kind) | (k, kind) <- rcStaticKinds ctx]
    declsMap = Map.fromList [(LM.identityKey (ridIdentity d), d) | d <- rcDecls ctx]
    staticOf var = do
      key <- maybe (Left "apply tail operand is not a top-level binding") Right (topKey var)
      let keyStr = LM.identityKey key
      slot <- maybe (Left "apply tail value has no statics slot") Right (Map.lookup keyStr staticsMap)
      unless (Map.lookup keyStr kindsMap `elem`
          map Just [RefClosureValue, RefCafCell, RefConValue, RefEvaluatedClosure])
        (Left "apply tail value static kind is not lifted")
      pure slot
    actualOf (AstVar var) | var == voidPrimIdentity = Right Void
    actualOf (AstVar var) = Ref <$> staticOf var
    actualOf (AstLitArg lit) = Word <$> staticWordLiteral lit

fiber :: String
fiber = "ghcjvm.rts.Fiber"

loadStatic :: String -> Int -> [FinishedOp]
loadStatic owner slot =
  [FLoadRef 0, FGetField owner "statics" "[Ljava/lang/Object;", FLdcInt slot, FArrayLoad]

-- One aggregate reservation precedes every push. Each frame consumes one
-- reference for its Info; REF frames additionally consume one payload reference.
reserveFrames :: [Actual] -> [FinishedOp]
reserveFrames [] = []
reserveFrames xs =
  [ FLoadRef 1, FLdcInt (length [() | Word _ <- xs])
  , FLdcInt (length xs + length [() | Ref _ <- xs])
  , FInvokeVirtual fiber "reserve" "(II)Z", FIfNe "apply_reserved"
  , FLoadRef 1, FInvokeVirtual fiber "reserveFailed" "()I", FIReturn
  , FLabel "apply_reserved" ]

pushActual :: String -> Actual -> [FinishedOp]
pushActual owner actual = payload ++
  [ FLoadRef 1, FInvokeStatic "ghcjvm.rts.ApplyFrame" frame "()Lghcjvm/rts/Info;"
  , FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V" ]
  where
    (payload, frame) = case actual of
      Ref slot -> ([FLoadRef 1] ++ loadStatic owner slot
        ++ [FInvokeVirtual fiber "pushR" "(Ljava/lang/Object;)V"], "ref")
      Word value -> ([FLoadRef 1, FLdcLong value, FInvokeVirtual fiber "pushW" "(J)V"], "word")
      Void -> ([], "voidFrame")

applyFirst :: String -> Actual -> [FinishedOp]
applyFirst owner actual = arg ++
  [FInvokeStatic "ghcjvm.rts.Apply" method descriptor, FIReturn]
  where
    (arg, method, descriptor) = case actual of
      Ref slot -> (loadStatic owner slot, "applyRef", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I")
      Word value -> ([FLdcLong value], "applyWord", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I")
      Void -> ([], "applyVoid", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")

-- | Existing static word carrier, re-derived from a source machine literal.
-- Unsigned spellings retain their 64-bit pattern as a signed JVM long.
-- Other literal types and out-of-range values refuse before assembly.
staticWordLiteral :: AstLiteral -> Either String Integer
staticWordLiteral (NumberLiteral typ text)
  | Just value <- readMaybe text
  , typ `elem` ["int", "int64"]
  , value >= negate (2 ^ (63 :: Int)), value < 2 ^ (63 :: Int) = Right value
  | Just value <- readMaybe text
  , typ `elem` ["word", "word64"]
  , value >= 0, value < 2 ^ (64 :: Int) =
      Right (if value >= 2 ^ (63 :: Int) then value - 2 ^ (64 :: Int) else value)
staticWordLiteral _ = Left "static argument is not a 64-bit machine-word literal"
