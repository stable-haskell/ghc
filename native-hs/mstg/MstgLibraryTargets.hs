-- SPDX-License-Identifier: Apache-2.0
-- | Whole-module library compilation (@ghc --make -c@ with no
-- @--entry@ and no @entry@\/@main@ binder): every requested target
-- compiles the whole prepared module with no designated entry.
-- The driver supplies the selected JVM ABI and its verifier.
module MstgLibraryTargets (compileLibraryTargets) where

import qualified Data.ByteString as B
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Char (isDigit)
import qualified Data.List as List
import MstgAst
  ( MstgAlt (..)
  , MstgArg (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgConLayout (..)
  , MstgDataCon (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgRep (..)
  , MstgRhs (..)
  , MstgTyCon (..)
  )
import MstgBridge (toJstgDoc)
import MstgToCilDll (mstgToDll)
import MstgToLlvmBitcode (lowerDocWith)
import LlvmBitcodeWriter (encodeModule)
import MstgToWasmGc (compileWholeModule)
import WasmGcBinaryWriter (writeWasm)
import WasmGcVerifier (verifyWasmGcBytes)
import StgMultiTargetPipeline
  ( MultiTarget (..)
  , PipelineOpts (..)
  , TargetArtifact (..)
  , compileOneTarget
  , materializeWasmTopRefs
  , normalizeHeapReps
  , pipelineOptTier
  , prepareLinkedModule
  , targetName
  , targetProfile
  , validatePipelineInputs
  , validateTargetRequest
  )

-- | Compile a whole library module once per requested target, in
-- canonical target order, with no entry designated anywhere: @jvm@
-- keeps the verified boot-classes jar (verified by the caller's
-- parallel verifier), @clr@ uses the entry-less 'mstgToDll',
-- @llvm@ uses @lowerDocWith Nothing@ over the whole document (no
-- C main, no prune, recorded reps only -- nothing is synthesised),
-- and @wasmgc@ uses 'compileWholeModule' (every top kept and
-- exported under its own name). Native object targets have no
-- whole-module emission (their backends invoke one entry binder),
-- so they refuse by name before any artifact is written.
compileLibraryTargets
  :: ([MstgModule] -> IO (Either String B.ByteString))
  -> Bool -> [MultiTarget] -> [MstgModule]
  -> IO (Either String [TargetArtifact])
compileLibraryTargets archive opt targets modules = case modules of
  [] -> pure (Left "make: library -c: no input modules")
  -- A JVM archive carries one manifest per original module. Never
  -- flatten the graph to synthesize a library entry.
  (m0 : _) | targets == [TargetJvmJar] -> do
    result <- archive modules
    pure ((\jar -> [TargetArtifact TargetJvmJar jar m0]) <$> result)
  (m0 : _rest) -> case validatedAll of
    Left err -> pure (Left err)
    Right (ts, opts0, base) -> fmap sequence (mapM (oneTarget m0 opts0 base) ts)
  where
    validatedAll = do
      validated <- validatePipelineInputs modules
      ts <- validateTargetRequest targets
      let opts0 = PipelineOpts "" ts opt True
      base <- prepareLinkedModule opts0 validated
      pure (ts, opts0, foldIntegerApps base)
    oneTarget m0 opts0 base t = case t of
      TargetJvmJar -> do
        result <- archive modules
        pure ((\jar -> TargetArtifact TargetJvmJar jar m0) <$> result)
      TargetCilDll -> libWhole m0 opts0 base t
      TargetLlvmBc -> libWhole m0 opts0 base t
      TargetWasmGc -> libWhole m0 opts0 base t
      other -> pure (Left
        ("make: library -c: target " ++ targetName other
          ++ " needs --entry (native per-target backends invoke one entry binder; library mode has no entry)"))
    libWhole m0 opts0 base t = pure $ do
      scoped <- compileOneTarget (pipelineOptTier opts0) opts0 base t
      bytes <- emitWhole t scoped
      Right (TargetArtifact t bytes m0)
    emitWhole t scoped = case t of
      TargetCilDll -> prefixed t (mstgToDll scoped)
      TargetLlvmBc -> prefixed t $ do
        doc <- toJstgDoc (normalizeHeapReps scoped)
        lmod <- lowerDocWith Nothing doc
        Right (encodeModule lmod)
      TargetWasmGc -> prefixed t $ do
        wmod <- compileWholeModule (targetProfile TargetWasmGc) (materializeWasmTopRefs scoped)
        let bytes = writeWasm wmod
        _ <- verifyWasmGcBytes bytes
        Right bytes
      other -> Left ("make: library -c: unsupported whole-module target: " ++ targetName other)
    prefixed t action = case action of
      Left err -> Left (targetName t ++ ": " ++ err)
      Right x -> Right x

-- Note [Exact Integer Constant Folding (G37 Libfold)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned GHC at @-O0@ emits a defaulted @Integer@ literal addition
-- (@baseVal = 40 + 2@, type @Integer@) as saturated top-level @IS@
-- satellite binders feeding the @GHC.Internal.Num@ class-op
-- application @+ $fNumInteger sat40 sat2@ (see the captured
-- @-O0@ dump). The non-JVM whole-module emitters refuse that
-- class application outright (their @Num@ support covers only the
-- @Int@\/@Double@\/@Float@ dictionaries), while the @-O1@ dump of
-- the same source is already the folded @IS 42@ constructor.
-- So, on the shared prepared module before 'compileOneTarget',
-- replace an eligible application -- exact head and exact
-- @$fNumInteger@ dictionary identities, operands that resolve
-- through unique top-level binders to static @IS@ values -- with
-- the actual @IS@ constructor of the exact result, computed with
-- unbounded 'Integer' arithmetic and emitted only when the result
-- fits the signed 64-bit @IS@ payload (the RTS @IS@ box is a
-- @long@; see @BigNatOps.boxIS@). Anything else -- spoofed or
-- drifted identities, unknown or duplicate or cyclic operands,
-- unsupported operators, out-of-range results -- is left
-- byte-identical for the downstream fail-closed refusal. No
-- binder is renamed, dropped, or reordered: satellites stay in
-- place, thunks keep their update\/ccs shape, and only the
-- application node becomes the constructor its operands denote.
-- The JVM archive leg does not consume this module and is
-- untouched. See Note [Exact Integer Constant Folding (G37 Libfold)].
--
-- Lexical safety: an application folds only when its head, its
-- dictionary argument, and both operands are all unbound at the
-- fold site -- not in the locally bound set (let, case, and
-- closure argument binders, loop binders, or a closure's declared
-- free captures), which is threaded through every traversal
-- below. Any exact-identity collision with a local binder or
-- capture refuses, so a shadowing local can never be folded as
-- the class operator, the @$fNumInteger@ dictionary, or a static
-- satellite.
--
-- Termination: top-level static values are resolved once, up
-- front, by a memoized depth-first search over the top table
-- with an in-progress (visiting) set for cycles and a depth
-- bound ('maxResolveDepth'). Each unique top binder is evaluated
-- at most once and its result (success or failure) is cached, so
-- a repeated-satellite chain @x_{n+1} = x_n + x_n@ costs linear
-- work instead of the exponential re-evaluation a path-only
-- guard gives. A back-edge to an in-progress binder resolves to
-- "unknown" (never a value), and evaluations unwinding through
-- it cache "unknown" for their own binder, which is sound
-- because @+@, @-@ and @*@ are strict in both operands: a genuine
-- cycle has no finite static value. Depth-exceeded results also
-- cache as "unknown" (under-folding only, never a wrong value).

-- | Exact @GHC.Internal.Num@ class-op identity (unit, module,
-- namespace, parent and ordinal all pinned).
numIdent :: String -> MstgIdent
numIdent name =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Num") "v" name Nothing Nothing

-- | Exact @$fNumInteger@ dictionary identity.
numIntegerDict :: MstgIdent
numIntegerDict = numIdent "$fNumInteger"

-- | Exact @Integer@ tycon identity.
integerTycon :: MstgIdent
integerTycon =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Bignum.Integer") "t" "Integer" Nothing Nothing

-- | Exact @IS@ constructor identity.
isConIdent :: MstgIdent
isConIdent =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Bignum.Integer") "d" "IS" Nothing Nothing

-- | Signed 64-bit payload bounds of an @IS@ cell.
i64Min, i64Max :: Integer
i64Min = negate (2 ^ (63 :: Int))
i64Max = 2 ^ (63 :: Int) - 1

fitsI64 :: Integer -> Bool
fitsI64 n = n >= i64Min && n <= i64Max

-- | Strict decimal parse of an @int@ literal spelling: optional
-- minus, then digits only (no spaces, plus signs, or trailing junk).
parseIntLit :: String -> Maybe Integer
parseIntLit text = case text of
  ('-' : ds) | digits ds -> Just (negate (value ds))
  ds | digits ds -> Just (value ds)
  _ -> Nothing
  where
    digits ds = not (null ds) && all isDigit ds
    value ds = List.foldl' (\acc c -> acc * 10 + toInteger (fromEnum c - fromEnum '0')) 0 ds

-- | The module declares the exact @IS@ datacon (tag 1, one @int@
-- field under @Integer@) and its tycon lists @(IS, 1)@. Without
-- both declarations nothing folds.
isDeclared :: MstgModule -> Bool
isDeclared mm = conOk && tyOk
  where
    conOk = any matchCon (mstgDataCons mm)
    matchCon (MstgDataCon con parent tag arity layout) =
      con == isConIdent && parent == integerTycon && tag == 1 && arity == 1
        && layout == FieldReps [MstgRep "int"]
    tyOk = any matchTy (mstgTyCons mm)
    matchTy (MstgTyCon ty ctors) = ty == integerTycon && any (== (isConIdent, 1)) ctors

-- | Top-level right-hand sides by exact binder identity, plus the
-- set of identities bound more than once (ambiguous: never resolved).
data TopTable = TopTable
  { ttRhs :: Map.Map MstgIdent MstgRhs
  , ttDup :: Set.Set MstgIdent
  }

buildTopTable :: MstgModule -> TopTable
buildTopTable mm = TopTable (Map.fromList binds) dups
  where
    binds = [(binderIdent b, rhs) | MBindGroup _ bs <- mstgItems mm, MstgBind b rhs <- bs]
    counts = Map.fromListWith (+) [(i, 1 :: Int) | (i, _) <- binds]
    dups = Set.fromList [i | (i, n) <- Map.toList counts, n > 1]

-- | Fold eligible @$fNumInteger@ @(+,-,*)@ applications over
-- static @IS@ operands anywhere in the module (see the note above).
foldIntegerApps :: MstgModule -> MstgModule
foldIntegerApps mm
  | not (isDeclared mm) = mm
  | otherwise = mm {mstgItems = map foldItem (mstgItems mm)}
  where
    tt = buildTopTable mm
    -- Static values of all unique top binders, resolved once for
    -- the whole module (see the termination paragraph above).
    topValues = resolveTopValues tt
    foldItem (MBindGroup rec binds) =
      MBindGroup rec (map (foldBind Set.empty) binds)
    foldItem item@(MStringItem _ _) = item
    foldBind bound (MstgBind b rhs) = MstgBind b (foldRhs bound rhs)
    foldRhs bound rhs = case rhs of
      MClosure u c free args body tr dd ->
        -- Declared captures are locals of the enclosing scope
        -- from the body's point of view: they shadow top-level
        -- identities exactly like argument binders do.
        let bound' = bound `Set.union` Set.fromList free
              `Set.union` Set.fromList (map binderIdent args)
        in MClosure u c free args (foldExpr bound' body) tr dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (foldExpr bound body)
      MSingleEntry body -> MSingleEntry (foldExpr bound body)
      MSelector _ _ _ -> rhs
    foldExpr bound expr = case expr of
      MApp f args -> case appValue topValues bound f args of
        Just r -> MCon isConIdent [MLitArg (NumberLit "int" (show r))]
        Nothing -> expr
      MVar _ -> expr
      MLit _ -> expr
      MCon _ _ -> expr
      MOp _ _ _ _ -> expr
      MCase scrut b ty alts ->
        MCase (foldExpr bound scrut) b ty (map (foldAlt bound b) alts)
      MLet rec binds body -> MLet rec (map (foldBind bound') binds) (foldExpr bound' body)
        where bound' = bound `Set.union` bindSet binds
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (map (foldBind bound') binds) (foldExpr bound' body)
        where bound' = bound `Set.union` bindSet binds
      MTick s body -> MTick s (foldExpr bound body)
      MDirectCall _ _ _ -> expr
      MPureRecCall _ _ _ _ -> expr
      MUnboxedReturn _ _ -> expr
      MAllocCon _ _ _ -> expr
      MAllocSelector _ _ _ -> expr
      MSpeculativeEval n fast fallback ->
        MSpeculativeEval n (foldExpr bound fast) (foldExpr bound fallback)
      MRegionVirtualCon _ _ -> expr
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole input (foldExpr (Set.insert (binderIdent hole) bound) nil) cons elemFn tailFn
      MManagedSlice _ _ _ -> expr
      MSimdCountedLoop n idx boundArg body ->
        MSimdCountedLoop n idx boundArg (foldExpr (Set.insert (binderIdent idx) bound) body)
      MMakeHaskellWeak _ _ _ -> expr
      MChargeBytes n body -> MChargeBytes n (foldExpr bound body)
    bindSet binds = Set.fromList [binderIdent b | MstgBind b _ <- binds]
    foldAlt bound scrutBinder (MstgAlt con binders body) =
      let bound' = bound `Set.union` Set.fromList (binderIdent scrutBinder : map binderIdent binders)
      in MstgAlt con binders (foldExpr bound' body)

-- | Exact value of an eligible application at a fold site: exact
-- head\/dict identities, @(+,-,*)@ over operands with known
-- static values, result inside the signed 64-bit @IS@ payload.
-- The head and the dictionary argument must also be unbound at
-- the site (see the lexical-safety paragraph above): a locally
-- bound or captured identity never folds, whatever it is named.
appValue :: Map.Map MstgIdent Integer -> Set.Set MstgIdent -> MstgIdent -> [MstgArg] -> Maybe Integer
appValue topValues bound f args = case args of
  [MVarArg d, a, b]
    | d == numIntegerDict
    , f == numIdent opName
    , opName `elem` ["+", "-", "*"]
    , not (Set.member f bound)
    , not (Set.member d bound) -> do
        x <- argValue topValues bound a
        y <- argValue topValues bound b
        combineOp opName x y
  _ -> Nothing
  where
    opName = miName f

-- | Static value of an operand argument at a fold site: a
-- variable (not locally bound or captured) whose top-level
-- static value was resolved by 'resolveTopValues'.
argValue :: Map.Map MstgIdent Integer -> Set.Set MstgIdent -> MstgArg -> Maybe Integer
argValue _ _ (MLitArg _) = Nothing
argValue topValues bound (MVarArg ident)
  | Set.member ident bound = Nothing
  | otherwise = Map.lookup ident topValues

-- | Apply an eligible operator, refusing results outside the
-- signed 64-bit @IS@ payload (no truncation, ever).
combineOp :: String -> Integer -> Integer -> Maybe Integer
combineOp opName x y = case opName of
  "+" -> checked (x + y)
  "-" -> checked (x - y)
  "*" -> checked (x * y)
  _ -> Nothing
  where
    checked r = if fitsI64 r then Just r else Nothing

-- | Maximum top-binder dependency depth resolved statically.
-- Beyond it a binder is simply "unknown" and its applications
-- stay unfolded for the downstream fail-closed refusal.
maxResolveDepth :: Int
maxResolveDepth = 1024

-- | Memo table for 'resolveTop': every completed binder maps to
-- its static value, or to 'Nothing' when it has none (unknown,
-- cyclic, duplicated, unsupported, or overflowing).
type TopMemo = Map.Map MstgIdent (Maybe Integer)

-- | Static values of all uniquely bound top-level binders,
-- resolved once for the whole module. The memo is threaded
-- through every binder in canonical (map) order, so each binder
-- is evaluated at most once no matter how many satellites refer
-- to it. Only successful resolutions are returned.
resolveTopValues :: TopTable -> Map.Map MstgIdent Integer
resolveTopValues tt = Map.fromList [(i, v) | (i, Just v) <- Map.toList memo]
  where
    memo = List.foldl' step Map.empty (Map.keys (ttRhs tt))
    step m ident = fst (resolveTop tt m Set.empty 0 ident)

-- | Static value of one top-level binder, memoized and
-- cycle-safe. A binder already in the visiting set (a back-edge
-- on the current dependency path) resolves to "unknown" without
-- touching the memo; the binder whose evaluation unwinds
-- through that edge then caches its own "unknown", which is
-- sound for strict operators (see the note above). Ambiguous
-- (duplicated) identities never resolve.
resolveTop :: TopTable -> TopMemo -> Set.Set MstgIdent -> Int -> MstgIdent -> (TopMemo, Maybe Integer)
resolveTop tt memo visiting depth ident
  | Set.member ident (ttDup tt) =
      (Map.insert ident Nothing memo, Nothing)
  | Just known <- Map.lookup ident memo = (memo, known)
  | Set.member ident visiting = (memo, Nothing)
  | depth > maxResolveDepth = (memo, Nothing)
  | otherwise = case Map.lookup ident (ttRhs tt) of
      Nothing -> (Map.insert ident Nothing memo, Nothing)
      Just rhs ->
        let (memo', v) = evalRhsTop tt memo (Set.insert ident visiting) (depth + 1) rhs
        in (Map.insert ident v memo', v)

-- | Static value of a top-level right-hand side under the memo.
-- A closure qualifies only with no captures and no arguments, so
-- the body is evaluated in top-level scope with no local binders
-- in play; every other binder-carrying form is "unknown".
evalRhsTop :: TopTable -> TopMemo -> Set.Set MstgIdent -> Int -> MstgRhs -> (TopMemo, Maybe Integer)
evalRhsTop tt memo visiting depth rhs = case rhs of
  MConRhs _ con args _ -> (memo, conValue con args)
  MClosure _ _ free args body _ _
    | null free && null args -> evalExprTop tt memo visiting depth body
  MClosure _ _ _ _ _ _ _ -> (memo, Nothing)
  MThunk body -> evalExprTop tt memo visiting depth body
  MSingleEntry body -> evalExprTop tt memo visiting depth body
  _ -> (memo, Nothing)

-- | Static value of an exact @IS@ constructor application with a
-- single in-range @int@ literal payload.
conValue :: MstgIdent -> [MstgArg] -> Maybe Integer
conValue con [MLitArg (NumberLit "int" text)]
  | con == isConIdent = do
      v <- parseIntLit text
      if fitsI64 v then Just v else Nothing
conValue _ _ = Nothing

-- | Static value of a top-level expression under the memo:
-- @IS@ constructor, exact eligible application, variable alias,
-- or tick. Anything else (lets, cases, calls, selectors) is not
-- a known static value. Only binder-free forms are descended
-- into, so no local binder is ever in scope here and the exact
-- head\/dict identities are checked against top scope directly.
evalExprTop :: TopTable -> TopMemo -> Set.Set MstgIdent -> Int -> MstgExpr -> (TopMemo, Maybe Integer)
evalExprTop tt memo visiting depth expr = case expr of
  MCon con args -> (memo, conValue con args)
  MVar ident -> resolveTop tt memo visiting depth ident
  MApp f args -> evalAppTop tt memo visiting depth f args
  MTick _ body -> evalExprTop tt memo visiting depth body
  _ -> (memo, Nothing)

-- | Static value of an eligible application in top-level scope,
-- threading the memo through both operands in order.
evalAppTop :: TopTable -> TopMemo -> Set.Set MstgIdent -> Int -> MstgIdent -> [MstgArg] -> (TopMemo, Maybe Integer)
evalAppTop tt memo visiting depth f args = case args of
  [MVarArg d, a, b]
    | d == numIntegerDict
    , f == numIdent opName
    , opName `elem` ["+", "-", "*"] ->
      case evalArgTop tt memo visiting depth a of
        (memo1, Nothing) -> (memo1, Nothing)
        (memo1, Just x) -> case evalArgTop tt memo1 visiting depth b of
          (memo2, Nothing) -> (memo2, Nothing)
          (memo2, Just y) -> (memo2, combineOp opName x y)
  _ -> (memo, Nothing)
  where
    opName = miName f

-- | Static value of an operand argument in top-level scope.
evalArgTop :: TopTable -> TopMemo -> Set.Set MstgIdent -> Int -> MstgArg -> (TopMemo, Maybe Integer)
evalArgTop _ memo _ _ (MLitArg _) = (memo, Nothing)
evalArgTop tt memo visiting depth (MVarArg ident) =
  resolveTop tt memo visiting depth ident
