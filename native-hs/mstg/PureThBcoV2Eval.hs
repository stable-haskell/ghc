-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | Hermetic splice evaluation through @BCOv2@.
--
-- A supported integer splice expression is lowered to a closed
-- 'MstgModule', compiled with 'MstgToBcoV2.compileMstgModule', and
-- executed with 'BcoV2Interp.runFunction' under fixed 64-bit abstract
-- semantics and a deterministic fuel budget ('cfgFuel'). The integer
-- result is spliced back as a 'LitE' node.
--
-- Supported splice language (documented subset; anything else fails
-- closed with 'UnsupportedExp'):
--
-- * integer literals ('IntegerL', 'IntPrimL');
-- * @+@, @-@, @*@, @quot@, @rem@, comparisons, bitwise @and@\/@or@\/@xor@
--   written as 'InfixE' over the matching operator name;
-- * @negate e@;
-- * @if c then t else f@ over a comparison condition;
-- * @case@ over integer literals with a wildcard default, plus a
--   single variable pattern binding the scrutinee;
-- * infix operators in prefix application form (@quot 10 3@) and
--   'UInfixE' (unparenthesised-operator) spelling, which lower
--   through the same operator table as 'InfixE';
-- * @let@ value bindings (@ValD (VarP n)@) in A-normal case-of-value
--   form (the same shape strict primop operands use), including shadowing
--   and nesting; a non-terminating splice such as
--   @let loop = loop in loop@ lowers to a call of a top-level recursive
--   spinner whose interpretation deterministically exhausts 'cfgFuel'
--   and fails closed with 'FuelExhausted' (never hangs, never touches
--   @iserv@).
--
-- There are no @iserv@ round-trips and no target-VM invocations: the
-- reference interpreter runs entirely in-process. The same module is
-- runnable for every target in 'crossTargets' by only varying
-- 'mstgTarget'; evaluation agrees on all of them.
module PureThBcoV2Eval
  ( EvalConfig (..)
  , defaultEvalConfig
  , SpliceError (..)
  , SpliceResult (..)
  , crossTargets
  , evalSpliceInt
  , evalSplice
  , evalDeterministic
  , evalCrossTargetAgree
  , buildSpliceModule
  , lowerSpliceExp
  , usedPrimops
  , renderSpliceError
  , validateBco
  , spliceEntryName
  , expDepth
  , expandUnit
  , expandUnitPat
  , expandExp
  , expandPat
  , expandNestedLoc
  , expandSpliceLit
  , spliceCheckBounds
  , spliceCheckGate
  ) where

-- Note [PureTH BCO fuel and depth]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Interpretation is fuel-bounded ('cfgFuel' threads through
-- 'BcoV2Interp', exhausting to 'FuelExhausted', never hanging), but
-- fuel alone does not bound lowering work: a deeply nested splice
-- expression lowers to a proportionally deep module before the
-- interpreter sees it. 'ecMaxDepth' caps the static nesting depth of
-- the evaluation spine ('expDepth': expressions, statements, bodies,
-- guards, ranges, clauses, matches, and declaration bodies; patterns
-- and types are leaves because lowering and expansion never recurse
-- into them). 'checkBounds' refuses negative fuel and over-deep
-- inputs deterministically at every entry point ('evalSplice',
-- 'buildSpliceModule', 'expandExp') before any lowering, so no input
-- can force unbounded lowering work or evaluator stack growth.

-- Note [PureTH BCO v2 payloads]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'compileMstgModule' is total over 'MstgModule', but totality over the
-- managed AST does not prove the artifact is well-formed: a corrupt
-- payload (empty function table, out-of-range indices, bad widths)
-- must fail closed with 'CorruptBco' before 'runFunction' sees it.
-- 'validateBco' runs the third-party structural validator
-- ('BcoV2Ast.validateModule') plus the empty-table check; 'runModule'
-- is the single choke point, so no splice path can bypass it. Fuel
-- exhaustion stays deterministic: 'checkBounds' refuses negative fuel
-- up front and 'OutOfFuel' maps to 'FuelExhausted'.

import Data.Char (isSpace)
import qualified Data.Map.Strict as Map
import MstgAst
import MstgToBcoV2 (compileMstgModule)
import BcoV2Ast (BcoV2Module (..), validateModule)
import BcoV2Interp
import PureThAst
import PureThDerive (expandQuasiQuoter, expandQuasiPat, stringPrimLChecked)
import PureThImpurityGate (ImpurityDiagnosis, GateResult (..), checkExp, checkEvalTrace, checkQuoterName)
import PureThReify (isImmutableLit)
import PureThParser (SpliceUnit (..))

-- | Evaluation configuration: fixed fuel and a static nesting-depth
-- bound, plus the target triple the module is stamped with (semantics
-- are target independent). See Note [PureTH BCO fuel and depth].
data EvalConfig = EvalConfig
  { ecFuel :: Int
  , ecMaxDepth :: Int
  , ecTarget :: String
  , ecOccurrence :: (Int, Int)
  } deriving (Eq, Show)

-- | Default configuration: generous deterministic fuel, a 256-level
-- nesting bound, JVM target.
defaultEvalConfig :: EvalConfig
defaultEvalConfig = EvalConfig
  { ecFuel = 100000
  , ecMaxDepth = 256
  , ecTarget = "jvm-unknown-java25-ghc"
  , ecOccurrence = (1, 1)
  }

-- | Every target 'PureTH' splices must agree on: the full seven-target
-- cross-compilation matrix (JVM, CLR, WasmGC, and four native backends).
crossTargets :: [String]
crossTargets =
  [ "jvm-unknown-java25-ghc"
  , "clr-unknown-net10-ghc"
  , "wasm32-wasi-wasmgc-ghc"
  , "aarch64-apple-darwin"
  , "x86_64-unknown-linux"
  , "riscv64-unknown-linux"
  , "armv7a-unknown-linux-gnueabihf"
  ]

-- | Splice failures (closed, deterministic).
data SpliceError
  = GateRefusals [ImpurityDiagnosis]
  | UnsupportedExp String
  | InterpFailed String
  | FuelExhausted Int
  | SpliceTooDeep Int Int
  | CorruptBco String
  deriving (Eq, Show)

-- | A successful splice evaluation.
data SpliceResult = SpliceResult
  { srValue :: Integer
  , srExp :: Exp
  , srPrimops :: [String]
  } deriving (Eq, Show)

-- | Render a splice error for CLI diagnostics.
renderSpliceError :: SpliceError -> String
renderSpliceError e = case e of
  GateRefusals ds -> "impurity gate refused: " ++ show (length ds) ++ " diagnostic(s)"
  UnsupportedExp s -> "unsupported splice expression: " ++ s
  InterpFailed s -> "BCOv2 interpretation failed: " ++ s
  FuelExhausted n -> "splice fuel exhausted after " ++ show n ++ " steps"
  SpliceTooDeep d b ->
    "splice nesting depth " ++ show d ++ " exceeds bound " ++ show b
  CorruptBco s -> "BCOv2 payload rejected: " ++ s

-- | Evaluate an integer splice to its value.
evalSpliceInt :: EvalConfig -> Exp -> Either SpliceError Integer
evalSpliceInt cfg e = fmap srValue (evalSplice cfg e)

-- Note [PureTH BCO determinism]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Splice evaluation is a pure function of (config, expression): the
-- lowering supply starts at a fixed ordinal, the module is closed and
-- target-stamped only, and interpretation is fuel-bounded with no
-- environment reads. 'evalDeterministic' makes that contract
-- executable at the choke point: it evaluates twice and refuses any
-- divergence (value, spliced literal, or primop trace) as a closed
-- 'InterpFailed' instead of returning one run's answer unchecked.
-- 'evalCrossTargetAgree' extends the same check across
-- 'crossTargets': every leg must agree on the value, or agree on the
-- identical closed failure; a mixed or divergent matrix fails closed
-- with a deterministic rendering (leg outcomes in 'crossTargets'
-- order), never a first-leg accident.

-- | Evaluate twice and require identical outcomes: equal
-- 'SpliceResult's (value, spliced literal, primop trace) succeed;
-- equal failures propagate unchanged; any divergence fails closed
-- with 'InterpFailed'. See Note [PureTH BCO determinism].
evalDeterministic :: EvalConfig -> Exp -> Either SpliceError SpliceResult
evalDeterministic cfg e =
  let first = evalSplice cfg e
      second = evalSplice cfg e
  in case first of
    Right r1 -> case second of
      Right r2 -> if r1 == r2 then Right r1
        else Left (InterpFailed ("nondeterministic splice value: "
          ++ show (srValue r1) ++ " vs " ++ show (srValue r2)))
      Left err2 -> Left (InterpFailed ("nondeterministic splice outcome: value "
        ++ show (srValue r1) ++ " vs " ++ renderSpliceError err2))
    Left err1 -> case second of
      Right r2 -> Left (InterpFailed ("nondeterministic splice outcome: "
        ++ renderSpliceError err1 ++ " vs value " ++ show (srValue r2)))
      Left err2 -> if err1 == err2 then Left err1
        else Left (InterpFailed ("nondeterministic splice failure: "
          ++ renderSpliceError err1 ++ " vs " ++ renderSpliceError err2))

-- | Evaluate under every member of 'crossTargets' (the config target
-- is overridden per leg) and require agreement: all legs returning
-- the same integer yields that integer; all legs failing with the
-- same 'SpliceError' yields that failure; anything else fails closed
-- with 'InterpFailed' rendering every leg in 'crossTargets' order.
-- The matrix has seven entries, so the check is linear and the
-- rendering stays bounded. See Note [PureTH BCO determinism].
evalCrossTargetAgree :: EvalConfig -> Exp -> Either SpliceError Integer
evalCrossTargetAgree cfg e = case map leg crossTargets of
  outcomes -> case outcomes of
    (first : rest)
      | all (== first) rest -> first
      | otherwise -> Left (InterpFailed ("cross-target divergence: " ++ agreementDrift outcomes))
    [] -> Left (InterpFailed "cross-target divergence: empty target matrix")
  where
    leg t = evalSpliceInt cfg { ecTarget = t } e
    agreementDrift outcomes =
      unwords (zipWith (\t o -> t ++ "=" ++ showOutcome o) crossTargets outcomes)
    showOutcome o = either renderSpliceError show o

-- | Refuse out-of-budget inputs before any lowering. Negative fuel
-- is already exhausted; over-deep inputs would force unbounded
-- lowering work. See Note [PureTH BCO fuel and depth].
checkBounds :: EvalConfig -> Exp -> Either SpliceError ()
checkBounds cfg e
  | ecFuel cfg < 0 = Left (FuelExhausted (ecFuel cfg))
  | blankTarget (ecTarget cfg) = Left (UnsupportedExp "blank target triple")
  | d > ecMaxDepth cfg = Left (SpliceTooDeep d (ecMaxDepth cfg))
  | otherwise = Right ()
  where
    d = expDepth e
    -- Full whitespace class: a blank triple stamps modules and
    -- cache entries under no target at all. Shared wording with
    -- the cross-target cache choke point ('evalEpochCached').
    blankTarget s = all isSpace s || '\NUL' `elem` s

-- | Static nesting depth of the evaluation spine: one plus the
-- deepest child, over expressions, statements, bodies, guards,
-- ranges, clauses, matches, and declaration bodies. Patterns, types,
-- and names are leaves (lowering and expansion never recurse into
-- them), so they contribute nothing.
expDepth :: Exp -> Int
expDepth e = case e of
  VarE _ -> 1
  ConE _ -> 1
  LitE _ -> 1
  AppE f x -> 1 + max (expDepth f) (expDepth x)
  AppTypeE f _ -> 1 + expDepth f
  InfixE ml o mr -> 1 + max3 (maybeDepth ml) (expDepth o) (maybeDepth mr)
  UInfixE a o b -> 1 + max3 (expDepth a) (expDepth o) (expDepth b)
  ParensE x -> 1 + expDepth x
  LamE _ b -> 1 + expDepth b
  LamCaseE cs -> 1 + maxDepthsBy clauseDepth cs
  TupE xs -> 1 + maxDepthsBy maybeDepth xs
  UnboxedTupE xs -> 1 + maxDepthsBy maybeDepth xs
  UnboxedSumE x _ _ -> 1 + expDepth x
  ListE xs -> 1 + maxDepthsBy expDepth xs
  SigE x _ -> 1 + expDepth x
  LetE ds b -> 1 + max (maxDepthsBy decDepth ds) (expDepth b)
  CaseE s ms -> 1 + max (expDepth s) (maxDepthsBy matchDepth ms)
  CondE c t f -> 1 + max3 (expDepth c) (expDepth t) (expDepth f)
  MultiIfE gs -> 1 + maxDepthsBy pairDepth gs
  DoE ss -> 1 + maxDepthsBy stmtDepth ss
  CompE ss -> 1 + maxDepthsBy stmtDepth ss
  ArithSeqE r -> 1 + rangeDepth r
  TExpE x -> 1 + expDepth x
  SpliceE _ _ x -> 1 + expDepth x
  QuoteE _ _ -> 1
  QuasiE _ _ -> 1
  where
    maybeDepth Nothing = 0
    maybeDepth (Just x) = expDepth x
    pairDepth (g, x) = max (guardDepth g) (expDepth x)
    max3 a b c = max a (max b c)

-- | Deepest mapped depth; empty is zero. Strict tail loop: no
-- intermediate depth list and no lazy accumulator (was
-- @foldr max 0 . map f@, allocating one thunk per element).
maxDepthsBy :: (a -> Int) -> [a] -> Int
maxDepthsBy f xs = go 0 xs
  where
    go acc [] = acc
    go acc (x : rest) =
      let acc' = max acc (f x)
      in acc' `seq` go acc' rest

-- | Statement depth on the evaluation spine.
stmtDepth :: Stmt -> Int
stmtDepth s = case s of
  BindS _ x -> 1 + expDepth x
  LetS ds -> 1 + maxDepthsBy decDepth ds
  NoBindS x -> 1 + expDepth x
  ParS xss -> 1 + maxDepthsBy (maxDepthsBy stmtDepth) xss

-- | Body depth on the evaluation spine.
bodyDepth :: Body -> Int
bodyDepth b = case b of
  NormalB x -> 1 + expDepth x
  GuardedB gs -> 1 + maxDepthsBy (\(g, x) -> max (guardDepth g) (expDepth x)) gs

-- | Guard depth on the evaluation spine.
guardDepth :: Guard -> Int
guardDepth g = case g of
  NormalG x -> 1 + expDepth x
  PatG s -> 1 + stmtDepth s

-- | Range depth on the evaluation spine.
rangeDepth :: Range -> Int
rangeDepth r = case r of
  FromR x -> 1 + expDepth x
  FromThenR x y -> 1 + max (expDepth x) (expDepth y)
  FromToR x y -> 1 + max (expDepth x) (expDepth y)
  FromThenToR x y z -> 1 + max (expDepth x) (max (expDepth y) (expDepth z))

-- | Clause depth on the evaluation spine (patterns are leaves).
-- The @where@ group counts: expansion recurses into it
-- ('expandClause' -> 'expandDec'), so omitting it let a deeply
-- nested where-chain bypass 'ecMaxDepth' entirely and grow the
-- expansion stack without bound.
clauseDepth :: Clause -> Int
clauseDepth (Clause _ b ds) =
  1 + max (bodyDepth b) (maxDepthsBy decDepth ds)

-- | Match depth on the evaluation spine (patterns are leaves);
-- the @where@ group counts, as in 'clauseDepth'.
matchDepth :: Match -> Int
matchDepth (Match _ b ds) =
  1 + max (bodyDepth b) (maxDepthsBy decDepth ds)

-- | Declaration depth on the evaluation spine: value and clause
-- bodies plus class/instance members; anything else is a leaf.
decDepth :: Dec -> Int
decDepth d = case d of
  FunD _ cs -> 1 + maxDepthsBy clauseDepth cs
  ValD _ b ds -> 1 + max (bodyDepth b) (maxDepthsBy decDepth ds)
  ClassD _ _ _ _ ds -> 1 + maxDepthsBy decDepth ds
  InstanceD _ _ _ ds -> 1 + maxDepthsBy decDepth ds
  _ -> 1

-- | Exported aliases so cross-target cache callers can run the exact
-- bounds\/gate checks of 'evalSplice' without name clashes.
spliceCheckBounds :: EvalConfig -> Exp -> Either SpliceError ()
spliceCheckBounds = checkBounds

-- | See 'spliceCheckBounds'.
spliceCheckGate :: EvalConfig -> Exp -> Either SpliceError ()
spliceCheckGate = checkGate

-- | Impurity gate as a splice error, shared by 'evalSplice' and
-- 'buildSpliceModule' so each entry point gates exactly once.
checkGate :: EvalConfig -> Exp -> Either SpliceError ()
checkGate cfg e = case checkExp (ecOccurrence cfg) e of
  GateRefused ds -> Left (GateRefusals ds)
  GateClean -> Right ()

-- | Evaluate a splice: bound, gate, lower, compile, run, splice back.
-- Bounds and gate run once here; the checked builder below must not
-- repeat them (was: 'buildSpliceModule' re-ran both traversals).
evalSplice :: EvalConfig -> Exp -> Either SpliceError SpliceResult
evalSplice cfg e = do
  checkBounds cfg e
  checkGate cfg e
  m <- buildSpliceModuleChecked cfg e
  let prims = usedPrimops m
  case checkEvalTrace (ecOccurrence cfg) prims of
    GateRefused ds -> Left (GateRefusals ds)
    GateClean -> Right ()
  v <- runModule cfg m
  Right (SpliceResult v (LitE (IntegerL v)) prims)

-- | Build the closed splice module (bounds and impurity gate checked
-- here, so direct callers cannot bypass 'evalSplice'). A direct
-- self-loop splice (@let v = v in v@) additionally
-- gets a top-level recursive spinner group, so interpretation
-- genuinely diverges and deterministically exhausts fuel
-- ('FuelExhausted').
buildSpliceModule :: EvalConfig -> Exp -> Either SpliceError MstgModule
buildSpliceModule cfg e = do
  checkBounds cfg e
  checkGate cfg e
  buildSpliceModuleChecked cfg e

-- | Lowering half of 'buildSpliceModule' for callers that already
-- ran bounds and gate ('evalSplice'); direct callers use the
-- checking wrapper above so no path bypasses either check.
buildSpliceModuleChecked :: EvalConfig -> Exp -> Either SpliceError MstgModule
buildSpliceModuleChecked cfg e = case lowerSpliceExp e of
    Left msg -> Left (UnsupportedExp msg)
    Right (body, spin) ->
      Right MstgModule
        { mstgUnit = "pureth"
        , mstgName = "Splice"
        , mstgTarget = ecTarget cfg
        , mstgJstgVersion = "2.3"
        , mstgHeader = []
        , mstgAdvisory = []
        , mstgDataCons = []
        , mstgTyCons = []
        , mstgExternals = []
        , mstgItems = items body spin
        }
  where
    topIdent = MstgIdent (Just "pureth") (Just "Splice") "v" "spliceMain" Nothing Nothing
    -- NOTE: the entry is a nullary @reentrant@ closure (the corpus @gFn@
    -- convention), never @single-entry@: the MSTG opt pipeline promotes
    -- nullary @single-entry@ closures to 'MSingleEntry', which the native
    -- backend legs reject as non-functions.
    topFn body =
      MstgBind
        (MstgBinder topIdent [intRep] (Just True))
        (MClosure "reentrant" "current" [] [] body Nothing Nothing)
    items body spin = case spin of
      Nothing -> [MBindGroup False [topFn body]]
      Just (fnB, argB) ->
        let loopB = MstgBind fnB
              (MClosure "single-entry" "current" [] [argB]
                (MApp (binderIdent fnB) [MVarArg (binderIdent argB)]) Nothing Nothing)
        in [MBindGroup True [loopB, topFn body]]

-- | The splice entry point inside every built module: 'buildSpliceModule'
-- stamps it, 'runModule' calls it. See Note [PureTH BCO v2 payloads].
spliceEntryName :: String
spliceEntryName = "spliceMain"

-- | Validate a compiled splice artifact before interpretation: an empty
-- function table or any structural violation fails closed with
-- 'CorruptBco' instead of flowing into the interpreter. See Note
-- [PureTH BCO v2 payloads].
validateBco :: BcoV2Module -> Either SpliceError ()
validateBco bco
  | null (modFuns bco) = Left (CorruptBco "empty function table")
  | otherwise = case validateModule bco of
      [] -> Right ()
      problems -> Left (CorruptBco (unlines problems))

-- | Run a splice module through BCOv2 lowering, payload validation, and
-- interpretation. 'validateBco' is the single choke point: no splice
-- path reaches 'runFunction' with an unchecked artifact.
runModule :: EvalConfig -> MstgModule -> Either SpliceError Integer
runModule cfg m =
  let bco = compileMstgModule m
      config = Config
        { cfgModules = Map.singleton (modUnit bco, modModule bco) bco
        , cfgResolve = \_ -> Nothing
        , cfgForeign = Map.empty
        , cfgFuel = ecFuel cfg
        , cfgBreakAsError = True
        }
  in case validateBco bco of
    Left err -> Left err
    Right () -> case runFunction config (modUnit bco, modModule bco) spliceEntryName [] of
      Right (IW w) -> Right (wordToInt (fromIntegral w))
      Right v -> Left (InterpFailed ("non-word result: " ++ show v))
      Left OutOfFuel -> Left (FuelExhausted (ecFuel cfg))
      Left err -> Left (InterpFailed (show err))

-- | Two's-complement wrap: the fixed 64-bit abstract semantics.
wordToInt :: Word -> Integer
wordToInt w =
  let n = toInteger w
  in if n >= 9223372036854775808 then n - 18446744073709551616 else n

-- | Integer representation spelling.
intRep :: MstgRep
intRep = MstgRep "int"

-- | Operator name to GHC primop, indexed once: one strict 'Map'
-- lookup per operator (was a per-node linear 'lookup' over 25 pairs).
--
-- See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207'.
arithOpMap :: Map.Map String String
arithOpMap = Map.fromList
  [ ("+", "+#"), ("-", "-#"), ("*", "*#")
  , ("+#", "+#"), ("-#", "-#"), ("*#", "*#")
  , ("quot", "quotInt#"), ("rem", "remInt#")
  , ("quotInt#", "quotInt#"), ("remInt#", "remInt#")
  , ("and", "and#"), ("or", "or#"), ("xor", "xor#")
  , ("==", "==#"), ("/=", "/=#"), ("<", "<#"), ("<=", "<=#"), (">", ">#"), (">=", ">=#")
  , ("==#", "==#"), ("/=#", "/=#"), ("<#", "<#"), ("<=#", "<=#"), (">#", ">#"), (">=#", ">=#")
  ]

-- | Lower a splice expression to a managed expression body.
lowerSpliceExp :: Exp -> Either String (MstgExpr, Maybe (MstgBinder, MstgBinder))
lowerSpliceExp e = case runLower (lowerExpr e) (LSt 1 [] Map.empty Nothing) of
  Left msg -> Left msg
  Right (x, st) -> Right (x, lsSpin st)


-- | Lowering state: fresh ordinal supply, enclosing binders, the
-- resolved @let@-bound variables in scope ('PureThAst' name to
-- 'MstgIdent'), and an optional top-level self-loop spinner required by
-- a direct @let v = v in v@ splice (see 'lowerLet').
data LSt = LSt
  { lsNext :: Integer
  , lsScope :: [MstgIdent]
  , lsVars :: Map.Map Name MstgIdent
  , lsSpin :: Maybe (MstgBinder, MstgBinder)
  } deriving (Eq, Show)

-- | Lowering is total over the supported subset ('Either' failure).
newtype Lower a = Lower { runLower :: LSt -> Either String (a, LSt) }

instance Functor Lower where
  fmap f (Lower g) = Lower (\s -> case g s of
    Left msg -> Left msg
    Right (a, s') -> Right (f a, s'))

instance Applicative Lower where
  pure a = Lower (\s -> Right (a, s))
  Lower f <*> Lower g = Lower (\s -> case f s of
    Left msg -> Left msg
    Right (h, s') -> case g s' of
      Left msg -> Left msg
      Right (a, s'') -> Right (h a, s''))

instance Monad Lower where
  Lower g >>= h = Lower (\s -> case g s of
    Left msg -> Left msg
    Right (a, s') -> runLower (h a) s')

-- | Lowering failure.
lowerFail :: String -> Lower a
lowerFail msg = Lower (\_ -> Left msg)

-- | Fresh local binder in scope.
freshBinder :: String -> Lower MstgBinder
freshBinder base = Lower (\(LSt n scope vars spin) ->
  let ident = localIdent base n
  in Right (MstgBinder ident [intRep] Nothing, LSt (n + 1) (ident : scope) vars spin))

-- | Run with an extra binder in scope.
pushScope :: MstgBinder -> Lower a -> Lower a
pushScope b (Lower g) = Lower (\(LSt n scope vars spin) -> case g (LSt n (binderIdent b : scope) vars spin) of
  Left msg -> Left msg
  Right (a, LSt n' _ _ spin') -> Right (a, LSt n' (binderIdent b : scope) vars spin'))

-- | Run with resolved @let@ variables in scope. The pre-bound map
-- shadows outer bindings ('Map.union' is left-biased); the outer map
-- is restored afterwards. Was an association list: @env ++ vars@
-- recopied the whole scope at every nested @let@ and each variable
-- lookup scanned linearly.
extendVars :: [(Name, MstgIdent)] -> Lower a -> Lower a
extendVars env (Lower g) = Lower (\(LSt n scope vars spin) -> case g (LSt n scope (Map.union (Map.fromList env) vars) spin) of
  Left msg -> Left msg
  Right (a, LSt n' scope' _ spin') -> Right (a, LSt n' scope' vars spin'))

-- | Allocate (once per splice) the top-level self-loop spinner and return
-- its function identity. The spinner (@loop arg = loop arg@) lives in the
-- closed module's recursive group; calling it diverges and deterministically
-- exhausts fuel.
needSpinner :: Lower MstgIdent
needSpinner = Lower (\(LSt n scope vars spin) -> case spin of
  Just (fnB, _) -> Right (binderIdent fnB, LSt n scope vars spin)
  Nothing ->
    let fnB = MstgBinder (localIdent "loop" n) [intRep] Nothing
        argB = MstgBinder (localIdent "arg" (n + 1)) [intRep] Nothing
    in Right (binderIdent fnB, LSt (n + 2) (binderIdent fnB : binderIdent argB : scope) vars (Just (fnB, argB))))

-- | Lower an expression.
lowerExpr :: Exp -> Lower MstgExpr
lowerExpr e = case e of
  LitE (IntegerL n) -> return (MLit (NumberLit "int" (show n)))
  LitE (IntPrimL n) -> return (MLit (NumberLit "int" (show n)))
  LitE (StringPrimL _) ->
    lowerFail ("immutable byte literal is not an integer splice: " ++ renderExp e)
  ParensE x -> lowerExpr x
  VarE n -> Lower (\(LSt next scope vars spin) -> case Map.lookup n vars of
    Just ident -> Right (MVar ident, LSt next scope vars spin)
    Nothing -> Left ("unsupported splice expression: " ++ renderExp (VarE n)))
  LetE ds b -> lowerLet ds b
  InfixE (Just a) (VarE op) (Just b) -> case Map.lookup (nameBase op) arithOpMap of
    Just prim -> lowerArgs [a, b] (\args -> case args of
      [x, y] -> return (MOp (MPrimOp prim) [x, y] [intRep] Nothing)
      _ -> lowerFail "internal: binary operator arity")
    Nothing -> lowerFail ("unsupported operator: " ++ nameBase op)
  UInfixE a (VarE op) b -> case Map.lookup (nameBase op) arithOpMap of
    Just prim -> lowerArgs [a, b] (\args -> case args of
      [x, y] -> return (MOp (MPrimOp prim) [x, y] [intRep] Nothing)
      _ -> lowerFail "internal: binary operator arity")
    Nothing -> lowerFail ("unsupported operator: " ++ nameBase op)
  AppE (AppE (VarE f) a) b
    | Just prim <- Map.lookup (nameBase f) arithOpMap ->
        lowerArgs [a, b] (\args -> case args of
          [x, y] -> return (MOp (MPrimOp prim) [x, y] [intRep] Nothing)
          _ -> lowerFail "internal: binary operator arity")
  AppE (VarE f) x
    | nameBase f == "negate" -> lowerArgs [x] (\args -> case args of
        [a] -> return (MOp (MPrimOp "negateInt#") [a] [intRep] Nothing)
        _ -> lowerFail "internal: negate arity")
  CondE c t f -> do
    cc <- lowerExpr c
    b <- freshBinder "c"
    tt <- lowerExpr t
    ff <- lowerExpr f
    return (MCase cc b (MPrimAlt intRep)
      [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] tt
      , MstgAlt MDefaultAlt [] ff
      ])
  CaseE s ms -> do
    ss <- lowerExpr s
    b <- freshBinder "m"
    alts <- mapM (lowerMatch (binderIdent b)) ms
    return (MCase ss b (MPrimAlt intRep) alts)
  _ -> lowerFail ("unsupported splice expression: " ++ renderExp e)

-- | Lower one integer case match: literal, wildcard, and single
-- variable patterns (binding the case binder) over a normal body.
-- Anything else fails closed.
lowerMatch :: MstgIdent -> Match -> Lower MstgAlt
lowerMatch binder (Match p body _) = case body of
  NormalB x -> case p of
    VarP n -> do
      xx <- extendVars [(n, binder)] (lowerExpr x)
      return (MstgAlt MDefaultAlt [] xx)
    _ -> do
      xx <- lowerExpr x
      case p of
        LitP (IntegerL n) -> return (MstgAlt (MLitAlt (NumberLit "int" (show n))) [] xx)
        LitP (IntPrimL n) -> return (MstgAlt (MLitAlt (NumberLit "int" (show n))) [] xx)
        WildP -> return (MstgAlt MDefaultAlt [] xx)
        _ -> lowerFail ("unsupported match pattern: " ++ renderPat p)
  GuardedB _ -> lowerFail "guarded matches are unsupported in splices"

-- | Lower a @let@ group of plain value bindings.
--
-- Non-recursive bindings lower to nested case-of-value bindings in
-- A-normal form (the same shape 'lowerArgs' uses): each right-hand side
-- is evaluated once, then the body runs with the value in scope. This
-- keeps every local on the backend's supported case-scalar path; no
-- 'MLet' thunks are emitted.
--
-- A direct self-loop (@let v = v in v@, the only recursive shape with
-- a well-defined meaning here) lowers to a call of the top-level
-- spinner ('needSpinner'), so interpretation genuinely diverges and
-- deterministically exhausts fuel ('FuelExhausted'). Any other
-- recursive shape, and anything but @ValD (VarP n) rhs []@ bindings
-- (signatures, function clauses, where-groups), fails closed.
lowerLet :: [Dec] -> Exp -> Lower MstgExpr
lowerLet ds b = case mapM asVal ds of
  Nothing -> lowerFail ("unsupported let bindings in splice: " ++ show (length ds) ++ " declaration(s)")
  Just [(n, VarE m)] | n == m, VarE m' <- b, m' == n -> do
    loopFn <- needSpinner
    return (MApp loopFn [MLitArg (NumberLit "int" "0")])
  Just pairs
    | any (\(n, rhs) -> occursVar n rhs) pairs ->
        lowerFail "recursive let bindings are unsupported in splices, except a direct self-loop (which deterministically exhausts fuel)"
    | otherwise -> lowerNonRec pairs b
  where
    asVal d = case d of
      ValD (VarP n) (NormalB rhs) [] -> Just (n, rhs)
      _ -> Nothing

-- | Lower non-recursive bindings to nested case-of-value bindings.
lowerNonRec :: [(Name, Exp)] -> Exp -> Lower MstgExpr
lowerNonRec [] b = lowerExpr b
lowerNonRec ((n, rhs) : rest) b = do
  rr <- lowerExpr rhs
  w <- freshBinder (nameBase n)
  body <- extendVars [(n, binderIdent w)] (lowerNonRec rest b)
  return (MCase rr w (MPrimAlt intRep) [MstgAlt MDefaultAlt [] body])

-- | Does a variable occur in an expression (recursion detection)?
-- Early-exit Boolean traversal mirroring the old difference-list
-- occurrence collection: (@||@) short-circuits at the first hit
-- instead of materializing the full occurrence list per binding
-- and scanning it linearly with @elem@.
occursVar :: Name -> Exp -> Bool
occursVar n x = case x of
  VarE m -> n == m
  AppE f y -> occursVar n f || occursVar n y
  AppTypeE f _ -> occursVar n f
  InfixE ml o mr -> occM ml || occursVar n o || occM mr
  UInfixE a o q -> occursVar n a || occursVar n o || occursVar n q
  ParensE y -> occursVar n y
  LamE _ y -> occursVar n y
  LamCaseE cs -> any clauseOcc cs
  TupE ys -> any occM ys
  UnboxedTupE ys -> any occM ys
  UnboxedSumE y _ _ -> occursVar n y
  ListE ys -> any (occursVar n) ys
  SigE y _ -> occursVar n y
  LetE ds y -> any decOcc ds || occursVar n y
  CaseE s ms -> occursVar n s || any matchOcc ms
  CondE c t f -> occursVar n c || occursVar n t || occursVar n f
  MultiIfE gs -> any (\(g, y) -> guardOcc g || occursVar n y) gs
  DoE ss -> any stmtOcc ss
  CompE ss -> any stmtOcc ss
  ArithSeqE r -> rangeOcc r
  TExpE y -> occursVar n y
  SpliceE _ _ y -> occursVar n y
  QuoteE _ _ -> False
  QuasiE _ _ -> False
  ConE _ -> False
  LitE _ -> False
  where
    occM Nothing = False
    occM (Just e) = occursVar n e
    clauseOcc (Clause _ b ds) = bodyOcc b || any decOcc ds
    decOcc d = case d of
      FunD _ cs -> any clauseOcc cs
      ValD _ b ds -> bodyOcc b || any decOcc ds
      ClassD _ _ _ _ ds -> any decOcc ds
      InstanceD _ _ _ ds -> any decOcc ds
      _ -> False
    bodyOcc (NormalB y) = occursVar n y
    bodyOcc (GuardedB gs) = any (\(g, y) -> guardOcc g || occursVar n y) gs
    guardOcc (NormalG y) = occursVar n y
    guardOcc (PatG s) = stmtOcc s
    matchOcc (Match _ b ds) = bodyOcc b || any decOcc ds
    stmtOcc s = case s of
      BindS _ y -> occursVar n y
      LetS ds -> any decOcc ds
      NoBindS y -> occursVar n y
      ParS xss -> any (any stmtOcc) xss
    rangeOcc r = case r of
      FromR y -> occursVar n y
      FromThenR y z -> occursVar n y || occursVar n z
      FromToR y z -> occursVar n y || occursVar n z
      FromThenToR y z w -> occursVar n y || occursVar n z || occursVar n w

-- | Lower argument expressions: literals inline, computed values bind
-- through case-of-value in A-normal form. The backend passes thunk
-- variables by reference, so strict primop operands must be
-- case-bound scalars rather than let-bound thunks.
lowerArgs :: [Exp] -> ([MstgArg] -> Lower MstgExpr) -> Lower MstgExpr
lowerArgs [] k = k []
lowerArgs (e : es) k = case litArg e of
  Just a -> lowerArgs es (\as -> k (a : as))
  Nothing -> do
    rhs <- lowerExpr e
    w <- freshBinder "w"
    pushScope w $ do
      body <- lowerArgs es (\as -> k (MVarArg (binderIdent w) : as))
      return (MCase rhs w (MPrimAlt intRep) [MstgAlt MDefaultAlt [] body])

-- | Inline literal argument, if the expression is one.
litArg :: Exp -> Maybe MstgArg
litArg e = case e of
  LitE (IntegerL n) -> Just (MLitArg (NumberLit "int" (show n)))
  LitE (IntPrimL n) -> Just (MLitArg (NumberLit "int" (show n)))
  ParensE x -> litArg x
  _ -> Nothing

-- | All primop names used by a splice module (dynamic gate input).
--
-- See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207': the worker
-- threads a difference list (was 'concatMap' plus @(++)@ per node);
-- collection order is unchanged.
usedPrimops :: MstgModule -> [String]
usedPrimops m = goItems (mstgItems m) []
  where
    goItems [] rest = rest
    goItems (item : items) rest = itemPrimsD item (goItems items rest)
    itemPrimsD (MBindGroup _ bs) rest = foldr bindPrimsD rest bs
    itemPrimsD (MStringItem _ _) rest = rest
    bindPrimsD (MstgBind _ rhs) rest = rhsPrimsD rhs rest
    rhsPrimsD (MClosure _ _ _ _ body _ _) rest = exprPrimsD body rest
    rhsPrimsD (MConRhs _ _ _ _) rest = rest
    rhsPrimsD (MThunk body) rest = exprPrimsD body rest
    rhsPrimsD (MSingleEntry body) rest = exprPrimsD body rest
    rhsPrimsD (MSelector _ _ _) rest = rest
    exprPrimsD x rest = case x of
      MApp _ _ -> rest
      MVar _ -> rest
      MLit _ -> rest
      MCon _ _ -> rest
      MOp (MPrimOp p) _ _ _ -> p : rest
      MOp _ _ _ _ -> rest
      MCase s _ _ alts -> exprPrimsD s (foldr altPrimsD rest alts)
      MLet _ bs b -> foldr bindPrimsD (exprPrimsD b rest) bs
      MLetNoEscape _ bs b -> foldr bindPrimsD (exprPrimsD b rest) bs
      MTick _ b -> exprPrimsD b rest
      MDirectCall _ _ _ -> rest
      MPureRecCall _ _ _ _ -> rest
      MUnboxedReturn _ _ -> rest
      MAllocCon _ _ _ -> rest
      MAllocSelector _ _ _ -> rest
      MSpeculativeEval _ a b -> exprPrimsD a (exprPrimsD b rest)
      MRegionVirtualCon _ _ -> rest
      MTmcLoop _ _ body _ _ _ -> exprPrimsD body rest
      MManagedSlice _ _ _ -> rest
      MSimdCountedLoop _ _ _ b -> exprPrimsD b rest
      MMakeHaskellWeak _ _ _ -> rest
      MChargeBytes _ b -> exprPrimsD b rest
    altPrimsD (MstgAlt _ _ b) rest = exprPrimsD b rest

-- ---------------------------------------------------------------------------
-- Splice expansion (moved from the @ghc-pure-th@ standalone driver so the
-- unified @\<triple\>-ghc@ entrypoint shares one implementation).
-- ---------------------------------------------------------------------------

-- | Reduce a pure literal application (@litE@, @lift@,
-- @stringPrimL [..]@) to the literal it denotes, or fail closed
-- with 'Left' when a byte is out of range. 'Nothing' means the
-- application is not a pure literal application and keeps the
-- ordinary expansion/evaluation path. A @StringPrimL@ result is
-- immutable byte data, never an @Addr\#@ name (TH_StringPrimL).
pureLitApp :: Exp -> Exp -> Maybe (Either String Exp)
pureLitApp (VarE n) arg = case nameBase n of
  "litE" -> litApp arg
  "lift" -> litApp arg
  "stringPrimL" -> case arg of
    ListE items -> case byteList items of
      Just bs -> Just (either (Left . show) (Right . LitE) (stringPrimLChecked bs))
      Nothing -> Nothing
    ParensE inner -> pureLitApp (VarE n) inner
    _other -> Nothing
  _other -> Nothing
  where
    litApp a = case litOf a of
      Just l
        | isImmutableLit l -> Just (Right (LitE l))
        | otherwise -> Just (Left "stringPrimL byte out of range in literal")
      Nothing -> Nothing
    litOf (LitE l) = Just l
    litOf (ParensE x) = litOf x
    litOf _other = Nothing
    byteList = goBytes []
      where
        goBytes acc [] = Just (reverse acc)
        goBytes acc (LitE (IntegerL b) : rest) = goBytes (b : acc) rest
        goBytes acc (LitE (IntPrimL b) : rest) = goBytes (b : acc) rest
        goBytes _acc (_other : _rest) = Nothing
pureLitApp _other _arg = Nothing

-- | The literal a splice payload denotes without evaluation, when
-- it is a pure @litE@/@lift@/@stringPrimL@ application over an
-- immutable literal (see 'pureLitApp'). Any other payload, or a
-- payload whose expansion refuses, is 'Nothing' and keeps the
-- gated BCOv2 path, so impure payloads still fail closed there.
expandSpliceLit :: EvalConfig -> Exp -> Maybe Exp
expandSpliceLit cfg e = case expandExp cfg e of
  Right out -> case stripParens out of
    LitE l
      | isImmutableLit l -> Just (LitE l)
    _other -> Nothing
  Left _msg -> Nothing
  where
    stripParens (ParensE x) = stripParens x
    stripParens x = x

-- | Expand one splice unit to Haskell source text.
expandUnit :: EvalConfig -> SpliceUnit -> Either String String
expandUnit cfg unit = case unit of
  UnitQuoteExp e -> fmap renderExp (expandExp cfg e)
  UnitQuoteDec ds -> Right (unlines (map renderDec ds))
  UnitQuoteType t -> Right (renderType t)
  UnitQuotePat p -> Right (renderPat p)
  UnitQuoteTyped e -> fmap renderExp (expandExp cfg e)
  UnitSplice _ e -> case expandSpliceLit cfg e of
    Just lit -> Right (renderExp lit)
    Nothing -> case evalSplice cfg e of
      Left err -> Left (renderSpliceError err)
      Right r -> Right (renderExp (srExp r))
  UnitVarQuote n -> Right (renderName n)
  UnitTypeQuote n -> Right ("'" ++ renderName n)
  UnitQuasi q raw -> case expandQuasi q raw of
    Left err -> Left err
    Right e -> fmap renderExp (expandExp cfg e)

-- | Expand a splice unit in pattern position: @[p| .. |@ quotes expand
-- their nested splices ('expandPat', so a view-pattern splice is
-- evaluated), quasiquotes expand through the blessed @quotePat@
-- direction ('expandQuasiPat'), and every other unit fails closed
-- (only quotes and quasiquotes denote patterns).
expandUnitPat :: SpliceUnit -> Either String Pat
expandUnitPat unit = case unit of
  UnitQuotePat p -> expandPat defaultEvalConfig p
  UnitQuasi q raw -> expandQuasiPat q raw
  _other -> Left ("pattern expansion supports only [p| .. |] and blessed quasiquotes, got " ++ show _other)

-- | Expand nested splices inside an expression: supported integer
-- splices evaluate through BCOv2 and splice back as literals.
-- Out-of-budget inputs refuse before any traversal, at every frame, so
-- deeply nested trees fail closed instead of growing the expansion
-- stack without bound.
expandExp :: EvalConfig -> Exp -> Either String Exp
expandExp cfg e = case checkBounds cfg e of
  Left err -> Left (renderSpliceError err)
  Right () -> expandChecked cfg e

-- | 'expandExp' after the bounds check. Internal recursion stays
-- here: every subtree of a bounds-checked root has depth at most
-- the root's, so re-running 'checkBounds' (a full 'expDepth'
-- traversal) at every frame was pure O(depth x size) waste.
-- Fresh trees (quasiquote results) re-enter 'expandExp' and are
-- checked; splices re-enter 'evalSplice', which checks its own.
expandChecked :: EvalConfig -> Exp -> Either String Exp
expandChecked cfg e = case e of
  SpliceE k raw x -> case expandSpliceLit cfg x of
    Just lit -> Right lit
    Nothing -> case evalSplice cfg x of
      Right r -> Right (srExp r)
      -- A splice whose payload is not a supported integer splice
      -- (@$(varE (mkName "x"))@, declaration splices such as
      -- @$(return [d| .. |])@) is not an impurity: the impurity gate
      -- already ran inside 'evalSplice', so defer it structurally to
      -- the frontend Template Haskell evaluator with nested splices
      -- expanded, instead of refusing the module. Gate, fuel, depth,
      -- and corrupt-payload failures stay refused (fail closed).
      Left (UnsupportedExp _) -> SpliceE k raw <$> expandChecked cfg x
      Left err -> Left ("in $(" ++ raw ++ "): " ++ renderSpliceError err)
  AppE f x -> case pureLitApp f x of
    Just (Right lit) -> Right lit
    Just (Left err) -> Left err
    Nothing -> do
      f' <- expandChecked cfg f
      x' <- expandChecked cfg x
      case pureLitApp f' x' of
        Just (Right lit) -> Right lit
        Just (Left err) -> Left err
        Nothing -> Right (AppE f' x')
  AppTypeE f t -> AppTypeE <$> expandChecked cfg f <*> pure t
  InfixE ml o mr -> InfixE <$> trav ml <*> expandChecked cfg o <*> trav mr
    where trav = maybe (Right Nothing) (fmap Just . expandChecked cfg)
  UInfixE a o b -> UInfixE <$> expandChecked cfg a <*> expandChecked cfg o <*> expandChecked cfg b
  ParensE x -> ParensE <$> expandChecked cfg x
  LamE ps b -> LamE <$> mapM (expandPat cfg) ps <*> expandChecked cfg b
  LamCaseE cs -> LamCaseE <$> mapM (expandClause cfg) cs
  TupE xs -> TupE <$> mapM (maybe (Right Nothing) (fmap Just . expandChecked cfg)) xs
  UnboxedTupE xs -> UnboxedTupE <$> mapM (maybe (Right Nothing) (fmap Just . expandChecked cfg)) xs
  UnboxedSumE x alt arity -> (\y -> UnboxedSumE y alt arity) <$> expandChecked cfg x
  ListE xs -> ListE <$> mapM (expandChecked cfg) xs
  SigE x t -> SigE <$> expandChecked cfg x <*> pure t
  LetE ds b -> LetE <$> mapM (expandDec cfg) ds <*> expandChecked cfg b
  CaseE s ms -> CaseE <$> expandChecked cfg s <*> mapM (expandMatch cfg) ms
  CondE c t f -> CondE <$> expandChecked cfg c <*> expandChecked cfg t <*> expandChecked cfg f
  MultiIfE gs -> MultiIfE <$> mapM (\(g, x) -> (,) <$> expandGuard cfg g <*> expandChecked cfg x) gs
  DoE ss -> DoE <$> mapM (expandStmt cfg) ss
  CompE ss -> CompE <$> mapM (expandStmt cfg) ss
  ArithSeqE r -> ArithSeqE <$> expandRange cfg r
  TExpE x -> TExpE <$> expandChecked cfg x
  QuoteE _ _ -> Right e
  QuasiE q raw -> case expandQuasi q raw of
    Right x -> expandExp cfg x
    -- A custom quasiquoter defined by a sibling module (the
    -- @[pq| .. |]@ / @[aQuoter| .. |]@ shapes) is not one of the
    -- four blessed quoters this engine expands itself. Defer it
    -- structurally to the frontend quoter when its raw body is
    -- gate-clean; an impure body still fails closed, and blessed
    -- quoters keep expanding above.
    Left _ -> case checkExp (ecOccurrence cfg) (QuoteE QuoteExp raw) of
      GateClean -> case checkQuoterName (ecOccurrence cfg) q of
        GateClean -> Right e
        GateRefused ds -> Left (renderSpliceError (GateRefusals ds))
      GateRefused ds -> Left (renderSpliceError (GateRefusals ds))
  _ -> Right e

-- | Expand nested splices while preserving the occurrence source span:
-- on success the input @(line, col)@ is returned unchanged, so a span
-- recorded before nested expansion still identifies the splice after
-- expansion (the Slice 6 burndown regression). The expansion itself is
-- 'expandExp': supported integer splices evaluate through BCOv2 and
-- splice back as literals; anything else fails closed.
expandNestedLoc :: EvalConfig -> (Int, Int) -> Exp -> Either String (Exp, (Int, Int))
expandNestedLoc cfg loc e = case expandExp cfg e of
  Right out -> Right (out, loc)
  Left err -> Left err

-- | Expand nested splices in a pattern: the function expression of a
-- view pattern (@(\$(6 * 7) -> x)@, the @TH_spliceViewPat@ shape) and
-- every sub-pattern expand recursively; names, literals, and types
-- are leaves. Total over 'Pat': an over-deep pattern fails closed
-- with the same depth bound as expressions (patterns ride inside
-- expression spines here, unlike the lowering leaves of Note
-- [PureTH BCO fuel and depth], because expansion recurses into them).
expandPat :: EvalConfig -> Pat -> Either String Pat
expandPat cfg p
  | patDepth p > ecMaxDepth cfg =
      Left (renderSpliceError (SpliceTooDeep (patDepth p) (ecMaxDepth cfg)))
  | otherwise = go p
  where
    go q = case q of
      ViewP x r -> ViewP <$> expandChecked cfg x <*> go r
      ConP n ps -> ConP n <$> mapM go ps
      TupP ps -> TupP <$> mapM go ps
      UnboxedTupP ps -> UnboxedTupP <$> mapM go ps
      UnboxedSumP r a arit -> (\r' -> UnboxedSumP r' a arit) <$> go r
      InfixP a n b -> (\a' b' -> InfixP a' n b') <$> go a <*> go b
      UInfixP a n b -> (\a' b' -> UInfixP a' n b') <$> go a <*> go b
      ParensP r -> ParensP <$> go r
      TildeP r -> TildeP <$> go r
      BangP r -> BangP <$> go r
      AsP n r -> AsP n <$> go r
      RecP n fs -> RecP n <$> mapM goField fs
      ListP ps -> ListP <$> mapM go ps
      SigP r t -> (\r' -> SigP r' t) <$> go r
      LitP _ -> Right q
      VarP _ -> Right q
      WildP -> Right q
      TypeP _ -> Right q
    goField (FieldPat n r) = FieldPat n <$> go r

-- | Static nesting depth of a pattern spine (types are leaves).
patDepth :: Pat -> Int
patDepth p = case p of
  ViewP x r -> 1 + max (expDepth x) (patDepth r)
  ConP _ ps -> 1 + maxDepthsBy patDepth ps
  TupP ps -> 1 + maxDepthsBy patDepth ps
  UnboxedTupP ps -> 1 + maxDepthsBy patDepth ps
  UnboxedSumP r _ _ -> 1 + patDepth r
  InfixP a _ b -> 1 + max (patDepth a) (patDepth b)
  UInfixP a _ b -> 1 + max (patDepth a) (patDepth b)
  ParensP r -> 1 + patDepth r
  TildeP r -> 1 + patDepth r
  BangP r -> 1 + patDepth r
  AsP _ r -> 1 + patDepth r
  RecP _ fs -> 1 + maxDepthsBy (\(FieldPat _ r) -> patDepth r) fs
  ListP ps -> 1 + maxDepthsBy patDepth ps
  SigP r _ -> 1 + patDepth r
  LitP _ -> 1
  VarP _ -> 1
  WildP -> 1
  TypeP _ -> 1

-- | Expand a clause body.
expandClause :: EvalConfig -> Clause -> Either String Clause
expandClause cfg (Clause ps b ds) =
  Clause <$> mapM (expandPat cfg) ps <*> expandBody cfg b <*> mapM (expandDec cfg) ds

-- | Expand a match body.
expandMatch :: EvalConfig -> Match -> Either String Match
expandMatch cfg (Match p b ds) =
  Match <$> expandPat cfg p <*> expandBody cfg b <*> mapM (expandDec cfg) ds

-- | Expand nested splices in a declaration body (value and function
-- clauses, including nested where-groups). Patterns, types, and
-- signatures are leaves. Was: declaration bodies were returned
-- unexpanded, so @let x = $(6 * 7) in x + 1@ kept its splice and
-- failed closed at lowering instead of evaluating in-process.
expandDec :: EvalConfig -> Dec -> Either String Dec
expandDec cfg d = case d of
  FunD n cs -> FunD n <$> mapM (expandClause cfg) cs
  ValD p b ds -> ValD <$> expandPat cfg p <*> expandBody cfg b <*> mapM (expandDec cfg) ds
  ClassD cx n bs fs ds -> ClassD cx n bs fs <$> mapM (expandDec cfg) ds
  InstanceD so cx t ds -> InstanceD so cx t <$> mapM (expandDec cfg) ds
  _other -> Right d

-- | Expand a body.
expandBody :: EvalConfig -> Body -> Either String Body
expandBody cfg b = case b of
  NormalB x -> NormalB <$> expandChecked cfg x
  GuardedB gs -> GuardedB <$> mapM (\(g, x) -> (,) <$> expandGuard cfg g <*> expandChecked cfg x) gs

-- | Expand a guard.
expandGuard :: EvalConfig -> Guard -> Either String Guard
expandGuard cfg g = case g of
  NormalG x -> NormalG <$> expandChecked cfg x
  PatG s -> PatG <$> expandStmt cfg s

-- | Expand a statement.
expandStmt :: EvalConfig -> Stmt -> Either String Stmt
expandStmt cfg s = case s of
  BindS p x -> BindS <$> expandPat cfg p <*> expandChecked cfg x
  LetS ds -> LetS <$> mapM (expandDec cfg) ds
  NoBindS x -> NoBindS <$> expandChecked cfg x
  ParS xss -> ParS <$> mapM (mapM (expandStmt cfg)) xss

-- | Expand an arithmetic sequence.
expandRange :: EvalConfig -> Range -> Either String Range
expandRange cfg r = case r of
  FromR x -> FromR <$> expandChecked cfg x
  FromThenR x y -> FromThenR <$> expandChecked cfg x <*> expandChecked cfg y
  FromToR x y -> FromToR <$> expandChecked cfg x <*> expandChecked cfg y
  FromThenToR x y z -> FromThenToR <$> expandChecked cfg x <*> expandChecked cfg y <*> expandChecked cfg z

-- | Expand a blessed quasi-quoter (library implementation).
expandQuasi :: String -> String -> Either String Exp
expandQuasi = expandQuasiQuoter
