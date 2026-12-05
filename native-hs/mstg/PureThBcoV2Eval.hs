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
-- * @case@ over integer literals with a wildcard default;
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
  , buildSpliceModule
  , lowerSpliceExp
  , usedPrimops
  , renderSpliceError
  , expandUnit
  , expandUnitPat
  , expandExp
  , expandNestedLoc
  ) where

import qualified Data.Map.Strict as Map
import MstgAst
import MstgToBcoV2 (compileMstgModule)
import BcoV2Ast (BcoV2Module (..))
import BcoV2Interp
import PureThAst
import PureThDerive (expandQuasiQuoter, expandQuasiPat)
import PureThImpurityGate (ImpurityDiagnosis, GateResult (..), checkExp, checkEvalTrace)
import PureThParser (SpliceUnit (..))

-- | Evaluation configuration: fixed fuel plus the target triple the
-- module is stamped with (semantics are target independent).
data EvalConfig = EvalConfig
  { ecFuel :: Int
  , ecTarget :: String
  , ecOccurrence :: (Int, Int)
  } deriving (Eq, Show)

-- | Default configuration: generous deterministic fuel, JVM target.
defaultEvalConfig :: EvalConfig
defaultEvalConfig = EvalConfig
  { ecFuel = 100000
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

-- | Evaluate an integer splice to its value.
evalSpliceInt :: EvalConfig -> Exp -> Either SpliceError Integer
evalSpliceInt cfg e = fmap srValue (evalSplice cfg e)

-- | Evaluate a splice: gate, lower, compile, run, splice back.
evalSplice :: EvalConfig -> Exp -> Either SpliceError SpliceResult
evalSplice cfg e = do
  case checkExp (ecOccurrence cfg) e of
    GateRefused ds -> Left (GateRefusals ds)
    GateClean -> Right ()
  m <- buildSpliceModule cfg e
  let prims = usedPrimops m
  case checkEvalTrace (ecOccurrence cfg) prims of
    GateRefused ds -> Left (GateRefusals ds)
    GateClean -> Right ()
  v <- runModule cfg m
  Right (SpliceResult v (LitE (IntegerL v)) prims)

-- | Build the closed splice module (gate already passed). A direct
-- self-loop splice (@let v = v in v@) additionally gets a top-level
-- recursive spinner group, so interpretation genuinely diverges and
-- deterministically exhausts fuel ('FuelExhausted').
buildSpliceModule :: EvalConfig -> Exp -> Either SpliceError MstgModule
buildSpliceModule cfg e = case lowerSpliceExp e of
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

-- | Run a splice module through BCOv2 lowering and interpretation.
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
  in case runFunction config (modUnit bco, modModule bco) "spliceMain" [] of
    Right (IW w) -> Right (wordToInt (fromIntegral w))
    Right v -> Left (InterpFailed ("non-word result: " ++ show v))
    Left OutOfFuel -> Left (FuelExhausted (ecFuel cfg))
    Left err -> Left (InterpFailed (show err))

-- | Two's-complement wrap: the fixed 64-bit abstract semantics.
wordToInt :: Word -> Integer
wordToInt w =
  let n = toInteger w
  in if n >= 2 ^ (63 :: Int) then n - 2 ^ (64 :: Int) else n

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
lowerSpliceExp e = case runLower (lowerExpr e) (LSt 1 [] [] Nothing) of
  Left msg -> Left msg
  Right (x, st) -> Right (x, lsSpin st)


-- | Lowering state: fresh ordinal supply, enclosing binders, the
-- resolved @let@-bound variables in scope ('PureThAst' name to
-- 'MstgIdent'), and an optional top-level self-loop spinner required by
-- a direct @let v = v in v@ splice (see 'lowerLet').
data LSt = LSt
  { lsNext :: Integer
  , lsScope :: [MstgIdent]
  , lsVars :: [(Name, MstgIdent)]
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

-- | Run with resolved @let@ variables in scope. The pre-bound association
-- list shadows outer bindings; the outer list is restored afterwards.
extendVars :: [(Name, MstgIdent)] -> Lower a -> Lower a
extendVars env (Lower g) = Lower (\(LSt n scope vars spin) -> case g (LSt n scope (env ++ vars) spin) of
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
  ParensE x -> lowerExpr x
  VarE n -> Lower (\(LSt next scope vars spin) -> case lookup n vars of
    Just ident -> Right (MVar ident, LSt next scope vars spin)
    Nothing -> Left ("unsupported splice expression: " ++ renderExp (VarE n)))
  LetE ds b -> lowerLet ds b
  InfixE (Just a) (VarE op) (Just b) -> case Map.lookup (nameBase op) arithOpMap of
    Just prim -> lowerArgs [a, b] (\args -> case args of
      [x, y] -> return (MOp (MPrimOp prim) [x, y] [intRep] Nothing)
      _ -> lowerFail "internal: binary operator arity")
    Nothing -> lowerFail ("unsupported operator: " ++ nameBase op)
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
    alts <- mapM lowerMatch ms
    return (MCase ss b (MPrimAlt intRep) alts)
  _ -> lowerFail ("unsupported splice expression: " ++ renderExp e)

-- | Lower one integer case match: literal and wildcard patterns over a
-- normal body. Anything else fails closed.
lowerMatch :: Match -> Lower MstgAlt
lowerMatch (Match p body _) = case body of
  NormalB x -> do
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
    | any (\(n, rhs) -> n `elem` varOccs rhs) pairs ->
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

-- | Variable occurrences in an expression (for recursion detection).
--
-- See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207': the worker
-- threads a difference list (was left-nested @(++)@ composition);
-- occurrence order is unchanged.
varOccs :: Exp -> [Name]
varOccs x = varOccsD x []

-- | Difference-list worker for 'varOccs'.
varOccsD :: Exp -> [Name] -> [Name]
varOccsD x rest = case x of
  VarE n -> n : rest
  AppE f y -> varOccsD f (varOccsD y rest)
  AppTypeE f _ -> varOccsD f rest
  InfixE ml o mr -> travOcc ml (varOccsD o (travOcc mr rest))
  UInfixE a o q -> varOccsD a (varOccsD o (varOccsD q rest))
  ParensE y -> varOccsD y rest
  LamE _ y -> varOccsD y rest
  LamCaseE cs -> foldr clauseOcc rest cs
  TupE ys -> foldr optOcc rest ys
  UnboxedTupE ys -> foldr optOcc rest ys
  UnboxedSumE y _ _ -> varOccsD y rest
  ListE ys -> foldr varOccsD rest ys
  SigE y _ -> varOccsD y rest
  LetE ds y -> foldr decOcc (varOccsD y rest) ds
  CaseE s ms -> varOccsD s (foldr matchOcc rest ms)
  CondE c t f -> varOccsD c (varOccsD t (varOccsD f rest))
  MultiIfE gs -> foldr (\(_, y) r -> varOccsD y r) rest gs
  DoE ss -> foldr stmtOcc rest ss
  CompE ss -> foldr stmtOcc rest ss
  ArithSeqE r -> rangeOcc r rest
  TExpE y -> varOccsD y rest
  SpliceE _ _ y -> varOccsD y rest
  QuoteE _ _ -> rest
  QuasiE _ _ -> rest
  ConE _ -> rest
  LitE _ -> rest
  where
    travOcc Nothing r = r
    travOcc (Just e) r = varOccsD e r
    optOcc Nothing r = r
    optOcc (Just e) r = varOccsD e r
    clauseOcc (Clause _ (NormalB y) _) r = varOccsD y r
    clauseOcc _ r = r
    decOcc (ValD _ (NormalB r_) _) r = varOccsD r_ r
    decOcc _ r = r
    matchOcc (Match _ (NormalB y) _) r = varOccsD y r
    matchOcc _ r = r
    stmtOcc s r = case s of
      BindS _ y -> varOccsD y r
      LetS _ -> r
      NoBindS y -> varOccsD y r
      ParS xss -> foldr (\xs r2 -> foldr stmtOcc r2 xs) r xss
    rangeOcc r_ r = case r_ of
      FromR y -> varOccsD y r
      FromThenR y z -> varOccsD y (varOccsD z r)
      FromToR y z -> varOccsD y (varOccsD z r)
      FromThenToR y z w -> varOccsD y (varOccsD z (varOccsD w r))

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
      MTmcLoop _ _ _ _ _ _ -> rest
      MManagedSlice _ _ _ -> rest
      MSimdCountedLoop _ _ _ b -> exprPrimsD b rest
      MMakeHaskellWeak _ _ _ -> rest
      MChargeBytes _ b -> exprPrimsD b rest
    altPrimsD (MstgAlt _ _ b) rest = exprPrimsD b rest

-- ---------------------------------------------------------------------------
-- Splice expansion (moved from the @ghc-pure-th@ standalone driver so the
-- unified @\<triple\>-ghc@ entrypoint shares one implementation).
-- ---------------------------------------------------------------------------

-- | Expand one splice unit to Haskell source text.
expandUnit :: EvalConfig -> SpliceUnit -> Either String String
expandUnit cfg unit = case unit of
  UnitQuoteExp e -> fmap renderExp (expandExp cfg e)
  UnitQuoteDec ds -> Right (unlines (map renderDec ds))
  UnitQuoteType t -> Right (renderType t)
  UnitQuotePat p -> Right (renderPat p)
  UnitQuoteTyped e -> fmap renderExp (expandExp cfg e)
  UnitSplice _ e -> case evalSplice cfg e of
    Left err -> Left (renderSpliceError err)
    Right r -> Right (renderExp (srExp r))
  UnitVarQuote n -> Right (renderName n)
  UnitTypeQuote n -> Right ("'" ++ renderName n)
  UnitQuasi q raw -> case expandQuasi q raw of
    Left err -> Left err
    Right e -> fmap renderExp (expandExp cfg e)

-- | Expand a splice unit in pattern position: @[p| .. |@ quotes pass
-- through, quasiquotes expand through the blessed @quotePat@
-- direction ('expandQuasiPat'), and every other unit fails closed
-- (only quotes and quasiquotes denote patterns).
expandUnitPat :: SpliceUnit -> Either String Pat
expandUnitPat unit = case unit of
  UnitQuotePat p -> Right p
  UnitQuasi q raw -> expandQuasiPat q raw
  _other -> Left ("pattern expansion supports only [p| .. |] and blessed quasiquotes, got " ++ show _other)

-- | Expand nested splices inside an expression: supported integer
-- splices evaluate through BCOv2 and splice back as literals.
expandExp :: EvalConfig -> Exp -> Either String Exp
expandExp cfg e = case e of
  SpliceE k raw x -> case evalSplice cfg x of
    Left err -> Left ("in $(" ++ raw ++ "): " ++ renderSpliceError err)
    Right r -> Right (srExp r)
    where _ = k
  AppE f x -> AppE <$> expandExp cfg f <*> expandExp cfg x
  AppTypeE f t -> AppTypeE <$> expandExp cfg f <*> pure t
  InfixE ml o mr -> InfixE <$> trav ml <*> expandExp cfg o <*> trav mr
    where trav = maybe (Right Nothing) (fmap Just . expandExp cfg)
  UInfixE a o b -> UInfixE <$> expandExp cfg a <*> expandExp cfg o <*> expandExp cfg b
  ParensE x -> ParensE <$> expandExp cfg x
  LamE ps b -> LamE ps <$> expandExp cfg b
  LamCaseE cs -> LamCaseE <$> mapM (expandClause cfg) cs
  TupE xs -> TupE <$> mapM (maybe (Right Nothing) (fmap Just . expandExp cfg)) xs
  UnboxedTupE xs -> UnboxedTupE <$> mapM (maybe (Right Nothing) (fmap Just . expandExp cfg)) xs
  UnboxedSumE x alt arity -> (\y -> UnboxedSumE y alt arity) <$> expandExp cfg x
  ListE xs -> ListE <$> mapM (expandExp cfg) xs
  SigE x t -> SigE <$> expandExp cfg x <*> pure t
  LetE ds b -> LetE ds <$> expandExp cfg b
  CaseE s ms -> CaseE <$> expandExp cfg s <*> mapM (expandMatch cfg) ms
  CondE c t f -> CondE <$> expandExp cfg c <*> expandExp cfg t <*> expandExp cfg f
  MultiIfE gs -> MultiIfE <$> mapM (\(g, x) -> (,) <$> expandGuard cfg g <*> expandExp cfg x) gs
  DoE ss -> DoE <$> mapM (expandStmt cfg) ss
  CompE ss -> CompE <$> mapM (expandStmt cfg) ss
  ArithSeqE r -> ArithSeqE <$> expandRange cfg r
  TExpE x -> TExpE <$> expandExp cfg x
  QuoteE _ _ -> Right e
  QuasiE q raw -> case expandQuasi q raw of
    Left err -> Left err
    Right x -> expandExp cfg x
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

-- | Expand a clause body.
expandClause :: EvalConfig -> Clause -> Either String Clause
expandClause cfg (Clause ps b ds) = Clause ps <$> expandBody cfg b <*> pure ds

-- | Expand a match body.
expandMatch :: EvalConfig -> Match -> Either String Match
expandMatch cfg (Match p b ds) = Match p <$> expandBody cfg b <*> pure ds

-- | Expand a body.
expandBody :: EvalConfig -> Body -> Either String Body
expandBody cfg b = case b of
  NormalB x -> NormalB <$> expandExp cfg x
  GuardedB gs -> GuardedB <$> mapM (\(g, x) -> (,) <$> expandGuard cfg g <*> expandExp cfg x) gs

-- | Expand a guard.
expandGuard :: EvalConfig -> Guard -> Either String Guard
expandGuard cfg g = case g of
  NormalG x -> NormalG <$> expandExp cfg x
  PatG s -> PatG <$> expandStmt cfg s

-- | Expand a statement.
expandStmt :: EvalConfig -> Stmt -> Either String Stmt
expandStmt cfg s = case s of
  BindS p x -> BindS p <$> expandExp cfg x
  LetS ds -> Right (LetS ds)
  NoBindS x -> NoBindS <$> expandExp cfg x
  ParS xss -> ParS <$> mapM (mapM (expandStmt cfg)) xss

-- | Expand an arithmetic sequence.
expandRange :: EvalConfig -> Range -> Either String Range
expandRange cfg r = case r of
  FromR x -> FromR <$> expandExp cfg x
  FromThenR x y -> FromThenR <$> expandExp cfg x <*> expandExp cfg y
  FromToR x y -> FromToR <$> expandExp cfg x <*> expandExp cfg y
  FromThenToR x y z -> FromThenToR <$> expandExp cfg x <*> expandExp cfg y <*> expandExp cfg z

-- | Expand a blessed quasi-quoter (library implementation).
expandQuasi :: String -> String -> Either String Exp
expandQuasi = expandQuasiQuoter
