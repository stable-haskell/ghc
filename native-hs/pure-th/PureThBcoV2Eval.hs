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
-- * @if c then t else f@ over a comparison condition.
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
  ) where

import qualified Data.Map.Strict as Map
import MstgAst
import MstgToBcoV2 (compileMstgModule)
import BcoV2Ast (BcoV2Module (..))
import BcoV2Interp
import PureThAst
import PureThImpurityGate (ImpurityDiagnosis, GateResult (..), checkExp, checkEvalTrace)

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

-- | Every target 'PureTH' splices must agree on.
crossTargets :: [String]
crossTargets =
  [ "jvm-unknown-java25-ghc"
  , "clr-unknown-net10-ghc"
  , "wasm32-wasi-wasmgc-ghc"
  , "armv7a-linux"
  , "riscv64-linux"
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

-- | Build the closed splice module (gate already passed).
buildSpliceModule :: EvalConfig -> Exp -> Either SpliceError MstgModule
buildSpliceModule cfg e = case lowerSpliceExp e of
  Left msg -> Left (UnsupportedExp msg)
  Right body ->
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
      , mstgItems = [MBindGroup False [topFn body]]
      }
  where
    topFn body =
      MstgBind
        (MstgBinder (MstgIdent (Just "pureth") (Just "Splice") "v" "spliceMain" Nothing Nothing) [intRep] (Just True))
        (MClosure "single-entry" "current" [] [] body Nothing Nothing)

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

-- | Operator name to GHC primop.
arithOps :: [(String, String)]
arithOps =
  [ ("+", "+#"), ("-", "-#"), ("*", "*#")
  , ("+#", "+#"), ("-#", "-#"), ("*#", "*#")
  , ("quot", "quotInt#"), ("rem", "remInt#")
  , ("quotInt#", "quotInt#"), ("remInt#", "remInt#")
  , ("and", "and#"), ("or", "or#"), ("xor", "xor#")
  , ("==", "==#"), ("/=", "/=#"), ("<", "<#"), ("<=", "<=#"), (">", ">#"), (">=", ">=#")
  , ("==#", "==#"), ("/=#", "/=#"), ("<#", "<#"), ("<=#", "<=#"), (">#", ">#"), (">=#", ">=#")
  ]

-- | Lower a splice expression to a managed expression body.
lowerSpliceExp :: Exp -> Either String MstgExpr
lowerSpliceExp e = case runLower (lowerExpr e) (LSt 1 []) of
  Left msg -> Left msg
  Right (x, _) -> Right x

-- | Lowering state: fresh ordinal supply plus enclosing binders.
data LSt = LSt
  { lsNext :: Integer
  , lsScope :: [MstgIdent]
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
freshBinder base = Lower (\(LSt n scope) ->
  let ident = localIdent base n
  in Right (MstgBinder ident [intRep] Nothing, LSt (n + 1) (ident : scope)))

-- | Run with an extra binder in scope.
pushScope :: MstgBinder -> Lower a -> Lower a
pushScope b (Lower g) = Lower (\(LSt n scope) -> case g (LSt n (binderIdent b : scope)) of
  Left msg -> Left msg
  Right (a, LSt n' _) -> Right (a, LSt n' (binderIdent b : scope)))

-- | Lower an expression.
lowerExpr :: Exp -> Lower MstgExpr
lowerExpr e = case e of
  LitE (IntegerL n) -> return (MLit (NumberLit "int" (show n)))
  LitE (IntPrimL n) -> return (MLit (NumberLit "int" (show n)))
  ParensE x -> lowerExpr x
  InfixE (Just a) (VarE op) (Just b) -> case lookup (nameBase op) arithOps of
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
usedPrimops :: MstgModule -> [String]
usedPrimops m = concatMap itemPrims (mstgItems m)
  where
    itemPrims (MBindGroup _ bs) = concatMap bindPrims bs
    itemPrims (MStringItem _ _) = []
    bindPrims (MstgBind _ rhs) = rhsPrims rhs
    rhsPrims (MClosure _ _ _ _ body _ _) = exprPrims body
    rhsPrims (MConRhs _ _ _ _) = []
    rhsPrims (MThunk body) = exprPrims body
    rhsPrims (MSingleEntry body) = exprPrims body
    rhsPrims (MSelector _ _ _) = []
    exprPrims x = case x of
      MApp _ _ -> []
      MVar _ -> []
      MLit _ -> []
      MCon _ _ -> []
      MOp (MPrimOp p) _ _ _ -> [p]
      MOp _ _ _ _ -> []
      MCase s _ _ alts -> exprPrims s ++ concat [exprPrims b | MstgAlt _ _ b <- alts]
      MLet _ bs b -> concatMap bindPrims bs ++ exprPrims b
      MLetNoEscape _ bs b -> concatMap bindPrims bs ++ exprPrims b
      MTick _ b -> exprPrims b
      MDirectCall _ _ _ -> []
      MPureRecCall _ _ _ _ -> []
      MUnboxedReturn _ _ -> []
      MAllocCon _ _ _ -> []
      MAllocSelector _ _ _ -> []
      MSpeculativeEval _ a b -> exprPrims a ++ exprPrims b
      MRegionVirtualCon _ _ -> []
      MTmcLoop _ _ _ _ _ _ -> []
      MManagedSlice _ _ _ -> []
      MSimdCountedLoop _ _ _ b -> exprPrims b
      MMakeHaskellWeak _ _ _ -> []
      MChargeBytes _ b -> exprPrims b
