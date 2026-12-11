-- SPDX-License-Identifier: Apache-2.0
-- | Bounded small-step reference evaluator for 'MstgModule'.
--
-- Supports scalar recursion, algebraic data, 'MRegionVirtualCon',
-- 'MTmcLoop', memoized thunks (locals and shared global CAFs, so
-- nested global sharing stays linear) with a sharing counter, 'MAllocSingleEntry',
-- 'MAllocSelector', 'MUnboxedReturn' and the @-O0@ base subset. Nodes
-- that need machine memory or the RTS ('MManagedSlice',
-- 'MMakeHaskellWeak', foreign calls) fail closed with a structured error.
--
-- @MstgCheck@ proves semantic equivalence (@eval raw == eval (opt raw)@)
-- across 0, 1 and all 10 passes through this evaluator.
module MstgEval
  ( EvalValue (..)
  , EvalError (..)
  , OptLevel (..)
  , optLevelLabel
  , allOptLevels
  , defaultStepBudget
  , evalModule
  , evalModuleCount
  , evalModuleNF
  , evalModuleBounded
  , evalModuleBoundedCount
  , evalModuleNFBounded
  , evalModuleNFBoundedCount
  , nullaryEntries
  , SharingParity (..)
  , sharingParity
  , sharingPreserved
  ) where

import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import MstgAst
import MstgTotal (indexList)

-- | Weak-head-normal values. Thunk fields stay lazy behind 'VThunkRef'.
data EvalValue
  = VInt Integer
  | VChar Integer
  | VBytes String
  | VFloatBits String
  | VDoubleBits String
  | VNullAddr
  | VLabel String String
  | VCon MstgIdent [EvalValue]
  | VThunkRef Int
  deriving (Eq, Show)

-- | Structured evaluation failure.
data EvalError = EvalError String
  deriving (Eq, Show)

-- | Optimisation tier for the metamorphic harness in 'MstgCheck':
-- @Opt0@ is the unoptimised reference, @Opt1@ a peephole/CSE subset,
-- and @Opt2@ the full default pipeline. The pass mapping itself
-- lives with the pipeline owner ('MstgCheck' via 'MstgOpt') so this
-- evaluator stays pipeline-free.
data OptLevel = Opt0 | Opt1 | Opt2
  deriving (Eq, Ord, Show)

-- | Command-line spelling of an optimisation tier.
optLevelLabel :: OptLevel -> String
optLevelLabel Opt0 = "-O0"
optLevelLabel Opt1 = "-O1"
optLevelLabel Opt2 = "-O2"

-- | Every tier, in increasing optimisation order.
allOptLevels :: [OptLevel]
allOptLevels = [Opt0, Opt1, Opt2]

-- | Default step budget (fuel units) for the unbounded entry points.
defaultStepBudget :: Int
defaultStepBudget = 10000000

type Addr = Int
type LocalEnv = [(MstgIdent, Binding)]

data Binding
  = BVal EvalValue
  | BThunk Addr
  | BClosure [MstgBinder] MstgExpr LocalEnv

data GlobalDef
  = GClosure [MstgBinder] MstgExpr
  | GThunk MstgExpr
  | GCon MstgIdent [MstgArg]
  | GSelector Int MstgIdent MstgArg
  | GBytes String

type GlobalEnv = [(MstgIdent, GlobalDef)]

data ThunkState
  = Unevaluated MstgExpr LocalEnv
  | SelectorThunk Int MstgIdent MstgArg LocalEnv
  | Evaluating
  | Evaluated EvalValue

data EvalStore = EvalStore
  { stNext :: !Addr
  , stThunks :: !(Map.Map Addr ThunkState)
  , stGlobals :: !(Map.Map MstgIdent Addr)
  , stForces :: !Int
  , stFuel :: !Int
  }
-- See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207': strict counters
-- and thunk table admit no @stNext@/@stForces@ thunk buildup across
-- millions of allocations and forces.

newtype Eval a = Eval {unEval :: GlobalEnv -> EvalStore -> Either EvalError (a, EvalStore)}

instance Functor Eval where
  fmap f (Eval run) = Eval (\globals store -> case run globals store of
    Left err -> Left err
    Right (x, store2) -> Right (f x, store2))

instance Applicative Eval where
  pure x = Eval (\_ store -> Right (x, store))
  Eval runF <*> Eval runX = Eval (\globals store -> case runF globals store of
    Left err -> Left err
    Right (f, store2) -> case runX globals store2 of
      Left err -> Left err
      Right (x, store3) -> Right (f x, store3))

instance Monad Eval where
  Eval run >>= k = Eval (\globals store -> case run globals store of
    Left err -> Left err
    Right (x, store2) -> unEval (k x) globals store2)

throwE :: String -> Eval a
throwE msg = Eval (\_ _ -> Left (EvalError msg))

getStore :: Eval EvalStore
getStore = Eval (\_ store -> Right (store, store))

putStore :: EvalStore -> Eval ()
putStore store = Eval (\_ _ -> Right ((), store))

askGlobals :: Eval GlobalEnv
askGlobals = Eval (\globals store -> Right (globals, store))

burnFuel :: Eval ()
burnFuel = do
  store <- getStore
  if stFuel store <= 0
    then throwE "evaluation fuel exhausted (possible divergence)"
    else putStore (store {stFuel = stFuel store - 1})

allocThunk :: ThunkState -> Eval Addr
allocThunk state = do
  store <- getStore
  let addr = stNext store
  putStore (store {stNext = addr + 1, stThunks = Map.insert addr state (stThunks store)})
  return addr

updateThunk :: Addr -> ThunkState -> Eval ()
updateThunk addr state = do
  store <- getStore
  putStore (store {stThunks = Map.insert addr state (stThunks store)})

lookupThunk :: Addr -> Eval ThunkState
lookupThunk addr = do
  store <- getStore
  case Map.lookup addr (stThunks store) of
    Just state -> return state
    Nothing -> throwE "unknown thunk address"

bumpForces :: Eval ()
bumpForces = do
  store <- getStore
  putStore (store {stForces = stForces store + 1})

-- Literals.

litValue :: MstgLit -> Eval EvalValue
litValue lit = case lit of
  NumberLit _ text -> case readDecimal text of
    Just n -> return (VInt n)
    Nothing -> throwE ("bad number literal: " ++ text)
  CharLit text -> case readDecimal text of
    Just n -> return (VChar n)
    Nothing -> throwE ("bad char literal: " ++ text)
  StringLit bytes -> return (VBytes bytes)
  NullAddrLit -> return VNullAddr
  FloatBits bits -> return (VFloatBits bits)
  DoubleBits bits -> return (VDoubleBits bits)
  RubbishLit _ -> throwE "rubbish literal has no value"
  LabelLit name what -> return (VLabel name what)

-- B3: single-pass decimal parse (linear): validate and accumulate in one
-- traversal instead of 'validDigits' + 'digitsValue' (two passes).
-- Accepts exactly "0" and "-0" plus an optional '-' followed by a
-- non-zero digit and zero or more digits; "-" alone is refused.
-- 'read' is banned (INV-QUAL-004 partial Prelude).
readDecimal :: String -> Maybe Integer
readDecimal input = case input of
  "0" -> Just 0
  "-0" -> Just 0
  ('-' : c : cs)
    | isNonZeroDigit c -> goNeg (0 - toInteger (fromEnum c - fromEnum '0')) cs
  (c : cs)
    | isNonZeroDigit c -> goPos (toInteger (fromEnum c - fromEnum '0')) cs
  _ -> Nothing
  where
    isNonZeroDigit :: Char -> Bool
    isNonZeroDigit c = c >= '1' && c <= '9'
    isDigit :: Char -> Bool
    isDigit c = c >= '0' && c <= '9'
    goPos :: Integer -> String -> Maybe Integer
    goPos acc [] = Just acc
    goPos acc (d : ds)
      | isDigit d = goPos (acc * 10 + toInteger (fromEnum d - fromEnum '0')) ds
      | otherwise = Nothing
    goNeg :: Integer -> String -> Maybe Integer
    goNeg acc [] = Just acc
    goNeg acc (d : ds)
      | isDigit d = goNeg (acc * 10 - toInteger (fromEnum d - fromEnum '0')) ds
      | otherwise = Nothing

-- Forcing and application.

forceVal :: EvalValue -> Eval EvalValue
forceVal (VThunkRef addr) = forceAddr addr
forceVal val = return val

forceAddr :: Addr -> Eval EvalValue
forceAddr addr = do
  state <- lookupThunk addr
  case state of
    Evaluated val -> return val
    Evaluating -> throwE "blackhole: infinite loop in thunk"
    Unevaluated expr env -> do
      updateThunk addr Evaluating
      burnFuel
      val <- evalExpr env expr
      updateThunk addr (Evaluated val)
      bumpForces
      return val
    SelectorThunk field con scrut env -> do
      updateThunk addr Evaluating
      burnFuel
      scrutVal <- forceVal =<< evalArg env scrut
      case scrutVal of
        VCon con2 vals
          | con2 == con && field >= 0 && field < length vals ->
              -- See Note [Total indexing over guarded lists] in MstgTotal.
              case indexList vals field of
                Just v -> do
                  val <- forceVal v
                  updateThunk addr (Evaluated val)
                  bumpForces
                  return val
                Nothing -> throwE "selector: field out of range"
        VCon _ _ -> throwE "selector: constructor mismatch"
        _ -> throwE "selector: scrutinee is not a constructor"

evalArg :: LocalEnv -> MstgArg -> Eval EvalValue
evalArg env arg = case arg of
  MLitArg lit -> litValue lit
  MVarArg ident -> case lookup ident env of
    Just (BVal val) -> return val
    Just (BThunk addr) -> return (VThunkRef addr)
    Just (BClosure _ _ _) -> throwE "bare closure used as argument"
    Nothing -> evalGlobalArg ident

evalGlobalArg :: MstgIdent -> Eval EvalValue
evalGlobalArg target = do
  globals <- askGlobals
  case lookup target globals of
    Just (GThunk expr) -> fmap VThunkRef (globalThunkAddr target expr)
    Just (GCon con conArgs) -> fmap (VCon con) (mapM (evalArg []) conArgs)
    Just (GBytes bytes) -> return (VBytes bytes)
    Just _ -> throwE "global function or constructor used as argument"
    Nothing -> throwE "unknown global in argument"

-- | Lazy argument binding: share thunks, keep values, defer the rest.
bindArg :: LocalEnv -> MstgArg -> Eval Binding
bindArg env arg = case arg of
  MLitArg lit -> fmap BVal (litValue lit)
  MVarArg ident -> case lookup ident env of
    Just binding -> return binding
    Nothing -> fmap toBinding (evalGlobalArg ident)

-- | Apply with pre-bound argument bindings (sharing-preserving).
applyBindings :: [MstgBinder] -> MstgExpr -> LocalEnv -> [Binding] -> Eval EvalValue
applyBindings params body closureEnv bindings
  | length params /= length bindings = throwE "arity mismatch in application"
  | otherwise = do
      burnFuel
      let env = zipWith (\binder binding -> (binderIdent binder, binding)) params bindings ++ closureEnv
      evalExpr env body

-- | Call by argument expressions: evaluated strictly in the CALLER's
-- environment, then bound (thunks shared, values kept, rest deferred).
applyClosure :: [MstgBinder] -> MstgExpr -> LocalEnv -> LocalEnv -> [MstgArg] -> Eval EvalValue
applyClosure params body closureEnv callerEnv args = do
  bindings <- mapM (bindArg callerEnv) args
  applyBindings params body closureEnv bindings

callGlobal :: MstgIdent -> [MstgArg] -> LocalEnv -> Eval EvalValue
callGlobal fun args env = do
  globals <- askGlobals
  case lookup fun globals of
    Just (GClosure params body)
      | length params == length args -> applyClosure params body [] env args
      | otherwise -> throwE "arity mismatch in global application"
    Just (GThunk expr)
      | null args -> forceAddr =<< globalThunkAddr fun expr
      | otherwise -> throwE "thunk applied to arguments"
    Just (GCon con conArgs)
      | null args -> fmap (VCon con) (mapM (evalArg env) conArgs)
      | otherwise -> throwE "constructor applied to arguments"
    Just (GSelector field con scrut)
      | null args -> do
          addr <- allocThunk (SelectorThunk field con scrut env)
          forceAddr addr
      | otherwise -> throwE "selector applied to arguments"
    Just (GBytes bytes)
      | null args -> return (VBytes bytes)
      | otherwise -> throwE "bytes applied to arguments"
    Nothing -> throwE "unknown function"

applyFun :: LocalEnv -> MstgIdent -> [MstgArg] -> Eval EvalValue
applyFun env fun args = case lookup fun env of
  Just (BClosure params body closureEnv) -> applyClosure params body closureEnv env args
  Just (BThunk addr)
    | null args -> forceAddr addr
    | otherwise -> throwE "thunk applied to arguments"
  Just (BVal _) -> throwE "value applied as function"
  Nothing -> callGlobal fun args env

-- | Call by already-bound values (used by TMC element mapping, where head
-- values may be shared thunks that must not be re-wrapped).
applyFunVal :: LocalEnv -> MstgIdent -> [Binding] -> Eval EvalValue
applyFunVal env fun bindings = case lookup fun env of
  Just (BClosure params body closureEnv) -> applyBindings params body closureEnv bindings
  Just (BThunk addr)
    | null bindings -> forceAddr addr
    | otherwise -> throwE "thunk applied to arguments"
  Just (BVal _) -> throwE "value applied as function"
  Nothing -> do
    globals <- askGlobals
    case lookup fun globals of
      Just (GClosure params body) -> applyBindings params body [] bindings
      Just (GThunk expr)
        | null bindings -> forceAddr =<< globalThunkAddr fun expr
        | otherwise -> throwE "thunk applied to arguments"
      _ -> throwE "unknown function for value application"

toBinding :: EvalValue -> Binding
toBinding (VThunkRef addr) = BThunk addr
toBinding val = BVal val

-- Primitive operations over forced integers.

evalPrimOp :: String -> [EvalValue] -> Eval EvalValue
evalPrimOp name vals = case (name, vals) of
  ("+#", [VInt a, VInt b]) -> return (VInt (a + b))
  ("-#", [VInt a, VInt b]) -> return (VInt (a - b))
  ("*#", [VInt a, VInt b]) -> return (VInt (a * b))
  ("==#", [VInt a, VInt b]) -> return (VInt (if a == b then 1 else 0))
  ("/=#", [VInt a, VInt b]) -> return (VInt (if a /= b then 1 else 0))
  ("<#", [VInt a, VInt b]) -> return (VInt (if a < b then 1 else 0))
  ("<=#", [VInt a, VInt b]) -> return (VInt (if a <= b then 1 else 0))
  (">#", [VInt a, VInt b]) -> return (VInt (if a > b then 1 else 0))
  (">=#", [VInt a, VInt b]) -> return (VInt (if a >= b then 1 else 0))
  ("negateInt#", [VInt a]) -> return (VInt (0 - a))
  _ -> throwE ("unsupported primop or operand: " ++ name)

-- Case matching.

-- | True for unboxed-tuple constructor names (@(#@, @(##@, ...):
-- two characters match directly with no imported prefix scan.
isUnboxedTupleCon :: String -> Bool
isUnboxedTupleCon ('(' : '#' : _) = True
isUnboxedTupleCon _ = False

matchAlts :: EvalValue -> MstgBinder -> [MstgAlt] -> LocalEnv -> Eval EvalValue
matchAlts scrut binder alts env = go ordered
  where
    -- GHC Core/STG puts DEFAULT first; it must be tried LAST so that
    -- MLitAlt/MDataAlt alternatives match before the fallthrough.
    -- B3: single-pass DEFAULT partition (linear): one stable traversal
    -- instead of two filter passes plus '(++)'.
    ordered = nonDef ++ isDef
    (nonDef, isDef) = part alts
    part [] = ([], [])
    part (a@(MstgAlt c _ _) : rest) =
      let (n, d) = part rest
       in if c == MDefaultAlt then (n, a : d) else (a : n, d)
    go [] = throwE "no matching case alternative"
    go (MstgAlt con binders rhs : rest) = case con of
      MDefaultAlt -> case binders of
        [] -> evalExpr ((binderIdent binder, BVal scrut) : env) rhs
        [single] -> evalExpr ((binderIdent single, BVal scrut) : (binderIdent binder, BVal scrut) : env) rhs
        _ -> throwE "default alternative binds at most one variable"
      MDataAlt want -> case scrut of
        VCon got vals
          | got == want && length binders == length vals ->
              evalExpr (zipWith (\b v -> (binderIdent b, toBinding v)) binders vals ++ (binderIdent binder, BVal scrut) : env) rhs
          | got == want -> throwE "constructor alternative arity mismatch"
          | otherwise -> go rest
        -- Unboxed tuples evaluate to their constructor value as well;
        -- match a "(#" constructor against a single non-constructor
        -- scrutinee by binding it directly when arities allow.
        -- See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207': two
        -- characters match directly (was 'Data.List.isPrefixOf').
        _ | isUnboxedTupleCon (miName want) && length binders <= 1 ->
          evalExpr (zipWith (\b _ -> (binderIdent b, BVal scrut)) binders [scrut]
            ++ (binderIdent binder, BVal scrut) : env) rhs
        _ -> throwE "data alternative against non-constructor scrutinee"
      MLitAlt lit -> do
        want <- litValue lit
        if want == scrut
          then case binders of
            [] -> evalExpr ((binderIdent binder, BVal scrut) : env) rhs
            _ -> throwE "literal alternative binds no variables"
          else go rest

-- Expression evaluation (results are in WHNF).

evalExpr :: LocalEnv -> MstgExpr -> Eval EvalValue
evalExpr env expr = case expr of
  MApp fun args -> applyFun env fun args
  -- A bare variable occurrence evaluates its binding: values come back
  -- directly, thunks are forced (with sharing), and only genuinely
  -- unbound locals fall through to the top-level link-time environment.
  MVar ident -> case lookup ident env of
    Just (BVal val) -> return val
    Just (BThunk addr) -> forceAddr addr
    Just (BClosure _ _ _) -> throwE "bare closure used as value"
    Nothing -> callGlobal ident [] env
  MLit lit -> litValue lit
  MCon con args -> fmap (VCon con) (mapM (evalArg env) args)
  MOp op args _ _ -> case op of
    MPrimOp name -> do
      vals <- mapM (\arg -> forceVal =<< evalArg env arg) args
      evalPrimOp name vals
    -- INV-QUAL-004: every non-primop shape is named, so a new
    -- 'MstgOp' variant fails the build (-Wincomplete-uni-patterns)
    -- instead of silently refusing as foreign.
    MPrimCall _ _ -> throwE "only primops evaluate (no foreign or primcall)"
    MForeignDynamic _ _ -> throwE "only primops evaluate (no foreign or primcall)"
    MForeignStatic _ _ _ _ -> throwE "only primops evaluate (no foreign or primcall)"
  MCase scrut binder _ alts -> do
    scrutVal <- forceVal =<< evalExpr env scrut
    matchAlts scrutVal binder alts env
  MLet rec binds body -> evalLet rec binds body env
  MLetNoEscape rec binds body -> evalLet rec binds body env
  MTick _ body -> evalExpr env body
  MDirectCall fun args _ -> applyFun env fun args
  MPureRecCall fun args _ _ -> applyFun env fun args
  MUnboxedReturn con args -> fmap (VCon con) (mapM (evalArg env) args)
  MAllocCon _ con args -> fmap (VCon con) (mapM (evalArg env) args)
  MAllocSelector field con scrut -> do
    addr <- allocThunk (SelectorThunk field con scrut env)
    forceAddr addr
  MSpeculativeEval _ fast _ -> evalExpr env fast
  MRegionVirtualCon con args -> fmap (VCon con) (mapM (evalArg env) args)
  MTmcLoop _ input nil cons elemFn _ -> evalTmc env input nil cons elemFn
  MManagedSlice _ _ _ -> throwE "cannot evaluate ManagedSlice (needs machine memory)"
  MSimdCountedLoop _ idx bound body -> evalSimd env idx bound body
  MMakeHaskellWeak _ _ _ -> throwE "cannot evaluate MakeHaskellWeak (needs RTS)"
  MChargeBytes _ body -> evalExpr env body

-- | Recursive lets tie the knot in two phases: closure values capture the
-- full extended environment lazily, thunk addresses are reserved up front
-- (so siblings can reference each other), thunk states are installed
-- against the full environment, and constructor values evaluate against
-- everything but sibling constructors (clean 'unbound variable' failure
-- instead of a black hole).
evalLet :: Bool -> [MstgBind] -> MstgExpr -> LocalEnv -> Eval EvalValue
evalLet _ binds body env = do
  addrs <- mapM (const (allocThunk Evaluating)) thunkBinds
  let thunkEntries = [(binderIdent binder, BThunk addr) | (MstgBind binder _, addr) <- zip thunkBinds addrs]
      envMid = thunkEntries ++ env
  conEntries <- mapM (evalConEntry envMid) conBinds
  let envFull = closureEntries ++ thunkEntries ++ conEntries ++ env
      closureEntries =
        [(name, BClosure params cbody envFull) | (name, params, cbody) <- closureTriples]
  mapM_ (installThunk envFull) (zip thunkBinds addrs)
  evalExpr envFull body
  where
    closureTriples =
      [(binderIdent binder, params, cbody)
      | MstgBind binder (MClosure _ _ _ params@(_ : _) cbody _ _) <- binds
      ]
    thunkBinds =
      [bind | bind@(MstgBind _ rhs) <- binds, isThunkRhs rhs]
    conBinds =
      [(binderIdent binder, con, args)
      | MstgBind binder (MConRhs _ con args _) <- binds
      ]
    isThunkRhs (MClosure _ _ _ [] _ _ _) = True
    isThunkRhs (MThunk _) = True
    isThunkRhs (MSingleEntry _) = True
    isThunkRhs (MSelector _ _ _) = True
    -- INV-QUAL-004: the non-thunk 'MstgRhs' shapes are named, so a
    -- new variant fails the build (-Wincomplete-uni-patterns)
    -- instead of silently classifying as a non-thunk.
    isThunkRhs (MClosure _ _ _ (_ : _) _ _ _) = False
    isThunkRhs (MConRhs _ _ _ _) = False
    installThunk fullEnv (MstgBind _ rhs, addr) = updateThunk addr (thunkState fullEnv rhs)
    thunkState fullEnv rhs = case rhs of
      MClosure _ _ _ [] cbody _ _ -> Unevaluated cbody fullEnv
      MThunk thunkBody -> Unevaluated thunkBody fullEnv
      MSingleEntry singleBody -> Unevaluated singleBody fullEnv
      MSelector field con scrut -> SelectorThunk field con scrut fullEnv
      -- INV-QUAL-004: the remaining 'MstgRhs' shapes are named, so
      -- a new variant fails the build (-Wincomplete-uni-patterns)
      -- instead of silently installing a blackhole. Neither arm is
      -- reachable through 'installThunk' (see 'thunkBinds': only
      -- nullary closures, thunks, single-entry code, and selectors
      -- install states), so both stay blackhole markers.
      MClosure _ _ _ (_ : _) _ _ _ -> Evaluating
      MConRhs _ _ _ _ -> Evaluating
    evalConEntry midEnv (name, con, args) = do
      vals <- mapM (evalArg midEnv) args
      return (name, BVal (VCon con vals))

-- | Destination-passing loop over an algebraic spine: @nil@ is evaluated
-- once and compared structurally; cons cells are rebuilt with mapped heads.
-- Element and tail values thread through directly (shared thunks stay
-- shared), never round-tripped through synthetic arguments.
evalTmc :: LocalEnv -> MstgArg -> MstgExpr -> MstgIdent -> MstgIdent -> Eval EvalValue
evalTmc env input nil cons elemFn = do
  nilVal <- forceVal =<< evalExpr env nil
  let loopVal val = do
        burnFuel
        forced <- forceVal val
        if forced == nilVal
          then return nilVal
          else case forced of
            VCon got (headVal : tailVal : _)
              | got == cons -> do
                  mapped <- applyFunVal env elemFn [toBinding headVal]
                  rest <- loopVal tailVal
                  return (VCon cons [mapped, rest])
            VCon _ _ -> throwE "TMC loop over non-cons spine"
            _ -> throwE "TMC loop over non-constructor value"
  loopVal =<< evalArg env input

-- | Counted loop: run the body for each index (forced, discarded) and
-- return the final bound, matching the @lowerSimd@ worker semantics.
evalSimd :: LocalEnv -> MstgBinder -> MstgArg -> MstgExpr -> Eval EvalValue
evalSimd env idx bound body = do
  boundVal <- forceVal =<< evalArg env bound
  case boundVal of
    -- B3: index loop without intermediate list (linear): tail-recursive
    -- counter instead of allocating '[0 .. n - 1]' for 'mapM_'.
    VInt n -> go 0 n >> return (VInt n)
    _ -> throwE "SIMD loop bound is not an integer"
  where
    go i n
      | i >= n = return ()
      | otherwise = do
          burnFuel
          _ <- forceVal =<< evalExpr ((binderIdent idx, BVal (VInt i)) : env) body
          go (i + 1) n

-- Top-level entry points.

globalEnv :: MstgModule -> GlobalEnv
globalEnv mm = concatMap itemDefs (mstgItems mm) ++ mapMaybe extConDef (mstgExternals mm)
  where
    itemDefs (MBindGroup _ binds) = map bindDef binds
    itemDefs (MStringItem binder bytes) = [(binderIdent binder, GBytes bytes)]
    -- Shared nullary constructors referenced as globals (GHC shares
    -- e.g. @[]@ as a top-level @v@-namespace reference rather than
    -- rebuilding it per use): resolve to the constructor value so
    -- case alternatives match. The @d@-namespace identity is what
    -- 'MDataAlt' patterns carry.
    -- B3: constructor table for nullary externals (linear): one shared
    -- table instead of a per-external 'find' scan over the datacon list.
    emptyCons :: Map.Map MstgIdent ()
    emptyCons =
      Map.fromList
        [(c, ()) | MstgDataCon c _ _ _ (FieldReps []) <- mstgDataCons mm]
    extConDef (MstgExternal ident arity _ _ _ _)
      | arity == 0
      , MstgIdent unit modul _ name parent ordinal <- ident
      , let con = MstgIdent unit modul "d" name parent ordinal
      , Map.member con emptyCons =
          Just (ident, GCon con [])
      | otherwise = Nothing
    bindDef (MstgBind binder rhs) = case rhs of
      MClosure _ _ _ [] body _ _ -> (binderIdent binder, GThunk body)
      MClosure _ _ _ params body _ _ -> (binderIdent binder, GClosure params body)
      MConRhs _ con args _ -> (binderIdent binder, GCon con args)
      MThunk body -> (binderIdent binder, GThunk body)
      MSingleEntry body -> (binderIdent binder, GThunk body)
      MSelector field con scrut -> (binderIdent binder, GSelector field con scrut)

initialStoreWith :: Int -> EvalStore
initialStoreWith budget = EvalStore 0 Map.empty Map.empty 0 budget

-- | Shared CAF address for a global thunk: allocated once per
-- evaluation, so a global referenced @n@ times (or nested through
-- other globals) is evaluated once instead of exponentially many
-- times. Allocation stays @O(log G)@ via the strict map.
globalThunkAddr :: MstgIdent -> MstgExpr -> Eval Addr
globalThunkAddr ident expr = do
  store <- getStore
  case Map.lookup ident (stGlobals store) of
    Just addr -> return addr
    Nothing -> do
      addr <- allocThunk (Unevaluated expr [])
      store2 <- getStore
      putStore (store2 {stGlobals = Map.insert ident addr (stGlobals store2)})
      return addr

-- | Top-level nullary entries (thunks, single-entry code, selectors
-- and nullary closures) evaluable with no arguments, in module
-- order. The boot-corpus metamorphic harness tries a bounded prefix
-- of these per module instead of applying open functions.
nullaryEntries :: MstgModule -> [MstgIdent]
nullaryEntries mm =
  [binderIdent binder | MBindGroup _ binds <- mstgItems mm, MstgBind binder rhs <- binds, isNullary rhs]
  where
    isNullary (MClosure _ _ _ [] _ _ _) = True
    isNullary (MThunk _) = True
    isNullary (MSingleEntry _) = True
    isNullary (MSelector _ _ _) = True
    isNullary (MClosure _ _ _ (_ : _) _ _ _) = False
    isNullary (MConRhs _ _ _ _) = False

-- | Refuse non-positive budgets before any step runs, so a zero or
-- negative budget can never masquerade as a successful evaluation.
checkBudget :: Int -> Either EvalError ()
checkBudget budget
  | budget <= 0 = Left (EvalError "step budget must be positive")
  | otherwise = Right ()

stepsUsed :: Int -> EvalStore -> Int
stepsUsed budget store = budget - stFuel store

-- | Evaluate a top-level closure applied to argument values.
evalModule :: MstgModule -> MstgIdent -> [EvalValue] -> Either EvalError EvalValue
evalModule mm entry args = fmap fst (evalModuleCount mm entry args)

-- | Bounded evaluation: at most @budget@ fuel units (one per forced
-- thunk, application, TMC/SIMD loop iteration) before failing closed
-- with a fuel-exhaustion error instead of diverging.
evalModuleBounded :: Int -> MstgModule -> MstgIdent -> [EvalValue] -> Either EvalError EvalValue
evalModuleBounded budget mm entry args =
  fmap (\(val, _, _) -> val) (evalModuleBoundedCount budget mm entry args)

-- | Bounded evaluation reporting @(value, thunk forces, steps used)@.
-- Steps used is the fuel consumed, so @steps <= budget@ on success
-- and the metamorphic harness can assert both bounds directly.
evalModuleBoundedCount :: Int -> MstgModule -> MstgIdent -> [EvalValue] -> Either EvalError (EvalValue, Int, Int)
evalModuleBoundedCount budget mm entry args = case checkBudget budget of
  Left err -> Left err
  Right () -> case entryExpr globals entry args of
    Left err -> Left err
    Right (env, expr) -> case unEval (evalExpr env expr) globals (initialStoreWith budget) of
      Left err -> Left err
      Right (val, store) -> Right (val, stForces store, stepsUsed budget store)
  where
    globals = globalEnv mm

-- | Evaluate to normal form: the weak-head-normal result with every nested
-- thunk field forced ('VCon' spines are fully evaluated, sharing
-- memoized thunks). Total only for finite values; the weak-head-normal
-- entry points stay lazy behind 'VThunkRef' by design.
evalModuleNF :: MstgModule -> MstgIdent -> [EvalValue] -> Either EvalError EvalValue
evalModuleNF mm entry args =
  fmap (\(val, _, _) -> val) (evalModuleNFBoundedCount defaultStepBudget mm entry args)

-- | Bounded normal-form evaluation (value only).
evalModuleNFBounded :: Int -> MstgModule -> MstgIdent -> [EvalValue] -> Either EvalError EvalValue
evalModuleNFBounded budget mm entry args =
  fmap (\(val, _, _) -> val) (evalModuleNFBoundedCount budget mm entry args)

-- | Bounded normal-form evaluation reporting
-- @(value, thunk forces, steps used)@ across both phases.
evalModuleNFBoundedCount :: Int -> MstgModule -> MstgIdent -> [EvalValue] -> Either EvalError (EvalValue, Int, Int)
evalModuleNFBoundedCount budget mm entry args = case checkBudget budget of
  Left err -> Left err
  Right () -> case entryExpr globals entry args of
    Left err -> Left err
    Right (env, expr) -> case unEval (evalExpr env expr) globals (initialStoreWith budget) of
      Left err -> Left err
      Right (val, store) -> case unEval (forceDeep val) globals store of
        Left err -> Left err
        Right (nf, store2) -> Right (nf, stForces store2, stepsUsed budget store2)
  where
    globals = globalEnv mm

-- | Deep-forcing traversal over an evaluated value.
forceDeep :: EvalValue -> Eval EvalValue
forceDeep val = do
  forced <- forceVal val
  case forced of
    VCon con vals -> VCon con <$> mapM forceDeep vals
    other -> return other

-- | Evaluate and report the total number of computed (non-cached) thunk
-- forces alongside the value. A shared @diamond@ thunk forced twice
-- through one binding reports exactly one computation.
evalModuleCount :: MstgModule -> MstgIdent -> [EvalValue] -> Either EvalError (EvalValue, Int)
evalModuleCount mm entry args =
  fmap (\(val, forces, _) -> (val, forces)) (evalModuleBoundedCount defaultStepBudget mm entry args)

-- | Thunk-sharing parity between a reference module and a candidate
-- (typically @-O2@-optimized) module evaluated at the same entry.
--
-- @spPreserved@ holds iff both evaluations agree on the value @and@
-- on the number of thunk computations (@spRawForces@ \/ @spOptForces@,
-- i.e. thunk updates): an optimizer that duplicates an expensive
-- thunk across 'MCase' arms or per use recomputes it and breaks
-- parity even when the final value is unchanged. When both sides
-- fail closed with the identical error (e.g. forcing a blackhole
-- thunk), parity holds with zero forces on both sides and
-- @spValueEq@ meaning \"identical failure\"; a one-sided failure or
-- differing failures never preserve parity.
data SharingParity = SharingParity
  { spRawForces :: !Int
  , spOptForces :: !Int
  , spValueEq :: !Bool
  , spPreserved :: !Bool
  } deriving (Eq, Show)

-- | Compare thunk-update counts (and values) of @raw@ and @opt@.
sharingParity :: MstgModule -> MstgModule -> MstgIdent -> [EvalValue] -> SharingParity
sharingParity raw opt entry args = case (evalModuleCount raw entry args, evalModuleCount opt entry args) of
  (Right (rawVal, rawForces), Right (optVal, optForces)) ->
    SharingParity rawForces optForces (rawVal == optVal) (rawVal == optVal && rawForces == optForces)
  (Left rawErr, Left optErr) ->
    SharingParity 0 0 (rawErr == optErr) (rawErr == optErr)
  (Right (_, rawForces), Left _) -> SharingParity rawForces 0 False False
  (Left _, Right (_, optForces)) -> SharingParity 0 optForces False False

-- | Boolean projection of 'sharingParity': @-O2@ preserved sharing.
sharingPreserved :: MstgModule -> MstgModule -> MstgIdent -> [EvalValue] -> Bool
sharingPreserved raw opt entry args = spPreserved (sharingParity raw opt entry args)

-- | Resolve a top-level entry applied to argument values to the local
-- environment and expression to evaluate. Function entries bind their
-- parameters; nullary data, selector, bytes and thunk entries (CAFs and
-- 'single-entry-selector' projections) evaluate their right-hand side in
-- the empty local environment, mirroring 'callGlobal'.
entryExpr :: GlobalEnv -> MstgIdent -> [EvalValue] -> Either EvalError (LocalEnv, MstgExpr)
entryExpr globals entry args = case lookup entry globals of
  Just (GClosure params body)
    | length params == length args ->
        Right (zipWith (\binder val -> (binderIdent binder, BVal val)) params args, body)
    | otherwise -> Left (EvalError "entry arity mismatch")
  Just (GThunk expr)
    | null args -> Right ([], expr)
    | otherwise -> Left (EvalError "thunk entry applied to arguments")
  Just (GCon con conArgs)
    | null args -> Right ([], MCon con conArgs)
    | otherwise -> Left (EvalError "data entry applied to arguments")
  Just (GSelector field con scrut)
    | null args -> Right ([], MAllocSelector field con scrut)
    | otherwise -> Left (EvalError "selector entry applied to arguments")
  Just (GBytes bytes)
    | null args -> Right ([], MLit (StringLit bytes))
    | otherwise -> Left (EvalError "bytes entry applied to arguments")
  Nothing -> Left (EvalError "unknown entry point")
