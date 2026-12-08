-- SPDX-License-Identifier: Apache-2.0
-- | Lossless bidirectional adapter between @Jstg.Ast.AstDoc@ (JSTG 2.2,
-- forward-compatible with 2.3 advisory facts) and 'MstgModule'.
--
-- * @fromJstgDoc@ lifts the @-O0@ base subset (zero-arg applications become
--   canonical 'MVar' enters).
-- * @toJstgDoc@ lowers every @MSTG 3.0@ managed node back to a valid
--   'AstDoc' (destination-passing loops, virtual constructors and slices
--   desugar to pure let\/case\/primop forms) so legacy consumers
--   (@ClassFileWriter@, @CilDllWriter@, @MstgToLlvmBitcode@) keep working.
--
-- Note [B3 PkgCas Slices Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 linearizes this bridge to @O(N log N)@: capture-avoiding
-- substitution tests binder shadowing against strict 'Set.Set's
-- instead of linear 'elem' scans over binder lists, alongside the
-- existing 'Map.Map'\/'Set.Set' lowering environment. Lowered
-- documents and refusal behavior are byte-identical.
module MstgBridge
  ( fromJstgDoc
  , toJstgDoc
  , advisoryKeys
  ) where

import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Ast hiding (DoubleBits, FieldReps, FloatBits, ForeignDynamic, ForeignStatic, UnboxedLayout)
import MstgTotal (indexList)
import qualified Jstg.Ast as JA
import Jstg.Json (JVal (..))
import MstgAst

-- | Fresh-ordinal supply threaded manually (the build closure is
-- @base@-only, so no @mtl@ state monad).
newtype Fresh a = Fresh {runFresh :: Integer -> (a, Integer)}

instance Functor Fresh where
  fmap f (Fresh run) = Fresh (\supply -> let (x, supply2) = run supply in (f x, supply2))

instance Applicative Fresh where
  pure x = Fresh (\supply -> (x, supply))
  Fresh runF <*> Fresh runX = Fresh (\supply -> case runF supply of
    (f, supply2) -> case runX supply2 of
      (x, supply3) -> (f x, supply3))

instance Monad Fresh where
  Fresh run >>= k = Fresh (\supply -> case run supply of
    (x, supply2) -> runFresh (k x) supply2)

evalFresh :: Fresh a -> Integer -> a
evalFresh (Fresh run) supply = fst (run supply)

-- | Header keys surfaced into 'mstgAdvisory' when present as strings.
-- Present in 2.2 producers and extended by 2.3 (@tag_sig@, @cpr@,
-- @one_shot@, @strictness@).
advisoryKeys :: [String]
advisoryKeys = ["tag_sig", "cpr", "one_shot", "strictness"]

-- Lifting: JSTG -> MSTG.

fromJstgDoc :: TargetProfile -> AstDoc -> Either String MstgModule
fromJstgDoc profile doc = do
  items <- mapM fromItem (astItems doc)
  let header = astHeader doc
  Right
    ( MstgModule
        { mstgUnit = astUnit doc
        , mstgName = astModule doc
        , mstgTarget = tpName profile
        , mstgJstgVersion = astVersion doc
        , mstgHeader = header
        , mstgAdvisory = extractAdvisory header
        , mstgDataCons = map fromDataCon (astConstructors doc)
        , mstgTyCons = map fromTyCon (astTycons doc)
        , mstgExternals = map fromExternal (astExternals doc)
        , mstgItems = items
        }
    )

extractAdvisory :: [(String, JVal)] -> [(String, String)]
extractAdvisory header =
  [(key, text) | key <- advisoryKeys, Just (JStr text) <- [lookup key header]]

fromIdent :: AstIdent -> MstgIdent
fromIdent ident =
  MstgIdent
    { miUnit = identUnit ident
    , miModule = identModule ident
    , miNamespace = identNamespace ident
    , miName = identName ident
    , miParent = identParent ident
    , miOrdinal = identOrdinal ident
    }

fromRep :: AstRep -> MstgRep
fromRep (AstRep spelling) = MstgRep spelling

fromBinder :: AstBinder -> MstgBinder
fromBinder binder =
  MstgBinder (fromIdent ident) (map fromRep reps) exported
  where
    AstBinder ident reps exported = binder

fromLit :: AstLiteral -> MstgLit
fromLit lit = case lit of
  NumberLiteral typ text -> NumberLit typ text
  CharLiteral text -> CharLit text
  StringLiteral bytes -> StringLit bytes
  NullAddrLiteral -> NullAddrLit
  JA.FloatBits bits -> FloatBits bits
  JA.DoubleBits bits -> DoubleBits bits
  RubbishLiteral reps -> RubbishLit (map fromRep reps)
  LabelLiteral name what -> LabelLit name what

fromOp :: AstOperation -> MstgOp
fromOp op = case op of
  PrimOp name -> MPrimOp name
  PrimCall label unit -> MPrimCall label unit
  JA.ForeignDynamic conv safety -> MForeignDynamic conv safety
  JA.ForeignStatic conv safety label isFunc -> MForeignStatic conv safety label isFunc

fromArg :: AstArg -> MstgArg
fromArg arg = case arg of
  AstVar ident -> MVarArg (fromIdent ident)
  AstLitArg lit -> MLitArg (fromLit lit)

fromAltType :: AstAltType -> MstgAltType
fromAltType altType = case altType of
  PolyAlt -> MPolyAlt
  MultiAlt arity -> MMultiAlt arity
  AlgAlt tycon -> MAlgAlt (fromIdent tycon)
  PrimAlt rep -> MPrimAlt (fromRep rep)

fromAltCon :: AstAltCon -> MstgAltCon
fromAltCon altCon = case altCon of
  DefaultAlt -> MDefaultAlt
  DataAlt con -> MDataAlt (fromIdent con)
  LitAlt lit -> MLitAlt (fromLit lit)

fromAlt :: AstAlt -> MstgAlt
fromAlt (AstAlt con binders rhs) =
  MstgAlt (fromAltCon con) (map fromBinder binders) (fromExpr rhs)

fromExpr :: AstExpr -> MstgExpr
fromExpr expr = case expr of
  AstApp fun [] -> MVar (fromIdent fun)
  AstApp fun args -> MApp (fromIdent fun) (map fromArg args)
  AstLit lit -> MLit (fromLit lit)
  AstCon con args _ -> MCon (fromIdent con) (map fromArg args)
  AstOp op args reps tycon ->
    MOp (fromOp op) (map fromArg args) (map fromRep reps) (fmap fromIdent tycon)
  AstCase scrut binder altType alts ->
    MCase (fromExpr scrut) (fromBinder binder) (fromAltType altType) (map fromAlt alts)
  AstLet rec binds body -> MLet rec (map (fromBind False) binds) (fromExpr body)
  AstLetNoEscape rec binds body ->
    MLetNoEscape rec (map (fromBind False) binds) (fromExpr body)
  AstTick tick body -> MTick tick (fromExpr body)

fromRhs :: AstRhs -> MstgRhs
fromRhs rhs = case rhs of
  AstClosure update ccs free args body typeReps deadEnd ->
    MClosure update ccs (map fromIdent free) (map fromBinder args)
      (fromExpr body) (fmap (map fromRep) typeReps) deadEnd
  AstConRhs ccs con args ticks -> MConRhs ccs (fromIdent con) (map fromArg args) ticks

fromBind :: Bool -> AstBind -> MstgBind
fromBind _ (AstBind binder rhs) = MstgBind (fromBinder binder) (fromRhs rhs)

fromItem :: AstItem -> Either String MstgItem
fromItem item = case item of
  AstBindGroup rec binds -> Right (MBindGroup rec (map (fromBind True) binds))
  AstString binder bytes -> Right (MStringItem (fromBinder binder) bytes)

fromDataCon :: AstConstructor -> MstgDataCon
fromDataCon (AstConstructor ident tycon tag arity layout) =
  MstgDataCon (fromIdent ident) (fromIdent tycon) tag arity (fromLayout layout)
  where
    fromLayout (JA.FieldReps reps) = FieldReps (map fromRep reps)
    fromLayout (JA.UnboxedLayout kind) = UnboxedLayout kind

fromTyCon :: AstTycon -> MstgTyCon
fromTyCon (AstTycon ident ctors) =
  MstgTyCon (fromIdent ident) [(fromIdent con, tag) | (con, tag) <- ctors]

fromExternal :: AstExternal -> MstgExternal
fromExternal (AstExternal ident arity lf details reps deadEnd) =
  MstgExternal (fromIdent ident) arity lf details (fmap (map fromRep) reps) deadEnd

-- Lowering: MSTG -> JSTG (valid legacy AstDoc).

-- | Lowering environment: constructor table, tycon table, top-level
-- binder names (for fresh global generation), and an ord supply.
-- 'Map.Map'\/'Set.Set' lookups keep lowering @O(N log N)@ on large
-- modules (the association-list version was quadratic in the
-- constructor\/top-level-binder counts).
data LowerEnv = LowerEnv
  { leCons :: Map.Map MstgIdent (MstgIdent, Maybe [MstgRep])
  , leTyCons :: Map.Map MstgIdent [MstgIdent]
  , leGlobals :: Set.Set String
  }

conLayout :: LowerEnv -> MstgIdent -> Either String (MstgIdent, Maybe [MstgRep])
conLayout env con = case Map.lookup con (leCons env) of
  Just found -> Right found
  Nothing -> Left ("toJstgDoc: constructor not in table: " ++ miName con)

-- | Field layout for lowering positions that bind fields (selectors and
-- TMC loops); unboxed-layout constructors fail closed here.
conFields :: LowerEnv -> MstgIdent -> Either String (MstgIdent, [MstgRep])
conFields env con = case conLayout env con of
  Left err -> Left err
  Right (_, Nothing) -> Left "toJstgDoc: constructor has unboxed layout"
  Right (tycon, Just reps) -> Right (tycon, reps)

tyconCtors :: LowerEnv -> MstgIdent -> [MstgIdent]
tyconCtors env tycon = fromMaybe [] (Map.lookup tycon (leTyCons env))

toJstgDoc :: MstgModule -> Either String AstDoc
toJstgDoc mm =
  let env =
        LowerEnv
          { leCons = Map.fromList [(con, (tycon, repsOf layout)) | MstgDataCon con tycon _ _ layout <- mstgDataCons mm]
          , leTyCons = Map.fromList [(tycon, map fst ctors) | MstgTyCon tycon ctors <- mstgTyCons mm]
          , leGlobals = Set.fromList [miName (mbIdent binder) | item <- mstgItems mm, binder <- boundBindersItem item]
          }
      maxOrd = maxOrdOf 0 [ord | item <- mstgItems mm, binder <- allBinders item, Just ord <- [miOrdinal (mbIdent binder)]]
   in evalFresh (lowerModule env mm) (maxOrd + 1)
  where
    repsOf (FieldReps reps) = Just reps
    repsOf (UnboxedLayout _) = Nothing
    -- INV-QUAL-004: explicit strict tail recursion instead of the
    -- partial 'maximum' (which throws on @[]@). The @0@ seed keeps
    -- the empty-module floor, so reachable behaviour is identical.
    maxOrdOf :: Integer -> [Integer] -> Integer
    maxOrdOf acc [] = acc
    maxOrdOf acc (o : os) =
      let acc' = if o > acc then o else acc
       in acc' `seq` maxOrdOf acc' os
    allBinders (MBindGroup _ binds) = concatMap bindBinders binds
    allBinders (MStringItem binder _) = [binder]
    bindBinders (MstgBind binder rhs) = binder : rhsBinders rhs
    rhsBinders (MClosure _ _ _ args body _ _) = args ++ exprBinders body
    rhsBinders (MConRhs _ _ _ _) = []
    rhsBinders (MThunk body) = exprBinders body
    rhsBinders (MSingleEntry body) = exprBinders body
    rhsBinders (MSelector _ _ _) = []
    exprBinders expr = case expr of
      MCase scrut binder _ alts -> binder : exprBinders scrut ++ concatMap altBinders alts
      MLet _ binds body -> concatMap bindBinders binds ++ exprBinders body
      MLetNoEscape _ binds body -> concatMap bindBinders binds ++ exprBinders body
      MTick _ body -> exprBinders body
      MSpeculativeEval _ fast fallback -> exprBinders fast ++ exprBinders fallback
      MTmcLoop hole _ nil _ _ _ -> hole : exprBinders nil
      MSimdCountedLoop _ idx _ body -> idx : exprBinders body
      MChargeBytes _ body -> exprBinders body
      -- INV-QUAL-004: every binder-free leaf shape is named, so a new
      -- 'MstgExpr' variant fails the build (-Wincomplete-uni-patterns)
      -- instead of silently reporting no binders.
      MApp _ _ -> []
      MVar _ -> []
      MLit _ -> []
      MCon _ _ -> []
      MOp _ _ _ _ -> []
      MDirectCall _ _ _ -> []
      MPureRecCall _ _ _ _ -> []
      MUnboxedReturn _ _ -> []
      MAllocCon _ _ _ -> []
      MAllocSelector _ _ _ -> []
      MRegionVirtualCon _ _ -> []
      MManagedSlice _ _ _ -> []
      MMakeHaskellWeak _ _ _ -> []
    altBinders (MstgAlt _ binders rhs) = binders ++ exprBinders rhs

freshOrd :: Fresh Integer
freshOrd = Fresh (\supply -> (supply, supply + 1))

freshLocal :: String -> [MstgRep] -> Fresh MstgBinder
freshLocal name reps = do
  ord <- freshOrd
  return (MstgBinder (localIdent name ord) reps Nothing)

freshGlobal :: LowerEnv -> String -> String
freshGlobal env base = go (0 :: Int)
  where
    go n =
      let cand = if n == 0 then base else base ++ "$" ++ show n
       in if cand `Set.notMember` leGlobals env then cand else go (n + 1)

lowerModule :: LowerEnv -> MstgModule -> Fresh (Either String AstDoc)
lowerModule env mm = do
  lowered <- mapM (lowerItem env) (mstgItems mm)
  return $ do
    items <- sequence lowered
    Right
      ( AstDoc
          { astVersion = mstgJstgVersion mm
          , astUnit = mstgUnit mm
          , astModule = mstgName mm
          , astHeader = mergeAdvisory (mstgHeader mm) (mstgAdvisory mm)
          , astItems = items
          , astConstructors = map lowerDataCon (mstgDataCons mm)
          , astTycons = map lowerTyCon (mstgTyCons mm)
          , astExternals = map lowerExternal (mstgExternals mm)
          }
      )

mergeAdvisory :: [(String, JVal)] -> [(String, String)] -> [(String, JVal)]
mergeAdvisory header advisory =
  header ++ [(key, JStr text) | (key, text) <- advisory, lookup key header == Nothing]

toIdent :: MstgIdent -> AstIdent
toIdent ident =
  AstIdent
    { identEntity = BindingEntity
    , identUnit = miUnit ident
    , identModule = miModule ident
    , identNamespace = miNamespace ident
    , identName = miName ident
    , identParent = miParent ident
    , identOrdinal = miOrdinal ident
    }

toConIdent :: MstgIdent -> AstIdent
toConIdent ident = (toIdent ident) {identEntity = ConstructorEntity}

toTyConIdent :: MstgIdent -> AstIdent
toTyConIdent ident = (toIdent ident) {identEntity = TyconEntity}

toRep :: MstgRep -> AstRep
toRep (MstgRep spelling) = AstRep spelling

toBinder :: MstgBinder -> AstBinder
toBinder (MstgBinder ident reps exported) =
  AstBinder (toIdent ident) (map toRep reps) exported

-- | Mstg-side binder identity without the ambiguous record selector.
mbIdent :: MstgBinder -> MstgIdent
mbIdent (MstgBinder ident _ _) = ident

toLit :: MstgLit -> AstLiteral
toLit lit = case lit of
  NumberLit typ text -> NumberLiteral typ text
  CharLit text -> CharLiteral text
  StringLit bytes -> StringLiteral bytes
  NullAddrLit -> NullAddrLiteral
  FloatBits bits -> JA.FloatBits bits
  DoubleBits bits -> JA.DoubleBits bits
  RubbishLit reps -> RubbishLiteral (map toRep reps)
  LabelLit name what -> LabelLiteral name what

toOp :: MstgOp -> AstOperation
toOp op = case op of
  MPrimOp name -> PrimOp name
  MPrimCall label unit -> PrimCall label unit
  MForeignDynamic conv safety -> JA.ForeignDynamic conv safety
  MForeignStatic conv safety label isFunc -> JA.ForeignStatic conv safety label isFunc

toArg :: MstgArg -> AstArg
toArg arg = case arg of
  MVarArg ident -> AstVar (toIdent ident)
  MLitArg lit -> AstLitArg (toLit lit)

argToExpr :: MstgArg -> MstgExpr
argToExpr (MVarArg ident) = MVar ident
argToExpr (MLitArg lit) = MLit lit

lowerDataCon :: MstgDataCon -> AstConstructor
lowerDataCon (MstgDataCon con tycon tag arity layout) =
  AstConstructor (toConIdent con) (toTyConIdent tycon) tag arity (lowerLayout layout)
  where
    lowerLayout (FieldReps reps) = JA.FieldReps (map toRep reps)
    lowerLayout (UnboxedLayout kind) = JA.UnboxedLayout kind

lowerTyCon :: MstgTyCon -> AstTycon
lowerTyCon (MstgTyCon tycon ctors) =
  AstTycon (toTyConIdent tycon) [(toConIdent con, tag) | (con, tag) <- ctors]

lowerExternal :: MstgExternal -> AstExternal
lowerExternal (MstgExternal ident arity lf details reps deadEnd) =
  AstExternal (toIdent ident) arity lf details (fmap (map toRep) reps) deadEnd

lowerItem :: LowerEnv -> MstgItem -> Fresh (Either String AstItem)
lowerItem env item = case item of
  MBindGroup rec binds -> do
    lowered <- mapM (lowerBind env) binds
    return (fmap (AstBindGroup rec) (sequence lowered))
  MStringItem binder bytes -> return (Right (AstString (toBinder binder) bytes))

lowerBind :: LowerEnv -> MstgBind -> Fresh (Either String AstBind)
lowerBind env (MstgBind binder rhs) = do
  lowered <- lowerRhs env rhs
  return (fmap (AstBind (toBinder binder)) lowered)

lowerRhs :: LowerEnv -> MstgRhs -> Fresh (Either String AstRhs)
lowerRhs env rhs = case rhs of
  MClosure update ccs free args body typeReps deadEnd -> do
    lowered <- lowerExpr env body
    return
      ( fmap
          (\b -> AstClosure update ccs (map toIdent free) (map toBinder args) b
            (fmap (map toRep) typeReps) deadEnd)
          lowered
      )
  MConRhs ccs con args ticks ->
    return (Right (AstConRhs ccs (toConIdent con) (map toArg args) ticks))
  MThunk body -> thunkClosure env "updatable" body
  MSingleEntry body -> thunkClosure env "single-entry" body
  MSelector field con scrut -> case conFields env con of
    Left err -> return (Left err)
    Right (tycon, reps)
      | field < 0 || field >= length reps ->
          return (Left ("toJstgDoc: selector field out of range: " ++ show field))
      | otherwise -> do
        fieldBinders <- mapM (\(i, rep) -> freshLocal ("sel" ++ show i) [rep]) (zip [0 :: Int ..] reps)
        scrutBinder <- freshLocal "selScrut" [MstgRep "lifted"]
        -- See Note [Total indexing over guarded lists] in MstgTotal.
        case indexList fieldBinders field of
          Nothing -> return (Left ("toJstgDoc: selector field out of range: " ++ show field))
          Just fieldBinder -> do
            let fieldIdent = mbIdent fieldBinder
                alt = MstgAlt (MDataAlt con) fieldBinders (MVar fieldIdent)
                body = MCase (argToExpr scrut) scrutBinder (MAlgAlt tycon) [alt]
                free = [ident | MVarArg ident <- [scrut]]
            lowered <- lowerExpr env body
            return (fmap (\b -> AstClosure "single-entry" "current" (map toIdent free) [] b Nothing Nothing) lowered)

thunkClosure :: LowerEnv -> String -> MstgExpr -> Fresh (Either String AstRhs)
thunkClosure env update body = do
  lowered <- lowerExpr env body
  -- Closure conversion captures variables only: constructors and
  -- tycons are static tags, not heap values, so a body mentioning
  -- only them (e.g. @MThunk (MCon ...)) closes over nothing.
  let free = map toIdent (filter (not . isStatic) (freeVarsExpr body))
  return (fmap (\b -> AstClosure update "current" free [] b Nothing Nothing) lowered)
  where
    isStatic ident = Map.member ident (leCons env) || Map.member ident (leTyCons env)

lowerAltType :: MstgAltType -> AstAltType
lowerAltType altType = case altType of
  MPolyAlt -> PolyAlt
  MMultiAlt arity -> MultiAlt arity
  MAlgAlt tycon -> AlgAlt (toTyConIdent tycon)
  MPrimAlt rep -> PrimAlt (toRep rep)

lowerAltCon :: MstgAltCon -> AstAltCon
lowerAltCon altCon = case altCon of
  MDefaultAlt -> DefaultAlt
  MDataAlt con -> DataAlt (toConIdent con)
  MLitAlt lit -> LitAlt (toLit lit)

lowerAlt :: LowerEnv -> MstgAlt -> Fresh (Either String AstAlt)
lowerAlt env (MstgAlt con binders rhs) = do
  lowered <- lowerExpr env rhs
  return (fmap (AstAlt (lowerAltCon con) (map toBinder binders)) lowered)

lowerExpr :: LowerEnv -> MstgExpr -> Fresh (Either String AstExpr)
lowerExpr env expr = case expr of
  MApp fun args -> return (Right (AstApp (toIdent fun) (map toArg args)))
  MVar ident -> return (Right (AstApp (toIdent ident) []))
  MLit lit -> return (Right (AstLit (toLit lit)))
  MCon con args -> case conLayout env con of
    Left err -> return (Left err)
    Right _ -> return (Right (AstCon (toConIdent con) (map toArg args) []))
  MOp op args reps tycon ->
    return (Right (AstOp (toOp op) (map toArg args) (map toRep reps) (fmap toTyConIdent tycon)))
  MCase scrut binder altType alts -> do
    loweredScrut <- lowerExpr env scrut
    loweredAlts <- mapM (lowerAlt env) alts
    return (AstCase <$> loweredScrut <*> Right (toBinder binder) <*> Right (lowerAltType altType) <*> sequence loweredAlts)
  MLet rec binds body -> lowerLet env AstLet rec binds body
  MLetNoEscape rec binds body -> lowerLet env AstLetNoEscape rec binds body
  MTick tick body -> fmap (fmap (AstTick tick)) (lowerExpr env body)
  MDirectCall fun args _ -> return (Right (AstApp (toIdent fun) (map toArg args)))
  MPureRecCall fun args _ _ -> return (Right (AstApp (toIdent fun) (map toArg args)))
  MUnboxedReturn con args -> case conLayout env con of
    Left err -> return (Left err)
    Right _ -> return (Right (AstCon (toConIdent con) (map toArg args) []))
  MAllocCon _ con args -> case conLayout env con of
    Left err -> return (Left err)
    Right _ -> return (Right (AstCon (toConIdent con) (map toArg args) []))
  MAllocSelector field con scrut -> case conFields env con of
    Left err -> return (Left err)
    Right (tycon, reps)
      | field < 0 || field >= length reps ->
          return (Left ("toJstgDoc: selector field out of range: " ++ show field))
      | otherwise -> do
        fieldBinders <- mapM (\(i, rep) -> freshLocal ("vsel" ++ show i) [rep]) (zip [0 :: Int ..] reps)
        scrutBinder <- freshLocal "vselScrut" [MstgRep "lifted"]
        -- See Note [Total indexing over guarded lists] in MstgTotal.
        case indexList fieldBinders field of
          Nothing -> return (Left ("toJstgDoc: selector field out of range: " ++ show field))
          Just fieldBinder -> do
            let fieldIdent = mbIdent fieldBinder
                alt = MstgAlt (MDataAlt con) fieldBinders (MVar fieldIdent)
            lowerExpr env (MCase (argToExpr scrut) scrutBinder (MAlgAlt tycon) [alt])
  MSpeculativeEval _ _ fallback -> lowerExpr env fallback
  MRegionVirtualCon con args -> case conLayout env con of
    Left err -> return (Left err)
    Right _ -> return (Right (AstCon (toConIdent con) (map toArg args) []))
  MTmcLoop _ input nil cons elemFn tailFn -> lowerTmc env input nil cons elemFn tailFn
  MManagedSlice owner off len ->
    return
      ( Right
          ( AstOp (PrimOp "managedSlice#") (map toArg [owner, off, len])
              [AstRep "addr"] Nothing
          )
      )
  MSimdCountedLoop _ idx bound body -> lowerSimd env idx bound body
  MMakeHaskellWeak key val fin ->
    return
      ( Right
          ( AstOp (PrimOp "makeHaskellWeak#") (map toArg (key : val : maybe [] (: []) fin))
              [AstRep "lifted"] Nothing
          )
      )
  MChargeBytes n body ->
    if n < 0
      then return (Left "toJstgDoc: negative ChargeBytes")
      else lowerExpr env body

lowerLet :: LowerEnv -> (Bool -> [AstBind] -> AstExpr -> AstExpr) -> Bool -> [MstgBind] -> MstgExpr -> Fresh (Either String AstExpr)
lowerLet env constructor rec binds body = do
  loweredBinds <- mapM (lowerBind env) binds
  loweredBody <- lowerExpr env body
  return (constructor rec <$> sequence loweredBinds <*> loweredBody)

-- | Desugar a destination-passing TMC loop into a pure recursive
-- letrec worker: @go xs = case xs of {nil -> nilBranch; cons y ys ->
-- let e = elemFn y; t = go ys in Con cons [e, t]}@ applied to the input.
lowerTmc :: LowerEnv -> MstgArg -> MstgExpr -> MstgIdent -> MstgIdent -> MstgIdent -> Fresh (Either String AstExpr)
lowerTmc env input nil cons elemFn tailFn = case conFields env cons of
  Left err -> return (Left err)
  Right (tycon, reps)
    | length reps /= 2 ->
        return (Left "toJstgDoc: TMC cons constructor must have two fields")
    | otherwise -> case findNullary env tycon cons of
      Left err -> return (Left err)
      Right nilCon -> case reps of
        [yRep, ysRep] -> do
          goBinder <- freshLocal (freshGlobal env (miName tailFn ++ "$tmc")) [MstgRep "lifted"]
          rest nilCon goBinder yRep ysRep
        _ -> return (Left "toJstgDoc: TMC cons constructor must have two fields")
    where
      rest nilCon goBinder yRep ysRep = do
        let goIdent = mbIdent goBinder
        xsBinder <- freshLocal "tmcXs" [MstgRep "lifted"]
        yBinder <- freshLocal "tmcY" [yRep]
        ysBinder <- freshLocal "tmcYs" [ysRep]
        eBinder <- freshLocal "tmcE" [MstgRep "lifted"]
        tBinder <- freshLocal "tmcT" [MstgRep "lifted"]
        scrutBinder <- freshLocal "tmcScrut" [MstgRep "lifted"]
        let goApp t = MApp goIdent [MVarArg (mbIdent t)]
            consBody =
              MLet False [MstgBind eBinder (MThunk (MApp elemFn [MVarArg (mbIdent yBinder)]))]
                ( MLet False [MstgBind tBinder (MThunk (goApp ysBinder))]
                    (MCon cons [MVarArg (mbIdent eBinder), MVarArg (mbIdent tBinder)])
                )
            workerBody =
              MCase (MVar (mbIdent xsBinder)) scrutBinder (MAlgAlt tycon)
                [ MstgAlt (MDataAlt nilCon) [] nil
                , MstgAlt (MDataAlt cons) [yBinder, ysBinder] consBody
                ]
            workerBind = MstgBind goBinder
              (MClosure "reentrant" "current" [] [xsBinder] workerBody Nothing Nothing)
        lowerExpr env (MLet True [workerBind] (MApp goIdent [input]))

findNullary :: LowerEnv -> MstgIdent -> MstgIdent -> Either String MstgIdent
findNullary env tycon cons =
  case [c | c <- tyconCtors env tycon, c /= cons, isNullary c] of
    [nilCon] -> Right nilCon
    _ -> Left "toJstgDoc: TMC tycon must have exactly one nullary constructor besides cons"
  where
    isNullary c = case Map.lookup c (leCons env) of
      Just (_, Just reps) -> null reps
      _ -> False

-- | Desugar a counted SIMD loop into a recursive stepping worker over
-- @Int#@: @go idx = case idx <# bound of {0 -> idx; _ -> let _ =
-- body in go (idx +# 1)}@ applied to @0#@.
lowerSimd :: LowerEnv -> MstgBinder -> MstgArg -> MstgExpr -> Fresh (Either String AstExpr)
lowerSimd env idx bound loopBody0 = do
  goBinder <- freshLocal (freshGlobal env (miName (mbIdent idx) ++ "$simd")) [MstgRep "int"]
  let goIdent = mbIdent goBinder
  stepBinder <- freshLocal "simdIdx" [MstgRep "int"]
  caseBinder <- freshLocal "simdCase" [MstgRep "int"]
  accBinder <- freshLocal "simdAcc" [MstgRep "lifted"]
  nextBinder <- freshLocal "simdNext" [MstgRep "int"]
  let idxArg = MVarArg (mbIdent stepBinder)
      cmp = MOp (MPrimOp "<#") [idxArg, bound] [MstgRep "int"] Nothing
      next = MOp (MPrimOp "+#") [idxArg, MLitArg (NumberLit "int" "1")] [MstgRep "int"] Nothing
      substBody = substIdx (mbIdent idx) (mbIdent stepBinder) loopBody0
      trueBranch =
        MLet False [MstgBind accBinder (MThunk substBody)]
          (MLet False [MstgBind nextBinder (MThunk next)]
            (MApp goIdent [MVarArg (mbIdent nextBinder)]))
      loopBody =
        MCase cmp caseBinder (MPrimAlt (MstgRep "int"))
          [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MVar (mbIdent stepBinder))
          , MstgAlt MDefaultAlt [] trueBranch
          ]
      workerBind = MstgBind goBinder
        (MClosure "reentrant" "current" [] [stepBinder] loopBody Nothing Nothing)
  lowerExpr env (MLet True [workerBind] (MApp goIdent [MLitArg (NumberLit "int" "0")]))

-- | Capture-avoiding substitution of one identifier for another
-- throughout an expression (stops at shadowing binders).
substIdx :: MstgIdent -> MstgIdent -> MstgExpr -> MstgExpr
substIdx from to = sub
  where
    sub expr = case expr of
      MApp fun args -> MApp (substIdent fun) (map substA args)
      MVar ident -> MVar (substIdent ident)
      MLit _ -> expr
      MCon con args -> MCon con (map substA args)
      MOp op args reps tycon -> MOp op (map substA args) reps tycon
      MCase scrut binder altType alts ->
        MCase (sub scrut) binder altType
          (if mbIdent binder == from then alts else map subAlt alts)
      MLet rec binds body -> subLet MLet rec binds body
      MLetNoEscape rec binds body -> subLet MLetNoEscape rec binds body
      MTick tick body -> MTick tick (sub body)
      MDirectCall fun args reps -> MDirectCall (substIdent fun) (map substA args) reps
      MPureRecCall fun args depth reps -> MPureRecCall (substIdent fun) (map substA args) depth reps
      MUnboxedReturn con args -> MUnboxedReturn con (map substA args)
      MAllocCon mode con args -> MAllocCon mode con (map substA args)
      MAllocSelector field con scrut -> MAllocSelector field con (substA scrut)
      MSpeculativeEval budget fast fallback -> MSpeculativeEval budget (sub fast) (sub fallback)
      MRegionVirtualCon con args -> MRegionVirtualCon con (map substA args)
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole (substA input)
          (if mbIdent hole == from then nil else sub nil)
          cons (substIdent elemFn) (substIdent tailFn)
      MManagedSlice owner off len -> MManagedSlice (substA owner) (substA off) (substA len)
      MSimdCountedLoop width idx bound loopBody ->
        MSimdCountedLoop width idx (substA bound)
          (if mbIdent idx == from then loopBody else sub loopBody)
      MMakeHaskellWeak key val fin -> MMakeHaskellWeak (substA key) (substA val) (fmap substA fin)
      MChargeBytes n loopBody -> MChargeBytes n (sub loopBody)
    substIdent ident = if ident == from then to else ident
    substA (MVarArg ident) = MVarArg (substIdent ident)
    substA lit = lit
    subAlt (MstgAlt con binders rhs)
      | from `Set.member` Set.fromList (map mbIdent binders) = MstgAlt con binders rhs
      | otherwise = MstgAlt con binders (sub rhs)
    subLet constructor rec binds body
      | from `Set.member` Set.fromList [mbIdent binder | MstgBind binder _ <- binds] =
          constructor rec (if rec then binds else map subBindRhs binds) body
      | otherwise = constructor rec (map subBindRhs binds) (sub body)
    subBindRhs (MstgBind binder rhs) = MstgBind binder (subRhs rhs)
    subRhs (MClosure u c free args body tr dd) =
      MClosure u c (map substIdent free) args
        (if from `Set.member` Set.fromList (map mbIdent args) then body else sub body) tr dd
    subRhs (MConRhs ccs con args ticks) = MConRhs ccs con (map substA args) ticks
    subRhs (MThunk body) = MThunk (sub body)
    subRhs (MSingleEntry body) = MSingleEntry (sub body)
    subRhs (MSelector field con scrut) = MSelector field con (substA scrut)
