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
  , renameShadowedLocals
  , toJstgDoc
  , advisoryKeys
  , stgToMstgModule
  , mstgToStgModule
  , ustgToStgModule
  , stgToUstgModule
  , stgToJstgDoc
  , jstgDocToStgModule
  , phaseUstgToJstgDoc
  ) where

import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Ast hiding (DoubleBits, FieldReps, FloatBits, ForeignDynamic, ForeignStatic, UnboxedLayout)
import MstgTotal (indexList)
import qualified Jstg.Ast as JA
import Jstg.Json (JVal (..))
import MstgAst
import qualified PhaseIrs as PI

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
      mm =
        MstgModule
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
  Right (renameShadowedLocals mm)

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

-- Note [Shadowed Local Ordinals (w297-g01)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- JSTG documents carry un-uniqued local names: distinct nested
-- scopes reuse one local identity (@v:ds:0@, @v:eta:0@, @v:wild:0@)
-- for binders of different representations, so a decoded module
-- refuses at the lint boundary with @binder rep drift@ before any
-- backend runs (123 of the 207 boot-archive docs). The live-STG
-- door already solved the same shape in
-- @PureJvmBootLinker.renameShadowedLocals@ (w264-10). This is that
-- alpha-renaming moved to the bridge: 'fromJstgDoc' now emits
-- unique local binders, so every decoded consumer (the phase pipe's
-- @decodeInputBytes@, the MstgCheck lifts, the driver pipeline)
-- observes the same disambiguated module. A local binder is
-- alpha-renamed to a fresh ordinal exactly when its identity is
-- already in scope (shadowing) or its first-seen representation
-- list in the module differs (drift); bound uses are rewritten
-- under the same scope discipline, names and reps are untouched,
-- and top-level identities keep theirs. See Note [Shadowed Local
-- Ordinals (w297-g01)] at 'renameShadowedLocals'.

-- | 'MstgBinder' field accessors by pattern match: the JSTG
-- 'AstBinder' record shares the field names, so the selectors are
-- ambiguous in this module (the bridge has always destructured).
bstIdent :: MstgBinder -> MstgIdent
bstIdent (MstgBinder i _ _) = i

bstReps :: MstgBinder -> [MstgRep]
bstReps (MstgBinder _ rs _) = rs

bstWithIdent :: MstgIdent -> MstgBinder -> MstgBinder
bstWithIdent i (MstgBinder _ rs ex) = MstgBinder i rs ex

-- | Alpha-rename shadowed\/drifted locals to fresh ordinals (see
-- Note [Shadowed Local Ordinals (w297-g01)]). Scope: closure
-- arguments bind the body, case\/alternative binders bind their
-- bodies, recursive let binders bind rhs and body, non-recursive
-- let binders bind only the body, TMC holes bind the nil branch
-- and SIMD indices bind the loop body. Top-level binders keep
-- their identities; every use resolves through the in-scope map.
renameShadowedLocals :: MstgModule -> MstgModule
renameShadowedLocals mm = mm {mstgItems = items'}
  where
    (items', _) = renBItems (freshStart, Map.empty, Map.empty) (mstgItems mm)
    -- Fresh ordinals start above every ordinal a binder in the
    -- module used, so a renamed local can never collide with an
    -- existing one.
    freshStart = succ (foldl max 0 [o | i <- binderIdentsModule mm, Just o <- [miOrdinal i]])

-- | Rename state: next fresh ordinal, in-scope local map, and the
-- first-seen reps per local identity ('MstgLint' drift is
-- module-global, so disjoint scopes must agree too).
type RenBSt = (Integer, Map.Map MstgIdent MstgIdent, Map.Map MstgIdent [MstgRep])

-- | Keep the fresh counter and reps table, restore the outer scope.
renBRestore :: RenBSt -> RenBSt -> RenBSt
renBRestore (_, outerEnv, _) (n', _, reps') = (n', outerEnv, reps')

renBUse :: RenBSt -> MstgIdent -> MstgIdent
renBUse (_, env, _) i = Map.findWithDefault i i env

renBBinder :: RenBSt -> MstgBinder -> (MstgBinder, RenBSt)
renBBinder (n, env, reps) b
  | not (isLocalIdent old) = (b, (n, env, reps))
  | drift || shadowed =
      let fresh = old {miOrdinal = Just n}
       in (bstWithIdent fresh b, (n + 1, Map.insert old fresh env, reps))
  | otherwise =
      ( b
      , ( n
        , Map.insert old old env
        , Map.insert old (bstReps b) reps
        )
      )
  where
    old = bstIdent b
    drift = case Map.lookup old reps of
      Just seen -> seen /= bstReps b
      Nothing -> False
    shadowed = Map.member old env

renBBinders :: RenBSt -> [MstgBinder] -> ([MstgBinder], RenBSt)
renBBinders st [] = ([], st)
renBBinders st (b : rest) =
  let (b', st1) = renBBinder st b
      (rest', st2) = renBBinders st1 rest
   in (b' : rest', st2)

renBList :: RenBSt -> [a] -> (RenBSt -> a -> (a, RenBSt)) -> ([a], RenBSt)
renBList st0 xs f = go st0 [] xs
  where
    go st acc [] = (reverse acc, st)
    go st acc (x : rest) =
      let (y, st') = f st x
       in go st' (y : acc) rest

renBItems :: RenBSt -> [MstgItem] -> ([MstgItem], RenBSt)
renBItems st items = renBList st items renBItem

renBItem :: RenBSt -> MstgItem -> (MstgItem, RenBSt)
renBItem st (MBindGroup rec binds) =
  let (binds', st') = renBList st binds renBTopBind
   in (MBindGroup rec binds', st')
renBItem st item@(MStringItem _ _) = (item, st)

-- | Top-level binders are globals: identity kept, rhs renamed.
renBTopBind :: RenBSt -> MstgBind -> (MstgBind, RenBSt)
renBTopBind st (MstgBind b rhs) =
  let (rhs', st') = renBRhs st rhs
   in (MstgBind b rhs', renBRestore st st')

renBRhs :: RenBSt -> MstgRhs -> (MstgRhs, RenBSt)
renBRhs st (MClosure u c free args body ty dd) =
  let free' = map (renBUse st) free
      (args', st1) = renBBinders st args
      (body', st2) = renBExpr st1 body
   in (MClosure u c free' args' body' ty dd, renBRestore st st2)
renBRhs st (MConRhs c con args dd) =
  let (args', st') = renBList st args renBArg
   in (MConRhs c (renBUse st con) args' dd, renBRestore st st')
renBRhs st (MThunk e) =
  let (e', st') = renBExpr st e in (MThunk e', renBRestore st st')
renBRhs st (MSingleEntry e) =
  let (e', st') = renBExpr st e in (MSingleEntry e', renBRestore st st')
renBRhs st (MSelector n con a) =
  let (a', st') = renBArg st a
   in (MSelector n (renBUse st con) a', renBRestore st st')

renBArg :: RenBSt -> MstgArg -> (MstgArg, RenBSt)
renBArg st (MVarArg i) = (MVarArg (renBUse st i), st)
renBArg st a@(MLitArg _) = (a, st)

renBAlt :: RenBSt -> MstgAlt -> (MstgAlt, RenBSt)
renBAlt st (MstgAlt con bs e) =
  let con' = case con of
        MDefaultAlt -> MDefaultAlt
        MLitAlt l -> MLitAlt l
        MDataAlt c -> MDataAlt (renBUse st c)
      (bs', st1) = renBBinders st bs
      (e', st2) = renBExpr st1 e
   in (MstgAlt con' bs' e', renBRestore st st2)

renBExpr :: RenBSt -> MstgExpr -> (MstgExpr, RenBSt)
renBExpr st (MApp f args) =
  let (args', st') = renBList st args renBArg
   in (MApp (renBUse st f) args', renBRestore st st')
renBExpr st (MVar v) = (MVar (renBUse st v), st)
renBExpr st e@(MLit _) = (e, st)
renBExpr st (MCon c args) =
  let (args', st') = renBList st args renBArg
   in (MCon (renBUse st c) args', renBRestore st st')
renBExpr st (MOp op args reps ret) =
  let (args', st') = renBList st args renBArg
   in (MOp op args' reps (fmap (renBUse st) ret), renBRestore st st')
renBExpr st (MCase s b ty alts) =
  let (s', st1) = renBExpr st s
      (b', st2) = renBBinder st1 b
      (alts', st3) = renBList st2 alts renBAlt
   in (MCase s' b' ty alts', renBRestore st st3)
renBExpr st (MLet rec binds body) = renBLet st rec binds body MLet
renBExpr st (MLetNoEscape rec binds body) = renBLet st rec binds body MLetNoEscape
renBExpr st (MTick s e) =
  let (e', st') = renBExpr st e in (MTick s e', renBRestore st st')
renBExpr st (MDirectCall f args reps) =
  let (args', st') = renBList st args renBArg
   in (MDirectCall (renBUse st f) args' reps, renBRestore st st')
renBExpr st (MPureRecCall f args n reps) =
  let (args', st') = renBList st args renBArg
   in (MPureRecCall (renBUse st f) args' n reps, renBRestore st st')
renBExpr st (MUnboxedReturn f args) =
  let (args', st') = renBList st args renBArg
   in (MUnboxedReturn (renBUse st f) args', renBRestore st st')
renBExpr st (MAllocCon pm c args) =
  let (args', st') = renBList st args renBArg
   in (MAllocCon pm (renBUse st c) args', renBRestore st st')
renBExpr st (MAllocSelector n c a) =
  let (a', st') = renBArg st a
   in (MAllocSelector n (renBUse st c) a', renBRestore st st')
renBExpr st (MSpeculativeEval n f b) =
  let (f', st1) = renBExpr st f
      (b', st2) = renBExpr st1 b
   in (MSpeculativeEval n f' b', renBRestore st st2)
renBExpr st (MRegionVirtualCon c args) =
  let (args', st') = renBList st args renBArg
   in (MRegionVirtualCon (renBUse st c) args', renBRestore st st')
renBExpr st (MTmcLoop hole input nil consCon elemFn tailFn) =
  let (input', st1) = renBArg st input
      (hole', st2) = renBBinder st1 hole
      (nil', st3) = renBExpr st2 nil
   in ( MTmcLoop hole' input' nil'
          (renBUse st2 consCon) (renBUse st2 elemFn) (renBUse st2 tailFn)
      , renBRestore st st3 )
renBExpr st (MManagedSlice a b c) =
  let (a', st1) = renBArg st a
      (b', st2) = renBArg st1 b
      (c', st3) = renBArg st2 c
   in (MManagedSlice a' b' c', renBRestore st st3)
renBExpr st (MSimdCountedLoop n idx bound body) =
  let (bound', st1) = renBArg st bound
      (idx', st2) = renBBinder st1 idx
      (body', st3) = renBExpr st2 body
   in (MSimdCountedLoop n idx' bound' body', renBRestore st st3)
renBExpr st (MMakeHaskellWeak k v fin) =
  let (k', st1) = renBArg st k
      (v', st2) = renBArg st1 v
      (fin', st3) = traverseArg st2 fin
   in (MMakeHaskellWeak k' v' fin', renBRestore st st3)
  where
    traverseArg s Nothing = (Nothing, s)
    traverseArg s (Just a) = let (a', s') = renBArg s a in (Just a', s')
renBExpr st (MChargeBytes n e) =
  let (e', st') = renBExpr st e in (MChargeBytes n e', renBRestore st st')

-- | Let renaming: recursive binders scope over rhs and body;
-- non-recursive binders scope over the body only.
renBLet :: RenBSt -> Bool -> [MstgBind] -> MstgExpr
       -> (Bool -> [MstgBind] -> MstgExpr -> MstgExpr)
       -> (MstgExpr, RenBSt)
renBLet st rec binds body mk =
  let (bs', stB) = renBBinders st [b | MstgBind b _ <- binds]
      rhsSt0 = if rec then stB else st
      (rhs', stR) = renBList rhsSt0 [r | MstgBind _ r <- binds] renBRhs
      binds' = zipWith MstgBind bs' rhs'
      -- The first-seen reps table (and fresh supply) must thread
      -- through the right-hand sides into the body and beyond:
      -- discarding the rhs state lets a later disjoint binder
      -- with the same identity but different reps slip past the
      -- drift check unrenamed (w297-g01).
      (nR, _, repsR) = stR
      (_, envB, repsB) = stB
      -- Non-recursive right-hand sides start from the outer
      -- state, so their reps table lacks the let binders' own
      -- first-seen entries; the binders win on shared keys.
      (body', stEnd) = renBExpr (nR, envB, Map.union repsB repsR) body
   in (mk rec binds' body', renBRestore st stEnd)

-- | Every binder identity declared in the module (top-level,
-- closure parameters, case binders, alternative binders, let
-- binders, TMC holes and SIMD indices); the fresh-ordinal supply
-- starts above all of these.
binderIdentsModule :: MstgModule -> [MstgIdent]
binderIdentsModule mm = concatMap itemIdents (mstgItems mm)
  where
    itemIdents (MBindGroup _ binds) = concatMap bindIdents binds
    itemIdents (MStringItem binder _) = [bstIdent binder]
    bindIdents (MstgBind binder rhs) = bstIdent binder : rhsIdents rhs
    rhsIdents rhs = case rhs of
      MClosure _ _ _ args body _ _ -> map bstIdent args ++ exprIdents body
      MThunk body -> exprIdents body
      MSingleEntry body -> exprIdents body
      MConRhs _ _ _ _ -> []
      MSelector _ _ _ -> []
    exprIdents expr = case expr of
      MApp _ _ -> []
      MVar _ -> []
      MLit _ -> []
      MCon _ _ -> []
      MOp _ _ _ _ -> []
      MCase _ binder _ alts ->
        bstIdent binder : concatMap altIdents alts
      MLet _ binds body -> concatMap bindIdents binds ++ exprIdents body
      MLetNoEscape _ binds body -> concatMap bindIdents binds ++ exprIdents body
      MTick _ body -> exprIdents body
      MDirectCall _ _ _ -> []
      MPureRecCall _ _ _ _ -> []
      MUnboxedReturn _ _ -> []
      MAllocCon _ _ _ -> []
      MAllocSelector _ _ _ -> []
      MSpeculativeEval _ fast fallback -> exprIdents fast ++ exprIdents fallback
      MRegionVirtualCon _ _ -> []
      MTmcLoop hole _ nil _ _ _ -> bstIdent hole : exprIdents nil
      MManagedSlice _ _ _ -> []
      MSimdCountedLoop _ idx _ body -> bstIdent idx : exprIdents body
      MMakeHaskellWeak _ _ _ -> []
      MChargeBytes _ body -> exprIdents body
    altIdents (MstgAlt _ binders rhs) =
      map bstIdent binders ++ exprIdents rhs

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

-- ------------------------------------------------------------ PhaseIrs bridge
--
-- Note [PhaseIrs <-> MSTG erasures]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @PhaseIrs.Stg@ is the resumable pre-'unarise' form; 'MstgModule' is
-- the managed form every backend consumes. This section composes
-- them so a frozen STG/USTG module can re-enter the driver pipeline
-- (and the legacy JSTG backends, via 'toJstgDoc') without a detour
-- through 'PhasePipeline' (which would drag the CIL emitter into
-- every bridge consumer). The erasures are explicit and fail-closed
-- in the reverse direction:
--
-- * Types and 'PI.IdInfo' have no MSTG counterpart (binders carry
--   reps only, as in JSTG); the reverse direction rebuilds a type
--   skeleton from the first rep spelling and 'PI.stdIdInfo'.
-- * Closure @ccs@\/type-reps\/dead-end and 'PI.ClosureInfo' payload
--   reps are dropped one way and reconstructed the other (update
--   spelling preserved; thunk captures recomputed from free vars).
-- * Zero-argument @SApp@ becomes the canonical 'MVar' enter, and a
--   bare 'MVar' returns as 'PI.SVar' (never a zero-arg call).
-- * Managed MSTG nodes with no STG form ('MTmcLoop', SIMD loops,
--   slices, real continuations, ...) refuse with 'Left' naming the
--   node, as do unknown rep\/update spellings and unbound locals.

-- | Canonical MSTG spelling of a 'PI.PrimRep'.
primRepSpelling :: PI.PrimRep -> String
primRepSpelling rep = case rep of
  PI.LiftedRep -> "lifted"
  PI.UnliftedRep -> "unlifted"
  PI.IntRep -> "int"
  PI.Int64Rep -> "int64"
  PI.Word64Rep -> "word64"
  PI.WordRep -> "word"
  PI.DoubleRep -> "double"
  PI.FloatRep -> "float"
  PI.AddrRep -> "addr"
  PI.VoidRep -> "void"
  PI.TupleRep reps -> "tuple(" ++ intercalate "," (map primRepSpelling reps) ++ ")"

-- | Parse one MSTG rep spelling. Unknown spellings refuse: guessing
-- a rep would silently miscompile the resumed module.
spellingToPrimRep :: String -> Either String PI.PrimRep
spellingToPrimRep spelling = case spelling of
  "lifted" -> Right PI.LiftedRep
  "unlifted" -> Right PI.UnliftedRep
  "int" -> Right PI.IntRep
  "int64" -> Right PI.Int64Rep
  "word64" -> Right PI.Word64Rep
  "word" -> Right PI.WordRep
  "double" -> Right PI.DoubleRep
  "float" -> Right PI.FloatRep
  "addr" -> Right PI.AddrRep
  "void" -> Right PI.VoidRep
  _ -> case stripTuple spelling of
    Nothing -> Left ("mstgToStgModule: unknown rep spelling: " ++ spelling)
    Just inner -> PI.TupleRep <$> mapM spellingToPrimRep (splitCommaTop inner)
  where
    stripTuple text
      | "tuple(" `isPrefixOfText` text && ")" `isSuffixOfText` text =
          Just (drop 6 (take (length text - 1) text))
      | otherwise = Nothing
    isPrefixOfText prefix text = take (length prefix) text == prefix
    isSuffixOfText suffix text = drop (length text - length suffix) text == suffix

splitCommaTop :: String -> [String]
splitCommaTop [] = []
splitCommaTop text =
  let (field, rest) = breakAtTop 0 text
  in field : case rest of
    [] -> []
    (_ : more) -> splitCommaTop more
  where
    breakAtTop :: Int -> String -> (String, String)
    breakAtTop _ [] = ([], [])
    breakAtTop depth (c : cs)
      | c == '(' = let (field, rest) = breakAtTop (depth + 1) cs in (c : field, rest)
      | c == ')' = let (field, rest) = breakAtTop (depth - 1) cs in (c : field, rest)
      | c == ',' && depth == 0 = ([], ',' : cs)
      | otherwise = let (field, rest) = breakAtTop depth cs in (c : field, rest)

-- | Canonical MSTG spelling of a 'PI.UpdateFlag'.
updateSpelling :: PI.UpdateFlag -> String
updateSpelling flag = case flag of
  PI.ReEntrant -> "reentrant"
  PI.Updatable -> "updatable"
  PI.SingleEntry -> "single-entry"

-- | Parse an MSTG closure update spelling, fail-closed.
spellingToUpdate :: String -> Either String PI.UpdateFlag
spellingToUpdate spelling = case spelling of
  "reentrant" -> Right PI.ReEntrant
  "updatable" -> Right PI.Updatable
  "single-entry" -> Right PI.SingleEntry
  _ -> Left ("mstgToStgModule: unknown update flag: " ++ spelling)

-- | STG identity to MSTG identity inside module @modName@.
stgIdentOfModule :: String -> String -> PI.Unique -> MstgIdent
stgIdentOfModule modName name unique =
  MstgIdent Nothing (Just modName) (PI.uniqNs unique) name Nothing
    (Just (toInteger (PI.uniqId unique)))

-- | Inverse identity skeleton: namespace and ordinal survive;
-- unit\/module\/parent are rebuilt by the caller where known.
uniqueOfMstgIdent :: MstgIdent -> PI.Unique
uniqueOfMstgIdent ident =
  PI.Unique (miNamespace ident) (fromMaybe 0 (fmap intOfInteger (miOrdinal ident)))
  where
    intOfInteger :: Integer -> Int
    intOfInteger ord = if ord > 0 then fromIntegral ord else 0

-- | Type skeleton for a rebuilt STG binder: MSTG binders carry reps,
-- not types, so the first rep spelling is the honest residue.
typeSkeletonOfReps :: [PI.PrimRep] -> PI.CoreType
typeSkeletonOfReps reps = case reps of
  [] -> PI.LitTy "lifted"
  (rep : _) -> PI.LitTy (primRepSpelling rep)

stgLitToMstg :: PI.Literal -> MstgLit
stgLitToMstg lit = case lit of
  PI.MachInt n rep -> NumberLit (primRepSpelling rep) (show n)
  PI.MachWord n rep -> NumberLit (primRepSpelling rep) (show n)
  PI.MachDouble d -> NumberLit "double" (show d)
  PI.MachFloat f -> NumberLit "float" (show f)
  PI.MachChar c -> CharLit [c]
  PI.MachStr text -> StringLit text
  PI.NullAddr -> NullAddrLit

readTotal :: Read a => String -> String -> Either String a
readTotal what text = case reads text of
  [(value, "")] -> Right value
  _ -> Left ("mstgToStgModule: bad " ++ what ++ " literal: " ++ text)

mstgLitToStg :: MstgLit -> Either String PI.Literal
mstgLitToStg lit = case lit of
  NumberLit "double" text -> PI.MachDouble <$> readTotal "double" text
  NumberLit "float" text -> PI.MachFloat <$> readTotal "float" text
  NumberLit typ text -> do
    rep <- spellingToPrimRep typ
    n <- readTotal "integer" text
    case rep of
      PI.IntRep -> Right (PI.MachInt n rep)
      PI.Int64Rep -> Right (PI.MachInt n rep)
      PI.WordRep -> Right (PI.MachWord n rep)
      PI.Word64Rep -> Right (PI.MachWord n rep)
      _ -> Left ("mstgToStgModule: integer literal with non-integer rep: " ++ typ)
  CharLit [c] -> Right (PI.MachChar c)
  CharLit _ -> Left "mstgToStgModule: char literal must hold exactly one character"
  StringLit text -> Right (PI.MachStr text)
  NullAddrLit -> Right PI.NullAddr
  FloatBits _ -> Left "mstgToStgModule: FloatBits literal has no STG form (want NumberLit float)"
  DoubleBits _ -> Left "mstgToStgModule: DoubleBits literal has no STG form (want NumberLit double)"
  RubbishLit _ -> Left "mstgToStgModule: RubbishLit literal has no STG form"
  LabelLit _ _ -> Left "mstgToStgModule: LabelLit literal has no STG form"

-- STG -> MSTG (total on the STG fragment; see Note above).

stgIdToMstgIdent :: String -> PI.StgId -> MstgIdent
stgIdToMstgIdent modName sid =
  stgIdentOfModule modName (PI.sidName sid) (PI.sidUnique sid)

stgBinderToMstg :: String -> PI.StgId -> MstgBinder
stgBinderToMstg modName sid =
  MstgBinder (stgIdToMstgIdent modName sid)
    (map (MstgRep . primRepSpelling) (PI.sidReps sid)) Nothing

stgConToMstgIdent :: String -> PI.DataCon -> MstgIdent
stgConToMstgIdent modName dc =
  stgIdentOfModule modName (PI.dcName dc) (PI.dcUnique dc)

stgTyConToMstgIdent :: String -> PI.TyCon -> MstgIdent
stgTyConToMstgIdent modName tc =
  stgIdentOfModule modName (PI.tcName tc) (PI.tcUnique tc)

stgArgToMstg :: String -> PI.StgArg -> MstgArg
stgArgToMstg modName arg = case arg of
  PI.StgVarArg sid -> MVarArg (stgIdToMstgIdent modName sid)
  PI.StgLitArg lit -> MLitArg (stgLitToMstg lit)

-- | Case discriminant for lowering: a uniform data-constructor case
-- over a known tycon keeps its 'MAlgAlt'; anything else is poly.
stgAltTypeOf :: String -> [PI.TyCon] -> [PI.StgAlt] -> MstgAltType
stgAltTypeOf modName tycons alts = case alts of
  (PI.StgAlt (PI.DataAltCon firstDc) _ _ : rest)
    | all sameTycon rest && found ->
        MAlgAlt (stgIdentOfModule modName tyconName (PI.tcUnique tyconFound))
    | otherwise -> MPolyAlt
    where
      tyconName = PI.dcTyCon firstDc
      sameTycon (PI.StgAlt (PI.DataAltCon dc) _ _) = PI.dcTyCon dc == tyconName
      sameTycon (PI.StgAlt _ _ _) = False
      foundTycons = [tc | tc <- tycons, PI.tcName tc == tyconName]
      found = case foundTycons of
        (_ : _) -> True
        [] -> False
      tyconFound = case foundTycons of
        (tc : _) -> tc
        [] -> PI.TyCon tyconName (PI.Unique "tc" 0) 0 [] PI.AlgTyCon
  _ -> MPolyAlt

stgAltToMstg :: String -> PI.StgAlt -> MstgAlt
stgAltToMstg modName (PI.StgAlt con binders rhs) =
  MstgAlt (altConOf con) (map (stgBinderToMstg modName) binders)
    (stgExprToMstg modName [] rhs)
  where
    altConOf altCon = case altCon of
      PI.DataAltCon dc -> MDataAlt (stgConToMstgIdent modName dc)
      PI.LitAltCon lit -> MLitAlt (stgLitToMstg lit)
      PI.DefaultAltCon -> MDefaultAlt

stgExprToMstg :: String -> [PI.TyCon] -> PI.StgExpr -> MstgExpr
stgExprToMstg modName tycons expr = case expr of
  PI.SVar sid -> MVar (stgIdToMstgIdent modName sid)
  PI.SLit lit -> MLit (stgLitToMstg lit)
  PI.SApp fun [] -> MVar (stgIdToMstgIdent modName fun)
  PI.SApp fun args ->
    MApp (stgIdToMstgIdent modName fun) (map (stgArgToMstg modName) args)
  PI.SCon dc args ->
    MCon (stgConToMstgIdent modName dc) (map (stgArgToMstg modName) args)
  PI.SOp name args ->
    MOp (MPrimOp name) (map (stgArgToMstg modName) args) [] Nothing
  PI.SLet bind body -> case bind of
    PI.StgNonRec binder rhs ->
      MLet False [stgPairToMstg modName tycons binder rhs]
        (stgExprToMstg modName tycons body)
    PI.StgRec pairs ->
      MLet True (map (uncurry (stgPairToMstg modName tycons)) pairs)
        (stgExprToMstg modName tycons body)
  PI.SCase scrut binder alts ->
    MCase (stgExprToMstg modName tycons scrut)
      (stgBinderToMstg modName binder)
      (stgAltTypeOf modName tycons alts)
      (map (stgAltToMstg modName) alts)
  PI.STick tick body -> MTick tick (stgExprToMstg modName tycons body)

stgRhsToMstg :: String -> [PI.TyCon] -> PI.StgRhs -> MstgRhs
stgRhsToMstg modName tycons rhs = case rhs of
  PI.StgCon dc args ->
    MConRhs "current" (stgConToMstgIdent modName dc)
      (map (stgArgToMstg modName) args) Nothing
  PI.StgThunk _ci body -> MThunk (stgExprToMstg modName tycons body)
  PI.StgFun ci args body ->
    MClosure (updateSpelling (PI.ciUpdate ci)) "current"
      (map (stgIdToMstgIdent modName) (PI.ciCaptures ci))
      (map (stgBinderToMstg modName) args)
      (stgExprToMstg modName tycons body) Nothing Nothing

stgPairToMstg :: String -> [PI.TyCon] -> PI.StgId -> PI.StgRhs -> MstgBind
stgPairToMstg modName tycons binder rhs =
  MstgBind (stgBinderToMstg modName binder) (stgRhsToMstg modName tycons rhs)

-- | One STG bind as MSTG binds: a recursive group contributes one
-- bind per pair (an empty group contributes none, never a stub).

-- | Flattened @rec@ flag of a top-level bind list for the single
-- 'MBindGroup' a lowered STG module becomes.
stgBindsRec :: [PI.StgBind] -> Bool
stgBindsRec binds = case binds of
  (PI.StgRec _ : _) -> True
  (_ : rest) -> stgBindsRec rest
  [] -> False

stgBindsFlatten :: String -> [PI.TyCon] -> [PI.StgBind] -> [MstgBind]
stgBindsFlatten modName tycons binds = concatMap flatten binds
  where
    flatten bind = case bind of
      PI.StgNonRec binder rhs -> [stgPairToMstg modName tycons binder rhs]
      PI.StgRec pairs -> map (uncurry (stgPairToMstg modName tycons)) pairs

stgTyConsToMstg :: String -> [PI.TyCon] -> ([MstgTyCon], [MstgDataCon])
stgTyConsToMstg modName tycons =
  ( map tyconOf tycons
  , concatMap dataConsOf tycons
  )
  where
    tyconOf tc =
      MstgTyCon (stgTyConToMstgIdent modName tc)
        [(stgConToMstgIdent modName dc, toInteger (PI.dcTag dc)) | dc <- PI.tcCons tc]
    dataConsOf tc = map (dataConOf tc) (PI.tcCons tc)
    dataConOf tc dc =
      MstgDataCon (stgConToMstgIdent modName dc)
        (stgTyConToMstgIdent modName tc)
        (toInteger (PI.dcTag dc))
        (toInteger (length (PI.dcArgReps dc)))
        (FieldReps (map (MstgRep . primRepSpelling) (PI.dcArgReps dc)))

-- | Lower a resumable STG module to the managed 'MstgModule' every
-- backend (and 'toJstgDoc') consumes. Total: every STG shape has a
-- base-subset MSTG form; see Note [PhaseIrs <-> MSTG erasures] for
-- the documented type\/info\/closure-metadata erasures.
stgToMstgModule :: PI.StgModule -> MstgModule
stgToMstgModule sm =
  let modName = PI.smodName sm
      tycons = PI.smodTyCons sm
      (mstgTycons, mstgCons) = stgTyConsToMstg modName tycons
  in MstgModule
    { mstgUnit = ""
    , mstgName = modName
    , mstgTarget = ""
    , mstgJstgVersion = "2.2"
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = mstgCons
    , mstgTyCons = mstgTycons
    , mstgExternals = []
    , mstgItems =
        [MBindGroup (stgBindsRec (PI.smodBinds sm))
          (stgBindsFlatten modName tycons (PI.smodBinds sm))]
    }

-- MSTG -> STG (fail-closed; see Note above).

-- | All binders occurring anywhere in a managed module, for the
-- identity-to-binder environment the reverse lowering resolves
-- through. Total over every 'MstgExpr' constructor.
collectMstgBinders :: MstgModule -> [MstgBinder]
collectMstgBinders mm = concatMap itemBinders (mstgItems mm)
  where
    itemBinders item = case item of
      MBindGroup _ binds -> concatMap bindBinders binds
      MStringItem binder _ -> [binder]
    bindBinders (MstgBind binder rhs) = binder : rhsBinders rhs
    rhsBinders rhs = case rhs of
      MClosure _ _ _ args body _ _ -> args ++ exprBinders body
      MConRhs _ _ _ _ -> []
      MThunk body -> exprBinders body
      MSingleEntry body -> exprBinders body
      MSelector _ _ _ -> []
    exprBinders expr = case expr of
      MCase scrut binder _ alts ->
        binder : exprBinders scrut ++ concatMap altBinders alts
      MLet _ binds body -> concatMap bindBinders binds ++ exprBinders body
      MLetNoEscape _ binds body ->
        concatMap bindBinders binds ++ exprBinders body
      MTick _ body -> exprBinders body
      MSpeculativeEval _ fast fallback ->
        exprBinders fast ++ exprBinders fallback
      MTmcLoop hole _ nil _ _ _ -> hole : exprBinders nil
      MSimdCountedLoop _ idx _ body -> idx : exprBinders body
      MChargeBytes _ body -> exprBinders body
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

-- | Environment for the reverse lowering: binder identity, plus the
-- constructor table (for 'PI.DataCon' reconstruction).
data StgLowerEnv = StgLowerEnv
  { sleBinders :: Map.Map MstgIdent MstgBinder
  , sleCons :: Map.Map MstgIdent MstgDataCon
  , sleTyCons :: Map.Map MstgIdent MstgTyCon
  , sleStatics :: Set.Set MstgIdent
  }

mkStgLowerEnv :: MstgModule -> StgLowerEnv
mkStgLowerEnv mm =
  let cons = Map.fromList [(con, dc) | dc@(MstgDataCon con _ _ _ _) <- mstgDataCons mm]
      tycons = Map.fromList [(tc, t) | t@(MstgTyCon tc _) <- mstgTyCons mm]
  in StgLowerEnv
    { sleBinders = Map.fromList [(mbIdent b, b) | b <- collectMstgBinders mm]
    , sleCons = cons
    , sleTyCons = tycons
    , sleStatics = Set.fromList (Map.keys cons ++ Map.keys tycons)
    }

mstgBinderToStgId :: MstgBinder -> Either String PI.StgId
mstgBinderToStgId (MstgBinder ident reps _) = do
  parsed <- mapM (spellingToPrimRep . repText) reps
  Right (PI.StgId (miName ident) (uniqueOfMstgIdent ident)
    (typeSkeletonOfReps parsed) parsed PI.stdIdInfo)
  where
    repText (MstgRep spelling) = spelling

-- | Resolve an MSTG identity to a rebuilt STG binder. Bound locals
-- and top-level binders resolve through the collected environment;
-- qualified externals get the documented lifted skeleton; an
-- unbound local refuses instead of being invented.
stgIdOfMstgIdent :: StgLowerEnv -> MstgIdent -> Either String PI.StgId
stgIdOfMstgIdent env ident = case Map.lookup ident (sleBinders env) of
  Just binder -> mstgBinderToStgId binder
  Nothing -> case miModule ident of
    Just _ -> Right (PI.StgId (miName ident) (uniqueOfMstgIdent ident)
      (PI.LitTy "lifted") [PI.LiftedRep] PI.stdIdInfo)
    Nothing -> Left ("mstgToStgModule: unbound local identifier: " ++ miName ident)

-- | Rebuild a 'PI.DataCon' from the constructor table: name, unique,
-- tag and field reps survive; argument types are the rep-spelling
-- skeleton (MSTG stores reps, not types).
stgDataConOfMstgIdent :: StgLowerEnv -> MstgIdent -> Either String PI.DataCon
stgDataConOfMstgIdent env ident = case Map.lookup ident (sleCons env) of
  Nothing -> Left ("mstgToStgModule: constructor not in table: " ++ miName ident)
  Just (MstgDataCon _ tyconIdent tag _ layout) -> do
    argReps <- case layout of
      FieldReps reps -> mapM (spellingToPrimRep . repText) reps
      UnboxedLayout kind ->
        Left ("mstgToStgModule: unboxed-layout constructor has no STG form: " ++ kind)
    Right (PI.DataCon (miName ident) (uniqueOfMstgIdent ident) (fromIntegerTag tag)
      (map (PI.LitTy . primRepSpelling) argReps) argReps (miName tyconIdent))
  where
    repText (MstgRep spelling) = spelling
    fromIntegerTag :: Integer -> Int
    fromIntegerTag n = if n > 0 then fromIntegral n else 0

mstgArgToStg :: StgLowerEnv -> MstgArg -> Either String PI.StgArg
mstgArgToStg env arg = case arg of
  MVarArg ident -> PI.StgVarArg <$> stgIdOfMstgIdent env ident
  MLitArg lit -> PI.StgLitArg <$> mstgLitToStg lit

mstgAltConToStg :: StgLowerEnv -> MstgAltCon -> Either String PI.AltCon
mstgAltConToStg env altCon = case altCon of
  MDefaultAlt -> Right PI.DefaultAltCon
  MDataAlt ident -> PI.DataAltCon <$> stgDataConOfMstgIdent env ident
  MLitAlt lit -> PI.LitAltCon <$> mstgLitToStg lit

mstgAltToStg :: StgLowerEnv -> MstgAlt -> Either String PI.StgAlt
mstgAltToStg env (MstgAlt con binders rhs) =
  PI.StgAlt <$> mstgAltConToStg env con
    <*> mapM mstgBinderToStgId binders
    <*> mstgExprToStg env rhs

-- | Managed nodes with no STG form refuse by name (never dropped).
managedNodeRefusal :: String -> Either String a
managedNodeRefusal node =
  Left ("mstgToStgModule: managed node has no STG form: " ++ node)

mstgExprToStg :: StgLowerEnv -> MstgExpr -> Either String PI.StgExpr
mstgExprToStg env expr = case expr of
  MApp fun args ->
    PI.SApp <$> stgIdOfMstgIdent env fun <*> mapM (mstgArgToStg env) args
  MVar ident -> PI.SVar <$> stgIdOfMstgIdent env ident
  MLit lit -> PI.SLit <$> mstgLitToStg lit
  MCon con args ->
    PI.SCon <$> stgDataConOfMstgIdent env con <*> mapM (mstgArgToStg env) args
  MOp (MPrimOp name) args _ _ ->
    PI.SOp name <$> mapM (mstgArgToStg env) args
  MOp _ _ _ _ ->
    Left "mstgToStgModule: non-primop MOp has no STG form (want MPrimOp)"
  MCase scrut binder _ alts ->
    PI.SCase <$> mstgExprToStg env scrut
      <*> mstgBinderToStgId binder
      <*> mapM (mstgAltToStg env) alts
  MLet rec binds body -> mstgLetToStg env rec binds body
  MLetNoEscape rec binds body -> mstgLetToStg env rec binds body
  MTick tick body -> PI.STick tick <$> mstgExprToStg env body
  MDirectCall _ _ _ -> managedNodeRefusal "MDirectCall"
  MPureRecCall _ _ _ _ -> managedNodeRefusal "MPureRecCall"
  MUnboxedReturn _ _ -> managedNodeRefusal "MUnboxedReturn"
  MAllocCon _ _ _ -> managedNodeRefusal "MAllocCon"
  MAllocSelector _ _ _ -> managedNodeRefusal "MAllocSelector"
  MSpeculativeEval _ _ _ -> managedNodeRefusal "MSpeculativeEval"
  MRegionVirtualCon _ _ -> managedNodeRefusal "MRegionVirtualCon"
  MTmcLoop _ _ _ _ _ _ -> managedNodeRefusal "MTmcLoop"
  MManagedSlice _ _ _ -> managedNodeRefusal "MManagedSlice"
  MSimdCountedLoop _ _ _ _ -> managedNodeRefusal "MSimdCountedLoop"
  MMakeHaskellWeak _ _ _ -> managedNodeRefusal "MMakeHaskellWeak"
  MChargeBytes _ _ -> managedNodeRefusal "MChargeBytes"

pairOfBind :: StgLowerEnv -> MstgBind -> Either String (PI.StgId, PI.StgRhs)
pairOfBind env (MstgBind binder rhs) = do
  sid <- mstgBinderToStgId binder
  srhs <- mstgRhsToStg env rhs
  Right (sid, srhs)

-- | Bind group to STG binds: recursive groups stay one 'PI.StgRec';
-- non-recursive binds stay separate 'PI.StgNonRec' binds in order.
mstgBindsToStgList :: StgLowerEnv -> Bool -> [MstgBind] -> Either String [PI.StgBind]
mstgBindsToStgList env rec binds
  | rec = (: []) <$> (PI.StgRec <$> mapM (pairOfBind env) binds)
  | otherwise = mapM nonRecOf binds
  where
    nonRecOf bind = do
      (sid, srhs) <- pairOfBind env bind
      Right (PI.StgNonRec sid srhs)

-- | Let lowering: recursive lets stay one group; parallel
-- non-recursive binds nest as successive single 'PI.SLet's.
mstgLetToStg :: StgLowerEnv -> Bool -> [MstgBind] -> MstgExpr -> Either String PI.StgExpr
mstgLetToStg env rec binds body
  | rec = do
      pairs <- mapM (pairOfBind env) binds
      PI.SLet (PI.StgRec pairs) <$> mstgExprToStg env body
  | otherwise = go binds
  where
    go [] = mstgExprToStg env body
    go (bind : rest) = do
      (sid, srhs) <- pairOfBind env bind
      PI.SLet (PI.StgNonRec sid srhs) <$> go rest

-- | Captures for a rebuilt thunk: free variables of the body that
-- resolve in the environment, statics (constructors\/tycons) excluded.
thunkCaptures :: StgLowerEnv -> PI.UpdateFlag -> MstgExpr -> Either String PI.ClosureInfo
thunkCaptures env update body = do
  let free = [ident | ident <- freeVarsExpr body, not (Set.member ident (sleStatics env))]
  captures <- mapM (stgIdOfMstgIdent env) free
  Right (PI.ClosureInfo update captures (map firstRep captures))
  where
    firstRep sid = case PI.sidReps sid of
      (rep : _) -> rep
      [] -> PI.LiftedRep

mstgRhsToStg :: StgLowerEnv -> MstgRhs -> Either String PI.StgRhs
mstgRhsToStg env rhs = case rhs of
  MClosure update _ free args body _ _ -> do
    flag <- spellingToUpdate update
    captures <- mapM (stgIdOfMstgIdent env) free
    if null args
      then PI.StgThunk (PI.ClosureInfo flag captures (map firstRep captures))
             <$> mstgExprToStg env body
      else do
        argIds <- mapM mstgBinderToStgId args
        PI.StgFun (PI.ClosureInfo flag captures (map firstRep argIds)) argIds
          <$> mstgExprToStg env body
  MConRhs _ con args _ -> do
    dc <- stgDataConOfMstgIdent env con
    PI.StgCon dc <$> mapM (mstgArgToStg env) args
  MThunk body -> do
    ci <- thunkCaptures env PI.Updatable body
    PI.StgThunk ci <$> mstgExprToStg env body
  MSingleEntry body -> do
    ci <- thunkCaptures env PI.SingleEntry body
    PI.StgThunk ci <$> mstgExprToStg env body
  MSelector _ _ _ -> managedNodeRefusal "MSelector"
  where
    firstRep sid = case PI.sidReps sid of
      (rep : _) -> rep
      [] -> PI.LiftedRep

mstgTyConsToStg :: StgLowerEnv -> [MstgTyCon] -> Either String [PI.TyCon]
mstgTyConsToStg env tycons = mapM tyconOf tycons
  where
    tyconOf (MstgTyCon ident ctors) = do
      cons <- mapM (stgDataConOfMstgIdent env . fst) ctors
      Right (PI.TyCon (miName ident) (uniqueOfMstgIdent ident) 0 cons PI.AlgTyCon)

mstgItemsToStgBinds :: StgLowerEnv -> [MstgItem] -> Either String [PI.StgBind]
mstgItemsToStgBinds env items = concatMapM itemBinds items
  where
    concatMapM _ [] = Right []
    concatMapM f (x : xs) = do
      first <- f x
      rest <- concatMapM f xs
      Right (first ++ rest)
    itemBinds item = case item of
      MBindGroup rec binds -> mstgBindsToStgList env rec binds
      MStringItem _ _ ->
        Left "mstgToStgModule: string item has no STG bind form"

-- | Raise a managed module back to resumable STG. Refuses (never
-- guesses) on managed nodes, unknown rep\/update spellings,
-- unbound locals, missing constructors and string items.
mstgToStgModule :: MstgModule -> Either String PI.StgModule
mstgToStgModule mm = do
  let env = mkStgLowerEnv mm
  tycons <- mstgTyConsToStg env (mstgTyCons mm)
  binds <- mstgItemsToStgBinds env (mstgItems mm)
  Right (PI.StgModule (mstgName mm) tycons binds)

-- USTG <-> STG: 'unarise' post-condition (exactly one non-tuple rep
-- per binder) checked fail-closed in the STG-to-USTG direction.

ustgIdToStgId :: PI.UstgId -> PI.StgId
ustgIdToStgId uid =
  PI.StgId (PI.uidName uid) (PI.uidUnique uid) (PI.uidType uid)
    [PI.uidRep uid] (PI.uidInfo uid)

stgIdToUstgId :: PI.StgId -> Either String PI.UstgId
stgIdToUstgId sid = case PI.sidReps sid of
  [rep] -> case rep of
    PI.TupleRep _ ->
      Left ("stgToUstgModule: binder " ++ PI.sidName sid ++ " has tuple rep (unarise eliminates it)")
    _ -> Right (PI.UstgId (PI.sidName sid) (PI.sidUnique sid) (PI.sidType sid) rep (PI.sidInfo sid))
  reps -> Left ("stgToUstgModule: binder " ++ PI.sidName sid
    ++ " has " ++ show (length reps) ++ " reps (want exactly 1)")

ustgArgToStg :: PI.UstgArg -> PI.StgArg
ustgArgToStg arg = case arg of
  PI.UstgVarArg uid -> PI.StgVarArg (ustgIdToStgId uid)
  PI.UstgLitArg lit -> PI.StgLitArg lit

ustgAltToStg :: PI.UstgAlt -> PI.StgAlt
ustgAltToStg (PI.UstgAlt con binders rhs) =
  PI.StgAlt con (map ustgIdToStgId binders) (ustgExprToStg rhs)

ustgExprToStg :: PI.UstgExpr -> PI.StgExpr
ustgExprToStg expr = case expr of
  PI.UVar uid -> PI.SVar (ustgIdToStgId uid)
  PI.ULit lit -> PI.SLit lit
  PI.UApp fun args -> PI.SApp (ustgIdToStgId fun) (map ustgArgToStg args)
  PI.UCon dc args -> PI.SCon dc (map ustgArgToStg args)
  PI.UOp name args -> PI.SOp name (map ustgArgToStg args)
  PI.ULet bind body -> PI.SLet (ustgBindToStg bind) (ustgExprToStg body)
  PI.UCase scrut binder alts ->
    PI.SCase (ustgExprToStg scrut) (ustgIdToStgId binder) (map ustgAltToStg alts)
  PI.UTick tick body -> PI.STick tick (ustgExprToStg body)

ustgRhsToStg :: PI.UstgRhs -> PI.StgRhs
ustgRhsToStg rhs = case rhs of
  PI.UstgCon dc args -> PI.StgCon dc (map ustgArgToStg args)
  PI.UstgThunk uc body ->
    PI.StgThunk (PI.ClosureInfo (PI.ucUpdate uc)
      (map ustgIdToStgId (PI.ucCaptures uc))
      (map PI.uidRep (PI.ucCaptures uc))) (ustgExprToStg body)
  PI.UstgFun uc args body ->
    PI.StgFun (PI.ClosureInfo (PI.ucUpdate uc)
      (map ustgIdToStgId (PI.ucCaptures uc)) (map PI.uidRep args))
      (map ustgIdToStgId args) (ustgExprToStg body)

ustgBindToStg :: PI.UstgBind -> PI.StgBind
ustgBindToStg bind = case bind of
  PI.UstgNonRec binder rhs ->
    PI.StgNonRec (ustgIdToStgId binder) (ustgRhsToStg rhs)
  PI.UstgRec pairs ->
    PI.StgRec [(ustgIdToStgId binder, ustgRhsToStg rhs) | (binder, rhs) <- pairs]

-- | Raise an unarised module to STG (payload reps reconstructed
-- from binder reps; 'PI.UstgClosure' carries no reps of its own).
ustgToStgModule :: PI.UstgModule -> PI.StgModule
ustgToStgModule um = PI.StgModule (PI.umodName um) (PI.umodTyCons um)
  (map ustgBindToStg (PI.umodBinds um))

stgArgToUstg :: PI.StgArg -> Either String PI.UstgArg
stgArgToUstg arg = case arg of
  PI.StgVarArg sid -> PI.UstgVarArg <$> stgIdToUstgId sid
  PI.StgLitArg lit -> Right (PI.UstgLitArg lit)

stgAltToUstg :: PI.StgAlt -> Either String PI.UstgAlt
stgAltToUstg (PI.StgAlt con binders rhs) =
  PI.UstgAlt con <$> mapM stgIdToUstgId binders <*> stgExprToUstg rhs

stgExprToUstg :: PI.StgExpr -> Either String PI.UstgExpr
stgExprToUstg expr = case expr of
  PI.SVar sid -> PI.UVar <$> stgIdToUstgId sid
  PI.SLit lit -> Right (PI.ULit lit)
  PI.SApp fun args ->
    PI.UApp <$> stgIdToUstgId fun <*> mapM stgArgToUstg args
  PI.SCon dc args -> PI.UCon dc <$> mapM stgArgToUstg args
  PI.SOp name args -> PI.UOp name <$> mapM stgArgToUstg args
  PI.SLet bind body ->
    PI.ULet <$> stgBindToUstg bind <*> stgExprToUstg body
  PI.SCase scrut binder alts ->
    PI.UCase <$> stgExprToUstg scrut <*> stgIdToUstgId binder
      <*> mapM stgAltToUstg alts
  PI.STick tick body -> PI.UTick tick <$> stgExprToUstg body

stgRhsToUstg :: PI.StgRhs -> Either String PI.UstgRhs
stgRhsToUstg rhs = case rhs of
  PI.StgCon dc args -> PI.UstgCon dc <$> mapM stgArgToUstg args
  PI.StgThunk ci body -> do
    captures <- mapM stgIdToUstgId (PI.ciCaptures ci)
    PI.UstgThunk (PI.UstgClosure (PI.ciUpdate ci) captures)
      <$> stgExprToUstg body
  PI.StgFun ci args body -> do
    captures <- mapM stgIdToUstgId (PI.ciCaptures ci)
    uargs <- mapM stgIdToUstgId args
    PI.UstgFun (PI.UstgClosure (PI.ciUpdate ci) captures) uargs
      <$> stgExprToUstg body

stgBindToUstg :: PI.StgBind -> Either String PI.UstgBind
stgBindToUstg bind = case bind of
  PI.StgNonRec binder rhs ->
    PI.UstgNonRec <$> stgIdToUstgId binder <*> stgRhsToUstg rhs
  PI.StgRec pairs -> do
    converted <- mapM pairOf pairs
    Right (PI.UstgRec converted)
  where
    pairOf (binder, rhs) = do
      ubinder <- stgIdToUstgId binder
      urhs <- stgRhsToUstg rhs
      Right (ubinder, urhs)

-- | Arise-check an STG module: every binder (bind, capture, arg,
-- case and alternative binders) must carry exactly one non-tuple
-- rep. The first offending binder refuses by name.
stgToUstgModule :: PI.StgModule -> Either String PI.UstgModule
stgToUstgModule sm = do
  binds <- mapM stgBindToUstg (PI.smodBinds sm)
  Right (PI.UstgModule (PI.smodName sm) (PI.smodTyCons sm) binds)

-- JSTG compositions through the existing bridge.

-- | Resumable STG straight to a legacy JSTG document for the
-- pre-MSTG backends: @toJstgDoc . stgToMstgModule@.
stgToJstgDoc :: PI.StgModule -> Either String AstDoc
stgToJstgDoc = toJstgDoc . stgToMstgModule

-- | Legacy JSTG document to resumable STG (fail-closed on managed
-- nodes and unbound locals, via 'mstgToStgModule').
jstgDocToStgModule :: TargetProfile -> AstDoc -> Either String PI.StgModule
jstgDocToStgModule profile doc = fromJstgDoc profile doc >>= mstgToStgModule

-- | Unarised module to legacy JSTG, via STG and the MSTG bridge.
phaseUstgToJstgDoc :: PI.UstgModule -> Either String AstDoc
phaseUstgToJstgDoc = stgToJstgDoc . ustgToStgModule
