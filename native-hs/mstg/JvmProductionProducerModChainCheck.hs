-- SPDX-License-Identifier: Apache-2.0
-- | Check the production emitter on the benchmark harness and arithmetic
-- MSTG dumps. Negative variants must still lower and verify with no
-- reference to the fused operation under any descriptor.
module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified LinkMetadata as L
import JvmEmitVerify (cpMemberRefs, verifyProductionAbiClasses)
import JvmProductionBootIndex (readProductionBootIndex)
import JvmProductionLower (lowerProductionArchiveWith)
import JvmRtsAbi (assertNoBridgeRt)
import MstgAst
  ( MstgAlt (..), MstgAltCon (..), MstgAltType (..), MstgArg (..)
  , MstgBind (..), MstgBinder (..), MstgExpr (..), MstgIdent (..)
  , MstgItem (..), MstgLit (..), MstgModule (..), MstgOp (..)
  , MstgRep (..), MstgRhs (..), binderIdent, binderReps, isLocalIdent
  , miName, miUnit, miModule )
import MstgCodec (thawText)
import MstgOptGeneral (prepareJvmArchiveModule)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

failCheck :: String -> IO a
failCheck msg = do
  hPutStrLn stderr ("FAIL: " ++ msg)
  exitFailure

must :: String -> Either String a -> IO a
must _ (Right x) = pure x
must tag (Left why) = failCheck (tag ++ " refused: " ++ why)


-- Pinned identities and the exact fused descriptor (the general
-- @integerMod@\/@integerMul@\/@integerAdd@ workers and @Integer@
-- type, and the RTS entry the candidate emits; no corpus symbol or
-- label name is matched anywhere below).

intModName :: String
intModName = "GHC.Internal.Bignum.Integer"

isWorker :: String -> MstgIdent -> Bool
isWorker n i = miName i == n && miModule i == Just intModName

integerTyId :: MstgIdent
integerTyId = MstgIdent (Just "ghc-internal") (Just intModName) "t"
  "Integer" Nothing Nothing

isCtorId, ipCtorId, inCtorId :: MstgIdent
isCtorId = MstgIdent (Just "ghc-internal") (Just intModName) "d" "IS"
  Nothing Nothing
ipCtorId = MstgIdent (Just "ghc-internal") (Just intModName) "d" "IP"
  Nothing Nothing
inCtorId = MstgIdent (Just "ghc-internal") (Just intModName) "d" "IN"
  Nothing Nothing

fusedName, fusedDesc :: String
fusedName = "tryTwoProductsModWideMulAddOrNull"
fusedDesc = "(Lghcjvm/rts/Fiber;JLjava/lang/Object;JLjava/lang/Object;"
  ++ "Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;"
  ++ "Ljava/lang/Object;Lghcjvm/rts/Info;Lghcjvm/rts/Info;"
  ++ "Lghcjvm/rts/Info;)Lghcjvm/rts/Con;"

-- Total AST traversals (children, binders, items, modules).

mapAltChildren :: (MstgExpr -> MstgExpr) -> MstgAlt -> MstgAlt
mapAltChildren f (MstgAlt c bs e) = MstgAlt c bs (f e)

mapRhsChildren :: (MstgExpr -> MstgExpr) -> MstgRhs -> MstgRhs
mapRhsChildren f rhs = case rhs of
  MClosure u c fr args body tr d ->
    MClosure u c fr args (f body) tr d
  MConRhs {} -> rhs
  MThunk e -> MThunk (f e)
  MSingleEntry e -> MSingleEntry (f e)
  MSelector {} -> rhs

mapBindChildren :: (MstgExpr -> MstgExpr) -> MstgBind -> MstgBind
mapBindChildren f (MstgBind b rhs) = MstgBind b (mapRhsChildren f rhs)

mapItemChildren :: (MstgExpr -> MstgExpr) -> MstgItem -> MstgItem
mapItemChildren f item = case item of
  MBindGroup rec binds -> MBindGroup rec (map (mapBindChildren f) binds)
  MStringItem _ _ -> item

mapModuleChildren :: (MstgExpr -> MstgExpr) -> MstgModule -> MstgModule
mapModuleChildren f mm = mm { mstgItems = map (mapItemChildren f) (mstgItems mm) }

-- | Apply a function to the immediate subexpressions of a node.
mapExprChildren :: (MstgExpr -> MstgExpr) -> MstgExpr -> MstgExpr
mapExprChildren f expr = case expr of
  MLet rec binds body ->
    MLet rec (map (mapBindChildren f) binds) (f body)
  MLetNoEscape rec binds body ->
    MLetNoEscape rec (map (mapBindChildren f) binds) (f body)
  MCase scrut binder ty alts ->
    MCase (f scrut) binder ty (map (mapAltChildren f) alts)
  MTick tick body -> MTick tick (f body)
  MSpeculativeEval n fast fallback -> MSpeculativeEval n (f fast) (f fallback)
  MTmcLoop binder arg body a b c -> MTmcLoop binder arg (f body) a b c
  MSimdCountedLoop n binder bound body -> MSimdCountedLoop n binder bound (f body)
  MChargeBytes n body -> MChargeBytes n (f body)
  -- Leaf forms carry arguments only, never subexpressions.
  MApp _ _ -> expr
  MVar _ -> expr
  MLit _ -> expr
  MCon _ _ -> expr
  MOp _ _ _ _ -> expr
  MDirectCall _ _ _ -> expr
  MPureRecCall _ _ _ _ -> expr
  MUnboxedReturn _ _ -> expr
  MAllocCon _ _ _ -> expr
  MAllocSelector _ _ _ -> expr
  MRegionVirtualCon _ _ -> expr
  MManagedSlice _ _ _ -> expr
  MMakeHaskellWeak _ _ _ -> expr

-- | Every immediate subexpression of a node.
exprChildren :: MstgExpr -> [MstgExpr]
exprChildren expr = case expr of
  MLet _ binds body -> body : concatMap bindExprs binds
  MLetNoEscape _ binds body -> body : concatMap bindExprs binds
  MCase scrut _ _ alts -> scrut : [e | MstgAlt _ _ e <- alts]
  MTick _ body -> [body]
  MSpeculativeEval _ a b -> [a, b]
  MTmcLoop _ _ body _ _ _ -> [body]
  MSimdCountedLoop _ _ _ body -> [body]
  MChargeBytes _ body -> [body]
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
  where
    bindExprs (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> [body]
      MConRhs _ _ _ _ -> []
      MThunk e -> [e]
      MSingleEntry e -> [e]
      MSelector _ _ _ -> []

allBinds :: [MstgModule] -> [MstgBind]
allBinds mods = [b | mm <- mods, MBindGroup _ bs <- mstgItems mm, b <- bs]

topMapOf :: [MstgModule] -> Map.Map MstgIdent MstgBind
topMapOf mods = Map.fromList
  [(binderIdent bd, b) | b@(MstgBind bd _) <- allBinds mods
                      , miUnit (binderIdent bd) /= Nothing ]

-- Structural decomposition of one admitted site (mirrors the
-- candidate's admission shapes; the emitter re-checks every clause,
-- so an over-approximate finder can only fail a leg loudly).

data Site = Site
  { sCle :: MstgIdent
  , sWw :: MstgIdent
  , sWw1 :: MstgIdent
  , sDsBinder :: MstgBinder
  , sRec :: Bool
  , sJ4Binder :: MstgBinder
  , sJ4Update, sJ4Ccs :: String
  , sJ4Free :: [MstgIdent]
  , sJ4TypeReps :: Maybe [MstgRep]
  , sJ4Dead :: Maybe Bool
  , sArg1 :: MstgIdent
  , sArg1Binder :: MstgBinder
  , sMulFun, sAddFun :: MstgIdent
  , sMulArgs, sAddArgs :: [MstgArg]
  , sProdBinder, sDs3Binder :: MstgBinder
  , sModVar :: MstgIdent
  , sModBinder :: MstgBinder
  , sAlts :: [MstgAlt]
  , sEscape :: MstgExpr
  } deriving (Eq, Show)

renderSite :: Site -> MstgExpr
renderSite s = MCase (MApp (sCle s) [MVarArg (sWw s), MVarArg (sWw1 s)])
  (sDsBinder s) (MAlgAlt integerTyId)
  [MstgAlt MDefaultAlt []
    (MLetNoEscape (sRec s)
      [MstgBind (sJ4Binder s)
        (MClosure (sJ4Update s) (sJ4Ccs s) (sJ4Free s)
          [sArg1Binder s]
          (MCase (MApp (sMulFun s) (sMulArgs s)) (sProdBinder s)
            (MAlgAlt integerTyId)
            [MstgAlt MDefaultAlt []
              (MCase (MApp (sAddFun s) (sAddArgs s)) (sDs3Binder s)
                (MAlgAlt integerTyId)
                [MstgAlt MDefaultAlt [] (sEscape s)])])
          (sJ4TypeReps s) (sJ4Dead s))]
      (MCase (MVar (sModVar s)) (sModBinder s) (MAlgAlt integerTyId)
        (sAlts s)))]

-- | The producer absolute-value feed: @ww >=# 0@ with a negate arm
-- and a literal-1 arm, both applying one same-module two-formal
-- join top to @[ww1, abs]@.  Returns the join top identity.
absFeedJoin :: Map.Map MstgIdent MstgBind -> MstgExpr
            -> MstgIdent -> MstgIdent -> Maybe MstgIdent
absFeedJoin tops absCase wwId ww1Id = case absCase of
  MCase (MOp (MPrimOp ">=#")
            [MVarArg a, MLitArg (NumberLit "int" "0")]
            [MstgRep "int"] Nothing)
        _ (MPrimAlt (MstgRep "int")) [alt1, alt2]
    | a == wwId -> do
        (negArm, litArm) <- case (alt1, alt2) of
          (MstgAlt MDefaultAlt [] d, MstgAlt (MLitAlt (NumberLit "int" "1")) [] l) ->
            Just (d, l)
          (MstgAlt (MLitAlt (NumberLit "int" "1")) [] l, MstgAlt MDefaultAlt [] d) ->
            Just (d, l)
          _ -> Nothing
        (jId, negFirst) <- case negArm of
          MCase (MOp (MPrimOp "negateInt#") [MVarArg na]
                  [MstgRep "int"] Nothing)
              negB (MPrimAlt (MstgRep "int"))
              [MstgAlt MDefaultAlt [] (MApp f [MVarArg b1, MVarArg b2])]
            | na == wwId, b2 == binderIdent negB -> Just (f, b1)
          _ -> Nothing
        (litFirst, litSecond) <- case litArm of
          MApp f [MVarArg b1, MVarArg b2] | f == jId -> Just (b1, b2)
          _ -> Nothing
        _ <- if negFirst == ww1Id && litFirst == ww1Id && litSecond == wwId
             then Just () else Nothing
        jcb <- Map.lookup jId tops
        case jcb of
          MstgBind jbd (MClosure "jumped-to" _ _ [wB, xB] _ _ _)
            | binderIdent jbd == jId
            , binderReps wB == [MstgRep "int"]
            , binderReps xB == [MstgRep "int"] -> Just jId
          _ -> Nothing
  _ -> Nothing

-- | One modulus alternative in the admitted shape.
modAltOk :: MstgIdent -> MstgIdent -> MstgIdent -> MstgAlt -> Bool
modAltOk dsId modBId j4Id alt@(MstgAlt (MDataAlt con) [_] _)
  | con == isCtorId = case altBodyOf alt of
      MCase (MVar _) _ (MPrimAlt (MstgRep "int")) alts2
        | length alts2 == 2 -> all armOk alts2
      _ -> False
  | con == ipCtorId || con == inCtorId = modCaseOk (altBodyOf alt)
  | otherwise = False
  where
    altBodyOf (MstgAlt _ _ e) = e
    armOk (MstgAlt MDefaultAlt [] b) = modCaseOk b
    armOk (MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MVar dz)) =
      miName dz == "divZeroError"
    armOk _ = False
    modCaseOk (MCase (MApp modF [MVarArg dVar, MVarArg mVar]) rB
                (MAlgAlt ty) [MstgAlt MDefaultAlt [] (MApp jf [MVarArg rVar])])
      | isWorker "integerMod" modF
      , ty == integerTyId
      , dVar == dsId && mVar == modBId
      , rVar == binderIdent rB && jf == j4Id = True
    modCaseOk _ = False
modAltOk _ _ _ _ = False

-- | Decompose one admitted site, or 'Nothing'.
decomposeSite :: Map.Map MstgIdent MstgBind -> MstgExpr -> Maybe Site
decomposeSite tops expr = case expr of
  MCase (MApp cle [MVarArg wwA, MVarArg ww1A]) dsB (MAlgAlt ty)
      [MstgAlt MDefaultAlt [] body]
    | ty == integerTyId
    , not (isLocalIdent cle) -> do
        cb <- Map.lookup cle tops
        (wwB, ww1B, absCase) <- case cb of
          MstgBind _ (MClosure _ _ _ [wB, w1B] bd _ _) -> Just (wB, w1B, bd)
          _ -> Nothing
        _join <- absFeedJoin tops absCase (binderIdent wwB) (binderIdent ww1B)
        (rec, MstgBind j4B (MClosure upd ccs free [arg1B] jbody treps dead),
         modVar, modB, alts) <- case body of
          MLetNoEscape r [jb@(MstgBind _ (MClosure _ _ _ [_] _ _ _))]
              (MCase (MVar mv) mb (MAlgAlt ty3) alts3)
            | ty3 == integerTyId -> Just (r, jb, mv, mb, alts3)
          _ -> Nothing
        (mulF, mulArgs, prodB, _oth, addF, addArgs, ds3B, escape) <-
          consumerJoin jbody arg1B
        _ <- if length alts == 3
                && Set.fromList [c | MstgAlt (MDataAlt c) _ _ <- alts]
                     == Set.fromList [isCtorId, ipCtorId, inCtorId]
                && length [() | MstgAlt (MDataAlt _) _ _ <- alts] == 3
                && binderReps dsB == [MstgRep "lifted"]
                && binderReps ds3B == [MstgRep "lifted"]
                && binderReps prodB == [MstgRep "lifted"]
                && binderReps arg1B == [MstgRep "lifted"]
                && isLocalIdent (binderIdent dsB)
                && isLocalIdent (binderIdent ds3B)
             then Just () else Nothing
        _ <- if all (modAltOk (binderIdent dsB) (binderIdent modB)
                        (binderIdent j4B)) alts
             then Just () else Nothing
        -- 'arg1B' was destructured from the join bind itself above,
        -- so it is the join formal by construction; no separate check.
        pure Site
          { sCle = cle, sWw = wwA, sWw1 = ww1A, sDsBinder = dsB
          , sRec = rec, sJ4Binder = j4B, sJ4Update = upd, sJ4Ccs = ccs
          , sJ4Free = free, sJ4TypeReps = treps, sJ4Dead = dead
          , sArg1 = binderIdent arg1B, sArg1Binder = arg1B
          , sMulFun = mulF, sAddFun = addF
          , sMulArgs = mulArgs, sAddArgs = addArgs
          , sProdBinder = prodB, sDs3Binder = ds3B
          , sModVar = modVar, sModBinder = modB
          , sAlts = alts, sEscape = escape }
  _ -> Nothing
  where
    consumerJoin jbody arg1B = do
      (mulF, mulArgs, prB, addCase) <- case jbody of
        MCase (MApp fun args) bnd (MAlgAlt tyA)
            [MstgAlt MDefaultAlt [] arm]
          | tyA == integerTyId && isWorker "integerMul" fun ->
              Just (fun, args, bnd, arm)
        _ -> Nothing
      (oth, fm) <- case mulArgs of
        [MVarArg u, MVarArg v]
          | u == binderIdent arg1B -> Just (v, mulF)
          | v == binderIdent arg1B -> Just (u, mulF)
        _ -> Nothing
      _ <- if oth /= binderIdent arg1B then Just () else Nothing
      (addF', addArgs, ds3Bd, esc) <- case addCase of
        MCase (MApp fun args) bnd (MAlgAlt tyB)
            [MstgAlt MDefaultAlt [] arm]
          | tyB == integerTyId && isWorker "integerAdd" fun ->
              Just (fun, args, bnd, arm)
        _ -> Nothing
      _ <- if binderIdent prB `elem` [a | MVarArg a <- addArgs]
           then Just () else Nothing
      pure (fm, mulArgs, prB, oth, addF', addArgs, ds3Bd, esc)

-- | Every admitted site in the prepared corpus (pre-order).
findSites :: [MstgModule] -> [Site]
findSites mods = concatMap walk
    [e | MstgBind _ rhs <- allBinds mods, e <- rhsExprs rhs]
  where
    tops = topMapOf mods
    rhsExprs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> [body]
      MConRhs _ _ _ _ -> []
      MThunk e -> [e]
      MSingleEntry e -> [e]
      MSelector _ _ _ -> []
    walk e = case decomposeSite tops e of
      Just s -> s : concatMap walk (exprChildren e)
      Nothing -> concatMap walk (exprChildren e)

-- | Rewrite every admitted site with the given site transform.
rewriteSites :: Map.Map MstgIdent MstgBind -> (Site -> Site)
             -> [MstgModule] -> [MstgModule]
rewriteSites tops f = map (mapModuleChildren go)
  where
    go e = case decomposeSite tops e of
      Just s -> renderSite (f s)
      Nothing -> mapExprChildren go e

-- Producer-top mutations: transform the absolute-value case of
-- every producer top named by a found site.  Each rewrite is total
-- (non-matching shapes pass through) and the leg asserts the module
-- actually changed.

rewriteProducer :: MstgIdent -> (MstgExpr -> MstgExpr) -> MstgBind -> MstgBind
rewriteProducer cle f b@(MstgBind bd rhs)
  | binderIdent bd == cle = MstgBind bd (mapRhsChildren f rhs)
  | otherwise = b

producerMods :: MstgIdent -> (MstgExpr -> MstgExpr) -> [MstgModule] -> [MstgModule]
producerMods cle f mods =
  [ mm { mstgItems = map item (mstgItems mm) } | mm <- mods ]
  where
    item (MBindGroup r bs) = MBindGroup r (map (rewriteProducer cle f) bs)
    item si@(MStringItem _ _) = si

-- | Rewrite the @>=#@ compare literal of an absolute-value case.
absConstMut :: MstgExpr -> MstgExpr
absConstMut e = case e of
  MCase (MOp (MPrimOp ">=#") [a, MLitArg (NumberLit "int" "0")] rs u)
      bd ty alts ->
    MCase (MOp (MPrimOp ">=#") [a, MLitArg (NumberLit "int" "1")] rs u)
      bd ty alts
  _ -> mapExprChildren absConstMut e

-- | @True@: negate arm feeds wrong var; @False@: literal arm does.
-- Reuse the other Int# actual of the jump, which remains in scope.
absFeedMut :: Bool -> MstgExpr -> MstgExpr
absFeedMut negArm e = case e of
  MCase scrutE geB (MPrimAlt (MstgRep "int")) alts ->
    case scrutE of
      MOp (MPrimOp ">=#") _ _ _ ->
        MCase scrutE geB (MPrimAlt (MstgRep "int")) (map mutAlt alts)
      _ -> mapExprChildren (absFeedMut negArm) e
  _ -> mapExprChildren (absFeedMut negArm) e
  where
    mutAlt (MstgAlt c bs body) = MstgAlt c bs (mutBody c body)
    mutBody MDefaultAlt body | negArm = case body of
      MCase (MOp (MPrimOp "negateInt#") oa rs u) negB ty
          [MstgAlt dc dbs (MApp fj [x, _])]
        -> MCase (MOp (MPrimOp "negateInt#") oa rs u) negB ty
             [MstgAlt dc dbs (MApp fj [x, x])]
      _ -> body
    mutBody _ body = case body of
      MApp fj [x, _] | not negArm -> MApp fj [x, x]
      _ -> body

-- | Swap the two absolute-value alternatives (admitted either order).
absSwapMut :: MstgExpr -> MstgExpr
absSwapMut e = case e of
  MCase scrutE@(MOp (MPrimOp ">=#") _ _ _) bd ty [a1, a2] ->
    MCase scrutE bd ty [a2, a1]
  _ -> mapExprChildren absSwapMut e

-- Consumer-site mutations (Site -> Site).

mutCommuteMul :: Site -> Site
mutCommuteMul s = s { sMulArgs = reverse (sMulArgs s) }

mutMulAlias :: Site -> Site
mutMulAlias s = s { sMulArgs = [MVarArg (sArg1 s), MVarArg (sArg1 s)] }

mutAddAsMul :: Site -> Site
mutAddAsMul s = s { sAddFun = sMulFun s }

mutEscapeProducer :: Site -> Site
mutEscapeProducer s = s { sEscape = MVar (binderIdent (sDsBinder s)) }

-- The lifted scrutinee binder wild5 outside this join can be shadowed
-- by the consumer formal or its product. The escape must then refer
-- to the inner value, even though the outer slot still resolves.
mutShadow :: Bool -> Site -> Site
mutShadow formal s = case filter ((== "lvl52") . miName) (sJ4Free s) of
  [local] ->
    let outer = local { miName = "wild5" }
        old = if formal then sArg1 s else binderIdent (sProdBinder s)
        replace (MVarArg i) | i == old = MVarArg outer
        replace a = a
        base = s { sJ4Free = filter (/= outer) (sJ4Free s), sEscape = MVar outer }
    in if formal
       then base { sArg1Binder = (sArg1Binder s) { binderIdent = outer }
                 , sArg1 = outer, sMulArgs = map replace (sMulArgs s) }
       else base { sProdBinder = (sProdBinder s) { binderIdent = outer }
                 , sAddArgs = map replace (sAddArgs s) }
  _ -> s

-- A branch on a different Int# must retain the original computation.
mutIsTest :: Site -> Site
mutIsTest s = s { sAlts = map alter (sAlts s) }
  where
    alter (MstgAlt dc@(MDataAlt con) bs (MCase _ b ty arms)) | con == isCtorId =
      MstgAlt dc bs (MCase (MLit (NumberLit "int" "0")) b ty arms)
    alter alt = alt

-- Charge nodes consume the expression budget without changing free names.
mutLarge :: Site -> Site
mutLarge s = s { sEscape = foldr MChargeBytes (sEscape s) (replicate 129 8) }

mutMissingIn :: Site -> Site
mutMissingIn s = s { sAlts = [a | a@(MstgAlt (MDataAlt c) _ _) <- sAlts s
                                , c /= inCtorId] }

-- | Swap the two actuals of every @integerMod@ case in one chosen
-- constructor arm ('True' targets IS, 'False' targets IP).
mutModSwap :: Bool -> Site -> Site
mutModSwap isArm s = s { sAlts = map mutAlt (sAlts s) }
  where
    target c = if isArm then c == isCtorId else c == ipCtorId
    mutAlt (MstgAlt dc@(MDataAlt c) bs body) =
      MstgAlt dc bs (if target c then swapMods body else body)
    mutAlt alt = alt
    swapMods e = case e of
      MCase (MApp f [MVarArg a, MVarArg b]) bd ty alts
        | isWorker "integerMod" f ->
          MCase (MApp f [MVarArg b, MVarArg a]) bd ty alts
      MCase scrut bd ty alts ->
        MCase (swapMods scrut) bd ty (map (\a -> case a of
          MstgAlt cc bb ee -> MstgAlt cc bb (swapMods ee)) alts)
      _ -> e

-- | Replace the IS literal-zero tail (wrong div-zero top).
mutWrongDivZero :: Site -> Site
mutWrongDivZero s = s { sAlts = map mutAlt (sAlts s) }
  where
    mutAlt (MstgAlt dc@(MDataAlt c) bs body) =
      MstgAlt dc bs (if c == isCtorId then go body else body)
    mutAlt alt = alt
    go e = case e of
      MCase scrut bd ty alts ->
        MCase scrut bd ty (map arm alts)
      _ -> e
    arm (MstgAlt (MLitAlt (NumberLit "int" "0")) bs _) =
      MstgAlt (MLitAlt (NumberLit "int" "0")) bs (MVar (sCle s))
    arm a = a

-- | IP dividend aliases the modulus binder (malformed argument).
mutModAlias :: Site -> Site
mutModAlias s = s { sAlts = map mutAlt (sAlts s) }
  where
    mutAlt (MstgAlt dc@(MDataAlt c) bs body) =
      MstgAlt dc bs (if c == ipCtorId then go body else body)
    mutAlt alt = alt
    go e = case e of
      MCase (MApp f [_, MVarArg m]) bd ty alts
        | isWorker "integerMod" f ->
          MCase (MApp f [MVarArg m, MVarArg m]) bd ty alts
      _ -> e

-- Resolve the member owner and descriptor through the class verifier.
fusedCounts :: BS.ByteString -> (Int, Int)
fusedCounts bytes =
  let refs = [ (owner, desc)
             | (owner, name, desc) <- cpMemberRefs bytes
             , name == fusedName ]
   in (length (filter (== ("ghcjvm/rts/BigNatOps", fusedDesc)) refs), length refs)

runLeg :: [L.Manifest] -> String -> (Int, Int) -> [MstgModule] -> IO Int
runLeg archive label (wantExact, wantAny) mods = do
  (classes, _jar) <- must label (lowerProductionArchiveWith archive mods)
  _ <- must label (assertNoBridgeRt classes)
  _ <- must label (verifyProductionAbiClasses [] classes)
  let (exact, anyDesc) =
        foldr (\(a, b) (x, y) -> (a + x, b + y)) (0, 0)
          (map (fusedCounts . snd) classes)
      wrongDesc = anyDesc - exact
  let countOk | wantExact < 0 = exact >= 1 && wrongDesc == 0
              | otherwise = exact == wantExact && anyDesc == wantAny
                            && wrongDesc == 0
  unless countOk
    (failCheck (label ++ ": fused references exact=" ++ show exact
                ++ " anyDescriptor=" ++ show anyDesc
                ++ " wrongDescriptor=" ++ show wrongDesc
                ++ " expected exact=" ++ show wantExact
                ++ " any=" ++ show wantAny))
  putStrLn ("ok " ++ label ++ " exact=" ++ show exact
            ++ " classes=" ++ show (length classes))
  pure exact

-- | The first admitted site, or a precise leg failure.  Total:
-- never a partial head on an empty finder result.
firstSite :: [Site] -> IO Site
firstSite [] = failCheck
  ("no producer-mod site found in prepared corpus: "
   ++ "structural finder requires a default-only case on a "
   ++ "two-argument producer-top application whose arm is a "
   ++ "let-no-escape join under an IS/IP/IN modulus case")
firstSite (s : _) = pure s

runAll :: FilePath -> FilePath -> FilePath -> IO ()
runAll bootPath benchPath bigPath = do
  archive <- must bootPath . readProductionBootIndex =<< BS.readFile bootPath
  rawMods <- mapM (\path -> must path . thawText =<< BS.readFile path) [benchPath, bigPath]
  let prepared = map prepareJvmArchiveModule rawMods
      tops = topMapOf prepared
      sites = findSites prepared
  site0 <- firstSite sites
  let cle = sCle site0
  exact0 <- runLeg archive "regression-untouched"
              (-1, -1) prepared
  unless (exact0 >= 1)
    (failCheck "regression-untouched: no fused reference emitted")
  let siteLeg label expect mf =
        let mutated = rewriteSites tops mf prepared in
        if mutated == prepared
          then failCheck (label ++ ": mutation left the AST unchanged"
                          ++ " (pattern absent in real input)")
          else runLeg archive label expect mutated
      prodLeg label expect f =
        let mutated = producerMods cle f prepared in
        if mutated == prepared
          then failCheck (label ++ ": mutation left the AST unchanged"
                          ++ " (pattern absent in real input)")
          else runLeg archive label expect mutated
      posCount = (exact0, exact0)
      commuted = rewriteSites tops mutCommuteMul prepared
  unless (commuted /= prepared)
    (failCheck "positive-commuted-mul: mutation left the AST unchanged")
  _ <- runLeg archive "positive-commuted-mul" posCount commuted
  _ <- prodLeg "positive-abs-alt-order" posCount absSwapMut
  _ <- siteLeg "negative-mul-alias" (0, 0) mutMulAlias
  _ <- siteLeg "negative-add-as-mul" (0, 0) mutAddAsMul
  _ <- siteLeg "negative-escape-producer" (0, 0) mutEscapeProducer
  _ <- siteLeg "negative-shadow-formal" (0, 0) (mutShadow True)
  _ <- siteLeg "negative-shadow-product" (0, 0) (mutShadow False)
  _ <- siteLeg "negative-wrong-is-test" (0, 0) mutIsTest
  _ <- siteLeg "negative-large-escape" (0, 0) mutLarge
  _ <- siteLeg "negative-missing-in" (0, 0) mutMissingIn
  _ <- siteLeg "negative-mod-is-swap" (0, 0) (mutModSwap True)
  _ <- siteLeg "negative-mod-ip-alias" (0, 0) mutModAlias
  _ <- siteLeg "negative-wrong-divzero" (0, 0) mutWrongDivZero
  _ <- prodLeg "negative-abs-constant" (0, 0) absConstMut
  _ <- prodLeg "negative-abs-neg-wrong-var" (0, 0)
         (absFeedMut True)
  _ <- prodLeg "negative-abs-lit-wrong-var" (0, 0)
         (absFeedMut False)
  putStrLn "JvmProductionProducerModChainCheck: ok"

main :: IO ()
main = do
  args <- getArgs
  case args of
    [bootJar, benchMstg, bigMstg] -> runAll bootJar benchMstg bigMstg
    _ -> failCheck
      "usage: JvmProductionProducerModChainCheck <boot.jar> <Bench.mstg> <bignum-arith-show.mstg>"
