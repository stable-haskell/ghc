-- SPDX-License-Identifier: Apache-2.0
-- | @MstgCountedIterateCheck@: INV-QUAL-007 triad for
-- 'MstgOptGeneral.fuseCountedIterate'. Regression: the counted site
-- @take n (drop k (iterate f seed))@ stayed unfused (the fused
-- entry body must differ and still evaluate identically).
-- Positive: literal @k=1@ (local drop clone), @k=2@, canonical
-- @$wunsafeDrop@ with a variable count, a spine-only consumer over
-- a bottom step function (heads never forced), and two sites whose
-- dropped-list binders share an ordinal under different names all
-- evaluate to the same values fused and unfused. Negative: an
-- impostor drop clone (literal arm returns the head), @drop 0@, a
-- shared dropped list, a step captured by the dropped-list
-- binder, a count above the small unroll budget, an overlong
-- count literal, and a site whose dropped-list binder is a global
-- identity are left byte-identical. Corpus sites bind seed and
-- step by nested singleton non-recursive lets (the lint contract
-- for 'MLet' 'False' groups).
--
-- Sites bind their seed and step locally (boxed @I#@ values through
-- a lifted-to-lifted step): the evaluator passes local closure and
-- constructor bindings as arguments directly, while the previous
-- global-step / unboxed-thunk-seed corpus failed evaluation before
-- fusion semantics were even reached. 'evalCheck' prints the actual
-- corpus and fused results on mismatch. Note 'evalModuleNF' forces
-- to normal form, so the spine-only entry must reduce to a scalar
-- (its spine cases never force a head) to stay non-strict.
module Main (main) where

import MstgAst
import MstgEval (EvalValue (..), evalModuleNF)
import MstgLint (lintModule)
import Data.List (isPrefixOf, nub)
import MstgOptGeneral (fuseCountedIterate)
import System.Exit (exitFailure, exitSuccess)

type Check = IO Bool

runCheck :: String -> Bool -> Check
runCheck name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

g :: String -> MstgIdent
g name = MstgIdent (Just "test") (Just "CountedIterate") "v" name Nothing Nothing

l :: String -> Integer -> MstgIdent
l name ord = localIdent name ord

intR, liftedR :: MstgRep
intR = MstgRep "int"
liftedR = MstgRep "lifted"

liftedB, intB :: String -> Integer -> MstgBinder
liftedB name ord = MstgBinder (l name ord) [liftedR] Nothing
intB name ord = MstgBinder (l name ord) [intR] Nothing

oneLit :: MstgLit
oneLit = NumberLit "int" "1"

intArg :: Integer -> MstgArg
intArg n = MLitArg (NumberLit "int" (show n))

listT, nilC, consC :: MstgIdent
listT = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "List" Nothing Nothing
nilC = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "[]" Nothing Nothing
consC = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" ":" Nothing Nothing

intTyId, intCtorId :: MstgIdent
intTyId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing
intCtorId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

iterId, takeIdW, canonDropId :: MstgIdent
iterId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.List") "v" "iterate" Nothing Nothing
takeIdW = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.List") "v" "$wunsafeTake" Nothing Nothing
canonDropId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.List") "v" "$wunsafeDrop" Nothing Nothing

closureBind :: MstgIdent -> [MstgBinder] -> MstgExpr -> Maybe [MstgRep] -> MstgBind
closureBind ident args body reps =
  MstgBind (MstgBinder ident [liftedR] (Just False))
    (MClosure "reentrant" "current" [] args body reps Nothing)

entryBind :: String -> MstgExpr -> MstgBind
entryBind name body = closureBind (g name) [] body (Just [liftedR])

iterBind :: MstgBind
iterBind =
  closureBind iterId [liftedB "itF" 10, liftedB "itX" 11]
    (MLet True
       [ MstgBind (liftedB "itA" 12) (MThunk (MApp (l "itF" 10) [MVarArg (l "itX" 11)]))
       , MstgBind (liftedB "itT" 13) (MThunk (MApp iterId [MVarArg (l "itF" 10), MVarArg (l "itA" 12)]))
       ]
       (MCon consC [MVarArg (l "itX" 11), MVarArg (l "itT" 13)]))
    (Just [liftedR])

takeBind :: MstgBind
takeBind =
  closureBind takeIdW [intB "tkN" 20, liftedB "tkXs" 21]
    (MCase (MVar (l "tkN" 20)) (intB "tkNc" 22) (MPrimAlt intR)
       [ MstgAlt MDefaultAlt []
           (MCase (MOp (MPrimOp "-#") [MVarArg (l "tkNc" 22), MLitArg oneLit] [intR] Nothing)
                  (intB "tkDec" 23) (MPrimAlt intR)
              [MstgAlt MDefaultAlt []
                 (MCase (MVar (l "tkXs" 21)) (liftedB "tkXs2" 24) (MAlgAlt listT)
                    [ MstgAlt (MDataAlt nilC) [] (MCon nilC [])
                    , MstgAlt (MDataAlt consC) [liftedB "tkH" 25, liftedB "tkT" 26]
                        (MLet True
                           [MstgBind (liftedB "tkTail" 27)
                               (MThunk (MApp takeIdW [MVarArg (l "tkDec" 23), MVarArg (l "tkT" 26)]))]
                           (MCon consC [MVarArg (l "tkH" 25), MVarArg (l "tkTail" 27)]))
                    ])])
       , MstgAlt (MLitAlt oneLit) []
           (MCase (MVar (l "tkXs" 21)) (liftedB "tkXs3" 28) (MAlgAlt listT)
              [ MstgAlt (MDataAlt nilC) [] (MCon nilC [])
              , MstgAlt (MDataAlt consC) [liftedB "tkH2" 29, liftedB "tkT2" 31]
                  (MLet False
                     [MstgBind (liftedB "tkNil" 30) (MConRhs "current" nilC [] Nothing)]
                     (MCon consC [MVarArg (l "tkH2" 29), MVarArg (l "tkNil" 30)]))
              ])
       ])
    (Just [liftedR])

dropBindFor :: MstgIdent -> Integer -> Bool -> MstgBind
dropBindFor selfId base impostor =
  closureBind selfId [intB "dcW" base, liftedB "dcDs" (base + 1)]
    (MCase (MVar (l "dcDs" (base + 1))) (liftedB "dcWild" (base + 2)) (MAlgAlt listT)
       [ MstgAlt (MDataAlt nilC) [] (MCon nilC [])
       , MstgAlt (MDataAlt consC) [liftedB "dcH" (base + 3), liftedB "dcT" (base + 4)]
           (MCase (MVar (l "dcW" base)) (intB "dc3" (base + 5)) (MPrimAlt intR)
              [ MstgAlt MDefaultAlt []
                  (MCase (MOp (MPrimOp "-#") [MVarArg (l "dc3" (base + 5)), MLitArg oneLit] [intR] Nothing)
                         (intB "dcSat" (base + 6)) (MPrimAlt intR)
                     [MstgAlt MDefaultAlt []
                        (MCase (MVar (l "dcT" (base + 4))) (liftedB "dcT2" (base + 7)) (MAlgAlt listT)
                           [MstgAlt MDefaultAlt []
                              (MApp selfId [MVarArg (l "dcSat" (base + 6)), MVarArg (l "dcT2" (base + 7))])])])
              , MstgAlt (MLitAlt oneLit) []
                  (MVar (if impostor then l "dcH" (base + 3) else l "dcT" (base + 4)))
              ])
       ])
    (Just [liftedR])

-- | Boxed seed: a lifted binder over the @I#@ constructor.
seedBindFor :: Integer -> MstgBind
seedBindFor base =
  MstgBind (liftedB "seed" base)
    (MConRhs "current" intCtorId [MLitArg (NumberLit "int" "1")] Nothing)

-- | Local lifted-to-lifted step: boxed increment, or bottom.
stepBindFor :: Bool -> Integer -> MstgBind
stepBindFor bomb base =
  MstgBind (liftedB "step" (base + 500))
    (MClosure "reentrant" "current" [] [liftedB "stepX" (base + 501)] body
       (Just [liftedR]) Nothing)
  where
    body
      | bomb = MLit (RubbishLit [liftedR])
      | otherwise =
          MCase (MVar (l "stepX" (base + 501))) (liftedB "stepCase" (base + 502))
            (MAlgAlt intTyId)
            [ MstgAlt (MDataAlt intCtorId) [intB "stepN" (base + 503)]
                (MCase (MOp (MPrimOp "+#")
                            [MVarArg (l "stepN" (base + 503)), MLitArg oneLit]
                            [intR] Nothing)
                       (intB "stepR" (base + 504)) (MPrimAlt intR)
                  [MstgAlt MDefaultAlt []
                      (MCon intCtorId [MVarArg (l "stepR" (base + 504))])])
            ]

workers :: [MstgBind]
workers =
  [ iterBind
  , takeBind
  , dropBindFor canonDropId 40 False
  , dropBindFor (g "dropClone") 50 False
  , dropBindFor (g "dropImpostor") 60 True
  ]

mkSite :: Integer -> MstgIdent -> Integer -> MstgArg -> Bool
       -> String -> Integer -> String -> Integer -> MstgExpr
mkSite base dropId k nArg bomb v1Name v1Ord v2Name v2Ord =
  MLet False [seedBindFor base]
    (MLet False [stepBindFor bomb base]
      (MCase (MApp iterId [MVarArg (l "step" (base + 500)), MVarArg (l "seed" base)])
           (liftedB v1Name v1Ord) (MAlgAlt listT)
       [MstgAlt MDefaultAlt []
          (MCase (MApp dropId [intArg k, MVarArg (l v1Name v1Ord)])
                 (liftedB v2Name v2Ord) (MAlgAlt listT)
             [MstgAlt MDefaultAlt []
                (MApp takeIdW [nArg, MVarArg (l v2Name v2Ord)])])]))

spineCount :: Integer -> MstgExpr -> MstgExpr
spineCount base result =
  MCase result (liftedB "sp0" base) (MAlgAlt listT)
    [MstgAlt (MDataAlt consC) [liftedB "spA" (base + 1), liftedB "spT1" (base + 2)]
       (MCase (MVar (l "spT1" (base + 2))) (liftedB "sp1" (base + 3)) (MAlgAlt listT)
          [MstgAlt (MDataAlt consC) [liftedB "spB" (base + 4), liftedB "spT2" (base + 5)]
             (MCase (MVar (l "spT2" (base + 5))) (liftedB "sp2" (base + 6)) (MAlgAlt listT)
                [MstgAlt (MDataAlt consC) [liftedB "spC" (base + 7), liftedB "spT3" (base + 8)]
                   (MCase (MVar (l "spT3" (base + 8))) (liftedB "sp3" (base + 9)) (MAlgAlt listT)
                      [MstgAlt (MDataAlt consC) [liftedB "spD" (base + 10), liftedB "spT4" (base + 11)]
                         (MLit (NumberLit "int" "4"))])])])]

sharedSite :: MstgExpr
sharedSite =
  MLet False [seedBindFor 300]
    (MLet False [stepBindFor False 300]
      (MCase (MApp iterId [MVarArg (l "step" 800), MVarArg (l "seed" 300)])
           (liftedB "sv1" 301) (MAlgAlt listT)
       [MstgAlt MDefaultAlt []
          (MCase (MApp (g "dropClone") [intArg 1, MVarArg (l "sv1" 301)])
                 (liftedB "sv2" 302) (MAlgAlt listT)
             [MstgAlt MDefaultAlt []
                (MLet False
                   [MstgBind (liftedB "sr" 303)
                       (MThunk (MApp takeIdW [intArg 3, MVarArg (l "sv2" 302)]))]
                   (MCon consC [MVarArg (l "sr" 303), MVarArg (l "sv1" 301)]))])]))

-- | Two sites in one entry whose dropped-list binders share
-- ordinals under different names (@va@\/@vb@ at 210).
multiEntry :: String -> Integer -> String -> Integer -> MstgBind
multiEntry name base other ord =
  let node tag offset = liftedB tag (base + offset)
      ref tag offset = MVarArg (binderIdent (node tag offset))
      site offset skip v i w = MThunk
        (mkSite (base + offset) (g "dropClone") skip (intArg 3) False v i w (base + offset + 2))
      bind tag offset rhs = MLet False [MstgBind (node tag offset) rhs]
  in entryBind name $
       bind "r1" 150 (site 0 1 "va" 210 "wa") $
       bind "r2" 151 (site 100 2 other ord "wb") $
       bind "nil" 152 (MConRhs "current" nilC [] Nothing) $
       bind "rest" 153 (MConRhs "current" consC [ref "r2" 151, ref "nil" 152] Nothing) $
       MCon consC [ref "r1" 150, ref "rest" 153]

-- | Capture refusal: the dropped-list binder is the step binder
-- itself, so moving @f@ into the fused worker would capture it.
-- Kept in a separate module (the shadowing entry is not lint-clean
-- corpus material; the pass must simply decline it).
capturedSite :: MstgExpr
capturedSite =
  MLet False [seedBindFor 1000]
    (MLet False [stepBindFor False 1000]
      (MCase (MApp iterId [MVarArg (l "step" 1500), MVarArg (l "seed" 1000)])
           (liftedB "cv1" 1001) (MAlgAlt listT)
       [MstgAlt MDefaultAlt []
          (MCase (MApp (g "dropClone") [intArg 1, MVarArg (l "cv1" 1001)])
                 (liftedB "step" 1500) (MAlgAlt listT)
             [MstgAlt MDefaultAlt []
                (MApp takeIdW [intArg 3, MVarArg (l "step" 1500)])])]))

entries :: [MstgBind]
entries =
  [ entryBind "main1" (mkSite 100 (g "dropClone") 1 (intArg 3) False "v1" 101 "v2" 102)
  , entryBind "main2" (mkSite 110 (g "dropClone") 2 (intArg 3) False "v1" 111 "v2" 112)
  , entryBind "mainCanon"
      (MCase (MLit (NumberLit "int" "3")) (intB "nn" 130) (MPrimAlt intR)
         [MstgAlt MDefaultAlt []
             (mkSite 120 canonDropId 1 (MVarArg (l "nn" 130)) False "v1" 121 "v2" 122)])
  , entryBind "spine"
      (spineCount 200 (mkSite 140 (g "dropClone") 1 (intArg 4) True "v1" 141 "v2" 142))
  , entryBind "impostor" (mkSite 150 (g "dropImpostor") 1 (intArg 3) False "v1" 151 "v2" 152)
  , entryBind "zeroDrop" (mkSite 160 (g "dropClone") 0 (intArg 3) False "v1" 161 "v2" 162)
  , entryBind "shared" sharedSite
  , multiEntry "multi" 800 "vb" 210
  , multiEntry "collision" 4100 "va2" 10
  , entryBind "overCap" (mkSite 2000 (g "dropClone") 17 (intArg 3) False "v1" 2001 "v2" 2002)
  , entryBind "hugeK" (mkSite 2100 (g "dropClone") (10 ^ (30 :: Int)) (intArg 3) False "v1" 2101 "v2" 2102)
  ]

corpus :: MstgModule
corpus =
  MstgModule "test" "CountedIterate" "jvm25" "3.0" [] []
    [ MstgDataCon nilC listT 1 0 (FieldReps [])
    , MstgDataCon consC listT 2 2 (FieldReps [liftedR, liftedR])
    , MstgDataCon intCtorId intTyId 1 1 (FieldReps [intR])
    ]
    [MstgTyCon listT [(nilC, 1), (consC, 2)], MstgTyCon intTyId [(intCtorId, 1)]]
    []
    (map (MBindGroup False . (: [])) (workers ++ entries))

fused :: MstgModule
fused = fuseCountedIterate corpus

entryBody :: MstgModule -> String -> Maybe MstgExpr
entryBody mm name = go (mstgItems mm)
  where
    go [] = Nothing
    go (MBindGroup _ binds : rest) = case [rhsBody rhs | MstgBind binder rhs <- binds, binderIdent binder == g name] of
      (found : _) -> found
      [] -> go rest
    go (_ : rest) = go rest
    rhsBody (MClosure _ _ _ _ body _ _) = Just body
    rhsBody _ = Nothing

changed :: String -> Bool
changed name = entryBody fused name /= entryBody corpus name && entryBody corpus name /= Nothing

unchanged :: String -> Bool
unchanged name = entryBody fused name == entryBody corpus name && entryBody corpus name /= Nothing

-- | Evaluate both modules to normal form; on mismatch print the
-- actual corpus and fused results so the failure is diagnosable.
evalCheck :: String -> EvalValue -> IO Bool
evalCheck name want = do
  let corpusVal = evalModuleNF corpus (g name) []
      fusedVal = evalModuleNF fused (g name) []
      ok = corpusVal == Right want && fusedVal == Right want
  if ok
    then return True
    else do
      putStrLn ("  " ++ name ++ " corpus=" ++ show corpusVal
                ++ " fused=" ++ show fusedVal ++ " want=" ++ show want)
      return False

boxInt :: Integer -> EvalValue
boxInt n = VCon intCtorId [VInt n]

list3 :: Integer -> Integer -> Integer -> EvalValue
list3 a b c =
  VCon consC [boxInt a, VCon consC [boxInt b, VCon consC [boxInt c, VCon nilC []]]]

-- | Every binder identity introduced in an expression (total).
bindersExpr :: MstgExpr -> [MstgIdent]
bindersExpr expr = case expr of
  MCase scrut binder _ alts ->
    binderIdent binder : bindersExpr scrut ++ concatMap bindersAlt alts
  MLet _ binds body -> concatMap bindersBind binds ++ bindersExpr body
  MLetNoEscape _ binds body -> concatMap bindersBind binds ++ bindersExpr body
  MTick _ body -> bindersExpr body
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
  MSpeculativeEval _ fast fallback -> bindersExpr fast ++ bindersExpr fallback
  MRegionVirtualCon _ _ -> []
  MTmcLoop hole _ nil _ _ _ -> binderIdent hole : bindersExpr nil
  MManagedSlice _ _ _ -> []
  MSimdCountedLoop _ idx _ body -> binderIdent idx : bindersExpr body
  MMakeHaskellWeak _ _ _ -> []
  MChargeBytes _ body -> bindersExpr body

bindersAlt :: MstgAlt -> [MstgIdent]
bindersAlt (MstgAlt _ binders rhs) =
  map binderIdent binders ++ bindersExpr rhs

bindersBind :: MstgBind -> [MstgIdent]
bindersBind (MstgBind binder rhs) = binderIdent binder : bindersRhs rhs

bindersRhs :: MstgRhs -> [MstgIdent]
bindersRhs rhs = case rhs of
  MClosure _ _ _ args body _ _ -> map binderIdent args ++ bindersExpr body
  MConRhs _ _ _ _ -> []
  MThunk body -> bindersExpr body
  MSingleEntry body -> bindersExpr body
  MSelector _ _ _ -> []

-- | Fresh fused-worker binders in the multi-site entry are all
-- distinct identities (the two sites share binder ordinals).
freshIdsDistinct :: String -> Bool
freshIdsDistinct name =
  let ids = case entryBody fused name of
        Just body -> filter (\i -> "$ci" `isPrefixOf` miName i) (bindersExpr body)
        Nothing -> []
  in not (null ids) && length ids == length (nub ids)

capCorpus :: MstgModule
capCorpus =
  corpus {mstgItems = map (MBindGroup False . (: []))
               (workers ++ [entryBind "captured" capturedSite])}

capUnchanged :: Bool
capUnchanged =
  entryBody (fuseCountedIterate capCorpus) "captured"
    == entryBody capCorpus "captured"
    && entryBody capCorpus "captured" /= Nothing

-- | Malformed-identity refusal: the dropped-list case binder is a
-- global identity, so no fresh local may be minted from it. Kept in
-- a separate module (not lint-clean corpus material).
malformedSite :: MstgExpr
malformedSite =
  MLet False [seedBindFor 3000]
    (MLet False [stepBindFor False 3000]
      (MCase (MApp iterId [MVarArg (l "step" 3500), MVarArg (l "seed" 3000)])
           (MstgBinder (g "mv1") [liftedR] Nothing) (MAlgAlt listT)
       [MstgAlt MDefaultAlt []
          (MCase (MApp (g "dropClone") [intArg 1, MVarArg (g "mv1")])
                 (liftedB "mv2" 3002) (MAlgAlt listT)
             [MstgAlt MDefaultAlt []
                (MApp takeIdW [intArg 3, MVarArg (l "mv2" 3002)])])]))

malformedCorpus :: MstgModule
malformedCorpus =
  corpus {mstgItems = map (MBindGroup False . (: []))
               (workers ++ [entryBind "malformed" malformedSite])}

malformedUnchanged :: Bool
malformedUnchanged =
  entryBody (fuseCountedIterate malformedCorpus) "malformed"
    == entryBody malformedCorpus "malformed"
    && entryBody malformedCorpus "malformed" /= Nothing

-- | Lint both modules; on failure print the actual lint errors.
lintCheck :: IO Bool
lintCheck =
  case (lintModule corpus, lintModule fused) of
    (Right (), Right ()) -> return True
    (corpusLint, fusedLint) -> do
      putStrLn ("  lint corpus=" ++ show corpusLint ++ " fused=" ++ show fusedLint)
      return False

main :: IO ()
main = do
  results <- sequence
    [ do ok <- evalCheck "main1" (list3 2 3 4)
         runCheck "regression-fused-site-evals" (changed "main1" && ok)
    , do ok <- evalCheck "main2" (list3 3 4 5)
         runCheck "positive-drop2-evals" (changed "main2" && ok)
    , do ok <- evalCheck "mainCanon" (list3 2 3 4)
         runCheck "positive-canonical-var-count-evals" (changed "mainCanon" && ok)
    , do ok <- evalCheck "spine" (VInt 4)
         runCheck "positive-spine-only-bottom-step" (changed "spine" && ok)
    , do ok <- evalCheck "multi"
           (VCon consC [list3 2 3 4, VCon consC [list3 3 4 5, VCon nilC []]])
         runCheck "positive-multiple-sites-eval" (changed "multi" && ok)
    , runCheck "positive-same-ordinal-fresh-distinct" (freshIdsDistinct "multi")
    -- Concatenating name and ordinal aliases va/210 with va2/10.
    , runCheck "regression-fresh-site-suffix" (freshIdsDistinct "collision")
    , runCheck "negative-impostor-clone-kept" (unchanged "impostor")
    , runCheck "negative-zero-drop-kept" (unchanged "zeroDrop")
    , runCheck "negative-shared-list-kept" (unchanged "shared")
    , runCheck "negative-capture-kept" capUnchanged
    , runCheck "negative-over-cap-kept" (unchanged "overCap")
    , runCheck "negative-huge-count-kept" (unchanged "hugeK")
    , runCheck "negative-malformed-ident-kept" malformedUnchanged
    , do ok <- lintCheck
         runCheck "positive-lint-clean-in-out" ok
    ]
  if and results then exitSuccess else exitFailure
