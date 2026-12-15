-- SPDX-License-Identifier: Apache-2.0
-- | Triad for result-reps inference in 'JvmProductionLower'
-- (g37-result37, through the public 'lowerProductionProgram'):
-- (R) omitted-rep @MApp@\/@MVar@ tails, a polymorphic-shift @MOp@,
-- a @bignat@ literal, and disagreeing case-alt reps all refuse with
-- "uninferrable result reps" instead of the pre-fix guessed
-- @lifted@\/@int@ planning; (+) signature-fixed primops with omitted
-- reps (@+#@, @plusWord#@), an explicit-@word@ @MOp@, and an @int@
-- literal plan and lower; (-) a bogus explicit rep refuses by name.
-- Binder-rep inference (a69): (R) a case-alt binder tail
-- @MVar n@ with @n : int@ (the @repr (I# n) = n@ wrapper shape)
-- refused before the scoped binder-rep environment existed;
-- (+) closure-formal, alt-binder (@int@\/@word64@\/unanimous),
-- and nested-case @MVar@ tails infer and lower.  The alt positives
-- are valid @MAlgAlt@ boxed deconstructions (@I#@ for @int@,
-- @W64#@ for @word64@, each with its own declared constructor row
-- matching its binder rep), not @MMultiAlt@ over a lifted variable;
-- (-) void, empty,
-- multi-rep, and non-physical alt binders, let\/case\/alt shadowing
-- of a formal, mixed-alt reps, and an @MApp@ tail to a formal all
-- still refuse as uninferrable.
-- The probe is a satellite closure with omitted type reps (not a
-- thunk: a top-level thunk is a CAF candidate and would refuse
-- unlifted results before inference is exercised).
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionResultrepsCheck.hs.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import MstgAst
import JvmProductionLower (lowerProductionProgram)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

ident :: String -> MstgIdent
ident n = MstgIdent Nothing Nothing "v" n Nothing Nothing

binder :: String -> MstgBinder
binder n = MstgBinder (ident n) [] Nothing

rbinder :: String -> [String] -> MstgBinder
rbinder n reps = MstgBinder (ident n) (map MstgRep reps) Nothing

num :: String -> String -> MstgArg
num r v = MLitArg (NumberLit r v)

xId :: MstgIdent
xId = ident "x"

top :: String -> MstgBinder
top n = MstgBinder (MstgIdent (Just "g37r37") (Just "G37R37") "v" n Nothing Nothing)
  [MstgRep "lifted"] Nothing

entryBind :: MstgBind
entryBind = MstgBind (top "main")
  (MClosure "reentrant" "current" []
     [MstgBinder xId [MstgRep "int"] Nothing]
     (MOp (MPrimOp "+#") [MVarArg xId, MVarArg xId] [MstgRep "int"] Nothing)
     (Just [MstgRep "int"]) Nothing)

-- | Satellite closure with omitted type reps: exercises
-- 'planResultReps' inference without the top-level CAF gate.
probeBind :: MstgExpr -> MstgBind
probeBind e = MstgBind (top "probe")
  (MClosure "reentrant" "current" []
     [MstgBinder xId [MstgRep "int"] Nothing] e Nothing Nothing)

mkMod :: MstgExpr -> MstgModule
mkMod e = MstgModule "g37r37" "G37R37" "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False [entryBind, probeBind e]]

dId, eId :: MstgIdent
dId = ident "d"
eId = ident "e"

-- | Satellite closure over lifted formals @d@ (and @e@, the nested
-- case scrutinee) with omitted type reps: the case scrutinees for
-- alt-binder shapes.
probeBindD :: MstgExpr -> MstgBind
probeBindD e = MstgBind (top "probe")
  (MClosure "reentrant" "current" []
     [rbinder "d" ["lifted"], rbinder "e" ["lifted"]] e Nothing Nothing)

mkModD :: MstgExpr -> MstgModule
mkModD e = MstgModule "g37r37" "G37R37" "jvm25" "3.0" []
  [] [intBoxCon, word64BoxCon]
  [MstgTyCon intTyId [(conIId, 1)], MstgTyCon word64TyId [(conW64Id, 1)]] []
  [MBindGroup False [entryBind, probeBindD e]]

intTyId, word64TyId :: MstgIdent
intTyId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "t" "Int" Nothing Nothing
word64TyId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Word")
  "t" "Word64" Nothing Nothing

conIId, conW64Id :: MstgIdent
conIId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "I#" Nothing Nothing
conW64Id = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Word")
  "d" "W64#" Nothing Nothing

-- | Declared constructor rows matching the real boxed deconstructions:
-- @Int = I# Int#@ (field @int@) and @Word64 = W64# Word64#@ (field
-- @word64@), so each alt binder's rep is its own constructor's field.
intBoxCon, word64BoxCon :: MstgDataCon
intBoxCon = MstgDataCon conIId intTyId 1 1 (FieldReps [MstgRep "int"])
word64BoxCon = MstgDataCon conW64Id word64TyId 1 1
  (FieldReps [MstgRep "word64"])

-- | @case d of I# n -> n@ (@MAlgAlt@ over boxed @Int@) with the alt
-- binder carrying @reps@.
altVarI :: String -> [String] -> MstgExpr
altVarI n reps = MCase (MVar dId) (rbinder "s" ["lifted"]) (MAlgAlt intTyId)
  [MstgAlt (MDataAlt conIId) [rbinder n reps] (MVar (ident n))]

-- | @case d of W64# w -> w@ (@MAlgAlt@ over boxed @Word64@).
altVarW :: String -> [String] -> MstgExpr
altVarW n reps = MCase (MVar dId) (rbinder "s" ["lifted"])
  (MAlgAlt word64TyId)
  [MstgAlt (MDataAlt conW64Id) [rbinder n reps] (MVar (ident n))]

conI :: MstgExpr
conI = MCon (MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
        "d" "I#" Nothing Nothing) [num "int" "3"]

caseDis :: MstgExpr
caseDis = MCase (MVar (ident "s")) (binder "s") MPolyAlt
  [ MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "1"))
  , MstgAlt MDefaultAlt [] conI ]

bodyApp, bodyVar, bodyShift, bodyBignat, bodyCaseDis :: MstgExpr
bodyApp = MApp (ident "f") [num "int" "1"]
bodyVar = MVar (ident "y")
bodyShift = MOp (MPrimOp "uncheckedShiftL#")
  [num "int" "1", num "int" "1"] [] Nothing
bodyBignat = MLit (NumberLit "bignat" "7")
bodyCaseDis = caseDis

bodyBadRep, bodyWordOp, bodyWordExpl, bodyIntOp, bodyIntLit :: MstgExpr
bodyBadRep = MOp (MPrimOp "plusWord#")
  [num "word" "1", num "word" "2"] [MstgRep "bogus"] Nothing
bodyWordOp = MOp (MPrimOp "plusWord#")
  [num "word" "1", num "word" "2"] [] Nothing
bodyWordExpl = MOp (MPrimOp "plusWord#")
  [num "word" "1", num "word" "2"] [MstgRep "word"] Nothing
bodyIntOp = MOp (MPrimOp "+#") [num "int" "1", num "int" "2"] [] Nothing
bodyIntLit = MLit (NumberLit "int" "7")

-- Binder-rep inference bodies (a69). The regression is the
-- @repr (I# n) = n@ wrapper shape: an alt binder tail @MVar n@.
bodyAltInt, bodyAltWord64, bodyAltVoid, bodyAltEmpty :: MstgExpr
bodyAltInt = altVarI "n" ["int"]
bodyAltWord64 = altVarW "w" ["word64"]
bodyAltVoid = altVarI "n" ["void"]
bodyAltEmpty = altVarI "n" []

bodyAltBogus, bodyAltMulti, bodyMixedVar :: MstgExpr
bodyAltBogus = altVarI "n" ["bogus"]
bodyAltMulti = altVarI "n" ["int", "lifted"]
bodyMixedVar = MCase (MVar dId) (binder "s") (MMultiAlt 1)
  [ MstgAlt (MDataAlt conIId) [rbinder "n" ["int"]] (MVar (ident "n"))
  , MstgAlt (MDataAlt conIId) [rbinder "w" ["word"]] (MVar (ident "w")) ]

bodyAltUnanimous, bodyNestedVar :: MstgExpr
bodyAltUnanimous = MCase (MVar dId) (rbinder "s" ["lifted"])
  (MAlgAlt intTyId)
  [ MstgAlt (MDataAlt conIId) [rbinder "n" ["int"]] (MVar (ident "n"))
  , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "1")) ]
bodyNestedVar = MCase (MVar dId) (rbinder "s" ["lifted"]) (MAlgAlt intTyId)
  [ MstgAlt (MDataAlt conIId) [rbinder "n" ["int"]]
      (MCase (MVar eId) (rbinder "t" ["lifted"]) (MAlgAlt word64TyId)
        [ MstgAlt (MDataAlt conW64Id) [rbinder "w" ["word64"]]
            (MVar (ident "w")) ]) ]

-- Shadowing / formal bodies run under 'probeBind' (formal @x : int@).
bodyFormalVar, bodyLetShadow, bodyAltShadow :: MstgExpr
bodyFormalVar = MVar xId
bodyLetShadow = MLet False
  [MstgBind (rbinder "x" ["lifted"]) (MThunk (MLit (NumberLit "int" "1")))]
  (MVar xId)
bodyAltShadow = MCase (MVar xId) (binder "s") (MMultiAlt 1)
  [MstgAlt (MDataAlt conIId) [rbinder "x" []] (MVar xId)]

bodyScrutShadow, bodyAppFormal :: MstgExpr
bodyScrutShadow = MCase (MVar xId) (binder "x") (MMultiAlt 1)
  [MstgAlt MDefaultAlt [] (MVar xId)]
bodyAppFormal = MApp xId [num "int" "1"]

run :: MstgExpr -> Either String ()
run e = case lowerProductionProgram [mkMod e] "G37R37.main" of
  Left why -> Left why
  Right _ -> Right ()

runD :: MstgExpr -> Either String ()
runD e = case lowerProductionProgram [mkModD e] "G37R37.main" of
  Left why -> Left why
  Right _ -> Right ()

isRight :: Either String () -> Bool
isRight (Right ()) = True
isRight (Left _) = False

leftHas :: String -> Either String () -> Bool
leftHas needle (Left why) = needle `isInfixOf` why
leftHas _ (Right ()) = False

-- Both are word-bank values. Choosing either spelling based on the
-- order of a malformed parameter list would let this through.
duplicateFormals :: Bool
duplicateFormals = case lowerProductionProgram [bad] "G37R37.main" of
  Left why -> "duplicate result-scope binder" `isInfixOf` why
  Right _ -> False
  where
    bad = (mkMod bodyFormalVar) {mstgItems = [MBindGroup False [entryBind, dupe]]}
    dupe = MstgBind (top "probe")
      (MClosure "reentrant" "current" []
         [rbinder "x" ["int"], rbinder "x" ["word"]] (MVar (ident "x")) Nothing Nothing)

checks :: [(String, Bool)]
checks =
  [ ("R-app-uninferrable", uninf bodyApp)
  , ("R-var-uninferrable", uninf bodyVar)
  , ("R-shift-uninferrable", uninf bodyShift)
  , ("R-bignat-uninferrable", uninf bodyBignat)
  , ("R-casedis-uninferrable", uninf bodyCaseDis)
  , ("+wordop-omitted", isRight (run bodyWordOp))
  , ("+wordexpl-explicit", isRight (run bodyWordExpl))
  , ("+intop-omitted", isRight (run bodyIntOp))
  , ("+intlit", isRight (run bodyIntLit))
  , ("-bogus-explicit-rep",
      leftHas "unsupported rep bogus" (run bodyBadRep))
  , ("-duplicate-formals", duplicateFormals)
  , ("R-altbinder-int", isRight (runD bodyAltInt))
  , ("+formal-var-int", isRight (run bodyFormalVar))
  , ("+altbinder-word64", isRight (runD bodyAltWord64))
  , ("+alt-unanimous-var-lit", isRight (runD bodyAltUnanimous))
  , ("+nested-altbinder-word64", isRight (runD bodyNestedVar))
  , ("-altbinder-void", uninfD bodyAltVoid)
  , ("-altbinder-empty", uninfD bodyAltEmpty)
  , ("-altbinder-bogus", uninfD bodyAltBogus)
  , ("-altbinder-multi", uninfD bodyAltMulti)
  , ("-altmixed-var-reps", uninfD bodyMixedVar)
  , ("-let-shadow-formal", uninf bodyLetShadow)
  , ("-alt-shadow-formal", uninf bodyAltShadow)
  , ("-scrut-shadow-formal", uninf bodyScrutShadow)
  , ("-app-tail-formal-callee", uninf bodyAppFormal)
  ]
  where
    uninf e = leftHas "uninferrable result reps" (run e)
    uninfD e = leftHas "uninferrable result reps" (runD e)

main :: IO ()
main = do
  let failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\name -> hPutStrLn stderr ("FAIL " ++ name)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionResultrepsCheck ok=" ++ show (length checks))
