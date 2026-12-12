-- SPDX-License-Identifier: Apache-2.0
-- | Triad for result-reps inference in 'JvmProductionLower'
-- (g37-result37, through the public 'lowerProductionProgram'):
-- (R) omitted-rep @MApp@\/@MVar@ tails, a polymorphic-shift @MOp@,
-- a @bignat@ literal, and disagreeing case-alt reps all refuse with
-- "uninferrable result reps" instead of the pre-fix guessed
-- @lifted@\/@int@ planning; (+) signature-fixed primops with omitted
-- reps (@+#@, @plusWord#@), an explicit-@word@ @MOp@, and an @int@
-- literal plan and lower; (-) a bogus explicit rep refuses by name.
-- The probe is a satellite closure with omitted type reps (not a
-- thunk: a top-level thunk is a CAF candidate and would refuse
-- unlifted results before inference is exercised).
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionResultrepsCheck.hs (not run this wave).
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

run :: MstgExpr -> Either String ()
run e = case lowerProductionProgram [mkMod e] "G37R37.main" of
  Left why -> Left why
  Right _ -> Right ()

isRight :: Either String () -> Bool
isRight (Right ()) = True
isRight (Left _) = False

leftHas :: String -> Either String () -> Bool
leftHas needle (Left why) = needle `isInfixOf` why
leftHas _ (Right ()) = False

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
  ]
  where
    uninf e = leftHas "uninferrable result reps" (run e)

main :: IO ()
main = do
  let failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\name -> hPutStrLn stderr ("FAIL " ++ name)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionResultrepsCheck ok=" ++ show (length checks))
