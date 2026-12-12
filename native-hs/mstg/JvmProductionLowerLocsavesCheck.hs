-- SPDX-License-Identifier: Apache-2.0
-- | Triad for saved locals across continuations in 'JvmProductionLower'
-- (slot locsaves):
-- (R) regression: a word field bound by an outer case is used after a
-- nested non-tail case (a second suspension over restored locals);
-- (+) a word field and a word-expression binder survive one nested
-- word-case suspension; (-) a word field whose constructor binder is
-- shadowed by a word thunk (base not saved) refuses fail-closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionLowerLocsavesCheck.hs (not run this wave).
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "tu"; modName = "LocSaves"

top :: String -> String -> String -> MstgIdent
top m ns n = MstgIdent (Just unitName) (Just m) ns n Nothing Nothing

binder :: String -> [String] -> MstgBinder
binder n reps = MstgBinder (top modName "v" n) (map MstgRep reps) Nothing

locOf :: String -> MstgIdent
locOf n = top modName "v" n

mkT, mkTop, gTop :: MstgIdent
mkT = top modName "d" "MkT"; mkTop = top modName "v" "mk"; gTop = top modName "v" "g"

mkMod :: [MstgBind] -> MstgModule
mkMod binds = MstgModule
  { mstgUnit = unitName, mstgName = modName
  , mstgTarget = "jvm25", mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon mkT (top modName "t" "T") 1 1
                      (FieldReps [MstgRep "word"])]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False binds] }

fun :: String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
fun name args body resReps = MstgBind (binder name [])
  (MClosure "reentrant" "" [] args body (Just (map MstgRep resReps)) Nothing)

xB, boxB, yB :: MstgBinder
xB = binder "x" ["int"]; boxB = binder "box" ["lifted"]; yB = binder "y" ["int"]

mkBind, gBind :: MstgBind
mkBind = fun "mk" [xB] (MCon mkT [MVarArg (locOf "x")]) ["lifted"]
gBind = fun "g" [xB] (MVar (locOf "x")) ["int"]

addFF2 :: MstgExpr
addFF2 = MOp (MPrimOp "+#") [MVarArg (locOf "f"), MVarArg (locOf "f2")]
  [MstgRep "int"] Nothing

-- Nested reference case on (mk y): suspends over the outer arm env
-- (word field f), then again over the restored env in caseR.
nestedRefCase :: MstgExpr
nestedRefCase = MCase (MApp mkTop [MVarArg (locOf "y")])
  (binder "scr2" ["lifted"]) MPolyAlt
  [MstgAlt (MDataAlt mkT) [binder "f2" ["word"]] addFF2]

outerCase :: MstgExpr -> MstgExpr
outerCase armBody = MCase (MVar (locOf "box")) (binder "scr" ["lifted"])
  MPolyAlt [MstgAlt (MDataAlt mkT) [binder "f" ["word"]] armBody]

regressionBind :: MstgBind
regressionBind = fun "outerR" [boxB, yB] (outerCase nestedRefCase) ["int"]

-- One word-case suspension inside the arm; wb is LWExpr (MVar y).
nestedWordCase :: MstgExpr
nestedWordCase = MCase (MApp gTop [MVarArg (locOf "y")])
  (binder "wscr" ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MVar (locOf "f"))
  , MstgAlt MDefaultAlt []
      (MOp (MPrimOp "+#") [MVarArg (locOf "f"), MVarArg (locOf "wb")]
        [MstgRep "int"] Nothing) ]

positiveBind :: MstgBind
positiveBind = fun "outerP" [boxB, yB]
  (outerCase (MCase (MVar (locOf "y")) (binder "wb" ["int"])
    (MPrimAlt (MstgRep "int"))
    [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] nestedWordCase
    , MstgAlt MDefaultAlt [] nestedWordCase ])) ["int"]

-- Shadow the constructor binder scr (same identity) with a word
-- thunk, so the word-field base slot is not a saved reference.
negativeBind :: MstgBind
negativeBind = fun "outerN" [boxB, yB]
  (outerCase (MLet False
    [MstgBind (binder "scr" ["int"]) (MThunk (MLit (NumberLit "int" "3")))]
    nestedRefCase)) ["int"]

okArchive :: [MstgBind] -> Bool
okArchive binds = case lowerProductionArchive [mkMod binds] of
  Right (classes, jar) -> not (null classes) && BS.length jar > 0
  Left _ -> False

main :: IO ()
main = do
  unless (okArchive [mkBind, gBind, regressionBind]) $
    fail "R nested-continuation word field archive"
  unless (okArchive [mkBind, gBind, positiveBind]) $
    fail "+ single-suspension field/expr archive"
  case lowerProductionArchive [mkMod [mkBind, gBind, negativeBind]] of
    Left why -> unless ("word field base not saved" `isInfixOf` why) $
      fail ("- refusal lacks needle: " ++ why)
    Right _ -> fail "- shadowed field base unexpectedly accepted"
  putStrLn "JvmProductionLowerLocsavesCheck: ok"
  where
    fail msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
