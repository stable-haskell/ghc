-- SPDX-License-Identifier: Apache-2.0
-- A saturated non-returning error worker may be called at different
-- result representations. Ordinary callees still require exact shapes.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import MstgAst
import JvmProductionLower (ProductionLink (..), lowerProductionProgram)
import qualified LinkMetadata as LM
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, mainMod, libMod :: String
unitName = "main"; mainMod = "DeadendproofMain"; libMod = "DeadendproofLib"
entryName :: String
entryName = mainMod ++ ".entry"
topFor :: String -> String -> MstgIdent
topFor m n = MstgIdent (Just unitName) (Just m) "v" n Nothing Nothing
top :: String -> MstgIdent
top = topFor mainMod
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
xId, yId, sId :: MstgIdent
xId = loc "x" 1; yId = loc "y" 2; sId = loc "s" 3
binder :: MstgIdent -> String -> MstgBinder
binder i r = MstgBinder i [MstgRep r] Nothing
var :: MstgIdent -> MstgArg
var = MVarArg
iiArgs :: [MstgBinder]
iiArgs = [binder xId "int", binder yId "int"]
xy :: [MstgArg]
xy = [var xId, var yId]
-- | Reentrant closure with explicit dead-end marker and nominal
-- @[lifted]@ result (the genuine @$wlvl1@ shape).
closureBind :: (String -> MstgIdent) -> String -> [MstgBinder]
            -> MstgExpr -> [String] -> Maybe Bool -> MstgBind
closureBind topN n binders body reps dead =
  MstgBind (MstgBinder (topN n) [] Nothing)
    (MClosure "reentrant" "current" [] binders body
       (Just (map MstgRep reps)) dead)
-- | Dead-end worker: self-loop body, never returns a value.
boom :: Maybe Bool -> MstgBind
boom dead = closureBind top "boom" iiArgs
  (MApp (top "boom") xy) ["lifted"] dead
boomX :: MstgBind
boomX = closureBind (topFor libMod) "boomx" iiArgs
  (MApp (topFor libMod "boomx") xy) ["lifted"] (Just True)
caller :: String -> [MstgBinder] -> MstgIdent -> [MstgArg] -> [String]
         -> MstgBind
caller n binders callee args reps = closureBind top n binders
  (MApp callee args) reps Nothing
copyV, copyW, copyM, copyP, copyLane, copyOver, copyAbsent, copyFalse :: MstgBind
copyV = caller "copyv" iiArgs (top "boom") xy []
copyW = caller "copyw" iiArgs (top "boom") xy ["int"]
copyM = caller "copym" iiArgs (top "boom") xy ["int", "int"]
copyP = caller "copyp" iiArgs (top "boom") [var xId] []
copyLane = caller "copylane" [binder sId "lifted", binder yId "int"]
  (top "boom") [var sId, var yId] []
copyOver = caller "copyover" iiArgs (top "boom") (xy ++ [var xId]) []
copyAbsent = caller "copyabsent" iiArgs (top "boomn") xy []
copyFalse = caller "copyfalse" iiArgs (top "boomf") xy []
boomN, boomF, voidLeaf, userVoid, copyX :: MstgBind
boomN = closureBind top "boomn" iiArgs (MApp (top "boomn") xy) ["lifted"] Nothing
boomF = closureBind top "boomf" iiArgs (MApp (top "boomf") xy) ["lifted"] (Just False)
voidLeaf = closureBind top "voidleaf" [binder xId "int"] (MApp (top "voidleaf") [var xId]) [] Nothing
userVoid = caller "uservoid" [binder xId "int"] (top "voidleaf") [var xId] []
copyX = caller "copyx" iiArgs (topFor libMod "boomx") xy []
entryBind :: MstgBind
entryBind = MstgBind (MstgBinder (top "entry") [] Nothing)
  (MClosure "reentrant" "current" [] [binder xId "int"]
     (MOp (MPrimOp "+#") [var xId, MLitArg (NumberLit "int" "1")]
        [MstgRep "int"] Nothing)
     (Just [MstgRep "int"]) Nothing)
mkMod :: String -> [MstgBind] -> MstgModule
mkMod m binds = MstgModule unitName m "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False binds]
runMods :: [MstgModule] -> Either String ProductionLink
runMods = (`lowerProductionProgram` entryName)
rowsOf :: Either String ProductionLink -> Either String [LM.Binding]
rowsOf (Left why) = Left why
rowsOf (Right link) = do
  manifests <- mapM (LM.decodeManifest . snd) (plManifests link)
  Right (concatMap LM.manifestBindings manifests)
rowOf :: String -> Either String [LM.Binding] -> Maybe LM.Binding
rowOf _ (Left _) = Nothing
rowOf n (Right rows) = case filter ((== n) . LM.identName . LM.bindingId) rows of
  (r : _) -> Just r
  [] -> Nothing
rowIs :: String -> [String] -> [String] -> Either String [LM.Binding] -> Bool
rowIs n argReps resReps rows = case rowOf n rows of
  Just r -> LM.bindingKind r == LM.KindFunction
    && LM.bindingArgReps r == Just argReps
    && LM.bindingResultReps r == Just resReps
  Nothing -> False
isRightE :: Either String a -> Bool
isRightE (Right _) = True
isRightE (Left _) = False
refuses :: String -> Either String ProductionLink -> Bool
refuses needle (Left why) = needle `isInfixOf` why
refuses _ (Right _) = False
progVoid, progWord, progMulti, progX, progCtl, progAbsent, progFalse, progPartial, progLane, progOver, progOverInt :: Either String ProductionLink
progVoid = runMods [mkMod mainMod [boom (Just True), copyV, entryBind]]
progWord = runMods [mkMod mainMod [boom (Just True), copyW, entryBind]]
progMulti = runMods [mkMod mainMod [boom (Just True), copyM, entryBind]]
progX = runMods [mkMod libMod [boomX], mkMod mainMod [copyX, entryBind]]
progCtl = runMods [mkMod mainMod [voidLeaf, userVoid, entryBind]]
progAbsent = runMods [mkMod mainMod [boomN, copyAbsent, entryBind]]
progFalse = runMods [mkMod mainMod [boomF, copyFalse, entryBind]]
progPartial = runMods [mkMod mainMod [boom (Just True), copyP, entryBind]]
progLane = runMods [mkMod mainMod [boom (Just True), copyLane, entryBind]]
progOver = runMods [mkMod mainMod [boom (Just True), copyOver, entryBind]]
-- A lifted result may be a function. GHC splits off the extra apply
-- before tail transfer. An Int# result cannot be applied that way.
progOverInt = runMods [mkMod mainMod
  [closureBind top "boom" iiArgs (MApp (top "boom") xy) ["int"] (Just True), copyOver, entryBind]]
shapeMsg :: String
shapeMsg = "result shape mismatch in tail call"
checks :: [(String, Bool)]
checks =
  [ ("R+void-caller-dead-end", isRightE progVoid
      && rowIs "boom" ["int", "int"] ["lifted"] (rowsOf progVoid)
      && rowIs "copyv" ["int", "int"] [] (rowsOf progVoid))
  , ("+word-caller-dead-end", isRightE progWord)
  , ("+multi-caller-dead-end", isRightE progMulti)
  , ("+sibling-import-dead-end", isRightE progX
      && rowIs "boomx" ["int", "int"] ["lifted"] (rowsOf progX))
  , ("+ordinary-exact-shape-control", isRightE progCtl)
  , ("-absent-marker", refuses shapeMsg progAbsent)
  , ("-false-marker", refuses shapeMsg progFalse)
  , ("-partial-application", refuses "underapplied call" progPartial)
  , ("-reference-at-word-formal",
      refuses "word argument is a reference" progLane)
  , ("+lifted-apply-after-call", isRightE progOver)
  , ("-oversaturated-unboxed", refuses "arity mismatch calling" progOverInt)
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionDeadendproofCheck ok=" ++ show (length checks))
