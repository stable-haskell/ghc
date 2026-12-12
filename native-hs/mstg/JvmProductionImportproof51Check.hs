-- SPDX-License-Identifier: Apache-2.0
-- Triad for the CalImport branch of the dead-end tail-call guard in
-- JvmProductionLower.exactCall: a saturated archive-only polymorphic
-- error import (dead_end external, archive row omits result reps)
-- may be tail-called from word/multi/void callers under the
-- deadEndReturn fault guard; every fabricated, duplicated,
-- misdeclared, shadowed or arity-mismatched hint refuses.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import qualified LinkMetadata as LM
import JvmProductionLower (lowerProductionArchiveWith, lowerProductionProgram)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

top :: String -> String -> String -> String -> MstgIdent
top u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: String -> String -> String -> String -> [String] -> MstgBinder
binder u m ns n reps = MstgBinder (top u m ns n) (map MstgRep reps) Nothing
errId, dId, sId, xId :: MstgIdent
errId = top "ghc-internal" "GHC.Internal.Err" "v" "error"
dId = loc "d" 1; sId = loc "s" 2; xId = loc "x" 3
dB, sB :: MstgBinder
dB = MstgBinder dId [MstgRep "lifted"] Nothing
sB = MstgBinder sId [MstgRep "lifted"] Nothing
var :: MstgIdent -> MstgArg
var = MVarArg
app2, app1, app3 :: MstgExpr
app2 = MApp errId [var dId, var sId]
app1 = MApp errId [var dId]
app3 = MApp errId [var dId, var sId, var dId]
callerBind :: String -> [String] -> MstgExpr -> MstgBind
callerBind n reps body = MstgBind (binder "main" "Main" "v" n [])
  (MClosure "reentrant" "" [] [dB, sB] body (Just (map MstgRep reps)) Nothing)
modWith :: [MstgExternal] -> [MstgBind] -> MstgModule
modWith exts binds = MstgModule
  { mstgUnit = "main", mstgName = "Main", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = exts
  , mstgItems = [MBindGroup False binds] }
callMod :: [MstgExternal] -> [String] -> MstgExpr -> MstgModule
callMod exts reps body = modWith exts [callerBind "f" reps body]
errIdent :: LM.Identity
errIdent = LM.Identity
  { LM.identEntity = "binding", LM.identUnit = "ghc-internal"
  , LM.identModule = "GHC.Internal.Err", LM.identName = "error"
  , LM.identNs = "v", LM.identOrd = Nothing, LM.identParent = Nothing }
manifestFor :: Maybe [String] -> LM.Manifest
manifestFor res = LM.Manifest
  { LM.manifestUnit = "ghc-internal"
  , LM.manifestModule = "GHC.Internal.Err"
  , LM.manifestClass = "hs/ghc-internal/GHC/Internal/Err"
  , LM.manifestBindings = [LM.Binding
      { LM.bindingId = errIdent, LM.bindingRefs = []
      , LM.bindingKind = LM.KindFunction, LM.bindingLabel = Just 0
      , LM.bindingArity = Just 2
      , LM.bindingArgReps = Just ["lifted", "lifted"]
      , LM.bindingResultReps = res, LM.bindingBytes = Nothing
      , LM.bindingRefusal = Nothing }]
  , LM.manifestImports = [], LM.manifestStatics = []
  , LM.manifestConstructors = [], LM.manifestStaticDefs = [] }
extFor :: Integer -> String -> Maybe [String] -> Maybe Bool -> MstgExternal
extFor arity lf reps dead =
  MstgExternal errId arity lf "other" (fmap (map MstgRep) reps) dead
goodExt :: MstgExternal
goodExt = extFor 2 "function" (Just ["lifted"]) (Just True)
type Out = Either String ([(String, BS.ByteString)], BS.ByteString)
run :: Maybe [String] -> MstgModule -> Out
run res m = lowerProductionArchiveWith [manifestFor res] [m]
ok :: Out -> Bool
ok (Right (classes, jar)) = not (null classes) && BS.take 4 jar == BS.pack [80, 75, 3, 4]
ok (Left _) = False
errHas :: String -> Out -> Bool
errHas needle (Left why) = needle `isInfixOf` why
errHas _ (Right _) = False
shapeMsg :: String
shapeMsg = "result shape mismatch in tail call"
shadowBody :: MstgExpr
shadowBody = MLet False
  [MstgBind (MstgBinder errId [] Nothing)
     (MClosure "reentrant" "" [] [dB, sB] (MVar dId)
        (Just [MstgRep "lifted"]) Nothing)]
  app2
-- Linked-sibling regression (existing linkedDeadEnd path, cf.
-- JvmProductionDeadendproofCheck): cross-module dead-end callee
-- tail-called from a word caller with no archive.
libId, mainId :: String
libId = "ImportproofLib"; mainId = "ImportproofMain"
topFor :: String -> String -> MstgIdent
topFor m n = MstgIdent (Just "main") (Just m) "v" n Nothing Nothing
xB :: MstgBinder
xB = MstgBinder xId [MstgRep "int"] Nothing
boomX :: MstgBind
boomX = MstgBind (MstgBinder (topFor libId "boomx") [] Nothing)
  (MClosure "reentrant" "current" [] [dB, sB]
     (MApp (topFor libId "boomx") [var dId, var sId])
     (Just [MstgRep "lifted"]) (Just True))
copyX :: MstgBind
copyX = MstgBind (MstgBinder (topFor mainId "copyx") [] Nothing)
  (MClosure "reentrant" "current" [] [dB, sB]
     (MApp (topFor libId "boomx") [var dId, var sId])
     (Just [MstgRep "int"]) Nothing)
entryBind :: MstgBind
entryBind = MstgBind (MstgBinder (topFor mainId "entry") [] Nothing)
  (MClosure "reentrant" "current" [] [xB]
     (MOp (MPrimOp "+#") [var xId, MLitArg (NumberLit "int" "1")]
        [MstgRep "int"] Nothing)
     (Just [MstgRep "int"]) Nothing)
libMod, mainMod :: MstgModule
libMod = (modWith [] [boomX]) { mstgName = libId }
mainMod = (modWith [] [copyX, entryBind]) { mstgName = mainId }
linkedProg :: Either String a -> Bool
linkedProg = either (const False) (const True)
checks :: [(String, Bool)]
checks =
  [ ("R+word-import-deadend", ok (run Nothing (callMod [goodExt] ["int"] app2)))
  , ("+void-import-deadend", ok (run Nothing (callMod [goodExt] [] app2)))
  , ("+multi-import-deadend", ok (run Nothing (callMod [goodExt] ["int", "int"] app2)))
  , ("+agree-reps-import", ok (run (Just ["lifted"]) (callMod [goodExt] ["int"] app2)))
  , ("+exact-shape-control", ok (run (Just ["lifted"]) (callMod [goodExt] ["lifted"] app2)))
  , ("+linked-sibling-regression",
      linkedProg (lowerProductionProgram [libMod, mainMod] (mainId ++ ".entry")))
  , ("-missing-external-reps", errHas shapeMsg (run Nothing
      (callMod [extFor 2 "function" Nothing (Just True)] ["int"] app2)))
  , ("-malformed-external-details", errHas shapeMsg (run Nothing
      (callMod [MstgExternal errId 2 "function" "constructor"
        (Just [MstgRep "lifted"]) (Just True)] ["int"] app2)))
  , ("-unknown-archive-unboxed-external", errHas shapeMsg (run Nothing
      (callMod [extFor 2 "function" (Just ["word"]) (Just True)] ["int"] app2)))
  , ("-absent-marker", errHas shapeMsg (run Nothing (callMod [extFor 2 "function" (Just ["lifted"]) Nothing] ["int"] app2)))
  , ("-false-marker", errHas shapeMsg (run Nothing (callMod [extFor 2 "function" (Just ["lifted"]) (Just False)] ["int"] app2)))
  , ("-duplicate-external", errHas shapeMsg (run Nothing (callMod [goodExt, goodExt] ["int"] app2)))
  , ("-thunk-lf", errHas shapeMsg (run Nothing (callMod [extFor 2 "thunk" (Just ["lifted"]) (Just True)] ["int"] app2)))
  , ("-external-arity-mismatch", errHas shapeMsg (run Nothing (callMod [extFor 3 "function" (Just ["lifted"]) (Just True)] ["int"] app2)))
  , ("-reps-conflict", errHas shapeMsg (run (Just ["int"]) (callMod [goodExt] ["int", "int"] app2)))
  , ("-unknown-external", errHas shapeMsg (run Nothing (callMod [] ["int"] app2)))
  , ("-partial-application", errHas "underapplied call" (run Nothing (callMod [goodExt] ["int"] app1)))
  , ("-oversaturated", errHas "arity mismatch calling" (run Nothing (callMod [goodExt] ["int"] app3)))
  , ("-shadowed-local", not (ok (run Nothing (callMod [goodExt] ["int"] shadowBody))))
  ]
main :: IO ()
main = do
  let failures = [n | (n, okv) <- checks, not okv]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionImportproof51Check ok=" ++ show (length checks))
