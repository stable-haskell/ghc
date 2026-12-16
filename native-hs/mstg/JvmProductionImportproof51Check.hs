-- SPDX-License-Identifier: Apache-2.0
-- Triad for the CalImport branch of the dead-end tail-call guard in
-- JvmProductionLower.exactCall: a saturated archive-only polymorphic
-- error import (dead_end external, archive row omits result reps)
-- may be tail-called from word/multi/void callers under the
-- deadEndReturn fault guard; every fabricated, duplicated,
-- misdeclared, shadowed or arity-mismatched hint refuses. The same
-- triad covers Err undefined/error, whose importing external is
-- @0 absent other [lifted] Nothing@ while the manifest row (arity
-- 1/2, lifted args/result) fixes saturation.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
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
errId, undefId, otherErrId, dId, sId, xId :: MstgIdent
errId = top "ghc-internal" "GHC.Internal.Err" "v" "error"
undefId = top "ghc-internal" "GHC.Internal.Err" "v" "undefined"
otherErrId = top "ghc-internal" "GHC.Internal.Err" "v" "errorWithoutStackTrace"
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
undefApp1, undefApp2, otherApp1 :: MstgExpr
undefApp1 = MApp undefId [var dId]
undefApp2 = MApp undefId [var dId, var sId]
otherApp1 = MApp otherErrId [var dId]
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
manifestBinding :: String -> Int -> [String] -> Maybe [String] -> LM.Manifest
manifestBinding name arity argReps res = LM.Manifest
  { LM.manifestUnit = "ghc-internal"
  , LM.manifestModule = "GHC.Internal.Err"
  , LM.manifestClass = "hs/ghc-internal/GHC/Internal/Err"
  , LM.manifestBindings = [LM.Binding
      { LM.bindingId = LM.Identity
          { LM.identEntity = "binding", LM.identUnit = "ghc-internal"
          , LM.identModule = "GHC.Internal.Err", LM.identName = name
          , LM.identNs = "v", LM.identOrd = Nothing, LM.identParent = Nothing }
      , LM.bindingRefs = []
      , LM.bindingKind = LM.KindFunction, LM.bindingLabel = Just 0
      , LM.bindingArity = Just arity
      , LM.bindingArgReps = Just argReps
      , LM.bindingResultReps = res, LM.bindingBytes = Nothing
      , LM.bindingRefusal = Nothing }]
  , LM.manifestImports = [], LM.manifestStatics = []
  , LM.manifestConstructors = [], LM.manifestStaticDefs = [] }
manifestFor :: Maybe [String] -> LM.Manifest
manifestFor res = manifestBinding "error" 2 ["lifted", "lifted"] res
extFor :: Integer -> String -> Maybe [String] -> Maybe Bool -> MstgExternal
extFor arity lf reps dead =
  MstgExternal errId arity lf "other" (fmap (map MstgRep) reps) dead
goodExt :: MstgExternal
goodExt = extFor 2 "function" (Just ["lifted"]) (Just True)
-- | Exact importing-module shape for Err undefined/error: arity 0,
-- absent LF, lifted result, no dead-end key (the case53 regression).
absent0For :: MstgIdent -> MstgExternal
absent0For i = MstgExternal i 0 "absent" "other" (Just [MstgRep "lifted"]) Nothing
absent0Err, absent0Undef, absent0Other :: MstgExternal
absent0Err = absent0For errId
absent0Undef = absent0For undefId
absent0Other = absent0For otherErrId
type Out = Either String ([(String, BS.ByteString)], BS.ByteString)
runWith :: LM.Manifest -> MstgModule -> Out
runWith man m = lowerProductionArchiveWith [man] [m]
run :: Maybe [String] -> MstgModule -> Out
run res m = runWith (manifestFor res) m
runUndef :: LM.Manifest -> MstgModule -> Out
runUndef = runWith
ok :: Out -> Bool
ok (Right (classes, jar)) = not (null classes) && BS.take 4 jar == BS.pack [80, 75, 3, 4]
ok (Left _) = False
errHas :: String -> Out -> Bool
errHas needle (Left why) = needle `isInfixOf` why
errHas _ (Right _) = False
-- See Note [Oversaturated known calls]. With a known lifted result,
-- surplus arguments must go through an explicit Haskell apply frame.
-- A word result cannot be applied. Keep that refusal separate from
-- the legacy unknown-result case.
hasSurplusFrame :: Out -> Bool
hasSurplusFrame (Left _) = False
hasSurplusFrame out@(Right (classes, _)) =
  ok out && any (BS.isInfixOf (BC.pack "ghcjvm/rts/ApplyFrame") . snd) classes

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
  -- Err undefined/error absent0 triad (case53): manifest row fixes
  -- saturation (error arity 2, undefined arity 1, all lifted).
  , ("R+err-absent0-word", ok (run (Just ["lifted"]) (callMod [absent0Err] ["int"] app2)))
  , ("+err-absent0-void", ok (run (Just ["lifted"]) (callMod [absent0Err] [] app2)))
  , ("+err-absent0-multi", ok (run (Just ["lifted"]) (callMod [absent0Err] ["int", "int"] app2)))
  , ("+undef-absent0-word", ok (runUndef (manifestBinding "undefined" 1 ["lifted"] (Just ["lifted"])) (callMod [absent0Undef] ["int"] undefApp1)))
  , ("+undef-absent0-void", ok (runUndef (manifestBinding "undefined" 1 ["lifted"] (Just ["lifted"])) (callMod [absent0Undef] [] undefApp1)))
  , ("-err-absent1-spoofed-arity", errHas shapeMsg (run (Just ["lifted"]) (callMod [extFor 1 "absent" (Just ["lifted"]) Nothing] ["int"] app2)))
  , ("-err-absent0-word-reps", errHas shapeMsg (run (Just ["lifted"]) (callMod [extFor 0 "absent" (Just ["word"]) Nothing] ["int"] app2)))
  , ("-err-absent0-function-lf", errHas shapeMsg (run (Just ["lifted"]) (callMod [extFor 0 "function" (Just ["lifted"]) Nothing] ["int"] app2)))
  , ("-err-absent0-duplicate", errHas shapeMsg (run (Just ["lifted"]) (callMod [absent0Err, absent0Err] ["int"] app2)))
  , ("-err-absent0-res-conflict", errHas shapeMsg (run (Just ["int"]) (callMod [absent0Err] ["int", "int"] app2)))
  , ("-err-absent0-row-arity3", errHas "underapplied call" (runWith (manifestBinding "error" 3 ["lifted", "lifted", "lifted"] (Just ["lifted"])) (callMod [absent0Err] ["int"] app2)))
  , ("-err-absent0-partial", errHas "underapplied call" (run (Just ["lifted"]) (callMod [absent0Err] ["int"] app1)))
  , ("+err-absent0-surplus-frame", hasSurplusFrame
      (run (Just ["lifted"]) (callMod [absent0Err] ["int"] app3)))
  , ("-err-absent0-oversaturated-word", errHas "arity mismatch calling"
      (run (Just ["int"]) (callMod [absent0Err] ["int"] app3)))
  , ("-undef-absent0-row-arity2", errHas shapeMsg (runUndef (manifestBinding "undefined" 2 ["lifted", "lifted"] (Just ["lifted"])) (callMod [absent0Undef] ["int"] undefApp2)))
  , ("-other-err-absent0-name", errHas shapeMsg (runWith (manifestBinding "errorWithoutStackTrace" 1 ["lifted"] (Just ["lifted"])) (callMod [absent0Other] ["int"] otherApp1)))
  , ("-err-absent0-shadowed", not (ok (run (Just ["lifted"]) (callMod [absent0Err] ["int"] shadowBody))))
  ]
main :: IO ()
main = do
  let failures = [n | (n, okv) <- checks, not okv]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionImportproof51Check ok=" ++ show (length checks))
