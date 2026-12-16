-- SPDX-License-Identifier: Apache-2.0
-- | Triad for a proven dead-end callee as an unboxed multi-value
-- scrutinee (@MMultiAlt@ over @( # ipv:int # )@, the @Main.i@ shape of
-- the real @StrictPats@ MSTG): @case undefined d of (#ipv:int#) -> ...@.
-- The scrutinee pre-check in 'lowerMultiSingleTail' formerly refused
-- the saturated dead-end call (@["lifted"]@ result vs @["int"]@
-- physical reps) before 'lowerCallTail' could install the
-- @deadEndReturn@ fault guard. Admission now goes through the shared
-- 'provenDeadEndCall' predicate only; every mismatched claim still
-- refuses in the pre-check and no lane is fabricated.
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
errId, undefId, otherErrId, soloCon, dId, sId :: MstgIdent
errId = top "ghc-internal" "GHC.Internal.Err" "v" "error"
undefId = top "ghc-internal" "GHC.Internal.Err" "v" "undefined"
otherErrId = top "ghc-internal" "GHC.Internal.Err" "v" "errorWithoutStackTrace"
soloCon = top "ghc-internal" "GHC.Internal.Types" "d" "MkSolo#"
dId = loc "d" 1; sId = loc "s" 2
dB, sB :: MstgBinder
dB = MstgBinder dId [MstgRep "lifted"] Nothing
sB = MstgBinder sId [MstgRep "lifted"] Nothing
var :: MstgIdent -> MstgArg
var = MVarArg
multiBody :: String -> MstgExpr -> MstgExpr
multiBody rep scrut = MCase scrut
  (MstgBinder (loc "ds" 9) [MstgRep rep] Nothing) (MMultiAlt 1)
  [MstgAlt (MDataAlt soloCon)
     [MstgBinder (loc "ipv" 4) [MstgRep rep] Nothing] (MVar dId)]
undefApp1, errApp2, otherApp1 :: MstgExpr
undefApp1 = multiBody "int" (MApp undefId [var dId])
errApp2 = multiBody "int" (MApp errId [var dId, var sId])
otherApp1 = multiBody "int" (MApp otherErrId [var dId])
callerBind :: String -> MstgExpr -> MstgBind
callerBind n body = MstgBind
  (MstgBinder (top "main" "Main" "v" n) [MstgRep "lifted"] Nothing)
  (MClosure "reentrant" "dont-care" [] [dB, sB] body (Just [MstgRep "lifted"]) Nothing)
modWith :: [MstgExternal] -> [MstgBind] -> MstgModule
modWith exts binds = MstgModule
  { mstgUnit = "main", mstgName = "Main", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = exts
  , mstgItems = [MBindGroup False binds] }
callMod :: [MstgExternal] -> MstgExpr -> MstgModule
callMod exts body = modWith exts [callerBind "f" body]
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
undefManifest :: Maybe [String] -> LM.Manifest
undefManifest = manifestBinding "undefined" 1 ["lifted"]
errManifest :: Maybe [String] -> LM.Manifest
errManifest = manifestBinding "error" 2 ["lifted", "lifted"]
absent0For :: MstgIdent -> MstgExternal
absent0For i = MstgExternal i 0 "absent" "other" (Just [MstgRep "lifted"]) Nothing
extFor :: MstgIdent -> Integer -> String -> Maybe [String] -> Maybe Bool -> MstgExternal
extFor i arity lf reps dead =
  MstgExternal i arity lf "other" (fmap (map MstgRep) reps) dead
type Out = Either String ([(String, BS.ByteString)], BS.ByteString)
runWith :: LM.Manifest -> MstgModule -> Out
runWith man m = lowerProductionArchiveWith [man] [m]
ok :: Out -> Bool
ok (Right (classes, jar)) = not (null classes) && BS.take 4 jar == BS.pack [80, 75, 3, 4]
ok (Left _) = False
errHas :: String -> Out -> Bool
errHas needle (Left why) = needle `isInfixOf` why
errHas _ (Right _) = False
hasGuard :: Out -> Bool
hasGuard (Right (classes, _)) =
  any (BS.isInfixOf (BC.pack "dead-end call returned unexpectedly") . snd) classes
hasGuard (Left _) = False
multiMsg :: String
multiMsg = "do not disambiguate multi physical reps"
shadowBody :: MstgExpr
shadowBody = MLet False
  [MstgBind (MstgBinder undefId [] Nothing)
     (MClosure "reentrant" "dont-care" [] [dB, sB] (MVar dId)
        (Just [MstgRep "lifted"]) Nothing)]
  undefApp1
-- Linked-sibling positive (cf. Importproof51): cross-module dead-end
-- callee in a multi scrutinee, no archive.
libId, mainId :: String
libId = "Strict64Lib"; mainId = "Strict64Main"
topFor :: String -> String -> MstgIdent
topFor m n = MstgIdent (Just "main") (Just m) "v" n Nothing Nothing
xId :: MstgIdent
xId = loc "x" 3
xB :: MstgBinder
xB = MstgBinder xId [MstgRep "int"] Nothing
boomX :: MstgBind
boomX = siblingWorker (Just True)
siblingWorker :: Maybe Bool -> MstgBind
siblingWorker dead = MstgBind (MstgBinder (topFor libId "boomx") [MstgRep "lifted"] Nothing)
  (MClosure "reentrant" "current" [] [dB, sB]
     (MApp (topFor libId "boomx") [var dId, var sId])
     (Just [MstgRep "lifted"]) dead)
copyX :: MstgBind
copyX = MstgBind (MstgBinder (topFor mainId "copyx") [MstgRep "lifted"] Nothing)
  (MClosure "reentrant" "current" [] [dB, sB]
     (multiBody "int" (MApp (topFor libId "boomx") [var dId, var sId]))
     (Just [MstgRep "lifted"]) Nothing)
entryBind :: MstgBind
entryBind = MstgBind (MstgBinder (topFor mainId "entry") [MstgRep "lifted"] Nothing)
  (MClosure "reentrant" "current" [] [xB]
     (MOp (MPrimOp "+#") [var xId, MLitArg (NumberLit "int" "1")]
        [MstgRep "int"] Nothing)
     (Just [MstgRep "int"]) Nothing)
libMod, mainMod :: MstgModule
libMod = (modWith [] [boomX]) { mstgName = libId }
mainMod = (modWith [] [copyX, entryBind]) { mstgName = mainId }
linkedProg :: Either String a -> Bool
linkedProg = either (const False) (const True)
undefMultiOut :: Out
undefMultiOut = runWith (undefManifest (Just ["lifted"]))
  (callMod [absent0For undefId] undefApp1)
checks :: [(String, Bool)]
checks =
  [ ("R+undef-absent0-multi-int-guarded", ok undefMultiOut && hasGuard undefMultiOut)
  , ("+err-absent0-multi-int",
      ok (runWith (errManifest (Just ["lifted"]))
            (callMod [absent0For errId] errApp2)))
  , ("+undef-absent0-multi-word",
      ok (runWith (undefManifest (Just ["lifted"]))
            (callMod [absent0For undefId]
              (multiBody "word" (MApp undefId [var dId])))))
  , ("+function-deadend-multi-int",
      ok (runWith (undefManifest Nothing)
            (callMod [extFor undefId 1 "function" (Just ["lifted"]) (Just True)]
              undefApp1)))
  , ("+linked-deadend-multi-int",
      linkedProg (lowerProductionProgram [libMod, mainMod] (mainId ++ ".entry")))
  , ("-linked-sibling-without-dead-end-evidence",
      case lowerProductionProgram
             [libMod { mstgItems = [MBindGroup False [siblingWorker Nothing]] }, mainMod]
             (mainId ++ ".entry") of
        Left why -> multiMsg `isInfixOf` why
        Right _ -> False)
  , ("-undef-absent0-duplicate-external",
      errHas multiMsg (runWith (undefManifest (Just ["lifted"]))
        (callMod [absent0For undefId, absent0For undefId] undefApp1)))
  , ("-undef-absent0-shadowed",
      not (ok (runWith (undefManifest (Just ["lifted"]))
        (callMod [absent0For undefId] shadowBody))))
  , ("-undef-absent0-row-arity2",
      errHas multiMsg (runWith (manifestBinding "undefined" 2 ["lifted", "lifted"] (Just ["lifted"]))
        (callMod [absent0For undefId] undefApp1)))
  , ("-undef-absent0-res-conflict",
      errHas multiMsg (runWith (undefManifest (Just ["lifted", "lifted"]))
        (callMod [absent0For undefId] undefApp1)))
  , ("-undef-absent0-word-reps-external",
      errHas multiMsg (runWith (undefManifest (Just ["lifted"]))
        (callMod [extFor undefId 0 "absent" (Just ["word"]) Nothing] undefApp1)))
  , ("-undef-function-no-deadend-marker",
      errHas multiMsg (runWith (undefManifest (Just ["lifted"]))
        (callMod [extFor undefId 1 "function" (Just ["lifted"]) Nothing] undefApp1)))
  , ("-undef-function-deadend-arity-claim2",
      errHas multiMsg (runWith (undefManifest (Just ["lifted"]))
        (callMod [extFor undefId 2 "function" (Just ["lifted"]) (Just True)] undefApp1)))
  , ("-other-err-absent0-name",
      errHas multiMsg (runWith (manifestBinding "errorWithoutStackTrace" 1 ["lifted"] (Just ["lifted"]))
        (callMod [absent0For otherErrId] otherApp1)))
  , ("-undef-absent0-partial-zero-args",
      errHas multiMsg (runWith (undefManifest (Just ["lifted"]))
        (callMod [absent0For undefId] (multiBody "int" (MApp undefId [])))))
  , ("-undef-absent0-missing-external",
      errHas multiMsg (runWith (undefManifest (Just ["lifted"]))
        (callMod [] undefApp1)))
  ]
main :: IO ()
main = do
  case lowerProductionProgram [libMod, mainMod] (mainId ++ ".entry") of
    Left why -> hPutStrLn stderr ("linked scrutinee: " ++ why)
    Right _ -> pure ()
  let failures = [n | (n, okv) <- checks, not okv]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  case undefMultiOut of
    Left why -> hPutStrLn stderr why
    Right _ -> pure ()
  unless (null failures) exitFailure
  putStrLn ("JvmProductionStrict64Check ok=" ++ show (length checks))
