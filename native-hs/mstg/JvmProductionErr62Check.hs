-- SPDX-License-Identifier: Apache-2.0
-- | Triad for omitted-rep planner Err tails (err62): a unary lifted
-- formal tail-calling the exact absent-LF @Err.undefined@ (real
-- @T11405.x@: one lifted @?callStack@ dictionary formal, then a
-- saturated @undefined@ application), resp. binary @Err.error@,
-- plans @ResForward@ vacuously like the wired-error arms, with
-- emission revalidating the full guarded imported-dead-end
-- conjunction ('errDeadEndRow' singleton absent0 external, no
-- shadow, no linked bind). (R) the direct @undefined@ tail refused
-- "uninferrable result reps" in the planner. (+) saturated
-- unshadowed @undefined@(1)/@error@(2) tails, direct and under a
-- let, emit. (-) wrong arity, wrong unit, other Err names, formal /
-- let / case-binder shadowing of the Err identity, forged archive
-- rows or externals (omission mismatches), a self-loop, and the
-- @RepPolyDoReturn@-shaped chain (@foo@ -> nullary CAF @return@ ->
-- @undefined@) whose CAF body argument is a merely local, unbound
-- dictionary (the real @$dIP@ is a module top-level and qualifies
-- under Note [Divergent same-module CAF tails]; this local shape
-- does not) all fail closed. Standalone: ghc --make -O0 -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionErr62Check.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import qualified LinkMetadata as LM
import JvmProductionLower (lowerProductionArchiveWith)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

top :: String -> String -> String -> String -> MstgIdent
top u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
bnd :: MstgIdent -> String -> MstgBinder
bnd i r = MstgBinder i [MstgRep r] Nothing
var :: MstgIdent -> MstgArg
var = MVarArg
undefId, errId, otherErrId, wrongUndefId, loopId, retId, fooId :: MstgIdent
undefId = top "ghc-internal" "GHC.Internal.Err" "v" "undefined"
errId = top "ghc-internal" "GHC.Internal.Err" "v" "error"
otherErrId = top "ghc-internal" "GHC.Internal.Err" "v" "errorWithoutStackTrace"
wrongUndefId = top "user" "GHC.Internal.Err" "v" "undefined"
loopId = top "main" "Err62Check" "v" "loop"
retId = top "main" "Err62Check" "v" "return"
fooId = top "main" "Err62Check" "v" "foo"
dId, sId, satId :: MstgIdent
dId = loc "dIP" 0; sId = loc "s" 1; satId = loc "sat" 2
dB, sB :: MstgBinder
dB = bnd dId "lifted"
sB = bnd sId "lifted"
heqCon, heqTy :: MstgIdent
heqCon = top "ghc-internal" "GHC.Internal.Types" "d" "HEq#"
heqTy = top "ghc-internal" "GHC.Internal.Types" "t" "~~"
undefApp1, undefApp2, errApp2, errApp1, otherApp1 :: MstgExpr
undefApp1 = MApp undefId [var dId]
undefApp2 = MApp undefId [var dId, var sId]
errApp2 = MApp errId [var dId, var sId]
errApp1 = MApp errId [var dId]
otherApp1 = MApp otherErrId [var dId]
letUndefBody :: MstgExpr
letUndefBody = MLet False
  [MstgBind (bnd satId "lifted") (MConRhs "dont-care" heqCon [] Nothing)]
  (MApp undefId [var satId])
shadowLetBody :: MstgExpr
shadowLetBody = MLet False
  [MstgBind (bnd undefId "lifted") (MThunk (MLit (NumberLit "int" "1")))]
  undefApp1
shadowCaseBody :: MstgExpr
shadowCaseBody = MCase (MVar dId) (bnd undefId "lifted") MPolyAlt
  [MstgAlt MDefaultAlt [] undefApp1]
loopBody :: MstgExpr
loopBody = MApp loopId [var dId]
fooBody :: MstgExpr
fooBody = MApp retId [var dId]
-- | Omitted-rep top bind (type reps Nothing): the planner shape.
omitBind :: MstgIdent -> [MstgBinder] -> MstgExpr -> MstgBind
omitBind i formals body = MstgBind (bnd i "lifted")
  (MClosure "reentrant" "dont-care" [] formals body Nothing Nothing)
xBind :: MstgBind
xBind = omitBind (top "main" "Err62Check" "v" "x") [dB] undefApp1
retBind :: MstgBind
retBind = MstgBind (bnd retId "lifted")
  (MClosure "updatable" "caf" [] [] undefApp1 (Just [MstgRep "lifted"]) Nothing)
fooBind :: MstgBind
fooBind = omitBind fooId [dB] fooBody
modWith :: [MstgExternal] -> [MstgBind] -> MstgModule
modWith exts binds = MstgModule
  { mstgUnit = "main", mstgName = "Err62Check", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon heqCon heqTy 1 0 (FieldReps [])]
  , mstgTyCons = [MstgTyCon heqTy [(heqCon, 1)]]
  , mstgExternals = exts
  , mstgItems = [MBindGroup False binds] }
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
undefMan, errMan :: LM.Manifest
undefMan = manifestBinding "undefined" 1 ["lifted"] (Just ["lifted"])
errMan = manifestBinding "error" 2 ["lifted", "lifted"] (Just ["lifted"])
absent0For :: MstgIdent -> MstgExternal
absent0For i = MstgExternal i 0 "absent" "other" (Just [MstgRep "lifted"]) Nothing
absent0Undef, absent0Err, absent0Other :: MstgExternal
absent0Undef = absent0For undefId
absent0Err = absent0For errId
absent0Other = absent0For otherErrId
type Out = Either String ([(String, BS.ByteString)], BS.ByteString)
runWith :: LM.Manifest -> MstgModule -> Out
runWith man m = lowerProductionArchiveWith [man] [m]
runUndef :: MstgModule -> Out
runUndef = runWith undefMan
runErr :: MstgModule -> Out
runErr = runWith errMan
ok :: Out -> Bool
ok (Right (classes, jar)) =
  not (null classes) && BS.take 4 jar == BS.pack [80, 75, 3, 4]
ok (Left _) = False
uninferrable :: Out -> Bool
uninferrable (Left why) = "uninferrable result reps" `isInfixOf` why
uninferrable (Right _) = False
refuses :: Out -> Bool
refuses (Left _) = True
refuses (Right _) = False
errHas :: String -> Out -> Bool
errHas needle (Left why) = needle `isInfixOf` why
errHas _ (Right _) = False
shapeMsg :: String
shapeMsg = "result shape mismatch in tail call"
oneBind :: [MstgBinder] -> MstgExpr -> MstgModule
oneBind formals body = modWith [absent0Undef, absent0Err, absent0Other]
  [omitBind (top "main" "Err62Check" "v" "w") formals body]
checks :: [(String, Bool)]
checks =
  [ ("R+T11405-undef-unary-dict-tail"
    , ok (runUndef (modWith [absent0Undef] [xBind])))
  , ("+err-error-binary-tail"
    , ok (runErr (modWith [absent0Err]
        [omitBind (top "main" "Err62Check" "v" "e") [dB, sB] errApp2])))
  , ("+undef-tail-under-let"
    , ok (runUndef (oneBind [dB] letUndefBody)))
  , ("-undef-arity2"
    , uninferrable (runUndef (oneBind [dB, sB] undefApp2)))
  , ("-error-arity1"
    , uninferrable (runErr (oneBind [dB, sB] errApp1)))
  , ("-undef-wrong-unit"
    , uninferrable (runUndef (oneBind [dB] (MApp wrongUndefId [var dId]))))
  , ("-other-err-name"
    , uninferrable (runUndef (oneBind [dB] otherApp1)))
  , ("-undef-shadowed-formal"
    , uninferrable (runUndef (oneBind [bnd undefId "int", dB] undefApp1)))
  , ("-undef-shadowed-let"
    , uninferrable (runUndef (oneBind [dB] shadowLetBody)))
  , ("-undef-shadowed-case-binder"
    , uninferrable (runUndef (oneBind [dB] shadowCaseBody)))
  , ("-undef-omission-res-conflict"
    , errHas shapeMsg (runWith
        (manifestBinding "undefined" 1 ["lifted"] (Just ["int"]))
        (modWith [absent0Undef] [xBind])))
  , ("-undef-omission-arg-reps"
    , refuses (runWith
        (manifestBinding "undefined" 1 ["int"] (Just ["lifted"]))
        (modWith [absent0Undef] [xBind])))
  , ("-undef-forged-external-arity"
    , refuses (runUndef (modWith
        [MstgExternal undefId 1 "absent" "other"
          (Just [MstgRep "lifted"]) Nothing] [xBind])))
  , ("-undef-duplicate-external"
    , refuses (runUndef (modWith [absent0Undef, absent0Undef] [xBind])))
  , ("-self-loop"
    , uninferrable (runUndef (modWith [absent0Undef]
        [omitBind loopId [dB] loopBody])))
  , ("-reppoly-chain-caf-return"
    , uninferrable (runUndef (modWith [absent0Undef] [retBind, fooBind])))
  ]
main :: IO ()
main = do
  let failures = [n | (n, okv) <- checks, not okv]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionErr62Check ok=" ++ show (length checks))
