-- SPDX-License-Identifier: Apache-2.0
-- | Triad for wired-error divergent arms in omitted-rep matchers,
-- through the public emitter only ('lowerProductionArchiveWith').
-- Shapes mirror the real captures in capture34-out: an alg case
-- over lifted @scrut@/@cont@/@fail@ formals under a lifted
-- one-shot top binder, returning arms forwarding to @cont@, and
-- a default arm nesting a prim-@addr@ case whose sole arm applies
-- the wired error (@patError@, resp. @typeError@ with the closure
-- stamped dead-end) to the @addr@ satellite. (R) the @patError@
-- shape refused \"uninferrable result reps\": the error arm
-- delivers no lanes, so it satisfies forwarding vacuously while
-- every returning arm forwards. (+) both capture shapes emit, as
-- does the @cont@/@fail@-only control and the same default arm
-- for @recSelError@/@recConError@/@noMethodBindingError@/
-- @nonExhaustiveGuardsError@. Emission re-validates the full
-- imported-dead-end conjunction (guard installed where the
-- result shape differs). (-) wrong-arity, wrong-unit and
-- unknown-global arms, a wired identity shadowed by a formal,
-- case binder, alt field or let binder, and forged archive
-- rows/externals (wrong argument reps, wrong external reps or
-- arity, duplicate external) all refuse fail-closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionMatcherWiredCheck.hs (not run this
-- wave: source-only, no builds).
module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.List (isInfixOf)
import MstgAst
import JvmProductionLower (lowerProductionArchiveWith)
import qualified LinkMetadata as LM
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

base :: String
base = "GHC.Internal.Control.Exception.Base"
unitName, modName :: String
unitName = "main"; modName = "MatcherWiredCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just modName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
wired :: String -> MstgIdent
wired n = MstgIdent (Just "ghc-internal") (Just base) "v" n Nothing Nothing
patErrId, wrongPatId, ghostId :: MstgIdent
patErrId = wired "patError"
wrongPatId = MstgIdent (Just "user") (Just base) "v" "patError" Nothing Nothing
ghostId = MstgIdent (Just "ghost-unit") (Just "Ghost") "v" "g" Nothing Nothing
tyId, tlCon, fsCon, heqCon, heqTy :: MstgIdent
tyId = MstgIdent (Just unitName) (Just modName) "t" "T" Nothing Nothing
tlCon = MstgIdent (Just unitName) (Just modName) "d" "TL" Nothing Nothing
fsCon = MstgIdent (Just unitName) (Just modName) "d" "FS" Nothing Nothing
heqCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "HEq#" Nothing Nothing
heqTy = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "~~" Nothing Nothing
scrutId, contId, failId, wildId, satId, msgSatId, dsId :: MstgIdent
scrutId = loc "scrut" 0; contId = loc "cont" 1; failId = loc "fail" 2
wildId = loc "wild" 3; satId = loc "sat" 4; msgSatId = loc "msg_sat" 5
dsId = loc "ds" 6
bnd :: MstgIdent -> String -> MstgBinder
bnd i r = MstgBinder i [MstgRep r] Nothing
var :: MstgIdent -> MstgArg
var = MVarArg
matcherBind :: [MstgBinder] -> MstgExpr -> Maybe Bool -> MstgBind
matcherBind formals body dead =
  MstgBind (MstgBinder (top "w") [MstgRep "lifted"] (Just True))
    (MClosure "reentrant" "dont-care" [] formals body Nothing dead)
formals :: [MstgBinder]
formals = [bnd scrutId "lifted", bnd contId "lifted", bnd failId "lifted"]
satArg :: [MstgArg]
satArg = [var msgSatId]
primArm :: MstgIdent -> [MstgArg] -> MstgExpr
primArm callee args =
  MCase (MLit (StringLit "626f6f6d")) (bnd msgSatId "addr")
    (MPrimAlt (MstgRep "addr")) [MstgAlt MDefaultAlt [] (MApp callee args)]
wiredPrim :: String -> MstgExpr
wiredPrim n = primArm (wired n) satArg
tlArm :: MstgExpr
tlArm = MLet False
  [MstgBind (bnd satId "lifted") (MConRhs "dont-care" heqCon [] Nothing)]
  (MApp contId [var satId])
algCase :: [MstgAlt] -> MstgExpr
algCase arms = MCase (MVar scrutId) (bnd wildId "lifted") (MAlgAlt tyId) arms
patBodyWith :: MstgExpr -> MstgExpr
patBodyWith dflt = algCase
  [ MstgAlt (MDataAlt tlCon) [] tlArm, MstgAlt MDefaultAlt [] dflt ]
patBodyFor :: String -> MstgExpr
patBodyFor n = patBodyWith (wiredPrim n)
typeBody :: MstgExpr
typeBody = algCase
  [MstgAlt (MDataAlt fsCon) [bnd dsId "lifted"] (wiredPrim "typeError")]
controlBody :: MstgExpr
controlBody = algCase
  [ MstgAlt (MDataAlt tlCon) [] tlArm
  , MstgAlt MDefaultAlt [] (MApp failId [var scrutId]) ]
manifestWith :: String -> [String] -> [String] -> Int -> LM.Manifest
manifestWith name argReps resReps arity = LM.Manifest
  { LM.manifestUnit = "ghc-internal", LM.manifestModule = base
  , LM.manifestClass = "hs/ghc-internal/GHC/Internal/Control/Exception/Base"
  , LM.manifestBindings = [LM.Binding
      { LM.bindingId = LM.Identity
          { LM.identEntity = "binding", LM.identUnit = "ghc-internal"
          , LM.identModule = base, LM.identName = name, LM.identNs = "v"
          , LM.identOrd = Nothing, LM.identParent = Nothing }
      , LM.bindingRefs = [], LM.bindingKind = LM.KindFunction
      , LM.bindingLabel = Just 0, LM.bindingArity = Just arity
      , LM.bindingArgReps = Just argReps
      , LM.bindingResultReps = Just resReps, LM.bindingBytes = Nothing
      , LM.bindingRefusal = Nothing }]
  , LM.manifestImports = [], LM.manifestStatics = []
  , LM.manifestConstructors = [], LM.manifestStaticDefs = [] }
manifestFor :: String -> LM.Manifest
manifestFor n = manifestWith n ["addr"] ["lifted"] 1
extWith :: MstgIdent -> Integer -> [String] -> MstgExternal
extWith i arity reps =
  MstgExternal i arity "absent" "other" (Just (map MstgRep reps)) Nothing
extFor :: MstgIdent -> MstgExternal
extFor i = extWith i 1 ["lifted"]
moduleFor :: [MstgExternal] -> MstgBind -> MstgModule
moduleFor exts bind = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons =
      [ MstgDataCon tlCon tyId 1 0 (FieldReps [])
      , MstgDataCon fsCon tyId 2 1 (FieldReps [MstgRep "lifted"])
      , MstgDataCon heqCon heqTy 1 0 (FieldReps []) ]
  , mstgTyCons =
      [ MstgTyCon tyId [(tlCon, 1), (fsCon, 2)]
      , MstgTyCon heqTy [(heqCon, 1)] ]
  , mstgExternals = exts
  , mstgItems = [MBindGroup False [bind]] }
runM :: [LM.Manifest] -> [MstgExternal] -> MstgBind
     -> Either String ([(String, BS.ByteString)], BS.ByteString)
runM mans exts bind = lowerProductionArchiveWith mans [moduleFor exts bind]
emits :: Either String ([(String, BS.ByteString)], BS.ByteString) -> Bool
emits (Right (classes, jar)) =
  not (null classes) && BS.take 4 jar == BS.pack [80, 75, 3, 4]
emits (Left _) = False
uninferrable :: Either String ([(String, BS.ByteString)], BS.ByteString) -> Bool
uninferrable (Left why) = "uninferrable result reps" `isInfixOf` why
uninferrable (Right _) = False
refuses :: Either String ([(String, BS.ByteString)], BS.ByteString) -> Bool
refuses (Left _) = True
refuses (Right _) = False
patMan :: LM.Manifest
patMan = manifestFor "patError"
otherWired :: [String]
otherWired = ["recSelError", "recConError",
              "noMethodBindingError", "nonExhaustiveGuardsError"]
shadowLetBody :: MstgExpr
shadowLetBody = patBodyWith (MLet False
  [MstgBind (bnd patErrId "lifted") (MThunk (MLit (NumberLit "int" "1")))]
  (MApp patErrId satArg))
shadowCaseBody :: MstgExpr
shadowCaseBody = patBodyWith
  (MCase (MLit (StringLit "626f6f6d")) (bnd patErrId "addr")
    (MPrimAlt (MstgRep "addr"))
    [MstgAlt MDefaultAlt [] (MApp patErrId satArg)])
shadowAltBody :: MstgExpr
shadowAltBody = algCase
  [ MstgAlt (MDataAlt tlCon) [bnd patErrId "lifted"] (MApp patErrId satArg)
  , MstgAlt MDefaultAlt [] tlArm ]
checks :: [(String, Bool)]
checks =
  [ ("R+matcher-patError-arm"
    , emits (runM [patMan] [extFor patErrId]
        (matcherBind formals (patBodyFor "patError") Nothing)))
  , ("+matcher-typeError-all-diverging"
    , emits (runM [manifestFor "typeError"] [extFor (wired "typeError")]
        (matcherBind formals typeBody (Just True))))
  , ("+matcher-cont-fail-control"
    , emits (runM [patMan] [extFor patErrId]
        (matcherBind formals controlBody Nothing)))
  , ("-matcher-wired-arity2"
    , uninferrable (runM [patMan] [extFor patErrId]
        (matcherBind formals (patBodyWith (primArm patErrId [var msgSatId, var msgSatId])) Nothing)))
  , ("-matcher-wired-wrong-unit"
    , uninferrable (runM [patMan] [extFor patErrId]
        (matcherBind formals (patBodyWith (primArm wrongPatId satArg)) Nothing)))
  , ("-matcher-unknown-global-arm"
    , uninferrable (runM [patMan] [extFor patErrId]
        (matcherBind formals (patBodyWith (MApp ghostId [var scrutId])) Nothing)))
  , ("-matcher-shadowed-let"
    , uninferrable (runM [patMan] [extFor patErrId]
        (matcherBind formals shadowLetBody Nothing)))
  , ("-matcher-shadowed-case-binder"
    , uninferrable (runM [patMan] [extFor patErrId]
        (matcherBind formals shadowCaseBody Nothing)))
  , ("-matcher-shadowed-alt-field"
    , uninferrable (runM [patMan] [extFor patErrId]
        (matcherBind formals shadowAltBody Nothing)))
  , ("-matcher-shadowed-formal"
    , uninferrable (runM [patMan] [extFor patErrId]
        (matcherBind [bnd patErrId "int", bnd contId "lifted", bnd failId "lifted"]
          (patBodyFor "patError") Nothing)))
  , ("-matcher-forged-arg-reps"
    , refuses (runM [manifestWith "patError" ["int"] ["lifted"] 1]
        [extFor patErrId] (matcherBind formals (patBodyFor "patError") Nothing)))
  , ("-matcher-forged-external-reps"
    , refuses (runM [patMan] [extWith patErrId 1 ["word"]]
        (matcherBind formals (patBodyFor "patError") Nothing)))
  , ("-matcher-forged-external-arity"
    , refuses (runM [patMan] [extWith patErrId 2 ["lifted"]]
        (matcherBind formals (patBodyFor "patError") Nothing)))
  , ("-matcher-duplicate-external"
    , refuses (runM [patMan] [extFor patErrId, extFor patErrId]
        (matcherBind formals (patBodyFor "patError") Nothing)))
  ] ++
  [ ("+matcher-" ++ n ++ "-arm"
    , emits (runM [manifestFor n] [extFor (wired n)]
        (matcherBind formals (patBodyFor n) Nothing)))
  | n <- otherWired ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionMatcherWiredCheck ok=" ++ show (length checks))
