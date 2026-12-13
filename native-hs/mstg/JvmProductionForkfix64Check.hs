-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import Control.Monad (unless)
import Data.Char (chr)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import qualified LinkMetadata as LM
import JvmProductionLower
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, libName, mainName :: String
unitName = "main"; libName = "Forkfix64Lib"; mainName = "Forkfix64Main"
top :: String -> String -> MstgIdent
loc :: String -> Integer -> MstgIdent
ptrB, argB, xB :: MstgBinder
voidTok, rwTok, forkId, boxedId, ctorId, tyId :: MstgIdent
forkOp :: [MstgArg] -> [String] -> MstgExpr
exactArgs :: [MstgArg]
mkBind :: String -> String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
forkBind, userBind, sibBind, entryBind, boxedBind, entryConsBind :: MstgBind
intBody :: MstgExpr
mkMod :: String -> [MstgBind] -> MstgModule
libMod, mainMod, conMod :: MstgModule
forkVariant :: [MstgBinder] -> MstgExpr -> MstgModule
failCheck :: String -> IO b
expect :: String -> Bool -> IO ()
bytesText :: BS.ByteString -> String
errHas :: String -> Either String b -> IO ()
manifestOf :: [MstgModule] -> String -> LM.Manifest
bindingNamed :: String -> LM.Manifest -> Maybe LM.Binding
refusedRow :: String -> LM.Manifest -> IO LM.Binding
top m n = MstgIdent (Just unitName) (Just m) "v" n Nothing Nothing
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
ptrB = MstgBinder (loc "ptr" 0) [MstgRep "addr"] Nothing
argB = MstgBinder (loc "a" 0) [MstgRep "lifted"] Nothing
xB = MstgBinder (loc "x" 0) [MstgRep "int"] Nothing
voidTok = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
rwTok = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
forkId = top libName "forkit"; boxedId = top libName "boxedfork"
ctorId = MstgIdent (Just unitName) (Just libName) "d" "Box" Nothing Nothing
tyId = MstgIdent (Just unitName) (Just libName) "t" "BoxT" Nothing Nothing
forkOp args reps = MOp (MForeignStatic "ccall" "safe" "forkProcess" True) args (map MstgRep reps) Nothing
exactArgs = [MVarArg (loc "ptr" 0), MVarArg voidTok]
mkBind modName n formals body reps = MstgBind
  (MstgBinder (top modName n) [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "current" [] formals body (Just (map MstgRep reps)) Nothing)
forkBind = mkBind libName "forkit" [ptrB] (forkOp exactArgs ["int32"]) ["int32"]
userBind = mkBind libName "userit" [argB] (MApp forkId [MVarArg (loc "a" 0)]) ["int32"]
intBody = MOp (MPrimOp "+#") [MVarArg (loc "x" 0), MLitArg (NumberLit "int" "1")] [MstgRep "int"] Nothing
sibBind = mkBind libName "sib" [xB] intBody ["int"]
entryBind = mkBind libName "entry" [xB] intBody ["int"]
boxedBind = MstgBind (MstgBinder boxedId [MstgRep "lifted"] Nothing)
  (MConRhs "singleton" ctorId [MVarArg forkId] Nothing)
entryConsBind = mkBind libName "entrycons" [xB] (MVar boxedId) ["lifted"]
mkMod modName binds = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False binds] }
libMod = mkMod libName [forkBind, userBind, sibBind, entryBind]
mainMod = mkMod mainName
  [mkBind mainName "callfork" [argB] (MApp forkId [MVarArg (loc "a" 0)]) ["int32"]
  , mkBind mainName "entry" [xB] intBody ["int"]]
conMod = (mkMod libName [forkBind, boxedBind, entryConsBind, sibBind])
  { mstgDataCons = [MstgDataCon ctorId tyId 1 1 (FieldReps [MstgRep "lifted"])] }
forkVariant formals body = mkMod libName [mkBind libName "forkit" formals body ["int32"], sibBind]
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expect label ok = unless ok (failCheck label)
bytesText = map (chr . fromIntegral :: Word8 -> Char) . BS.unpack
errHas needle res = case res of
  Left why -> expect ("missing " ++ show needle ++ " in: " ++ why) (needle `isInfixOf` why)
  Right _ -> failCheck ("unexpected success, want refusal: " ++ needle)
manifestOf mods entry = case lowerProductionProgram mods entry of
  Left why -> error ("program refused: " ++ why)
  Right link -> case [t | (_, t) <- plManifests link, "\"forkit\"" `isInfixOf` t] of
    (t : _) -> case LM.decodeManifest t of
      Left why -> error ("manifest undecodable: " ++ why)
      Right mf -> mf
    [] -> error "lib manifest missing"
bindingNamed n mf = case [b | b <- LM.manifestBindings mf, LM.identName (LM.bindingId b) == n] of
  (b : _) -> Just b
  [] -> Nothing
refusedRow n mf = case bindingNamed n mf of
  Just b -> do
    expect (n ++ " refused row") (LM.bindingKind b == LM.KindRefused && LM.bindingLabel b == Nothing && LM.bindingArity b == Nothing
        && maybe False ("forkProcess" `isInfixOf`) (LM.bindingRefusal b))
    pure b
  Nothing -> failCheck (n ++ " refused row missing") >> error "unreachable"
main :: IO ()
main = do
  case lowerProductionArchive [libMod] of
    Left why -> failCheck ("archive refused: " ++ why)
    Right (classes, jar) -> do
      expect "archive classes" (not (null classes))
      expect "jar root refusal" ("unsupported foreign call forkProcess" `isInfixOf` bytesText jar)
  let libManifest = manifestOf [libMod] (libName ++ ".entry")
  mapM_ (\(n, lab) -> case bindingNamed n libManifest of
      Just b -> expect (n ++ " label") (LM.bindingLabel b == Just lab)
      Nothing -> failCheck (n ++ " row missing")) [("sib", 0), ("entry", 1)]
  mapM_ (\n -> refusedRow n libManifest >> pure ()) ["forkit", "userit"]
  userRow <- refusedRow "userit" libManifest
  expect "same-run dep ref kept" ("forkit" `elem` map LM.identName (LM.bindingRefs userRow))
  expect "program sibling entry" (either (const False) (const True) (lowerProductionProgram [libMod, mainMod] (mainName ++ ".entry")))
  errHas "unsupported foreign call forkProcess" (lowerProductionProgram [libMod] (libName ++ ".forkit"))
  errHas "use of refused binding" (lowerProductionProgram [libMod] (libName ++ ".userit"))
  errHas "use of refused binding" (lowerProductionProgram [libMod, mainMod] (mainName ++ ".callfork"))
  -- Positive: qualified realWorld# token is the same exact shape.
  case lowerProductionArchive [forkVariant [ptrB] (forkOp [MVarArg (loc "ptr" 0), MVarArg rwTok] ["int32"])] of
    Left why -> failCheck ("realWorld# exact refused: " ++ why)
    Right _ -> pure ()
  -- Negative: malformed lookalikes are fatal, never library-mode exact.
  let unqualTok = MstgIdent Nothing Nothing "v" "void#" Nothing Nothing
      wrongUnitTok = MstgIdent (Just "other-unit") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
      liftedPtrB = MstgBinder (loc "ptr" 0) [MstgRep "lifted"] Nothing
      shadowBody = MLet False
        [MstgBind liftedPtrB (MThunk (MVar (loc "a" 0)))] (forkOp exactArgs ["int32"])
  mapM_ (\m -> errHas "malformed in-family signature" (lowerProductionArchive [m]))
    [ forkVariant [ptrB] (forkOp [MLitArg NullAddrLit, MVarArg voidTok] ["int32"])
    , forkVariant [ptrB] (forkOp [MVarArg (loc "ptr" 0), MVarArg unqualTok] ["int32"])
    , forkVariant [ptrB] (forkOp [MVarArg (loc "ptr" 0), MVarArg wrongUnitTok] ["int32"])
    , forkVariant [liftedPtrB] (forkOp exactArgs ["int32"])
    , forkVariant [ptrB, argB] shadowBody
    , forkVariant [ptrB] (MOp (MForeignStatic "ccall" "safe" "forkProcess" True)
        [MVarArg (loc "ptr" 0), MVarArg voidTok, MVarArg (loc "ptr" 0)] [MstgRep "int32"] Nothing) ]
  -- Constructor top bind: refused row replaces the static row; its
  -- executable consumer is refused with the fork reason.
  case lowerProductionArchive [conMod] of
    Left why -> failCheck ("con archive refused: " ++ why)
    Right _ -> pure ()
  let conManifest = manifestOf [conMod] (libName ++ ".sib")
  _ <- refusedRow "boxedfork" conManifest
  consRow <- refusedRow "entrycons" conManifest
  expect "con consumer reason names boxedfork"
    (maybe False ("boxedfork" `isInfixOf`) (LM.bindingRefusal consRow))
  case bindingNamed "sib" conManifest of
    Just b -> expect "con sib label" (LM.bindingLabel b == Just 0)
    Nothing -> failCheck "con sib row missing"
  errHas "boxedfork" (lowerProductionProgram [conMod] (libName ++ ".entrycons"))
  -- Cross-manifest: consumer refused row carries no dangling archive ref.
  case lowerProductionArchiveWith [libManifest] [mainMod] of
    Left why -> failCheck ("cross-manifest consumer refused: " ++ why)
    Right (_, jar) -> do
      expect "chained cross-manifest refusal"
        ("use of refused binding" `isInfixOf` bytesText jar
          && "unsupported foreign call forkProcess" `isInfixOf` bytesText jar)
      expect "no dangling archive ref"
        ("\"kind\":\"refused\",\"refs\":[]" `isInfixOf` bytesText jar)
  putStrLn "JvmProductionForkfix64Check: ok"
