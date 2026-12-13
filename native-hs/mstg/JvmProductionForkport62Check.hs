-- SPDX-License-Identifier: Apache-2.0
-- | Triad for exact pinned @ccall safe forkProcess@ library-mode refusal
-- (forkport62): direct/transitive users emit refusal-only rows with no
-- executable slot while siblings compile; malformed in-family signatures
-- and every other refusal stay fatal. Regression: whole module refused.
module Main (main) where
import Control.Monad (unless)
import Data.Char (chr)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import qualified LinkMetadata as LM
import JvmProductionLower (ProductionLink (..), lowerProductionArchive,
  lowerProductionArchiveWith, lowerProductionProgram)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, libName, mainName :: String
unitName = "main"; libName = "Forkport62Lib"; mainName = "Forkport62Main"
top :: String -> String -> MstgIdent
top m n = MstgIdent (Just unitName) (Just m) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
ptrB, argB, xB :: MstgBinder
ptrB = MstgBinder (loc "ptr" 0) [MstgRep "addr"] Nothing
argB = MstgBinder (loc "a" 0) [MstgRep "lifted"] Nothing
xB = MstgBinder (loc "x" 0) [MstgRep "int"] Nothing
voidTok :: MstgIdent
voidTok = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
forkId, userId :: MstgIdent
forkId = top libName "forkit"; userId = top libName "userit"
forkOp :: String -> String -> Bool -> [MstgArg] -> [String] -> MstgExpr
forkOp conv safety isFn args reps =
  MOp (MForeignStatic conv safety "forkProcess" isFn) args (map MstgRep reps) Nothing
exactArgs :: [MstgArg]
exactArgs = [MVarArg (loc "ptr" 0), MVarArg voidTok]
mkBind :: String -> String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
mkBind modName n formals body reps = MstgBind
  (MstgBinder (top modName n) [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "current" [] formals body (Just (map MstgRep reps)) Nothing)
forkBind :: MstgBind
forkBind = mkBind libName "forkit" [ptrB] (forkOp "ccall" "safe" True exactArgs ["int32"]) ["int32"]
userBind, midBind :: MstgBind
userBind = mkBind libName "userit" [argB] (MApp forkId [MVarArg (loc "a" 0)]) ["int32"]
midBind = mkBind libName "midit" [argB] (MApp userId [MVarArg (loc "a" 0)]) ["int32"]
intBody :: MstgExpr
intBody = MOp (MPrimOp "+#") [MVarArg (loc "x" 0), MLitArg (NumberLit "int" "1")] [MstgRep "int"] Nothing
sibBind, entryBind :: MstgBind
sibBind = mkBind libName "sib" [xB] intBody ["int"]
entryBind = mkBind libName "entry" [xB] intBody ["int"]
libMod :: MstgModule
libMod = mkMod libName [forkBind, userBind, midBind, sibBind, entryBind]
mainEntry :: MstgBind
mainEntry = mkBind mainName "entry" [xB] intBody ["int"]
callFork :: MstgBind
callFork = mkBind mainName "callfork" [argB] (MApp forkId [MVarArg (loc "a" 0)]) ["int32"]
mainMod :: MstgModule
mainMod = mkMod mainName [callFork, mainEntry]
mkMod :: String -> [MstgBind] -> MstgModule
mkMod modName binds = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False binds] }
forkVariant :: String -> String -> Bool -> [MstgArg] -> [String] -> MstgModule
forkVariant conv safety isFn args reps = mkMod libName
  [mkBind libName "forkit" [ptrB] (forkOp conv safety isFn args reps) reps, sibBind]
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expect :: String -> Bool -> IO ()
expect label ok = unless ok (failCheck label)
bytesText :: BS.ByteString -> String
bytesText = map (chr . fromIntegral :: Word8 -> Char) . BS.unpack
errHas :: String -> Either String a -> IO ()
errHas needle res = case res of
  Left why -> expect ("missing " ++ show needle ++ " in: " ++ why) (needle `isInfixOf` why)
  Right _ -> failCheck ("unexpected success, want refusal: " ++ needle)
libManifest :: LM.Manifest
libManifest = case lowerProductionProgram [libMod] (libName ++ ".entry") of
  Left why -> error ("lib program refused: " ++ why)
  Right link -> case [t | (_, t) <- plManifests link, "\"forkit\"" `isInfixOf` t] of
    (t : _) -> case LM.decodeManifest t of
      Left why -> error ("lib manifest undecodable: " ++ why)
      Right mf -> mf
    [] -> error "lib manifest missing"
bindingNamed :: String -> LM.Manifest -> Maybe LM.Binding
bindingNamed n mf = case [b | b <- LM.manifestBindings mf, LM.identName (LM.bindingId b) == n] of
  (b : _) -> Just b
  [] -> Nothing
main :: IO ()
main = do
  case lowerProductionArchive [libMod] of
    Left why -> failCheck ("archive refused: " ++ why)
    Right (classes, jar) -> do
      expect "archive classes" (not (null classes))
      expect "jar root refusal" ("unsupported foreign call forkProcess: exact POSIX forkProcess semantics unsupported on JVM target" `isInfixOf` bytesText jar)
  mapM_ (\(n, lab) -> case bindingNamed n libManifest of
      Just b -> expect (n ++ " label") (LM.bindingLabel b == Just lab)
      Nothing -> failCheck (n ++ " row missing")) [("sib", 0), ("entry", 1)]
  mapM_ (\n -> case bindingNamed n libManifest of
      Just b -> expect (n ++ " refused row")
        (LM.bindingKind b == LM.KindRefused && LM.bindingLabel b == Nothing
          && LM.bindingArity b == Nothing
          && maybe False ("forkProcess" `isInfixOf`) (LM.bindingRefusal b))
      Nothing -> failCheck (n ++ " refused row missing")) ["forkit", "userit", "midit"]
  expect "program sibling entry"
    (either (const False) (const True) (lowerProductionProgram [libMod, mainMod] (mainName ++ ".entry")))
  errHas "unsupported foreign call forkProcess" (lowerProductionProgram [libMod] (libName ++ ".forkit"))
  errHas "use of refused binding" (lowerProductionProgram [libMod] (libName ++ ".userit"))
  errHas "unsupported foreign call forkProcess" (lowerProductionProgram [libMod] (libName ++ ".midit"))
  errHas "use of refused binding" (lowerProductionProgram [libMod, mainMod] (mainName ++ ".callfork"))
  mapM_ (\(_, m) -> errHas "malformed in-family signature" (lowerProductionArchive [m]))
    [ ("unsafe", forkVariant "ccall" "unsafe" True exactArgs ["int32"])
    , ("capi", forkVariant "capi" "safe" True exactArgs ["int32"])
    , ("nonstatic", forkVariant "ccall" "safe" False exactArgs ["int32"])
    , ("wrong-reps", forkVariant "ccall" "safe" True exactArgs ["int64"])
    , ("short-arity", forkVariant "ccall" "safe" True [MVarArg (loc "ptr" 0)] ["int32"])
    , ("bad-token", forkVariant "ccall" "safe" True [MVarArg (loc "ptr" 0), MVarArg (loc "ptr" 0)] ["int32"]) ]
  errHas "unsupported primop nosuchPrim#"
    (lowerProductionArchive [mkMod libName
      [mkBind libName "bad" [xB] (MOp (MPrimOp "nosuchPrim#") [MVarArg (loc "x" 0)] [MstgRep "int"] Nothing) ["int"], sibBind]])
  case lowerProductionArchiveWith [libManifest] [mainMod] of
    Left why -> failCheck ("cross-manifest consumer refused: " ++ why)
    Right (_, jar) -> expect "chained cross-manifest refusal"
      ("use of refused binding" `isInfixOf` bytesText jar
        && "unsupported foreign call forkProcess" `isInfixOf` bytesText jar)
  let badRow = LM.Binding
        { LM.bindingId = LM.Identity "binding" unitName libName "forkit" "v" Nothing Nothing
        , LM.bindingRefs = [], LM.bindingKind = LM.KindRefused
        , LM.bindingLabel = Just 0, LM.bindingArity = Nothing
        , LM.bindingArgReps = Nothing, LM.bindingResultReps = Nothing
        , LM.bindingBytes = Nothing, LM.bindingRefusal = Just "forkProcess" }
      badManifest = libManifest { LM.manifestBindings = [badRow], LM.manifestClass = "hs/main/Forkport62LibX" }
  errHas "malformed refused binding in precompiled archive" (lowerProductionArchiveWith [badManifest] [mainMod])
  putStrLn "JvmProductionForkport62Check: ok"
