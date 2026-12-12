-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned unix-2.8.8.0 path-configuration calls
--   (@foreignUnixConfig@: ccall unsafe @pathconf@, @fpathconf@) through
--   'lowerProductionArchive' only (slot conf57, Goal 0037).
--   Regression: these exact shapes were refused as unsupported
--   foreign statics. Positive: exact owner/method/descriptor in
--   class bytes. Negative: wrong convention, safety, arity, reps,
--   value-vs-function flag or state token refuses fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionConf57Check
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "Conf57Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
pId, wId, uId :: MstgIdent
pId = loc "p" 0; wId = loc "w" 2; uId = loc "u" 4
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pArg, wArg, uArg, rwArg :: MstgArg
pArg = MVarArg pId; wArg = MVarArg wId; uArg = MVarArg uId; rwArg = MVarArg rwId
pBind, wBind, uBind :: MstgBinder
pBind = b "p" ["addr"] 0
wBind = b "w" ["int32"] 2
uBind = b "u" ["int32"] 4
pcLabel, fpcLabel :: String
pcLabel = "pathconf"; fpcLabel = "fpathconf"
baseMod :: MstgExpr -> [MstgRep] -> [MstgBinder] -> MstgModule
baseMod body resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon (MstgIdent (Just "ghc-internal")
      (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing) 1 0 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind
      (MstgBinder (MstgIdent (Just unitName) (Just moduleName) "v" "entry" Nothing Nothing) [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] (b "input" ["int"] 101 : entryArgs) body (Just resReps) Nothing)
mkTail :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkTail op args resReps entry =
  baseMod (MOp op args (map MstgRep resReps) Nothing) (map MstgRep resReps) entry
fs :: String -> String -> String -> Bool -> MstgOp
fs conv safety label isFun = MForeignStatic conv safety label isFun
ccall :: String -> MstgOp
ccall label = fs "ccall" "unsafe" label True
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> String -> String -> String -> IO ()
expectCall label moduled owner meth desc = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 ("ghcjvm/rts/" ++ owner) prog
      && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no " ++ owner ++ "." ++ meth ++ " " ++ desc))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
main :: IO ()
main = do
  -- (+) regression/positive: the two pinned unix-2.8.8.0 calls.
  expectCall "pathconf" (mkTail (ccall pcLabel)
      [pArg, wArg, rwArg] ["int64"] [pBind, wBind])
    "PosixPathConfigOps" "pathconf" "(Lghcjvm/rts/Addr;I)J"
  expectCall "fpathconf" (mkTail (ccall fpcLabel)
      [wArg, uArg, rwArg] ["int64"] [wBind, uBind])
    "PosixPathConfigOps" "fpathconf" "(II)J"
  -- (+) literal name lane (int32 literal rides the I lane).
  expectCall "pathconf-literal-name" (mkTail (ccall pcLabel)
      [pArg, MLitArg (NumberLit "int32" "4"), rwArg] ["int64"] [pBind])
    "PosixPathConfigOps" "pathconf" "(Lghcjvm/rts/Addr;I)J"
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "pathconf-capi" (mkTail (fs "capi" "unsafe" pcLabel True)
    [pArg, wArg, rwArg] ["int64"] [pBind, wBind])
  expectLeft "fpathconf-safe" (mkTail (fs "ccall" "safe" fpcLabel True)
    [wArg, uArg, rwArg] ["int64"] [wBind, uBind])
  expectLeft "pathconf-nonfunction" (mkTail (fs "ccall" "unsafe" pcLabel False)
    [pArg, wArg, rwArg] ["int64"] [pBind, wBind])
  -- (-) malformed result reps refuse.
  expectLeft "pathconf-int32-result" (mkTail (ccall pcLabel)
    [pArg, wArg, rwArg] ["int32"] [pBind, wBind])
  expectLeft "fpathconf-word64-result" (mkTail (ccall fpcLabel)
    [wArg, uArg, rwArg] ["word64"] [wBind, uBind])
  -- (-) malformed argument reps / arity / state token refuse.
  expectLeft "pathconf-int64-name" (mkTail (ccall pcLabel)
    [pArg, wArg, rwArg] ["int64"] [pBind, b "w" ["int64"] 2])
  expectLeft "pathconf-int32-path" (mkTail (ccall pcLabel)
    [pArg, wArg, rwArg] ["int64"] [b "p" ["int32"] 0, wBind])
  expectLeft "fpathconf-addr-fd" (mkTail (ccall fpcLabel)
    [pArg, uArg, rwArg] ["int64"] [pBind, uBind])
  expectLeft "fpathconf-int64-name" (mkTail (ccall fpcLabel)
    [wArg, uArg, rwArg] ["int64"] [wBind, b "u" ["int64"] 4])
  expectLeft "pathconf-missing-name" (mkTail (ccall pcLabel)
    [pArg, rwArg] ["int64"] [pBind])
  expectLeft "pathconf-missing-token" (mkTail (ccall pcLabel)
    [pArg, wArg] ["int64"] [pBind, wBind])
  putStrLn "JvmProductionConf57Check: ok"
