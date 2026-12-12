-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned unix signal-set calls
--   (@foreignSigset@: capi @sigdelset@, @sigfillset@,
--   @sigismember@) through 'lowerProductionArchive' only
--   (slot sigset54, Goal 0037).
--   Regression: these exact shapes were refused as unsupported
--   foreign statics. Positive: exact owner\/method\/descriptor in
--   class bytes. Negative: wrong convention, safety, arity, reps,
--   value-vs-function flag or state token refuses fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionSigset54Check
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
unitName = "main"; moduleName = "Sigset54Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
pId, sId :: MstgIdent
pId = loc "p" 0; sId = loc "s" 4
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pArg, sArg, rwArg :: MstgArg
pArg = MVarArg pId; sArg = MVarArg sId; rwArg = MVarArg rwId
pBind, sBind :: MstgBinder
pBind = b "p" ["addr"] 0
sBind = b "s" ["int32"] 4
delLabel, fillLabel, memLabel :: String
delLabel = "ghczuwrapperZC2ZCunixzm2zi8zi8zi0ZCSystemziPosixziSignalsZCsigdelset"
fillLabel = "ghczuwrapperZC1ZCunixzm2zi8zi8zi0ZCSystemziPosixziSignalsZCsigfillset"
memLabel = "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziSignalsZCsigismember"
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
capi :: String -> MstgOp
capi label = fs "capi" "unsafe" label True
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
  -- (+) regression/positive: the three pinned unix sigset calls.
  expectCall "sigdelset" (mkTail (capi delLabel)
      [pArg, sArg, rwArg] ["int32"] [pBind, sBind])
    "PosixSigsetOps" "sigdelset" "(Lghcjvm/rts/Addr;J)I"
  expectCall "sigfillset" (mkTail (capi fillLabel)
      [pArg, rwArg] ["int32"] [pBind])
    "PosixSigsetOps" "sigfillset" "(Lghcjvm/rts/Addr;)I"
  expectCall "sigismember" (mkTail (capi memLabel)
      [pArg, sArg, rwArg] ["int32"] [pBind, sBind])
    "PosixSigsetOps" "sigismember" "(Lghcjvm/rts/Addr;J)I"
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "sigdelset-ccall" (mkTail (fs "ccall" "unsafe" delLabel True)
    [pArg, sArg, rwArg] ["int32"] [pBind, sBind])
  expectLeft "sigfillset-safe" (mkTail (fs "capi" "safe" fillLabel True)
    [pArg, rwArg] ["int32"] [pBind])
  expectLeft "sigismember-ccall" (mkTail (fs "ccall" "unsafe" memLabel True)
    [pArg, sArg, rwArg] ["int32"] [pBind, sBind])
  expectLeft "sigdelset-nonfunction" (mkTail (fs "capi" "unsafe" delLabel False)
    [pArg, sArg, rwArg] ["int32"] [pBind, sBind])
  -- (-) malformed result reps refuse.
  expectLeft "sigdelset-word32-result" (mkTail (capi delLabel)
    [pArg, sArg, rwArg] ["word32"] [pBind, sBind])
  expectLeft "sigfillset-int64-result" (mkTail (capi fillLabel)
    [pArg, rwArg] ["int64"] [pBind])
  expectLeft "sigismember-word32-result" (mkTail (capi memLabel)
    [pArg, sArg, rwArg] ["word32"] [pBind, sBind])
  -- (-) malformed argument reps / arity / state token refuse.
  expectLeft "sigdelset-int64-signo" (mkTail (capi delLabel)
    [pArg, sArg, rwArg] ["int32"] [pBind, b "s" ["int64"] 4])
  expectLeft "sigdelset-swapped" (mkTail (capi delLabel)
    [sArg, pArg, rwArg] ["int32"] [pBind, sBind])
  expectLeft "sigdelset-missing-token" (mkTail (capi delLabel)
    [pArg, sArg] ["int32"] [pBind, sBind])
  expectLeft "sigfillset-extra-arg" (mkTail (capi fillLabel)
    [pArg, sArg, rwArg] ["int32"] [pBind, sBind])
  expectLeft "sigismember-signo-first" (mkTail (capi memLabel)
    [sArg, pArg, rwArg] ["int32"] [pBind, sBind])
  expectLeft "sigismember-no-token" (mkTail (capi memLabel)
    [pArg, sArg] ["int32"] [pBind, sBind])
  putStrLn "JvmProductionSigset54Check: ok"
