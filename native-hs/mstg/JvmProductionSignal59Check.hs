-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned signal-send calls (@foreignUnixSignal@:
-- ccall unsafe @kill@, @killpg@, @raise@) through
-- 'lowerProductionArchive' only (slot signal59, Goal 0037).
--   Regression: these exact shapes were refused as unsupported
--   foreign statics. Positive: exact owner\/method\/descriptor in
--   class bytes. Negative: wrong convention, safety, arity, reps,
--   value-vs-function flag or state token refuses fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionSignal59Check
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
unitName = "main"; moduleName = "Signal59Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
pId, sId :: MstgIdent
pId = loc "p" 0; sId = loc "s" 2
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pArg, sArg, rwArg :: MstgArg
pArg = MVarArg pId; sArg = MVarArg sId; rwArg = MVarArg rwId
pBind, sBind :: MstgBinder
pBind = b "p" ["int32"] 0
sBind = b "s" ["int32"] 2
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
  -- (+) regression/positive: the three pinned ccall unsafe rows.
  expectCall "kill" (mkTail (ccall "kill")
      [pArg, sArg, rwArg] ["int32"] [pBind, sBind])
    "PosixPidOps" "kill" "(JJ)I"
  expectCall "killpg" (mkTail (ccall "killpg")
      [pArg, sArg, rwArg] ["int32"] [pBind, sBind])
    "PosixSignalSendOps" "killpg" "(JJ)I"
  expectCall "raise" (mkTail (ccall "raise")
      [sArg, rwArg] ["int32"] [sBind])
    "PosixSignalSendOps" "raise" "(J)I"
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "kill-capi" (mkTail (fs "capi" "unsafe" "kill" True)
    [pArg, sArg, rwArg] ["int32"] [pBind, sBind])
  expectLeft "killpg-safe" (mkTail (fs "ccall" "safe" "killpg" True)
    [pArg, sArg, rwArg] ["int32"] [pBind, sBind])
  expectLeft "raise-safe" (mkTail (fs "ccall" "safe" "raise" True)
    [sArg, rwArg] ["int32"] [sBind])
  expectLeft "raise-nonfunction" (mkTail (fs "ccall" "unsafe" "raise" False)
    [sArg, rwArg] ["int32"] [sBind])
  expectLeft "kill-wrong-label" (mkTail (ccall "Kill")
    [pArg, sArg, rwArg] ["int32"] [pBind, sBind])
  -- (-) malformed result reps refuse.
  expectLeft "kill-word32-result" (mkTail (ccall "kill")
    [pArg, sArg, rwArg] ["word32"] [pBind, sBind])
  expectLeft "killpg-int64-result" (mkTail (ccall "killpg")
    [pArg, sArg, rwArg] ["int64"] [pBind, sBind])
  expectLeft "raise-word32-result" (mkTail (ccall "raise")
    [sArg, rwArg] ["word32"] [sBind])
  -- (-) malformed argument reps / arity / state token refuse.
  expectLeft "kill-int64-pid" (mkTail (ccall "kill")
    [pArg, sArg, rwArg] ["int32"] [b "p" ["int64"] 0, sBind])
  expectLeft "raise-int64-sig" (mkTail (ccall "raise")
    [sArg, rwArg] ["int32"] [b "s" ["int64"] 2])
  expectLeft "kill-one-arg" (mkTail (ccall "kill")
    [pArg, rwArg] ["int32"] [pBind])
  expectLeft "raise-two-args" (mkTail (ccall "raise")
    [pArg, sArg, rwArg] ["int32"] [pBind, sBind])
  expectLeft "kill-missing-token" (mkTail (ccall "kill")
    [pArg, sArg] ["int32"] [pBind, sBind])
  expectLeft "raise-no-token" (mkTail (ccall "raise")
    [sArg] ["int32"] [sBind])
  putStrLn "JvmProductionSignal59Check: ok"
