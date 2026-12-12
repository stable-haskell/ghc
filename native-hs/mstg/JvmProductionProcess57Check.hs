-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned process-1.6.29.0 unsafe child calls
--   (@foreignUnixChild@: @ccall unsafe getProcessExitCode@ with the
--   out-pointer leg, @ccall unsafe terminateProcess@) through
--   'lowerProductionArchive' only (slot process57, Goal 0037).
--   Regression: these exact shapes were refused as unsupported
--   foreign statics. Positive: exact owner\/method\/descriptor in
--   class bytes. Negative: wrong convention, safety, arity, reps,
--   value-vs-function flag, state token, and the deliberately
--   unimplemented interruptible @waitForProcess@ refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionProcess57Check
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
unitName = "main"; moduleName = "Process57Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
pId, hId :: MstgIdent
pId = loc "p" 0; hId = loc "h" 1
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pArg, hArg, rwArg :: MstgArg
pArg = MVarArg pId; hArg = MVarArg hId; rwArg = MVarArg rwId
pBind, hBind :: MstgBinder
pBind = b "p" ["addr"] 0
hBind = b "h" ["int32"] 1
getLabel, termLabel, waitLabel :: String
getLabel = "getProcessExitCode"
termLabel = "terminateProcess"
waitLabel = "waitForProcess"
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
unsafe :: String -> MstgOp
unsafe label = fs "ccall" "unsafe" label True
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
  -- (+) regression/positive: the two pinned unsafe process calls.
  expectCall "getProcessExitCode" (mkTail (unsafe getLabel)
      [hArg, pArg, rwArg] ["int32"] [hBind, pBind])
    "DirectoryAndProcessOps" "getProcessExitCode" "(JLghcjvm/rts/Addr;)I"
  expectCall "terminateProcess" (mkTail (unsafe termLabel)
      [hArg, rwArg] ["int32"] [hBind])
    "DirectoryAndProcessOps" "terminateProcess" "(J)I"
  -- (-) interruptible waitForProcess is deliberately not implemented.
  expectLeft "waitForProcess-interruptible" (mkTail
    (fs "ccall" "interruptible" waitLabel True)
      [hArg, rwArg] ["int32"] [hBind])
  expectLeft "waitForProcess-unsafe" (mkTail (unsafe waitLabel)
    [hArg, pArg, rwArg] ["int32"] [hBind, pBind])
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "getProcessExitCode-capi" (mkTail (fs "capi" "unsafe" getLabel True)
    [hArg, pArg, rwArg] ["int32"] [hBind, pBind])
  expectLeft "terminateProcess-safe" (mkTail (fs "ccall" "safe" termLabel True)
    [hArg, rwArg] ["int32"] [hBind])
  expectLeft "getProcessExitCode-nonfunction" (mkTail
    (fs "ccall" "unsafe" getLabel False)
      [hArg, pArg, rwArg] ["int32"] [hBind, pBind])
  -- (-) malformed result reps refuse.
  expectLeft "getProcessExitCode-word32-result" (mkTail (unsafe getLabel)
    [hArg, pArg, rwArg] ["word32"] [hBind, pBind])
  expectLeft "terminateProcess-int64-result" (mkTail (unsafe termLabel)
    [hArg, rwArg] ["int64"] [hBind])
  -- (-) malformed argument reps / arity / state token refuse.
  expectLeft "getProcessExitCode-int64-handle" (mkTail (unsafe getLabel)
    [hArg, pArg, rwArg] ["int32"] [b "h" ["int64"] 1, pBind])
  expectLeft "getProcessExitCode-swapped" (mkTail (unsafe getLabel)
    [pArg, hArg, rwArg] ["int32"] [hBind, pBind])
  expectLeft "getProcessExitCode-missing-out" (mkTail (unsafe getLabel)
    [hArg, rwArg] ["int32"] [hBind])
  expectLeft "terminateProcess-extra-out" (mkTail (unsafe termLabel)
    [hArg, pArg, rwArg] ["int32"] [hBind, pBind])
  expectLeft "terminateProcess-missing-token" (mkTail (unsafe termLabel)
    [hArg] ["int32"] [hBind])
  putStrLn "JvmProductionProcess57Check: ok"
