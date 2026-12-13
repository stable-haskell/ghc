-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned ticker calls (slot timer63,
--   Goal 0037) through 'lowerProductionArchive' only:
--   @capi unsafe@ @stopTimer@ (@[] -> []@ over 'PosixTickerOps',
--   unwired @foreignUnixTicker@ rows) and @ccall safe@
--   @rtsTimerSignal@ (@[] -> [int32]@).
--   Regression: these exact shapes were refused as unsupported
--   foreign statics (final60.tsv: @reservedSignals1@, every
--   @executeFile@ via @pPrPr_disableITimers@). Positive: exact
--   owner/method/descriptor in class bytes. Negative: wrong
--   convention, safety, arity, reps, function flag or state token
--   refuses. Positives require foreignUnixTicker wired into
--   'lowerRtsCall' by the integrator.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionTicker63Check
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
unitName = "main"; moduleName = "Ticker63Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
rwArg :: MstgArg
rwArg = MVarArg rwId
wId :: MstgIdent
wId = loc "w" 2
wArg :: MstgArg
wArg = MVarArg wId
stopLabel, sigLabel :: String
stopLabel = "ghczuwrapperZC7ZCunixzm2zi8zi8zi0ZCSystemziPosixziProcessziInternalsZCstopTimer"
sigLabel = "rtsTimerSignal"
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
mkVoid :: MstgOp -> [MstgArg] -> [MstgBinder] -> MstgModule
mkVoid op args entry = baseMod body [MstgRep "int"] entry
  where
    scrut = MOp op args [] Nothing
    body = MCase scrut (b "ds" [] 9) (MMultiAlt 0)
      [MstgAlt (MDataAlt voidCon) [] (MLit (NumberLit "int" "41"))]
fs :: String -> String -> String -> Bool -> MstgOp
fs conv safety label isFun = MForeignStatic conv safety label isFun
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> String -> String -> IO ()
expectCall label moduled meth desc = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 "ghcjvm/rts/PosixTickerOps" prog
      && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no PosixTickerOps." ++ meth ++ " " ++ desc))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
main :: IO ()
main = do
  -- (+) regression/positive: the two pinned ticker shapes.
  expectCall "stopTimer" (mkVoid (fs "capi" "unsafe" stopLabel True)
      [rwArg] [])
    "stopTimer" "()V"
  expectCall "rtsTimerSignal" (mkTail (fs "ccall" "safe" sigLabel True)
      [rwArg] ["int32"] [])
    "rtsTimerSignal" "()I"
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "stopTimer-ccall" (mkVoid (fs "ccall" "unsafe" stopLabel True)
    [rwArg] [])
  expectLeft "stopTimer-safe" (mkVoid (fs "capi" "safe" stopLabel True)
    [rwArg] [])
  expectLeft "stopTimer-nonfunction" (mkVoid (fs "capi" "unsafe" stopLabel False)
    [rwArg] [])
  expectLeft "rtsTimerSignal-capi" (mkTail (fs "capi" "safe" sigLabel True)
    [rwArg] ["int32"] [])
  expectLeft "rtsTimerSignal-unsafe" (mkTail (fs "ccall" "unsafe" sigLabel True)
    [rwArg] ["int32"] [])
  expectLeft "rtsTimerSignal-nonfunction" (mkTail (fs "ccall" "safe" sigLabel False)
    [rwArg] ["int32"] [])
  -- (-) malformed result reps refuse.
  expectLeft "stopTimer-int32-result" (mkTail (fs "capi" "unsafe" stopLabel True)
    [rwArg] ["int32"] [])
  expectLeft "rtsTimerSignal-void-result" (mkTail (fs "ccall" "safe" sigLabel True)
    [rwArg] [] [])
  expectLeft "rtsTimerSignal-word32-result" (mkTail (fs "ccall" "safe" sigLabel True)
    [rwArg] ["word32"] [])
  expectLeft "rtsTimerSignal-int64-result" (mkTail (fs "ccall" "safe" sigLabel True)
    [rwArg] ["int64"] [])
  -- (-) malformed arity / lanes / state token refuse.
  expectLeft "stopTimer-extra-arg" (mkVoid (fs "capi" "unsafe" stopLabel True)
    [wArg, rwArg] [b "w" ["int32"] 2])
  expectLeft "stopTimer-no-token" (mkVoid (fs "capi" "unsafe" stopLabel True)
    [] [])
  expectLeft "rtsTimerSignal-extra-arg" (mkTail (fs "ccall" "safe" sigLabel True)
    [wArg, rwArg] ["int32"] [b "w" ["int32"] 2])
  expectLeft "rtsTimerSignal-no-token" (mkTail (fs "ccall" "safe" sigLabel True)
    [] ["int32"] [])
  putStrLn "JvmProductionTicker63Check: ok"
