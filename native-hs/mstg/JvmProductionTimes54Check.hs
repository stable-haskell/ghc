-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned unix-2.8.8.0 time calls
--   (@foreignTimes@: capi @time@, @times@, @__hsunix_clocks_per_second@)
--   through 'lowerProductionArchive' only (slot statclock54, Goal 0037).
--   Regression: these exact shapes were refused as unsupported
--   foreign statics. Positive: exact owner\/method\/descriptor in
--   class bytes. Negative: wrong convention, safety, arity, reps,
--   value-vs-function flag or state token refuses fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionTimes54Check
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
unitName = "main"; moduleName = "Times54Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
pId, wId :: MstgIdent
pId = loc "p" 0; wId = loc "w" 2
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pArg, wArg, rwArg :: MstgArg
pArg = MVarArg pId; wArg = MVarArg wId; rwArg = MVarArg rwId
pBind, wBind :: MstgBinder
pBind = b "p" ["addr"] 0
wBind = b "w" ["word64"] 2
timeLabel, timesLabel, cpsLabel :: String
timeLabel = "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziTimeZCtime"
timesLabel = "ghczuwrapperZC1ZCunixzm2zi8zi8zi0ZCSystemziPosixziProcessziCommonZCtimes"
cpsLabel = "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziProcessziCommonZCzuzuhsunixzuclockszuperzusecond"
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
  -- (+) regression/positive: the three pinned unix-2.8.8.0 calls.
  expectCall "time" (mkTail (capi timeLabel)
      [pArg, rwArg] ["int64"] [pBind])
    "PosixTimesOps" "time" "(Lghcjvm/rts/Addr;)J"
  expectCall "times" (mkTail (capi timesLabel)
      [pArg, rwArg] ["word64"] [pBind])
    "PosixTimesOps" "times" "(Lghcjvm/rts/Addr;)J"
  expectCall "clocks_per_second" (mkTail (capi cpsLabel)
      [rwArg] ["word64"] [])
    "PosixTimesOps" "clocksPerSecond" "()J"
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "time-ccall" (mkTail (fs "ccall" "unsafe" timeLabel True)
    [pArg, rwArg] ["int64"] [pBind])
  expectLeft "times-safe" (mkTail (fs "capi" "safe" timesLabel True)
    [pArg, rwArg] ["word64"] [pBind])
  expectLeft "clocks_per_second-ccall" (mkTail (fs "ccall" "unsafe" cpsLabel True)
    [rwArg] ["word64"] [])
  expectLeft "time-nonfunction" (mkTail (fs "capi" "unsafe" timeLabel False)
    [pArg, rwArg] ["int64"] [pBind])
  -- (-) malformed result reps refuse.
  expectLeft "time-word64-result" (mkTail (capi timeLabel)
    [pArg, rwArg] ["word64"] [pBind])
  expectLeft "times-int64-result" (mkTail (capi timesLabel)
    [pArg, rwArg] ["int64"] [pBind])
  expectLeft "clocks_per_second-int64-result" (mkTail (capi cpsLabel)
    [rwArg] ["int64"] [])
  -- (-) malformed argument reps / arity / state token refuse.
  expectLeft "times-word64-arg" (mkTail (capi timesLabel)
    [wArg, rwArg] ["word64"] [wBind])
  expectLeft "time-no-addr" (mkTail (capi timeLabel)
    [rwArg] ["int64"] [])
  expectLeft "times-extra-arg" (mkTail (capi timesLabel)
    [pArg, pArg, rwArg] ["word64"] [pBind])
  expectLeft "time-missing-token" (mkTail (capi timeLabel)
    [pArg] ["int64"] [pBind])
  expectLeft "clocks_per_second-extra-arg" (mkTail (capi cpsLabel)
    [pArg, rwArg] ["word64"] [pBind])
  expectLeft "clocks_per_second-no-token" (mkTail (capi cpsLabel)
    [] ["word64"] [])
  putStrLn "JvmProductionTimes54Check: ok"
