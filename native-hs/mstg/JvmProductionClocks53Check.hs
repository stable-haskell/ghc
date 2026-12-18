-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned time-1.15 clock calls
--   (@foreignClocks@: capi @gettimeofday@, @clock_gettime@,
--   @clock_getres@, @HS_CLOCK_REALTIME@; ccall
--   @get_current_timezone_seconds@ from
--   @Data.Time.LocalTime.Internal.Foreign@, slot time68) through
--   'lowerProductionArchive' only (slot timerhs53, Goal 0037).
--   Regression: these exact shapes were refused as unsupported
--   foreign statics. Positive: exact owner\/method\/descriptor in
--   class bytes. Negative: wrong convention, safety, arity, reps,
--   value-vs-function flag or state token refuses fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionClocks53Check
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
unitName = "main"; moduleName = "Clocks53Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
pId, qId, wId, tId :: MstgIdent
pId = loc "p" 0; qId = loc "q" 4; wId = loc "w" 2; tId = loc "t" 8
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pArg, qArg, wArg, tArg, rwArg :: MstgArg
pArg = MVarArg pId; qArg = MVarArg qId; wArg = MVarArg wId; rwArg = MVarArg rwId
tArg = MVarArg tId
pBind, qBind, wBind, tBind :: MstgBinder
pBind = b "p" ["addr"] 0
qBind = b "q" ["addr"] 4
wBind = b "w" ["word32"] 2
tBind = b "t" ["int64"] 8
gtLabel, cgtLabel, cgrLabel, crtLabel :: String
gtLabel = "ghczuwrapperZC0ZCtimezm1zi15ZCDataziTimeziClockziInternalziCTimevalZCgettimeofday"
cgtLabel = "ghczuwrapperZC2ZCtimezm1zi15ZCDataziTimeziClockziInternalziCTimespecZCclockzugettime"
cgrLabel = "ghczuwrapperZC1ZCtimezm1zi15ZCDataziTimeziClockziInternalziCTimespecZCclockzugetres"
crtLabel = "ghczuwrapperZC0ZCtimezm1zi15ZCDataziTimeziClockziInternalziCTimespecZCHSzuCLOCKzuREALTIME"
tzsLabel :: String
tzsLabel = "get_current_timezone_seconds"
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
  `isInfixOf` concatMap (BS.unpack . snd) (prodClasses prog)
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
  -- (+) regression/positive: the four pinned time-1.15 calls.
  expectCall "gettimeofday" (mkTail (capi gtLabel)
      [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
    "TimeClockOps" "gettimeofday" "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
  expectCall "clock_gettime" (mkTail (capi cgtLabel)
      [wArg, pArg, rwArg] ["int32"] [wBind, pBind])
    "TimeClockOps" "clockGettime" "(ILghcjvm/rts/Addr;)I"
  expectCall "clock_getres" (mkTail (capi cgrLabel)
      [wArg, pArg, rwArg] ["int32"] [wBind, pBind])
    "TimeClockOps" "clockGetres" "(ILghcjvm/rts/Addr;)I"
  expectCall "clock_REALTIME" (mkTail (capi crtLabel)
      [rwArg] ["word32"] [])
    "TimeClockOps" "hsClockRealtime" "()I"
  -- (+) regression/positive: pinned time-1.15 ccall leg
  -- @CTime -> Ptr CInt -> Ptr CString -> IO CLong@ (slot time68);
  -- this exact shape was refused as an unsupported foreign call.
  expectCall "get_current_timezone_seconds" (mkTail (fs "ccall" "unsafe" tzsLabel True)
      [tArg, pArg, qArg, rwArg] ["int64"] [tBind, pBind, qBind])
    "TimeClockOps" "getCurrentTimezoneSeconds" "(JLghcjvm/rts/Addr;Lghcjvm/rts/Addr;)J"
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "gettimeofday-ccall" (mkTail (fs "ccall" "unsafe" gtLabel True)
    [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
  expectLeft "clock_gettime-safe" (mkTail (fs "capi" "safe" cgtLabel True)
    [wArg, pArg, rwArg] ["int32"] [wBind, pBind])
  expectLeft "clock_getres-ccall" (mkTail (fs "ccall" "unsafe" cgrLabel True)
    [wArg, pArg, rwArg] ["int32"] [wBind, pBind])
  expectLeft "clock_REALTIME-nonfunction" (mkTail (fs "capi" "unsafe" crtLabel False)
    [rwArg] ["word32"] [])
  -- (-) malformed result reps refuse.
  expectLeft "gettimeofday-word32-result" (mkTail (capi gtLabel)
    [pArg, qArg, rwArg] ["word32"] [pBind, qBind])
  expectLeft "clock_gettime-word32-result" (mkTail (capi cgtLabel)
    [wArg, pArg, rwArg] ["word32"] [wBind, pBind])
  expectLeft "clock_getres-int64-result" (mkTail (capi cgrLabel)
    [wArg, pArg, rwArg] ["int64"] [wBind, pBind])
  expectLeft "clock_REALTIME-int32-result" (mkTail (capi crtLabel)
    [rwArg] ["int32"] [])
  -- (-) malformed argument reps / arity / state token refuse.
  expectLeft "clock_gettime-int32-clockid" (mkTail (capi cgtLabel)
    [wArg, pArg, rwArg] ["int32"] [b "w" ["int32"] 2, pBind])
  expectLeft "gettimeofday-clockid-first" (mkTail (capi gtLabel)
    [wArg, pArg, rwArg] ["int32"] [wBind, pBind])
  expectLeft "gettimeofday-one-addr" (mkTail (capi gtLabel)
    [pArg, rwArg] ["int32"] [pBind])
  expectLeft "clock_gettime-swapped" (mkTail (capi cgtLabel)
    [pArg, wArg, rwArg] ["int32"] [wBind, pBind])
  expectLeft "clock_gettime-missing-token" (mkTail (capi cgtLabel)
    [wArg, pArg] ["int32"] [wBind, pBind])
  expectLeft "clock_REALTIME-extra-arg" (mkTail (capi crtLabel)
    [wArg, rwArg] ["word32"] [wBind])
  expectLeft "clock_REALTIME-no-token" (mkTail (capi crtLabel)
    [] ["word32"] [])
  -- (-) wrong convention / safety / function flag for the timezone leg.
  expectLeft "timezone-capi" (mkTail (fs "capi" "unsafe" tzsLabel True)
    [tArg, pArg, qArg, rwArg] ["int64"] [tBind, pBind, qBind])
  expectLeft "timezone-safe" (mkTail (fs "ccall" "safe" tzsLabel True)
    [tArg, pArg, qArg, rwArg] ["int64"] [tBind, pBind, qBind])
  expectLeft "timezone-nonfunction" (mkTail (fs "ccall" "unsafe" tzsLabel False)
    [tArg, pArg, qArg, rwArg] ["int64"] [tBind, pBind, qBind])
  -- (-) malformed result reps for the timezone leg.
  expectLeft "timezone-int32-result" (mkTail (fs "ccall" "unsafe" tzsLabel True)
    [tArg, pArg, qArg, rwArg] ["int32"] [tBind, pBind, qBind])
  -- (-) malformed argument reps / arity / order / state token.
  expectLeft "timezone-addr-time" (mkTail (fs "ccall" "unsafe" tzsLabel True)
    [tArg, pArg, qArg, rwArg] ["int64"] [b "t" ["addr"] 8, pBind, qBind])
  expectLeft "timezone-one-addr" (mkTail (fs "ccall" "unsafe" tzsLabel True)
    [tArg, pArg, rwArg] ["int64"] [tBind, pBind])
  expectLeft "timezone-word32-time" (mkTail (fs "ccall" "unsafe" tzsLabel True)
    [tArg, pArg, qArg, rwArg] ["int64"] [b "t" ["word32"] 8, pBind, qBind])
  expectLeft "timezone-missing-token" (mkTail (fs "ccall" "unsafe" tzsLabel True)
    [tArg, pArg, qArg] ["int64"] [tBind, pBind, qBind])
  putStrLn "JvmProductionClocks53Check: ok"
