-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for poll/kqueue/kevent foreign statics (slot
-- ffiwaits, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless). Regression: pinned @poll@
-- ($wc_pollLoop safe / new5 unsafe) and @kqueue@ (new1 unsafe) were
-- refused (probe16 FAIL 27/44/71). Positive: exact @ccall safe|unsafe@
-- shapes emit the synchronous @FdWaitOps@ legs. Negative: wrong
-- conv/safety/lanes/token/result and every @kevent@ shape refuse.
-- Pinned @kevent@ has 6 non-state args incl. @nevents@ (new9/new13)
-- but @FdWaitOps.nativeKevent@ takes 5 params, so no accurate call
-- exists yet. Positives require the integrator hookup of
-- 'foreignPoll'/'lowerFdWaitForeign' in JvmProductionLower.
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "FfiwaitsCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
addrId, nfdsId, timeoutId, kqfdId :: MstgIdent
addrId = loc "p" 1; nfdsId = loc "n" 2; timeoutId = loc "t" 3; kqfdId = loc "kq" 0
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
addrArg, nfdsArg, timeoutArg, kqfdArg, rwArg :: MstgArg
addrArg = MVarArg addrId; nfdsArg = MVarArg nfdsId
timeoutArg = MVarArg timeoutId; kqfdArg = MVarArg kqfdId; rwArg = MVarArg rwId
addrB, timeoutB, kqfdB, nfds32B, nfds64B, nfdsI32B, stB :: MstgBinder
addrB = b "p" ["addr"] 1; timeoutB = b "t" ["int32"] 3; kqfdB = b "kq" ["int32"] 0
stB = b "s" ["void"] 3
nfds32B = b "n" ["word32"] 2; nfds64B = b "n" ["word64"] 2; nfdsI32B = b "n" ["int32"] 2
litI32 :: String -> MstgArg
litI32 v = MLitArg (NumberLit "int32" v)
nullAddr :: MstgArg
nullAddr = MLitArg NullAddrLit
mkMod :: String -> String -> String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety label args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label True) args (map MstgRep resReps) Nothing
    entryRes = case resReps of { [] -> "lifted"; (r:_) -> r }
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] formals op (Just [MstgRep entryRes]) Nothing)
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label m needles = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
pollDesc, kqueueDesc :: String
pollDesc = "(Ljava/lang/Object;JJ)I"; kqueueDesc = "()I"
pollFormals :: [MstgBinder]
pollFormals = [addrB, nfds32B, timeoutB]
pollNeedles, kqueueNeedles :: [String]
pollNeedles = ["ghcjvm/rts/FdWaitOps", "nativePoll", pollDesc]
kqueueNeedles = ["ghcjvm/rts/FdWaitOps", "nativeKqueue", kqueueDesc]
main :: IO ()
main = do
  -- (+) regression/positive: safe poll var lanes + literal max timeout.
  expectCall "poll-safe" (mkMod "ccall" "safe" "poll"
    [addrArg, nfdsArg, timeoutArg, rwArg] ["int32"] pollFormals) pollNeedles
  expectCall "poll-safe-litmax" (mkMod "ccall" "safe" "poll"
    [addrArg, nfdsArg, litI32 "2147483647", rwArg] ["int32"] pollFormals) pollNeedles
  -- (+) unsafe poll literal zero (new5) and the int32 nfds lane.
  expectCall "poll-unsafe-lit0" (mkMod "ccall" "unsafe" "poll"
    [addrArg, nfdsArg, litI32 "0", rwArg] ["int32"] pollFormals) pollNeedles
  expectCall "poll-int32nfds" (mkMod "ccall" "unsafe" "poll"
    [addrArg, nfdsArg, timeoutArg, rwArg] ["int32"] [addrB, nfdsI32B, timeoutB]) pollNeedles
  -- (+) kqueue unsafe (new1) and safe twin: (void#) -> int32.
  expectCall "kqueue-unsafe" (mkMod "ccall" "unsafe" "kqueue" [rwArg] ["int32"] [stB]) kqueueNeedles
  expectCall "kqueue-safe" (mkMod "ccall" "safe" "kqueue" [rwArg] ["int32"] [stB]) kqueueNeedles
  -- (-) wrong conv/safety, wrong lanes, missing token, wrong result.
  expectLeft "poll-capi" (mkMod "capi" "safe" "poll"
    [addrArg, nfdsArg, timeoutArg, rwArg] ["int32"] pollFormals)
  expectLeft "poll-interruptible" (mkMod "ccall" "interruptible" "poll"
    [addrArg, nfdsArg, timeoutArg, rwArg] ["int32"] pollFormals)
  expectLeft "poll-nfds-word64" (mkMod "ccall" "unsafe" "poll"
    [addrArg, nfdsArg, timeoutArg, rwArg] ["int32"] [addrB, nfds64B, timeoutB])
  expectLeft "poll-timeout-word32" (mkMod "ccall" "unsafe" "poll"
    [addrArg, nfdsArg, MLitArg (NumberLit "word32" "0"), rwArg] ["int32"] pollFormals)
  expectLeft "poll-no-token" (mkMod "ccall" "unsafe" "poll"
    [addrArg, nfdsArg, timeoutArg] ["int32"] pollFormals)
  expectLeft "poll-wrong-result" (mkMod "ccall" "unsafe" "poll"
    [addrArg, nfdsArg, timeoutArg, rwArg] ["int64"] pollFormals)
  -- (-) kevent pinned shapes (7 args incl. state, with nevents) and
  -- the inaccurate 5-arg non-state Java shape: all refused.
  expectLeft "kevent-new13" (mkMod "ccall" "unsafe" "kevent"
    [kqfdArg, nullAddr, litI32 "0", addrArg, timeoutArg, addrArg, rwArg]
    ["int32"] [kqfdB, addrB, timeoutB])
  expectLeft "kevent-new9" (mkMod "ccall" "unsafe" "kevent"
    [kqfdArg, addrArg, timeoutArg, nullAddr, litI32 "0", addrArg, rwArg]
    ["int32"] [kqfdB, addrB, timeoutB])
  expectLeft "kevent-five-arg" (mkMod "ccall" "unsafe" "kevent"
    [kqfdArg, addrArg, timeoutArg, addrArg, addrArg, rwArg]
    ["int32"] [kqfdB, addrB, timeoutB])
  putStrLn "JvmProductionFfiwaitsCheck: ok"
