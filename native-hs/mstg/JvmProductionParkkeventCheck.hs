-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the capi SAFE @kevent@ wrapper transfer (slot
-- parkkevent, Goal 0037), through the public emitter only.
--
-- * Regression: probe28 FAIL 65 refused the pinned wrapper
--   @ghczuwrapper...KQueueZCkevent@ (@capi safe@ static, result
--   @[int32]@) in @KQueue.new13@: ord 22 (timespec variable) and
--   ord 27 (nullAddr timespec), both @[kq,null,0,ev,nev,ts,void#]@.
-- * Positive: exact shapes emit the capability-releasing
--   @FdWaitOps.nativeKeventSafe(Fiber,...)I@ with a
--   @ContinueResume@ frame installed, never the synchronous leg;
--   the bare @ccall unsafe kevent@ shape keeps its old emission.
-- * Negative: wrong twins (unsafe\/interruptible wrapper, ccall
--   safe wrapper, capi safe bare), word32 nchanges on the wrapper,
--   word64 nevents, missing state token and wrong result reps
--   all refuse fail-closed.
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
unitName = "main"; moduleName = "ParkkeventCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
kqId, evId, nevId, tsId :: MstgIdent
kqId = loc "kq" 0; evId = loc "ev" 3; nevId = loc "nev" 4; tsId = loc "ts" 5
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
kqB, nchB, nchW32B, evB, nevB, nev64B, tsB :: MstgBinder
kqB = b "kq" ["int32"] 0; nchB = b "nch" ["int32"] 2
nchW32B = b "nch" ["word32"] 2; evB = b "ev" ["addr"] 3
nevB = b "nev" ["int32"] 4; nev64B = b "nev" ["word64"] 4; tsB = b "ts" ["addr"] 5
kqArg, evArg, nevArg, tsArg, rwArg :: MstgArg
kqArg = MVarArg kqId; evArg = MVarArg evId; nevArg = MVarArg nevId
tsArg = MVarArg tsId; rwArg = MVarArg rwId
lit0, nullAddr :: MstgArg
lit0 = MLitArg (NumberLit "int32" "0"); nullAddr = MLitArg NullAddrLit
wrapper :: String
wrapper = "ghczuwrapperZC0ZCghczminternalZCGHCziInternalziEventziKQueueZCkevent"
new13Ts, new13Null :: [MstgArg]
new13Ts = [kqArg, nullAddr, lit0, evArg, nevArg, tsArg, rwArg]
new13Null = [kqArg, nullAddr, lit0, evArg, nevArg, nullAddr, rwArg]
stdFormals :: [MstgBinder]
stdFormals = [kqB, nchB, evB, nevB, tsB]
mkMod :: String -> String -> Bool -> String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety isFn label args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label isFn) args (map MstgRep resReps) Nothing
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
safeDesc, bareDesc :: String
safeDesc = "(Lghcjvm/rts/Fiber;JLjava/lang/Object;JLjava/lang/Object;JLjava/lang/Object;)I"
bareDesc = "(JLjava/lang/Object;JLjava/lang/Object;JLjava/lang/Object;)I"
safeNeedles, bareNeedles :: [String]
safeNeedles = ["ghcjvm/rts/FdWaitOps", "nativeKeventSafe", safeDesc, "ghcjvm/rts/ContinueResume"]
bareNeedles = ["ghcjvm/rts/FdWaitOps", "nativeKevent", bareDesc]
main :: IO ()
main = do
  -- (+) regression/positive: pinned ord22 (timespec var) and ord27 (null ts).
  expectCall "parkkevent-ord22" (mkMod "capi" "safe" True wrapper new13Ts ["int32"] stdFormals) safeNeedles
  expectCall "parkkevent-ord27" (mkMod "capi" "safe" True wrapper new13Null ["int32"] stdFormals) safeNeedles
  -- (+) bare ccall unsafe shape preserved verbatim.
  expectCall "parkkevent-bare" (mkMod "ccall" "unsafe" True "kevent" new13Ts ["int32"] stdFormals) bareNeedles
  -- (-) wrong twins refuse, never substitute safety.
  expectLeft "parkkevent-wrapper-unsafe" (mkMod "capi" "unsafe" True wrapper new13Ts ["int32"] stdFormals)
  expectLeft "parkkevent-wrapper-interruptible" (mkMod "capi" "interruptible" True wrapper new13Ts ["int32"] stdFormals)
  expectLeft "parkkevent-wrapper-ccall-safe" (mkMod "ccall" "safe" True wrapper new13Ts ["int32"] stdFormals)
  expectLeft "parkkevent-bare-capi-safe" (mkMod "capi" "safe" True "kevent" new13Ts ["int32"] stdFormals)
  expectLeft "parkkevent-nonfunction" (mkMod "capi" "safe" False wrapper new13Ts ["int32"] stdFormals)
  -- (-) wrong lanes, arity, token, result.
  expectLeft "parkkevent-nch-word32" (mkMod "capi" "safe" True wrapper [kqArg, nullAddr, MVarArg (loc "nch" 2), evArg, nevArg, tsArg, rwArg] ["int32"] [kqB, nchW32B, evB, nevB, tsB])
  expectLeft "parkkevent-nev-word64" (mkMod "capi" "safe" True wrapper new13Ts ["int32"] [kqB, nchB, evB, nev64B, tsB])
  expectLeft "parkkevent-no-token" (mkMod "capi" "safe" True wrapper [kqArg, nullAddr, lit0, evArg, nevArg, nullAddr] ["int32"] stdFormals)
  expectLeft "parkkevent-wrong-result" (mkMod "capi" "safe" True wrapper new13Ts ["int64"] stdFormals)
  putStrLn "JvmProductionParkkeventCheck: ok"
