-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the bare @kevent@ terminal transfer (slot
-- kqueueabi, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless).
--
-- * Regression: the pinned shapes were refused (probe22 FAIL
--   64\/65): @KQueue.new9_sat@ (change-only: @eventlist@ null,
--   @nevents@ literal 0) and @new13_sat@ (wait: @changelist@ null,
--   @nchanges@ literal 0), both @ccall unsafe kevent@ with 6
--   non-state args incl. @nevents@, result @[int32]@.
-- * Positive: exact shapes emit @FdWaitOps.nativeKevent@ with the
--   6-arg descriptor preserving @nevents@ and the timespec.
-- * Negative: the @nevents@-dropping 5-arg shape, wrong
--   conv\/safety\/function flag, wrong lanes, missing state token
--   and wrong result reps all refuse fail-closed.
--
-- Integration note: positives require the integrator hookup of
-- 'lowerKeventTransfer' at the @MOp@ callsites (not run this wave).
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
unitName = "main"; moduleName = "KqueueabiCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
kqId, chId, nchId, evId, nevId, tsId :: MstgIdent
kqId = loc "kq" 0; chId = loc "ch" 1; nchId = loc "nch" 2
evId = loc "ev" 3; nevId = loc "nev" 4; tsId = loc "ts" 5
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
kqB, chB, nchB, nchW32B, evB, nevB, nev64B, tsB :: MstgBinder
kqB = b "kq" ["int32"] 0; chB = b "ch" ["addr"] 1
nchB = b "nch" ["int32"] 2; nchW32B = b "nch" ["word32"] 2
evB = b "ev" ["addr"] 3; nevB = b "nev" ["int32"] 4
nev64B = b "nev" ["word64"] 4; tsB = b "ts" ["addr"] 5
kqArg, chArg, nchArg, evArg, nevArg, tsArg, rwArg :: MstgArg
kqArg = MVarArg kqId; chArg = MVarArg chId; nchArg = MVarArg nchId
evArg = MVarArg evId; nevArg = MVarArg nevId; tsArg = MVarArg tsId
rwArg = MVarArg rwId
litI32 :: String -> MstgArg
litI32 v = MLitArg (NumberLit "int32" v)
nullAddr :: MstgArg
nullAddr = MLitArg NullAddrLit
-- new13 (wait): null changelist, literal 0 nchanges, var nevents.
new13Args :: [MstgArg]
new13Args = [kqArg, nullAddr, litI32 "0", evArg, nevArg, tsArg, rwArg]
-- new9 (change-only): var changelist/nchanges, null eventlist, lit 0 nevents.
new9Args :: [MstgArg]
new9Args = [kqArg, chArg, nchArg, nullAddr, litI32 "0", tsArg, rwArg]
stdFormals :: [MstgBinder]
stdFormals = [kqB, chB, nchB, evB, nevB, tsB]
mkMod :: String -> String -> Bool -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety isFn args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety "kevent" isFn) args (map MstgRep resReps) Nothing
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
keventDesc :: String
keventDesc = "(JLjava/lang/Object;JLjava/lang/Object;JLjava/lang/Object;)I"
needles :: [String]
needles = ["ghcjvm/rts/FdWaitOps", "nativeKevent", keventDesc]
main :: IO ()
main = do
  -- (+) regression/positive: exact pinned new13 and new9 shapes.
  expectCall "kevent-new13" (mkMod "ccall" "unsafe" True new13Args ["int32"] stdFormals) needles
  expectCall "kevent-new9" (mkMod "ccall" "unsafe" True new9Args ["int32"] stdFormals) needles
  -- (+) Word32 count, null timeout. Safe must not take this path.
  expectLeft "kevent-safe" (mkMod "ccall" "safe" True new13Args ["int32"] stdFormals)
  expectCall "kevent-unsafe-w32" (mkMod "ccall" "unsafe" True
    [kqArg, chArg, nchArg, evArg, nevArg, nullAddr, rwArg] ["int32"]
    [kqB, chB, nchW32B, evB, nevB]) needles
  -- (-) the nevents-dropping 5-arg shape refuses, never reinterprets.
  expectLeft "kevent-five-arg" (mkMod "ccall" "unsafe" True
    [kqArg, chArg, nchArg, evArg, tsArg, rwArg] ["int32"] stdFormals)
  -- (-) wrong conv/safety/function flag, missing token, wrong reps.
  expectLeft "kevent-capi" (mkMod "capi" "unsafe" True new13Args ["int32"] stdFormals)
  expectLeft "kevent-interruptible" (mkMod "ccall" "interruptible" True new13Args ["int32"] stdFormals)
  expectLeft "kevent-nonfunction" (mkMod "ccall" "unsafe" False new13Args ["int32"] stdFormals)
  expectLeft "kevent-no-token" (mkMod "ccall" "unsafe" True
    [kqArg, nullAddr, litI32 "0", evArg, nevArg, tsArg] ["int32"] stdFormals)
  expectLeft "kevent-wrong-result" (mkMod "ccall" "unsafe" True new13Args ["int64"] stdFormals)
  -- (-) wrong lanes: word64 nevents, word32 kqfd literal.
  expectLeft "kevent-nevents-word64" (mkMod "ccall" "unsafe" True new13Args ["int32"]
    [kqB, chB, nchB, evB, nev64B, tsB])
  expectLeft "kevent-kqfd-word32" (mkMod "ccall" "unsafe" True
    [MLitArg (NumberLit "word32" "3"), nullAddr, litI32 "0", evArg, nevArg, tsArg, rwArg]
    ["int32"] stdFormals)
  putStrLn "JvmProductionKqueueabiCheck: ok"
