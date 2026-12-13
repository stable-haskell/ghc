-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the interruptible process waits (slot waitops60):
-- @ccall interruptible "waitForProcess"@ and
-- @ccall interruptible "waitpid"@ lowered as terminal transfers to
-- @ProcessWaitOps.waitForProcess@ @(Fiber,long,Addr)I@ and
-- @ProcessWaitOps.waitpid@ @(Fiber,long,Addr,long)I@ through
-- production lowering.
--
-- Regression: both pinned rows were refused (the synchronous table
-- cannot park, so neither may ride it). Positive: both emit their
-- exact RTS leg under @suspendingForeignCall@. The boot library also
-- imports waitpid as unsafe. Its synchronous call must never park.
-- Safe twins, wrong lanes, malformed results and missing tokens refuse.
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
unitName = "main"; moduleName = "Wait60Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
stB :: MstgBinder
stB = b "st" ["int32"] 0
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
hId, oId, pId, sId, xId :: MstgIdent
hId = loc "h" 0; oId = loc "o" 1; pId = loc "p" 0; sId = loc "s" 1; xId = loc "x" 2
-- | Entryless module whose sole bind body is the foreign op itself.
mkMod :: String -> String -> String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety label args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label True) args
           (map MstgRep resReps) Nothing
    entryRes = case resReps of
      [] -> "lifted"
      (r:_) -> r
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] formals op
        (Just [MstgRep entryRes]) Nothing)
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
wfpArgs, wpArgs :: [MstgArg]
wfpArgs = [v hId, v oId, rwA]
wpArgs = [v pId, v sId, v xId, rwA]
wfpFormals, wpFormals :: [MstgBinder]
wfpFormals = [b "h" ["int32"] 0, b "o" ["addr"] 1, stB]
wpFormals = [b "p" ["int32"] 0, b "s" ["addr"] 1, b "x" ["int32"] 2, stB]
main :: IO ()
main = do
  -- (+) regression/positive: both pinned interruptible rows emit their leg.
  expectCall "waitForProcess"
    (mkMod "ccall" "interruptible" "waitForProcess" wfpArgs ["int32"] wfpFormals)
    ["ghcjvm/rts/ProcessWaitOps", "waitForProcess", "(Lghcjvm/rts/Fiber;JLghcjvm/rts/Addr;)I"]
  expectCall "waitpid"
    (mkMod "ccall" "interruptible" "waitpid" wpArgs ["int32"] wpFormals)
    ["ghcjvm/rts/ProcessWaitOps", "waitpid", "(Lghcjvm/rts/Fiber;JLghcjvm/rts/Addr;J)I"]
  -- (-) unsupported safety variants refuse (only interruptible parks).
  expectLeft "wfp-unsafe"
    (mkMod "ccall" "unsafe" "waitForProcess" wfpArgs ["int32"] wfpFormals)
  expectLeft "wp-safe"
    (mkMod "ccall" "safe" "waitpid" wpArgs ["int32"] wpFormals)
  -- Regression: the interruptible handler shadowed the boot import
  -- GHC.Internal.System.Posix.Internals.c_waitpid in archive mode.
  let bootWait = mkMod "ccall" "unsafe" "waitpid" wpArgs ["int32"] wpFormals
  expectCall "boot waitpid" bootWait
    ["ghcjvm/rts/PosixPidOps", "waitpid", "(JLghcjvm/rts/Addr;J)I"]
  case run bootWait of
    Right prog | not (hasUtf8 "ghcjvm/rts/ProcessWaitOps" prog) -> pure ()
    _ -> failCheck "unsafe waitpid used a suspending transfer"
  expectLeft "wp-unsafe-bad-token"
    (mkMod "ccall" "unsafe" "waitpid" [v pId, v sId, v xId, v xId]
      ["int32"] wpFormals)
  -- (-) capi spelling and wrong result rep refuse.
  expectLeft "wfp-capi"
    (mkMod "capi" "interruptible" "waitForProcess" wfpArgs ["int32"] wfpFormals)
  expectLeft "wp-wrong-rep"
    (mkMod "ccall" "interruptible" "waitpid" wpArgs ["int64"] wpFormals)
  -- (-) missing state token (short arity) and non-token state refuse.
  expectLeft "wfp-short-arity"
    (mkMod "ccall" "interruptible" "waitForProcess" [v hId, v oId] ["int32"] wfpFormals)
  expectLeft "wp-nontoken-state"
    (mkMod "ccall" "interruptible" "waitpid" [v pId, v sId, v xId, v xId]
      ["int32"] wpFormals)
  -- (-) word64 handle lane refuses (only int32 admits).
  expectLeft "wfp-word64-handle"
    (mkMod "ccall" "interruptible" "waitForProcess" wfpArgs ["int32"]
      [b "h" ["word64"] 0, b "o" ["addr"] 1, stB])
  putStrLn "JvmProductionWait60Check: ok"
