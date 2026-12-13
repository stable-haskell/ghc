-- SPDX-License-Identifier: Apache-2.0
-- | Triad for pinned @ccall unsafe static sigsuspend@ (slot
-- suspend64): @System.Posix.Signals.awaitSignal@.
--
-- Regression: the pinned unsafe row was refused (final60 FAIL
-- @awaitSignal1@). Positive: the exact row emits the suspending
-- terminal transfer to @PosixSuspendOps.sigsuspendSafe@ (queue
-- only; the worker downcall is never a carrier call). Negative:
-- @safe@/@capi@ twins, non-static, wrong reps, short arity,
-- non-token state, and a non-addr set lane all refuse. Runs
-- through production lowering once the integrator wires
-- @lowerForeignSuspend@ at the @MOp@ dispatch.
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
unitName = "main"; moduleName = "Suspend64Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId, setId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
setId = loc "set" 0
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
setB :: MstgBinder
setB = b "set" ["addr"] 0
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
mkMod :: String -> String -> Bool -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety isFn args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety "sigsuspend" isFn) args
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
args :: [MstgArg]
args = [v setId, rwA]
exact :: MstgModule
exact = mkMod "ccall" "unsafe" True args ["int32"] [setB]
main :: IO ()
main = do
  -- (+) regression/positive: exact pinned row emits the transfer.
  expectCall "exact-sigsuspend" exact
    ["ghcjvm/rts/PosixSuspendOps", "sigsuspendSafe"
    , "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)I"]
  -- (-) safe twin, capi twin, non-static.
  expectLeft "safe-twin"
    (mkMod "ccall" "safe" True args ["int32"] [setB])
  expectLeft "capi-twin"
    (mkMod "capi" "unsafe" True args ["int32"] [setB])
  expectLeft "nonstatic"
    (mkMod "ccall" "unsafe" False args ["int32"] [setB])
  -- (-) wrong result rep, short arity, non-token state.
  expectLeft "wrong-result-rep"
    (mkMod "ccall" "unsafe" True args ["int64"] [setB])
  expectLeft "short-arity"
    (mkMod "ccall" "unsafe" True [v setId] ["int32"] [setB])
  expectLeft "nontoken-state"
    (mkMod "ccall" "unsafe" True [v setId, v setId] ["int32"] [setB])
  -- (-) non-addr set lane.
  expectLeft "nonaddr-set"
    (mkMod "ccall" "unsafe" True args ["int32"] [b "set" ["int32"] 0])
  putStrLn "JvmProductionSuspend64Check: ok"
