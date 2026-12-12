-- SPDX-License-Identifier: Apache-2.0
-- Exercise suspending __hscore_open production lowering and reject malformed variants.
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
unitName = "main"; moduleName = "ParkopenCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
pathId, flagsId, modeId :: MstgIdent
pathId = loc "p" 0; flagsId = loc "fl" 1; modeId = loc "mo" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pathB, flagsB, modeB :: MstgBinder
pathB = b "p" ["addr"] 0; flagsB = b "fl" ["int32"] 1
modeB = b "mo" ["word16"] 2
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
-- | Entryless module whose sole bind body is the foreign op itself.
mkMod :: String -> String -> String -> Bool -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety label isFn args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label isFn) args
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
openArgs :: [MstgArg]
openArgs = [v pathId, v flagsId, v modeId, rwA]
openFormals :: [MstgBinder]
openFormals = [pathB, flagsB, modeB]
desc :: String
desc = "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;JJ)I"
main :: IO ()
main = do
  -- (+) regression/positive: safe __hscore_open, variable lanes.
  expectCall "openSafe"
    (mkMod "ccall" "safe" "__hscore_open" True openArgs ["int32"] openFormals)
    [ "ghcjvm/rts/OpenRequestOps", "openSafe" , desc
    , "ghcjvm/rts/ContinueResume", "clearResultBank" ]
  -- (+) interruptible twin rides its own leg, never the sync unsafe row.
  expectCall "openInterruptible"
    (mkMod "ccall" "interruptible" "__hscore_open" True openArgs ["int32"] openFormals)
    [ "ghcjvm/rts/OpenRequestOps", "openInterruptible" , desc
    , "ghcjvm/rts/ContinueResume" ]
  -- (+) pinned literal lanes for flags/mode.
  expectCall "openSafe-lits"
    (mkMod "ccall" "safe" "__hscore_open" True
      [v pathId, lit "int32" "0", lit "word16" "420", rwA]
      ["int32"] openFormals)
    ["openSafe"]
  -- (+) regression: unsafe twin stays the synchronous PosixFdOps.open row.
  expectCall "openUnsafe-sync"
    (mkMod "ccall" "unsafe" "__hscore_open" True openArgs ["int32"] openFormals)
    ["ghcjvm/rts/PosixFdOps", "open"]
  -- (-) wrong result rep for the pinned suspending shape.
  expectLeft "wrong-result-rep"
    (mkMod "ccall" "safe" "__hscore_open" True openArgs ["int64"] openFormals)
  -- (-) short arity on the interruptible twin.
  expectLeft "short-arity"
    (mkMod "ccall" "interruptible" "__hscore_open" True
      [v pathId, v flagsId, rwA] ["int32"] openFormals)
  -- (-) non-token state argument (addr lane in token position).
  expectLeft "nontoken-state"
    (mkMod "ccall" "safe" "__hscore_open" True
      [v pathId, v flagsId, v modeId, v pathId]
      ["int32"] openFormals)
  -- (-) mode on a word32 lane (pinned word16 only).
  expectLeft "mode-word32"
    (mkMod "ccall" "interruptible" "__hscore_open" True openArgs ["int32"]
      [pathB, flagsB, b "mo" ["word32"] 2])
  -- (-) flags on a word64 lane.
  expectLeft "flags-word64"
    (mkMod "ccall" "safe" "__hscore_open" True openArgs ["int32"]
      [pathB, b "fl" ["word64"] 1, modeB])
  -- (-) path argument on an int32 lane.
  expectLeft "path-int32"
    (mkMod "ccall" "safe" "__hscore_open" True openArgs ["int32"]
      [b "p" ["int32"] 0, flagsB, modeB])
  -- (-) capi convention and non-function target refuse fail-closed.
  expectLeft "capi-conv"
    (mkMod "capi" "safe" "__hscore_open" True openArgs ["int32"] openFormals)
  expectLeft "non-function"
    (mkMod "ccall" "safe" "__hscore_open" False openArgs ["int32"] openFormals)
  putStrLn "JvmProductionParkopenCheck: ok"
