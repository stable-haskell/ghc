-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the process-1.6.29.0 @runInteractiveProcess@ row (slot
-- process59): the exact pinned @ccall unsafe static@ 13-operand shape
-- lowered to @PosixSpawnOps.runInteractiveProcess@ over the real
-- @DirectoryAndProcessOps.spawnProcessFd@.
--
-- Regression: the pinned unsafe ABI was refused. Positive: the exact
-- shape emits its RTS leg with the full descriptor. Negative: @safe@\/
-- @capi@ twins, wrong result rep, short arity, non-token state, and
-- wrong-lane fd\/flags\/pointer operands all refuse.
--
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
unitName = "main"; moduleName = "Spawn59Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId, stId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
stId = loc "st" 0
b :: String -> String -> Integer -> MstgBinder
b n r o = MstgBinder (loc n o) [MstgRep r] Nothing
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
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
-- Pinned operand reps: argv, cwd, env (addr), fds (int32 x3), out slots
-- (addr x3), child group/user (addr x2), flags (int32), failedDoing (addr).
laneReps :: [String]
laneReps = ["addr","addr","addr","int32","int32","int32",
            "addr","addr","addr","addr","addr","int32","addr"]
argIds :: [MstgIdent]
argIds = [loc ("a" ++ show i) (fromIntegral i) | i <- [0 :: Int .. 12]]
argNames :: [String]
argNames = ["a" ++ show i | i <- [0 :: Int .. 12]]
formals :: [MstgBinder]
formals = zipWith3 b argNames laneReps [0 .. 12]
formalsWith :: Int -> String -> [MstgBinder]
formalsWith idx rep = zipWith3
  (\j n r -> b n (if j == fromIntegral idx then rep else r) j)
  [0 .. 12] argNames laneReps
args :: [MstgArg]
args = map v argIds ++ [rwA]
exactDesc :: String
exactDesc = "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;JJJ"
  ++ "Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;"
  ++ "Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)I"
main :: IO ()
main = do
  -- (+) regression/positive: the exact pinned shape emits its RTS leg.
  expectCall "exact-shape"
    (mkMod "ccall" "unsafe" "runInteractiveProcess" args ["int32"] formals)
    ["ghcjvm/rts/PosixSpawnOps", "runInteractiveProcess", exactDesc]
  -- (-) safe twin, capi twin, wrong result rep.
  expectLeft "safe-twin"
    (mkMod "ccall" "safe" "runInteractiveProcess" args ["int32"] formals)
  expectLeft "capi-twin"
    (mkMod "capi" "unsafe" "runInteractiveProcess" args ["int32"] formals)
  expectLeft "wrong-result-rep"
    (mkMod "ccall" "unsafe" "runInteractiveProcess" args ["int64"] formals)
  -- (-) short arity (state token only) and non-token trailing arg.
  expectLeft "short-arity"
    (mkMod "ccall" "unsafe" "runInteractiveProcess"
      (map v (take 12 argIds) ++ [rwA]) ["int32"] formals)
  expectLeft "nontoken-state"
    (mkMod "ccall" "unsafe" "runInteractiveProcess"
      (map v argIds ++ [v stId]) ["int32"] (formals ++ [b "st" "int32" 0]))
  -- (-) wrong-lane operands: word64 fd lane (a3), int32 argv lane (a0).
  expectLeft "word64-fd-lane"
    (mkMod "ccall" "unsafe" "runInteractiveProcess" args ["int32"] (formalsWith 3 "word64"))
  expectLeft "int32-argv-lane"
    (mkMod "ccall" "unsafe" "runInteractiveProcess" args ["int32"] (formalsWith 0 "int32"))
  putStrLn "JvmProductionSpawn59Check: ok"
