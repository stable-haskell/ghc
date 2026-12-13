-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the pinned unix @__hsunix_execvpe@ leg (slot
-- exechs64): @ccall unsafe [addr,addr,addr,State#] -> [int32]@
-- lowered to @PosixExecOps.execvpe (Addr,Addr,Addr)I@ through
-- production lowering (table wired by the integration owner).
--
-- Regression: @System.Posix.Process.Internals.c_execvpe@ was
-- refused as an unsupported foreign call. Positive: addr variables
-- and a null env pointer emit the exact RTS leg. Negative: @safe@
-- and @capi@ twins, other exec labels, wrong result rep, short
-- arity, non-token state, and a lifted lane all refuse.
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
unitName = "main"; moduleName = "Exechs64Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
rwA :: MstgArg
rwA = MVarArg rwId
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
addrB :: String -> Integer -> MstgBinder
addrB n o = b n ["addr"] o
fileB, argvB, envB :: MstgBinder
fileB = addrB "file" 0; argvB = addrB "argv" 1; envB = addrB "env" 2
stB :: MstgBinder
stB = b "st" ["int32"] 3
va :: String -> Integer -> MstgArg
va n o = MVarArg (loc n o)
args :: [MstgArg]
args = [va "file" 0, va "argv" 1, va "env" 2, rwA]
formals :: [MstgBinder]
formals = [fileB, argvB, envB]
-- | Entryless module whose sole bind body is the foreign op itself.
mkMod :: String -> String -> String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety label as resReps fs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label True) as
           (map MstgRep resReps) Nothing
    entryRes = case resReps of
      [] -> "lifted"
      (r:_) -> r
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] fs op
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
label :: String
label = "__hsunix_execvpe"
desc :: [String]
desc = ["ghcjvm/rts/PosixExecOps", "execvpe", "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"]
main :: IO ()
main = do
  -- (+) regression/positive: pinned shape emits its exact leg.
  expectCall "execvpe-vars"
    (mkMod "ccall" "unsafe" label args ["int32"] formals) desc
  -- (+) null env pointer (pinned inherit-environment shape).
  expectCall "execvpe-null-env"
    (mkMod "ccall" "unsafe" label
      [va "file" 0, va "argv" 1, MLitArg NullAddrLit, rwA]
      ["int32"] formals) desc
  -- (-) safe twin, capi twin, and uncapped label spellings.
  expectLeft "safe-twin"
    (mkMod "ccall" "safe" label args ["int32"] formals)
  expectLeft "capi-twin"
    (mkMod "capi" "unsafe" label args ["int32"] formals)
  expectLeft "plain-execvpe"
    (mkMod "ccall" "unsafe" "execvpe" args ["int32"] formals)
  expectLeft "execve-label"
    (mkMod "ccall" "unsafe" "__hsunix_execve" args ["int32"] formals)
  -- (-) wrong result rep and short arity (missing state token).
  expectLeft "wrong-result-rep"
    (mkMod "ccall" "unsafe" label args ["int64"] formals)
  expectLeft "short-arity"
    (mkMod "ccall" "unsafe" label (take 3 args) ["int32"] formals)
  -- (-) non-token state and a lifted carrier on an addr lane.
  expectLeft "nontoken-state"
    (mkMod "ccall" "unsafe" label
      [va "file" 0, va "argv" 1, va "env" 2, va "st" 3]
      ["int32"] (formals ++ [stB]))
  expectLeft "lifted-file"
    (mkMod "ccall" "unsafe" label args ["int32"]
      [b "file" ["lifted"] 0, argvB, envB])
  putStrLn "JvmProductionExechs64Check: ok"
