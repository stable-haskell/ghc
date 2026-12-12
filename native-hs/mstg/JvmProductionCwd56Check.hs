-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the unix getcwd foreign row (slot cwd56):
-- @ccall unsafe static getcwd(addr, word64, void#) -> addr@ lowered
-- to @PosixCwdOps.getcwd(Addr,long)Addr@ through production lowering.
--
-- Regression: the pinned @System.Posix.Directory@ row was refused.
-- Positive: the exact row emits its RTS leg for variable and literal
-- @word64@ size lanes. Negative: @safe@\/@capi@\/non-function twins,
-- wrong result rep, short arity, non-token state, non-@addr@ buffer
-- lane, non-variable buffer, and non-@word64@ size lanes all refuse.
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
unitName = "main"; moduleName = "Cwd56Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
bufB, sizeB :: MstgBinder
bufB = b "buf" ["addr"] 0
sizeB = b "sz" ["word64"] 1
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
-- | Entryless module whose sole bind body is the foreign op itself.
mkMod :: String -> String -> Bool -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety isFn args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety "getcwd" isFn) args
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
leg :: [String]
leg = ["ghcjvm/rts/PosixCwdOps", "getcwd", "(Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;"]
args :: [MstgArg]
args = [v (loc "buf" 0), v (loc "sz" 1), rwA]
formals :: [MstgBinder]
formals = [bufB, sizeB]
main :: IO ()
main = do
  -- (+) regression/positive: pinned row, variable size lane.
  expectCall "getcwd-variable-size"
    (mkMod "ccall" "unsafe" True args ["addr"] formals) leg
  -- (+) literal word64 size lane (PATH_MAX spelling).
  expectCall "getcwd-literal-size"
    (mkMod "ccall" "unsafe" True [v (loc "buf" 0), lit "word64" "4096", rwA]
      ["addr"] [bufB]) leg
  -- (-) safe twin, capi twin, non-function target.
  expectLeft "safe-twin"
    (mkMod "ccall" "safe" True args ["addr"] formals)
  expectLeft "capi-twin"
    (mkMod "capi" "unsafe" True args ["addr"] formals)
  expectLeft "nonfunction-twin"
    (mkMod "ccall" "unsafe" False args ["addr"] formals)
  -- (-) wrong result rep and short arity (missing state token).
  expectLeft "wrong-result-rep"
    (mkMod "ccall" "unsafe" True args ["int64"] formals)
  expectLeft "short-arity"
    (mkMod "ccall" "unsafe" True [v (loc "buf" 0), v (loc "sz" 1)] ["addr"] formals)
  -- (-) non-token state argument.
  expectLeft "nontoken-state"
    (mkMod "ccall" "unsafe" True [v (loc "buf" 0), v (loc "sz" 1), v (loc "sz" 1)]
      ["addr"] formals)
  -- (-) non-addr buffer lane and non-variable buffer operand.
  expectLeft "lifted-buffer"
    (mkMod "ccall" "unsafe" True args ["addr"] [b "buf" ["lifted"] 0, sizeB])
  expectLeft "literal-buffer"
    (mkMod "ccall" "unsafe" True [lit "word64" "0", v (loc "sz" 1), rwA]
      ["addr"] formals)
  -- (-) int64 size lane, variable and literal.
  expectLeft "int64-size-var"
    (mkMod "ccall" "unsafe" True args ["addr"] [bufB, b "sz" ["int64"] 1])
  expectLeft "int64-size-lit"
    (mkMod "ccall" "unsafe" True [v (loc "buf" 0), lit "int64" "4096", rwA]
      ["addr"] [bufB])
  putStrLn "JvmProductionCwd56Check: ok"
