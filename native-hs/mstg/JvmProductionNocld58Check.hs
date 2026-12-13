-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the mutable @nocldstop@ cell lowering (slot nocld58):
-- @readIntOffAddr#@ \\/ @writeIntOffAddr#@ over the literal
-- @LabelLit "nocldstop" "data"@ carrier to
-- @PosixSignalOps.readNoCldstop@ \\/ @writeNoCldstop@ through
-- production lowering only.
--
-- Regression: the literal data carrier was refused by the generic
-- @Addr@ carrier lane. Positive: exact owner\\/method\\/descriptor
-- for read and write, literal and variable values. Negative: the
-- pure @indexIntOffAddr#@ twin, a @function@ label,
-- nonzero or variable index, wrong result reps, and a non-token
-- state argument all refuse fail-closed (never folded, never an
-- immutable store).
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
unitName = "main"; moduleName = "Nocld58Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
v :: MstgIdent -> MstgArg
v = MVarArg
valB :: MstgBinder
valB = b "val" ["int"] 0
idxB :: MstgBinder
idxB = b "idx" ["int"] 4
valArg, idxArg, rwArg :: MstgArg
valArg = v (loc "val" 0); idxArg = v (loc "idx" 4); rwArg = v rwId
cell :: String -> MstgArg
cell what = MLitArg (LabelLit "nocldstop" what)
lit0, lit1 :: MstgArg
lit0 = MLitArg (NumberLit "int" "0"); lit1 = MLitArg (NumberLit "int" "1")
mkMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod name args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MPrimOp name) args (map MstgRep resReps) Nothing
    inputs = if null formals then [MstgBinder (loc "s" 88) [] Nothing] else formals
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] inputs op
        (Just (map MstgRep resReps)) Nothing)
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> String -> String -> IO ()
expectCall label moduled meth desc = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 "ghcjvm/rts/PosixSignalOps" prog
      && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no PosixSignalOps." ++ meth ++ " " ++ desc))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
readName, writeName :: String
readName = "readIntOffAddr#"; writeName = "writeIntOffAddr#"
main :: IO ()
main = do
  -- (+) regression/positive: literal data carrier at index 0.
  expectCall "read" (mkMod readName [cell "data", lit0, rwArg] ["int"] [])
    "readNoCldstop" "()J"
  expectCall "write-lit" (mkMod writeName [cell "data", lit0, lit1, rwArg] [] [])
    "writeNoCldstop" "(J)V"
  expectCall "write-var" (mkMod writeName [cell "data", lit0, valArg, rwArg]
      [] [valB]) "writeNoCldstop" "(J)V"
  -- (-) pure twin (no state): the stateful distinction is load-bearing.
  expectLeft "pure-index-twin"
    (mkMod "indexIntOffAddr#" [cell "data", lit0] ["int"] [])
  -- (-) function label, foreign label: only literal data admits.
  expectLeft "function-label"
    (mkMod readName [cell "function", lit0, rwArg] ["int"] [])
  -- (-) bounds: nonzero literal and variable index refuse.
  expectLeft "index-one"
    (mkMod readName [cell "data", lit1, rwArg] ["int"] [])
  expectLeft "index-var"
    (mkMod writeName [cell "data", idxArg, lit1, rwArg] [] [idxB])
  -- (-) wrong result reps on both legs.
  expectLeft "read-word64-rep"
    (mkMod readName [cell "data", lit0, rwArg] ["word64"] [])
  expectLeft "write-int-rep"
    (mkMod writeName [cell "data", lit0, lit1, rwArg] ["int"] [])
  -- (-) non-token state and short arity refuse.
  expectLeft "nontoken-state"
    (mkMod readName [cell "data", lit0, valArg] ["int"] [valB])
  expectLeft "read-short-arity"
    (mkMod readName [cell "data", lit0] ["int"] [])
  expectLeft "write-short-arity"
    (mkMod writeName [cell "data", lit0, lit1] [] [])
  putStrLn "JvmProductionNocld58Check: ok"
