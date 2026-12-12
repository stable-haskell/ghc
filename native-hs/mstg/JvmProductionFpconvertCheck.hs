-- | Focused triad for JVM Int#\/Float#\/Double# conversions in
-- 'JvmProductionLower' (slot fpconvert, Goal 0037), through the
-- public emitter only: 'lowerProductionArchive' over a one-bind
-- closure module whose body is a single @MPrimOp@, no helper
-- exports used. Regression: the six conversions refused as
-- \"unsupported primop\" (no conversion opcode beyond @l2i@\/@i2l@).
-- Positive: exact JVM opcode (@l2f@\/@l2d@\/@f2d@\/@d2f@\/@f2l@\/
-- @d2l@, signed 64-bit, never @f2i@\/@d2i@) and raw-bits helper
-- in the class bytes; literal operands emit too. Negative:
-- unsigned\/64-bit spellings, malformed arity, mismatched reps,
-- and wrong-width\/wrong-lane literals fail closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionFpconvertCheck.hs
module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "main"
modName = "FpconvertCheck"

top :: String -> MstgIdent
top name = MstgIdent (Just unitName) (Just modName) "v" name Nothing Nothing

xIdent :: MstgIdent
xIdent = MstgIdent Nothing Nothing "v" "x" Nothing (Just 0)

binder :: MstgIdent -> String -> MstgBinder
binder ident rep = MstgBinder ident [MstgRep rep] Nothing

-- | Entry closure @x -> primop args@, operand/result reps given.
mkMod :: String -> String -> String -> [MstgArg] -> MstgModule
mkMod prim inRep outRep args = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (binder (top "entry") outRep)
      (MClosure "reentrant" "dont-care" [] [binder xIdent inRep]
        (MOp (MPrimOp prim) args [MstgRep outRep] Nothing)
        (Just [MstgRep outRep]) Nothing)

run :: MstgModule -> Either String ProductionProgram
run m = do
  (classes, _) <- lowerProductionArchive [m]
  pure (ProductionProgram modName classes)

classBytes :: ProductionProgram -> [Int]
classBytes prog =
  concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)

hasBytes :: [Int] -> [Int] -> Bool
hasBytes needle haystack = any (needle `isPrefixOf`) (tails haystack)
  where
    isPrefixOf [] _ = True
    isPrefixOf (n : ns) (h : hs) = n == h && isPrefixOf ns hs
    isPrefixOf _ [] = False
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest

failCheck :: String -> IO ()
failCheck msg = do
  hPutStrLn stderr ("FAIL: " ++ msg)
  exitFailure

var1 :: [MstgArg]
var1 = [MVarArg xIdent]

expectOp :: String -> String -> String -> Int -> String -> IO ()
expectOp prim inRep outRep opcode helper =
  case run (mkMod prim inRep outRep var1) of
    Right prog -> do
      unless (hasBytes [opcode] (classBytes prog))
        (failCheck (prim ++ " emitted without opcode " ++ show opcode))
      unless (hasBytes (map fromEnum helper) (classBytes prog))
        (failCheck (prim ++ " emitted without helper " ++ helper))
    Left why -> failCheck (prim ++ " refused: " ++ why)

expectRight :: String -> MstgModule -> IO ()
expectRight label m = case run m of
  Right _ -> pure ()
  Left why -> failCheck (label ++ " refused: " ++ why)

expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()

main :: IO ()
main = do
  -- (+) exact admitted conversion lanes: opcode byte + helper.
  mapM_ (\(p, i, o, op, h) -> expectOp p i o op h)
    [ ("int2Float#", "int", "float", 0x89, "floatToRawIntBits")
    , ("int2Double#", "int", "double", 0x8A, "doubleToRawLongBits")
    , ("float2Double#", "float", "double", 0x8D, "doubleToRawLongBits")
    , ("double2Float#", "double", "float", 0x90, "floatToRawIntBits")
    , ("float2Int#", "float", "int", 0x8C, "intBitsToFloat")
    , ("double2Int#", "double", "int", 0x8F, "longBitsToDouble") ]
  -- (+) literal operands: numeric, FloatBits, DoubleBits.
  mapM_ (\(label, m) -> expectRight label m)
    [ ("int2Float# literal",
        mkMod "int2Float#" "int" "float" [MLitArg (NumberLit "int" "3")])
    , ("float2Double# FloatBits",
        mkMod "float2Double#" "float" "double"
          [MLitArg (FloatBits "3f800000")])
    , ("float2Int# FloatBits",
        mkMod "float2Int#" "float" "int" [MLitArg (FloatBits "bf800000")])
    , ("double2Int# DoubleBits",
        mkMod "double2Int#" "double" "int"
          [MLitArg (DoubleBits "3ff0000000000000")]) ]
  -- (-) unsigned / 64-bit spellings stay outside the family.
  mapM_ (\(p, i, o) -> expectLeft p (mkMod p i o var1))
    [ ("word2Float#", "int", "float"), ("word2Double#", "int", "double")
    , ("int64ToDouble#", "int", "double")
    , ("doubleToInt64#", "double", "int") ]
  -- (-) malformed arity / result reps fail closed.
  mapM_ (\(label, m) -> expectLeft label m)
    [ ("float2Int# arity 0", mkMod "float2Int#" "float" "int" [])
    , ("int2Float# arity 2",
        mkMod "int2Float#" "int" "float" (replicate 2 (MVarArg xIdent)))
    , ("int2Float# int result", mkMod "int2Float#" "int" "int" var1)
    , ("double2Int# double result",
        mkMod "double2Int#" "double" "double" var1)
    , ("float2Double# float result",
        mkMod "float2Double#" "float" "float" var1) ]
  -- (-) wrong-lane / wrong-width operands fail closed.
  mapM_ (\(label, m) -> expectLeft label m)
    [ ("float2Double# DoubleBits",
        mkMod "float2Double#" "float" "double"
          [MLitArg (DoubleBits "3ff0000000000000")])
    , ("double2Float# FloatBits",
        mkMod "double2Float#" "double" "float"
          [MLitArg (FloatBits "3f800000")])
    , ("int2Double# FloatBits",
        mkMod "int2Double#" "int" "double"
          [MLitArg (FloatBits "3f800000")])
    , ("float2Int# uppercase bits",
        mkMod "float2Int#" "float" "int" [MLitArg (FloatBits "3F800000")]) ]
  putStrLn "JvmProductionFpconvertCheck: ok"
