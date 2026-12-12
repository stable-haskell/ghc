-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for Double#/Float# primops in 'JvmProductionLower'
-- (slot floatprim, Goal 0037), through the public emitter only:
-- 'lowerProductionArchive' over a one-bind closure module whose body
-- is a single @MPrimOp@. No widened helper exports are used.
--
-- * Regression: @negateDouble#@ / @fabsFloat#@ (and kin) rode the word
--   lane as raw IEEE bits but refused as "unsupported primop".
-- * Positive: the admitted unary lanes emit (Right) and their class
--   bytes carry the exact sign-bit masks the Java compiler families
--   push (binary64 @Long.MIN_VALUE@/@Long.MAX_VALUE@, binary32
--   @0x80000000@/@0x7FFFFFFF@ as ldc2_w long constants).
-- * Negative: binary arithmetic and floating comparisons stay refused
--   fail-closed (no D*/F* opcode exists in this tier; see Note [Float
--   primops on the raw-bits word lane] in 'JvmProductionLower'), as do
--   invented spellings and malformed arities.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionFloatprimCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "main"
modName = "FloatprimCheck"

top :: String -> MstgIdent
top name = MstgIdent (Just unitName) (Just modName) "v" name Nothing Nothing

xIdent :: MstgIdent
xIdent = MstgIdent Nothing Nothing "v" "x" Nothing (Just 0)

binder :: MstgIdent -> [String] -> MstgBinder
binder ident reps = MstgBinder ident (map MstgRep reps) Nothing

-- | Entry closure @x -> primop args@ at the primop's operand rep.
-- Arity 1: one var; 2: the var twice; anything else: three vars.
mkMod :: String -> String -> Int -> MstgModule
mkMod prim rep arity = MstgModule
  { mstgUnit = unitName
  , mstgName = modName
  , mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]]
  }
  where
    args = replicate arity (MVarArg xIdent)
    resultRep = if prim `elem` ["castFloatToWord32#", "castWord32ToFloat#"]
                  then "word32" else rep
    entryBind = MstgBind (binder (top "entry") [resultRep])
      (MClosure "reentrant" "dont-care" []
        [binder xIdent [rep]]
        (MOp (MPrimOp prim) args [MstgRep resultRep] Nothing)
        (Just [MstgRep resultRep]) Nothing)

run :: String -> String -> Int -> Either String ProductionProgram
run prim rep arity = do
  (classes, _) <- lowerProductionArchive [mkMod prim rep arity]
  pure (ProductionProgram modName classes)

-- | Every emitted class byte concatenated (constant-pool long masks
-- appear verbatim as 8-byte big-endian ldc2_w payloads).
classBytes :: ProductionProgram -> [Int]
classBytes prog = concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)

hasBytes :: [Int] -> [Int] -> Bool
hasBytes needle haystack = any (needle `isPrefixOf`) (tails haystack)
  where
    isPrefixOf [] _ = True
    isPrefixOf (n : ns) (h : hs) = n == h && isPrefixOf ns hs
    isPrefixOf _ [] = False
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest

maskDNeg, maskDAbs, maskFNeg, maskFAbs :: [Int]
maskDNeg = [0x80, 0, 0, 0, 0, 0, 0, 0]
maskDAbs = [0x7F, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF]
maskFNeg = [0, 0, 0, 0, 0x80, 0, 0, 0]
maskFAbs = [0, 0, 0, 0, 0x7F, 0xFF, 0xFF, 0xFF]

failCheck :: String -> IO ()
failCheck msg = do
  hPutStrLn stderr ("FAIL: " ++ msg)
  exitFailure

expectRight :: String -> String -> IO ()
expectRight prim rep = case run prim rep 1 of
  Right _ -> pure ()
  Left why -> failCheck (prim ++ " refused: " ++ why)

expectMask :: String -> String -> [Int] -> IO ()
expectMask prim rep mask = case run prim rep 1 of
  Right prog -> unless (mask `hasBytes` classBytes prog)
    (failCheck (prim ++ " emitted without its sign-bit mask constant"))
  Left why -> failCheck (prim ++ " refused: " ++ why)

expectLeft :: String -> String -> Int -> String -> IO ()
expectLeft prim rep arity needle = case run prim rep arity of
  Right _ -> failCheck (prim ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (prim ++ " refusal lacks '" ++ needle ++ "': " ++ why))

main :: IO ()
main = do
  -- (+) exact admitted unary lanes through the public emitter, with
  -- the Java families' sign-bit masks present in the class bytes.
  expectMask "negateDouble#" "double" maskDNeg
  expectMask "fabsDouble#" "double" maskDAbs
  expectMask "negateFloat#" "float" maskFNeg
  expectMask "fabsFloat#" "float" maskFAbs
  mapM_ (\(p, r) -> expectRight p r)
    [ ("castDoubleToWord64#", "double"), ("castWord64ToDouble#", "double")
    , ("castFloatToWord32#", "float"), ("castWord32ToFloat#", "float") ]
  -- Binary arithmetic now has typed JVM instructions. Each family
  -- must still reject a missing operand and a surplus operand.
  let binary rep prim = do
        case run prim rep 2 of
          Left why -> failCheck (prim ++ " refused: " ++ why)
          Right _ -> pure ()
        expectLeft prim rep 1 "arity"
        expectLeft prim rep 3 "arity"
  mapM_ (binary "double") ["+##", "-##", "*##", "/##"]
  mapM_ (binary "float") ["plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#"]
  -- Comparisons return Int#, never the input's floating representation.
  mapM_ (\p -> expectLeft p "double" 2 "want [int]")
    ["==##", "/=##", "<##", ">=##"]
  mapM_ (\p -> expectLeft p "float" 2 "want [int]")
    ["eqFloat#", "neFloat#", "ltFloat#", "geFloat#"]
  mapM_ (\p -> expectLeft p "double" 2 "unsupported primop")
    ["eqDouble#", "ltDouble#"]
  -- (-) invented spellings fail closed.
  expectLeft "negateDoubleWord64#" "double" 1 "unsupported primop"
  expectLeft "fabsInt#" "double" 1 "unsupported primop"
  -- (-) malformed physical arity refuses instead of emitting garbage.
  expectLeft "negateDouble#" "double" 2 "primop arity"
  expectLeft "negateDouble#" "double" 3 "primop arity"
  expectLeft "fabsFloat#" "float" 2 "primop arity"
  expectLeft "castWord32ToFloat#" "float" 2 "primop arity"
  putStrLn "JvmProductionFloatprimCheck: ok"
